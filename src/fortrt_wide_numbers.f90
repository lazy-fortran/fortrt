!> Real numbers with more digits than the processor has, calculated with integers: kind 16 (113 bits, the format binary128) and
!> kind 10 (64 bits, the format of the x87, in 16 bytes). Each operation is correctly rounded, in the middle to even.
!>
!> The compiler uses this module too, for constants. Its first stage translates it, so it is written in a subset of Fortran.
module fortrt_wide_numbers
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  private
  public :: wide_number, c_zero, c_finite, c_infinite, c_nan, open_number, unpack_wide, pack_wide, unpack_short, &
            negate_bits, pack_short, &
            add_numbers, multiply_numbers, divide_numbers, root_of_number, compare_numbers, number_of_integer, &
            integer_of_number, read_wide, find_wide_digits, digit_limit

  integer, parameter :: c_zero = 0, c_finite = 1, c_infinite = 2, c_nan = 3
  !> high and low are 128 bits without a sign, and the first one is 1. The number is 1.xxx * 2**exponent
  type :: wide_number
    logical :: is_negative
    integer :: class
    integer :: exponent
    integer(int64) :: high, low
  end type wide_number

  integer, parameter :: bias = 16383, infinite = 32767
  integer, parameter :: digit_limit = 11600          ! no number has more decimal digits
  integer, parameter :: read_limit = 1000            ! digits of a text that are read, the others only decide a middle
  integer, parameter :: limb_limit = 1500            ! of a number with many limbs. The first one is the lowest
  integer, parameter :: limb_bits = 28
  integer, parameter :: few = 12                     ! limbs that are enough to round nearly every number
  integer(int64), parameter :: limb = 268435456, nine = 1000000000

contains

  subroutine open_number(x, class, is_negative)
    type(wide_number), intent(out) :: x
    integer, intent(in) :: class
    logical, intent(in) :: is_negative
    x%is_negative = is_negative
    x%class = class
    x%exponent = 0
    x%high = 0
    x%low = 0
  end subroutine open_number

  ! ------ 128 bits

  function top_bit() result(bits)
    integer(int64) :: bits
    bits = ishft(1_int64, 63)
  end function top_bit

  function is_below(a, b) result(answer)             ! as numbers without a sign
    integer(int64), intent(in) :: a, b
    logical :: answer
    answer = ieor(a, top_bit()) < ieor(b, top_bit())
  end function is_below

  function small_power(base, exponent) result(power)
    integer, intent(in) :: base, exponent
    integer(int64) :: power
    integer :: i
    power = 1
    do i = 1, exponent
      power = power*base
    end do
  end function small_power

  function sum_of(a, b) result(sum)                  ! without the bit that has no place. a + b would be an error then
    integer(int64), intent(in) :: a, b
    integer(int64) :: sum, high, low
    low = iand(a, 4294967295_int64) + iand(b, 4294967295_int64)
    high = ishft(a, -32) + ishft(b, -32) + ishft(low, -32)
    sum = ior(ishft(high, 32), iand(low, 4294967295_int64))
  end function sum_of

  function difference_of(a, b) result(difference)
    integer(int64), intent(in) :: a, b
    integer(int64) :: difference
    difference = ieor(b, -1_int64)
    difference = sum_of(a, difference)
    difference = sum_of(difference, 1_int64)
  end function difference_of

  subroutine shift_right(high, low, places)          ! the last bit becomes 1 if something else than 0 is lost
    integer(int64), intent(inout) :: high, low
    integer, intent(in) :: places
    integer(int64) :: lost
    if (places <= 0) return
    if (places >= 128) then
      lost = ior(high, low)
      low = 0
      high = 0
    else if (places == 64) then
      lost = low
      low = high
      high = 0
    else if (places > 64) then
      lost = ior(low, ishft(high, 128 - places))
      low = ishft(high, 64 - places)
      high = 0
    else
      lost = ishft(low, 64 - places)
      low = ior(ishft(low, -places), ishft(high, 64 - places))
      high = ishft(high, -places)
    end if
    if (lost /= 0) low = ior(low, 1_int64)
  end subroutine shift_right

  subroutine shift_left(high, low, places)
    integer(int64), intent(inout) :: high, low
    integer, intent(in) :: places
    if (places <= 0) return
    if (places >= 64) then
      high = ishft(low, places - 64)
      low = 0
    else
      high = ior(ishft(high, places), ishft(low, places - 64))
      low = ishft(low, places)
    end if
  end subroutine shift_left

  function leading_zeros(bits) result(count)
    integer(int64), intent(in) :: bits
    integer :: count, step
    integer(int64) :: rest
    count = 64
    if (bits == 0) return
    count = 0
    rest = bits
    step = 32
    do while (step > 0)
      if (ishft(rest, step - 64) == 0) then
        count = count + step
        rest = ishft(rest, step)
      end if
      step = step/2
    end do
  end function leading_zeros

  subroutine normalize(x)                            ! the first bit becomes 1
    type(wide_number), intent(inout) :: x
    integer :: places
    integer(int64) :: high, low
    places = leading_zeros(x%high)
    if (places == 64) places = 64 + leading_zeros(x%low)
    if (places == 128) then
      x%class = c_zero
      return
    end if
    high = x%high
    low = x%low
    call shift_left(high, low, places)
    x%high = high
    x%low = low
    x%exponent = x%exponent - places
  end subroutine normalize

  subroutine add_bits(high, low, other_high, other_low, carry)
    integer(int64), intent(inout) :: high, low
    integer(int64), intent(in) :: other_high, other_low
    logical, intent(out) :: carry
    integer(int64) :: sum
    sum = sum_of(low, other_low)
    carry = is_below(sum, low)
    low = sum
    sum = sum_of(high, other_high)
    if (carry) then
      sum = sum_of(sum, 1_int64)
      carry = .not. is_below(high, sum)
    else
      carry = is_below(sum, high)
    end if
    high = sum
  end subroutine add_bits

  subroutine subtract_bits(high, low, other_high, other_low)     ! something that is not larger
    integer(int64), intent(inout) :: high, low
    integer(int64), intent(in) :: other_high, other_low
    if (is_below(low, other_low)) high = difference_of(high, 1_int64)
    low = difference_of(low, other_low)
    high = difference_of(high, other_high)
  end subroutine subtract_bits

  function bits_are_below(high, low, other_high, other_low) result(answer)
    integer(int64), intent(in) :: high, low, other_high, other_low
    logical :: answer
    answer = is_below(high, other_high) .or. (high == other_high .and. is_below(low, other_low))
  end function bits_are_below

  ! ------ Formats

  subroutine unpack_wide(kind, first, second, x)     ! first and second: the 16 bytes
    integer, intent(in) :: kind
    integer(int64), intent(in) :: first, second
    type(wide_number), intent(out) :: x
    integer :: exponent
    integer(int64) :: high
    call open_number(x, c_finite, .false.)
    if (kind == 10) then
      x%is_negative = iand(second, 32768_int64) /= 0
      exponent = int(iand(second, 32767_int64))
      high = first
      x%high = first
      if (exponent == infinite) high = ishft(first, 1)
    else
      x%is_negative = second < 0
      exponent = int(iand(ishft(second, -48), 32767_int64))
      high = iand(second, 281474976710655_int64)
      if (exponent > 0) x%high = top_bit()
      x%high = ior(x%high, ior(ishft(high, 15), ishft(first, -49)))
      x%low = ishft(first, 15)
      high = ior(high, first)
    end if
    if (exponent == infinite) then
      x%class = c_infinite
      if (high /= 0) x%class = c_nan
      return
    end if
    x%exponent = max(exponent, 1) - bias
    call normalize(x)
  end subroutine unpack_wide

  subroutine pack_wide(kind, x, first, second)
    integer, intent(in) :: kind
    type(wide_number), intent(in) :: x
    integer(int64), intent(out) :: first, second
    integer(int64) :: high, low, rest, half
    integer :: exponent
    high = x%high
    low = x%low
    exponent = x%exponent + bias
    if (x%class == c_zero) then
      exponent = 0
      high = 0
      low = 0
    else if (x%class /= c_finite .or. exponent >= infinite) then
      exponent = infinite
      high = top_bit()
      if (x%class == c_nan) high = ior(high, ishft(1_int64, 62))
      low = 0
    else if (exponent <= 0) then
      call shift_right(high, low, 1 - exponent)
      exponent = 0
    end if
    if (kind == 10) then
      half = top_bit()
      first = high
      if (is_below(half, low) .or. (low == half .and. iand(high, 1_int64) == 1)) first = sum_of(first, 1_int64)
      if (first == 0 .and. high /= 0) then           ! all bits were 1
        first = half
        exponent = exponent + 1
      else if (exponent == 0 .and. first < 0) then
        exponent = 1
      end if
      second = int(exponent, int64)
      if (x%is_negative) second = ior(second, 32768_int64)
      return
    end if
    rest = iand(low, 32767_int64)
    first = ior(ishft(low, -15), ishft(high, 49))
    second = iand(ishft(high, -15), 281474976710655_int64) + ishft(int(exponent, int64), 48)
    if (rest > 16384 .or. (rest == 16384 .and. iand(first, 1_int64) == 1)) then
      first = sum_of(first, 1_int64)
      if (first == 0) second = second + 1            ! also into the exponent
    end if
    if (x%is_negative) second = ior(second, top_bit())
  end subroutine pack_wide

  subroutine unpack_short(kind, bits, x)             ! kinds 4 and 8
    integer, intent(in) :: kind
    integer(int64), intent(in) :: bits
    type(wide_number), intent(out) :: x
    integer :: fraction, largest, exponent
    call find_format(kind, fraction, largest)
    call open_number(x, c_finite, iand(ishft(bits, 1 - 8*kind), 1_int64) == 1)
    exponent = int(iand(ishft(bits, -fraction), int(largest, int64)))
    x%high = ishft(iand(bits, ishft(1_int64, fraction) - 1), 63 - fraction)
    if (exponent == largest) then
      x%class = c_infinite
      if (x%high /= 0) x%class = c_nan
      return
    end if
    if (exponent > 0) x%high = ior(x%high, top_bit())
    x%exponent = max(exponent, 1) - largest/2
    call normalize(x)
  end subroutine unpack_short

  subroutine find_format(kind, fraction, largest)
    integer, intent(in) :: kind
    integer, intent(out) :: fraction, largest
    fraction = 52
    largest = 2047
    if (kind == 4) fraction = 23
    if (kind == 4) largest = 255
  end subroutine find_format

  subroutine pack_short(kind, x, bits)
    integer, intent(in) :: kind
    type(wide_number), intent(in) :: x
    integer(int64), intent(out) :: bits
    integer(int64) :: high, low, rest, half
    integer :: fraction, largest, exponent
    call find_format(kind, fraction, largest)
    high = x%high
    low = x%low
    exponent = x%exponent + largest/2
    if (x%class == c_zero) then
      bits = 0
    else if (x%class /= c_finite .or. exponent >= largest) then
      bits = ishft(int(largest, int64), fraction)
      if (x%class == c_nan) bits = ior(bits, ishft(1_int64, fraction - 1))
    else
      if (exponent <= 0) then
        call shift_right(high, low, 1 - exponent)
        exponent = 0
      end if
      half = ishft(1_int64, 62 - fraction)
      rest = iand(high, 2*half - 1)
      bits = iand(ishft(high, fraction - 63), ishft(1_int64, fraction) - 1) + ishft(int(exponent, int64), fraction)
      if (rest > half .or. (rest == half .and. (low /= 0 .or. iand(bits, 1_int64) == 1))) bits = bits + 1
    end if
    if (x%is_negative) bits = ior(bits, ishft(1_int64, 8*kind - 1))
  end subroutine pack_short

  ! ------ Operations

  subroutine add_numbers(a, b, c)
    type(wide_number), intent(in) :: a, b
    type(wide_number), intent(out) :: c
    integer(int64) :: high, low
    logical :: is_swapped, carry
    if (a%class >= c_infinite .or. b%class >= c_infinite) then
      c = a
      if (a%class < b%class) c = b
      if (a%class == c_infinite .and. b%class == c_infinite .and. (a%is_negative .neqv. b%is_negative)) c%class = c_nan
      return
    else if (a%class == c_zero .and. b%class == c_zero) then
      call open_number(c, c_zero, a%is_negative .and. b%is_negative)
      return
    else if (a%class == c_zero) then
      c = b
      return
    else if (b%class == c_zero) then
      c = a
      return
    end if
    is_swapped = a%exponent < b%exponent
    if (a%exponent == b%exponent) is_swapped = bits_are_below(a%high, a%low, b%high, b%low)
    c = a
    high = b%high
    low = b%low
    if (is_swapped) then
      c = b
      high = a%high
      low = a%low
    end if
    call shift_right(high, low, abs(a%exponent - b%exponent))
    if (a%is_negative .eqv. b%is_negative) then
      call add_bits(c%high, c%low, high, low, carry)
      if (carry) then
        high = c%high
        low = c%low
        call shift_right(high, low, 1)
        c%high = ior(high, top_bit())
        c%low = low
        c%exponent = c%exponent + 1
      end if
    else
      call subtract_bits(c%high, c%low, high, low)
      call normalize(c)
      if (c%class == c_zero) c%is_negative = .false.
    end if
  end subroutine add_numbers

  function part_of(high, low, i) result(bits)        ! five parts with 28 bits, of the last one 16
    integer(int64), intent(in) :: high, low
    integer, intent(in) :: i
    integer(int64) :: bits
    select case (i)
    case (0)
      bits = ishft(high, -36)
    case (1)
      bits = iand(ishft(high, -8), limb - 1)
    case (2)
      bits = iand(ior(ishft(high, 20), ishft(low, -44)), limb - 1)
    case (3)
      bits = iand(ishft(low, -16), limb - 1)
    case default
      bits = iand(ishft(low, 12), limb - 1)
    end select
  end function part_of

  subroutine multiply_numbers(a, b, c)
    type(wide_number), intent(in) :: a, b
    type(wide_number), intent(out) :: c
    integer(int64) :: sum(9), rest, high, low
    integer :: i, k
    call open_number(c, max(a%class, b%class), a%is_negative .neqv. b%is_negative)
    if (a%class /= c_finite .or. b%class /= c_finite) then
      if (min(a%class, b%class) == c_zero) then
        if (c%class == c_infinite) c%class = c_nan
        if (c%class /= c_nan) c%class = c_zero
      end if
      return
    end if
    do k = 1, 9
      sum(k) = 0
    end do
    do i = 0, 4
      do k = 0, 4
        sum(i + k + 1) = sum(i + k + 1) + part_of(a%high, a%low, i)*part_of(b%high, b%low, k)
      end do
    end do
    do k = 9, 2, -1
      sum(k - 1) = sum(k - 1) + ishft(sum(k), -28)
      sum(k) = iand(sum(k), limb - 1)
    end do
    high = 0
    low = sum(1)
    call shift_left(high, low, 28)
    low = ior(low, sum(2))
    call shift_left(high, low, 28)
    low = ior(low, sum(3))
    call shift_left(high, low, 16)
    low = ior(low, ishft(sum(4), -12))
    rest = iand(sum(4), 4095_int64)
    do k = 5, 9
      rest = ior(rest, sum(k))
    end do
    if (rest /= 0) low = ior(low, 1_int64)
    c%high = high
    c%low = low
    c%exponent = a%exponent + b%exponent + 1
    call normalize(c)
  end subroutine multiply_numbers

  subroutine divide_numbers(a, b, c)
    type(wide_number), intent(in) :: a, b
    type(wide_number), intent(out) :: c
    integer(int64) :: high, low, by_high, by_low, q_high, q_low
    integer :: i
    call open_number(c, c_finite, a%is_negative .neqv. b%is_negative)
    if (a%class /= c_finite .or. b%class /= c_finite) then
      c%class = c_zero
      if (a%class == c_infinite .or. b%class == c_zero) c%class = c_infinite
      if (a%class == c_nan .or. b%class == c_nan .or. (a%class == b%class)) c%class = c_nan
      return
    end if
    high = a%high                                    ! the last bit is 0, so nothing is lost
    low = a%low
    call shift_right(high, low, 1)
    by_high = b%high
    by_low = b%low
    call shift_right(by_high, by_low, 1)
    q_high = 0
    q_low = 0
    do i = 1, 128
      call shift_left(q_high, q_low, 1)
      if (.not. bits_are_below(high, low, by_high, by_low)) then
        call subtract_bits(high, low, by_high, by_low)
        q_low = ior(q_low, 1_int64)
      end if
      call shift_left(high, low, 1)
    end do
    if (high /= 0 .or. low /= 0) q_low = ior(q_low, 1_int64)
    c%high = q_high
    c%low = q_low
    c%exponent = a%exponent - b%exponent
    call normalize(c)
  end subroutine divide_numbers

  subroutine root_of_number(a, c)                    ! digit by digit
    type(wide_number), intent(in) :: a
    type(wide_number), intent(out) :: c
    integer(int64) :: high, low, r_high, r_low, q_high, q_low, t_high, t_low
    integer :: i
    call open_number(c, a%class, a%is_negative)
    if (a%class == c_zero .or. a%class == c_nan) return
    if (a%is_negative) c%class = c_nan
    if (c%class /= c_finite) return
    high = a%high
    low = a%low
    if (iand(a%exponent, 1) == 0) call shift_right(high, low, 1)
    r_high = 0
    r_low = 0
    q_high = 0
    q_low = 0
    do i = 1, 120
      call shift_left(r_high, r_low, 2)
      r_low = ior(r_low, ishft(high, -62))
      call shift_left(high, low, 2)
      t_high = q_high
      t_low = q_low
      call shift_left(t_high, t_low, 2)
      t_low = ior(t_low, 1_int64)
      call shift_left(q_high, q_low, 1)
      if (.not. bits_are_below(r_high, r_low, t_high, t_low)) then
        call subtract_bits(r_high, r_low, t_high, t_low)
        q_low = ior(q_low, 1_int64)
      end if
    end do
    call shift_left(q_high, q_low, 8)
    if (r_high /= 0 .or. r_low /= 0) q_low = ior(q_low, 1_int64)
    c%high = q_high
    c%low = q_low
    c%exponent = (a%exponent - iand(a%exponent, 1))/2
  end subroutine root_of_number

  function compare_numbers(a, b) result(order)       ! -1, 0, 1. 2: one of them is no number
    type(wide_number), intent(in) :: a, b
    integer :: order
    order = 2
    if (a%class == c_nan .or. b%class == c_nan) return
    order = 0
    if (a%class == c_zero .and. b%class == c_zero) return
    order = 1
    if (a%class == c_zero .or. b%class == c_zero .or. (a%is_negative .neqv. b%is_negative)) then
      if (a%is_negative .and. a%class /= c_zero) order = -1
      if (a%class == c_zero .and. .not. b%is_negative) order = -1
      return
    end if
    if (a%class /= b%class) then
      if (a%class < b%class) order = -1
    else if (a%class == c_infinite) then
      order = 0
    else if (a%exponent /= b%exponent) then
      if (a%exponent < b%exponent) order = -1
    else if (bits_are_below(a%high, a%low, b%high, b%low)) then
      order = -1
    else if (a%high == b%high .and. a%low == b%low) then
      order = 0
    end if
    if (a%is_negative) order = -order
  end function compare_numbers

  ! ------ Integers with 128 bits

  subroutine negate_bits(high, low)
    integer(int64), intent(inout) :: high, low
    low = ieor(low, -1_int64)
    low = sum_of(low, 1_int64)
    high = ieor(high, -1_int64)
    if (low == 0) high = sum_of(high, 1_int64)
  end subroutine negate_bits

  subroutine number_of_integer(high, low, x)
    integer(int64), intent(in) :: high, low
    type(wide_number), intent(out) :: x
    integer(int64) :: own_high, own_low
    own_high = high
    own_low = low
    if (high < 0) call negate_bits(own_high, own_low)
    call open_number(x, c_finite, high < 0)
    x%high = own_high
    x%low = own_low
    x%exponent = 127
    call normalize(x)
  end subroutine number_of_integer

  subroutine integer_of_number(x, high, low)         ! towards 0. The largest one if it does not fit
    type(wide_number), intent(in) :: x
    integer(int64), intent(out) :: high, low
    high = 0
    low = 0
    if (x%class == c_zero) return
    if (x%class /= c_finite .or. x%exponent >= 127) then
      high = top_bit()
      if (.not. x%is_negative .and. x%class /= c_nan) high = ieor(high, -1_int64)
      if (high > 0) low = -1
      return
    end if
    if (x%exponent < 0) return
    high = x%high
    low = x%low
    call cut_right(high, low, 127 - x%exponent)
    if (x%is_negative) call negate_bits(high, low)
  end subroutine integer_of_number

  subroutine cut_right(high, low, places)            ! 1 to 127
    integer(int64), intent(inout) :: high, low
    integer, intent(in) :: places
    if (places >= 64) then
      low = ishft(high, 64 - places)
      high = 0
    else
      low = ior(ishft(low, -places), ishft(high, 64 - places))
      high = ishft(high, -places)
    end if
  end subroutine cut_right

  ! ------ Texts

  subroutine multiply_limbs(a, count, base, by, more)            ! a*by + more
    integer(int64), intent(inout) :: a(:)
    integer, intent(inout) :: count
    integer(int64), intent(in) :: base, by, more
    integer(int64) :: carry
    integer :: i
    carry = more
    do i = 1, count
      carry = carry + a(i)*by
      a(i) = mod(carry, base)
      carry = carry/base
    end do
    do while (carry > 0)
      count = count + 1
      a(count) = mod(carry, base)
      carry = carry/base
    end do
  end subroutine multiply_limbs

  subroutine drop_limb(a, count, is_lost)            ! the lowest one if there are more than few
    integer(int64), intent(inout) :: a(:)
    integer, intent(inout) :: count
    logical, intent(inout) :: is_lost
    integer :: i
    is_lost = is_lost .or. a(1) /= 0
    do i = 1, count - 1
      a(i) = a(i + 1)
    end do
    count = count - 1
  end subroutine drop_limb

  !> a 10**power = b 2**exponent + something lost, with the first few limbs of b. Each of up to 620 steps loses less than 1 of at
  !> least 2**308, so it is less than 2**66, as b < 2**364. is_sure: this cannot change the first 128 bits
  subroutine scale_quickly(a, count, power, b, limbs, exponent, is_lost, is_sure)
    integer(int64), intent(in) :: a(:)
    integer, intent(in) :: count, power
    integer(int64), intent(inout) :: b(:)
    integer, intent(out) :: limbs, exponent
    logical, intent(out) :: is_lost, is_sure
    integer(int64) :: rest, value
    integer :: i, left, step
    is_lost = .false.
    limbs = min(count, few)
    do i = 1, count - few
      is_lost = is_lost .or. a(i) /= 0
    end do
    do i = 1, limbs
      b(i) = a(count - limbs + i)
    end do
    exponent = limb_bits*(count - limbs)
    left = abs(power)
    do while (power > 0 .and. left > 0)
      step = min(left, 8)
      call multiply_limbs(b, limbs, limb, small_power(10, step), 0_int64)
      if (limbs > few) then
        call drop_limb(b, limbs, is_lost)
        exponent = exponent + limb_bits
      end if
      left = left - step
    end do
    do while (power < 0 .and. left > 0)
      do while (limbs < few + 1)                     ! the quotient then has at least few limbs
        do i = limbs, 1, -1
          b(i + 1) = b(i)
        end do
        b(1) = 0
        limbs = limbs + 1
        exponent = exponent - limb_bits
      end do
      step = min(left, 8)
      value = small_power(10, step)
      call divide_limbs(b, limbs, int(value), rest)
      is_lost = is_lost .or. rest /= 0
      left = left - step
    end do
    is_sure = .not. is_lost
    if (is_sure) return                              ! the limbs above few - 6 have at least 128 bits
    do i = 4, few - 6
      if (b(i) /= limb - 1) is_sure = .true.         ! not all bits are 1
    end do
  end subroutine scale_quickly

  !> The number at the beginning of these characters, without a sign. behind: the first character that is no part of it.
  !> What follows the first 1000 digits only decides whether the number is in the middle of two others
  subroutine read_wide(text, first, last, x, behind)
    character(len=1), intent(in) :: text(:)
    integer, intent(in) :: first, last
    type(wide_number), intent(out) :: x
    integer, intent(out) :: behind
    integer(int64) :: a(limb_limit), rest, b(few + 1)
    integer :: count, digits, power, at, exponent, sign, i, bits, d, limbs
    logical :: is_fraction, is_lost, is_quick, loses
    call open_number(x, c_zero, .false.)
    count = 0
    digits = 0
    power = 0
    is_fraction = .false.
    is_lost = .false.
    at = first
    do while (at <= last)
      d = ichar(text(at)) - ichar('0')
      if (text(at) == '.' .and. .not. is_fraction) then
        is_fraction = .true.
      else if (d >= 0 .and. d <= 9) then
        if (digits < read_limit) then
          call multiply_limbs(a, count, limb, 10_int64, int(d, int64))
          if (count > 0) digits = digits + 1
          if (is_fraction) power = power - 1
        else
          is_lost = is_lost .or. d > 0
          if (.not. is_fraction) power = power + 1
        end if
      else
        exit
      end if
      at = at + 1
    end do
    exponent = 0
    behind = at
    if (at < last) then
      if (index('eEdDqQ', text(at)) > 0) then
        at = at + 1
        sign = 1
        if (text(at) == '-') sign = -1
        if (text(at) == '-' .or. text(at) == '+') at = at + 1
        do while (at <= last)
          d = ichar(text(at)) - ichar('0')
          if (d < 0 .or. d > 9) exit
          exponent = min(10*exponent + d, 100000)
          at = at + 1
          behind = at
        end do
        exponent = sign*exponent
      end if
    end if
    if (count == 0) return
    power = power + exponent
    x%class = c_finite
    if (digits + power > 4940) x%class = c_infinite
    if (digits + power < -5000) x%class = c_zero
    if (x%class /= c_finite) return
    call scale_quickly(a, count, power, b, limbs, exponent, loses, is_quick)
    if (is_quick) then
      call take_first_bits(b, limbs, exponent, is_lost .or. loses, x)
      return
    end if
    do i = 1, power
      call multiply_limbs(a, count, limb, 10_int64, 0_int64)
    end do
    bits = 0
    if (power < 0) then                              ! so many bits that 128 are left after the division
      bits = 160 + (-power)*10/3
      do i = 1, bits/limb_bits
        call multiply_limbs(a, count, limb, limb, 0_int64)
      end do
      bits = limb_bits*(bits/limb_bits)
      do while (power < 0)
        d = min(-power, 8)
        call divide_limbs(a, count, int(small_power(10, d)), rest)
        is_lost = is_lost .or. rest /= 0
        power = power + d
      end do
    end if
    call take_first_bits(a, count, -bits, is_lost, x)
  end subroutine read_wide

  subroutine take_first_bits(a, count, exponent, loses, x)       ! of a 2**exponent, which has lost something behind its end
    integer(int64), intent(in) :: a(:)
    integer, intent(in) :: count, exponent
    logical, intent(in) :: loses
    type(wide_number), intent(inout) :: x
    integer :: i, d
    logical :: is_lost
    is_lost = loses
    x%exponent = 127 + exponent
    do i = count, 1, -1                              ! the first 128 bits
      if (x%high >= ishft(1_int64, 35)) then
        exit
      end if
      call push_bits(x, a(i), limb_bits)
    end do
    x%exponent = x%exponent + limb_bits*i
    if (i > 0) then
      d = min(leading_zeros(x%high), limb_bits)
      call push_bits(x, ishft(a(i), d - limb_bits), d)
      x%exponent = x%exponent - d
      if (iand(a(i), ishft(1_int64, limb_bits - d) - 1) /= 0) is_lost = .true.
      do i = i - 1, 1, -1
        if (a(i) /= 0) is_lost = .true.
      end do
    end if
    if (is_lost) x%low = ior(x%low, 1_int64)
    call normalize(x)
  end subroutine take_first_bits

  subroutine push_bits(x, bits, count)
    type(wide_number), intent(inout) :: x
    integer(int64), intent(in) :: bits
    integer, intent(in) :: count
    integer(int64) :: high, low
    high = x%high
    low = x%low
    call shift_left(high, low, count)
    x%high = high
    x%low = ior(low, bits)
  end subroutine push_bits

  subroutine divide_limbs(a, count, by, rest)
    integer(int64), intent(inout) :: a(:)
    integer, intent(inout) :: count
    integer, intent(in) :: by
    integer(int64), intent(out) :: rest
    integer(int64) :: value
    integer :: i
    rest = 0
    do i = count, 1, -1
      value = rest*limb + a(i)
      a(i) = value/by
      rest = value - a(i)*by
    end do
    do while (count > 1)
      if (a(count) /= 0) exit
      count = count - 1
    end do
  end subroutine divide_limbs

  !> The digits of a finite number that is not 0. The decimal point is behind the first point of them. With needed > 0 so many are
  !> enough. If others follow then the last one of the result stands for all of them, so that it rounds as they do
  subroutine find_wide_digits(x, needed, digit, count, point)
    type(wide_number), intent(in) :: x
    integer, intent(in) :: needed
    character(len=1), intent(inout) :: digit(:)
    integer, intent(out) :: count, point
    integer(int64) :: a(limb_limit), high, low, value
    integer :: limbs, i, k, exponent, step, start, dropped
    logical :: is_quick, is_lost
    high = x%high
    low = x%low
    exponent = x%exponent - 127                      ! of the last bit
    do while (iand(low, 65535_int64) == 0)
      call cut_right(high, low, 16)
      exponent = exponent + 16
    end do
    do while (iand(low, 1_int64) == 0)
      call cut_right(high, low, 1)
      exponent = exponent + 1
    end do
    start = exponent
    is_quick = needed > 0 .and. needed <= 9*(few - 5)
    do
      exponent = start
      dropped = 0
      is_lost = .false.
      limbs = 0
      do i = 0, 4
        if (i < 4) call multiply_limbs(a, limbs, nine, limb, part_of(high, low, i))
        if (i == 4) call multiply_limbs(a, limbs, nine, 65536_int64, iand(low, 65535_int64))
      end do
      point = min(exponent, 0)
      do while (exponent > 0)                        ! 2**exponent
        step = min(exponent, 29)
        call multiply_limbs(a, limbs, nine, ishft(1_int64, step), 0_int64)
        if (is_quick .and. limbs > few) then
          call drop_limb(a, limbs, is_lost)
          dropped = dropped + 1
        end if
        exponent = exponent - step
      end do
      do while (exponent < 0)                        ! 5**(-exponent) and the point moves
        step = min(-exponent, 12)
        call multiply_limbs(a, limbs, nine, small_power(5, step), 0_int64)
        if (is_quick .and. limbs > few) then
          call drop_limb(a, limbs, is_lost)
          dropped = dropped + 1
        end if
        exponent = exponent + step
      end do
      count = 0
      do i = limbs, 1, -1
        value = a(i)
        do k = 8, 0, -1
          step = int(value/small_power(10, k))
          value = value - step*small_power(10, k)
          if (count == 0 .and. step == 0) cycle
          count = count + 1
          digit(count) = achar(ichar('0') + step)
        end do
      end do
      point = count + 9*dropped + point
      if (.not. is_lost) exit
      count = count - 18                             ! 1400 steps lost less than 1 of at least 10**99 each, so at least 82 are right
      is_quick = .false.                             ! unless all are 9 behind those that are needed
      do i = needed + 2, count
        if (digit(i) /= '9') is_quick = .true.
      end do
      if (.not. is_quick) cycle
      count = count + 1
      digit(count) = '1'
      exit
    end do
  end subroutine find_wide_digits
end module fortrt_wide_numbers
