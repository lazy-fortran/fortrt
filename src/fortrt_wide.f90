!> Operations of the compiler with numbers that have 16 bytes: real numbers of the kinds 10 and 16, see fortrt_wide_numbers,
!> and integers of the kind 16. operation is the number that it has in ffc (src/ir.f90).
module fortrt_wide
  use, intrinsic :: iso_fortran_env, only: int32, int64, real32, real64
  use fortrt_wide_numbers, only: wide_number, unpack_wide, pack_wide, unpack_short, pack_short, add_numbers, &
                                 multiply_numbers, divide_numbers, root_of_number, compare_numbers, number_of_integer, &
                                 integer_of_number, c_finite, c_zero, c_infinite, c_nan
  use fortrt_intrinsics, only: high_product_i8
  implicit none
  private
  public :: add_r16, multiply_r16, divide_r16, compare_r16
  public :: operate, compare, change_sign, root, from_real, to_real, from_integer, to_integer, change_kind, &
            operate_long, negate_long, shift_long, compare_long, long_from_real, long_to_real, long_from_wide, &
            long_to_wide, long_from_integer, is_integer_out, is_real_out, &
            half_bits, half_number, rounded_to_half, half_of_double

  integer, parameter :: o_add = 16, o_subtract = 17, o_multiply = 18, o_divide = 19, o_remainder = 20
  integer, parameter :: o_and = 21, o_or = 22, o_xor = 23, o_shift_left = 24, o_shift_right = 25
  integer, parameter :: o_equal = 27, o_not_equal = 28, o_less = 29, o_less_equal = 30, o_greater = 31, o_greater_equal = 32
  integer(int64), parameter :: low_half = 4294967295_int64
  ! Bits of the state of the processor's own real numbers, which holds the flags of these numbers too
  integer(int64), parameter :: invalid = 1, divided_by_zero = 4, overflow = 8, underflow = 16, inexact = 32
  integer, parameter :: bias = 16383, infinite = 32767
  ! Fractions of quotients and roots: 113 bits and 3 more for rounding, in two parts with 58 bits or in four with 29
  integer(int64), parameter :: two_29 = 536870912_int64, two_57 = 144115188075855872_int64, two_58 = 288230376151711744_int64
  integer(int64), parameter :: two_48 = 281474976710656_int64, two_62 = 4611686018427387904_int64
  integer(int64), parameter :: two_61 = 2305843009213693952_int64
  real(real64), parameter :: two_to_114 = 2.0_real64**114
  integer(int64), parameter :: two_33 = 8589934592_int64, top_bit = ishft(1_int64, 63), without_sign = huge(1_int64)
  ! Their sum and difference show whether the processor rounds to the nearest number, and raise inexact
  real(real64), volatile :: one = 1, little = 2.0_real64**(-60)

  interface
    subroutine fortrt_get_float_state(state)
      import :: int64
      integer(int64), intent(inout) :: state
    end subroutine fortrt_get_float_state
    subroutine fortrt_set_float_state(state)
      import :: int64
      integer(int64), intent(inout) :: state
    end subroutine fortrt_set_float_state
  end interface

contains

  subroutine raise(flags)
    integer(int64), intent(in) :: flags
    integer(int64) :: state
    state = 0
    call fortrt_get_float_state(state)
    if (iand(state, flags) == flags) return          ! writing the state is slow
    state = ior(state, flags)
    call fortrt_set_float_state(state)
  end subroutine raise

  !> 0: to the nearest number, 1: upwards, 2: downwards, 3: to zero. The additions show how the processor rounds, quicker than its
  !> state. They also raise inexact
  function direction() result(answer)
    integer :: answer
    real(real64), volatile :: more, less, one
    one = 1
    more = one + 2.0_real64**(-60)
    less = one - 2.0_real64**(-60)
    answer = 0
    if (more > one) answer = 1
    if (less < one) then
      less = -one - 2.0_real64**(-60)
      answer = merge(2, 3, less < -one)
    end if
  end function direction

  function rounds_down() result(answer)              ! without raising inexact
    logical :: answer
    integer(int64) :: state
    state = 0
    call fortrt_get_float_state(state)
    answer = ibits(state, 13, 2) == 1
  end function rounds_down

  !> Whether a result has to be further from zero than the exact number if it is not the same
  function is_outwards(way, is_negative) result(answer)
    integer, intent(in) :: way
    logical, intent(in) :: is_negative
    logical :: answer
    answer = (way == 1 .and. .not. is_negative) .or. (way == 2 .and. is_negative)
  end function is_outwards

  !> c is the number of this kind nearest to x. It becomes the one that the direction of the rounding asks for
  subroutine correct_direction(kind, x, c)
    integer, intent(in) :: kind
    type(wide_number), intent(in) :: x
    integer(int64), intent(inout) :: c(2)
    type(wide_number) :: y
    integer :: way, side
    way = direction()
    if (way == 0) return
    call unpack_wide(kind, c(1), c(2), y)
    side = side_of(y, x)
    if (side == 0) return
    if (is_outwards(way, x%is_negative) .eqv. side > 0) return
    if (side > 0) then                               ! to the neighbour closer to zero
      if (kind == 16) then
        if (c(1) == 0) c(2) = c(2) - 1
        c(1) = c(1) - 1
      else
        c(1) = c(1) - 1
        if (c(1) == huge(c)) then                    ! the first bit is gone
          if (iand(c(2), 32767_int64) > 1) c(1) = -1
          c(2) = c(2) - 1
        end if
      end if
    else if (kind == 16) then
      c(1) = c(1) + 1
      if (c(1) == 0) c(2) = c(2) + 1
    else
      c(1) = c(1) + 1
      if (c(1) == 0) then
        c(1) = top_bit
        c(2) = c(2) + 1
      else if (c(1) == top_bit .and. iand(c(2), 32767_int64) == 0) then
        c(2) = c(2) + 1
      end if
    end if
  end subroutine correct_direction

  !> 1: y is further from zero than x, -1: closer to zero, 0: the same number
  function side_of(y, x) result(side)
    type(wide_number), intent(in) :: y, x
    integer :: side
    side = 1
    if (y%class == c_infinite) return
    side = -1
    if (y%class == c_zero) return
    if (y%exponent /= x%exponent) then
      side = sign(1, y%exponent - x%exponent)
    else if (y%high /= x%high) then
      side = merge(-1, 1, is_below(y%high, x%high))
    else if (y%low /= x%low) then
      side = merge(-1, 1, is_below(y%low, x%low))
    else
      side = 0
    end if
  end function side_of

  subroutine pack_result(kind, x, c)
    integer, intent(in) :: kind
    type(wide_number), intent(in) :: x
    integer(int64), intent(inout) :: c(2)
    type(wide_number) :: packed
    integer :: exponent
    call pack_wide(kind, x, c(1), c(2))
    if (x%class /= c_finite) return
    exponent = x%exponent + bias
    if (exponent < 1) then
      call unpack_wide(kind, c(1), c(2), packed)
      if (packed%high /= x%high .or. packed%low /= x%low) then
        call correct_direction(kind, x, c)
        call raise(ior(underflow, inexact))
      end if
    else if (iand(ishft(c(2), merge(0, -48, kind == 10)), int(infinite, int64)) == infinite) then
      call correct_direction(kind, x, c)
      call raise(ior(overflow, inexact))
    else if (merge(x%low, iand(x%low, 32767_int64), kind == 10) /= 0) then
      call correct_direction(kind, x, c)
    end if
  end subroutine pack_result

  subroutine operate(operation, kind, c, b, a)       ! c = a + b
    integer, intent(in) :: operation, kind
    integer(int64), intent(in) :: b(2), a(2)
    integer(int64), intent(inout) :: c(2)
    if (kind /= 16) then
      call operate_exactly(operation, kind, c, b, a)
    else if (operation == o_add) then
      call add_r16(0, c, b, a)
    else if (operation == o_subtract) then
      call add_r16(1, c, b, a)
    else if (operation == o_multiply) then
      call multiply_r16(c, b, a)
    else
      call divide_r16(c, b, a)
    end if
  end subroutine operate

  !> For all numbers and directions
  subroutine operate_exactly(operation, kind, c, b, a)
    integer, intent(in) :: operation, kind
    integer(int64), intent(in) :: b(2), a(2)
    integer(int64), intent(inout) :: c(2)
    type(wide_number) :: x, y, z
    call unpack_wide(kind, a(1), a(2), x)
    call unpack_wide(kind, b(1), b(2), y)
    select case (operation)
    case (o_add)
      call add_numbers(x, y, z)
    case (o_subtract)
      y%is_negative = .not. y%is_negative
      call add_numbers(x, y, z)
    case (o_multiply)
      call multiply_numbers(x, y, z)
    case default
      call divide_numbers(x, y, z)
    end select
    if (z%class == c_zero .and. operation <= o_subtract .and. (x%is_negative .neqv. y%is_negative)) z%is_negative = rounds_down()
    if (z%class == c_nan .and. x%class /= c_nan .and. y%class /= c_nan) call raise(invalid)
    if (z%class == c_infinite .and. x%class /= c_infinite .and. y%class /= c_infinite) call raise(divided_by_zero)
    call pack_result(kind, z, c)
  end subroutine operate_exactly

  ! ------ Kind 16. Fractions have 128 bits in two parts. What lies behind them is 1 in the last bit. Only what programs rarely
  ! need is a branch: signs, order and the first bit of a result change from one number to the next

  !> c = a + b, or a - b if turn is 1
  subroutine add_r16(turn, c, b, a)
    integer, intent(in) :: turn
    integer(int64), intent(in) :: b(2), a(2)
    integer(int64), intent(inout) :: c(2)
    integer(int64) :: x_high, x_low, y_high, y_low, high, low, mask, change, lost, sign_bit
    integer :: exponent, other, places, empty
    x_high = a(2)
    x_low = a(1)
    y_high = ieor(b(2), ishft(int(turn, int64), 63))
    y_low = b(1)
    high = iand(x_high, without_sign)
    low = iand(y_high, without_sign)
    mask = -merge(1_int64, 0_int64, high < low)
    if (high == low) mask = -merge(1_int64, 0_int64, blt(x_low, y_low))
    change = iand(ieor(x_high, y_high), mask)        ! x becomes the larger one
    x_high = ieor(x_high, change)
    y_high = ieor(y_high, change)
    change = iand(ieor(x_low, y_low), mask)
    x_low = ieor(x_low, change)
    y_low = ieor(y_low, change)
    exponent = int(iand(shiftr(x_high, 48), 32767_int64))
    other = int(iand(shiftr(y_high, 48), 32767_int64))
    if (exponent == infinite .or. other == 0) then
      if (exponent /= infinite .and. exponent /= 0 .and. ior(iand(y_high, without_sign), y_low) == 0) then
        c(1) = x_low                                 ! and 0
        c(2) = x_high
      else if (ior(iand(x_high, without_sign), x_low) == 0) then     ! y is not larger: 0 + 0
        c(1) = 0
        c(2) = iand(x_high, y_high)
        if (x_high /= y_high) c(2) = merge(top_bit, 0_int64, rounds_down())
      else
        call operate_exactly(o_add + turn, 16, c, b, a)
      end if
      return
    end if
    sign_bit = iand(x_high, top_bit)
    mask = shifta(ieor(x_high, y_high), 63)
    x_high = ior(two_62, ior(iand(shiftl(x_high, 14), two_62 - 1), shiftr(x_low, 50)))         ! the first bit stays free
    x_low = shiftl(x_low, 14)
    y_high = ior(two_62, ior(iand(shiftl(y_high, 14), two_62 - 1), shiftr(y_low, 50)))
    y_low = shiftl(y_low, 14)
    places = exponent - other
    if (places < 64) then
      places = iand(places, 63)
      lost = shiftl(shiftl(y_low, 1), ieor(places, 63))
      y_low = ior(shiftr(y_low, places), shiftl(shiftl(y_high, 1), ieor(places, 63)))
      y_high = shiftr(y_high, places)
    else if (places < 128) then
      places = iand(places, 63)
      lost = ior(y_low, shiftl(shiftl(y_high, 1), ieor(places, 63)))
      y_low = shiftr(y_high, places)
      y_high = 0
    else
      lost = 1
      y_low = 0
      y_high = 0
    end if
    y_low = ior(y_low, merge(1_int64, 0_int64, lost /= 0))
    y_low = ieor(y_low, mask) - mask                 ! -y for different signs
    y_high = ieor(y_high, mask) + iand(-mask, merge(1_int64, 0_int64, y_low == 0))
    low = x_low + y_low
    high = x_high + y_high + merge(1_int64, 0_int64, blt(low, x_low))
    if (high == 0) then
      high = low
      low = 0
      exponent = exponent - 64
      if (high == 0) then                            ! a - a
        c(1) = 0
        c(2) = merge(top_bit, 0_int64, rounds_down())
        return
      end if
    end if
    empty = iand(leadz(high), 63)
    high = ior(shiftl(high, empty), shiftr(shiftr(low, 1), ieor(empty, 63)))
    low = shiftl(low, empty)
    exponent = exponent + 1 - empty
    if (exponent < 1 .or. exponent > 32765) then
      call operate_exactly(o_add + turn, 16, c, b, a)
    else
      call finish(high, low, exponent, sign_bit, c)
    end if
  end subroutine add_r16

  subroutine multiply_r16(c, b, a)                   ! c = a b
    integer(int64), intent(in) :: b(2), a(2)
    integer(int64), intent(inout) :: c(2)
    integer(int64) :: x_high, x_low, y_high, y_low, high, low, sign_bit, last, first_row, second_row, sum, more, carry
    integer :: exponent, other, empty
    exponent = int(iand(shiftr(a(2), 48), 32767_int64))
    other = int(iand(shiftr(b(2), 48), 32767_int64))
    sign_bit = iand(ieor(a(2), b(2)), top_bit)
    if (exponent == 0 .or. other == 0 .or. exponent == infinite .or. other == infinite) then
      if (exponent /= infinite .and. other /= infinite .and. (ior(iand(a(2), without_sign), a(1)) == 0 .or. &
                                                              ior(iand(b(2), without_sign), b(1)) == 0)) then
        c(1) = 0
        c(2) = sign_bit
      else
        call operate_exactly(o_multiply, 16, c, b, a)
      end if
      return
    end if
    x_high = ior(top_bit, ior(shiftl(a(2), 15), shiftr(a(1), 49)))
    x_low = shiftl(a(1), 15)
    y_high = ior(top_bit, ior(shiftl(b(2), 15), shiftr(b(1), 49)))
    y_low = shiftl(b(1), 15)
    last = x_low*y_low                               ! the four products, each with two parts
    first_row = x_low*y_high
    second_row = x_high*y_low
    sum = first_row + second_row
    carry = merge(1_int64, 0_int64, blt(sum, first_row))
    more = sum + high_product_i8(x_low, y_low)
    carry = carry + merge(1_int64, 0_int64, blt(more, sum))
    last = ior(last, more)
    first_row = high_product_i8(x_low, y_high)
    low = x_high*y_high
    sum = first_row + high_product_i8(x_high, y_low)
    high = high_product_i8(x_high, y_high) + merge(1_int64, 0_int64, blt(sum, first_row))
    more = sum + low
    high = high + merge(1_int64, 0_int64, blt(more, sum))
    low = more + carry
    high = high + merge(1_int64, 0_int64, blt(low, more))
    low = ior(low, merge(1_int64, 0_int64, last /= 0))
    empty = int(ieor(shiftr(high, 63), 1_int64))
    high = shiftl(high, empty) + iand(shiftr(low, 63), int(empty, int64))
    low = shiftl(low, empty)
    exponent = exponent + other - bias + 1 - empty
    if (exponent < 1 .or. exponent > 32765) then
      call operate_exactly(o_multiply, 16, c, b, a)
    else
      call finish(high, low, exponent, sign_bit, c)
    end if
  end subroutine multiply_r16

  !> c = a/b. The quotient with 126 bits is off by less than 40 units. Where the rounding could depend on them, and for exact
  !> quotients, the slower way finds all bits
  subroutine divide_r16(c, b, a)
    integer(int64), intent(in) :: b(2), a(2)
    integer(int64), intent(inout) :: c(2)
    integer(int64) :: x_high, x_low, y_high, y_low, high, low, sign_bit, inverse, first, rest, rest_high, product, next
    integer :: exponent, other, empty
    exponent = int(iand(shiftr(a(2), 48), 32767_int64))
    other = int(iand(shiftr(b(2), 48), 32767_int64))
    if (exponent == 0 .or. other == 0 .or. exponent == infinite .or. other == infinite) then
      call operate_exactly(o_divide, 16, c, b, a)
      return
    end if
    sign_bit = iand(ieor(a(2), b(2)), top_bit)
    exponent = exponent - other + bias
    if (ior(b(1), iand(b(2), two_48 - 1)) == 0 .and. exponent > 0 .and. exponent < infinite) then
      c(1) = a(1)                                    ! a power of 2
      c(2) = ior(sign_bit, ior(shiftl(int(exponent, int64), 48), iand(a(2), two_48 - 1)))
      return
    end if
    x_high = ior(top_bit, ior(shiftl(a(2), 15), shiftr(a(1), 49)))             ! 2**128 x with x from 1/2 to 1
    x_low = shiftl(a(1), 15)
    y_high = ior(top_bit, ior(shiftl(b(2), 15), shiftr(b(1), 49)))
    y_low = shiftl(b(1), 15)
    first = int(two_to_114/real(shiftr(y_high, 11), real64), int64)            ! 2**61/y with 52 bits
    low = first*y_high                               ! rest: 2**114 (1 - first y/2**61)
    rest = shiftl(two_61 - high_product_i8(first, y_high) - merge(1_int64, 0_int64, low /= 0), 53)
    rest = ior(rest, shiftr(-low, 11))
    inverse = 2*first + shifta(high_product_i8(first, rest) - iand(first, shifta(rest, 63)), 49)         ! 2**62/y
    first = high_product_i8(x_high, inverse)         ! 2**62 x/y
    low = first*y_low                                ! rest: 2**123 (x - first y/2**62), from three parts with 64 bits
    product = first*y_high
    high = product + high_product_i8(first, y_low)
    rest_high = high_product_i8(first, y_high) + merge(1_int64, 0_int64, blt(high, product))
    next = shiftl(x_low, 62)
    product = ior(shiftr(x_low, 2), shiftl(x_high, 62))
    rest = product - high
    rest_high = shiftr(x_high, 2) - rest_high - merge(1_int64, 0_int64, blt(product, high))
    low = merge(1_int64, 0_int64, blt(next, low))
    rest_high = rest_high - iand(low, merge(1_int64, 0_int64, rest == 0))
    rest = rest - low
    rest = ior(shiftl(rest_high, 61), shiftr(rest, 3))
    next = high_product_i8(inverse, rest) - iand(inverse, shifta(rest, 63))
    high = first + shifta(next, 59)
    low = ior(shiftl(next, 5), shiftr(inverse*rest, 59))
    empty = iand(leadz(high), 63)
    high = ior(shiftl(high, empty), shiftr(shiftr(low, 1), ieor(empty, 63)))
    low = shiftl(low, empty)
    exponent = exponent + 1 - empty
    if (abs(iand(low, 16383_int64) - 8192) > 7936) then
      exponent = exponent - 1 + empty
      call divide_parts(shiftr(x_high, 6), iand(ior(shiftl(x_high, 52), shiftr(x_low, 12)), two_58 - 1), &
                        shiftr(y_high, 6), iand(ior(shiftl(y_high, 52), shiftr(y_low, 12)), two_58 - 1), high, low, exponent)
      high = ior(shiftl(high, 6), shiftr(low, 52))
      low = shiftl(low, 12)
    end if
    if (exponent < 1 .or. exponent > 32765) then
      call operate_exactly(o_divide, 16, c, b, a)
    else
      call finish(high, low, exponent, sign_bit, c)
    end if
  end subroutine divide_r16

  !> 1 if the order of a and b is one of those in orders, which has a bit for each: 1: a < b, 2: a = b, 4: a > b, 8: one of them
  !> is no number
  function compare_r16(orders, b, a) result(answer)
    integer, intent(in) :: orders
    integer(int64), intent(in) :: b(2), a(2)
    integer :: answer, order
    integer(int64) :: x_high, x_low, y_high, y_low, mask
    if (iand(a(2), without_sign) + merge(1_int64, 0_int64, a(1) /= 0) > infinite*two_48 .or. &
        iand(b(2), without_sign) + merge(1_int64, 0_int64, b(1) /= 0) > infinite*two_48) then
      order = 3
    else
      mask = shifta(a(2), 63)                        ! integers with two parts in the same order, the same for 0 and -0
      x_low = ieor(a(1), mask) - mask
      x_high = ieor(a(2), iand(mask, without_sign)) + iand(-mask, merge(1_int64, 0_int64, x_low == 0))
      mask = shifta(b(2), 63)
      y_low = ieor(b(1), mask) - mask
      y_high = ieor(b(2), iand(mask, without_sign)) + iand(-mask, merge(1_int64, 0_int64, y_low == 0))
      if (x_high == y_high) then
        x_high = ieor(x_low, top_bit)
        y_high = ieor(y_low, top_bit)
      end if
      order = 1 + merge(1, 0, x_high > y_high) - merge(1, 0, x_high < y_high)
    end if
    answer = iand(shiftr(orders, order), 1)
  end function compare_r16

  !> Rounds a fraction whose first bit is 1
  subroutine finish(high_bits, low_bits, exponent, sign_bit, c)
    integer(int64), intent(in) :: high_bits, low_bits, sign_bit
    integer, intent(in) :: exponent
    integer(int64), intent(inout) :: c(2)
    integer(int64) :: high, low, rest, up
    rest = iand(low_bits, 32767_int64)
    low = ior(shiftr(low_bits, 15), shiftl(high_bits, 49))
    high = shiftr(high_bits, 15)
    if (rest /= 0) then
      if ((one + little) - (one - little) == 0) then
        up = shiftr(rest + 16383 + iand(low, 1_int64), 15)           ! to the nearest one, that with an even last bit between two
      else
        up = merge(1, 0, is_outwards(direction(), sign_bit /= 0))
      end if
      low = low + up
      if (low == 0) high = high + up                 ! may reach the next exponent
    end if
    c(1) = low
    c(2) = ior(high + shiftl(int(exponent - 1, int64), 48), sign_bit)
  end subroutine finish

  !> Four digits with 29 bits. The rest a - root**2 stands in the limbs of rest, the lowest one first, and may be negative for a
  !> digit that is too large
  subroutine root_directly(a, c)                     ! a: a positive number of the usual form
    integer(int64), intent(in) :: a(2)
    integer(int64), intent(inout) :: c(2)
    integer(int64) :: next(0:3), rest(0:6), part(0:3), high, low, t, digit
    integer :: exponent, i, k
    real(real64) :: half_inverse, number
    exponent = int(ishft(a(2), -48))
    high = ior(ishft(ior(iand(a(2), two_48 - 1), two_48), 9), ishft(a(1), -55))
    low = iand(ishft(a(1), 3), two_58 - 1)
    if (iand(exponent, 1) == 1) then                 ! an even power of 2
      low = ior(ishft(low, -1), ishft(iand(high, 1_int64), 57))
      high = ishft(high, -1)
    end if
    exponent = ishft(exponent + iand(exponent, 1) - 1 + bias, -1)
    next(3) = ishft(high, -29)
    next(2) = iand(high, two_29 - 1)
    next(1) = ishft(low, -29)
    next(0) = iand(low, two_29 - 1)
    number = sqrt(real(high, real64))
    half_inverse = 0.5_real64/number
    do k = 0, 3
      part(k) = 0
    end do
    do k = 0, 6
      rest(k) = 0
    end do
    part(0) = int(number, int64)
    rest(0) = high - part(0)*part(0)
    rest(1) = ishft(rest(0) + two_62, -29) - two_33
    rest(0) = iand(rest(0), two_29 - 1)
    do i = 1, 3
      number = real(rest(i), real64)*536870912.0_real64 + real(rest(i - 1), real64)
      if (i > 1) number = number + real(rest(i - 2), real64)/536870912.0_real64
      digit = int(number*536870912.0_real64*half_inverse, int64)
      do k = i, 0, -1                                ! two limbs of a follow
        rest(k + 2) = rest(k)
      end do
      rest(1) = 0
      rest(0) = 0
      if (i == 1) rest(1) = next(1)
      if (i == 1) rest(0) = next(0)
      t = 0
      do k = 0, i + 2                                ! minus (2 root 2**29 + digit) digit
        t = t + rest(k)
        if (k == 0) t = t - digit*digit
        if (k > 0 .and. k <= i) t = t - 2*part(k - 1)*digit
        if (k == i + 2) exit
        rest(k) = iand(t, two_29 - 1)
        t = ishft(t + two_62, -29) - two_33
      end do
      rest(i + 1) = rest(i + 1) + t*two_29           ! the first limb has the sign
      t = digit
      do k = 0, i - 1
        digit = part(k)
        part(k) = iand(t, two_29 - 1)
        t = digit + ishft(t + two_62, -29) - two_33
      end do
      part(i) = t
    end do
    low = part(1)*two_29 + part(0)
    high = part(3)*two_29 + part(2)
    if (rest(4) < 0) low = low - 1
    t = merge(0, 1, ior(ior(rest(0), rest(1)), ior(ior(rest(2), rest(3)), rest(4))) == 0)
    if (rest(4) >= 0) then                           ! (root + 1)**2 may still fit
      rest(0) = rest(0) - 1
      do k = 0, 3
        rest(k) = rest(k) - 2*part(k)
        rest(k + 1) = rest(k + 1) + ishft(rest(k) + two_62, -29) - two_33
        rest(k) = iand(rest(k), two_29 - 1)
      end do
      if (rest(4) >= 0) low = low + 1
      if (rest(4) == 0 .and. ior(ior(rest(0), rest(1)), ior(rest(2), rest(3))) == 0) t = 0
    end if
    high = high + ishft(low + two_62, -58) - 16
    low = ior(iand(low, two_58 - 1), t)
    call finish(ior(shiftl(high, 6), shiftr(low, 52)), shiftl(low, 12), exponent, 0_int64, c)
  end subroutine root_directly

  !> Four digits with 29 bits, each from an estimate with 53 bits. One that is too large by 1 leaves a negative rest
  subroutine divide_parts(a_high, a_low, b_high, b_low, high, low, exponent)
    integer(int64), intent(in) :: a_high, a_low, b_high, b_low
    integer(int64), intent(out) :: high, low
    integer, intent(inout) :: exponent
    integer(int64) :: r0, r1, r2, r3, b0, b1, b2, b3, digits(4), digit, factor, t
    real(real64) :: inverse
    integer :: i
    r0 = iand(a_low, two_29 - 1)
    r1 = ishft(a_low, -29)
    r2 = iand(a_high, two_29 - 1)
    r3 = ishft(a_high, -29)
    b0 = iand(b_low, two_29 - 1)
    b1 = ishft(b_low, -29)
    b2 = iand(b_high, two_29 - 1)
    b3 = ishft(b_high, -29)
    inverse = 536870912.0_real64/real(b_high, real64)
    factor = two_29/2
    if (a_high < b_high .or. (a_high == b_high .and. a_low < b_low)) then
      factor = two_29                                ! the first digit then has 29 bits, too
      exponent = exponent - 1
    end if
    do i = 1, 4
      digit = int(real(r3*two_29 + r2, real64)*inverse*(real(factor, real64)/536870912.0_real64), int64)
      digits(i) = digit
      t = r0*factor - digit*b0
      r0 = iand(t, two_29 - 1)
      t = ishft(t + two_62, -29) - two_33 + r1*factor - digit*b1
      r1 = iand(t, two_29 - 1)
      t = ishft(t + two_62, -29) - two_33 + r2*factor - digit*b2
      r2 = iand(t, two_29 - 1)
      r3 = ishft(t + two_62, -29) - two_33 + r3*factor - digit*b3
      factor = two_29
    end do
    low = digits(3)*two_29 + digits(4)
    t = 1                                            ! the rest is not 0
    if (r3 < 0) then
      low = low - 1
    else
      if (r3 > b3 .or. (r3 == b3 .and. (r2 > b2 .or. (r2 == b2 .and. (r1 > b1 .or. (r1 == b1 .and. r0 >= b0)))))) then
        low = low + 1
        r0 = ieor(r0, b0) + ieor(r1, b1) + ieor(r2, b2) + ieor(r3, b3)
        r1 = 0
        r2 = 0
        r3 = 0
      end if
      if (ior(ior(r0, r1), ior(r2, r3)) == 0) t = 0
    end if
    high = digits(1)*two_29 + digits(2) + ishft(low + two_62, -58) - 16
    low = iand(low, two_58 - 1)
    low = ior(low, t)
  end subroutine divide_parts

  function holds(operation, order) result(answer)
    integer, intent(in) :: operation, order          ! order: 2 if one is no number
    integer :: answer
    logical :: is_true
    select case (operation)
    case (o_equal)
      is_true = order == 0
    case (o_not_equal)
      is_true = order /= 0
    case (o_less)
      is_true = order == -1
    case (o_less_equal)
      is_true = order <= 0
    case (o_greater)
      is_true = order == 1
    case default
      is_true = order == 0 .or. order == 1
    end select
    answer = merge(1, 0, is_true)
  end function holds

  function compare(operation, kind, b, a) result(answer)
    integer, intent(in) :: operation, kind
    integer(int64), intent(in) :: b(2), a(2)
    integer :: answer
    integer, parameter :: orders(o_equal:o_greater_equal) = [2, 13, 1, 3, 4, 6]
    type(wide_number) :: x, y
    if (kind == 16) then
      answer = compare_r16(orders(operation), b, a)
      return
    end if
    call unpack_wide(kind, a(1), a(2), x)
    call unpack_wide(kind, b(1), b(2), y)
    answer = holds(operation, compare_numbers(x, y))
  end function compare

  subroutine change_sign(kind, c, a)
    integer, intent(in) :: kind
    integer(int64), intent(in) :: a(2)
    integer(int64), intent(inout) :: c(2)
    c(1) = a(1)
    c(2) = ieor(a(2), ishft(1_int64, merge(15, 63, kind == 10)))
  end subroutine change_sign

  subroutine root(kind, c, a)
    integer, intent(in) :: kind
    integer(int64), intent(in) :: a(2)
    integer(int64), intent(inout) :: c(2)
    type(wide_number) :: x, z
    if (kind == 16 .and. a(2) >= two_48 .and. a(2) < infinite*two_48) then
      call root_directly(a, c)
      return
    end if
    call unpack_wide(kind, a(1), a(2), x)
    call root_of_number(x, z)
    if (z%class == c_nan .and. x%class /= c_nan) call raise(invalid)
    call pack_result(kind, z, c)
  end subroutine root

  subroutine from_real(kind, c, a)
    integer, intent(in) :: kind
    real(real64), intent(in) :: a
    integer(int64), intent(inout) :: c(2)
    type(wide_number) :: x
    integer(int64) :: bits, exponent
    bits = transfer(a, bits)
    exponent = iand(ishft(bits, -52), 2047_int64)
    if (kind == 16 .and. exponent > 0 .and. exponent < 2047) then
      c(1) = ishft(bits, 60)
      c(2) = ior(iand(bits, top_bit), ior(ishft(exponent + 15360, 48), iand(ishft(bits, -4), two_48 - 1)))
      return
    end if
    call unpack_short(8, bits, x)
    call pack_wide(kind, x, c(1), c(2))
  end subroutine from_real

  subroutine to_real(kind, to, bits, a)              ! to: kind 4 or 8, whose bits the result has
    integer, intent(in) :: kind, to
    integer(int64), intent(in) :: a(2)
    integer(int64), intent(inout) :: bits
    type(wide_number) :: x, packed
    integer(int64) :: exponent, rest
    integer :: way, side
    logical :: is_up
    exponent = iand(ishft(a(2), -48), 32767_int64) - 15360
    if (kind == 16 .and. to == 8 .and. exponent > 0 .and. exponent < 2046) then
      rest = iand(a(1), two_57*8 - 1)
      bits = ior(ishft(exponent, 52), ior(ishft(iand(a(2), two_48 - 1), 4), ishft(a(1), -60)))
      is_up = rest > two_57*4 .or. (rest == two_57*4 .and. iand(bits, 1_int64) == 1)
      if (rest /= 0) then
        way = direction()
        if (way > 0) is_up = is_outwards(way, a(2) < 0)
      end if
      if (is_up) bits = bits + 1
      bits = ior(bits, iand(a(2), top_bit))
      return
    end if
    call unpack_wide(kind, a(1), a(2), x)
    call pack_short(to, x, bits)
    if (x%class /= c_finite) return
    call unpack_short(to, bits, packed)
    side = side_of(packed, x)
    if (side /= 0) then
      way = direction()
      if (way > 0 .and. (is_outwards(way, x%is_negative) .neqv. side > 0)) bits = bits - side        ! the sign is another bit
    end if
    if (packed%class == c_infinite) then
      call raise(ior(overflow, inexact))
    else if (packed%high /= x%high .or. x%low /= 0) then
      call raise(inexact)
      if (x%exponent < merge(-126, -1022, to == 4)) call raise(underflow)
    end if
  end subroutine to_real

  subroutine from_integer(kind, c, a)
    integer, intent(in) :: kind
    integer(int64), intent(in) :: a
    integer(int64), intent(inout) :: c(2)
    type(wide_number) :: x
    integer(int64) :: number
    integer :: places
    if (kind == 16 .and. a /= 0 .and. a /= top_bit) then
      number = abs(a)
      places = leadz(number)
      number = ishft(number, places)                 ! its first bit is that before the point
      c(1) = ishft(number, 49)
      c(2) = ior(iand(a, top_bit), ior(ishft(int(bias + 63 - places, int64), 48), iand(ishft(number, -15), two_48 - 1)))
      return
    end if
    call number_of_integer(shifta(a, 63), a, x)
    call pack_wide(kind, x, c(1), c(2))
  end subroutine from_integer

  function to_integer(kind, a) result(value)         ! kind -16: of kind 16 to an integer with at most 32 bits
    integer, intent(in) :: kind
    integer(int64), intent(in) :: a(2)
    integer(int64) :: value, high
    integer :: exponent
    type(wide_number) :: x
    exponent = int(iand(ishft(a(2), -48), 32767_int64)) - bias
    if (abs(kind) == 16 .and. exponent < 63) then
      value = 0
      if (exponent < 0) return
      high = ior(iand(a(2), two_48 - 1), two_48)
      value = ishft(high, exponent - 48)
      if (exponent > 48) value = ior(value, ishft(a(1), exponent - 112))
      if (a(2) < 0) value = -value
      if (kind < 0) value = max(min(value, 2147483647_int64), -2147483648_int64)
      return
    end if
    if (abs(kind) == 16) then                        ! too large: the last number with this sign, as in libgcc
      value = huge(value)
      if (kind < 0) value = 2147483647
      if (a(2) < 0) value = -value - 1
      return
    end if
    call unpack_wide(kind, a(1), a(2), x)
    call integer_of_number(x, high, value)
    if (high /= shifta(value, 63)) value = -huge(value) - 1      ! as the processor does
  end function to_integer

  subroutine change_kind(kind, to, c, a)
    integer, intent(in) :: kind, to
    integer(int64), intent(in) :: a(2)
    integer(int64), intent(inout) :: c(2)
    type(wide_number) :: x
    call unpack_wide(kind, a(1), a(2), x)
    call pack_result(to, x, c)
  end subroutine change_kind

  ! ------ Integers. a(1) has the lower half

  pure function sum_of(a, b) result(sum)             ! without the bit that has no place
    integer(int64), intent(in) :: a, b
    integer(int64) :: sum, low
    low = iand(a, low_half) + iand(b, low_half)
    sum = ior(ishft(ishft(a, -32) + ishft(b, -32) + ishft(low, -32), 32), iand(low, low_half))
  end function sum_of

  pure function is_below(a, b) result(answer)        ! as numbers without a sign
    integer(int64), intent(in) :: a, b
    logical :: answer
    answer = ieor(a, ishft(1_int64, 63)) < ieor(b, ishft(1_int64, 63))
  end function is_below

  pure function long_sum(a, b) result(c)
    integer(int64), intent(in) :: a(2), b(2)
    integer(int64) :: c(2)
    c(1) = sum_of(a(1), b(1))
    c(2) = sum_of(a(2), b(2))
    if (is_below(c(1), a(1))) c(2) = sum_of(c(2), 1_int64)
  end function long_sum

  pure function negated(a) result(c)
    integer(int64), intent(in) :: a(2)
    integer(int64) :: c(2)
    c = long_sum(not(a), [1_int64, 0_int64])
  end function negated

  pure function long_product(a, b) result(c)
    integer(int64), intent(in) :: a(2), b(2)
    integer(int64) :: c(2), x(0:3), y(0:3), z(0:4), part
    integer :: i, k
    do i = 0, 3
      x(i) = ibits(a(shiftr(i, 1) + 1), 32*iand(i, 1), 32)
      y(i) = ibits(b(shiftr(i, 1) + 1), 32*iand(i, 1), 32)
    end do
    z = 0
    do i = 0, 3
      do k = 0, 3 - i
        ! the product of two halves in two steps, because it can have 64 bits
        part = x(i)*iand(y(k), 65535_int64)
        z(i + k) = z(i + k) + iand(part, low_half)
        z(i + k + 1) = z(i + k + 1) + ishft(part, -32)
        part = x(i)*ishft(y(k), -16)
        z(i + k) = z(i + k) + iand(ishft(part, 16), low_half)
        z(i + k + 1) = z(i + k + 1) + ishft(part, -16)
      end do
    end do
    do i = 0, 3
      z(i + 1) = z(i + 1) + ishft(z(i), -32)
      z(i) = iand(z(i), low_half)
    end do
    c(1) = ior(z(0), ishft(z(1), 32))
    c(2) = ior(z(2), ishft(z(3), 32))
  end function long_product

  pure subroutine long_divide(a, b, quotient, rest)  ! towards 0
    integer(int64), intent(in) :: a(2), b(2)
    integer(int64), intent(out) :: quotient(2), rest(2)
    integer(int64) :: x(2), y(2)
    x = a
    y = b
    if (a(2) < 0) x = negated(a)
    if (b(2) < 0) y = negated(b)
    call divide_bits(x, y, quotient, rest)
    if (a(2) < 0 .neqv. b(2) < 0) quotient = negated(quotient)
    if (a(2) < 0) rest = negated(rest)
  end subroutine long_divide

  pure subroutine divide_bits(a, y, quotient, rest)  ! without sign
    integer(int64), intent(in) :: a(2), y(2)
    integer(int64), intent(out) :: quotient(2), rest(2)
    integer(int64) :: x(2)
    integer :: i
    logical :: is_out
    x = a
    rest = 0
    do i = 1, 128
      is_out = rest(2) < 0
      rest(2) = ior(ishft(rest(2), 1), ishft(rest(1), -63))
      rest(1) = ior(ishft(rest(1), 1), ishft(x(2), -63))
      x(2) = ior(ishft(x(2), 1), ishft(x(1), -63))
      x(1) = ishft(x(1), 1)
      if (is_out .or. .not. (is_below(rest(2), y(2)) .or. (rest(2) == y(2) .and. is_below(rest(1), y(1))))) then
        rest = long_sum(rest, negated(y))
        x(1) = ior(x(1), 1_int64)
      end if
    end do
    quotient = x
  end subroutine divide_bits

  subroutine operate_long(operation, c, b, a)
    integer, intent(in) :: operation
    integer(int64), intent(in) :: b(2), a(2)
    integer(int64), intent(inout) :: c(2)
    integer(int64) :: x(2), y(2), quotient(2), rest(2)
    x = a
    y = b
    select case (abs(operation))
    case (o_add)
      c = long_sum(x, y)
    case (o_subtract)
      c = long_sum(x, negated(y))
    case (o_multiply)
      c = long_product(x, y)
    case (o_divide, o_remainder)
      if (all(y == 0)) x(1) = x(1)/y(1)              ! stops as for other integers
      if (operation > 0) call long_divide(x, y, quotient, rest)
      if (operation < 0) call divide_bits(x, y, quotient, rest)          ! without sign
      c = quotient
      if (abs(operation) == o_remainder) c = rest
    case (o_and)
      c = iand(x, y)
    case (o_or)
      c = ior(x, y)
    case default
      c = ieor(x, y)
    end select
  end subroutine operate_long

  subroutine negate_long(c, a)
    integer(int64), intent(in) :: a(2)
    integer(int64), intent(inout) :: c(2)
    integer(int64) :: x(2)
    x = a
    c = negated(x)
  end subroutine negate_long

  subroutine shift_long(operation, is_signed, c, count, a)       ! is_signed = 0: a shift to the right fills with zeros
    integer, intent(in) :: operation, is_signed, count
    integer(int64), intent(in) :: a(2)
    integer(int64), intent(inout) :: c(2)
    integer(int64) :: x(2), fill
    integer :: places
    x = a
    places = iand(count, 127)
    if (operation == o_shift_left) then
      if (places >= 64) c = [0_int64, ishft(x(1), places - 64)]
      if (places < 64) c = [ishft(x(1), places), ior(ishft(x(2), places), ishft(x(1), places - 64))]
      return
    end if
    fill = 0
    if (is_signed /= 0) fill = shifta(x(2), 63)
    if (places >= 64) c = [ior(ishft(x(2), 64 - places), ishft(fill, 128 - places)), fill]
    if (places < 64) c = [ior(ishft(x(1), -places), ishft(x(2), 64 - places)), ior(ishft(x(2), -places), ishft(fill, 64 - places))]
  end subroutine shift_long

  function compare_long(operation, b, a) result(answer)
    integer, intent(in) :: operation
    integer(int64), intent(in) :: b(2), a(2)
    integer :: answer, order
    order = 0
    if (a(2) < b(2) .or. (a(2) == b(2) .and. is_below(a(1), b(1)))) order = -1
    if (a(2) > b(2) .or. (a(2) == b(2) .and. is_below(b(1), a(1)))) order = 1
    if (operation < 0 .and. (a(2) < 0 .neqv. b(2) < 0)) order = -order   ! numbers without sign
    answer = holds(abs(operation), order)
  end function compare_long

  subroutine long_from_integer(c, a)
    integer(int64), intent(in) :: a
    integer(int64), intent(inout) :: c(2)
    c = [a, shifta(a, 63)]
  end subroutine long_from_integer

  subroutine long_from_real(c, a)
    real(real64), intent(in) :: a
    integer(int64), intent(inout) :: c(2)
    type(wide_number) :: x
    call unpack_short(8, transfer(a, 0_int64), x)
    call integer_of_number(x, c(2), c(1))
  end subroutine long_from_real

  subroutine long_to_real(to, bits, a)
    integer, intent(in) :: to
    integer(int64), intent(in) :: a(2)
    integer(int64), intent(inout) :: bits
    type(wide_number) :: x
    call read_long_number(to < 0, a(2), a(1), x)
    call pack_short(abs(to), x, bits)
  end subroutine long_to_real

  !> Whether an integer does not fit into a type: base 1 integer, 2 real. A negative kind has no sign
  function is_integer_out(a, from, base, to, round) result(answer)
    integer(int64), intent(in) :: a(2)
    integer, intent(in) :: from, base, to, round
    integer :: answer
    type(wide_number) :: x
    logical :: is_negative, is_out
    is_negative = from > 0 .and. a(2) < 0
    is_out = round < 0                               ! never: an integer has nothing to round
    if (base == 1) then
      if (is_negative) then
        is_out = to < 0
        if (to > 0 .and. to < 8) is_out = a(2) /= -1 .or. a(1) < -ishft(1_int64, 8*to - 1)
        if (to == 8) is_out = a(2) /= -1 .or. a(1) >= 0
      else if (to < 0) then
        if (to > -16) is_out = a(2) /= 0
        if (to > -8 .and. .not. is_out) is_out = ishft(a(1), 8*to) /= 0
      else
        if (to < 16) is_out = a(2) /= 0 .or. a(1) < 0
        if (to < 8 .and. .not. is_out) is_out = ishft(a(1), 1 - 8*to) /= 0
        if (to == 16) is_out = a(2) < 0
      end if
    else
      call read_long_number(from < 0, a(2), a(1), x)
      is_out = is_above_largest(x, to)
    end if
    answer = 0
    if (is_out) answer = 1
  end function is_integer_out

  !> The same for a real number of kind 16, which is cut or rounded to an integer
  function is_real_out(a, base, to, round) result(answer)
    integer(int64), intent(in) :: a(2)
    integer, intent(in) :: base, to, round
    integer :: answer
    type(wide_number) :: x, half, sum
    integer :: bits
    logical :: is_out
    call unpack_wide(16, a(1), a(2), x)
    if (base /= 1) then
      is_out = is_above_largest(x, to)
    else if (x%class /= c_finite) then
      is_out = x%class /= c_zero
    else
      if (round /= 0) then
        half = x
        half%exponent = -1
        half%high = ishft(1_int64, 63)
        half%low = 0
        call add_numbers(x, half, sum)
        x = sum
      end if
      bits = 8*abs(to)
      if (x%exponent < 0) then
        is_out = .false.
      else if (to < 0) then
        is_out = x%is_negative .or. x%exponent >= bits
      else
        is_out = x%exponent >= bits - 1
        if (x%is_negative .and. x%exponent == bits - 1) then       ! cut to the smallest number?
          bits = min(bits, 64)
          is_out = iand(ishft(x%high, bits - 64), low_bits(bits - 1)) /= 0 .or. to == 16 .and. x%low /= 0
        end if
      end if
    end if
    answer = 0
    if (is_out) answer = 1
  end function is_real_out

  function is_above_largest(x, kind) result(answer)  ! of a real kind
    type(wide_number), intent(in) :: x
    integer, intent(in) :: kind
    logical :: answer
    integer :: exponent, digits
    exponent = 16383
    if (kind == 4) exponent = 127
    if (kind == 8) exponent = 1023
    digits = 113
    if (kind == 4) digits = 24
    if (kind == 8) digits = 53
    if (kind == 10) digits = 64
    answer = .false.
    if (x%class /= c_finite) return
    answer = x%exponent > exponent
    if (x%exponent /= exponent) return               ! above the largest one if a bit behind its last digit is there
    if (digits <= 64) then
      if (ior(x%high, low_bits(64 - digits)) == -1) answer = iand(x%high, low_bits(64 - digits)) /= 0 .or. x%low /= 0
    end if
  end function is_above_largest

  function low_bits(count) result(bits)
    integer, intent(in) :: count
    integer(int64) :: bits
    bits = 0
    if (count > 0) bits = ishft(1_int64, count) - 1
  end function low_bits

  subroutine read_long_number(is_unsigned, high, low, x)
    logical, intent(in) :: is_unsigned
    integer(int64), intent(in) :: high, low
    type(wide_number), intent(out) :: x
    if (is_unsigned .and. high < 0) then             ! half of it, whose last bit stands for all that are lost
      call number_of_integer(ishft(high, -1), ior(ior(ishft(low, -1), ishft(high, 63)), iand(low, 1_int64)), x)
      x%exponent = x%exponent + 1
    else
      call number_of_integer(high, low, x)
    end if
  end subroutine read_long_number

  subroutine long_from_wide(kind, c, a)
    integer, intent(in) :: kind
    integer(int64), intent(in) :: a(2)
    integer(int64), intent(inout) :: c(2)
    type(wide_number) :: x
    call unpack_wide(abs(kind), a(1), a(2), x)
    if (kind < 0 .and. x%class == c_finite .and. x%exponent == 127 .and. .not. x%is_negative) then  ! no sign: one bit more
      c(1) = x%low
      c(2) = x%high
    else
      call integer_of_number(x, c(2), c(1))
    end if
  end subroutine long_from_wide

  subroutine long_to_wide(kind, c, a)
    integer, intent(in) :: kind
    integer(int64), intent(in) :: a(2)
    integer(int64), intent(inout) :: c(2)
    type(wide_number) :: x
    call read_long_number(kind < 0, a(2), a(1), x)
    call pack_wide(abs(kind), x, c(1), c(2))
  end subroutine long_to_wide
  ! ------ Real numbers with 16 bits

  function half_bits(x) result(bits)                 ! of the nearest one, that with an even last bit between two
    real(real32), intent(in) :: x
    integer(int32) :: bits
    integer(int32), parameter :: infinity = 2139095040, too_large = 1199566848, normal = 947912704, half = 1056964608
    integer(int32) :: sign, a
    bits = transfer(x, bits)
    sign = iand(ishft(bits, -16), 32768)
    a = iand(bits, 2147483647)
    if (a > infinity) then
      bits = 32256
    else if (a >= too_large) then
      bits = 31744
    else if (a < normal) then                        ! the sum has the last bit of the smallest numbers
      bits = transfer(transfer(a, x) + 0.5_real32, bits) - half
    else
      a = a - 939524096
      bits = ishft(a + 4095 + iand(ishft(a, -13), 1), -13)
    end if
    bits = ior(bits, sign)
  end function half_bits

  function half_number(bits) result(x)
    integer(int32), intent(in) :: bits
    real(real32) :: x
    real(real32), parameter :: scale = 2.0_real32**112
    integer(int32) :: a
    a = ishft(iand(bits, 32767), 13)
    x = transfer(a, x)*scale
    if (iand(bits, 31744) == 31744) x = transfer(ior(a, 2139095040), x)
    a = ior(transfer(x, a), ishft(iand(bits, 32768), 16))
    x = transfer(a, x)
  end function half_number

  function rounded_to_half(x) result(y)
    real(real32), intent(in) :: x
    real(real32) :: y
    y = half_number(half_bits(x))
  end function rounded_to_half

  function half_of_double(x) result(y)
    real(real64), intent(in) :: x
    real(real32) :: y
    integer(int32) :: bits
    y = real(x, real32)
    bits = transfer(y, bits)
    if (real(y, real64) /= x .and. x == x .and. iand(bits, 1) == 0) then       ! not exactly between two, or it is rounded twice
      if (abs(real(y, real64)) > abs(x)) bits = bits - 1
      if (abs(real(y, real64)) < abs(x)) bits = bits + 1
      y = transfer(bits, y)
    end if
    y = rounded_to_half(y)
  end function half_of_double

end module fortrt_wide
