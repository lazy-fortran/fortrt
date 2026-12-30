!> Operations of the compiler with numbers that have 16 bytes: real numbers of the kinds 10 and 16, see fortrt_wide_numbers,
!> and integers of the kind 16. operation is the number that it has in ffc (src/ir.f90).
module fortrt_wide
  use, intrinsic :: iso_fortran_env, only: int64, real64
  use fortrt_wide_numbers, only: wide_number, unpack_wide, pack_wide, unpack_short, pack_short, add_numbers, &
                                 multiply_numbers, divide_numbers, root_of_number, compare_numbers, number_of_integer, &
                                 integer_of_number, c_finite, c_zero, c_infinite, c_nan
  implicit none
  private
  public :: operate, compare, change_sign, root, from_real, to_real, from_integer, to_integer, change_kind, &
            operate_long, negate_long, shift_long, compare_long, long_from_real, long_to_real, long_from_wide, &
            long_to_wide, long_from_integer, is_integer_out, is_real_out

  integer, parameter :: o_add = 16, o_subtract = 17, o_multiply = 18, o_divide = 19, o_remainder = 20
  integer, parameter :: o_and = 21, o_or = 22, o_xor = 23, o_shift_left = 24, o_shift_right = 25
  integer, parameter :: o_equal = 27, o_not_equal = 28, o_less = 29, o_less_equal = 30, o_greater = 31, o_greater_equal = 32
  integer(int64), parameter :: low_half = 4294967295_int64
  ! Bits of the state of the processor's own real numbers, which holds the flags of these numbers too
  integer(int64), parameter :: invalid = 1, divided_by_zero = 4, overflow = 8, underflow = 16, inexact = 32
  integer, parameter :: bias = 16383, infinite = 32767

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

  subroutine pack_result(kind, x, c)
    integer, intent(in) :: kind
    type(wide_number), intent(in) :: x
    integer(int64), intent(inout) :: c(2)
    type(wide_number) :: packed
    real(real64), volatile :: large
    integer :: exponent
    call pack_wide(kind, x, c(1), c(2))
    if (x%class /= c_finite) return
    exponent = x%exponent + bias
    if (exponent < 1) then
      call unpack_wide(kind, c(1), c(2), packed)
      if (packed%high /= x%high .or. packed%low /= x%low) call raise(ior(underflow, inexact))
    else if (iand(ishft(c(2), merge(0, -48, kind == 10)), int(infinite, int64)) == infinite) then
      call raise(ior(overflow, inexact))
    else if (merge(x%low, iand(x%low, 32767_int64), kind == 10) /= 0) then
      large = 1                                      ! the processor raises inexact here, quicker than raise does
      large = large + 2.0_real64**(-60)
    end if
  end subroutine pack_result

  subroutine operate(operation, kind, c, b, a)       ! c = a + b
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
    if (z%class == c_nan .and. x%class /= c_nan .and. y%class /= c_nan) call raise(invalid)
    if (z%class == c_infinite .and. x%class /= c_infinite .and. y%class /= c_infinite) call raise(divided_by_zero)
    call pack_result(kind, z, c)
  end subroutine operate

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
    type(wide_number) :: x, y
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
    call unpack_short(8, transfer(a, 0_int64), x)
    call pack_wide(kind, x, c(1), c(2))
  end subroutine from_real

  subroutine to_real(kind, to, bits, a)              ! to: kind 4 or 8, whose bits the result has
    integer, intent(in) :: kind, to
    integer(int64), intent(in) :: a(2)
    integer(int64), intent(inout) :: bits
    type(wide_number) :: x, packed
    call unpack_wide(kind, a(1), a(2), x)
    call pack_short(to, x, bits)
    if (x%class /= c_finite) return
    call unpack_short(to, bits, packed)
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
    call number_of_integer(shifta(a, 63), a, x)
    call pack_wide(kind, x, c(1), c(2))
  end subroutine from_integer

  function to_integer(kind, a) result(value)
    integer, intent(in) :: kind
    integer(int64), intent(in) :: a(2)
    integer(int64) :: value, high
    type(wide_number) :: x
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
    call pack_wide(to, x, c(1), c(2))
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
end module fortrt_wide
