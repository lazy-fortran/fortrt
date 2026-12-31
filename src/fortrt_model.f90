!> The parts of a real number: fraction, exponent, neighbours. For real32 only those stand here whose result depends on the kind.
module fortrt_model
  use, intrinsic :: iso_fortran_env, only: int32, int64, real32, real64, iostat_end, iostat_eor
  use, intrinsic :: iso_c_binding, only: c_ptr
  implicit none
  private
  public :: exponent_r8, fraction_r8, scale_r8, set_exponent_r8, spacing_r4, spacing_r2, rrspacing_r2, nearest_r2
  public :: spacing_r8, rrspacing_r4, rrspacing_r8, nearest_r4, &
            nearest_r8, mvbits_i8, isnan_r8, maskl_i8, maskr_i8, dshiftl_i8, dshiftr_i8, selected_real_kind_any, &
                selected_real_kind_without_10, selected_int_kind_any, &
            selected_logical_kind_any, selected_char_kind_t, is_iostat_end_any, is_iostat_eor_any, c_associated_any

contains

  pure elemental function exponent_r8(x) result(e)   ! x = fraction 2**e with 1/2 <= abs(fraction) < 1
    real(real64), intent(in) :: x
    integer :: e
    e = int(iand(shiftr(transfer(x, 0_int64), 52), 2047_int64)) - 1022
    if (e == 1025) e = huge(e)                       ! infinite or not a number
    if (e > -1022) return
    e = 0
    if (abs(x) > 0) e = int(iand(shiftr(transfer(x*2.0_real64**60, 0_int64), 52), 2047_int64)) - 1082
  end function exponent_r8

  pure elemental function fraction_r8(x) result(f)
    real(real64), intent(in) :: x
    real(real64) :: f
    f = x
    if (.not. abs(x) <= huge(x)) f = (x - x)/(x - x)
    if (abs(x) <= huge(x) .and. abs(x) > 0) f = scale_r8(x, -int(exponent_r8(x), int64))
  end function fraction_r8

  pure elemental function power_of_two(n) result(p)  ! for normal results
    integer(int64), intent(in) :: n
    real(real64) :: p
    p = transfer(shiftl(n + 1023, 52), p)
  end function power_of_two

  pure elemental function scale_r8(x, i) result(y)
    real(real64), intent(in) :: x
    integer(int64), intent(in) :: i
    real(real64) :: y
    integer(int64) :: n, step
    y = x
    n = max(-2200_int64, min(i, 2200_int64))
    do while (n < -1000 .and. exponent_r8(y) + n < -960 .and. exponent_r8(y) > -900)      ! only the last step may round
      step = max(n, -900_int64 - exponent_r8(y))
      if (step == 0) exit
      y = y*power_of_two(max(step, -1000_int64))
      n = n - max(step, -1000_int64)
    end do
    do while (n /= 0)
      step = max(-1022_int64, min(n, 1023_int64))
      y = y*power_of_two(step)
      n = n - step
    end do
  end function scale_r8

  pure elemental function set_exponent_r8(x, i) result(y)
    real(real64), intent(in) :: x
    integer(int64), intent(in) :: i
    real(real64) :: y
    y = scale_r8(fraction_r8(x), i)
  end function set_exponent_r8

  pure elemental function spacing_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = x - x                                        ! not a number without a division, which would raise invalid for each x
    if (.not. abs(x) <= huge(x)) return
    y = tiny(x)
    if (abs(x) > 0 .and. exponent_r8(x) - 53 > -1022) y = scale_r8(1.0_real64, int(exponent_r8(x) - 53, int64))
  end function spacing_r8

  pure elemental function spacing_r4(x) result(y)
    real(real32), intent(in) :: x
    real(real32) :: y
    real(real64) :: long
    long = x
    y = x - x                                        ! not a number without a division, which would raise invalid for each x
    if (.not. abs(x) <= huge(x)) return
    y = tiny(x)
    if (abs(x) > 0 .and. exponent_r8(long) - 24 > -126) y = real(scale_r8(1.0_real64, int(exponent_r8(long) - 24, int64)), real32)
  end function spacing_r4

  pure elemental function rrspacing_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = abs(fraction_r8(x))*2.0_real64**53
  end function rrspacing_r8

  pure elemental function rrspacing_r4(x) result(y)
    real(real32), intent(in) :: x
    real(real32) :: y
    y = real(abs(fraction_r8(real(x, real64)))*2.0_real64**24, real32)
  end function rrspacing_r4

  !> The next number in the direction of s
  pure elemental function nearest_r8(x, s) result(y)
    real(real64), intent(in) :: x, s
    real(real64) :: y
    integer(int64) :: bits
    if (abs(x) <= 0) then
      y = sign(transfer(1_int64, x), s)
    else if (.not. x == x) then
      y = x
    else if (abs(x) > huge(x) .and. (x > 0 .eqv. sign(1.0_real64, s) > 0)) then
      y = x
    else
      bits = transfer(x, bits)
      y = transfer(bits + merge(1, -1, x > 0 .eqv. sign(1.0_real64, s) > 0), x)
    end if
  end function nearest_r8

  pure elemental function nearest_r4(x, s) result(y)
    real(real32), intent(in) :: x
    real(real64), intent(in) :: s
    real(real32) :: y
    integer(int32) :: bits
    if (abs(x) <= 0) then
      y = sign(transfer(1_int32, x), real(sign(1.0_real64, s), real32))
    else if (.not. x == x) then
      y = x
    else if (abs(x) > huge(x) .and. (x > 0 .eqv. sign(1.0_real64, s) > 0)) then
      y = x
    else
      bits = transfer(x, bits)
      y = transfer(bits + merge(1, -1, x > 0 .eqv. sign(1.0_real64, s) > 0), x)
    end if
  end function nearest_r4

  ! Of a number with 2 bytes, which stands here with 4

  pure elemental function spacing_r2(x) result(y)
    real(real32), intent(in) :: x
    real(real32) :: y
    y = x - x
    if (.not. abs(x) <= 65504) return
    y = max(spacing_r4(x)*8192, 2.0**(-14))
  end function spacing_r2

  pure elemental function rrspacing_r2(x) result(y)
    real(real32), intent(in) :: x
    real(real32) :: y
    y = rrspacing_r4(x)/8192
  end function rrspacing_r2

  pure elemental function nearest_r2(x, s) result(y)
    real(real32), intent(in) :: x
    real(real64), intent(in) :: s
    real(real32) :: y
    real(real32) :: step
    y = x
    if (.not. abs(x) <= 65504) return
    step = max(spacing_r4(x)*8192, 2.0**(-24))
    if (abs(x) < 2.0**(-14)) step = 2.0**(-24)
    if (abs(fraction(x)) <= 0.5 .and. abs(x) > 2.0**(-14) .and. (x > 0 .neqv. sign(1.0_real64, s) > 0)) step = step/2
    y = x + sign(step, real(sign(1.0_real64, s), real32))
    if (abs(y) >= 65520) y = sign(transfer(2139095040_int32, y), y)
    if (abs(y) <= 0) y = sign(y, x)
  end function nearest_r2

  pure elemental function isnan_r8(x) result(answer)
    real(real64), intent(in) :: x
    logical :: answer
    answer = .not. x == x
  end function isnan_r8

  pure elemental subroutine mvbits_i8(from, frompos, len, to, topos)
    integer(int64), intent(in) :: from, frompos, len, topos
    integer(int64), intent(inout) :: to
    integer(int64) :: mask
    if (len == 0) return
    mask = -1
    if (len < 64) mask = shiftl(1_int64, int(len)) - 1
    to = ior(iand(to, not(shiftl(mask, int(topos)))), shiftl(iand(shiftr(from, int(frompos)), mask), int(topos)))
  end subroutine mvbits_i8

  ! ------ Bits of integers with a given number of bits

  pure elemental function maskr_i8(i) result(mask)   ! i times 1 at the right
    integer(int64), intent(in) :: i
    integer(int64) :: mask
    mask = -1
    if (i < 64) mask = shiftl(1_int64, int(i)) - 1
  end function maskr_i8

  pure elemental function maskl_i8(i, bits) result(mask)
    integer(int64), intent(in) :: i, bits
    integer(int64) :: mask
    mask = not(maskr_i8(bits - i))
  end function maskl_i8

  pure elemental function dshiftl_i8(i, j, shift, bits) result(k)          ! the left half of i and j one behind the other
    integer(int64), intent(in) :: i, j, shift, bits
    integer(int64) :: k
    k = ior(shiftl_i8(i, shift), shiftr_i8(iand(j, maskr_i8(bits)), bits - shift))
  end function dshiftl_i8

  pure elemental function dshiftr_i8(i, j, shift, bits) result(k)
    integer(int64), intent(in) :: i, j, shift, bits
    integer(int64) :: k
    k = ior(shiftl_i8(i, bits - shift), shiftr_i8(iand(j, maskr_i8(bits)), shift))
  end function dshiftr_i8

  pure elemental function shiftl_i8(i, shift) result(k)
    integer(int64), intent(in) :: i, shift
    integer(int64) :: k
    k = 0
    if (shift < 64) k = shiftl(i, int(shift))
  end function shiftl_i8

  pure elemental function shiftr_i8(i, shift) result(k)
    integer(int64), intent(in) :: i, shift
    integer(int64) :: k
    k = 0
    if (shift < 64) k = shiftr(i, int(shift))
  end function shiftr_i8

  ! ------ Kinds, chosen while the program runs

  pure function selected_real_kind_any(p, r, radix) result(kind)
    integer, intent(in), optional :: p, r, radix
    integer :: kind, digits, range, column
    integer, parameter :: kinds(4) = [4, 8, 10, 16], precisions(4) = [6, 15, 18, 33], ranges(4) = [37, 307, 4931, 4931]
    digits = 0
    range = 0
    if (present(p)) digits = p
    if (present(r)) range = r
    kind = 0
    if (digits > precisions(4)) kind = -1
    if (range > ranges(4)) kind = kind - 2
    if (present(radix)) then
      if (radix /= 2) kind = -5
    end if
    if (kind < 0) return
    do column = 4, 1, -1
      if (precisions(column) >= digits .and. ranges(column) >= range) kind = kinds(column)
    end do
  end function selected_real_kind_any

  pure function selected_real_kind_without_10(p, r, radix) result(kind)          ! as gfortran answers on ARM64
    integer, intent(in), optional :: p, r, radix
    integer :: kind
    kind = selected_real_kind_any(p, r, radix)
    if (kind == 10) kind = 16
  end function selected_real_kind_without_10

  pure function selected_int_kind_any(r) result(kind)
    integer, intent(in) :: r
    integer :: kind, column
    integer, parameter :: ranges(5) = [2, 4, 9, 18, 38]
    kind = -1
    do column = 5, 1, -1
      if (ranges(column) >= r) kind = 2**(column - 1)
    end do
  end function selected_int_kind_any

  pure function selected_logical_kind_any(bits) result(kind)
    integer, intent(in) :: bits
    integer :: kind, column
    kind = -1
    do column = 5, 1, -1
      if (8*2**(column - 1) >= bits) kind = 2**(column - 1)
    end do
  end function selected_logical_kind_any

  pure function selected_char_kind_t(name) result(kind)
    character(*), intent(in) :: name
    integer :: kind, i, c
    character(len(name)) :: small
    do i = 1, len(name)
      c = iachar(name(i:i))
      if (c >= 65 .and. c <= 90) c = c + 32
      small(i:i) = achar(c)
    end do
    kind = -1
    if (small == 'ascii' .or. small == 'default') kind = 1
    if (small == 'iso_10646') kind = 4
  end function selected_char_kind_t

  pure elemental function is_iostat_end_any(i) result(answer)
    integer, intent(in) :: i
    logical :: answer
    answer = i == iostat_end
  end function is_iostat_end_any

  pure elemental function is_iostat_eor_any(i) result(answer)
    integer, intent(in) :: i
    logical :: answer
    answer = i == iostat_eor
  end function is_iostat_eor_any

  pure function c_associated_any(p, q) result(answer)
    type(c_ptr), intent(in) :: p
    type(c_ptr), intent(in), optional :: q
    logical :: answer
    answer = transfer(p, 0_int64) /= 0
    if (.not. present(q)) return
    answer = answer .and. transfer(p, 0_int64) == transfer(q, 0_int64)
  end function c_associated_any

end module fortrt_model
