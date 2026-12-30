!> The functions of ieee_arithmetic for real numbers of kinds 10 and 16. tools/make_wide.f90 writes those behind the line of
!> dashes from fortrt_ieee.f90.
module fortrt_wide_ieee
  use, intrinsic :: iso_fortran_env, only: int64
  use fortrt_ieee, only: choice, class_of, signal_invalid, ieee_get_rounding_mode_any
  use fortrt_wide_functions, only: exponent_r16, scale_r16
  implicit none
  private
  integer, parameter :: r16 = 16, r10 = selected_real_kind(18)         ! as in fortrt_wide_functions
  public :: ieee_class_r10, ieee_class_r16, ieee_value_r10, ieee_value_r16, ieee_is_normal_r10, ieee_is_normal_r16, &
            ieee_is_negative_r16, ieee_signbit_r16, ieee_copy_sign_r16, ieee_fma_r16, ieee_int_r16, ieee_is_finite_r16, &
            ieee_is_nan_r16, ieee_logb_r16, ieee_next_after_r10, ieee_next_after_r16, ieee_next_up_r10, ieee_next_up_r16, &
            ieee_next_down_r10, ieee_next_down_r16, ieee_rem_r16, ieee_rint_r16, ieee_scalb_r16, ieee_unordered_r16, ieee_real_r16
  public :: ieee_max_r16, ieee_max_num_r16, ieee_max_mag_r16, ieee_max_num_mag_r16, ieee_min_r16, ieee_min_num_r16, &
            ieee_min_mag_r16, ieee_min_num_mag_r16
  public :: ieee_quiet_eq_r16, ieee_quiet_ne_r16, ieee_quiet_lt_r16, ieee_quiet_le_r16, ieee_quiet_gt_r16, ieee_quiet_ge_r16, &
            ieee_signaling_eq_r16, ieee_signaling_ne_r16, ieee_signaling_lt_r16, ieee_signaling_le_r16, ieee_signaling_gt_r16, &
            ieee_signaling_ge_r16
  real(r16), parameter :: whole_limit = 2.0_r16**112 ! all larger numbers are integers
  integer(int64), parameter :: first_bit = ishft(1_int64, 63)

contains

  pure function words(x) result(both)                ! the second one has the sign and the exponent
    real(r16), intent(in) :: x
    integer(int64) :: both(2)
    both = transfer(x, both)
  end function words

  pure function short_words(x) result(both)          ! the fraction with its first bit, and the 16 bits in front of it
    real(r10), intent(in) :: x
    integer(int64) :: both(2)
    both = transfer(x, both, 2)
    both(2) = iand(both(2), 65535_int64)
  end function short_words

  elemental function ieee_class_r16(x) result(class)
    real(r16), intent(in) :: x
    type(choice) :: class
    integer(int64) :: both(2), rest
    both = words(x)
    rest = ior(ibits(both(2), 0, 48), ior(iand(both(1), 1_int64), shiftr(both(1), 1)))
    class%number = class_of(both(2) < 0, ibits(both(2), 48, 15), 32767_int64, rest, btest(both(2), 47))
  end function ieee_class_r16

  elemental function ieee_class_r10(x) result(class)
    real(r10), intent(in) :: x
    type(choice) :: class
    integer(int64) :: both(2)
    both = short_words(x)
    class%number = class_of(btest(both(2), 15), ibits(both(2), 0, 15), 32767_int64, ibclr(both(1), 63), btest(both(1), 62))
  end function ieee_class_r10

  elemental function ieee_value_r16(x, class) result(value)
    real(r16), intent(in) :: x
    type(choice), intent(in) :: class
    real(r16) :: value
    integer(int64) :: both(2)
    both = 0
    select case (class%number)
    case (1)
      both(1) = 1
      both(2) = shiftl(32767_int64, 48)
    case (2)
      both(2) = shiftl(65535_int64, 47)
    case (3, 10)
      both(2) = shiftl(32767_int64, 48)
    case (4, 9)
      both(2) = shiftl(16383_int64, 48)
    case (5, 8)
      both(2) = shiftl(1_int64, 47)
    end select
    if (class%number >= 3 .and. class%number <= 6) both(2) = ior(both(2), first_bit)
    value = transfer(both, x)
  end function ieee_value_r16

  elemental function ieee_value_r10(x, class) result(value)
    real(r10), intent(in) :: x
    type(choice), intent(in) :: class
    real(r10) :: value
    integer(int64) :: both(2)
    both = 0
    select case (class%number)
    case (1)
      both(1) = ior(first_bit, 1_int64)
      both(2) = 32767
    case (2)
      both(1) = ior(first_bit, shiftl(1_int64, 62))
      both(2) = 32767
    case (3, 10)
      both(1) = first_bit
      both(2) = 32767
    case (4, 9)
      both(1) = first_bit
      both(2) = 16383
    case (5, 8)
      both(1) = shiftl(1_int64, 62)
    end select
    if (class%number >= 3 .and. class%number <= 6) both(2) = ibset(both(2), 15)
    value = transfer(both, x)
  end function ieee_value_r10

  elemental function ieee_is_negative_r16(x) result(answer)
    real(r16), intent(in) :: x
    logical :: answer
    answer = sign(1.0_r16, x) < 0 .and. x == x
  end function ieee_is_negative_r16

  elemental function ieee_signbit_r16(x) result(answer)
    real(r16), intent(in) :: x
    logical :: answer
    answer = sign(1.0_r16, x) < 0
  end function ieee_signbit_r16

  elemental function ieee_is_normal_r16(x) result(answer)
    real(r16), intent(in) :: x
    logical :: answer
    answer = abs(x) <= huge(x) .and. (abs(x) >= tiny(x) .or. abs(x) <= 0)
  end function ieee_is_normal_r16

  elemental function ieee_is_normal_r10(x) result(answer)
    real(r10), intent(in) :: x
    logical :: answer
    answer = abs(x) <= huge(x) .and. (abs(x) >= tiny(x) .or. abs(x) <= 0)
  end function ieee_is_normal_r10

  elemental function ieee_copy_sign_r16(x, y) result(z)
    real(r16), intent(in) :: x, y
    real(r16) :: z
    z = sign(x, y)
  end function ieee_copy_sign_r16

  ! ------ a*b + c with one rounding, from exact sums and products (T. Dekker, 1971; S. Boldo, G. Melquiond, 2008)

  pure subroutine add_exactly(a, b, high, low)
    real(r16), intent(in) :: a, b
    real(r16), intent(out) :: high, low
    real(r16) :: part
    high = a + b
    part = high - a
    low = (a - (high - part)) + (b - part)
  end subroutine add_exactly

  pure subroutine split(a, high, low)                ! into halves of 56 bits
    real(r16), intent(in) :: a
    real(r16), intent(out) :: high, low
    real(r16) :: c
    c = (2.0_r16**57 + 1)*a
    high = c - (c - a)
    low = a - high
  end subroutine split

  pure subroutine multiply_exactly(a, b, high, low)
    real(r16), intent(in) :: a, b
    real(r16), intent(out) :: high, low
    real(r16) :: a1, a2, b1, b2
    high = a*b
    call split(a, a1, a2)
    call split(b, b1, b2)
    low = ((a1*b1 - high) + a1*b2 + a2*b1) + a2*b2
  end subroutine multiply_exactly

  elemental function ieee_fma_r16(a, b, c) result(x)
    real(r16), intent(in) :: a, b, c
    real(r16) :: x, high, low, sum, rest, above, below, factor
    integer(int64) :: both(2)
    x = a*b + c
    if (.not. (abs(a) <= huge(a) .and. abs(b) <= huge(b) .and. abs(c) <= huge(c)) .or. .not. abs(a) > 0 .or. &
        .not. abs(b) > 0) return
    factor = 1                                       ! that keeps the product and its rest between the limits
    if (abs(a*b) > 1.0e4800_r16 .or. abs(c) > 1.0e4800_r16) factor = scale(1.0_r16, -8000)
    if (abs(a*b) < 1.0e-4800_r16) factor = scale(1.0_r16, 8000)
    if (factor > 1 .and. abs(c) > 1) return
    if (abs(a) > abs(b) .eqv. factor < 1) then       ! the larger one gets smaller, the smaller one larger
      call multiply_exactly(a*factor, b, high, low)
    else
      call multiply_exactly(a, b*factor, high, low)
    end if
    call add_exactly(high, c*factor, sum, rest)
    call add_exactly(low, rest, above, below)
    both = words(above)
    if (abs(below) > 0 .and. .not. btest(both(1), 0)) above = to_odd(above, below)
    x = (sum + above)/factor
  end function ieee_fma_r16

  pure function to_odd(high, low) result(x)          ! the last bit says that the sum is not exact
    real(r16), intent(in) :: high, low
    real(r16) :: x
    x = next(high, merge(1_int64, -1_int64, low > 0))
  end function to_odd

  ! ------ Neighbours

  elemental function next(x, step) result(y)         ! step: 1 upwards, -1 downwards
    real(r16), intent(in) :: x
    integer(int64), intent(in) :: step
    real(r16) :: y
    integer(int64) :: both(2)
    y = x
    if (.not. x == x .or. step*x > huge(x)) return
    both = words(x)
    if (abs(x) <= 0) then
      both(1) = 1
      both(2) = 0
      if (step < 0) both(2) = first_bit
    else if (step*x > 0) then
      both(1) = both(1) + 1
      if (both(1) == 0) both(2) = both(2) + 1
    else
      if (both(1) == 0) both(2) = both(2) - 1
      both(1) = both(1) - 1
    end if
    y = transfer(both, x)
  end function next

  elemental function next_short(x, step) result(y)
    real(r10), intent(in) :: x
    integer(int64), intent(in) :: step
    real(r10) :: y
    integer(int64) :: both(2)
    y = x
    if (.not. x == x .or. step*x > huge(x)) return
    both = short_words(x)
    if (abs(x) <= 0) then
      both(1) = 1
      both(2) = 0
      if (step < 0) both(2) = 32768
    else if (step*x > 0) then
      both(1) = both(1) + 1
      if (both(1) == 0) both = [first_bit, both(2) + 1]
      if (both(1) == first_bit .and. iand(both(2), 32767_int64) == 0) both(2) = both(2) + 1
    else if (both(1) == first_bit .and. iand(both(2), 32767_int64) > 1) then
      both = [-1_int64, both(2) - 1]
    else
      both(1) = both(1) - 1
      if (both(1) > 0 .and. iand(both(2), 32767_int64) == 1) both(2) = both(2) - 1
    end if
    y = transfer(both, x)
  end function next_short

  elemental function ieee_next_up_r10(x) result(y)
    real(r10), intent(in) :: x
    real(r10) :: y
    y = next_short(x, 1_int64)
  end function ieee_next_up_r10

  elemental function ieee_next_down_r10(x) result(y)
    real(r10), intent(in) :: x
    real(r10) :: y
    y = next_short(x, -1_int64)
  end function ieee_next_down_r10

  elemental function ieee_next_after_r10(x, y) result(z)
    real(r10), intent(in) :: x
    real(r16), intent(in) :: y                       ! of any kind
    real(r10) :: z
    z = x
    if (.not. y == y) z = real(y, r10)
    if (x < y) z = next_short(x, 1_int64)
    if (x > y) z = next_short(x, -1_int64)
  end function ieee_next_after_r10

  ! ------ From here on tools/make_wide.f90 writes the functions

  elemental function ieee_is_nan_r16(x) result(answer)
    real(r16), intent(in) :: x
    logical :: answer
    answer = .not. x == x
  end function ieee_is_nan_r16

  elemental function ieee_is_finite_r16(x) result(answer)
    real(r16), intent(in) :: x
    logical :: answer
    answer = abs(x) <= huge(x)
  end function ieee_is_finite_r16

  elemental function ieee_unordered_r16(x, y) result(answer)
    real(r16), intent(in) :: x, y
    logical :: answer
    answer = .not. (x == x .and. y == y)
  end function ieee_unordered_r16

  elemental function ieee_logb_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y
    y = abs(x)*abs(x)
    if (abs(x) <= 0) y = -1/abs(x)
    if (abs(x) <= huge(x) .and. abs(x) > 0) y = exponent_r16(x) - 1
  end function ieee_logb_r16

  elemental function ieee_scalb_r16(x, i) result(y)
    real(r16), intent(in) :: x
    integer(int64), intent(in) :: i
    real(r16) :: y
    y = scale_r16(x, i)
  end function ieee_scalb_r16

  elemental function ieee_next_up_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y
    y = next(x, 1_int64)
  end function ieee_next_up_r16

  elemental function ieee_next_down_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y
    y = next(x, -1_int64)
  end function ieee_next_down_r16

  elemental function ieee_next_after_r16(x, y) result(z)
    real(r16), intent(in) :: x, y
    real(r16) :: z
    z = x
    if (.not. y == y) z = y
    if (x < y) z = next(x, 1_int64)
    if (x > y) z = next(x, -1_int64)
  end function ieee_next_after_r16

  elemental function ieee_rem_r16(x, y) result(r)     ! x - n y with the nearest n, an even one in the middle
    real(r16), intent(in) :: x, y
    real(r16) :: r, half
    logical :: is_odd
    if (.not. abs(x) <= huge(x) .or. .not. abs(y) > 0) then
      r = (x*y)/(x*y)
      return
    end if
    r = abs(x)
    if (abs(y) <= huge(y)/2) then
      r = mod(r, 2*abs(y))
      is_odd = r >= abs(y)
      if (is_odd) r = r - abs(y)
    else
      is_odd = r >= abs(y)
      if (is_odd) r = r - abs(y)
    end if
    half = abs(y) - r                                ! exact, if r is at least half of abs(y)
    if (r > half .or. (r >= half .and. is_odd)) r = -half
    if (x < 0) r = -r
    if (abs(r) <= 0) r = ieee_copy_sign_r16(r, x)
  end function ieee_rem_r16

  elemental function rounded(x, mode) result(y)      ! to an integer number, whatever the mode of the processor is
    real(r16), intent(in) :: x
    integer(int64), intent(in) :: mode
    real(r16) :: y, rest
    y = x
    if (.not. abs(x) < whole_limit) return
    y = aint(x)
    rest = abs(x - y)
    select case (mode)
    case (1)
      if (rest > 0.5_r16 .or. (rest >= 0.5_r16 .and. mod(abs(y), 2.0_r16) >= 1)) y = y + sign(1.0_r16, x)
    case (3)
      if (rest > 0 .and. x > 0) y = y + 1
    case (4)
      if (rest > 0 .and. x < 0) y = y - 1
    case (5)
      if (rest >= 0.5_r16) y = y + sign(1.0_r16, x)
    end select
    y = ieee_copy_sign_r16(y, x)
  end function rounded

  function ieee_rint_r16(x, round) result(y)
    real(r16), intent(in) :: x
    type(choice), intent(in), optional :: round
    real(r16) :: y
    type(choice) :: mode
    if (present(round)) then
      y = rounded(x, round%number)
    else
      call ieee_get_rounding_mode_any(mode)
      y = rounded(x, mode%number)
    end if
  end function ieee_rint_r16

  elemental function ieee_int_r16(a, round) result(i)
    real(r16), intent(in) :: a
    type(choice), intent(in) :: round
    integer(int64) :: i
    i = int(rounded(a, round%number), int64)
  end function ieee_int_r16

  elemental function ieee_real_r16(a) result(x)
    real(r16), intent(in) :: a
    real(r16) :: x
    x = a
  end function ieee_real_r16

  ! ------ The larger and the smaller number. With num a value that is not a number is left out, with mag the size decides

  elemental function larger(x, y, leaves_nan, is_size) result(z)
    real(r16), intent(in) :: x, y
    logical, intent(in) :: leaves_nan, is_size
    real(r16) :: z
    z = x
    if (.not. x == x) then
      if (leaves_nan) z = y
    else if (.not. y == y) then
      if (.not. leaves_nan) z = y
    else if (is_size .and. (abs(y) > abs(x) .or. abs(y) < abs(x))) then
      if (abs(y) > abs(x)) z = y
    else if (y > x .or. (y >= x .and. ieee_signbit_r16(x))) then
      z = y
    end if
  end function larger

  elemental function ieee_max_r16(x, y) result(z)
    real(r16), intent(in) :: x, y
    real(r16) :: z
    z = larger(x, y, .false., .false.)
  end function ieee_max_r16

  elemental function ieee_max_num_r16(x, y) result(z)
    real(r16), intent(in) :: x, y
    real(r16) :: z
    z = larger(x, y, .true., .false.)
  end function ieee_max_num_r16

  elemental function ieee_max_mag_r16(x, y) result(z)
    real(r16), intent(in) :: x, y
    real(r16) :: z
    z = larger(x, y, .false., .true.)
  end function ieee_max_mag_r16

  elemental function ieee_max_num_mag_r16(x, y) result(z)
    real(r16), intent(in) :: x, y
    real(r16) :: z
    z = larger(x, y, .true., .true.)
  end function ieee_max_num_mag_r16

  elemental function smaller(x, y, leaves_nan, is_size) result(z)
    real(r16), intent(in) :: x, y
    logical, intent(in) :: leaves_nan, is_size
    real(r16) :: z
    if (is_size .and. (abs(x) > abs(y) .or. abs(x) < abs(y))) then
      z = x
      if (abs(y) < abs(x)) z = y
    else
      z = -larger(-x, -y, leaves_nan, .false.)
    end if
  end function smaller

  elemental function ieee_min_r16(x, y) result(z)
    real(r16), intent(in) :: x, y
    real(r16) :: z
    z = smaller(x, y, .false., .false.)
  end function ieee_min_r16

  elemental function ieee_min_num_r16(x, y) result(z)
    real(r16), intent(in) :: x, y
    real(r16) :: z
    z = smaller(x, y, .true., .false.)
  end function ieee_min_num_r16

  elemental function ieee_min_mag_r16(x, y) result(z)
    real(r16), intent(in) :: x, y
    real(r16) :: z
    z = smaller(x, y, .false., .true.)
  end function ieee_min_mag_r16

  elemental function ieee_min_num_mag_r16(x, y) result(z)
    real(r16), intent(in) :: x, y
    real(r16) :: z
    z = smaller(x, y, .true., .true.)
  end function ieee_min_num_mag_r16

  ! ------ Comparisons. The signaling ones set a flag if one side is not a number

  elemental function ieee_quiet_eq_r16(x, y) result(answer)
    real(r16), intent(in) :: x, y
    logical :: answer
    answer = x == y
  end function ieee_quiet_eq_r16

  elemental function ieee_quiet_ne_r16(x, y) result(answer)
    real(r16), intent(in) :: x, y
    logical :: answer
    answer = .not. x == y
  end function ieee_quiet_ne_r16

  elemental function ieee_quiet_lt_r16(x, y) result(answer)
    real(r16), intent(in) :: x, y
    logical :: answer
    answer = x < y
  end function ieee_quiet_lt_r16

  elemental function ieee_quiet_le_r16(x, y) result(answer)
    real(r16), intent(in) :: x, y
    logical :: answer
    answer = x <= y
  end function ieee_quiet_le_r16

  elemental function ieee_quiet_gt_r16(x, y) result(answer)
    real(r16), intent(in) :: x, y
    logical :: answer
    answer = x > y
  end function ieee_quiet_gt_r16

  elemental function ieee_quiet_ge_r16(x, y) result(answer)
    real(r16), intent(in) :: x, y
    logical :: answer
    answer = x >= y
  end function ieee_quiet_ge_r16

  function ieee_signaling_eq_r16(x, y) result(answer)
    real(r16), intent(in) :: x, y
    logical :: answer
    answer = ieee_quiet_eq_r16(x, y)
    if (ieee_unordered_r16(x, y)) call signal_invalid()
  end function ieee_signaling_eq_r16

  function ieee_signaling_ne_r16(x, y) result(answer)
    real(r16), intent(in) :: x, y
    logical :: answer
    answer = ieee_quiet_ne_r16(x, y)
    if (ieee_unordered_r16(x, y)) call signal_invalid()
  end function ieee_signaling_ne_r16

  function ieee_signaling_lt_r16(x, y) result(answer)
    real(r16), intent(in) :: x, y
    logical :: answer
    answer = ieee_quiet_lt_r16(x, y)
    if (ieee_unordered_r16(x, y)) call signal_invalid()
  end function ieee_signaling_lt_r16

  function ieee_signaling_le_r16(x, y) result(answer)
    real(r16), intent(in) :: x, y
    logical :: answer
    answer = ieee_quiet_le_r16(x, y)
    if (ieee_unordered_r16(x, y)) call signal_invalid()
  end function ieee_signaling_le_r16

  function ieee_signaling_gt_r16(x, y) result(answer)
    real(r16), intent(in) :: x, y
    logical :: answer
    answer = ieee_quiet_gt_r16(x, y)
    if (ieee_unordered_r16(x, y)) call signal_invalid()
  end function ieee_signaling_gt_r16

  function ieee_signaling_ge_r16(x, y) result(answer)
    real(r16), intent(in) :: x, y
    logical :: answer
    answer = ieee_quiet_ge_r16(x, y)
    if (ieee_unordered_r16(x, y)) call signal_invalid()
  end function ieee_signaling_ge_r16

end module fortrt_wide_ieee
