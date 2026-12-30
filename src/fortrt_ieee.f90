!> The procedures of the modules ieee_exceptions and ieee_arithmetic (Fortran 2023, 17).
module fortrt_ieee
  use, intrinsic :: iso_fortran_env, only: int32, int64, real32, real64
  use fortrt_model, only: exponent_r8, scale_r8, selected_real_kind_any, selected_real_kind_without_10
  use fortrt_pairs, only: pair, exact_sum, exact_product
  use fortrt_boxes, only: fortrt_box
  implicit none
  private

  type, public :: choice                             !! a flag, a rounding mode, a class or a state: 8 bytes as in the front end
    integer(int64) :: number
  end type choice

  interface
    subroutine fortrt_get_float_state(state)         ! MXCSR of x86-64. Bit 16, if set before, stays when the processor never halts
      import :: int64
      integer(int64), intent(inout) :: state
    end subroutine fortrt_get_float_state
    subroutine fortrt_set_float_state(state)
      import :: int64
      integer(int64), intent(inout) :: state
    end subroutine fortrt_set_float_state
  end interface

  public :: ieee_get_flag_any, ieee_set_flag_any, ieee_get_halting_mode_any, ieee_set_halting_mode_any, ieee_get_status_any, &
            ieee_set_status_any, ieee_get_modes_any, ieee_set_modes_any, ieee_support_flag_any, ieee_support_halting_any, &
            ieee_get_rounding_mode_any, ieee_set_rounding_mode_any, ieee_get_underflow_mode_any, ieee_set_underflow_mode_any, &
            ieee_support_rounding_any
  public :: ieee_class_r4, ieee_class_r8, ieee_value_r4, ieee_value_r8, ieee_copy_sign_r8, ieee_fma_r4, ieee_fma_r8, ieee_int_r8, &
            ieee_is_finite_r8, ieee_is_nan_r8, ieee_is_negative_r8, ieee_is_normal_r4, ieee_is_normal_r8, ieee_logb_r8, &
            ieee_next_after_r4, ieee_next_after_r8, ieee_next_up_r4, ieee_next_up_r8, ieee_next_down_r4, ieee_next_down_r8, &
            ieee_rem_r8, ieee_rint_r8, ieee_scalb_r8, ieee_signbit_r8, ieee_unordered_r8, ieee_real_r8, ieee_real_i8
  public :: ieee_max_r8, ieee_max_num_r8, ieee_max_mag_r8, ieee_max_num_mag_r8, ieee_min_r8, ieee_min_num_r8, ieee_min_mag_r8, &
            ieee_min_num_mag_r8
  public :: ieee_quiet_eq_r8, ieee_quiet_ne_r8, ieee_quiet_lt_r8, ieee_quiet_le_r8, ieee_quiet_gt_r8, ieee_quiet_ge_r8, &
            ieee_signaling_eq_r8, ieee_signaling_ne_r8, ieee_signaling_lt_r8, ieee_signaling_le_r8, ieee_signaling_gt_r8, &
            ieee_signaling_ge_r8
  public :: signal_invalid, class_of                 ! for fortrt_wide_ieee
  public :: ieee_support_datatype_any, ieee_support_denormal_any, ieee_support_divide_any, ieee_support_inf_any, &
            ieee_support_io_any, ieee_support_nan_any, ieee_support_sqrt_any, ieee_support_standard_any, &
            ieee_support_subnormal_any, ieee_support_underflow_control_any, ieee_selected_real_kind_any, &
            ieee_selected_real_kind_without_10

  ! Positions of the flags in the state. The numbers of the choices are their places in the table of the front end
  integer, parameter :: flag_bit(5) = [0, 3, 2, 4, 5]            ! invalid, overflow, divide by zero, underflow, inexact
  integer, parameter :: mask_distance = 7, invalid = 1
  integer, parameter :: rounding_bits(6) = [0, 3, 2, 1, 0, 0]    ! nearest, to zero, up, down, away, other
  integer, parameter :: rounding_first = 13, flush_bit = 15
  integer, parameter :: signaling_nan = 1, quiet_nan = 2, negative_inf = 3, negative_normal = 4, negative_subnormal = 5, &
                        negative_zero = 6, positive_zero = 7, positive_subnormal = 8, positive_normal = 9, positive_inf = 10
  integer(int64), parameter :: sign64 = ishft(1_int64, 63), infinity64 = ishft(2047_int64, 52), quiet64 = ishft(1_int64, 51)
  real(real64), parameter :: whole_limit = 2.0_real64**52                  ! all larger numbers are integers

contains

  pure function ieee_selected_real_kind_any(p, r, radix) result(kind)      ! all kinds are of IEEE 754
    integer, intent(in), optional :: p, r, radix
    integer :: kind
    kind = selected_real_kind_any(p, r, radix)
  end function ieee_selected_real_kind_any

  pure function ieee_selected_real_kind_without_10(p, r, radix) result(kind)
    integer, intent(in), optional :: p, r, radix
    integer :: kind
    kind = selected_real_kind_without_10(p, r, radix)
  end function ieee_selected_real_kind_without_10

  function state() result(bits)
    integer(int64) :: bits
    bits = 0
    call fortrt_get_float_state(bits)
  end function state

  subroutine set_state(bits)
    integer(int64), intent(in) :: bits
    integer(int64) :: copy
    copy = bits
    call fortrt_set_float_state(copy)
  end subroutine set_state

  subroutine set_bit(at, is_set)
    integer, intent(in) :: at
    logical, intent(in) :: is_set
    if (is_set) call set_state(ibset(state(), at))
    if (.not. is_set) call set_state(ibclr(state(), at))
  end subroutine set_bit

  ! ------ Flags and modes

  subroutine ieee_get_flag_any(flag, flag_value)
    type(choice), intent(in) :: flag
    logical, intent(out) :: flag_value
    flag_value = btest(state(), flag_bit(flag%number))
  end subroutine ieee_get_flag_any

  subroutine ieee_set_flag_any(flag, flag_value)
    type(choice), intent(in) :: flag
    logical, intent(in) :: flag_value
    logical :: ends
    call set_bit(flag_bit(flag%number), flag_value)
    ends = .not. btest(state(), flag_bit(flag%number) + mask_distance)
    if (flag_value .and. ends) call signal(int(flag%number))
  end subroutine ieee_set_flag_any

  subroutine signal_invalid()
    call ieee_set_flag_any(choice(invalid), .true.)
  end subroutine signal_invalid

  subroutine signal(flag)                            ! by an operation, which then ends the program
    integer, intent(in) :: flag
    real(real64), volatile :: x, y
    x = 0
    y = 1
    if (flag == invalid) y = 0
    if (flag == 2 .or. flag == 4) x = tiny(x)
    if (flag == 2) y = tiny(y)/huge(y)
    if (flag == 4) y = x*x
    if (flag == 5) x = 3
    y = y/x
  end subroutine signal

  subroutine ieee_get_halting_mode_any(flag, halting)
    type(choice), intent(in) :: flag
    logical, intent(out) :: halting
    halting = .not. btest(state(), flag_bit(flag%number) + mask_distance)
  end subroutine ieee_get_halting_mode_any

  subroutine ieee_set_halting_mode_any(flag, halting)
    type(choice), intent(in) :: flag
    logical, intent(in) :: halting
    call set_bit(flag_bit(flag%number) + mask_distance, .not. halting)
  end subroutine ieee_set_halting_mode_any

  subroutine ieee_get_status_any(status_value)
    type(choice), intent(out) :: status_value
    status_value%number = state()
  end subroutine ieee_get_status_any

  subroutine ieee_set_status_any(status_value)
    type(choice), intent(in) :: status_value
    call set_state(status_value%number)
  end subroutine ieee_set_status_any

  subroutine ieee_get_modes_any(modes)
    type(choice), intent(out) :: modes
    modes%number = iand(state(), not(63_int64))
  end subroutine ieee_get_modes_any

  subroutine ieee_set_modes_any(modes)
    type(choice), intent(in) :: modes
    call set_state(ior(iand(state(), 63_int64), modes%number))
  end subroutine ieee_set_modes_any

  subroutine ieee_get_rounding_mode_any(round_value, radix)
    type(choice), intent(out) :: round_value
    integer, intent(in), optional :: radix
    integer :: bits, i
    bits = int(ibits(state(), rounding_first, 2))
    if (present(radix)) then
      if (radix == 10) bits = 0
    end if
    do i = 4, 1, -1
      if (rounding_bits(i) == bits) round_value%number = i
    end do
  end subroutine ieee_get_rounding_mode_any

  subroutine ieee_set_rounding_mode_any(round_value, radix)
    type(choice), intent(in) :: round_value
    integer, intent(in), optional :: radix
    integer(int64) :: bits
    if (present(radix)) then
      if (radix == 10) return
    end if
    bits = state()
    call mvbits(int(rounding_bits(round_value%number), int64), 0, 2, bits, rounding_first)
    call set_state(bits)
  end subroutine ieee_set_rounding_mode_any

  subroutine ieee_get_underflow_mode_any(gradual)
    logical, intent(out) :: gradual
    gradual = .not. btest(state(), flush_bit)
  end subroutine ieee_get_underflow_mode_any

  subroutine ieee_set_underflow_mode_any(gradual)
    logical, intent(in) :: gradual
    call set_bit(flush_bit, .not. gradual)
  end subroutine ieee_set_underflow_mode_any

  ! ------ Classes and values

  pure elemental function class_of(is_negative, exponent, most, rest, is_quiet) result(number)
    logical, intent(in) :: is_negative, is_quiet
    integer(int64), intent(in) :: exponent, most, rest
    integer(int64) :: number
    number = positive_normal
    if (exponent == 0) number = positive_subnormal
    if (exponent == 0 .and. rest == 0) number = positive_zero
    if (exponent == most) number = positive_inf
    if (is_negative) number = negative_inf + positive_inf - number
    if (exponent /= most .or. rest == 0) return
    number = signaling_nan
    if (is_quiet) number = quiet_nan
  end function class_of

  elemental function ieee_class_r8(x) result(class)
    real(real64), intent(in) :: x
    type(choice) :: class
    integer(int64) :: bits
    bits = transfer(x, bits)
    class%number = class_of(bits < 0, ibits(bits, 52, 11), 2047_int64, ibits(bits, 0, 52), btest(bits, 51))
  end function ieee_class_r8

  elemental function ieee_class_r4(x) result(class)
    real(real32), intent(in) :: x
    type(choice) :: class
    integer(int32) :: bits
    bits = transfer(x, bits)
    class%number = class_of(bits < 0, int(ibits(bits, 23, 8), int64), 255_int64, int(ibits(bits, 0, 23), int64), btest(bits, 22))
  end function ieee_class_r4

  elemental function ieee_value_r8(x, class) result(value)
    real(real64), intent(in) :: x
    type(choice), intent(in) :: class
    real(real64) :: value
    integer(int64) :: bits
    bits = 0
    select case (class%number)
    case (signaling_nan)
      bits = infinity64 + quiet64/2                    ! as the C library of gcc
    case (quiet_nan)
      bits = infinity64 + quiet64
    case (negative_inf, positive_inf)
      bits = infinity64
    case (negative_normal, positive_normal)
      bits = ishft(1023_int64, 52)
    case (negative_subnormal, positive_subnormal)
      bits = quiet64
    end select
    if (class%number >= negative_inf .and. class%number <= negative_zero) bits = ior(bits, sign64)
    value = transfer(bits, x)
  end function ieee_value_r8

  elemental function ieee_value_r4(x, class) result(value)
    real(real32), intent(in) :: x
    type(choice), intent(in) :: class
    real(real32) :: value
    integer(int32) :: bits
    bits = 0
    select case (class%number)
    case (signaling_nan)
      bits = 2141192192
    case (quiet_nan)
      bits = 2143289344
    case (negative_inf, positive_inf)
      bits = 2139095040
    case (negative_normal, positive_normal)
      bits = 1065353216
    case (negative_subnormal, positive_subnormal)
      bits = 4194304
    end select
    if (class%number >= negative_inf .and. class%number <= negative_zero) bits = ibset(bits, 31)
    value = transfer(bits, x)
  end function ieee_value_r4

  elemental function ieee_is_negative_r8(x) result(answer)
    real(real64), intent(in) :: x
    logical :: answer
    answer = transfer(x, 0_int64) < 0 .and. x == x
  end function ieee_is_negative_r8

  elemental function ieee_signbit_r8(x) result(answer)
    real(real64), intent(in) :: x
    logical :: answer
    answer = transfer(x, 0_int64) < 0
  end function ieee_signbit_r8

  elemental function ieee_is_normal_r8(x) result(answer)
    real(real64), intent(in) :: x
    logical :: answer
    answer = abs(x) <= huge(x) .and. (abs(x) >= tiny(x) .or. abs(x) <= 0)
  end function ieee_is_normal_r8

  elemental function ieee_is_normal_r4(x) result(answer)
    real(real32), intent(in) :: x
    logical :: answer
    answer = abs(x) <= huge(x) .and. (abs(x) >= tiny(x) .or. abs(x) <= 0)
  end function ieee_is_normal_r4

  ! ------ Arithmetic

  elemental function ieee_copy_sign_r8(x, y) result(z)
    real(real64), intent(in) :: x, y
    real(real64) :: z
    z = transfer(ior(ibclr(transfer(x, 0_int64), 63), iand(transfer(y, 0_int64), sign64)), x)
  end function ieee_copy_sign_r8

  ! The last bit of a sum says whether it is exact, so that the next rounding is right (S. Boldo, G. Melquiond, 2008)
  elemental function odd(high, low) result(x)
    real(real64), intent(in) :: high, low
    real(real64) :: x
    integer(int64) :: bits
    x = high
    bits = transfer(high, bits)
    if (.not. abs(low) > 0 .or. btest(bits, 0)) return
    if (high > 0 .eqv. low > 0) bits = bits + 1
    if (high > 0 .neqv. low > 0) bits = bits - 1
    x = transfer(bits, x)
  end function odd

  elemental function ieee_fma_r8(a, b, c) result(x)
    real(real64), intent(in) :: a, b, c
    real(real64) :: x
    real(real64), parameter :: step = 2.0_real64**500
    real(real64) :: factor
    type(pair) :: product, sum, rest
    x = a*b + c
    if (.not. (abs(a) <= huge(a) .and. abs(b) <= huge(b) .and. abs(c) <= huge(c)) .or. .not. abs(a) > 0 .or. &
        .not. abs(b) > 0) return
    factor = 1                                       ! that keeps the product and its rest between the limits
    if (abs(a*b) > 1.0e290_real64 .or. abs(c) > 1.0e290_real64) factor = 1/step
    if (abs(a*b) < 1.0e-290_real64) factor = step
    if (factor > 1 .and. abs(c) > 1) return
    if (abs(a) > abs(b) .eqv. factor < 1) then       ! the larger one gets smaller, the smaller one larger
      product = exact_product(a*factor, b)
    else
      product = exact_product(a, b*factor)
    end if
    sum = exact_sum(product%high, c*factor)
    rest = exact_sum(product%low, sum%low)
    x = (sum%high + odd(rest%high, rest%low))/factor
  end function ieee_fma_r8

  elemental function ieee_fma_r4(a, b, c) result(x)
    real(real32), intent(in) :: a, b, c
    real(real32) :: x
    type(pair) :: sum
    real(real64) :: plain
    plain = real(a, real64)*b + c
    if (.not. abs(plain) <= huge(plain)) then
      x = real(plain, real32)
      return
    end if
    sum = exact_sum(real(a, real64)*b, real(c, real64))
    x = real(odd(sum%high, sum%low), real32)
  end function ieee_fma_r4

  elemental function next(x, step) result(y)         ! step: 1 upwards, -1 downwards
    real(real64), intent(in) :: x
    integer(int64), intent(in) :: step
    real(real64) :: y
    integer(int64) :: bits
    y = x
    if (.not. x == x .or. step*x > huge(x)) return
    bits = transfer(x, bits)
    if (abs(x) <= 0) then
      bits = 1
      if (step < 0) bits = ior(bits, sign64)
    else if (step*x > 0) then
      bits = bits + 1
    else
      bits = bits - 1
    end if
    y = transfer(bits, x)
  end function next

  elemental function next_short(x, step) result(y)
    real(real32), intent(in) :: x
    integer(int64), intent(in) :: step
    real(real32) :: y
    integer(int32) :: bits
    y = x
    if (.not. x == x .or. step*x > huge(x)) return
    bits = transfer(x, bits)
    if (abs(x) <= 0) then
      bits = 1
      if (step < 0) bits = ibset(bits, 31)
    else if (step*x > 0) then
      bits = bits + 1
    else
      bits = bits - 1
    end if
    y = transfer(bits, x)
  end function next_short

  elemental function ieee_next_up_r4(x) result(y)
    real(real32), intent(in) :: x
    real(real32) :: y
    y = next_short(x, 1_int64)
  end function ieee_next_up_r4

  elemental function ieee_next_down_r4(x) result(y)
    real(real32), intent(in) :: x
    real(real32) :: y
    y = next_short(x, -1_int64)
  end function ieee_next_down_r4

  elemental function ieee_next_after_r4(x, y) result(z)
    real(real32), intent(in) :: x
    real(real64), intent(in) :: y                    ! of any kind
    real(real32) :: z
    z = x
    if (.not. y == y) z = real(y, real32)
    if (x < y) z = next_short(x, 1_int64)
    if (x > y) z = next_short(x, -1_int64)
  end function ieee_next_after_r4

  elemental function ieee_real_i8(a) result(x)
    integer(int64), intent(in) :: a
    real(real64) :: x
    x = real(a, real64)
  end function ieee_real_i8

  ! ------ Questions about the arithmetic. 

  pure function ieee_support_flag_any(flag, x) result(answer)
    type(choice), intent(in) :: flag
    type(fortrt_box), intent(in), optional :: x
    logical :: answer
    answer = flag%number > 0
    if (present(x)) answer = x%length <= 16
  end function ieee_support_flag_any

  impure elemental function ieee_support_halting_any(flag) result(answer)
    type(choice), intent(in) :: flag
    logical :: answer
    integer(int64) :: bits
    bits = 65536
    call fortrt_get_float_state(bits)
    answer = flag%number > 0 .and. .not. btest(bits, 16)
  end function ieee_support_halting_any

  pure function ieee_support_rounding_any(round_value, x) result(answer)
    type(choice), intent(in) :: round_value
    type(fortrt_box), intent(in), optional :: x
    logical :: answer
    answer = round_value%number <= 4
    if (.not. present(x)) return
    if (x%length > 8) answer = round_value%number == 1       ! they always round to the nearest number
  end function ieee_support_rounding_any

  pure function ieee_support_datatype_any(x) result(answer)
    type(fortrt_box), intent(in), optional :: x
    logical :: answer
    answer = .true.
    if (present(x)) answer = x%length <= 16
  end function ieee_support_datatype_any

  pure function ieee_support_denormal_any(x) result(answer)
    type(fortrt_box), intent(in), optional :: x
    logical :: answer
    answer = .true.
    if (present(x)) answer = x%length <= 16
  end function ieee_support_denormal_any

  pure function ieee_support_divide_any(x) result(answer)
    type(fortrt_box), intent(in), optional :: x
    logical :: answer
    answer = .true.
    if (present(x)) answer = x%length <= 16
  end function ieee_support_divide_any

  pure function ieee_support_inf_any(x) result(answer)
    type(fortrt_box), intent(in), optional :: x
    logical :: answer
    answer = .true.
    if (present(x)) answer = x%length <= 16
  end function ieee_support_inf_any

  pure function ieee_support_io_any(x) result(answer)
    type(fortrt_box), intent(in), optional :: x
    logical :: answer
    answer = .true.
    if (present(x)) answer = x%length <= 16
  end function ieee_support_io_any

  pure function ieee_support_nan_any(x) result(answer)
    type(fortrt_box), intent(in), optional :: x
    logical :: answer
    answer = .true.
    if (present(x)) answer = x%length <= 16
  end function ieee_support_nan_any

  pure function ieee_support_sqrt_any(x) result(answer)
    type(fortrt_box), intent(in), optional :: x
    logical :: answer
    answer = .true.
    if (present(x)) answer = x%length <= 16
  end function ieee_support_sqrt_any

  pure function ieee_support_standard_any(x) result(answer)
    type(fortrt_box), intent(in), optional :: x
    logical :: answer
    answer = .true.
    if (present(x)) answer = x%length <= 16
  end function ieee_support_standard_any

  pure function ieee_support_subnormal_any(x) result(answer)
    type(fortrt_box), intent(in), optional :: x
    logical :: answer
    answer = .true.
    if (present(x)) answer = x%length <= 16
  end function ieee_support_subnormal_any

  pure function ieee_support_underflow_control_any(x) result(answer)
    type(fortrt_box), intent(in), optional :: x
    logical :: answer
    answer = .true.
    if (present(x)) answer = x%length <= 8
  end function ieee_support_underflow_control_any

  ! ------ From here on tools/make_wide.f90 writes the functions for kind 16

  elemental function ieee_is_nan_r8(x) result(answer)
    real(real64), intent(in) :: x
    logical :: answer
    answer = .not. x == x
  end function ieee_is_nan_r8

  elemental function ieee_is_finite_r8(x) result(answer)
    real(real64), intent(in) :: x
    logical :: answer
    answer = abs(x) <= huge(x)
  end function ieee_is_finite_r8

  elemental function ieee_unordered_r8(x, y) result(answer)
    real(real64), intent(in) :: x, y
    logical :: answer
    answer = .not. (x == x .and. y == y)
  end function ieee_unordered_r8

  elemental function ieee_logb_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = abs(x)*abs(x)
    if (abs(x) <= 0) y = -1/abs(x)
    if (abs(x) <= huge(x) .and. abs(x) > 0) y = exponent_r8(x) - 1
  end function ieee_logb_r8

  elemental function ieee_scalb_r8(x, i) result(y)
    real(real64), intent(in) :: x
    integer(int64), intent(in) :: i
    real(real64) :: y
    y = scale_r8(x, i)
  end function ieee_scalb_r8

  elemental function ieee_next_up_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = next(x, 1_int64)
  end function ieee_next_up_r8

  elemental function ieee_next_down_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = next(x, -1_int64)
  end function ieee_next_down_r8

  elemental function ieee_next_after_r8(x, y) result(z)
    real(real64), intent(in) :: x, y
    real(real64) :: z
    z = x
    if (.not. y == y) z = y
    if (x < y) z = next(x, 1_int64)
    if (x > y) z = next(x, -1_int64)
  end function ieee_next_after_r8

  elemental function ieee_rem_r8(x, y) result(r)     ! x - n y with the nearest n, an even one in the middle
    real(real64), intent(in) :: x, y
    real(real64) :: r, half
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
    if (abs(r) <= 0) r = ieee_copy_sign_r8(r, x)
  end function ieee_rem_r8

  elemental function rounded(x, mode) result(y)      ! to an integer number, whatever the mode of the processor is
    real(real64), intent(in) :: x
    integer(int64), intent(in) :: mode
    real(real64) :: y, rest
    y = x
    if (.not. abs(x) < whole_limit) return
    y = aint(x)
    rest = abs(x - y)
    select case (mode)
    case (1)
      if (rest > 0.5_real64 .or. (rest >= 0.5_real64 .and. mod(abs(y), 2.0_real64) >= 1)) y = y + sign(1.0_real64, x)
    case (3)
      if (rest > 0 .and. x > 0) y = y + 1
    case (4)
      if (rest > 0 .and. x < 0) y = y - 1
    case (5)
      if (rest >= 0.5_real64) y = y + sign(1.0_real64, x)
    end select
    y = ieee_copy_sign_r8(y, x)
  end function rounded

  function ieee_rint_r8(x, round) result(y)
    real(real64), intent(in) :: x
    type(choice), intent(in), optional :: round
    real(real64) :: y
    type(choice) :: mode
    if (present(round)) then
      y = rounded(x, round%number)
    else
      call ieee_get_rounding_mode_any(mode)
      y = rounded(x, mode%number)
    end if
  end function ieee_rint_r8

  elemental function ieee_int_r8(a, round) result(i)
    real(real64), intent(in) :: a
    type(choice), intent(in) :: round
    integer(int64) :: i
    i = int(rounded(a, round%number), int64)
  end function ieee_int_r8

  elemental function ieee_real_r8(a) result(x)
    real(real64), intent(in) :: a
    real(real64) :: x
    x = a
  end function ieee_real_r8

  ! ------ The larger and the smaller number. With num a value that is not a number is left out, with mag the size decides

  elemental function larger(x, y, leaves_nan, is_size) result(z)
    real(real64), intent(in) :: x, y
    logical, intent(in) :: leaves_nan, is_size
    real(real64) :: z
    z = x
    if (.not. x == x) then
      if (leaves_nan) z = y
    else if (.not. y == y) then
      if (.not. leaves_nan) z = y
    else if (is_size .and. (abs(y) > abs(x) .or. abs(y) < abs(x))) then
      if (abs(y) > abs(x)) z = y
    else if (y > x .or. (y >= x .and. ieee_signbit_r8(x))) then
      z = y
    end if
  end function larger

  elemental function ieee_max_r8(x, y) result(z)
    real(real64), intent(in) :: x, y
    real(real64) :: z
    z = larger(x, y, .false., .false.)
  end function ieee_max_r8

  elemental function ieee_max_num_r8(x, y) result(z)
    real(real64), intent(in) :: x, y
    real(real64) :: z
    z = larger(x, y, .true., .false.)
  end function ieee_max_num_r8

  elemental function ieee_max_mag_r8(x, y) result(z)
    real(real64), intent(in) :: x, y
    real(real64) :: z
    z = larger(x, y, .false., .true.)
  end function ieee_max_mag_r8

  elemental function ieee_max_num_mag_r8(x, y) result(z)
    real(real64), intent(in) :: x, y
    real(real64) :: z
    z = larger(x, y, .true., .true.)
  end function ieee_max_num_mag_r8

  elemental function smaller(x, y, leaves_nan, is_size) result(z)
    real(real64), intent(in) :: x, y
    logical, intent(in) :: leaves_nan, is_size
    real(real64) :: z
    if (is_size .and. (abs(x) > abs(y) .or. abs(x) < abs(y))) then
      z = x
      if (abs(y) < abs(x)) z = y
    else
      z = -larger(-x, -y, leaves_nan, .false.)
    end if
  end function smaller

  elemental function ieee_min_r8(x, y) result(z)
    real(real64), intent(in) :: x, y
    real(real64) :: z
    z = smaller(x, y, .false., .false.)
  end function ieee_min_r8

  elemental function ieee_min_num_r8(x, y) result(z)
    real(real64), intent(in) :: x, y
    real(real64) :: z
    z = smaller(x, y, .true., .false.)
  end function ieee_min_num_r8

  elemental function ieee_min_mag_r8(x, y) result(z)
    real(real64), intent(in) :: x, y
    real(real64) :: z
    z = smaller(x, y, .false., .true.)
  end function ieee_min_mag_r8

  elemental function ieee_min_num_mag_r8(x, y) result(z)
    real(real64), intent(in) :: x, y
    real(real64) :: z
    z = smaller(x, y, .true., .true.)
  end function ieee_min_num_mag_r8

  ! ------ Comparisons. The signaling ones set a flag if one side is not a number

  elemental function ieee_quiet_eq_r8(x, y) result(answer)
    real(real64), intent(in) :: x, y
    logical :: answer
    answer = x == y
  end function ieee_quiet_eq_r8

  elemental function ieee_quiet_ne_r8(x, y) result(answer)
    real(real64), intent(in) :: x, y
    logical :: answer
    answer = .not. x == y
  end function ieee_quiet_ne_r8

  ! The order of the numbers without an operation that reports a NaN: as integers, the negative ones downwards from 0
  elemental function order(x) result(number)
    real(real64), intent(in) :: x
    integer(int64) :: number
    number = transfer(x, number)
    if (number < 0) number = -ibclr(number, 63)
  end function order

  elemental function ieee_quiet_lt_r8(x, y) result(answer)
    real(real64), intent(in) :: x, y
    logical :: answer
    answer = x == x .and. y == y .and. order(x) < order(y)
  end function ieee_quiet_lt_r8

  elemental function ieee_quiet_le_r8(x, y) result(answer)
    real(real64), intent(in) :: x, y
    logical :: answer
    answer = x == x .and. y == y .and. order(x) <= order(y)
  end function ieee_quiet_le_r8

  elemental function ieee_quiet_gt_r8(x, y) result(answer)
    real(real64), intent(in) :: x, y
    logical :: answer
    answer = x == x .and. y == y .and. order(x) > order(y)
  end function ieee_quiet_gt_r8

  elemental function ieee_quiet_ge_r8(x, y) result(answer)
    real(real64), intent(in) :: x, y
    logical :: answer
    answer = x == x .and. y == y .and. order(x) >= order(y)
  end function ieee_quiet_ge_r8

  function ieee_signaling_eq_r8(x, y) result(answer)
    real(real64), intent(in) :: x, y
    logical :: answer
    answer = ieee_quiet_eq_r8(x, y)
    if (ieee_unordered_r8(x, y)) call signal_invalid()
  end function ieee_signaling_eq_r8

  function ieee_signaling_ne_r8(x, y) result(answer)
    real(real64), intent(in) :: x, y
    logical :: answer
    answer = ieee_quiet_ne_r8(x, y)
    if (ieee_unordered_r8(x, y)) call signal_invalid()
  end function ieee_signaling_ne_r8

  function ieee_signaling_lt_r8(x, y) result(answer)
    real(real64), intent(in) :: x, y
    logical :: answer
    answer = ieee_quiet_lt_r8(x, y)
    if (ieee_unordered_r8(x, y)) call signal_invalid()
  end function ieee_signaling_lt_r8

  function ieee_signaling_le_r8(x, y) result(answer)
    real(real64), intent(in) :: x, y
    logical :: answer
    answer = ieee_quiet_le_r8(x, y)
    if (ieee_unordered_r8(x, y)) call signal_invalid()
  end function ieee_signaling_le_r8

  function ieee_signaling_gt_r8(x, y) result(answer)
    real(real64), intent(in) :: x, y
    logical :: answer
    answer = ieee_quiet_gt_r8(x, y)
    if (ieee_unordered_r8(x, y)) call signal_invalid()
  end function ieee_signaling_gt_r8

  function ieee_signaling_ge_r8(x, y) result(answer)
    real(real64), intent(in) :: x, y
    logical :: answer
    answer = ieee_quiet_ge_r8(x, y)
    if (ieee_unordered_r8(x, y)) call signal_invalid()
  end function ieee_signaling_ge_r8

end module fortrt_ieee
