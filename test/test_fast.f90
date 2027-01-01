!> The short functions against those of the compiler with 113 bits. The limits are in units in the last place.
program test_fast
  use, intrinsic :: iso_fortran_env, only: int32, int64, real32, real64
  use, intrinsic :: ieee_arithmetic, only: ieee_is_nan, ieee_signbit, ieee_value, ieee_positive_inf, ieee_quiet_nan
  use fortrt_fast, only: exp_r8, log_r8, sin_r8, cos_r8, erf_r8, tan_r8, atan_r8, atan2_r8, asin_r8, acos_r8, sinh_r8, cosh_r8, &
                         tanh_r8, log10_r8, asinh_r8, acosh_r8, atanh_r8, hypot_r8, power_r8_r8, erfc_r8, &
                         exp_r4, log_r4, sin_r4, cos_r4, power_r4_r4, short_exp_r4, short_log_r4, short_sin_r4, short_cos_r4
  implicit none
  integer, parameter :: dp = real64, qp = 16, draws = 100000
  integer, parameter :: f_exp = 1, f_log = 2, f_sin = 3, f_cos = 4, f_erf = 5, f_tan = 6, f_atan = 7, f_asin = 8, f_acos = 9, &
                        f_sinh = 10, f_cosh = 11, f_tanh = 12, f_log10 = 13, f_asinh = 14, f_acosh = 15, f_atanh = 16, &
                        f_erfc = 17, f_atan2 = 18, f_hypot = 19, f_pow = 20
  character(len=5), parameter :: names(20) = ['exp  ', 'log  ', 'sin  ', 'cos  ', 'erf  ', 'tan  ', 'atan ', 'asin ', 'acos ', &
                                              'sinh ', 'cosh ', 'tanh ', 'log10', 'asinh', 'acosh', 'atanh', 'erfc ', 'atan2', 'hypot', 'pow  ']
  real(dp), parameter :: limits(20) = [0.52_dp, 0.9_dp, 0.9_dp, 0.9_dp, 0.6_dp, 0.95_dp, 0.7_dp, 0.7_dp, 0.7_dp, 0.9_dp, 0.75_dp, &
                                       0.9_dp, 0.95_dp, 0.9_dp, 0.8_dp, 0.8_dp, 0.6_dp, 0.6_dp, 1.0_dp, 0.7_dp]
  real(dp), parameter :: short_limits(9) = [0.502_dp, 0.502_dp, 0.502_dp, 0.502_dp, 0.54_dp, 0.92_dp, 0.8_dp, 0.85_dp, 0.85_dp]
  integer :: wrong = 0, far_short(9) = 0

  call random_init(repeatable=.true., image_distinct=.true.)
  call check(f_exp, -708.0_dp, 708.0_dp)
  call check(f_exp, -0.4_dp, 0.4_dp)
  call check(f_log, 0.6_dp, 1.6_dp)
  call check(f_log, 0.99_dp, 1.01_dp)
  call check(f_log, 1.0e-300_dp, 1.0e300_dp)
  call check(f_sin, -0.8_dp, 0.8_dp)
  call check(f_sin, -1.0e6_dp, 1.0e6_dp)
  call check(f_sin, 3.1415_dp, 3.1416_dp)            ! near a zero
  call check(f_cos, -0.8_dp, 0.8_dp)
  call check(f_cos, -1.0e6_dp, 1.0e6_dp)
  call check(f_cos, 1.5707_dp, 1.5708_dp)
  call check(f_erf, -0.01_dp, 0.01_dp)
  call check(f_erf, -1.0_dp, 1.0_dp)
  call check(f_erf, 1.0_dp, 6.5_dp)
  call check(f_tan, -0.8_dp, 0.8_dp)
  call check(f_tan, -1.0e6_dp, 1.0e6_dp)
  call check(f_tan, 1.5707_dp, 1.5708_dp)            ! near a pole
  call check(f_atan, -1.0_dp, 1.0_dp)
  call check(f_atan, -0.05_dp, 0.05_dp)
  call check(f_atan, 1.0_dp, 50.0_dp)
  call check(f_asin, -1.0_dp, 1.0_dp)
  call check(f_asin, 0.99_dp, 1.0_dp)
  call check(f_acos, -1.0_dp, 1.0_dp)
  call check(f_acos, 0.99_dp, 1.0_dp)
  call check(f_sinh, -1.0_dp, 1.0_dp)
  call check(f_sinh, -708.0_dp, 708.0_dp)
  call check(f_cosh, -1.0_dp, 1.0_dp)
  call check(f_cosh, -708.0_dp, 708.0_dp)
  call check(f_tanh, -1.0_dp, 1.0_dp)
  call check(f_tanh, 1.0_dp, 25.0_dp)
  call check(f_log10, 0.9_dp, 1.1_dp)
  call check(f_log10, 1.0e-300_dp, 1.0e300_dp)
  call check(f_asinh, -1.0_dp, 1.0_dp)
  call check(f_asinh, -1.0e-3_dp, 1.0e-3_dp)
  call check(f_asinh, 1.0_dp, 1.0e10_dp)
  call check(f_acosh, 1.0_dp, 1.001_dp)
  call check(f_acosh, 1.0_dp, 4.0_dp)
  call check(f_acosh, 1.0_dp, 1.0e10_dp)
  call check(f_atanh, -1.0_dp, 1.0_dp)
  call check(f_atanh, -1.0e-3_dp, 1.0e-3_dp)
  call check(f_erfc, -6.5_dp, 1.0_dp)
  call check(f_erfc, 1.0_dp, 6.0_dp)
  call check(f_erfc, 6.0_dp, 26.5_dp)
  call check(f_atan2, -1.0_dp, 1.0_dp)
  call check(f_hypot, -1.0_dp, 1.0_dp)
  call check(f_pow, 0.0_dp, 30.0_dp)
  call check(f_pow, 0.99_dp, 1.01_dp, 60000.0_dp)
  call check(f_pow, 1.0e-300_dp, 1.0e300_dp, 1.0_dp)
  call check_rare()
  call check_short()
  if (wrong > 0) error stop 'fast functions: too far from those with 113 bits'
  print *, 'fast functions: ok'

contains

  subroutine check(f, from, to, most)                ! most: of the second argument, otherwise it is as the first one
    integer, intent(in) :: f
    real(dp), intent(in) :: from, to
    real(dp), intent(in), optional :: most
    real(dp) :: x, y, error, part, other
    real(qp) :: exact
    integer :: i, far
    far = 0
    do i = 1, draws
      call random_number(part)
      x = from + (to - from)*part
      call random_number(part)
      other = from + (to - from)*part
      if (present(most)) other = most*(2*part - 1)
      call evaluate(f, x, other, y, exact)
      error = real(abs(y - exact)/spacing(real(exact, dp)), dp)
      if (error <= limits(f)) cycle                  ! also not if it is no number
      far = far + 1
      if (far == 1) print *, names(f), x, error
    end do
    wrong = wrong + far
  end subroutine check

  ! Those for real32: each 997th of all reals, and powers that are no special cases, against real64
  subroutine check_short()
    integer(int64) :: i
    integer :: k
    real(real32) :: x, y
    real(dp) :: exact
    character(len=3), parameter :: shorts(9) = ['exp', 'log', 'sin', 'cos', 'pow', 'exp', 'log', 'sin', 'cos']
    do i = -2_int64**31, 2_int64**31 - 1, 997
      x = transfer(int(i, int32), x)
      if (abs(x) < 86) then
        call count_far(1, exp_r4(x), exp(real(x, dp)))
        call count_far(6, short_exp_r4(x), exp(real(x, dp)))
      end if
      if (x > 0 .and. x <= huge(x)) then
        call count_far(2, log_r4(x), log(real(x, dp)))
        call count_far(7, short_log_r4(x), log(real(x, dp)))
      end if
      if (abs(x) <= 2.0e5_real32) then
        call count_far(3, sin_r4(x), sin(real(x, dp)))
        call count_far(4, cos_r4(x), cos(real(x, dp)))
        call count_far(8, short_sin_r4(x), sin(real(x, dp)))
        call count_far(9, short_cos_r4(x), cos(real(x, dp)))
      end if
      if (.not. (x > 0 .and. x <= huge(x))) cycle
      y = 80*sin(real(i, real32))/max(abs(log(x)), 1.0e-6_real32)
      exact = real(x, dp)**y
      call count_far(5, power_r4_r4(x, y), exact)
    end do
    do k = 1, 9
      if (far_short(k) > 0) print *, 'real32 ', shorts(k), far_short(k)
      wrong = wrong + far_short(k)
    end do
    if (power_r4_r4(-2.0_real32, 3.0_real32) /= -8) wrong = wrong + 1
    if (power_r4_r4(2.0_real32, -140.0_real32) /= 2.0_real32**(-140)) wrong = wrong + 1
    if (power_r4_r4(10.0_real32, 50.0_real32) <= huge(x)) wrong = wrong + 1
    if (.not. ieee_is_nan(power_r4_r4(-2.0_real32, 0.5_real32))) wrong = wrong + 1
    if (.not. ieee_is_nan(exp_r4(ieee_value(x, ieee_quiet_nan)))) wrong = wrong + 1
    if (.not. ieee_signbit(sin_r4(-0.0_real32)) .or. ieee_signbit(sin_r4(0.0_real32))) wrong = wrong + 1
    if (.not. ieee_signbit(short_sin_r4(-0.0_real32)) .or. ieee_signbit(short_sin_r4(0.0_real32))) wrong = wrong + 1
    if (exp_r4(-200.0_real32) /= 0 .or. exp_r4(89.0_real32) <= huge(x)) wrong = wrong + 1
    if (.not. ieee_is_nan(log_r4(-1.0_real32)) .or. log_r4(0.0_real32) >= -huge(x)) wrong = wrong + 1
  end subroutine check_short

  subroutine count_far(f, y, exact)
    integer, intent(in) :: f
    real(real32), intent(in) :: y
    real(dp), intent(in) :: exact
    real(real32) :: unit
    unit = spacing(real(exact, real32))
    if (abs(exact) < tiny(unit)) unit = 2.0_real32**(-149)
    if (abs(y - exact) > short_limits(f)*unit) far_short(f) = far_short(f) + 1
  end subroutine count_far

  subroutine evaluate(f, x, other, y, exact)
    integer, intent(in) :: f
    real(dp), intent(in) :: x, other
    real(dp), intent(out) :: y
    real(qp), intent(out) :: exact
    select case (f)
    case (f_exp)
      y = exp_r8(x)
      exact = exp(real(x, qp))
    case (f_log)
      y = log_r8(x)
      exact = log(real(x, qp))
    case (f_sin)
      y = sin_r8(x)
      exact = sin(real(x, qp))
    case (f_cos)
      y = cos_r8(x)
      exact = cos(real(x, qp))
    case (f_tan)
      y = tan_r8(x)
      exact = tan(real(x, qp))
    case (f_atan)
      y = atan_r8(x)
      exact = atan(real(x, qp))
    case (f_asin)
      y = asin_r8(x)
      exact = asin(real(x, qp))
    case (f_acos)
      y = acos_r8(x)
      exact = acos(real(x, qp))
    case (f_sinh)
      y = sinh_r8(x)
      exact = sinh(real(x, qp))
    case (f_cosh)
      y = cosh_r8(x)
      exact = cosh(real(x, qp))
    case (f_tanh)
      y = tanh_r8(x)
      exact = tanh(real(x, qp))
    case (f_log10)
      y = log10_r8(x)
      exact = log10(real(x, qp))
    case (f_asinh)
      y = asinh_r8(x)
      exact = asinh(real(x, qp))
    case (f_acosh)
      y = acosh_r8(x)
      exact = acosh(real(x, qp))
    case (f_atanh)
      y = atanh_r8(x)
      exact = atanh(real(x, qp))
    case (f_erfc)
      y = erfc_r8(x)
      exact = erfc(real(x, qp))
    case (f_atan2)
      y = atan2_r8(x, other)
      exact = atan2(real(x, qp), real(other, qp))
    case (f_hypot)
      y = hypot_r8(x, other)
      exact = hypot(real(x, qp), real(other, qp))
    case (f_pow)
      y = power_r8_r8(x, other)
      exact = real(x, qp)**real(other, qp)
    case default
      y = erf_r8(x)
      exact = erf(real(x, qp))
    end select
  end subroutine evaluate

  subroutine check_rare()                            ! arguments outside the range of the polynomials and at their limits
    real(dp) :: places(33), others(33), y, expected
    real(qp) :: exact
    integer :: f, i, k
    places(1:16) = [0.0_dp, tiny(1.0_dp), 1.0e-310_dp, 1.0e-160_dp, 1.0e-20_dp, 0.5_dp, 1.0_dp, nearest(1.0_dp, 1.0_dp), 2.0_dp, &
                    22.0_dp, 709.0_dp, 710.0_dp, 740.0_dp, 1.0e22_dp, huge(1.0_dp), ieee_value(1.0_dp, ieee_positive_inf)]
    places(17:32) = -places(1:16)
    places(33) = ieee_value(1.0_dp, ieee_quiet_nan)
    do f = 1, size(names)
      others = 1
      do k = 1, merge(size(places), 1, f >= f_atan2)
        if (f >= f_atan2) others = places(k)
        do i = 1, size(places)
          call evaluate(f, places(i), others(i), y, exact)
          expected = real(exact, dp)
          if (ieee_is_nan(expected) .and. ieee_is_nan(y)) cycle
          if (ieee_signbit(y) .eqv. ieee_signbit(expected)) then
            if (abs(y) >= abs(expected) .and. abs(y) <= abs(expected)) cycle
            if (abs(y - expected) <= spacing(expected)) cycle
          end if
          wrong = wrong + 1
          print *, names(f), places(i), others(i), y, expected
        end do
      end do
    end do
  end subroutine check_rare

end program test_fast
