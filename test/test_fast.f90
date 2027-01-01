!> The short functions against those of the compiler with 113 bits. The limits are in units in the last place.
program test_fast
  use, intrinsic :: iso_fortran_env, only: real64
  use, intrinsic :: ieee_arithmetic, only: ieee_is_nan, ieee_signbit, ieee_value, ieee_positive_inf, ieee_quiet_nan
  use fortrt_fast, only: exp_r8, log_r8, sin_r8, cos_r8, erf_r8, tan_r8, atan_r8, atan2_r8, asin_r8, acos_r8, sinh_r8, cosh_r8, &
                         tanh_r8, log10_r8, asinh_r8, acosh_r8, atanh_r8, hypot_r8, power_r8_r8
  implicit none
  integer, parameter :: dp = real64, qp = 16, draws = 100000
  integer, parameter :: f_exp = 1, f_log = 2, f_sin = 3, f_cos = 4, f_erf = 5, f_tan = 6, f_atan = 7, f_asin = 8, f_acos = 9, &
                        f_sinh = 10, f_cosh = 11, f_tanh = 12, f_log10 = 13, f_asinh = 14, f_acosh = 15, f_atanh = 16, &
                        f_atan2 = 17, f_hypot = 18, f_pow = 19
  character(len=5), parameter :: names(19) = ['exp  ', 'log  ', 'sin  ', 'cos  ', 'erf  ', 'tan  ', 'atan ', 'asin ', 'acos ', &
                                              'sinh ', 'cosh ', 'tanh ', 'log10', 'asinh', 'acosh', 'atanh', 'atan2', 'hypot', 'pow  ']
  real(dp), parameter :: limits(19) = [0.52_dp, 0.9_dp, 0.9_dp, 0.9_dp, 0.6_dp, 0.95_dp, 0.7_dp, 0.7_dp, 0.7_dp, 0.9_dp, 0.75_dp, &
                                       0.9_dp, 0.95_dp, 0.9_dp, 0.8_dp, 0.8_dp, 0.6_dp, 1.0_dp, 0.7_dp]
  integer :: wrong = 0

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
  call check(f_atan2, -1.0_dp, 1.0_dp)
  call check(f_hypot, -1.0_dp, 1.0_dp)
  call check(f_pow, 0.0_dp, 30.0_dp)
  call check(f_pow, 0.99_dp, 1.01_dp, 60000.0_dp)
  call check(f_pow, 1.0e-300_dp, 1.0e300_dp, 1.0_dp)
  call check_rare()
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
