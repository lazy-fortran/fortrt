!> The functions with 113 bits against those of the compiler, which take them from libquadmath.
!> The limits are in units in the last place of the result, twice the largest difference of 3000 draws, for the logarithms of 40000.
!> Near their zeros the Bessel functions are held to the units of 0.1, as the series lose digits there.
program test_wide_functions
  use, intrinsic :: iso_fortran_env, only: int64
  use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_is_nan, ieee_positive_inf, ieee_quiet_nan
  use fortrt_wide_functions
  use fortrt_wide_complex
  implicit none
  integer, parameter :: r10 = selected_real_kind(18), r16 = 16, draws = 3000
  real(r16), parameter :: bessel_unit = 0.1_r16
  real(r16) :: h(3), x, y, z
  complex(r16) :: u, v
  integer :: i, wrong = 0

  call random_init(repeatable=.true., image_distinct=.true.)             ! the limits hold for these arguments
  do i = 1, draws
    call random_number(h)
    x = (h(1) - 0.5_r16)*10
    if (mod(i, 3) == 0) x = x*0.001_r16
    y = h(2)*10 + tiny(x)
    call check_elementary(x, y, h(3))
    call check_special(x, y)
    call check_parts(x, y)
    u = cmplx(x, h(3)*4 - 2, r16)
    v = cmplx(h(2) - 0.5_r16, h(1)*3 + tiny(x), r16)
    call check_complex(u, v)
  end do
  call check_zeros()
  call check_limits()
  if (wrong > 0) error stop 'wide functions: results differ from those of the compiler'
  print *, 'wide functions: ok'

contains

  subroutine check_elementary(x, y, part)
    real(r16), intent(in) :: x, y, part              ! part lies between 0 and 1
    real(r16) :: far
    call compare('exp', exp_r16(x*100), exp(x*100), 2)
    call compare('log', log_r16(y), log(y), 6)
    call compare('log10', log10_r16(y), log10(y), 6)
    call compare('sin', sin_r16(x), sin(x), 4)
    call compare('cos', cos_r16(x), cos(x), 4)
    call compare('tan', tan_r16(x), tan(x), 6)
    far = x*10.0_r16**mod(i, 4900)
    call compare('sin of large numbers', sin_r16(far), sin(far), 4)
    call compare('atan', atan_r16(x), atan(x), 4)
    call compare('atan2', atan2_r16(x, y - 5), atan2(x, y - 5), 4)
    call compare('asin', asin_r16(part), asin(part), 6)
    call compare('acos', acos_r16(part), acos(part), 6)
    call compare('sinh', sinh_r16(x), sinh(x), 8)
    call compare('cosh', cosh_r16(x), cosh(x), 6)
    call compare('tanh', tanh_r16(x), tanh(x), 8)
    call compare('asinh', asinh_r16(x), asinh(x), 6)
    call compare('acosh', acosh_r16(y + 1), acosh(y + 1), 8)
    call compare('atanh', atanh_r16(part), atanh(part), 6)
    call compare('sind', sind_r16(x*100), sind(x*100), 4)
    call compare('tand', tand_r16(x), tand(x), 4)
    call compare('asind', asind_r16(part), asind(part), 8)
    call compare('power', power_r16_r16(y, x), y**x, 24)
    call compare('hypot', hypot_r16(x, y), hypot(x, y), 2)
  end subroutine check_elementary

  subroutine check_special(x, y)
    real(r16), intent(in) :: x, y
    call compare('gamma', gamma_r16(x), gamma(x), 16)
    call compare('gamma of large numbers', gamma_r16(y*100), gamma(y*100), 58)
    call compare('log_gamma', log_gamma_r16(y), log_gamma(y), 8)
    call compare('log_gamma below 0', log_gamma_r16(-y), log_gamma(-y), 14)
    call compare('erf', erf_r16(x), erf(x), 6)
    call compare('erfc', erfc_r16(x), erfc(x), 10)
    call compare('erfc_scaled', erfc_scaled_r16(x), erfc_scaled(x), 36)
    call compare('bessel_j0', bessel_j0_r16(y*20), bessel_j0(y*20), 100, bessel_unit)
    call compare('bessel_j1', bessel_j1_r16(y), bessel_j1(y), 100, bessel_unit)
    call compare('bessel_y0', bessel_y0_r16(y*20), bessel_y0(y*20), 100, bessel_unit)
    call compare('bessel_y1', bessel_y1_r16(y*20), bessel_y1(y*20), 100, bessel_unit)
    call compare('bessel_jn', bessel_jn_r16(5_int64, y*20), bessel_jn(5, y*20), 100, bessel_unit)
    call compare('bessel_yn', bessel_yn_r16(4_int64, y*20), bessel_yn(4, y*20), 100, bessel_unit)
  end subroutine check_special

  !> log(abs(gamma(x))) beside its zeros. Argument and value as words, calculated with 130 digits (mpmath 1.3)
  subroutine check_zeros()
    integer(int64), parameter :: words(4, 8) = reshape([ &
      -4515432229644563196_int64, -4611621697913614458_int64, -5184560483867738511_int64, -4643378827633315576_int64, &
      917831428881911639_int64, -4611580791449600624_int64, 4353815567703704218_int64, -4643371522689253474_int64, &
      5550998075729928698_int64, -4611580791449614698_int64, 780539177991562564_int64, -4621074781139058394_int64, &
      -586489171075797795_int64, -4611525073725430374_int64, -3268350656531054647_int64, 4580312595928364543_int64, &
      -7149124941497815886_int64, -4611263903248512430_int64, -7034146537110061714_int64, 4609389244844726451_int64, &
      -316927261092306775_int64, -4611052699739484805_int64, 1814753577466802945_int64, 4585382610910195574_int64, &
      -2667748660388012_int64, -4610788816939122689_int64, 7105444164861011954_int64, -4626822164144126693_int64, &
      -1_int64, -4610595302892634113_int64, -8001680895928584957_int64, 4610732739583934348_int64], [4, 8])
    real(r16) :: x, expected
    integer :: k
    do k = 1, size(words, 2)
      x = transfer(words(1:2, k), x)
      expected = transfer(words(3:4, k), expected)
      call compare('log_gamma beside a zero', log_gamma_r16(x), expected, 4)
    end do
  end subroutine check_zeros

  subroutine check_parts(x, y)                       ! these results are exact
    real(r16), intent(in) :: x, y
    call compare('mod', mod_r16(x*100, y), mod(x*100, y), 0)
    call compare('anint', anint_r16(x*100), anint(x*100), 0)
    call compare('floor', real(floor_r16(x*7), r16), real(floor(x*7), r16), 0)
    call compare('spacing', spacing_r16(x), spacing(x), 0)
    call compare('nearest', nearest_r16(x, -1.0_r16), nearest(x, -1.0_r16), 0)
    if (precision(1.0_r10) == 18) call compare('nearest with 64 bits', real(nearest_r10(real(x, r10), 1.0_r16), r16), &
        real(nearest(real(x, r10), 1.0_r16), r16), 0)
    call compare('scale', scale_r16(x, -16490_int64), scale(x, -16490), 0)
  end subroutine check_parts

  subroutine check_complex(u, v)
    complex(r16), intent(in) :: u, v
    call compare_complex('exp', exp_c16(u), exp(u), 5)
    call compare_complex('log', log_c16(u), log(u), 9)
    call compare_complex('sqrt', sqrt_c16(u), sqrt(u), 3)
    call compare_complex('sin', sin_c16(u), sin(u), 9)
    call compare_complex('cos', cos_c16(u), cos(u), 9)
    call compare_complex('tan', tan_c16(u), tan(u), 13)
    call compare_complex('sinh', sinh_c16(u), sinh(u), 9)
    call compare_complex('cosh', cosh_c16(u), cosh(u), 8)
    call compare_complex('tanh', tanh_c16(u), tanh(u), 13)
    call compare_complex('asin', asin_c16(u), asin(u), 30)
    call compare_complex('acos', acos_c16(u), acos(u), 8)
    call compare_complex('atan', atan_c16(u), atan(u), 10)
    call compare_complex('asinh', asinh_c16(u), asinh(u), 8)
    call compare_complex('acosh', acosh_c16(u), acosh(u), 6)
    call compare_complex('atanh', atanh_c16(u), atanh(u), 6)
    call compare_complex('quotient', quotient_c16(u, v), u/v, 7)
    call compare_complex('power', power_c16_c16(u, v), u**v, 28)
    call compare_complex('whole power', power_c16_i8(u, -7_int64), u**(-7), 26)
  end subroutine check_complex

  !> Infinity, no number, and arguments without a result
  subroutine check_limits()
    real(r16) :: infinity, none, value, expected, special(13)
    integer :: i, k
    infinity = ieee_value(infinity, ieee_positive_inf)
    none = ieee_value(none, ieee_quiet_nan)
    call compare('erf(-infinity)', erf_r16(-infinity), -1.0_r16, 0)
    if (.not. ieee_is_nan(erf_r16(none))) call report('erf of no number', 1.0)
    if (.not. ieee_is_nan(acosh_r16(-1.0e22_r16))) call report('acosh(-1e22)', 1.0)
    if (.not. ieee_is_nan(hypot_r16(0.5_r16, none))) call report('hypot with no number', 1.0)
    if (.not. hypot_r16(none, -infinity) > huge(x)) call report('hypot(no number, infinity)', 1.0)
    special = [0.0_r16, -0.0_r16, 1.0_r16, -1.0_r16, 0.5_r16, -0.5_r16, 2.5_r16, -2.5_r16, 65.0_r16, -65.0_r16, &
               infinity, -infinity, none]
    do i = 1, size(special)
      do k = 1, size(special)
        value = power_r16_r16(special(i), special(k))
        expected = special(i)**special(k)
        if (ieee_is_nan(value) .and. ieee_is_nan(expected)) cycle
        if (.not. (abs(expected) > 0 .and. abs(expected) <= huge(x))) call compare('power at a limit', value, expected, 0)
        if (ieee_is_nan(value) .neqv. ieee_is_nan(expected)) call report('no number from a power', 1.0)
        if (sign(1.0_r16, value) /= sign(1.0_r16, expected)) call report('sign of a power', 1.0)
      end do
    end do
  end subroutine check_limits

  subroutine compare(name, value, expected, limit, least)
    character(*), intent(in) :: name
    real(r16), intent(in) :: value, expected
    integer, intent(in) :: limit
    real(r16), intent(in), optional :: least         ! a smaller result is held to the units of this one
    real(r16) :: unit
    if (value == expected) return
    unit = spacing(expected)
    if (present(least)) unit = max(unit, spacing(least))
    if (abs(value - expected) <= limit*unit) return
    call report(name, real(abs(value - expected)/unit))
  end subroutine compare

  subroutine compare_complex(name, value, expected, limit)
    character(*), intent(in) :: name
    complex(r16), intent(in) :: value, expected
    integer, intent(in) :: limit
    if (value == expected) return
    if (abs(value - expected) <= limit*spacing(abs(expected))) return
    call report('complex '//name, real(abs(value - expected)/spacing(abs(expected))))
  end subroutine compare_complex

  subroutine report(name, units)
    character(*), intent(in) :: name
    real, intent(in) :: units
    wrong = wrong + 1
    if (wrong < 20) print '(3a, g0, a)', 'wrong: ', name, ', by ', units, ' units'
  end subroutine report

end program test_wide_functions
