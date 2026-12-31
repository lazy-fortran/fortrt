program test_mathematics
    !! Every function against the one of the compiler for real128, for arguments of all sizes. A result is wrong if the exact value
    !! is more than half a unit in the last place away, but for a few calls in many thousands. Bessel functions have a limit of
    !! their own.
    use, intrinsic :: iso_fortran_env, only: int64, real64, real128
    use fortrt_mathematics
    implicit none
    integer, parameter :: DRAWS = 20000, Q = real128
    real(real64) :: r(3), x, y, u
    real(Q) :: a, b, pi
    integer :: i, n
    real(real64) :: worst = 0
    character(len=12) :: name = ''
    integer :: calls = 0, above = 0

    pi = acos(-1.0_Q)
    do i = 1, DRAWS
        call random_number(r)
        x = (2*r(1) - 1)*2.0_real64**int(80*r(2) - 60)
        if (mod(i, 2) == 0) x = 40*r(1) - 20
        y = (2*r(3) - 1)*2.0_real64**int(80*r(2) - 60)
        u = 2*r(1) - 1
        if (mod(i, 3) == 0) u = sign(1 - r(1)*2.0_real64**(-int(50*r(2))), u)
        if (mod(i, 5) == 0) u = u*2.0_real64**(-int(60*r(2)))
        a = x
        b = y
        if (abs(x) < 1.0e6_real64) call check('tan', tan_r8(x), tan(a))
        call check('atan', atan_r8(x), atan(a))
        call check('atan2', atan2_r8(x, y), atan2(a, b))
        call check('asin', asin_r8(u), asin(real(u, Q)))
        call check('acos', acos_r8(u), acos(real(u, Q)))
        call check('atanh', atanh_r8(u), atanh(real(u, Q)))
        call check('asinh', asinh_r8(x), asinh(a))
        call check('acosh', acosh_r8(1 + abs(x)), acosh(real(1 + abs(x), Q)))
        call check('hypot', hypot_r8(x, y), hypot(a, b))
        call check('log10', log10_r8(abs(x)), log10(abs(a)))
        call check('tanh', tanh_r8(x), tanh(a))
        call check('erf', erf_r8(x), erf(a))
        if (abs(x) < 700) then
            call check('sinh', sinh_r8(x), sinh(a))
            call check('cosh', cosh_r8(x), cosh(a))
        end if
        call check('log_gamma', log_gamma_r8(abs(x)), log_gamma(abs(a)))
        if (abs(x) < 1000) then
            call check('sind', sind_r8(x), sin(mod(a, 360.0_Q)*pi/180))
            call check('sinpi', sinpi_r8(x), sin(mod(a, 2.0_Q)*pi))
            call check('acosd', acosd_r8(u), acos(real(u, Q))*180/pi)
        end if
        x = 26*r(1)
        call check('erfc', erfc_r8(x), erfc(real(x, Q)))
        call check('erfc_scaled', erfc_scaled_r8(x), erfc_scaled(real(x, Q)))
        call check('erfc_scaled', erfc_scaled_r8(x/400), erfc_scaled(real(x/400, Q)))
        x = 340*r(1) - 170
        call check('gamma', gamma_r8(x), gamma(real(x, Q)))
    end do
    print '(a, i0, a, i0, a, f0.4, 2a)', 'mathematics: ', above, ' of ', calls, ' calls not rounded correctly, worst error ', &
        worst, &
        ' units in ', trim(name)
    if (above > calls/5000 .or. worst > 0.51_real64) error stop 'mathematics: not precise'

    worst = 0
    do i = 1, DRAWS/10
        call random_number(r)
        x = 100*r(1)
        n = int(30*r(2))
        a = x
        call check('bessel_j0', bessel_j0_r8(x), bessel_j0(a))
        call check('bessel_j1', bessel_j1_r8(x), bessel_j1(a))
        call check('bessel_y0', bessel_y0_r8(x), bessel_y0(a))
        call check('bessel_y1', bessel_y1_r8(x), bessel_y1(a))
        call check('bessel_jn', bessel_jn_i8(int(n, int64), x), bessel_jn(n, a))
        call check('bessel_yn', bessel_yn_i8(int(n, int64), x), bessel_yn(n, a))
    end do
    print '(a, f0.2, 2a)', 'mathematics: Bessel functions, worst error ', worst, ' units in ', trim(name)
    if (worst > 20) error stop 'mathematics: Bessel functions not precise'
    call check_special()

contains

    subroutine check(what, got, exact)
        character(len=*), intent(in) :: what
        real(real64), intent(in) :: got
        real(Q), intent(in) :: exact
        real(real64) :: units
        calls = calls + 1
        if (abs(exact) < 1.0e-300_Q) return
        units = real(abs(got - exact)/spacing(real(abs(exact), real64)), real64)
        if (units > 0.5_real64) above = above + 1
        if (units <= worst) return
        worst = units
        name = what
        if (units > 1000) then
            print *, what, got, real(exact, real64), units, x, y, u, n
            error stop 'mathematics: wrong'
        end if
    end subroutine check

    subroutine check_special()
        real(real64) :: infinite, zero
        zero = 0
        infinite = huge(x)
        infinite = 2*infinite
        call expect('atan', atan_r8(infinite) >= 1.57_real64 .and. atan2_r8(-1.0_real64, -infinite) < -3.14_real64)
        call expect('atan2 of zeros', atan2_r8(zero, -1.0_real64) > 3.14_real64 .and. abs(atan2_r8(zero, zero)) <= 0)
        call expect('tanh', tanh_r8(infinite) >= 1 .and. tanh_r8(-infinite) <= -1)
        call expect('sinh', sinh_r8(-infinite) < -huge(x) .and. cosh_r8(710.4_real64) < huge(x) .and. sinh_r8(711.0_real64) > &
            huge(x))
        call expect('cosh', abs(cosh_r8(705.0_real64)/real(cosh(705.0_Q), real64) - 1) < 1.0e-15_real64)
        call expect('gamma', gamma_r8(172.0_real64) > huge(x) .and. abs(gamma_r8(5.0_real64) - 24) <= 0)
        call expect('not a number', is_none(gamma_r8(-3.0_real64)) .and. is_none(asin_r8(1.5_real64)) .and. &
            is_none(tan_r8(infinite)) .and. is_none(atan2_r8(infinite - infinite, zero)))
        call expect('hypot', abs(hypot_r8(3.0e300_real64, 4.0e300_real64) - 5.0e300_real64) <= spacing(5.0e300_real64) .and. &
            abs(hypot_r8(3.0e-310_real64, 4.0e-310_real64) - 5.0e-310_real64) <= spacing(5.0e-310_real64))
        call expect('degrees', abs(sind_r8(30.0_real64) - 0.5_real64) <= 0 .and. abs(cosd_r8(90.0_real64)) <= 0 .and. &
            abs(tand_r8(45.0_real64) - 1) <= 0 .and. abs(sind_r8(180.0_real64)) <= 0)
        call expect('log10', abs(log10_r8(1000.0_real64) - 3) <= 0 .and. log10_r8(zero) < -huge(x))
        ! gfortran 16 with real(16)
        call expect('Bessel functions of huge numbers', abs(bessel_y0_r8(9.986005597900840e307_real64) - &
            7.983642864915490948515737459193103e-155_real64) <= 1.0e-169_real64)
    end subroutine check_special

    pure logical function is_none(x)
        real(real64), intent(in) :: x
        is_none = .not. x == x
    end function is_none

    subroutine expect(what, is_right)
        character(len=*), intent(in) :: what
        logical, intent(in) :: is_right
        if (is_right) return
        print '(2a)', 'mathematics: wrong ', what
        error stop
    end subroutine expect

end program test_mathematics
