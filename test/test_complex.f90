program test_complex
    !! Complex functions against sums in real numbers of 16 bytes: the error is measured in units of the larger part.
    use, intrinsic :: iso_fortran_env, only: int64, real64, real128
    use fortrt_complex
    use fortrt_quick, only: quick_power => power_c8_c8
    use fortrt_wide_complex, only: power_c16_c16
    implicit none
    integer, parameter :: r = real64, q = real128, functions = 17
    character(8), parameter :: names(functions) = [character(8) :: 'exp', 'log', 'sqrt', 'sin', 'cos', 'tan', 'sinh', 'cosh', &
                                                   'tanh', 'asin', 'acos', 'atan', 'asinh', 'acosh', 'atanh', 'power', 'quotient']
    real(r) :: worst(functions), x, y, a(4)
    complex(r) :: z, worst_place(functions)
    integer :: i, f
    logical :: is_wrong

    worst = 0
    worst_place = 0
    call random_seed(put=[(i*7919, i=1, 64)])
    do i = 1, 40000
        call random_number(a)
        x = sign(10.0_r**(a(1)*8 - 6), a(3) - 0.5_r)
        y = sign(10.0_r**(a(2)*8 - 6), a(4) - 0.5_r)
        if (mod(i, 5) == 0) x = sign(1.0_r, x) + x*1.0e-3_r
        z = cmplx(x, y, r)
        do f = 1, functions
            call measure(f, z)
        end do
    end do
    is_wrong = .false.
    do f = 1, functions
        print '(a, f9.2, 2es24.16)', names(f), worst(f), worst_place(f)
        if (worst(f) > 8) is_wrong = .true.
    end do
    call check_edges()
    call check_powers()
    if (is_wrong) error stop 'a complex function is wrong'

contains

    subroutine measure(f, z)
        integer, intent(in) :: f
        complex(r), intent(in) :: z
        complex(q) :: t
        complex(r) :: w
        real(r) :: e
        t = z
        select case (f)
        case (1); w = exp_c8(z); t = exp(t)
        case (2); w = log_c8(z); t = log(t)
        case (3); w = sqrt_c8(z); t = sqrt(t)
        case (4); w = sin_c8(z); t = sin(t)
        case (5); w = cos_c8(z); t = cos(t)
        case (6); w = tan_c8(z); t = tan(t)
        case (7); w = sinh_c8(z); t = sinh(t)
        case (8); w = cosh_c8(z); t = cosh(t)
        case (9); w = tanh_c8(z); t = tanh(t)
        case (10); w = asin_c8(z); t = asin(t)
        case (11); w = acos_c8(z); t = acos(t)
        case (12); w = atan_c8(z); t = atan(t)
        case (13); w = asinh_c8(z); t = asinh(t)
        case (14); w = acosh_c8(z); t = acosh(t)
        case (15); w = atanh_c8(z); t = atanh(t)
        case (16); w = power_c8_i8(z, 5_int64); t = t**5
        case (17); w = quotient_c8(cmplx(aimag(z), 1.0_r, r), z); t = cmplx(aimag(t), 1.0_q, q)/t
        end select
        if (.not. abs(t) < 1.0e300_q) return
        e = real(abs(cmplx(w, kind=q) - t)/spacing(real(abs(t), r)), r)
        if (.not. e <= worst(f)) then
            worst(f) = e
            worst_place(f) = z
        end if
    end subroutine measure

    subroutine check_edges()   !! branch cuts: the sign of a zero chooses the side
        real(r), parameter :: pi = acos(-1.0_r)
        real(r) :: minus_zero
        minus_zero = sign(0.0_r, -1.0_r)
        call expect(sqrt_c8(cmplx(-4.0_r, 0.0_r, r)), cmplx(0.0_r, 2.0_r, r), 'sqrt above the cut')
        call expect(sqrt_c8(cmplx(-4.0_r, minus_zero, r)), cmplx(0.0_r, -2.0_r, r), 'sqrt below the cut')
        call expect(log_c8(cmplx(-1.0_r, 0.0_r, r)), cmplx(0.0_r, pi, r), 'log above the cut')
        call expect(log_c8(cmplx(-1.0_r, minus_zero, r)), cmplx(0.0_r, -pi, r), 'log below the cut')
        call expect(acos_c8(cmplx(0.5_r, 0.0_r, r)), cmplx(acos(0.5_r), minus_zero, r), 'acos of a real number')
        call expect(power_c8_c8((0.0_r, 0.0_r), (2.0_r, 1.0_r)), (0.0_r, 0.0_r), 'power of zero')
        call expect(quotient_c8((1.0e300_r, 2.0e300_r), (1.0e300_r, 1.0e300_r)), (1.5_r, 0.5_r), 'quotient of large numbers')
        call expect(sqrt_c8(cmplx(1.0e-320_r, 1.0e-320_r, r)), cmplx(sqrt(cmplx(1.0e-320_r, 1.0e-320_r, q)), kind=r), &
                    'sqrt of a small number')
        call expect(sqrt_c8(cmplx(1.0e308_r, 1.0e308_r, r)), cmplx(sqrt(cmplx(1.0e308_r, 1.0e308_r, q)), kind=r), &
                    'sqrt of a large number')
    end subroutine check_edges

    subroutine check_powers()   !! z**p rounded from 33 digits: real, whole, half and complex exponents, z near 1 and the axes
        complex(r) :: p, w
        complex(q) :: t
        real(r) :: largest
        integer :: k, different
        different = 0
        largest = 0
        do i = 1, 20000
            call random_number(a)
            x = sign(10.0_r**(a(1)*8 - 4), a(3) - 0.5_r)
            y = sign(10.0_r**(a(2)*8 - 4), a(4) - 0.5_r)
            call random_number(a)
            p = cmplx(20*a(1) - 10, 20*a(2) - 10, r)
            k = mod(i, 8)
            if (k < 4) p = real(p)
            if (k == 1) p = anint(real(p))
            if (k == 2) p = anint(real(p)) + 0.5_r
            if (k == 3) x = 1 + x*1.0e-9_r
            if (k == 5) y = y*1.0e-12_r
            if (k == 6) x = 0
            if (k == 7) y = 0
            z = cmplx(x, y, r)
            w = power_c8_c8(z, p)
            t = power_c16_c16(cmplx(z, kind=q), cmplx(p, kind=q))
            if (abs(t) > 1.0e-290_q .and. abs(t) < 1.0e300_q) then
                w = quick_power(z, p)
                largest = max(largest, units(real(w), real(t)), units(aimag(w), aimag(t)))
                w = power_c8_c8(z, p)
            end if
            if (all(transfer(w, [0_int64]) == transfer(cmplx(t, kind=r), [0_int64]))) cycle
            different = different + 1
            if (different < 4) print '(a, 8es25.16)', 'power: ', z, p, w, cmplx(t, kind=r)
        end do
        print '(a, f9.4)', 'quick power', largest
        if (.not. largest < 1) then
            print *, 'wrong: a part of a quick power has an error of 1 unit'
            is_wrong = .true.
        end if
        if (different == 0) return
        print *, 'wrong: last bits of powers, ', different
        is_wrong = .true.
    end subroutine check_powers

    elemental function units(w, t) result(e)          !! the error of w in units of its last place
        real(r), intent(in) :: w
        real(q), intent(in) :: t
        real(r) :: e
        e = real(abs(w - t)/spacing(real(t, r)), r)
    end function units

    subroutine expect(w, t, name)
        complex(r), intent(in) :: w, t
        character(*), intent(in) :: name
        if (abs(w - t) <= 4*spacing(abs(t)) .and. sign(1.0_r, aimag(w))*sign(1.0_r, aimag(t)) > 0) return
        print *, 'wrong: ', name, w, t
        is_wrong = .true.
    end subroutine expect

end program test_complex
