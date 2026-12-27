program test_intrinsics
    !! Functions between reals and integers and powers of integers against those of the compiler, bit by bit
    use, intrinsic :: iso_fortran_env, only: int64, real64
    use fortrt_intrinsics, only: aint_r8, anint_r8, ceiling_r8, floor_r8, mod_r8, modulo_r8, nint_r8, power_i8_i8
    implicit none
    integer, parameter :: DRAWS = 1000000
    real(real64) :: r(4), x, p
    integer(int64) :: n, k
    integer :: i

    do i = 1, DRAWS
        call random_number(r)
        x = (2*r(1) - 1)*2.0_real64**int(120*r(2) - 60)
        p = (2*r(3) - 1)*2.0_real64**int(120*r(4) - 60)
        if (mod(i, 3) == 0) x = nint(100*r(1) - 50)/2.0_real64
        if (mod(i, 4) == 0) p = nint(20*r(2) - 10)/2.0_real64
        if (mod(i, 50) == 0) x = x*2.0_real64**int(1900*r(3) - 950)
        if (mod(i, 50) == 0) p = p*2.0_real64**int(1900*r(1) - 950)
        if (mod(i, 97) == 0) p = transfer(int(1000*r(3) + 1, int64), p)    ! subnormal
        if (abs(p) <= 0) p = 1
        call compare('aint', aint_r8(x), aint(x))
        call compare('anint', anint_r8(x), anint(x))
        call compare('mod', mod_r8(x, p), mod(x, p))
        call compare('modulo', modulo_r8(x, p), modulo(x, p))
        if (abs(x) < 9.0e18_real64) then
            call compare('nint', real(nint_r8(x), real64), real(nint(x, int64), real64))
            call compare('floor', real(floor_r8(x), real64), real(floor(x, int64), real64))
            call compare('ceiling', real(ceiling_r8(x), real64), real(ceiling(x, int64), real64))
        end if
        n = int(41*r(1)) - 20
        k = int(15*r(2))
        if (power_i8_i8(n, k) /= n**k) error stop 'power of integers'
    end do
    do i = 0, 5
        if (power_i8_i8(-1_int64, -int(i, int64)) /= (-1)**i) error stop 'power of -1'
        if (power_i8_i8(1_int64, -int(i, int64)) /= 1) error stop 'power of 1'
        if (i > 0 .and. power_i8_i8(-3_int64, -int(i, int64)) /= 0) error stop 'negative power'
    end do
    print '(a)', 'intrinsics: passed'

contains

    subroutine compare(name, value, expected)
        character(len=*), intent(in) :: name
        real(real64), intent(in) :: value, expected
        if (transfer(value, 1_int64) == transfer(expected, 1_int64)) return
        print '(a,4(1x,es24.16))', name, x, p, value, expected
        error stop 'intrinsics: failed'
    end subroutine compare
end program test_intrinsics
