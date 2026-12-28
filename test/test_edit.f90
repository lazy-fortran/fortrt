program test_edit
    !! Drawn values with drawn edit descriptors, and bit functions, against the compiler that builds this test.
    use, intrinsic :: iso_fortran_env, only: int64, real32, real64
    use fortrt_edit, only: edit_record, mode_record, put_integer, put_bits, put_real, put_list_real
    use fortrt_intrinsics, only: leadz_i8, trailz_i8, popcnt_i8, poppar_i8, ishftc_i8, modulo_i8
    implicit none
    character(len=6), parameter :: REALS = 'FEDNSG'
    character(len=80) :: got, expected, form
    character(len=2) :: name
    type(edit_record) :: edit
    type(mode_record) :: mode
    integer(int64) :: i, j
    integer :: round, n, width, digits, kind
    real(real64) :: x
    real(real32) :: y
    real :: r(6)
    do round = 1, 200000
        call random_number(r)
        x = (r(1) - 0.5d0)*10d0**int(24*r(2) - 12)
        if (r(3) < 0.05) x = 0
        if (r(3) > 0.9) x = nint(1000*r(1))/8d0     ! often just between two numbers with fewer digits
        width = int(26*r(4))
        digits = int(12*r(5))
        kind = 1 + int(6*r(6))
        if (kind == 2 .or. kind == 3 .or. kind == 6) digits = max(digits, 1)
        name = REALS(kind:kind)
        edit = edit_record(REALS(kind:kind), width, digits, -1)
        if (name == 'N') name = 'EN'
        if (name == 'S') name = 'ES'
        if (kind > 1 .and. width == 0) cycle        ! the width of these is free
        write (form, '("(",a,i0,".",i0,")")') trim(name), width, digits
        expected = ' '
        write (expected, form) x
        got = ' '
        call put_real(x, edit, mode, got, n)
        call check(form)
        i = transfer(x, i)
        if (mod(round, 2) == 0) i = i/2_int64**int(63*r(5))
        digits = min(digits, width)
        edit = edit_record('I', width, digits, -1)
        write (form, '("(i",i0,".",i0,")")') width, digits
        expected = ' '
        write (expected, form) i
        got = ' '
        call put_integer(i, edit, mode, got, n)
        call check(form)
        edit%letter = 'Z'
        edit%digits = max(digits, 1)                ! gfortran 16 takes i = 2**32 for 0 in z2.0
        write (form, '("(z",i0,".",i0,")")') width, edit%digits
        expected = ' '
        write (expected, form) i
        got = ' '
        call put_bits(0_int64, i, 4, edit, got, n)
        call check(form)
        expected = ' '
        write (expected, *) x
        got = ' '
        call put_list_real(x, 8, 25, mode, got(2:), n)
        n = n + 1
        call check('list')
        y = real(x, real32)
        expected = ' '
        write (expected, *) y
        got = ' '
        call put_list_real(real(y, real64), 4, 16, mode, got(2:), n)
        n = n + 1
        call check('list, real32')
        j = transfer(1/(x + 1), j)
        if (leadz_i8(i) /= leadz(i) .or. trailz_i8(i) /= trailz(i)) error stop 'leadz, trailz'
        if (popcnt_i8(i) /= popcnt(i) .or. poppar_i8(i) /= poppar(i)) error stop 'popcnt, poppar'
        if (modulo_i8(i, j) /= modulo(i, j) .or. modulo_i8(-i, j) /= modulo(-i, j)) error stop 'modulo'
    end do
    do n = -64, 64
        if (ishftc_i8(i, int(n, int64), 64_int64) /= ishftc(i, n, 64)) error stop 'ishftc'
        if (ishftc_i8(i, int(n/2, int64), 32_int64) /= ishftc(i, n/2, 32)) error stop 'ishftc of a part'
    end do
    print *, 'values as with the compiler'

contains

    subroutine check(what)
        character(len=*), intent(in) :: what
        if (got(:n) == expected) return
        print *, trim(what), x, i
        print *, '['//got(:n)//'] instead of ['//trim(expected)//']'
        error stop 'edit'
    end subroutine check
end program test_edit
