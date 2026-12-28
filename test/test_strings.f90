program test_strings
    !! Drawn texts of every length up to 6, against the same operations of the compiler that builds this test.
    use fortrt_strings, only: assign, compare, find, trimmed
    implicit none
    character(len=1), parameter :: LETTERS(5) = [' ', 'a', 'b', achar(9), achar(200)]
    character(len=6) :: a, b, x, y
    integer :: i, k, m, n, order, from, to
    real :: r(12)
    do i = 1, 200000
        call random_number(r)
        do k = 1, 6
            a(k:k) = LETTERS(1 + int(5*r(k)))
            b(k:k) = LETTERS(1 + int(5*r(6 + k)))
        end do
        m = mod(i, 7)
        n = mod(i/7, 7)
        order = 0
        do k = 1, 6
            ! achar(200) stands behind all other letters, which not every compiler's < respects
            if (k <= m .and. k <= n) order = iachar(a(k:k)) - iachar(b(k:k))
            if (k <= m .and. k > n) order = iachar(a(k:k)) - 32
            if (k > m .and. k <= n) order = 32 - iachar(b(k:k))
            if (order /= 0) exit
        end do
        if (compare(a(:m), b(:n)) /= sign(min(abs(order), 1), order)) error stop 'compare'
        if ((compare(a(:m), b(:n)) == 0) .neqv. a(:m) == b(:n)) error stop 'equal'
        if (find(a(:m), b(:n)) /= index(a(:m), b(:n))) error stop 'find'
        if (trimmed(a(:m)) /= len_trim(a(:m))) error stop 'trimmed'
        x = 'xxxxxx'
        y = x
        call assign(x(:m), a(:n), 1)
        y(:m) = a(:n)
        if (x /= y) error stop 'assign'
        ! parts of the same text
        from = 1 + mod(i/49, 3)
        to = 1 + mod(i/147, 3)
        x = a
        y = a
        call move(x, from, to)
        y(to:to + 3) = a(from:from + 3)
        if (x /= y) error stop 'assign with overlap'
    end do
    call check_long_texts()
    print '(a)', 'strings: passed'
contains
    subroutine check_long_texts()
        !! Parts of a long text, copied within it and filled with spaces, against a copy of the whole text.
        character(len=200) :: whole, moved, wanted
        integer :: k, from, to, count, length
        do k = 1, 200
            whole(k:k) = achar(33 + mod(7*k, 90))
        end do
        do from = 1, 200, 7
            do to = 1, 200, 5
                do count = 1, 201 - max(from, to), 3
                    length = min(201 - to, count + mod(count*11, 90))
                    moved = whole
                    call move_part(moved, from, count, to, length)
                    wanted = whole
                    do k = 1, length
                        wanted(to + k - 1:to + k - 1) = ' '
                        if (k <= count) wanted(to + k - 1:to + k - 1) = whole(from + k - 1:from + k - 1)
                    end do
                    do k = 1, 200
                        if (moved(k:k) /= wanted(k:k)) error stop 'assign of long texts'
                    end do
                end do
            end do
        end do
    end subroutine check_long_texts
    subroutine move_part(text, from, count, to, length)
        character(len=*), intent(inout), target :: text
        integer, intent(in) :: from, count, to, length
        character(len=:), pointer :: source, place
        source => text(from:from + count - 1)
        place => text(to:to + length - 1)
        call pass_on(place, source, merge(1, 0, to <= from))
    end subroutine move_part
    subroutine move(text, from, to)
        character(len=6), intent(inout), target :: text
        integer, intent(in) :: from, to
        character(len=:), pointer :: source, place
        source => text(from:from + 3)
        place => text(to:to + 3)
        call pass_on(place, source, merge(1, 0, to <= from))
    end subroutine move
    subroutine pass_on(place, source, forward)
        character(len=:), pointer, intent(in) :: place, source
        integer, intent(in) :: forward
        call assign(place, source, forward)
    end subroutine pass_on
end program test_strings

subroutine fortrt_copy_memory(to, from, bytes)
    !! The compiler that uses the library supplies this copy, which runs from the first byte to the last.
    use, intrinsic :: iso_c_binding, only: c_null_ptr, c_f_pointer, c_int8_t
    use, intrinsic :: iso_fortran_env, only: int64
    implicit none
    integer(int64), intent(in) :: to, from, bytes
    integer(c_int8_t), pointer :: target(:), source(:)
    integer(int64) :: i
    call c_f_pointer(transfer(to, c_null_ptr), target, [bytes])
    call c_f_pointer(transfer(from, c_null_ptr), source, [bytes])
    do i = 1, bytes
        target(i) = source(i)
    end do
end subroutine fortrt_copy_memory
