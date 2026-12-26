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
    print '(a)', 'strings: passed'
contains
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
