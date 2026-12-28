!> Operations on texts whose length is known only while the program runs, as the
!> language defines them. Compilers call these procedures by their names.
module fortrt_strings
  implicit none
  private
  public :: assign, compare, find, trimmed, fill_highest

contains

  !> target = source: cut, or filled with spaces. forward = 0 if source and target
  !> overlap and the target stands behind the source.
  subroutine assign(target, source, forward)
    character(len=*), intent(inout) :: target
    character(len=*), intent(in) :: source
    integer, intent(in) :: forward
    integer :: i, count
    count = min(len(target), len(source))
    if (forward /= 0) then
      do i = 1, count
        target(i:i) = source(i:i)
      end do
    else
      do i = count, 1, -1
        target(i:i) = source(i:i)
      end do
    end if
    do i = count + 1, len(target)
      target(i:i) = ' '
    end do
  end subroutine assign

  !> -1, 0, 1: a stands in front of b, is equal, stands behind it. The shorter one counts
  !> as filled with spaces.
  function compare(a, b) result(order)
    character(len=*), intent(in) :: a, b
    integer :: order, i, x, y
    order = 0
    do i = 1, max(len(a), len(b))
      x = 32
      y = 32
      if (i <= len(a)) x = ichar(a(i:i))
      if (i <= len(b)) y = ichar(b(i:i))
      if (x /= y) then
        order = 1
        if (x < y) order = -1
        return
      end if
    end do
  end function compare

  !> index(text, part)
  function find(text, part) result(place)
    character(len=*), intent(in) :: text, part
    integer :: place, i
    do place = 1, len(text) - len(part) + 1
      i = 1
      do while (i <= len(part))
        if (ichar(text(place + i - 1:place + i - 1)) /= ichar(part(i:i))) exit
        i = i + 1
      end do
      if (i > len(part)) return
    end do
    place = 0
  end function find

  !> len_trim(text)
  function trimmed(text) result(length)
    character(len=*), intent(in) :: text
    integer :: length
    do length = len(text), 1, -1
      if (ichar(text(length:length)) /= 32) return
    end do
    length = 0
  end function trimmed

  !> minval of no texts at all
  subroutine fill_highest(text)
    character(len=*), intent(out) :: text
    integer :: i
    do i = 1, len(text)
      text(i:i) = char(255)
    end do
  end subroutine fill_highest

end module fortrt_strings
