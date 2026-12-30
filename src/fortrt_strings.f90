!> Operations on texts whose length is known only while the program runs, as the
!> language defines them. Compilers call these procedures by their names.
module fortrt_strings
  use, intrinsic :: iso_fortran_env, only: int64
  use, intrinsic :: iso_c_binding, only: c_loc
  implicit none
  private
  public :: assign, compare, find, trimmed, fill_highest

  interface
    subroutine fortrt_copy_memory(to, from, bytes)
      import :: int64
      integer(int64), intent(in) :: to, from, bytes
    end subroutine fortrt_copy_memory
  end interface

contains

  !> target = source: cut, or filled with spaces. forward = 0 if source and target
  !> overlap and the target stands behind the source.
  subroutine assign(target, source, forward)
    character(len=*), intent(inout), target :: target
    character(len=*), intent(in), target :: source
    integer, intent(in) :: forward
    integer, parameter :: short = 24                 ! up to here a loop is faster than a copy of memory
    integer :: i, count, piece
    integer(int64) :: to, from
    count = min(len(target), len(source))
    if (count <= short) then
      if (forward /= 0) then
        do i = 1, count
          target(i:i) = source(i:i)
        end do
      else
        do i = count, 1, -1
          target(i:i) = source(i:i)
        end do
      end if
    else
      to = transfer(c_loc(target), to)
      from = transfer(c_loc(source), from)
      piece = count
      if (forward == 0 .and. to > from .and. to - from < count) piece = int(to - from)
      if (piece == count .or. piece > short) then    ! pieces that do not overlap, the last one first
        i = count
        do while (i > 0)
          piece = min(piece, i)
          i = i - piece
          call fortrt_copy_memory(to + i, from + i, int(piece, int64))
        end do
      else
        do i = count, 1, -1
          target(i:i) = source(i:i)
        end do
      end if
    end if
    if (len(target) > count) call fill_with_spaces(target, count)
  end subroutine assign

  subroutine fill_with_spaces(target, count)         ! behind the first count characters
    character(len=*), intent(inout), target :: target
    integer, intent(in) :: count
    integer :: i, done, more
    integer(int64) :: to
    done = min(len(target), count + 32)
    do i = count + 1, done
      target(i:i) = ' '
    end do
    if (done == len(target)) return
    to = transfer(c_loc(target), to) + count
    done = done - count
    do while (count + done < len(target))            ! what is there is copied behind itself
      more = min(done, len(target) - count - done)
      call fortrt_copy_memory(to + done, to, int(more, int64))
      done = done + more
    end do
  end subroutine fill_with_spaces

  !> -1, 0, 1: a stands in front of b, is equal, stands behind it. The shorter one counts
  !> as filled with spaces.
  function compare(a, b) result(order)
    character(len=*), intent(in) :: a, b
    integer :: order, i, shared
    order = 0
    shared = min(len(a), len(b))
    do i = 1, shared
      if (ichar(a(i:i)) /= ichar(b(i:i))) then
        order = merge(-1, 1, ichar(a(i:i)) < ichar(b(i:i)))
        return
      end if
    end do
    do i = shared + 1, len(a)
      if (ichar(a(i:i)) /= 32) then
        order = merge(-1, 1, ichar(a(i:i)) < 32)
        return
      end if
    end do
    do i = shared + 1, len(b)
      if (ichar(b(i:i)) /= 32) then
        order = merge(-1, 1, 32 < ichar(b(i:i)))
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
