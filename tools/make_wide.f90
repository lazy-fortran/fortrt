!> Writes the functions for numbers of kind 16 from those of kind 8. The part of both files up to the line of dashes with
!> "From here on" is written by hand.
program make_wide
  implicit none
  character(*), parameter :: old(3) = [character(6) :: "real64", "_c8", "_r8"]
  character(*), parameter :: new(3) = [character(6) :: "r16", "_c16", "_r16"]
  character(*), parameter :: mark = "  ! ------ From here on"

  call make("complex")
  call make("ieee")

contains

  subroutine make(name)
    character(*), intent(in) :: name
    character(200), allocatable :: head(:)
    character(200) :: line
    integer :: from, to, i, status
    allocate (head(0))
    open (newunit=to, file="src/fortrt_wide_"//name//".f90", action="readwrite", status="old")
    do
      read (to, "(a)", iostat=status) line
      if (status /= 0) error stop "a module for kind 16 has no line of dashes"
      head = [head, line]
      if (index(line, mark) == 1) exit
    end do
    open (newunit=from, file="src/fortrt_"//name//".f90", action="read", status="old")
    do
      read (from, "(a)", iostat=status) line
      if (status /= 0) error stop "a module for kind 8 has no line of dashes"
      if (index(line, mark) == 1) exit
    end do
    rewind (to)
    write (to, "(a)") (trim(head(i)), i=1, size(head))
    do
      read (from, "(a)", iostat=status) line
      if (status /= 0) exit
      line = with_kind_16(line)
      if (index(line, "end module") == 1) line = "end module fortrt_wide_"//name
      write (to, "(a)") trim(line)
    end do
    endfile (to)
    close (to)
    close (from)
  end subroutine make

  function with_kind_16(text) result(changed)
    character(*), intent(in) :: text
    character(len(text)) :: changed
    integer :: i, k, behind
    changed = text
    do i = 1, size(old)
      behind = 1
      do
        k = index(changed(behind:), trim(old(i)))
        if (k == 0) exit
        k = k + behind - 1
        changed = changed(:k - 1)//trim(new(i))//changed(k + len_trim(old(i)):)
        behind = k + len_trim(new(i))
      end do
    end do
  end function with_kind_16
end program make_wide
