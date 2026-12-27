!> The end of a program after an error that only the running program can find.
!> The compiler supplies put_error_byte, an operation of the system.
module fortrt_stop
  implicit none
  private
  public :: fail, end_text

  interface
    subroutine put_error_byte(byte)
      integer, intent(in) :: byte
    end subroutine put_error_byte
  end interface

contains

  subroutine fail(message)
    character(len=*), intent(in) :: message
    call end_text(message)
    stop 2
  end subroutine fail

  !> stop 'text'
  subroutine end_text(text)
    character(len=*), intent(in) :: text
    integer :: i
    do i = 1, len(text)
      call put_error_byte(ichar(text(i:i)))
    end do
    call put_error_byte(10)
  end subroutine end_text

end module fortrt_stop
