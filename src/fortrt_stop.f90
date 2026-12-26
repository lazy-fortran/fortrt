!> The end of a program after an error that only the running program can find.
!> The compiler supplies put_error_byte, an operation of the system.
module fortrt_stop
  implicit none
  private
  public :: fail

  interface
    subroutine put_error_byte(byte)
      integer, intent(in) :: byte
    end subroutine put_error_byte
  end interface

contains

  subroutine fail(message)
    character(len=*), intent(in) :: message
    integer :: i
    do i = 1, len(message)
      call put_error_byte(ichar(message(i:i)))
    end do
    call put_error_byte(10)
    stop 2
  end subroutine fail

end module fortrt_stop
