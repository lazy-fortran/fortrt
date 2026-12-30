!> The end of a program after an error that only the running program can find.
!> The compiler supplies put_error_byte, an operation of the system.
module fortrt_stop
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  private
  public :: fail, warn, fail_check, end_text, announce_text, announce_number, write_digits

  interface
    subroutine put_error_byte(byte)
      integer, intent(in) :: byte
    end subroutine put_error_byte
  end interface

contains

  subroutine fail(message)
    character(len=*), intent(in) :: message
    call end_text(message)
    stop 2, quiet=.true.
  end subroutine fail

  !> A mistake that the compiler was asked to look for. In the message achar(1), achar(2) and achar(3) are the numbers, and achar(4)
  !> says that the first one is not between the others
  subroutine fail_check(first, second, third, message)
    integer(int64), value :: first, second, third
    character(len=*), intent(in) :: message
    integer :: i
    do i = 1, len(message)
      select case (ichar(message(i:i)))
      case (1)
        call put_number(first)
      case (2)
        call put_number(second)
      case (3)
        call put_number(third)
      case (4)
        if (first < second) then
          call put_text('below lower bound of ')
          call put_number(second)
        else
          call put_text('above upper bound of ')
          call put_number(third)
        end if
      case default
        call put_text(message(i:i))
      end select
    end do
    call put_error_byte(10)
    stop 2, quiet=.true.
  end subroutine fail_check

  !> stop 'text'
  subroutine end_text(text)
    character(len=*), intent(in) :: text
    call put_text(text)
    call put_error_byte(10)
  end subroutine end_text

  !> As the library of gfortran: STOP text, ERROR STOP text
  subroutine announce_text(is_error, is_quiet, text)
    integer, value :: is_error, is_quiet
    character(len=*), intent(in) :: text
    if (is_quiet /= 0) return
    if (is_error /= 0) call put_text('ERROR ')
    call put_text('STOP ')
    call end_text(text)
  end subroutine announce_text

  subroutine announce_number(number, is_error, is_quiet)
    integer(int64), value :: number
    integer, value :: is_error, is_quiet
    character(len=20) :: digits
    integer :: first
    call write_digits(number, digits, first)
    call announce_text(is_error, is_quiet, digits(first:20))
  end subroutine announce_number

  subroutine put_number(number)
    integer(int64), intent(in) :: number
    character(len=20) :: digits
    integer :: first
    call write_digits(number, digits, first)
    call put_text(digits(first:20))
  end subroutine put_number

  subroutine write_digits(number, digits, first)     ! in digits(first:20)
    integer(int64), intent(in) :: number
    character(len=20), intent(out) :: digits
    integer, intent(out) :: first
    integer(int64) :: rest
    integer :: i
    rest = abs(number)
    digits = ' '
    first = 21
    do i = 20, 2, -1
      digits(i:i) = achar(48 + int(mod(rest, 10_int64)))
      first = i
      rest = rest/10
      if (rest == 0) exit
    end do
    if (number < 0) then
      first = first - 1
      digits(first:first) = '-'
    end if
  end subroutine write_digits

  subroutine warn(text)                              ! the program goes on
    character(len=*), intent(in) :: text
    call put_text('Fortran runtime warning: '//text)
    call put_error_byte(10)
  end subroutine warn

  subroutine put_text(text)
    character(len=*), intent(in) :: text
    integer :: i
    do i = 1, len(text)
      call put_error_byte(ichar(text(i:i)))
    end do
  end subroutine put_text

end module fortrt_stop
