!> System operations on FortOS. Files answer "not supported" until D4.
module fortrt_system
  use, intrinsic :: iso_fortran_env, only: int64
  use fortrt_boxes, only: address_of
  implicit none
  private
  public :: open_file, close_file, read_file, write_file, set_place, file_size, cut_file, remove_file, can_use, last_error, &
            call_system, find_file, is_folder, system_nanoseconds, read_command_words, read_memory_of, size_of_name
  public :: for_reading, for_writing, for_both, make_new, make_missing

  interface
    subroutine fortrt_system_call(number, a, b, c, d, e, f, result)
      import :: int64
      integer(int64), intent(in) :: number, a, b, c, d, e, f
      integer(int64), intent(out) :: result
    end subroutine fortrt_system_call
  end interface

  integer, parameter :: for_reading = 0, for_writing = 1, for_both = 2
  integer, parameter :: make_missing = 64, make_new = 64 + 128
  integer, parameter :: is_folder = 21
  integer, parameter :: not_supported = 38
  integer :: last_error = 0

contains

  subroutine call_system(number, a, b, c, result)
    integer(int64), intent(in) :: number, a, b, c
    integer(int64), intent(out) :: result
    result = -int(not_supported, int64)
    last_error = not_supported
  end subroutine call_system

  subroutine open_file(name, flags, file)
    character(len=*), intent(in) :: name
    integer, intent(in) :: flags
    integer, intent(out) :: file
    file = -1
    last_error = not_supported
  end subroutine open_file

  subroutine close_file(file)
    integer, intent(in) :: file
    last_error = not_supported
  end subroutine close_file

  subroutine read_file(file, text, count)
    integer, intent(in) :: file
    character(len=*), intent(inout), target :: text
    integer, intent(out) :: count
    count = 0
    last_error = not_supported
  end subroutine read_file

  subroutine read_memory_of(file, address, bytes, count)
    integer, intent(in) :: file
    integer(int64), intent(in) :: address, bytes
    integer(int64), intent(out) :: count
    count = 0
    last_error = not_supported
  end subroutine read_memory_of

  function size_of_name(name) result(bytes)
    character(len=*), intent(in) :: name
    integer(int64) :: bytes
    bytes = -1
    last_error = not_supported
  end function size_of_name

  subroutine write_file(file, text)
    integer, intent(in) :: file
    character(len=*), intent(in), target :: text
    last_error = not_supported
  end subroutine write_file

  subroutine set_place(file, place)
    integer, intent(in) :: file
    integer(int64), intent(in) :: place
    last_error = not_supported
  end subroutine set_place

  function file_size(file) result(bytes)
    integer, intent(in) :: file
    integer(int64) :: bytes
    bytes = -1
    last_error = not_supported
  end function file_size

  subroutine cut_file(file, bytes)
    integer, intent(in) :: file
    integer(int64), intent(in) :: bytes
    last_error = not_supported
  end subroutine cut_file

  subroutine remove_file(name)
    character(len=*), intent(in) :: name
    last_error = not_supported
  end subroutine remove_file

  function can_use(name, mode) result(answer)
    character(len=*), intent(in) :: name
    integer, intent(in) :: mode
    logical :: answer
    answer = .false.
    last_error = not_supported
  end function can_use

  subroutine find_file(name, device, number)
    character(len=*), intent(in) :: name
    integer(int64), intent(out) :: device, number
    device = 0
    number = 0
    last_error = not_supported
  end subroutine find_file

  function system_nanoseconds(clock) result(time)
    integer, intent(in) :: clock
    integer(int64) :: time
    if (clock == 0 .or. clock == 1) then
      call fortrt_system_call(29_int64, 6_int64, int(clock, int64), 0_int64, 0_int64, 0_int64, 0_int64, time)
    else
      call fortrt_system_call(14_int64, 1_int64, 0_int64, 0_int64, 0_int64, 0_int64, 0_int64, time)
    end if
  end function system_nanoseconds

  subroutine read_command_words(text, count)
    character(len=*), intent(inout) :: text
    integer, intent(out) :: count
    character(len=600), target :: raw
    integer(int64) :: length
    integer :: i, n
    logical :: in_word
    count = 0
    if (len(text) < 8) return
    text(1:8) = 'program'//achar(0)
    count = 8
    raw = ' '
    call fortrt_system_call(23_int64, 5_int64, address_of(raw), 0_int64, 0_int64, 0_int64, 0_int64, length)
    n = int(min(max(length, 0_int64), 600_int64))
    in_word = .false.
    do i = 1, n
      if (raw(i:i) == ' ' .or. raw(i:i) == achar(9)) then
        if (in_word .and. count < len(text)) then
          count = count + 1
          text(count:count) = achar(0)
          in_word = .false.
        end if
      else if (count < len(text)) then
        count = count + 1
        text(count:count) = raw(i:i)
        in_word = .true.
      end if
    end do
    if (in_word .and. count < len(text)) then
      count = count + 1
      text(count:count) = achar(0)
    end if
  end subroutine read_command_words

end module fortrt_system
