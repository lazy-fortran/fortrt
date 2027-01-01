!> Files of Linux. The only module that knows its calls.
module fortrt_system
  use, intrinsic :: iso_fortran_env, only: int64
  use, intrinsic :: iso_c_binding, only: c_loc
  use fortrt_boxes, only: address_of
  implicit none
  private
  public :: open_file, close_file, read_file, write_file, set_place, file_size, cut_file, remove_file, can_use, last_error, &
            call_system, find_file, is_folder, system_nanoseconds, system_processors, read_command_words, &
            read_environment_words, read_memory_of, size_of_name
  public :: for_reading, for_writing, for_both, make_new, make_missing

  interface
    subroutine fortrt_system_call(number, a, b, c, d, e, f, result)
      import :: int64
      integer(int64), intent(in) :: number, a, b, c, d, e, f
      integer(int64), intent(out) :: result
    end subroutine fortrt_system_call
  end interface

  integer, parameter :: for_reading = 0, for_writing = 1, for_both = 2       !! flags of open
  integer, parameter :: make_missing = 64, make_new = 64 + 128

  integer(int64), parameter :: c_read = 0, c_write = 1, c_open = 2, c_close = 3, c_place = 8, c_access = 21, c_cut = 77, &
                               c_state = 4, c_remove_folder = 84, &
                               c_remove = 87
  integer, parameter :: not_permitted = 1
  integer, parameter :: is_folder = 21               !! an error
  integer :: last_error = 0                          !! number of the system, 0: none

contains

  subroutine call_system(number, a, b, c, result, d) !! any call with up to four arguments
    integer(int64), intent(in) :: number, a, b, c
    integer(int64), intent(out) :: result
    integer(int64), intent(in), optional :: d
    integer(int64) :: fourth
    fourth = 0
    if (present(d)) fourth = d
    call fortrt_system_call(number, a, b, c, fourth, 0_int64, 0_int64, result)
  end subroutine call_system

  subroutine system(number, a, b, c, result)
    integer(int64), intent(in) :: number, a, b, c
    integer(int64), intent(out) :: result
    call fortrt_system_call(number, a, b, c, 0_int64, 0_int64, 0_int64, result)
    last_error = 0
    if (result < 0) last_error = int(-result)
  end subroutine system

  subroutine open_file(name, flags, file)            ! file < 0: it did not work
    character(len=*), intent(in) :: name
    integer, intent(in) :: flags
    integer, intent(out) :: file
    character(len=len(name) + 1), target :: text
    integer(int64) :: result
    text = name//achar(0)
    call system(c_open, address_of(text), int(flags, int64), 438_int64, result)
    file = int(result)
  end subroutine open_file

  subroutine close_file(file)
    integer, intent(in) :: file
    integer(int64) :: result
    call system(c_close, int(file, int64), 0_int64, 0_int64, result)
  end subroutine close_file

  subroutine read_file(file, text, count)            ! count = 0: end of the file
    integer, intent(in) :: file
    character(len=*), intent(inout), target :: text
    integer, intent(out) :: count
    integer(int64) :: result
    call system(c_read, int(file, int64), address_of(text), len(text, int64), result)
    count = int(max(result, 0_int64))
  end subroutine read_file

  subroutine read_memory_of(file, address, bytes, count)
    integer, intent(in) :: file
    integer(int64), intent(in) :: address, bytes
    integer(int64), intent(out) :: count
    call system(c_read, int(file, int64), address, bytes, count)
    count = max(count, 0_int64)
  end subroutine read_memory_of

  subroutine write_file(file, text)
    integer, intent(in) :: file
    character(len=*), intent(in), target :: text
    integer(int64) :: result, done
    done = 0
    do while (done < len(text))
      call system(c_write, int(file, int64), address_of(text) + done, len(text) - done, result)
      if (result <= 0) return
      done = done + result
    end do
  end subroutine write_file

  subroutine set_place(file, place)
    integer, intent(in) :: file
    integer(int64), intent(in) :: place
    integer(int64) :: result
    call system(c_place, int(file, int64), place, 0_int64, result)
  end subroutine set_place

  function file_size(file) result(bytes)             ! -1: it has none
    integer, intent(in) :: file
    integer(int64) :: bytes, place, ignored
    call system(c_place, int(file, int64), 0_int64, 1_int64, place)
    call system(c_place, int(file, int64), 0_int64, 2_int64, bytes)
    if (bytes < 0) bytes = -1
    if (place >= 0) call system(c_place, int(file, int64), place, 0_int64, ignored)
  end function file_size

  subroutine cut_file(file, bytes)
    integer, intent(in) :: file
    integer(int64), intent(in) :: bytes
    integer(int64) :: result
    call system(c_cut, int(file, int64), bytes, 0_int64, result)
  end subroutine cut_file

  subroutine remove_file(name)
    character(len=*), intent(in) :: name
    character(len=len(name) + 1), target :: text
    integer(int64) :: result
    integer :: error
    text = name//achar(0)
    call system(c_remove, address_of(text), 0_int64, 0_int64, result)
    error = last_error
    if (error /= is_folder .and. error /= not_permitted) return        ! macOS says the second one of a folder
    call system(c_remove_folder, address_of(text), 0_int64, 0_int64, result)
    if (result < 0 .and. error == not_permitted) last_error = error
  end subroutine remove_file

  function can_use(name, mode) result(answer)        ! 0 it exists, 2 write, 4 read
    character(len=*), intent(in) :: name
    integer, intent(in) :: mode
    logical :: answer
    character(len=len(name) + 1), target :: text
    integer(int64) :: result
    text = name//achar(0)
    call system(c_access, address_of(text), int(mode, int64), 0_int64, result)
    answer = result == 0
  end function can_use

  !> The device and the number of a file, which are the same for all its names. 0: there is no such file
  subroutine find_file(name, device, number)
    character(len=*), intent(in) :: name
    integer(int64), intent(out) :: device, number
    character(len=len(name) + 1), target :: text
    character(len=144), target :: state
    integer(int64) :: result
    text = name//achar(0)
    state = ' '
    call system(c_state, address_of(text), address_of(state), 0_int64, result)
    device = 0
    number = 0
    if (result /= 0) return
    device = transfer(state(1:8), 0_int64)
    number = transfer(state(9:16), 0_int64)
  end subroutine find_file

  function size_of_name(name) result(bytes)          ! -1: there is no such file
    character(len=*), intent(in) :: name
    integer(int64) :: bytes, result
    character(len=len(name) + 1), target :: text
    character(len=144), target :: state
    text = name//achar(0)
    state = ' '
    call system(c_state, address_of(text), address_of(state), 0_int64, result)
    bytes = -1
    if (result == 0) bytes = transfer(state(49:56), 0_int64)
  end function size_of_name

  function system_nanoseconds(clock) result(time)
    integer, intent(in) :: clock
    integer(int64) :: time, ignored
    integer(int64), target :: parts(2)
    parts = 0
    call call_system(228_int64, int(clock, int64), transfer(c_loc(parts), 0_int64), 0_int64, ignored)
    time = parts(1)*1000000000_int64 + parts(2)
  end function system_nanoseconds

  function system_processors() result(count)         !! that this program can use, 0: not known
    integer :: count
    integer(int64), target :: set(128)
    integer(int64) :: length
    set = 0
    count = 0
    call call_system(204_int64, 0_int64, 1024_int64, transfer(c_loc(set), 0_int64), length)
    if (length > 0) count = sum(popcnt(set))
  end function system_processors

  subroutine read_command_words(text, count)
    character(len=*), intent(inout) :: text
    integer, intent(out) :: count
    call read_all('/proc/self/cmdline', text, count)
  end subroutine read_command_words

  subroutine read_environment_words(text, count)
    character(len=*), intent(inout) :: text
    integer, intent(out) :: count
    call read_all('/proc/self/environ', text, count)
  end subroutine read_environment_words

  subroutine read_all(name, text, count)
    character(len=*), intent(in) :: name
    character(len=*), intent(inout) :: text
    integer, intent(out) :: count
    integer :: file, step
    count = 0
    call open_file(name, for_reading, file)
    if (file < 0) return
    do while (count < len(text))
      call read_file(file, text(count + 1:), step)
      if (step == 0) exit
      count = count + step
    end do
    call close_file(file)
  end subroutine read_all

end module fortrt_system
