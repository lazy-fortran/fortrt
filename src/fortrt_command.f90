!> The command line, the environment and other programs, from Linux.
module fortrt_command
  use, intrinsic :: iso_fortran_env, only: int32, int64
  use, intrinsic :: iso_c_binding, only: c_loc
  use fortrt_boxes, only: address_of
  use fortrt_system, only: call_system, open_file, read_file, close_file, for_reading, read_command_words
  use fortrt_stop, only: fail
  use fortrt_units, only: flush_all
  implicit none
  private
  public :: command_argument_count_any, get_command_argument_any, get_command_any, get_environment_variable_any, &
            execute_command_line_any, compiler_version_any, compiler_options_any

  interface
    subroutine fortrt_get_environment(address)       !! of the list that C keeps, 0: the program has no C
      import :: int64
      integer(int64), intent(out) :: address
    end subroutine fortrt_get_environment
    subroutine fortrt_get_arguments(address)         !! the same for the command line
      import :: int64
      integer(int64), intent(out) :: address
    end subroutine fortrt_get_arguments
    subroutine fortrt_copy_memory(to, from, bytes)
      import :: int64
      integer(int64), intent(in) :: to, from, bytes
    end subroutine fortrt_copy_memory
  end interface

  integer, parameter :: room = 131072
  character(len=:), allocatable :: words             !! the arguments, each with a byte 0 behind it
  integer :: bytes = -1

contains

  subroutine read_text(name, text, count)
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
  end subroutine read_text

  subroutine read_environment(text, count)           ! each variable with a byte 0 behind it
    character(len=*), intent(inout) :: text
    integer, intent(out) :: count
    integer(int64) :: list
    call fortrt_get_environment(list)
    if (list == 0) then
      call read_text('/proc/self/environ', text, count)
    else
      call read_list(list, text, count)
    end if
  end subroutine read_environment

  subroutine read_list(start, text, count)           ! addresses of texts that end with a byte 0, and 0 behind the last one
    integer(int64), intent(in) :: start
    character(len=*), intent(inout), target :: text
    integer, intent(out) :: count
    integer(int64), target :: place(1)
    integer(int64) :: list, at
    list = start
    count = 0
    do
      call fortrt_copy_memory(transfer(c_loc(place), 0_int64), list, 8_int64)
      if (place(1) == 0) return
      at = place(1)
      do while (count < len(text))
        count = count + 1
        call fortrt_copy_memory(address_of(text(count:count)), at, 1_int64)
        at = at + 1
        if (text(count:count) == achar(0)) exit
      end do
      list = list + 8
    end do
  end subroutine read_list

  !> Argument number, 0 for the program itself. The program can stand behind the one that starts it
  subroutine find_argument(number, first, last)
    integer, intent(in) :: number
    integer, intent(out) :: first, last              !! first > last + 1: there is none
    integer(int64) :: list
    integer :: i
    if (bytes < 0) then
      allocate (character(len=room) :: words)
      call fortrt_get_arguments(list)
      if (list == 0) then
        call read_command_words(words, bytes)
      else
        call read_list(list, words, bytes)
      end if
    end if
    first = 1
    last = -1
    do i = 0, number + skipped()
      if (first > bytes) then
        last = -1
        first = 2
        return
      end if
      last = first + index(words(first:bytes), achar(0)) - 2
      if (i < number + skipped()) first = last + 2
    end do
  end subroutine find_argument

  function skipped() result(count)                   ! 1 behind the program `starter` of FortOS
    integer :: count, last
    count = 0
    last = index(words(1:bytes), achar(0)) - 1
    if (last < 7) return
    if (words(last - 6:last) == 'starter') count = 1
  end function skipped

  function command_argument_count_any() result(count)
    integer :: count, first, last
    count = 0
    do
      call find_argument(count + 1, first, last)
      if (last < first - 1) exit
      count = count + 1
    end do
  end function command_argument_count_any

  subroutine give(text, value, length, status)
    character(len=*), intent(in) :: text
    character(len=*), intent(out), optional :: value
    integer(int64), intent(out), optional :: length, status
    if (present(value)) value = text
    if (present(length)) length = len(text)
    if (.not. present(status)) return
    status = 0
    if (present(value)) then
      if (len(value) < len(text)) status = -1
    end if
  end subroutine give

  subroutine get_command_argument_any(number, value, length, status, errmsg)
    integer(int64), intent(in) :: number
    character(len=*), intent(out), optional :: value
    integer(int64), intent(out), optional :: length, status
    character(len=*), intent(inout), optional :: errmsg
    integer :: first, last
    last = -1
    first = 2
    if (number >= 0) call find_argument(int(number), first, last)
    if (last >= first - 1) then
      call give(words(first:last), value, length, status)
      return
    end if
    call give('', value, length, status)
    if (present(status)) status = 42
    if (present(errmsg)) errmsg = 'there is no such argument'
  end subroutine get_command_argument_any

  subroutine get_command_any(command, length, status, errmsg)
    character(len=*), intent(out), optional :: command
    integer(int64), intent(out), optional :: length, status
    character(len=*), intent(inout), optional :: errmsg
    integer :: first, last, i
    character(len=:), allocatable :: text
    call find_argument(0, first, last)
    text = words(first:max(bytes - 1, first - 1))
    do i = 1, len(text)
      if (text(i:i) == achar(0)) text(i:i) = ' '
    end do
    call give(text, command, length, status)
    if (present(errmsg) .and. present(status)) then
      if (status /= 0) errmsg = 'the command is longer'
    end if
  end subroutine get_command_any

  subroutine get_environment_variable_any(name, value, length, status, trim_name, errmsg)
    character(len=*), intent(in) :: name
    character(len=*), intent(out), optional :: value
    integer(int64), intent(out), optional :: length, status
    logical, intent(in), optional :: trim_name
    character(len=*), intent(inout), optional :: errmsg
    character(len=:), allocatable :: all, wanted
    integer :: count, first, last
    logical :: is_cut
    is_cut = .true.
    if (present(trim_name)) is_cut = trim_name
    wanted = name//'='
    if (is_cut) wanted = trim(name)//'='
    allocate (character(len=room) :: all)
    call read_environment(all, count)
    first = 1
    do while (first <= count)
      last = first + index(all(first:count), achar(0)) - 2
      if (last < first - 1) last = count
      if (last - first + 1 >= len(wanted)) then
        if (all(first:first + len(wanted) - 1) == wanted) then
          call give(all(first + len(wanted):last), value, length, status)
          return
        end if
      end if
      first = last + 2
    end do
    call give('', value, length, status)
    if (present(status)) status = 1
    if (present(errmsg)) errmsg = 'there is no such variable'
  end subroutine get_environment_variable_any

  !> By the shell, as with the function system of C
  subroutine execute_command_line_any(command, wait, exitstat, cmdstat, cmdmsg)
    character(len=*), intent(in) :: command
    logical, intent(in), optional :: wait
    integer(int64), intent(inout), optional :: exitstat
    integer(int64), intent(out), optional :: cmdstat
    character(len=*), intent(inout), optional :: cmdmsg
    character(len=:), allocatable, target :: text, variables
    character(len=8), target :: shell, option
    integer(int64), target :: arguments(4), environment(2000)
    integer(int32), target :: state
    integer(int64) :: child, result
    integer :: count, first, n
    logical :: waits
    call flush_all()
    text = command//achar(0)
    shell = '/bin/sh'//achar(0)
    option = '-c'//achar(0)
    arguments = [address_of(shell), address_of(option), address_of(text), 0_int64]
    allocate (character(len=room) :: variables)
    call read_environment(variables, count)
    first = 1
    n = 0
    do while (first <= count .and. n < size(environment) - 1)
      n = n + 1
      environment(n) = address_of(variables(first:first))
      first = first + index(variables(first:count), achar(0))
    end do
    environment(n + 1) = 0
    waits = .true.
    if (present(wait)) waits = wait
    if (present(cmdstat)) cmdstat = 0
    call call_system(57_int64, 0_int64, 0_int64, 0_int64, child)           ! fork
    if (child == 0) then
      call call_system(59_int64, address_of(shell), transfer(c_loc(arguments), 0_int64), &
                       transfer(c_loc(environment), 0_int64), result)
      call call_system(231_int64, 127_int64, 0_int64, 0_int64, result)
    end if
    if (child < 0) then
      if (.not. present(cmdstat)) call fail('the command cannot be started')
      cmdstat = 1
      if (present(cmdmsg)) cmdmsg = 'the command cannot be started'
      return
    end if
    if (.not. waits) return
    state = 0
    do                                               ! a signal can end the call before the child ends
      call call_system(61_int64, child, transfer(c_loc(state), 0_int64), 0_int64, result)
      if (result /= -4) exit
    end do
    if (present(exitstat)) then
      exitstat = iand(ishft(int(state, int64), -8), 255_int64)
      if (iand(state, 127) /= 0) exitstat = 128 + iand(state, 127)
    end if
    if (iand(state, 65407) == 127*256 .or. iand(state, 65407) == 126*256) then   ! the shell found no such command
      if (present(cmdstat)) cmdstat = 3
      if (present(cmdmsg)) cmdmsg = 'Invalid command line'
    end if
  end subroutine execute_command_line_any

  function compiler_version_any() result(text)
    character(len=24) :: text                        ! programs look for GCC at the start, as they do for __GNUC__
    text = 'GCC version 16.1.0 (ffc)'
  end function compiler_version_any

  function compiler_options_any() result(text)
    character(len=1) :: text
    text = ' '
  end function compiler_options_any

end module fortrt_command
