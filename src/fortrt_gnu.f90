!> The intrinsic procedures of the dialect gnu about files, processes and time (table gnu_intrinsics of the standard).
!> A function returns 0 or the number of the error. The form with call is call_name.
module fortrt_gnu
  use, intrinsic :: iso_fortran_env, only: int32, int64, real32, real64
  use, intrinsic :: iso_c_binding, only: c_loc
  use fortrt_boxes, only: fortrt_box, stride, address_of, copy_bytes, fortrt_take_memory, fortrt_give_memory, &
                          fortrt_copy_memory
  use fortrt_system, only: call_system, last_error, file_size
  use fortrt_stop, only: end_text, write_digits
  use fortrt_units, only: unit, find_unit, finish_all, flush_all, flush_unit, place_of, move_to, start_line, read_exactly, &
                          write_text
  use fortrt_clock, only: nanoseconds, real_time, split_time, find_offset, fill_numbers
  use fortrt_command, only: command_argument_count_any, get_command_argument_any, get_environment_variable_any, &
                            execute_command_line_any
  implicit none
  private
  public :: access_any, chdir_any, call_chdir_any, chmod_any, call_chmod_any, getcwd_any, call_getcwd_any, link_any, &
            call_link_any, symlnk_any, call_symlnk_any, rename_any, call_rename_any, unlink_any, call_unlink_any, umask_any, &
            call_umask_any, stat_any, call_stat_any, lstat_any, call_lstat_any, fstat_any, call_fstat_any
  public :: fnum_any, isatty_any, ttynam_any, call_ttynam_any, flush_any, ftell_any, call_ftell_any, fseek_any, fgetc_any, &
            call_fgetc_any, fputc_any, call_fputc_any, fget_any, call_fget_any, fput_any, call_fput_any
  public :: iargc_any, getarg_any, getenv_any, system_any, call_system_any, getpid_any, getuid_any, getgid_any, getlog_any, &
            hostnm_any, call_hostnm_any, kill_any, call_kill_any, signal_any, &
            call_signal_any, alarm_any, sleep_any, exit_any, abort_any, backtrace_any, ierrno_any, &
            gerror_any, perror_any
  public :: etime_any, call_etime_any, dtime_any, call_dtime_any, second_any, call_second_any, secnds_any, mclock_any, &
            mclock8_any, time_any, time8_any, ctime_any, call_ctime_any, fdate_any, call_fdate_any, gmtime_any, ltime_any, &
            idate_any, itime_any
  public :: malloc_any, free_any, pause_text, pause_number
  public :: irand_any, rand_any, ran_any, srand_any, cotan_r8, cotan_c8, cotand_r8

  integer(int64), parameter :: s_stat = 4, s_fstat = 5, s_lstat = 6, s_control = 16, s_access = 21, s_sleep = 35, s_process = 39, &
                               s_kill = 62, s_name = 63, s_directory = 79, s_enter = 80, s_rename = 82, s_link = 86, &
                               s_unlink = 87, s_symbolic_link = 88, s_read_link = 89, s_mode = 90, s_mask = 95, s_usage = 98, &
                               s_user = 102, s_group = 104, s_action = 13, s_timer = 38
  integer(int64), parameter :: go_on = 268435456     ! what the signal interrupts in the system is taken up again
  integer(int64), parameter :: alarm_signal = 14
  integer(int64), parameter :: random_start = 123459876
  integer(int64) :: random_state = 1
  real(real32) :: time_before(2) = 0
  integer(int64) :: error_number = 0

contains

  subroutine set(status, value)
    integer(int64), intent(out), optional :: status
    integer(int64), intent(in) :: value
    if (present(status)) status = value
  end subroutine set

  function error_of(number, a, b, c) result(error)   ! of a call of the system, 0: none
    integer(int64), intent(in) :: number, a, b, c
    integer(int64) :: error, result
    call call_system(number, a, b, c, result)
    error = max(-result, 0_int64)
    if (error > 0) error_number = error
  end function error_of

  function with_name(number, name, b) result(error)  ! a call whose first argument is the name of a file
    integer(int64), intent(in) :: number, b
    character(len=*), intent(in) :: name
    integer(int64) :: error
    character(len=:), allocatable, target :: text
    text = trim(name)//achar(0)
    error = error_of(number, address_of(text), b, 0_int64)
  end function with_name

  function with_names(number, first, second) result(error)
    integer(int64), intent(in) :: number
    character(len=*), intent(in) :: first, second
    integer(int64) :: error
    character(len=:), allocatable, target :: text
    text = trim(second)//achar(0)
    error = with_name(number, first, address_of(text))
  end function with_names

  ! ------ Files

  function access_any(name, mode) result(error)
    character(len=*), intent(in) :: name, mode
    integer(int64) :: error, bits
    bits = 0
    if (scan(mode, 'rR') > 0) bits = bits + 4
    if (scan(mode, 'wW') > 0) bits = bits + 2
    if (scan(mode, 'xX') > 0) bits = bits + 1
    if (verify(mode, 'rwxRWX ') > 0) then
      error = 22
    else
      error = with_name(s_access, name, bits)
    end if
  end function access_any

  function chdir_any(name) result(error)
    character(len=*), intent(in) :: name
    integer(int64) :: error
    error = with_name(s_enter, name, 0_int64)
  end function chdir_any

  subroutine call_chdir_any(name, status)
    character(len=*), intent(in) :: name
    integer(int64), intent(out), optional :: status
    call set(status, chdir_any(name))
  end subroutine call_chdir_any

  !> mode: an octal number, or changes such as u+x,go-w
  function chmod_any(name, mode) result(error)
    character(len=*), intent(in) :: name, mode
    integer(int64) :: error, bits, numbers(13)
    integer :: i
    logical :: is_known
    bits = 0
    if (verify(trim(mode), '01234567') == 0) then
      do i = 1, len_trim(mode)
        bits = 8*bits + ichar(mode(i:i)) - 48
      end do
    else
      call read_status(s_stat, name, numbers, error)
      if (error /= 0) return
      bits = iand(numbers(3), 4095_int64)
      call change_mode(trim(mode), bits, is_known)
      if (.not. is_known) then
        error = 22
        return
      end if
    end if
    error = with_name(s_mode, name, bits)
  end function chmod_any

  subroutine change_mode(mode, bits, is_known)
    character(len=*), intent(in) :: mode
    integer(int64), intent(inout) :: bits
    logical, intent(out) :: is_known
    integer(int64) :: who, what
    integer :: i
    character(len=1) :: action
    is_known = .false.
    who = 0
    what = 0
    action = ' '
    do i = 1, len(mode) + 1
      if (i <= len(mode)) then
        if (action == ' ') then
          select case (mode(i:i))
          case ('u')
            who = ior(who, 64_int64)
          case ('g')
            who = ior(who, 8_int64)
          case ('o')
            who = ior(who, 1_int64)
          case ('a')
            who = 73
          case ('+', '-', '=')
            action = mode(i:i)
          case default
            return
          end select
          cycle
        end if
        if (mode(i:i) /= ',') then
          if (index('xwr', mode(i:i)) == 0) return
          what = ior(what, ishft(1_int64, index('xwr', mode(i:i)) - 1))
          cycle
        end if
      end if
      if (action == ' ') return
      if (who == 0) who = 73
      if (action == '+') bits = ior(bits, who*what)
      if (action == '-') bits = iand(bits, not(who*what))
      if (action == '=') bits = ior(iand(bits, not(who*7)), who*what)
      who = 0
      what = 0
      action = ' '
    end do
    is_known = .true.
  end subroutine change_mode

  subroutine call_chmod_any(name, mode, status)
    character(len=*), intent(in) :: name, mode
    integer(int64), intent(out), optional :: status
    call set(status, chmod_any(name, mode))
  end subroutine call_chmod_any

  function getcwd_any(c) result(error)
    character(len=*), intent(out) :: c
    integer(int64) :: error
    character(len=4096), target :: text
    text = achar(0)
    error = error_of(s_directory, address_of(text), len(text, int64), 0_int64)
    c = ' '
    if (index(text, achar(0)) - 1 > len(c)) error = 34         ! ERANGE
    if (error == 0) c = text(1:index(text, achar(0)) - 1)
  end function getcwd_any

  subroutine call_getcwd_any(c, status)
    character(len=*), intent(out) :: c
    integer(int64), intent(out), optional :: status
    integer(int64) :: error
    error = getcwd_any(c)
    call set(status, error)
  end subroutine call_getcwd_any

  function link_any(path1, path2) result(error)
    character(len=*), intent(in) :: path1, path2
    integer(int64) :: error
    error = with_names(s_link, path1, path2)
  end function link_any

  subroutine call_link_any(path1, path2, status)
    character(len=*), intent(in) :: path1, path2
    integer(int64), intent(out), optional :: status
    call set(status, link_any(path1, path2))
  end subroutine call_link_any

  function symlnk_any(path1, path2) result(error)
    character(len=*), intent(in) :: path1, path2
    integer(int64) :: error
    error = with_names(s_symbolic_link, path1, path2)
  end function symlnk_any

  subroutine call_symlnk_any(path1, path2, status)
    character(len=*), intent(in) :: path1, path2
    integer(int64), intent(out), optional :: status
    call set(status, symlnk_any(path1, path2))
  end subroutine call_symlnk_any

  function rename_any(path1, path2) result(error)
    character(len=*), intent(in) :: path1, path2
    integer(int64) :: error
    error = with_names(s_rename, path1, path2)
  end function rename_any

  subroutine call_rename_any(path1, path2, status)
    character(len=*), intent(in) :: path1, path2
    integer(int64), intent(out), optional :: status
    call set(status, rename_any(path1, path2))
  end subroutine call_rename_any

  function unlink_any(path) result(error)
    character(len=*), intent(in) :: path
    integer(int64) :: error
    error = with_name(s_unlink, path, 0_int64)
  end function unlink_any

  subroutine call_unlink_any(path, status)
    character(len=*), intent(in) :: path
    integer(int64), intent(out), optional :: status
    call set(status, unlink_any(path))
  end subroutine call_unlink_any

  function umask_any(mask) result(old)
    integer(int64), intent(in) :: mask
    integer(int64) :: old
    call call_system(s_mask, mask, 0_int64, 0_int64, old)
  end function umask_any

  subroutine call_umask_any(mask, old)
    integer(int64), intent(in) :: mask
    integer(int64), intent(out), optional :: old
    call set(old, umask_any(mask))
  end subroutine call_umask_any

  !> Device, number, mode, links, user, group, special device, bytes, times of use, change and of the entry, bytes of a
  !> block, blocks. name: of the file, or blank and the file itself
  subroutine read_status(number, name, numbers, error, file)
    integer(int64), intent(in) :: number
    character(len=*), intent(in) :: name
    integer(int64), intent(out) :: numbers(13), error
    integer(int64), intent(in), optional :: file
    integer(int64), target :: s(18)                  ! as Linux writes them on x86-64
    integer(int64), parameter :: low = 4294967295_int64
    s = 0
    if (present(file)) then
      error = error_of(number, file, transfer(c_loc(s), 0_int64), 0_int64)
    else
      error = with_name(number, name, transfer(c_loc(s), 0_int64))
    end if
    numbers = [s(1), s(2), iand(s(4), low), s(3), ishft(s(4), -32), iand(s(5), low), s(6), s(7), s(10), s(12), s(14), &
               s(8), s(9)]
  end subroutine read_status

  function stat_any(name, values) result(error)
    character(len=*), intent(in) :: name
    type(fortrt_box), intent(in) :: values
    integer(int64) :: error, numbers(13)
    call read_status(s_stat, name, numbers, error)
    if (error == 0) call fill_numbers(values, numbers)
  end function stat_any

  subroutine call_stat_any(name, values, status)
    character(len=*), intent(in) :: name
    type(fortrt_box), intent(in) :: values
    integer(int64), intent(out), optional :: status
    call set(status, stat_any(name, values))
  end subroutine call_stat_any

  function lstat_any(name, values) result(error)
    character(len=*), intent(in) :: name
    type(fortrt_box), intent(in) :: values
    integer(int64) :: error, numbers(13)
    call read_status(s_lstat, name, numbers, error)
    if (error == 0) call fill_numbers(values, numbers)
  end function lstat_any

  subroutine call_lstat_any(name, values, status)
    character(len=*), intent(in) :: name
    type(fortrt_box), intent(in) :: values
    integer(int64), intent(out), optional :: status
    call set(status, lstat_any(name, values))
  end subroutine call_lstat_any

  function fstat_any(unit, values) result(error)
    integer(int64), intent(in) :: unit
    type(fortrt_box), intent(in) :: values
    integer(int64) :: error, numbers(13)
    call flush_all()
    call read_status(s_fstat, ' ', numbers, error, fnum_any(unit))
    if (error == 0) call fill_numbers(values, numbers)
  end function fstat_any

  subroutine call_fstat_any(unit, values, status)
    integer(int64), intent(in) :: unit
    type(fortrt_box), intent(in) :: values
    integer(int64), intent(out), optional :: status
    call set(status, fstat_any(unit, values))
  end subroutine call_fstat_any

  ! ------ Units

  function fnum_any(number) result(file)             ! as Linux counts them, -1: not connected
    integer(int64), intent(in) :: number
    integer(int64) :: file
    integer :: u
    file = -1
    u = find_unit(int(number))
    if (u == 0) return
    file = unit(u)%file
    if (file < 0) file = -1 - file                   ! f_input, f_output and f_error are -1 to -3
  end function fnum_any

  function isatty_any(unit) result(answer)
    integer(int64), intent(in) :: unit
    logical :: answer
    integer(int64), target :: state(10)
    integer(int64) :: result
    call call_system(s_control, fnum_any(unit), 21505_int64, transfer(c_loc(state), 0_int64), result)
    answer = result == 0
  end function isatty_any

  subroutine call_ttynam_any(unit, name)
    integer(int64), intent(in) :: unit
    character(len=*), intent(out) :: name
    character(len=20), target :: link
    character(len=4096), target :: text
    integer(int64) :: bytes
    name = ' '
    if (.not. isatty_any(unit)) return
    link = '/proc/self/fd/'//achar(48 + int(fnum_any(unit)))//achar(0)
    call call_system(s_read_link, address_of(link), address_of(text), len(text, int64), bytes)
    if (bytes > 0) name = text(1:bytes)
  end subroutine call_ttynam_any

  function ttynam_any(unit) result(name)
    integer(int64), intent(in) :: unit
    character(len=:), allocatable :: name
    character(len=4096) :: text
    call call_ttynam_any(unit, text)
    name = trim(text)
  end function ttynam_any

  subroutine flush_any(number)
    integer(int64), intent(in), optional :: number
    integer :: u
    if (.not. present(number)) then
      call flush_all()
      return
    end if
    u = find_unit(int(number))
    if (u == 0) return
    if (unit(u)%file >= 0) call flush_unit(u)
  end subroutine flush_any

  function ftell_any(number) result(place)
    integer(int64), intent(in) :: number
    integer(int64) :: place
    integer :: u
    place = -1
    u = find_unit(int(number))
    if (u == 0) return
    if (unit(u)%file >= 0) place = place_of(u)
  end function ftell_any

  subroutine call_ftell_any(number, offset)
    integer(int64), intent(in) :: number
    integer(int64), intent(out) :: offset
    offset = ftell_any(number)
  end subroutine call_ftell_any

  subroutine fseek_any(number, offset, whence, status)           ! whence: 0 the beginning, 1 here, 2 the end
    integer(int64), intent(in) :: number, offset, whence
    integer(int64), intent(out), optional :: status
    integer(int64) :: place
    integer :: u
    call set(status, 1_int64)
    u = find_unit(int(number))
    if (u == 0) return
    if (unit(u)%file < 0) return
    place = offset
    if (whence == 1) place = place + place_of(u)
    if (whence == 2) then
      call flush_unit(u)
      place = place + file_size(unit(u)%file)
    end if
    if (place < 0) return
    call move_to(u, place)
    call set(status, 0_int64)
  end subroutine fseek_any

  function fgetc_any(number, c) result(status)       ! -1: end of the file
    integer(int64), intent(in) :: number
    character(len=*), intent(out) :: c
    integer(int64) :: status
    integer :: u
    logical :: has_ended
    c = ' '
    status = -1
    u = find_unit(int(number))
    if (u == 0) return
    call start_line(u)
    call read_exactly(u, 1_int64, has_ended)
    status = -1
    if (has_ended) return
    c = unit(u)%line(1:1)
    call start_line(u)
    status = 0
  end function fgetc_any

  subroutine call_fgetc_any(number, c, status)
    integer(int64), intent(in) :: number
    character(len=*), intent(out) :: c
    integer(int64), intent(out), optional :: status
    integer(int64) :: result
    result = fgetc_any(number, c)
    call set(status, result)
  end subroutine call_fgetc_any

  function fputc_any(number, c) result(status)
    integer(int64), intent(in) :: number
    character(len=*), intent(in) :: c
    integer(int64) :: status
    integer :: u
    status = -1
    u = find_unit(int(number))
    if (u == 0) return
    call write_text(u, c(1:1))
    status = 0
  end function fputc_any

  subroutine call_fputc_any(number, c, status)
    integer(int64), intent(in) :: number
    character(len=*), intent(in) :: c
    integer(int64), intent(out), optional :: status
    call set(status, fputc_any(number, c))
  end subroutine call_fputc_any

  function fget_any(c) result(status)
    character(len=*), intent(out) :: c
    integer(int64) :: status
    status = fgetc_any(5_int64, c)
  end function fget_any

  subroutine call_fget_any(c, status)
    character(len=*), intent(out) :: c
    integer(int64), intent(out), optional :: status
    call call_fgetc_any(5_int64, c, status)
  end subroutine call_fget_any

  function fput_any(c) result(status)
    character(len=*), intent(in) :: c
    integer(int64) :: status
    status = fputc_any(6_int64, c)
  end function fput_any

  subroutine call_fput_any(c, status)
    character(len=*), intent(in) :: c
    integer(int64), intent(out), optional :: status
    call set(status, fputc_any(6_int64, c))
  end subroutine call_fput_any

  ! ------ Processes

  function iargc_any() result(count)
    integer(int64) :: count
    count = command_argument_count_any()
  end function iargc_any

  subroutine getarg_any(pos, value)
    integer(int64), intent(in) :: pos
    character(len=*), intent(out) :: value
    call get_command_argument_any(pos, value)
  end subroutine getarg_any

  subroutine getenv_any(name, value)
    character(len=*), intent(in) :: name
    character(len=*), intent(out) :: value
    call get_environment_variable_any(name, value)
  end subroutine getenv_any

  function system_any(command) result(status)        ! as wait writes it: the status of the end times 256
    character(len=*), intent(in) :: command
    integer(int64) :: status
    status = 0
    call execute_command_line_any(command, exitstat=status)
    status = 256*status
  end function system_any

  subroutine call_system_any(command, status)
    character(len=*), intent(in) :: command
    integer(int64), intent(out), optional :: status
    integer(int64) :: result
    result = system_any(command)
    call set(status, result)
  end subroutine call_system_any

  function getpid_any() result(number)
    integer(int64) :: number
    call call_system(s_process, 0_int64, 0_int64, 0_int64, number)
  end function getpid_any

  function getuid_any() result(number)
    integer(int64) :: number
    call call_system(s_user, 0_int64, 0_int64, 0_int64, number)
  end function getuid_any

  function getgid_any() result(number)
    integer(int64) :: number
    call call_system(s_group, 0_int64, 0_int64, 0_int64, number)
  end function getgid_any

  subroutine getlog_any(c)
    character(len=*), intent(out) :: c
    call get_environment_variable_any('LOGNAME', c)
    if (c == ' ') call get_environment_variable_any('USER', c)
  end subroutine getlog_any

  function hostnm_any(c) result(error)
    character(len=*), intent(out) :: c
    integer(int64) :: error
    character(len=390), target :: names              ! six of 65 bytes, the second one is that of the host
    names = achar(0)
    error = error_of(s_name, address_of(names), 0_int64, 0_int64)
    c = names(66:64 + index(names(66:130), achar(0)))
  end function hostnm_any

  subroutine call_hostnm_any(c, status)
    character(len=*), intent(out) :: c
    integer(int64), intent(out), optional :: status
    integer(int64) :: error
    error = hostnm_any(c)
    call set(status, error)
  end subroutine call_hostnm_any

  function kill_any(pid, sig) result(error)
    integer(int64), intent(in) :: pid, sig
    integer(int64) :: error
    error = error_of(s_kill, pid, sig, 0_int64)
  end function kill_any

  subroutine call_kill_any(pid, sig, status)
    integer(int64), intent(in) :: pid, sig
    integer(int64), intent(out), optional :: status
    call set(status, kill_any(pid, sig))
  end subroutine call_kill_any

  !> The handler before, -1: there is no such signal. A handler is the address of a procedure, 0: what the system does, 1: nothing
  function signal_any(number, handler) result(before)
    integer(int64), intent(in) :: number, handler
    integer(int64) :: before, result
    integer(int64), target :: action(4), old(4)      ! handler, flags, what stands behind the handler, other signals
    action = [handler, go_on, 0_int64, 0_int64]
    old = 0
    before = -1
    call call_system(s_action, number, transfer(c_loc(action), 0_int64), transfer(c_loc(old), 0_int64), result, 8_int64)
    if (result == 0) before = old(1)
    if (result < 0) error_number = -result
  end function signal_any

  subroutine call_signal_any(number, handler, status)
    integer(int64), intent(in) :: number, handler
    integer(int64), intent(out), optional :: status
    call set(status, signal_any(number, handler))
  end subroutine call_signal_any

  subroutine alarm_any(seconds, handler, status)            ! status: the seconds that were left of the alarm before
    integer(int64), intent(in) :: seconds, handler
    integer(int64), intent(out), optional :: status
    integer(int64), target :: time(4), old(4)        ! seconds and microseconds of the repetition and of the first one
    integer(int64) :: left
    left = signal_any(alarm_signal, handler)
    if (left /= -1) then
      time = [0_int64, 0_int64, max(seconds, 0_int64), 0_int64]
      old = 0
      left = -error_of(s_timer, 0_int64, transfer(c_loc(time), 0_int64), transfer(c_loc(old), 0_int64))
      if (left == 0) left = old(3) + merge(1, 0, old(4) > 0)
    end if
    call set(status, left)
  end subroutine alarm_any

  subroutine sleep_any(seconds)
    integer(int64), intent(in) :: seconds
    integer(int64), target :: time(2)
    integer(int64) :: result
    time = [max(seconds, 0_int64), 0_int64]
    call call_system(s_sleep, transfer(c_loc(time), 0_int64), 0_int64, 0_int64, result)
  end subroutine sleep_any

  ! ------ PAUSE

  subroutine pause_text(text)                        ! as the library of gfortran writes and reads it
    character(len=*), intent(in) :: text
    character(len=3) :: answer
    integer(int64) :: status
    integer :: i
    call end_text('PAUSE '//text)
    call end_text('To resume execution, type go.  Other input will terminate the job.')
    answer = ' '
    do i = 1, len(answer)
      status = fget_any(answer(i:i))
      if (status /= 0) exit
      if (answer(i:i) == achar(10)) exit
    end do
    if (answer == 'go'//achar(10)) then
      call end_text('RESUMED')
      return
    end if
    call finish_all()
    stop 0, quiet=.true.
  end subroutine pause_text

  subroutine pause_number(number)
    integer(int64), value :: number
    character(len=20) :: digits
    integer :: first
    call write_digits(number, digits, first)
    call pause_text(digits(first:20))
  end subroutine pause_number

  ! The program ends with stop, because only that writes what waits for standard output
  subroutine exit_any(status)
    integer(int64), intent(in), optional :: status
    integer :: number
    number = 0
    if (present(status)) number = int(iand(status, 255_int64))
    call finish_all()
    stop number, quiet=.true.
  end subroutine exit_any

  subroutine abort_any()                             ! with the status that the shell gives for the signal
    call flush_all()
    call end_text('the program calls abort')
    stop 134, quiet=.true.
  end subroutine abort_any

  subroutine backtrace_any()
    call end_text('backtrace: the procedures around this place are not known')
  end subroutine backtrace_any

  function ierrno_any() result(number)
    integer(int64) :: number
    number = error_number
    if (number == 0) number = last_error
  end function ierrno_any

  subroutine gerror_any(result)
    character(len=*), intent(out) :: result
    character(len=20) :: number
    select case (ierrno_any())
    case (0)
      result = 'Success'
    case (1)
      result = 'Operation not permitted'
    case (2)
      result = 'No such file or directory'
    case (3)
      result = 'No such process'
    case (13)
      result = 'Permission denied'
    case (17)
      result = 'File exists'
    case (20)
      result = 'Not a directory'
    case (21)
      result = 'Is a directory'
    case (22)
      result = 'Invalid argument'
    case default
      write (number, '(i0)') ierrno_any()
      result = 'Error '//number
    end select
  end subroutine gerror_any

  subroutine perror_any(string)
    character(len=*), intent(in) :: string
    character(len=60) :: text
    call gerror_any(text)
    call end_text(trim(string)//': '//trim(text))
  end subroutine perror_any

  ! ------ Time

  subroutine find_used(parts)                        ! seconds of the program and of the system for it
    real(real32), intent(out) :: parts(2)
    integer(int64), target :: usage(18)
    integer(int64) :: result
    usage = 0
    call call_system(s_usage, 0_int64, transfer(c_loc(usage), 0_int64), 0_int64, result)
    parts(1) = real(usage(1) + 1.0e-6_real64*usage(2), real32)
    parts(2) = real(usage(3) + 1.0e-6_real64*usage(4), real32)
  end subroutine find_used

  subroutine put_times(box, parts)
    type(fortrt_box), intent(in) :: box
    real(real32), intent(in), target :: parts(2)
    call copy_bytes(box%address, transfer(c_loc(parts), 0_int64), 4_int64)
    call copy_bytes(box%address + box%dimension(stride, 1), transfer(c_loc(parts), 0_int64) + 4, 4_int64)
  end subroutine put_times

  function etime_any(values) result(time)
    type(fortrt_box), intent(in) :: values
    real(real32) :: time, parts(2)
    call find_used(parts)
    call put_times(values, parts)
    time = parts(1) + parts(2)
  end function etime_any

  subroutine call_etime_any(values, time)
    type(fortrt_box), intent(in) :: values
    real(real32), intent(out) :: time
    time = etime_any(values)
  end subroutine call_etime_any

  function dtime_any(values) result(time)            ! since the call before
    type(fortrt_box), intent(in) :: values
    real(real32) :: time, parts(2)
    call find_used(parts)
    call put_times(values, parts - time_before)
    time = sum(parts - time_before)
    time_before = parts
  end function dtime_any

  subroutine call_dtime_any(values, time)
    type(fortrt_box), intent(in) :: values
    real(real32), intent(out) :: time
    time = dtime_any(values)
  end subroutine call_dtime_any

  function second_any() result(time)
    real(real32) :: time, parts(2)
    call find_used(parts)
    time = parts(1) + parts(2)
  end function second_any

  subroutine call_second_any(time)
    real(real64), intent(out) :: time
    time = second_any()
  end subroutine call_second_any

  function secnds_any(x) result(time)                ! since midnight, less x
    real(real64), intent(in) :: x
    real(real64) :: time
    integer(int64) :: now, offset
    now = nanoseconds(real_time)/1000000             ! milliseconds as from date_and_time
    call find_offset(now/1000, offset)
    time = 1.0e-3_real64*modulo(now + offset*1000, 86400000_int64) - x
  end function secnds_any

  function mclock_any() result(time)
    integer(int64) :: time
    time = mclock8_any()
  end function mclock_any

  function mclock8_any() result(time)                ! microseconds
    integer(int64) :: time
    time = nanoseconds(2)/1000
  end function mclock8_any

  function time_any() result(time)
    integer(int64) :: time
    time = nanoseconds(real_time)/1000000000
  end function time_any

  function time8_any() result(time)
    integer(int64) :: time
    time = time_any()
  end function time8_any

  subroutine find_local(time, t)
    integer(int64), intent(in) :: time
    integer(int64), intent(out) :: t(8)
    integer(int64) :: offset
    call find_offset(time, offset)
    call split_time(time + offset, t)
  end subroutine find_local

  subroutine call_ctime_any(time, result)            ! Thu Jan  1 00:00:00 1970
    integer(int64), intent(in) :: time
    character(len=*), intent(out) :: result
    character(len=*), parameter :: days = 'SunMonTueWedThuFriSat', months = 'JanFebMarAprMayJunJulAugSepOctNovDec'
    character(len=24) :: text
    integer(int64) :: t(8)
    integer :: day, month
    call find_local(time, t)
    day = 3*int(t(7))
    month = 3*int(t(5))
    write (text, '(a,1x,a,1x,i2,1x,i2.2,a,i2.2,a,i2.2,1x,i4)') days(day + 1:day + 3), months(month - 2:month), t(4), &
      t(3), ':', t(2), ':', t(1), t(6)
    result = text
  end subroutine call_ctime_any

  function ctime_any(time) result(text)
    integer(int64), intent(in) :: time
    character(len=24) :: text
    call call_ctime_any(time, text)
  end function ctime_any

  function fdate_any() result(text)
    character(len=24) :: text
    call call_ctime_any(time_any(), text)
  end function fdate_any

  subroutine call_fdate_any(date)
    character(len=*), intent(out) :: date
    call call_ctime_any(time_any(), date)
  end subroutine call_fdate_any

  subroutine put_calendar(values, t)                 ! as struct tm of C
    type(fortrt_box), intent(in) :: values
    integer(int64), intent(in) :: t(8)
    call fill_numbers(values, [t(1), t(2), t(3), t(4), t(5) - 1, t(6) - 1900, t(7), t(8), 0_int64])
  end subroutine put_calendar

  subroutine gmtime_any(time, values)
    integer(int64), intent(in) :: time
    type(fortrt_box), intent(in) :: values
    integer(int64) :: t(8)
    call split_time(time, t)
    call put_calendar(values, t)
  end subroutine gmtime_any

  subroutine ltime_any(time, values)
    integer(int64), intent(in) :: time
    type(fortrt_box), intent(in) :: values
    integer(int64) :: t(8)
    call find_local(time, t)
    call put_calendar(values, t)
  end subroutine ltime_any

  subroutine idate_any(values)
    type(fortrt_box), intent(in) :: values
    integer(int64) :: t(8)
    call find_local(time_any(), t)
    call fill_numbers(values, [t(4), t(5), t(6)])
  end subroutine idate_any

  subroutine itime_any(values)
    type(fortrt_box), intent(in) :: values
    integer(int64) :: t(8)
    call find_local(time_any(), t)
    call fill_numbers(values, [t(3), t(2), t(1)])
  end subroutine itime_any

  ! ------ Numbers

  !> The generator of Park and Miller. i: 0 the next number, 1 from the beginning, otherwise a new start
  function irand_any(i) result(number)
    integer(int64), intent(in), optional :: i
    integer(int64) :: number, choice
    choice = 0
    if (present(i)) choice = i
    if (choice == 1) random_state = random_start
    if (choice /= 0 .and. choice /= 1) call srand_any(choice)
    random_state = modulo(16807*random_state, 2147483647_int64)
    number = random_state
  end function irand_any

  function rand_any(i) result(number)                ! 0 <= number < 1
    integer(int64), intent(in), optional :: i
    real(real32) :: number
    number = real(ishft(irand_any(i) - 1, -9), real32)*2.0_real32**(-22)       ! as many bits as gfortran keeps
  end function rand_any

  function ran_any(i) result(number)
    integer(int64), intent(in), optional :: i
    real(real32) :: number
    number = rand_any(i)
  end function ran_any

  subroutine srand_any(seed)
    integer(int64), intent(in) :: seed
    random_state = modulo(seed, 2147483647_int64)
    if (random_state == 0) random_state = random_start
  end subroutine srand_any

  elemental function cotan_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = 1/tan(x)
  end function cotan_r8

  elemental function cotan_c8(x) result(y)
    complex(real64), intent(in) :: x
    complex(real64) :: y
    y = cos(x)/sin(x)
  end function cotan_c8

  elemental function cotand_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    real(real64), parameter :: degree = 1.7453292519943295769e-2_real64
    real(real64) :: rest
    rest = modulo(x, 180.0_real64)
    y = 1/tan(rest*degree)
    if (rest == 90) y = 0
  end function cotand_r8

  !> Memory for Cray pointers. Its size stands 16 bytes before it
  function malloc_any(size) result(address)
    integer(int64), intent(in) :: size
    integer(int64) :: address
    integer(int64), target :: kept
    kept = size
    address = 0
    if (size < 0) return
    call fortrt_take_memory(size + 16, address)
    if (address == 0) return
    call fortrt_copy_memory(address, transfer(c_loc(kept), address), 8_int64)
    address = address + 16
  end function malloc_any

  subroutine free_any(ptr)
    integer(int64), intent(in) :: ptr
    integer(int64), target :: size
    if (ptr == 0) return
    call fortrt_copy_memory(transfer(c_loc(size), ptr), ptr - 16, 8_int64)
    call fortrt_give_memory(size + 16, ptr - 16)
  end subroutine free_any

end module fortrt_gnu
