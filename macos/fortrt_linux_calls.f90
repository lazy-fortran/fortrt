!> The calls of Linux on x86-64 with the C library of macOS. The library uses these numbers for every system, see fortrt_system.f90.
!> The result is that of Linux: below 0 the number of the error. Structures have the form of Linux.
module fortrt_linux_calls
  use, intrinsic :: iso_c_binding, only: c_int, c_int16_t, c_int32_t, c_int64_t, c_size_t, c_ptr, c_char, c_null_char, &
    c_f_pointer, c_loc, c_null_ptr
  implicit none
  private
  public :: fortrt_linux_call, skipped_words

  integer :: skipped_words = 0                       !! of the command: a loader in front of the program
  integer, parameter :: long = c_int64_t
  integer(long), parameter :: no_call = -38, invalid = -22
  type(c_ptr), parameter :: no_place = c_null_ptr

  interface
    function c_read(file, address, bytes) bind(c, name='read') result(r)
      import :: c_int, long
      integer(c_int), value :: file
      integer(long), value :: address, bytes
      integer(long) :: r
    end function c_read
    function c_write(file, address, bytes) bind(c, name='write') result(r)
      import :: c_int, long
      integer(c_int), value :: file
      integer(long), value :: address, bytes
      integer(long) :: r
    end function c_write
    ! The third argument of open is one of any number, and those stand on the stack on macOS, as here the ninth
    function c_open(name, flags, x2, x3, x4, x5, x6, x7, mode) bind(c, name='open') result(r)
      import :: c_int, long
      integer(long), value :: name, x2, x3, x4, x5, x6, x7, mode
      integer(c_int), value :: flags
      integer(c_int) :: r
    end function c_open
    function c_lseek(file, place, from) bind(c, name='lseek') result(r)
      import :: c_int, long
      integer(c_int), value :: file, from
      integer(long), value :: place
      integer(long) :: r
    end function c_lseek
    function c_ftruncate(file, bytes) bind(c, name='ftruncate') result(r)
      import :: c_int, long
      integer(c_int), value :: file
      integer(long), value :: bytes
      integer(c_int) :: r
    end function c_ftruncate
    function c_isatty(file) bind(c, name='isatty') result(r)
      import :: c_int
      integer(c_int), value :: file
      integer(c_int) :: r
    end function c_isatty
    function c_close(file) bind(c, name='close') result(r)
      import :: c_int
      integer(c_int), value :: file
      integer(c_int) :: r
    end function c_close
    function c_stat(name, state) bind(c, name='stat') result(r)
      import :: c_int, long
      integer(long), value :: name
      integer(c_int), intent(out) :: state(36)
      integer(c_int) :: r
    end function c_stat
    function c_lstat(name, state) bind(c, name='lstat') result(r)
      import :: c_int, long
      integer(long), value :: name
      integer(c_int), intent(out) :: state(36)
      integer(c_int) :: r
    end function c_lstat
    function c_fstat(file, state) bind(c, name='fstat') result(r)
      import :: c_int
      integer(c_int), value :: file
      integer(c_int), intent(out) :: state(36)
      integer(c_int) :: r
    end function c_fstat
    function c_access(name, mode) bind(c, name='access') result(r)
      import :: c_int, long
      integer(long), value :: name
      integer(c_int), value :: mode
      integer(c_int) :: r
    end function c_access
    function c_chmod(name, mode) bind(c, name='chmod') result(r)
      import :: c_int, long
      integer(long), value :: name
      integer(c_int), value :: mode
      integer(c_int) :: r
    end function c_chmod
    function c_mkdir(name, mode) bind(c, name='mkdir') result(r)
      import :: c_int, long
      integer(long), value :: name
      integer(c_int), value :: mode
      integer(c_int) :: r
    end function c_mkdir
    function c_unlink(name) bind(c, name='unlink') result(r)
      import :: c_int, long
      integer(long), value :: name
      integer(c_int) :: r
    end function c_unlink
    function c_rmdir(name) bind(c, name='rmdir') result(r)
      import :: c_int, long
      integer(long), value :: name
      integer(c_int) :: r
    end function c_rmdir
    function c_chdir(name) bind(c, name='chdir') result(r)
      import :: c_int, long
      integer(long), value :: name
      integer(c_int) :: r
    end function c_chdir
    function c_rename(old, new) bind(c, name='rename') result(r)
      import :: c_int, long
      integer(long), value :: old, new
      integer(c_int) :: r
    end function c_rename
    function c_link(old, new) bind(c, name='link') result(r)
      import :: c_int, long
      integer(long), value :: old, new
      integer(c_int) :: r
    end function c_link
    function c_symlink(old, new) bind(c, name='symlink') result(r)
      import :: c_int, long
      integer(long), value :: old, new
      integer(c_int) :: r
    end function c_symlink
    function c_readlink(name, text, bytes) bind(c, name='readlink') result(r)
      import :: long
      integer(long), value :: name, text, bytes
      integer(long) :: r
    end function c_readlink
    function c_getcwd(text, bytes) bind(c, name='getcwd') result(r)
      import :: long
      integer(long), value :: text, bytes
      integer(long) :: r
    end function c_getcwd
    function c_strlen(text) bind(c, name='strlen') result(r)
      import :: long
      integer(long), value :: text
      integer(long) :: r
    end function c_strlen
    function c_umask(mask) bind(c, name='umask') result(r)
      import :: c_int, c_int16_t
      integer(c_int), value :: mask
      integer(c_int16_t) :: r
    end function c_umask
    function c_getrusage(who, usage) bind(c, name='getrusage') result(r)
      import :: c_int, long
      integer(c_int), value :: who
      integer(long), value :: usage
      integer(c_int) :: r
    end function c_getrusage
    function c_getpid() bind(c, name='getpid') result(r)
      import :: c_int
      integer(c_int) :: r
    end function c_getpid
    function c_getuid() bind(c, name='getuid') result(r)
      import :: c_int
      integer(c_int) :: r
    end function c_getuid
    function c_getgid() bind(c, name='getgid') result(r)
      import :: c_int
      integer(c_int) :: r
    end function c_getgid
    function c_thread_number(thread, number) bind(c, name='pthread_threadid_np') result(r)
      import :: c_int, long
      integer(long), value :: thread
      integer(long), intent(out) :: number
      integer(c_int) :: r
    end function c_thread_number
    function c_yield() bind(c, name='sched_yield') result(r)
      import :: c_int
      integer(c_int) :: r
    end function c_yield
    function c_sleep_at(place, value, bytes, flags) bind(c, name='os_sync_wait_on_address') result(r)
      import :: c_int, long, c_size_t, c_int32_t
      integer(long), value :: place, value
      integer(c_size_t), value :: bytes
      integer(c_int32_t), value :: flags
      integer(c_int) :: r
    end function c_sleep_at
    function c_wake_at(place, bytes, flags) bind(c, name='os_sync_wake_by_address_all') result(r)
      import :: c_int, long, c_size_t, c_int32_t
      integer(long), value :: place
      integer(c_size_t), value :: bytes
      integer(c_int32_t), value :: flags
      integer(c_int) :: r
    end function c_wake_at
    function c_sysconf(name) bind(c, name='sysconf') result(r)
      import :: c_int, long
      integer(c_int), value :: name
      integer(long) :: r
    end function c_sysconf
    function c_kill(process, number) bind(c, name='kill') result(r)
      import :: c_int
      integer(c_int), value :: process, number
      integer(c_int) :: r
    end function c_kill
    function c_signal(number, handler) bind(c, name='signal') result(before)
      import :: c_int, long
      integer(c_int), value :: number
      integer(long), value :: handler
      integer(long) :: before
    end function c_signal
    function c_setitimer(which, time, before) bind(c, name='setitimer') result(r)
      import :: c_int, long
      integer(c_int), value :: which
      integer(long), value :: time, before
      integer(c_int) :: r
    end function c_setitimer
    function c_nanosleep(time, rest) bind(c, name='nanosleep') result(r)
      import :: c_int, long
      integer(long), value :: time, rest
      integer(c_int) :: r
    end function c_nanosleep
    function c_clock_gettime(clock, time) bind(c, name='clock_gettime') result(r)
      import :: c_int, long
      integer(c_int), value :: clock
      integer(long), value :: time
      integer(c_int) :: r
    end function c_clock_gettime
    function c_fork() bind(c, name='fork') result(r)
      import :: c_int
      integer(c_int) :: r
    end function c_fork
    function c_execve(name, words, environment) bind(c, name='execve') result(r)
      import :: c_int, long
      integer(long), value :: name, words, environment
      integer(c_int) :: r
    end function c_execve
    function c_wait4(process, state, options, usage) bind(c, name='wait4') result(r)
      import :: c_int, long
      integer(c_int), value :: process, options
      integer(c_int), intent(inout) :: state
      integer(long), value :: usage
      integer(c_int) :: r
    end function c_wait4
    function c_uname(names) bind(c, name='uname') result(r)
      import :: c_int, c_char
      character(kind=c_char), intent(out) :: names(256, 5)
      integer(c_int) :: r
    end function c_uname
    subroutine c_exit(status) bind(c, name='_exit')
      import :: c_int
      integer(c_int), value :: status
    end subroutine c_exit
    function c_mkstemp(name) bind(c, name='mkstemp') result(r)
      import :: c_int, c_char
      character(kind=c_char), intent(inout) :: name(*)
      integer(c_int) :: r
    end function c_mkstemp
    function c_error() bind(c, name='__error') result(r)
      import :: c_ptr
      type(c_ptr) :: r
    end function c_error
    function c_words() bind(c, name='_NSGetArgv') result(r)
      import :: c_ptr
      type(c_ptr) :: r
    end function c_words
    function c_environment() bind(c, name='_NSGetEnviron') result(r)
      import :: c_ptr
      type(c_ptr) :: r
    end function c_environment
  end interface

contains

  function fortrt_linux_call(number, a, b, c, d, e, f) bind(c) result(r)
    integer(long), value :: number, a, b, c, d, e, f
    integer(long) :: r
    integer(long), target :: name(2)
    integer(long), pointer :: action(:)
    integer(c_int) :: file, state(36)
    file = int(a, c_int)
    select case (number)
    case (0)
      r = c_read(file, b, c)
    case (1)
      r = c_write(file, b, c)
    case (2)
      r = open_file(a, b, c)
      return
    case (3)
      r = c_close(file)
    case (4)
      r = c_stat(a, state)
      if (r == 0) call put_state(state, b)
    case (5)
      r = c_fstat(file, state)
      if (r == 0) call put_state(state, b)
    case (6)
      r = c_lstat(a, state)
      if (r == 0) call put_state(state, b)
    case (8)
      r = c_lseek(file, b, int(c, c_int))
    case (13)
      call c_f_pointer(transfer(b, no_place), action, [4])
      r = c_signal(signal_here(file), action(1))
      if (r /= -1) then
        call c_f_pointer(transfer(c, no_place), action, [4])
        action(1) = r
        r = 0
      end if
    case (16)                                        ! only the question if it is a terminal
      r = c_isatty(file) - 1
    case (21)
      r = c_access(a, int(b, c_int))
    case (24)
      r = c_yield()
    case (35)
      r = c_nanosleep(a, b)
    case (38)
      r = c_setitimer(file, b, c)
    case (39)
      r = c_getpid()
    case (57)
      r = c_fork()
    case (59)
      r = c_execve(a, b, c)
    case (60, 231)
      call c_exit(file)
      r = 0
    case (61)
      r = wait_for(file, b, int(c, c_int), d)
    case (62)
      r = c_kill(file, signal_here(int(b)))
    case (63)
      r = put_names(a)
    case (77)
      r = c_ftruncate(file, b)
    case (79)                                        ! Linux counts the bytes with the zero behind them
      r = c_getcwd(a, b)
      if (r == 0) r = -1
      if (r > 0) r = c_strlen(a) + 1
    case (80)
      r = c_chdir(a)
    case (82)
      r = c_rename(a, b)
    case (83)
      r = c_mkdir(a, int(b, c_int))
    case (84)
      r = c_rmdir(a)
    case (86)
      r = c_link(a, b)
    case (87)
      r = c_unlink(a)
    case (88)
      r = c_symlink(a, b)
    case (89)
      r = c_readlink(a, b, c)
    case (90)
      r = c_chmod(a, int(b, c_int))
    case (95)
      r = c_umask(file)
    case (98)
      r = c_getrusage(file, b)
    case (102)
      r = c_getuid()
    case (104)
      r = c_getgid()
    case (186)
      r = c_thread_number(0_long, name(1))
      if (r == 0) r = name(1)
    case (202)                                       ! futex: sleep as long as the 4 bytes at a are c, or wake all who sleep there
      r = 0
      if (iand(b, 127_long) == 0) r = c_sleep_at(a, iand(c, 4294967295_long), 4_c_size_t, 0_c_int32_t)
      if (iand(b, 127_long) == 1) r = c_wake_at(a, 4_c_size_t, 0_c_int32_t)
      if (r > 0) r = 0
    case (204)                                       ! the processors for this program: one bit for each
      r = put_processors(c)
    case (228)
      if (a < 0 .or. a > 3) then
        r = invalid
        return
      end if
      r = c_clock_gettime(int(merge(merge(0_long, 6_long, a == 0), 4*a + 4, a < 2), c_int), b)
    case default                                     ! e and f belong to calls that the library can do without
      r = no_call
      return
    end select
    if (r == -1) r = -int(error_there(), long)
  end function fortrt_linux_call

  function put_processors(address) result(r)
    integer(long), intent(in) :: address
    integer(long) :: r
    integer(c_int), parameter :: online = 58         ! _SC_NPROCESSORS_ONLN
    integer(long), pointer :: set(:)
    integer :: i
    call c_f_pointer(transfer(address, no_place), set, [16])
    set = 0
    do i = 0, int(min(c_sysconf(online), 1024_long)) - 1
      set(i/64 + 1) = ibset(set(i/64 + 1), mod(i, 64))
    end do
    r = 128
  end function put_processors

  !> The number that Linux gives the last error. They agree up to 34, except 11
  function error_there() result(number)
    integer(c_int) :: number
    integer(c_int), pointer :: here
    call c_f_pointer(c_error(), here)
    number = here
    select case (here)
    case (11)
      number = 35
    case (35)
      number = 11
    case (62)
      number = 40
    case (63)
      number = 36
    case (66)
      number = 39
    case (78)
      number = 38
    end select
  end function error_there

  integer(c_int) function signal_here(number) result(here)
    integer, intent(in) :: number                    ! of Linux
    integer, parameter :: there(9) = [7, 10, 12, 17, 18, 19, 20, 23, 29], macos(9) = [10, 30, 31, 20, 19, 17, 18, 16, 23]
    integer :: i
    here = int(number, c_int)
    do i = 1, 9
      if (there(i) == number) here = int(macos(i), c_int)
    end do
  end function signal_here

  function wait_for(process, address, options, usage) result(r)
    integer(c_int), intent(in) :: process, options
    integer(long), intent(in) :: address, usage
    integer(long) :: r
    integer(c_int) :: state
    integer(c_int), pointer :: wanted
    integer :: i
    state = 0
    r = c_wait4(process, state, options, usage)
    if (r < 0 .or. address == 0) return
    do i = 1, 31                                     ! the signal that has ended the process
      if (iand(state, 127) /= 0 .and. signal_here(i) == iand(state, 127)) then
        state = ior(iand(state, not(127)), int(i, c_int))
        exit
      end if
    end do
    call c_f_pointer(transfer(address, no_place), wanted)
    wanted = state
  end function wait_for

  !> The files of Linux with the words of the command and of the environment are made when they are opened
  function open_file(name, flags, mode) result(r)
    integer(long), intent(in) :: name, flags, mode
    integer(long) :: r
    character(kind=c_char), pointer :: text(:)
    character(len=20) :: start
    integer :: i
    integer(c_int) :: here
    call c_f_pointer(transfer(name, no_place), text, [min(20_long, c_strlen(name))])
    start = ' '
    do i = 1, size(text)
      start(i:i) = text(i)
    end do
    if (start == '/proc/self/cmdline') then
      r = file_of_words(c_words(), skipped_words)
      return
    else if (start == '/proc/self/environ') then
      r = file_of_words(c_environment(), 0)
      return
    end if
    here = int(iand(flags, 3_long), c_int)
    if (btest(flags, 6)) here = ior(here, 512_c_int)
    if (btest(flags, 7)) here = ior(here, 2048_c_int)
    if (btest(flags, 9)) here = ior(here, 1024_c_int)
    if (btest(flags, 10)) here = ior(here, 8_c_int)
    r = c_open(name, here, 0_long, 0_long, 0_long, 0_long, 0_long, 0_long, mode)
    if (r == -1) r = -int(error_there(), long)
  end function open_file

  function file_of_words(list, skipped) result(r)
    type(c_ptr), intent(in) :: list                  ! address of the address of the list
    integer, intent(in) :: skipped
    integer(long) :: r, ignored
    integer(long), pointer :: first, words(:)
    character(kind=c_char), target :: name(20)
    character(len=*), parameter :: pattern = '/tmp/ffc-XXXXXX'
    integer(c_int) :: file
    integer :: i
    name = c_null_char
    do i = 1, len(pattern)
      name(i) = pattern(i:i)
    end do
    file = c_mkstemp(name)
    r = file
    if (file < 0) return
    ignored = c_unlink(transfer(c_loc(name), ignored))
    call c_f_pointer(list, first)
    call c_f_pointer(transfer(first, list), words, [100000])
    i = skipped + 1
    do while (words(i) /= 0)
      ignored = c_write(file, words(i), c_strlen(words(i)) + 1)
      i = i + 1
    end do
    ignored = c_lseek(file, 0_long, 0_c_int)
  end function file_of_words

  !> device, inode, links, mode, user, group, special device, bytes, bytes of a block, blocks, three times with nanoseconds
  subroutine put_state(state, address)
    integer(c_int), intent(in) :: state(36)          ! of macOS, 4 bytes each
    integer(long), intent(in) :: address
    integer(c_int), pointer :: there(:)
    call c_f_pointer(transfer(address, no_place), there, [36])
    there = 0
    there(1) = state(1)
    there(3:4) = state(3:4)
    there(5) = ishft(state(2), -16)                  ! the mode and the number of links have 2 bytes each
    there(7) = iand(state(2), 65535)
    there(8:9) = state(5:6)
    there(11) = state(7)
    there(13:14) = state(25:26)
    there(15) = state(29)
    there(17:18) = state(27:28)
    there(19:30) = state(9:20)
  end subroutine put_state

  function put_names(address) result(r)
    integer(long), intent(in) :: address
    integer(long) :: r
    character(kind=c_char) :: names(256, 5)
    character(kind=c_char), pointer :: there(:, :)
    r = c_uname(names)
    if (r /= 0) return
    call c_f_pointer(transfer(address, no_place), there, [65, 6])
    there = c_null_char
    there(:64, :5) = names(:64, :)
  end function put_names

end module fortrt_linux_calls
