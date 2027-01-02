!> Teams of threads for OpenMP: parallel regions, barriers, loops and sections that a team shares, single, ordered, critical and locks.
!> A region is a procedure without arguments that the compiler makes of its statements. Each thread of a team calls it once.
!>
!> Threads are started when a team needs them and wait for the next one afterwards. The k-th thread of a team that is not within
!> another team is always the same one, so threadprivate variables keep their values.
module fortrt_threads
  use, intrinsic :: iso_c_binding, only: c_ptr, c_loc, c_f_pointer
  use, intrinsic :: iso_fortran_env, only: int8, int32, int64
  use fortrt_clock, only: nanoseconds, steady_time
  use fortrt_stop, only: end_text
  use fortrt_system, only: system_processors
  implicit none
  private
  public :: run_team, thread_number, team_size, team_level, active_level, number_at_level, size_at_level, barrier
  public :: keep_order
  public :: run_rounds, begin_rounds, begin_turn, end_turn
  public :: begin_loop, next_part, end_loop, begin_iteration, end_iteration, begin_ordered, end_ordered, post, wait_for
  public :: begin_distribute, set_team, is_first_team, enter_task, leave_task, region_key
  public :: begin_single, end_single, offer, offered
  public :: report_error, share_task
  public :: begin_critical, end_critical, begin_exclusive, end_exclusive
  public :: own_copy, first_copy
  public :: lock_word, unlock_word, try_word, thread_key
  public :: settings, setting, processors, thread_limit
  public :: loop_static, loop_dynamic, loop_guided, loop_auto, loop_runtime

  integer, parameter :: loop_static = 1, loop_dynamic = 2, loop_guided = 3, loop_auto = 4, loop_runtime = 5
  integer, parameter :: thread_limit = 1024, share_limit = 16, offer_limit = 200, copy_limit = 251

  !> What the program sets with the procedures of omp_lib. A thread that starts a team gives its settings on
  type :: settings
    integer :: threads = 0                           !! wanted for the next team, 0: not known yet
    integer :: levels = 1                            !! active ones that can be in each other
    integer :: schedule = loop_dynamic
    integer :: chunk = 1
    logical :: dynamic = .false.
    integer :: limit = thread_limit                  !! of threads in a team
    integer :: teams = 1, team = 0                   !! number of teams and of this one. One thread does the work of all, one after the other
    logical :: is_final = .false., is_task = .false.             !! the task that this thread works on
    integer :: depth = 0                             !! of tasks in each other
    integer(int64) :: allocator = 1                  !! the usual one
  end type settings

  !> A loop or something else that the threads of a team divide among themselves
  type :: share_record
    integer(int32) :: state = 0                      !! 0: free, 1: being filled, 2: in use
    integer(int32) :: number = -1                    !! of the loop, counted by each thread
    integer(int32) :: left = 0                       !! threads that are done with it
    integer(int64) :: next = 0                       !! first iteration that nobody has
    integer(int64) :: ordered = 0                    !! the iteration whose turn it is
    integer(int32) :: posts = 0                      !! changes when a thread waits for something in the loop
    integer(int8), allocatable :: is_done(:)         !! for depend(sink), by iteration
  end type share_record

  !> One thread alone finds out whether the rounds of do concurrent are worth a team
  type :: trial_record
    logical :: is_on = .false.
    integer(int64) :: since = 0                      !! when it began, in nanoseconds
    integer(int64) :: start = 0                      !! the first round for the team, 0: the thread has done all of them
    integer(int64) :: threads = 0                    !! that have enough to do with the rest
  end type trial_record

  type :: team_record
    type(trial_record) :: trial
    integer :: count = 1, level = 0, active = 0
    procedure(region_code), pointer, nopass :: region => null()
    type(thread_record), pointer :: starter => null()
    integer(int64) :: gap_1(16) = 0                  !! nothing else may stand in 128 bytes that other threads watch or count in
    integer(int64) :: arrived = 0                    !! at the barrier
    integer(int64) :: gap_2(16) = 0
    integer(int32) :: round = 0                      !! of the barrier
    integer(int64) :: gap_3(16) = 0
    type(share_record) :: share(0:share_limit - 1)
    integer(int64) :: offers(offer_limit) = 0        !! addresses for copyprivate
    type(team_record), pointer :: next_free => null()
  end type team_record

  type :: copy_record                                !! of a threadprivate variable
    integer(int64) :: key = 0, address = 0
    type(copy_record), pointer :: next => null()
  end type copy_record

  type :: thread_record
    type(team_record), pointer :: team => null()
    integer :: number = 0
    integer(int32) :: shares = 0                     !! that it has begun in this team
    type(settings) :: set
    ! The present loop
    type(share_record), pointer :: loop => null()
    integer(int64) :: total = 0, chunk = 0, part = 0, iteration = 0
    integer :: kind = 0
    integer :: sharers = 1, sharer = 0               !! threads that divide the loop, or teams
    logical :: is_ordered = .false.
    ! Waiting for work
    integer(int32) :: work = 0                       !! changes when there is some
    integer(int32) :: busy = 0                       !! 1: in a team
    type(copy_record), allocatable :: copies(:)
    type(thread_record), pointer :: first => null()  !! whose copies count for this thread. A team within another one has new threads
  end type thread_record

  type :: thread_pointer
    type(thread_record), pointer :: p => null()
  end type thread_pointer
  type(thread_pointer) :: worker(thread_limit)
  integer :: workers = 0
  type(thread_record), pointer :: starting => null()
  type(team_record), pointer :: free_team => null()
  integer(int32) :: pool_word = 0

  type :: critical_record
    character(len=:), allocatable :: name
    integer(int32) :: word = 0
    type(critical_record), pointer :: next => null()
  end type critical_record
  type(critical_record), pointer :: criticals => null()
  integer(int32) :: critical_word = 0
  integer(int32) :: exclusive_word = 0
  integer(int64) :: exclusive_owner = 0
  integer :: exclusive_depth = 0

  abstract interface
    subroutine region_code()
    end subroutine region_code
  end interface

  interface
    subroutine fortrt_thread_memory(address)         ! 768 bytes that begin with zeros. fortrt_temporaries uses the first 700
      import :: int64
      integer(int64), intent(out) :: address
    end subroutine fortrt_thread_memory
    subroutine fortrt_take_memory(bytes, address)
      import :: int64
      integer(int64), intent(in) :: bytes
      integer(int64), intent(out) :: address
    end subroutine fortrt_take_memory
    subroutine fortrt_copy_memory(to, from, bytes)
      import :: int64
      integer(int64), intent(in) :: to, from, bytes
    end subroutine fortrt_copy_memory
    subroutine fortrt_system_call(number, a, b, c, d, e, f, result)
      import :: int64
      integer(int64), intent(in) :: number, a, b, c, d, e, f
      integer(int64), intent(out) :: result
    end subroutine fortrt_system_call
    subroutine fortrt_start_thread(work, status)     ! the new thread calls work. status /= 0: the system has no threads for it
      import :: int32
      external :: work
      integer(int32), intent(out) :: status
    end subroutine fortrt_start_thread
    subroutine fortrt_exchange_if(address, old, new, found)      ! at once: 4 bytes become new if they are old. found: what stood there
      import :: int32, int64
      integer(int64), intent(in) :: address
      integer(int32), intent(in) :: old, new
      integer(int32), intent(out) :: found
    end subroutine fortrt_exchange_if
    subroutine fortrt_add_to(address, amount, before)            ! at once, 8 bytes
      import :: int64
      integer(int64), intent(in) :: address, amount
      integer(int64), intent(out) :: before
    end subroutine fortrt_add_to
  end interface

  integer(int64), parameter :: thread_place = 760
  integer(int64), parameter :: c_yield = 24, c_futex = 202

  ! A team that sleeps needs up to 100 us to wake. So each thread looks for about that long first, which at most doubles the time if
  ! it has to sleep after all. With more threads than processors it would take the time of those that still work
  integer, parameter :: short_wait = 500, long_wait = 200000
  integer :: looks = short_wait                      !! before a thread goes to sleep
  integer :: available = 0                           !! processors, 0: not known yet
  integer, parameter :: places = 61
  integer(int64), target :: sleepers(0:places - 1) = 0         !! threads that may sleep at a word, by its address

contains

  ! ------ Threads

  subroutine find_thread(t)                          !! the record of the thread that calls
    type(thread_record), pointer, intent(out) :: t
    integer(int64) :: address
    integer(int64), pointer :: place
    type(c_ptr) :: p
    call fortrt_thread_memory(address)
    p = transfer(address + thread_place, p)
    call c_f_pointer(p, place)
    if (place == 0) then
      allocate (t)
      allocate (t%team)
      t%team%starter => null()
      t%first => t
      place = transfer(c_loc(t), 0_int64)
      return
    end if
    p = transfer(place, p)
    call c_f_pointer(p, t)
  end subroutine find_thread

  subroutine work()                                  !! what a thread does until the program ends
    type(thread_record), pointer :: t
    integer(int64) :: address
    integer(int64), pointer :: place
    integer(int32) :: seen
    type(c_ptr) :: p
    t => starting
    call fortrt_thread_memory(address)
    p = transfer(address + thread_place, p)
    call c_f_pointer(p, place)
    place = transfer(c_loc(t), 0_int64)
    p = transfer(address, p)
    call c_f_pointer(p, place)
    place = 1                                        ! fortrt_temporaries keeps its first piece
    seen = 0
    call set_word(pool_word, 2, 3)                   ! starting can have another one now
    do
      call wait_while(t%work, seen)
      seen = t%work
      call run_region(t)
      call keep_order()
      t%busy = 0
      call wake(t%busy)
    end do
  end subroutine work

  subroutine run_region(t)
    type(thread_record), pointer, intent(in) :: t
    procedure(region_code), pointer :: region
    region => t%team%region
    call region()
  end subroutine run_region

  !> Calls region in a team. threads: wanted number, 0: as set. Only one thread if is_parallel is false
  subroutine run_team(region, threads, is_parallel)
    procedure(region_code) :: region
    integer(int64), intent(in) :: threads
    logical, intent(in) :: is_parallel
    type(trial_record) :: trial
    call lead_team(region, threads, is_parallel, trial)
  end subroutine run_team

  !> Calls region for the rounds of do concurrent
  subroutine run_rounds(region)
    procedure(region_code) :: region
    type(thread_record), pointer :: t
    type(trial_record) :: trial
    call find_thread(t)
    if (t%set%threads == 0) call read_settings(t%set)
    trial%is_on = min(t%set%threads, t%set%limit) > 1 .and. t%team%active < t%set%levels
    call lead_team(region, 1_int64, .false., trial)
    if (trial%start == 0) return
    trial%is_on = .false.
    call lead_team(region, min(trial%threads, int(t%set%threads, int64)), .true., trial)
  end subroutine run_rounds

  subroutine lead_team(region, threads, is_parallel, trial)
    procedure(region_code) :: region
    integer(int64), intent(in) :: threads
    logical, intent(in) :: is_parallel
    type(trial_record), intent(inout) :: trial
    type(thread_record), pointer :: t, own, other
    type(thread_record), target :: inner
    type(team_record), pointer :: team
    type(thread_pointer), allocatable :: member(:)
    integer :: count, i, k
    integer(int64) :: address
    integer(int64), pointer :: place
    type(c_ptr) :: p
    call find_thread(t)
    if (t%set%threads == 0) call read_settings(t%set)
    count = t%set%threads
    if (threads > 0) count = int(min(threads, int(thread_limit, int64)))
    count = min(count, t%set%limit)
    if (.not. is_parallel .or. t%team%active >= t%set%levels) count = 1
    allocate (member(count))
    call lock_word(pool_word)
    k = 0
    do i = 2, count                                  ! waiting threads, those started first at first
      do
        k = k + 1
        if (k > workers) exit
        if (worker(k)%p%busy == 0) exit
      end do
      if (k > workers) call start_worker()
      if (k > workers) then
        count = i - 1
        exit
      end if
      worker(k)%p%busy = 1
      member(i)%p => worker(k)%p
    end do
    if (associated(free_team)) then
      team => free_team
      free_team => team%next_free
    else
      allocate (team)
    end if
    call unlock_word(pool_word)
    if (count > 1) call choose_patience(count)
    team%count = count
    team%level = t%team%level + 1
    team%active = t%team%active
    if (count > 1) team%active = team%active + 1
    team%region => region
    team%trial = trial
    team%starter => t
    team%arrived = 0
    do i = 0, share_limit - 1
      team%share(i)%state = 0
      team%share(i)%number = -1
    end do
    own => inner                                     ! this thread is the first one of the new team
    own%team => team
    own%set = t%set
    own%set%is_final = .false.
    own%set%is_task = .false.
    own%first => t%first
    own%loop => null()
    call fortrt_thread_memory(address)
    p = transfer(address + thread_place, p)
    call c_f_pointer(p, place)
    place = transfer(c_loc(inner), 0_int64)
    do i = 2, count
      other => member(i)%p
      other%team => team
      other%number = i - 1
      other%shares = 0
      other%set = own%set
      other%loop => null()
      call keep_order()
      other%work = other%work + 1
      call wake(other%work)
    end do
    call run_region(own)
    place = transfer(c_loc(t), 0_int64)
    do i = 2, count
      call wait_while(member(i)%p%busy, 1)
    end do
    call keep_order()
    trial = team%trial
    call lock_word(pool_word)
    team%next_free => free_team
    free_team => team
    call unlock_word(pool_word)
  end subroutine lead_team

  subroutine choose_patience(count)                  !! of threads in a team
    integer, intent(in) :: count
    character(len=8) :: text
    integer :: length, status
    if (available == 0) then
      call get_environment_variable('OMP_WAIT_POLICY', text, length, status)
      if (status == 0 .and. length > 0) then
        if (index('pP', text(1:1)) > 0) available = -1
      end if
      if (available == 0) available = processors()
    end if
    looks = short_wait
    if (count <= available) looks = long_wait
  end subroutine choose_patience

  subroutine start_worker()                          !! the caller has the lock of the pool
    integer(int32) :: status
    type(thread_record), pointer :: t
    if (workers == thread_limit) return
    allocate (t)
    t%first => t
    starting => t
    pool_word = 3                                    ! until the thread has taken its record
    call fortrt_start_thread(work, status)
    if (status /= 0) then
      pool_word = 1
      deallocate (t)
      return
    end if
    do while (pool_word == 3)
      call wait_while(pool_word, 3)
    end do
    workers = workers + 1
    worker(workers)%p => t
  end subroutine start_worker

  subroutine read_settings(set)                      !! OMP_NUM_THREADS and the like
    type(settings), intent(inout) :: set
    character(len=40) :: text
    integer :: length, status, value, i
    if (set%threads == 0) then
      call get_environment_variable('OMP_NUM_THREADS', text, length, status)
      if (status == 0 .and. length > 0) call read_number(text, value)
      if (status /= 0 .or. length == 0) value = 0
      if (value <= 0) value = processors()
      set%threads = min(value, thread_limit)
    end if
    call get_environment_variable('OMP_MAX_ACTIVE_LEVELS', text, length, status)
    if (status == 0 .and. length > 0) then
      call read_number(text, value)
      if (value > 0) set%levels = value
    end if
    call get_environment_variable('OMP_NESTED', text, length, status)
    if (status == 0 .and. length > 0) then
      if (index('tT1', text(1:1)) > 0) set%levels = thread_limit
    end if
    call get_environment_variable('OMP_DYNAMIC', text, length, status)
    if (status == 0 .and. length > 0) set%dynamic = index('tT1', text(1:1)) > 0
    call get_environment_variable('OMP_SCHEDULE', text, length, status)
    if (status /= 0 .or. length == 0) return
    set%chunk = 1
    select case (text(1:1))
    case ('s', 'S')
      set%schedule = loop_static
      set%chunk = 0
    case ('g', 'G')
      set%schedule = loop_guided
    case ('a', 'A')
      set%schedule = loop_auto
    end select
    i = index(text, ',')
    if (i == 0) return
    call read_number(text(i + 1:), value)
    if (value > 0) set%chunk = value
  end subroutine read_settings

  subroutine read_number(text, value)                !! the digits at its beginning
    character(len=*), intent(in) :: text
    integer, intent(out) :: value
    integer :: i
    value = 0
    do i = 1, len(text)
      if (text(i:i) == ' ' .and. value == 0) cycle
      if (text(i:i) < '0' .or. text(i:i) > '9' .or. value > 100000) return
      value = 10*value + ichar(text(i:i)) - ichar('0')
    end do
  end subroutine read_number

  function processors() result(count)                !! that this program can use
    integer :: count
    count = max(system_processors(), 1)
  end function processors

  !> The settings of this thread, for omp_lib
  function setting() result(set)
    type(settings), pointer :: set
    type(thread_record), pointer :: t
    call find_thread(t)
    if (t%set%threads == 0) call read_settings(t%set)
    set => t%set
  end function setting

  function thread_number() result(number)
    integer :: number
    type(thread_record), pointer :: t
    call find_thread(t)
    number = t%number
  end function thread_number

  function team_size() result(count)
    integer :: count
    type(thread_record), pointer :: t
    call find_thread(t)
    count = t%team%count
  end function team_size

  function team_level() result(level)
    integer :: level
    type(thread_record), pointer :: t
    call find_thread(t)
    level = t%team%level
  end function team_level

  function active_level() result(level)
    integer :: level
    type(thread_record), pointer :: t
    call find_thread(t)
    level = t%team%active
  end function active_level

  function number_at_level(level) result(number)     !! -1: no such level
    integer, intent(in) :: level
    integer :: number
    type(thread_record), pointer :: t
    call find_thread(t)
    number = -1
    if (level < 0 .or. level > t%team%level) return
    do while (t%team%level > level)
      t => t%team%starter
    end do
    number = t%number
  end function number_at_level

  function size_at_level(level) result(count)
    integer, intent(in) :: level
    integer :: count
    type(thread_record), pointer :: t
    call find_thread(t)
    count = -1
    if (level < 0 .or. level > t%team%level) return
    do while (t%team%level > level)
      t => t%team%starter
    end do
    count = t%team%count
  end function size_at_level

  ! ------ Waiting

  function address_of_word(word) result(address)
    integer(int32), intent(in), target :: word
    integer(int64) :: address
    address = transfer(c_loc(word), address)
  end function address_of_word

  function address_of_long(word) result(address)
    integer(int64), intent(in), target :: word
    integer(int64) :: address
    address = transfer(c_loc(word), address)
  end function address_of_long

  subroutine yield()
    integer(int64) :: result
    call fortrt_system_call(c_yield, 0_int64, 0_int64, 0_int64, 0_int64, 0_int64, 0_int64, result)
  end subroutine yield

  subroutine wait_while(word, value)                 !! until the word is another one
    integer(int32), intent(inout), volatile, target :: word
    integer(int32), intent(in) :: value
    integer(int64) :: result, before
    integer :: i, k
    do i = 1, looks
      if (word /= value) exit
    end do
    if (word == value) then
      k = place_of(address_of_word(word))
      call fortrt_add_to(address_of_long(sleepers(k)), 1_int64, before)
      do while (word == value)                       ! the system looks at it again before the thread sleeps
        call fortrt_system_call(c_futex, address_of_word(word), 128_int64, int(value, int64), 0_int64, 0_int64, 0_int64, result)
      end do
      call fortrt_add_to(address_of_long(sleepers(k)), -1_int64, before)
    end if
    call keep_order()
  end subroutine wait_while

  function place_of(address) result(k)               !! in sleepers
    integer(int64), intent(in) :: address
    integer :: k
    k = int(mod(ishft(address, -3), int(places, int64)))
  end function place_of

  !> Other threads see what this one stored before in front of what it stores behind this, and it sees what they stored in front of
  !> what it has read. x86-64 keeps this order by itself, ARM64 only with such an operation
  subroutine keep_order()
    integer(int64) :: place, before
    place = 0
    call fortrt_add_to(address_of_long(place), 0_int64, before)
  end subroutine keep_order

  subroutine wake(word)                              !! all that wait for it
    integer(int32), intent(in), target :: word
    integer(int64) :: result, count
    ! Either this finds the sleeper, or the sleeper finds the new word. This needs the order of both
    call fortrt_add_to(address_of_long(sleepers(place_of(address_of_word(word)))), 0_int64, count)
    if (count == 0) return
    call fortrt_system_call(c_futex, address_of_word(word), 129_int64, 2147483647_int64, 0_int64, 0_int64, 0_int64, result)
  end subroutine wake

  subroutine set_word(word, value, expected)
    integer(int32), intent(inout), target :: word
    integer(int32), intent(in) :: value, expected
    integer(int32) :: found
    call fortrt_exchange_if(address_of_word(word), expected, value, found)
    call wake(word)
  end subroutine set_word

  !> A lock: 0 free, 1 taken, 2 taken and others wait
  subroutine lock_word(word)
    integer(int32), intent(inout), volatile, target :: word
    integer(int32) :: found
    integer :: i
    do i = 1, looks
      if (word /= 0) cycle
      call fortrt_exchange_if(address_of_word(word), 0, 1, found)
      if (found == 0) return
    end do
    do
      call fortrt_exchange_if(address_of_word(word), 0, 2, found)
      if (found == 0) return
      if (found == 1) call fortrt_exchange_if(address_of_word(word), 1, 2, found)
      if (found == 0) cycle
      call wait_while(word, 2)
    end do
  end subroutine lock_word

  subroutine unlock_word(word)
    integer(int32), intent(inout), volatile, target :: word
    integer(int32) :: found
    call fortrt_exchange_if(address_of_word(word), 1, 0, found)
    if (found == 1) return
    word = 0
    call wake(word)
  end subroutine unlock_word

  function try_word(word) result(is_taken)
    integer(int32), intent(inout), volatile, target :: word
    logical :: is_taken
    integer(int32) :: found
    call fortrt_exchange_if(address_of_word(word), 0, 1, found)
    is_taken = found == 0
  end function try_word

  function thread_key() result(key)                  !! another one for each thread
    integer(int64) :: key
    call fortrt_thread_memory(key)
  end function thread_key

  function region_key() result(key)                  !! another one for each thread of each team
    integer(int64) :: key
    type(thread_record), pointer :: t
    call find_thread(t)
    key = transfer(c_loc(t), key) + min(t%set%depth, 63)           ! a task has its own locks. The record is larger than this
  end function region_key

  subroutine add_one(word, before)
    integer(int32), intent(inout), volatile, target :: word
    integer(int32), intent(out) :: before
    integer(int32) :: found
    do
      before = word
      call fortrt_exchange_if(address_of_word(word), before, before + 1, found)
      if (found == before) return
    end do
  end subroutine add_one

  subroutine barrier()
    type(thread_record), pointer :: t
    type(team_record), pointer :: team
    integer(int32) :: round
    integer(int64) :: before
    call find_thread(t)
    team => t%team
    if (team%count == 1) return
    round = team%round
    call fortrt_add_to(address_of_long(team%arrived), 1_int64, before)
    if (before == team%count - 1) then
      team%arrived = 0
      call keep_order()
      team%round = round + 1
      call wake(team%round)
    else
      call wait_while(team%round, round)
    end if
  end subroutine barrier

  ! ------ Loops. Iterations count from 0

  !> The next work that the threads of a team share: each counts them, so all find the same record
  subroutine open_share(t, share)
    type(thread_record), pointer, intent(in) :: t
    type(share_record), pointer, intent(out) :: share
    integer(int32) :: found
    share => t%team%share(mod(t%shares, share_limit))
    do
      if (share%state == 2 .and. share%number == t%shares) exit
      if (share%state == 0) then
        call fortrt_exchange_if(address_of_word(share%state), 0, 1, found)
        if (found == 0) then
          share%number = t%shares
          share%left = 0
          share%next = t%team%trial%start
          share%ordered = t%team%trial%start
          share%posts = 0
          call keep_order()
          share%state = 2
          exit
        end if
      else                                           ! others have not left the one before
        call yield()
      end if
    end do
    call keep_order()
    t%shares = t%shares + 1
  end subroutine open_share

  subroutine leave_share(t, share)
    type(thread_record), pointer, intent(in) :: t
    type(share_record), pointer, intent(in) :: share
    integer(int32) :: before
    call add_one(share%left, before)
    if (before /= t%team%count - 1) return
    if (allocated(share%is_done)) deallocate (share%is_done)
    share%number = -1
    call keep_order()
    share%state = 0
  end subroutine leave_share

  !> chunk = 0: not given. is_ordered: the loop has the clause ordered. has_depend: with a number
  subroutine begin_loop(total, kind, chunk, is_ordered, has_depend)
    integer(int64), intent(in) :: total, chunk
    integer, intent(in) :: kind
    logical, intent(in) :: is_ordered, has_depend
    type(thread_record), pointer :: t
    integer(int32) :: found
    call find_thread(t)
    t%total = max(total, 0_int64)
    t%kind = kind
    t%chunk = chunk
    if (kind == loop_runtime) then
      if (t%set%threads == 0) call read_settings(t%set)
      t%kind = t%set%schedule
      t%chunk = t%set%chunk
    end if
    if (t%kind == loop_auto) then
      t%kind = loop_static
      t%chunk = 0
    end if
    if (t%kind /= loop_static) t%chunk = max(t%chunk, 1_int64)
    t%sharers = t%team%count
    t%sharer = t%number
    t%part = 0
    t%is_ordered = is_ordered
    t%loop => null()
    if (t%kind == loop_static .and. .not. is_ordered) return
    call open_share(t, t%loop)
    if (.not. has_depend) return
    call lock_word(pool_word)
    if (.not. allocated(t%loop%is_done)) then
      allocate (t%loop%is_done(0:max(t%total - 1, 0_int64)))
      t%loop%is_done = 0_int8
    end if
    call unlock_word(pool_word)
    found = 0
  end subroutine begin_loop

  !> The iterations for the present team
  subroutine begin_distribute(total)
    integer(int64), intent(in) :: total
    type(thread_record), pointer :: t
    call find_thread(t)
    t%total = max(total, 0_int64)
    t%kind = loop_static
    t%chunk = 0
    t%sharers = t%set%teams
    t%sharer = t%set%team
    t%part = 0
    t%loop => null()
  end subroutine begin_distribute

  function is_first_team() result(answer)
    logical :: answer
    type(thread_record), pointer :: t
    call find_thread(t)
    answer = t%set%team == 0
  end function is_first_team

  !> The next team begins, and has threads up to the limit, 0: as before, < 0: as many as there can be
  subroutine set_team(number, count, limit)
    integer(int64), intent(in) :: number, count, limit
    type(thread_record), pointer :: t
    call find_thread(t)
    t%set%teams = int(max(count, 1_int64))
    t%set%team = int(number)
    if (limit < 0) t%set%limit = thread_limit
    if (limit > 0) t%set%limit = int(min(limit, int(thread_limit, int64)))
  end subroutine set_team

  !> What the thread worked on before, for leave_task
  function enter_task(is_final, is_target, limit) result(before)
    logical, intent(in) :: is_final, is_target
    integer(int64), intent(in) :: limit
    integer(int64) :: before
    type(thread_record), pointer :: t
    call find_thread(t)
    before = 4_int64*t%set%limit
    if (t%set%is_final) before = before + 1
    if (t%set%is_task) before = before + 2
    t%set%is_task = .not. is_target
    t%set%depth = t%set%depth + 1
    t%set%is_final = .not. is_target .and. (t%set%is_final .or. is_final)
    if (limit > 0) t%set%limit = int(min(limit, int(thread_limit, int64)))
  end function enter_task

  subroutine leave_task(before)
    integer(int64), intent(in) :: before
    type(thread_record), pointer :: t
    call find_thread(t)
    t%set%is_final = btest(before, 0)
    t%set%is_task = btest(before, 1)
    t%set%depth = t%set%depth - 1
    t%set%limit = int(before/4)
  end subroutine leave_task

  !> taskloop: the iterations of a task from first to last, the first task is 0. wanted: the number of tasks or, with is_size, of
  !> iterations for each
  subroutine share_task(task, total, wanted, is_size, is_strict, first, last)
    integer(int64), intent(in) :: task, total, wanted
    logical, intent(in) :: is_size, is_strict
    integer(int64), intent(out) :: first, last
    integer(int64) :: size, tasks, rest
    if (is_size .and. is_strict) then
      size = max(wanted, 1_int64)
      first = task*size
      last = min(size, total - first) + first - 1
      return
    end if
    tasks = min(wanted, total)
    if (is_size) tasks = total/max(wanted, 1_int64)
    tasks = max(tasks, 1_int64)
    size = total/tasks
    rest = mod(total, tasks)
    first = task*size + min(task, rest)
    last = first + size - 1
    if (task < rest) last = last + 1
  end subroutine share_task

  !> omp error at(execution)
  subroutine report_error(is_fatal, message)
    logical, intent(in) :: is_fatal
    character(len=*), intent(in) :: message
    character(len=:), allocatable :: line
    line = 'error directive encountered'
    if (is_fatal) line = 'fatal error: '//line
    if (len(message) > 0) line = line//': '//message
    call end_text(new_line('a')//'libgomp: '//line)
    if (is_fatal) stop 1, quiet=.true.
  end subroutine report_error

  !> Iterations for this thread from first to last. first > last: there are none left
  subroutine next_part(first, last)
    integer(int64), intent(out) :: first, last
    type(thread_record), pointer :: t
    integer(int64) :: count, rest, size
    call find_thread(t)
    count = t%sharers
    first = 0
    last = -1
    if (t%kind == loop_static) then
      if (t%chunk <= 0) then
        if (t%part > 0) return
        t%part = 1
        size = t%total/count
        rest = mod(t%total, count)
        first = t%sharer*size + min(int(t%sharer, int64), rest)
        last = first + size - 1
        if (t%sharer < rest) last = last + 1
      else
        first = (t%part*count + t%sharer)*t%chunk
        t%part = t%part + 1
        last = min(first + t%chunk, t%total) - 1
      end if
    else if (t%kind == loop_guided) then
      call lock_word(critical_word)
      first = t%loop%next
      size = max((t%total - first + count - 1)/count, t%chunk)
      last = min(first + size, t%total) - 1
      t%loop%next = last + 1
      call unlock_word(critical_word)
    else
      if (t%team%trial%is_on) then
        call next_trial(t, first, last)
        return
      end if
      call fortrt_add_to(address_of_long(t%loop%next), t%chunk, first)
      last = min(first + t%chunk, t%total) - 1
    end if
    if (first >= t%total) last = first - 1
  end subroutine next_part

  !> The next piece of the thread that is alone, or none if other threads shall help with the rest. Pieces grow where no sum needs them
  subroutine next_trial(t, first, last)
    type(thread_record), pointer, intent(in) :: t
    integer(int64), intent(out) :: first, last
    integer(int64), parameter :: sure = 2000, least = 20000, share_of_thread = 5000          ! ns. A team begins after 2000 to 20000
    integer(int64) :: part, rest, passed, expected, size
    first = t%loop%next
    last = -1
    rest = t%total - first
    if (rest <= 0) return
    part = t%part
    t%part = part + 1
    if (part == 0) then
      t%team%trial%since = nanoseconds(steady_time)
    else if (iand(part, part - 1) == 0 .or. .not. t%is_ordered) then
      passed = nanoseconds(steady_time) - t%team%trial%since
      expected = int(real(passed)*real(rest)/real(first), int64)
      if (passed > sure .and. expected > least) then
        t%team%trial%start = first
        t%team%trial%threads = max(expected/share_of_thread, 2_int64)
        return
      end if
    end if
    size = t%chunk
    if (.not. t%is_ordered .and. first > size) size = first
    last = min(first + size, t%total) - 1
    t%loop%next = last + 1
  end subroutine next_trial

  !> The rounds of do concurrent, in pieces that do not depend on the number of threads. So sums are the same with any number. work: about
  !> the operations in all rounds. is_ordered: there are sums
  subroutine begin_rounds(total, work, is_ordered)
    integer(int64), intent(in) :: total, work
    logical, intent(in) :: is_ordered
    type(thread_record), pointer :: t
    integer(int64) :: pieces
    pieces = min(max(work/5000, 4_int64), 256_int64)
    call begin_loop(total, loop_dynamic, (max(total, 1_int64) + pieces - 1)/pieces, .false., .false.)
    call find_thread(t)
    t%is_ordered = is_ordered
    if (is_ordered .or. t%team%trial%is_on) return
    t%kind = loop_guided                             ! a half of an even share of the rest each time, as processors differ in speed
    t%sharers = 2*t%sharers
  end subroutine begin_rounds

  subroutine begin_turn(first)                       !! after all pieces before the one that begins with this round
    integer(int64), intent(in) :: first
    type(thread_record), pointer :: t
    call find_thread(t)
    t%iteration = first
    call wait_for_turn(t)
  end subroutine begin_turn

  subroutine end_turn(last)
    integer(int64), intent(in) :: last
    type(thread_record), pointer :: t
    call find_thread(t)
    t%iteration = last
    call pass_on(t)
  end subroutine end_turn

  subroutine end_loop()
    type(thread_record), pointer :: t
    call find_thread(t)
    if (associated(t%loop)) call leave_share(t, t%loop)
    t%loop => null()
  end subroutine end_loop

  subroutine begin_iteration(iteration)
    integer(int64), intent(in) :: iteration
    type(thread_record), pointer :: t
    call find_thread(t)
    t%iteration = iteration
  end subroutine begin_iteration

  subroutine begin_ordered()                         !! after those of all iterations before
    type(thread_record), pointer :: t
    call find_thread(t)
    if (associated(t%loop)) call wait_for_turn(t)
  end subroutine begin_ordered

  subroutine wait_for_turn(t)
    type(thread_record), pointer, intent(in) :: t
    integer(int32) :: posts
    do
      posts = t%loop%posts
      call keep_order()
      if (t%loop%ordered == t%iteration) exit
      call wait_while(t%loop%posts, posts)
    end do
    call keep_order()
  end subroutine wait_for_turn

  subroutine end_ordered()                           !! the iteration keeps its turn, since it can have another ordered part
  end subroutine end_ordered

  subroutine pass_on(t)
    type(thread_record), pointer, intent(in) :: t
    integer(int32) :: before
    call keep_order()
    t%loop%ordered = t%iteration + 1
    call add_one(t%loop%posts, before)
    call wake(t%loop%posts)
  end subroutine pass_on

  subroutine end_iteration()
    type(thread_record), pointer :: t
    call find_thread(t)
    if (.not. associated(t%loop)) return
    if (allocated(t%loop%is_done)) then
      call post_iteration(t)
    else
      call wait_for_turn(t)
      call pass_on(t)
    end if
  end subroutine end_iteration

  subroutine post()                                  !! ordered depend (source)
    type(thread_record), pointer :: t
    call find_thread(t)
    if (associated(t%loop)) call post_iteration(t)
  end subroutine post

  subroutine post_iteration(t)
    type(thread_record), pointer, intent(in) :: t
    integer(int32) :: before
    if (.not. allocated(t%loop%is_done)) return
    if (t%loop%is_done(t%iteration) /= 0) return
    call keep_order()
    t%loop%is_done(t%iteration) = 1_int8
    call add_one(t%loop%posts, before)
    call wake(t%loop%posts)
  end subroutine post_iteration

  subroutine wait_for(iteration)                     !! ordered depend (sink). < 0: none
    integer(int64), intent(in) :: iteration
    type(thread_record), pointer :: t
    integer(int32) :: posts
    call find_thread(t)
    if (.not. associated(t%loop)) return
    if (.not. allocated(t%loop%is_done) .or. iteration < 0 .or. iteration >= t%iteration) return
    do
      posts = t%loop%posts
      call keep_order()
      if (t%loop%is_done(iteration) /= 0) exit
      call wait_while(t%loop%posts, posts)
    end do
    call keep_order()
  end subroutine wait_for

  ! ------ single and copyprivate

  function begin_single() result(is_first)
    logical :: is_first
    type(thread_record), pointer :: t
    type(share_record), pointer :: share
    integer(int64) :: before
    call find_thread(t)
    is_first = .true.
    if (t%team%count == 1) return
    call open_share(t, share)
    call fortrt_add_to(address_of_long(share%next), 1_int64, before)
    is_first = before == 0
    call leave_share(t, share)
  end function begin_single

  subroutine end_single()
    call barrier()
  end subroutine end_single

  subroutine offer(number, address)                  !! what the other threads copy behind the next barrier
    integer(int64), intent(in) :: number, address
    type(thread_record), pointer :: t
    call find_thread(t)
    t%team%offers(number) = address
  end subroutine offer

  function offered(number) result(address)
    integer(int64), intent(in) :: number
    integer(int64) :: address
    type(thread_record), pointer :: t
    call find_thread(t)
    address = t%team%offers(number)
  end function offered

  ! ------ critical, and what atomic and reductions need

  subroutine begin_critical(name)
    character(len=*), intent(in) :: name
    type(critical_record), pointer :: c
    call find_critical(name, c)
    call lock_word(c%word)
  end subroutine begin_critical

  subroutine end_critical(name)
    character(len=*), intent(in) :: name
    type(critical_record), pointer :: c
    call find_critical(name, c)
    call unlock_word(c%word)
  end subroutine end_critical

  subroutine find_critical(name, c)
    character(len=*), intent(in) :: name
    type(critical_record), pointer, intent(out) :: c
    call lock_word(critical_word)
    c => criticals
    do while (associated(c))
      if (c%name == name) exit
      c => c%next
    end do
    if (.not. associated(c)) then
      allocate (c)
      c%name = name
      c%next => criticals
      criticals => c
    end if
    call unlock_word(critical_word)
  end subroutine find_critical

  subroutine begin_exclusive()                       !! one thread in the whole program. Can be repeated within itself
    integer(int64) :: key
    key = thread_key()
    if (exclusive_owner /= key) then
      call lock_word(exclusive_word)
      exclusive_owner = key
    end if
    exclusive_depth = exclusive_depth + 1
  end subroutine begin_exclusive

  subroutine end_exclusive()
    exclusive_depth = exclusive_depth - 1
    if (exclusive_depth > 0) return
    exclusive_owner = 0
    call unlock_word(exclusive_word)
  end subroutine end_exclusive

  ! ------ threadprivate: the variable of the program only has the first value, and each thread copies it

  function own_copy(key, bytes) result(address)      !! key: address of the variable
    integer(int64), intent(in) :: key, bytes
    integer(int64) :: address
    type(thread_record), pointer :: t
    call find_thread(t)
    call find_copy(t%first, key, bytes, address)
  end function own_copy

  function first_copy(key, bytes) result(address)    !! that of the first thread of the team, for copyin
    integer(int64), intent(in) :: key, bytes
    integer(int64) :: address
    type(thread_record), pointer :: t
    call find_thread(t)
    if (associated(t%team%starter)) t => t%team%starter
    call find_copy(t%first, key, bytes, address)
  end function first_copy

  subroutine find_copy(t, key, bytes, address)
    type(thread_record), pointer, intent(in) :: t
    integer(int64), intent(in) :: key, bytes
    integer(int64), intent(out) :: address
    type(copy_record), pointer :: c
    integer :: place
    if (.not. allocated(t%copies)) allocate (t%copies(0:copy_limit - 1))
    place = int(mod(key/8, int(copy_limit, int64)))
    c => t%copies(place)
    do
      if (c%key == key) then
        address = c%address
        return
      end if
      if (c%key == 0) exit
      if (.not. associated(c%next)) then
        allocate (c%next)
      end if
      c => c%next
    end do
    call fortrt_take_memory(bytes + 16, address)
    address = 16*((address + 15)/16)
    call fortrt_copy_memory(address, key, bytes)
    c%address = address
    c%key = key
  end subroutine find_copy

end module fortrt_threads
