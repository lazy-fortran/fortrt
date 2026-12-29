!> The module omp_lib. fortrt_threads has the teams. There are no other devices and one team of teams.
module fortrt_omp_lib
  use, intrinsic :: iso_fortran_env, only: int8, int32, int64, real64
  use, intrinsic :: iso_c_binding, only: c_ptr, c_null_ptr, c_size_t, c_associated, c_int, c_f_pointer
  use fortrt_boxes, only: fortrt_take_memory, fortrt_give_memory, fortrt_copy_memory
  use fortrt_clock, only: nanoseconds, steady_time
  use fortrt_threads, only: settings, setting, thread_number, team_size, team_level, active_level, number_at_level, &
                            size_at_level, processors, thread_limit, lock_word, unlock_word, try_word, region_key, &
                            loop_static, loop_auto
  implicit none
  public
  private :: settings, setting, thread_number, team_size, team_level, active_level, number_at_level, size_at_level, processors, &
             thread_limit, lock_word, unlock_word, try_word, region_key, loop_static, loop_auto, nest_record, find_nest
  private :: int8, int32, int64, real64, c_ptr, c_null_ptr, c_size_t, c_associated, c_int, fortrt_take_memory, &
             fortrt_give_memory, &
             nanoseconds, steady_time, teams, team_threads, device, fortrt_copy_memory, c_f_pointer, default_allocator, allocated_memory, &
             alignment_of, is_there

  integer, parameter :: openmp_version = 202111
  integer, parameter :: omp_lock_kind = int32, omp_nest_lock_kind = int64, omp_sched_kind = int32
  integer, parameter :: omp_proc_bind_kind = int32, omp_lock_hint_kind = int32, omp_sync_hint_kind = int32
  integer, parameter :: omp_pause_resource_kind = int32, omp_depend_kind = 2*int64, omp_event_handle_kind = int64
  integer, parameter :: omp_allocator_handle_kind = int64, omp_alloctrait_key_kind = int32, omp_alloctrait_val_kind = int64
  integer, parameter :: omp_memspace_handle_kind = int64, omp_interop_kind = int64, omp_interop_fr_kind = int32

  integer(omp_sched_kind), parameter :: omp_sched_static = 1, omp_sched_dynamic = 2, omp_sched_guided = 3, omp_sched_auto = 4
  integer(omp_proc_bind_kind), parameter :: omp_proc_bind_false = 0, omp_proc_bind_true = 1, omp_proc_bind_master = 2, &
                                            omp_proc_bind_primary = 2, omp_proc_bind_close = 3, omp_proc_bind_spread = 4
  integer(omp_sync_hint_kind), parameter :: omp_sync_hint_none = 0, omp_sync_hint_uncontended = 1, &
    omp_sync_hint_contended = 2, omp_sync_hint_nonspeculative = 4, omp_sync_hint_speculative = 8
  integer(omp_lock_hint_kind), parameter :: omp_lock_hint_none = 0, omp_lock_hint_uncontended = 1, &
    omp_lock_hint_contended = 2, omp_lock_hint_nonspeculative = 4, omp_lock_hint_speculative = 8
  integer(omp_pause_resource_kind), parameter :: omp_pause_soft = 1, omp_pause_hard = 2
  integer(omp_allocator_handle_kind), parameter :: omp_null_allocator = 0, omp_default_mem_alloc = 1, &
    omp_large_cap_mem_alloc = 2, omp_const_mem_alloc = 3, omp_high_bw_mem_alloc = 4, omp_low_lat_mem_alloc = 5, &
    omp_cgroup_mem_alloc = 6, omp_pteam_mem_alloc = 7, omp_thread_mem_alloc = 8
  integer(omp_memspace_handle_kind), parameter :: omp_default_mem_space = 0, omp_large_cap_mem_space = 1, &
    omp_const_mem_space = 2, omp_high_bw_mem_space = 3, omp_low_lat_mem_space = 4
  integer(omp_alloctrait_key_kind), parameter :: omp_atk_sync_hint = 1, omp_atk_alignment = 2, omp_atk_access = 3, &
    omp_atk_pool_size = 4, omp_atk_fallback = 5, omp_atk_fb_data = 6, omp_atk_pinned = 7, omp_atk_partition = 8
  integer(omp_alloctrait_val_kind), parameter :: omp_atv_default = -1, omp_atv_false = 0, omp_atv_true = 1, &
    omp_atv_contended = 3, omp_atv_uncontended = 4, omp_atv_serialized = 5, omp_atv_private = 6, omp_atv_all = 7, &
    omp_atv_thread = 8, omp_atv_pteam = 9, omp_atv_cgroup = 10, omp_atv_default_mem_fb = 11, omp_atv_null_fb = 12, &
    omp_atv_abort_fb = 13, omp_atv_allocator_fb = 14, omp_atv_environment = 15, omp_atv_nearest = 16, &
    omp_atv_blocked = 17, omp_atv_interleaved = 18
  integer, parameter :: omp_initial_device = -1, omp_default_device = -5, omp_invalid_device = -4
  integer(omp_interop_kind), parameter :: omp_interop_none = 0
  integer(omp_interop_fr_kind), parameter :: omp_ifr_cuda = 1, omp_ifr_cuda_driver = 2, omp_ifr_opencl = 3, omp_ifr_sycl = 4, &
    omp_ifr_hip = 5, omp_ifr_level_zero = 6, omp_ifr_hsa = 7, omp_ifr_last = 7

  type :: omp_alloctrait
    integer(omp_alloctrait_key_kind) :: key
    integer(omp_alloctrait_val_kind) :: value
  end type omp_alloctrait

  interface omp_set_dynamic
    module procedure omp_set_dynamic_4, omp_set_dynamic_8
  end interface omp_set_dynamic
  interface omp_set_nested
    module procedure omp_set_nested_4, omp_set_nested_8
  end interface omp_set_nested
  interface omp_get_ancestor_thread_num
    module procedure omp_get_ancestor_thread_num_4, omp_get_ancestor_thread_num_8
  end interface omp_get_ancestor_thread_num
  interface omp_get_team_size
    module procedure omp_get_team_size_4, omp_get_team_size_8
  end interface omp_get_team_size
  interface omp_set_num_threads
    module procedure omp_set_num_threads_4, omp_set_num_threads_8
  end interface omp_set_num_threads

  !> A lock that a thread can set again while it has it. The variable of the program has its address
  type :: nest_record
    integer(int32) :: word = 0
    integer :: count = 0
    integer(int64) :: owner = 0
  end type nest_record

  integer(omp_allocator_handle_kind) :: default_allocator = omp_default_mem_alloc
  integer :: teams = 0, team_threads = 0, device = 0

contains

  subroutine omp_set_num_threads_4(num_threads)
    integer(int32), intent(in) :: num_threads
    type(settings), pointer :: set
    set => setting()
    if (num_threads > 0) set%threads = num_threads
  end subroutine omp_set_num_threads_4

  subroutine omp_set_num_threads_8(num_threads)
    integer(int64), intent(in) :: num_threads
    call omp_set_num_threads_4(int(num_threads, int32))
  end subroutine omp_set_num_threads_8

  integer function omp_get_num_threads()
    omp_get_num_threads = team_size()
  end function omp_get_num_threads

  integer function omp_get_max_threads()
    type(settings), pointer :: set
    set => setting()
    omp_get_max_threads = set%threads
  end function omp_get_max_threads

  integer function omp_get_thread_num()
    omp_get_thread_num = thread_number()
  end function omp_get_thread_num

  integer function omp_get_num_procs()
    omp_get_num_procs = processors()
  end function omp_get_num_procs

  integer function omp_get_thread_limit()
    type(settings), pointer :: set
    set => setting()
    omp_get_thread_limit = set%limit
    if (team_threads > 0) omp_get_thread_limit = min(set%limit, team_threads)
  end function omp_get_thread_limit

  logical function omp_in_parallel()
    omp_in_parallel = active_level() > 0
  end function omp_in_parallel

  logical function omp_in_final()
    type(settings), pointer :: set
    set => setting()
    omp_in_final = set%is_final
  end function omp_in_final

  logical function omp_in_explicit_task()
    type(settings), pointer :: set
    set => setting()
    omp_in_explicit_task = set%is_task
  end function omp_in_explicit_task

  subroutine omp_set_dynamic_4(dynamic_threads)
    logical(4), intent(in) :: dynamic_threads
    type(settings), pointer :: set
    set => setting()
    set%dynamic = dynamic_threads
  end subroutine omp_set_dynamic_4

  subroutine omp_set_dynamic_8(dynamic_threads)
    logical(8), intent(in) :: dynamic_threads
    type(settings), pointer :: set
    set => setting()
    set%dynamic = dynamic_threads
  end subroutine omp_set_dynamic_8

  logical function omp_get_dynamic()
    type(settings), pointer :: set
    set => setting()
    omp_get_dynamic = set%dynamic
  end function omp_get_dynamic

  subroutine omp_set_nested_4(nested)
    logical(4), intent(in) :: nested
    type(settings), pointer :: set
    set => setting()
    set%levels = 1
    if (nested) set%levels = thread_limit
  end subroutine omp_set_nested_4

  subroutine omp_set_nested_8(nested)
    logical(8), intent(in) :: nested
    call omp_set_nested_4(logical(nested, 4))
  end subroutine omp_set_nested_8

  logical function omp_get_nested()
    type(settings), pointer :: set
    set => setting()
    omp_get_nested = set%levels > 1
  end function omp_get_nested

  logical function omp_get_cancellation()
    omp_get_cancellation = .false.
  end function omp_get_cancellation

  subroutine omp_set_schedule(kind, chunk_size)
    integer(omp_sched_kind), intent(in) :: kind
    integer, intent(in) :: chunk_size
    type(settings), pointer :: set
    set => setting()
    set%schedule = min(max(int(kind), loop_static), loop_auto)
    set%chunk = max(chunk_size, 0)
  end subroutine omp_set_schedule

  subroutine omp_get_schedule(kind, chunk_size)
    integer(omp_sched_kind), intent(out) :: kind
    integer, intent(out) :: chunk_size
    type(settings), pointer :: set
    set => setting()
    kind = int(set%schedule, omp_sched_kind)
    chunk_size = set%chunk
  end subroutine omp_get_schedule

  integer function omp_get_supported_active_levels()
    omp_get_supported_active_levels = thread_limit
  end function omp_get_supported_active_levels

  subroutine omp_set_max_active_levels(max_levels)
    integer, intent(in) :: max_levels
    type(settings), pointer :: set
    set => setting()
    if (max_levels >= 0) set%levels = min(max_levels, thread_limit)
  end subroutine omp_set_max_active_levels

  integer function omp_get_max_active_levels()
    type(settings), pointer :: set
    set => setting()
    omp_get_max_active_levels = set%levels
  end function omp_get_max_active_levels

  integer function omp_get_level()
    omp_get_level = team_level()
  end function omp_get_level

  integer function omp_get_active_level()
    omp_get_active_level = active_level()
  end function omp_get_active_level

  integer function omp_get_ancestor_thread_num_4(level)
    integer(int32), intent(in) :: level
    omp_get_ancestor_thread_num_4 = number_at_level(level)
  end function omp_get_ancestor_thread_num_4

  integer function omp_get_ancestor_thread_num_8(level)
    integer(int64), intent(in) :: level
    omp_get_ancestor_thread_num_8 = -1
    if (level >= 0 .and. level <= team_level()) omp_get_ancestor_thread_num_8 = number_at_level(int(level, int32))
  end function omp_get_ancestor_thread_num_8

  integer function omp_get_team_size_4(level)
    integer(int32), intent(in) :: level
    omp_get_team_size_4 = size_at_level(level)
  end function omp_get_team_size_4

  integer function omp_get_team_size_8(level)
    integer(int64), intent(in) :: level
    omp_get_team_size_8 = -1
    if (level >= 0 .and. level <= team_level()) omp_get_team_size_8 = size_at_level(int(level, int32))
  end function omp_get_team_size_8

  integer(omp_proc_bind_kind) function omp_get_proc_bind()
    omp_get_proc_bind = omp_proc_bind_false
  end function omp_get_proc_bind

  integer function omp_get_num_places()
    omp_get_num_places = 0
  end function omp_get_num_places

  integer function omp_get_place_num()
    omp_get_place_num = -1
  end function omp_get_place_num

  integer function omp_get_place_num_procs(place_num)
    integer, intent(in) :: place_num
    omp_get_place_num_procs = min(place_num, 0)
    omp_get_place_num_procs = 0
  end function omp_get_place_num_procs

  integer function omp_get_partition_num_places()
    omp_get_partition_num_places = 0
  end function omp_get_partition_num_places

  ! teams

  integer function omp_get_num_teams()
    type(settings), pointer :: set
    set => setting()
    omp_get_num_teams = set%teams
  end function omp_get_num_teams

  integer function omp_get_team_num()
    type(settings), pointer :: set
    set => setting()
    omp_get_team_num = set%team
  end function omp_get_team_num

  subroutine omp_set_num_teams(num_teams)
    integer, intent(in) :: num_teams
    if (num_teams >= 0) teams = num_teams
  end subroutine omp_set_num_teams

  integer function omp_get_max_teams()
    omp_get_max_teams = teams
  end function omp_get_max_teams

  subroutine omp_set_teams_thread_limit(thread_limit)
    integer, intent(in) :: thread_limit
    if (thread_limit >= 0) team_threads = thread_limit
  end subroutine omp_set_teams_thread_limit

  integer function omp_get_teams_thread_limit()
    omp_get_teams_thread_limit = team_threads
  end function omp_get_teams_thread_limit

  ! devices: only the one on which the program runs

  integer function omp_get_num_devices()
    omp_get_num_devices = 0
  end function omp_get_num_devices

  integer function omp_get_initial_device()
    omp_get_initial_device = 0
  end function omp_get_initial_device

  integer function omp_get_device_num()
    omp_get_device_num = 0
  end function omp_get_device_num

  subroutine omp_set_default_device(device_num)
    integer, intent(in) :: device_num
    device = device_num
  end subroutine omp_set_default_device

  integer function omp_get_default_device()
    omp_get_default_device = device
  end function omp_get_default_device

  logical function omp_is_initial_device()
    omp_is_initial_device = .true.
  end function omp_is_initial_device

  integer function omp_pause_resource(kind, device_num)
    integer(omp_pause_resource_kind), intent(in) :: kind
    integer, intent(in) :: device_num
    omp_pause_resource = merge(0, 1, (kind == omp_pause_soft .or. kind == omp_pause_hard) .and. device_num <= 0)
  end function omp_pause_resource

  integer function omp_pause_resource_all(kind)
    integer(omp_pause_resource_kind), intent(in) :: kind
    omp_pause_resource_all = omp_pause_resource(kind, 0)
  end function omp_pause_resource_all

  ! locks

  subroutine omp_init_lock(svar)
    integer(omp_lock_kind), intent(out) :: svar
    svar = 0
  end subroutine omp_init_lock

  subroutine omp_init_lock_with_hint(svar, hint)
    integer(omp_lock_kind), intent(out) :: svar
    integer(omp_sync_hint_kind), intent(in) :: hint
    svar = hint
    svar = 0
  end subroutine omp_init_lock_with_hint

  subroutine omp_destroy_lock(svar)
    integer(omp_lock_kind), intent(inout) :: svar
    svar = 0
  end subroutine omp_destroy_lock

  subroutine omp_set_lock(svar)
    integer(omp_lock_kind), intent(inout) :: svar
    call lock_word(svar)
  end subroutine omp_set_lock

  subroutine omp_unset_lock(svar)
    integer(omp_lock_kind), intent(inout) :: svar
    call unlock_word(svar)
  end subroutine omp_unset_lock

  logical function omp_test_lock(svar)
    integer(omp_lock_kind), intent(inout) :: svar
    omp_test_lock = try_word(svar)
  end function omp_test_lock

  subroutine omp_init_nest_lock(nvar)
    use, intrinsic :: iso_c_binding, only: c_loc
    integer(omp_nest_lock_kind), intent(out) :: nvar
    type(nest_record), pointer :: lock
    allocate (lock)
    nvar = transfer(c_loc(lock), nvar)
  end subroutine omp_init_nest_lock

  subroutine omp_init_nest_lock_with_hint(nvar, hint)
    integer(omp_nest_lock_kind), intent(out) :: nvar
    integer(omp_sync_hint_kind), intent(in) :: hint
    nvar = hint
    call omp_init_nest_lock(nvar)
  end subroutine omp_init_nest_lock_with_hint

  subroutine find_nest(nvar, lock)
    integer(omp_nest_lock_kind), intent(in) :: nvar
    type(nest_record), pointer, intent(out) :: lock
    type(c_ptr) :: p
    p = transfer(nvar, p)
    call c_f_pointer(p, lock)
  end subroutine find_nest

  subroutine omp_destroy_nest_lock(nvar)
    integer(omp_nest_lock_kind), intent(inout) :: nvar
    type(nest_record), pointer :: lock
    call find_nest(nvar, lock)
    deallocate (lock)
    nvar = 0
  end subroutine omp_destroy_nest_lock

  subroutine omp_set_nest_lock(nvar)
    integer(omp_nest_lock_kind), intent(inout) :: nvar
    type(nest_record), pointer :: lock
    call find_nest(nvar, lock)
    if (lock%owner /= region_key()) then
      call lock_word(lock%word)
      lock%owner = region_key()
    end if
    lock%count = lock%count + 1
  end subroutine omp_set_nest_lock

  subroutine omp_unset_nest_lock(nvar)
    integer(omp_nest_lock_kind), intent(inout) :: nvar
    type(nest_record), pointer :: lock
    call find_nest(nvar, lock)
    lock%count = lock%count - 1
    if (lock%count > 0) return
    lock%owner = 0
    call unlock_word(lock%word)
  end subroutine omp_unset_nest_lock

  integer function omp_test_nest_lock(nvar)
    integer(omp_nest_lock_kind), intent(inout) :: nvar
    type(nest_record), pointer :: lock
    call find_nest(nvar, lock)
    omp_test_nest_lock = 0
    if (lock%owner /= region_key()) then
      if (.not. try_word(lock%word)) return
      lock%owner = region_key()
    end if
    lock%count = lock%count + 1
    omp_test_nest_lock = lock%count
  end function omp_test_nest_lock

  real(real64) function omp_get_wtime()
    omp_get_wtime = nanoseconds(steady_time)*1.0e-9_real64
  end function omp_get_wtime

  real(real64) function omp_get_wtick()
    omp_get_wtick = 1.0e-9_real64
  end function omp_get_wtick

  ! memory: any alignment, and in front of it its first address and the number of bytes

  function allocated_memory(alignment, bytes, is_clear) result(ptr)
    integer(int64), intent(in) :: alignment, bytes
    logical, intent(in) :: is_clear
    type(c_ptr) :: ptr
    integer(int64), pointer :: head(:)
    integer(int8), pointer :: content(:)
    integer(int64) :: address, all, start
    ptr = c_null_ptr
    if (bytes <= 0) return
    all = bytes + 16 + max(alignment, 16_int64)
    call fortrt_take_memory(all, start)
    address = start + 16
    address = address + modulo(-address, max(alignment, 16_int64))
    call c_f_pointer(transfer(address - 16, ptr), head, [2])
    head = [start, all]
    ptr = transfer(address, ptr)
    if (.not. is_clear) return
    call c_f_pointer(ptr, content, [bytes])
    content = 0_int8
  end function allocated_memory

  type(c_ptr) function omp_alloc(size, allocator) bind(c)
    integer(c_size_t), value :: size
    integer(omp_allocator_handle_kind), value :: allocator
    omp_alloc = allocated_memory(alignment_of(allocator), size, .false.)
  end function omp_alloc

  type(c_ptr) function omp_aligned_alloc(alignment, size, allocator) bind(c)
    integer(c_size_t), value :: alignment, size
    integer(omp_allocator_handle_kind), value :: allocator
    omp_aligned_alloc = allocated_memory(max(alignment, alignment_of(allocator)), size, .false.)
  end function omp_aligned_alloc

  type(c_ptr) function omp_calloc(nmemb, size, allocator) bind(c)
    integer(c_size_t), value :: nmemb, size
    integer(omp_allocator_handle_kind), value :: allocator
    omp_calloc = allocated_memory(alignment_of(allocator), nmemb*size, .true.)
  end function omp_calloc

  type(c_ptr) function omp_aligned_calloc(alignment, nmemb, size, allocator) bind(c)
    integer(c_size_t), value :: alignment, nmemb, size
    integer(omp_allocator_handle_kind), value :: allocator
    omp_aligned_calloc = allocated_memory(max(alignment, alignment_of(allocator)), nmemb*size, .true.)
  end function omp_aligned_calloc

  type(c_ptr) function omp_realloc(ptr, size, allocator, free_allocator) bind(c)
    type(c_ptr), value :: ptr
    integer(c_size_t), value :: size
    integer(omp_allocator_handle_kind), value :: allocator, free_allocator
    integer(int64), pointer :: head(:)
    integer(int64) :: from, to
    omp_realloc = omp_alloc(size, allocator)
    if (.not. c_associated(ptr)) return
    from = transfer(ptr, from)
    if (c_associated(omp_realloc)) then
      to = transfer(omp_realloc, to)
      call c_f_pointer(transfer(from - 16, ptr), head, [2])
      call fortrt_copy_memory(to, from, min(size, head(1) + head(2) - from))
    end if
    call omp_free(transfer(from, ptr), free_allocator)
  end function omp_realloc

  subroutine omp_free(ptr, allocator) bind(c)
    type(c_ptr), value :: ptr
    integer(omp_allocator_handle_kind), value :: allocator
    integer(int64), pointer :: head(:)
    if (.not. c_associated(ptr) .or. allocator < 0) return
    call c_f_pointer(transfer(transfer(ptr, 0_int64) - 16, ptr), head, [2])
    call fortrt_give_memory(head(2), head(1))
  end subroutine omp_free

  function alignment_of(allocator) result(alignment)
    integer(omp_allocator_handle_kind), intent(in) :: allocator
    integer(int64) :: alignment
    alignment = 16
    if (allocator > 1000) alignment = allocator - 1000
  end function alignment_of

  !> The number of an allocator with traits only has its alignment
  integer(omp_allocator_handle_kind) function omp_init_allocator(memspace, ntraits, traits)
    integer(omp_memspace_handle_kind), intent(in) :: memspace
    integer, intent(in) :: ntraits
    type(omp_alloctrait), intent(in) :: traits(*)
    integer :: i
    omp_init_allocator = 1016
    if (memspace < 0) omp_init_allocator = omp_null_allocator
    do i = 1, ntraits
      if (traits(i)%key == omp_atk_alignment) omp_init_allocator = 1000 + max(traits(i)%value, 16_omp_alloctrait_val_kind)
    end do
  end function omp_init_allocator

  subroutine omp_destroy_allocator(allocator)
    integer(omp_allocator_handle_kind), intent(in) :: allocator
    if (allocator == default_allocator) default_allocator = omp_default_mem_alloc
  end subroutine omp_destroy_allocator

  subroutine omp_set_default_allocator(allocator)
    integer(omp_allocator_handle_kind), intent(in) :: allocator
    default_allocator = allocator
  end subroutine omp_set_default_allocator

  integer(omp_allocator_handle_kind) function omp_get_default_allocator()
    omp_get_default_allocator = default_allocator
  end function omp_get_default_allocator

  !> A task is complete when it has run, so nothing waits for the event
  subroutine omp_fulfill_event(event)
    integer(omp_event_handle_kind), value :: event
    if (event == 0) return
  end subroutine omp_fulfill_event

  ! memory of devices

  logical function is_there(device_num)
    integer(c_int), intent(in) :: device_num
    is_there = device_num == 0 .or. device_num == omp_initial_device .or. device_num == omp_default_device
  end function is_there

  type(c_ptr) function omp_target_alloc(size, device_num) bind(c)
    integer(c_size_t), value :: size
    integer(c_int), value :: device_num
    omp_target_alloc = c_null_ptr
    if (is_there(device_num)) omp_target_alloc = allocated_memory(16_int64, size, .false.)
  end function omp_target_alloc

  subroutine omp_target_free(device_ptr, device_num) bind(c)
    type(c_ptr), value :: device_ptr
    integer(c_int), value :: device_num
    if (is_there(device_num)) call omp_free(device_ptr, omp_default_mem_alloc)
  end subroutine omp_target_free

  integer(c_int) function omp_target_is_accessible(ptr, size, device_num) bind(c)
    type(c_ptr), value :: ptr
    integer(c_size_t), value :: size
    integer(c_int), value :: device_num
    omp_target_is_accessible = merge(1_c_int, 0_c_int, c_associated(ptr) .and. size >= 0 .and. is_there(device_num))
  end function omp_target_is_accessible

  integer(c_int) function omp_target_memcpy(dst, src, length, dst_offset, src_offset, dst_device_num, src_device_num) bind(c)
    type(c_ptr), value :: dst, src
    integer(c_size_t), value :: length, dst_offset, src_offset
    integer(c_int), value :: dst_device_num, src_device_num
    integer(int64) :: to, from
    omp_target_memcpy = 22
    if (.not. c_associated(dst) .or. .not. c_associated(src)) return
    if (.not. is_there(dst_device_num) .or. .not. is_there(src_device_num)) return
    to = transfer(dst, to) + dst_offset
    from = transfer(src, from) + src_offset
    call fortrt_copy_memory(to, from, length)
    omp_target_memcpy = 0
  end function omp_target_memcpy

  integer(c_int) function omp_target_memcpy_async(dst, src, length, dst_offset, src_offset, dst_device_num, src_device_num, &
                                                  depobj_count, depobj_list) bind(c)
    type(c_ptr), value :: dst, src
    integer(c_size_t), value :: length, dst_offset, src_offset
    integer(c_int), value :: dst_device_num, src_device_num, depobj_count
    integer(omp_depend_kind), optional :: depobj_list(*)
    if (depobj_count > 0 .and. .not. present(depobj_list)) return
    omp_target_memcpy_async = omp_target_memcpy(dst, src, length, dst_offset, src_offset, dst_device_num, src_device_num)
  end function omp_target_memcpy_async

  !> The first dimension changes slowest, as in C
  integer(c_int) function omp_target_memcpy_rect(dst, src, element_size, num_dims, volume, dst_offsets, src_offsets, &
                                                 dst_dimensions, src_dimensions, dst_device_num, src_device_num) bind(c)
    type(c_ptr), value :: dst, src
    integer(c_size_t), value :: element_size
    integer(c_int), value :: num_dims, dst_device_num, src_device_num
    integer(c_size_t), intent(in) :: volume(*), dst_offsets(*), src_offsets(*), dst_dimensions(*), src_dimensions(*)
    integer(int64) :: to, from, start_to, start_from, i, rest, place, index
    integer :: k
    if (.not. c_associated(dst) .and. .not. c_associated(src)) then
      omp_target_memcpy_rect = huge(1_c_int)         ! the number of dimensions that is possible
      return
    end if
    omp_target_memcpy_rect = 22
    if (.not. c_associated(dst) .or. .not. c_associated(src) .or. num_dims < 1) return
    if (.not. is_there(dst_device_num) .or. .not. is_there(src_device_num)) return
    start_to = transfer(dst, to)
    start_from = transfer(src, from)
    do i = 0, product(volume(1:num_dims - 1)) - 1
      to = dst_offsets(num_dims)
      from = src_offsets(num_dims)
      place = dst_dimensions(num_dims)
      index = src_dimensions(num_dims)
      rest = i
      do k = num_dims - 1, 1, -1
        to = to + (dst_offsets(k) + mod(rest, volume(k)))*place
        from = from + (src_offsets(k) + mod(rest, volume(k)))*index
        place = place*dst_dimensions(k)
        index = index*src_dimensions(k)
        rest = rest/volume(k)
      end do
      call fortrt_copy_memory(start_to + to*element_size, start_from + from*element_size, volume(num_dims)*element_size)
    end do
    omp_target_memcpy_rect = 0
  end function omp_target_memcpy_rect

  integer(c_int) function omp_target_memcpy_rect_async(dst, src, element_size, num_dims, volume, dst_offsets, src_offsets, &
      dst_dimensions, src_dimensions, dst_device_num, src_device_num, depobj_count, depobj_list) bind(c)
    type(c_ptr), value :: dst, src
    integer(c_size_t), value :: element_size
    integer(c_int), value :: num_dims, dst_device_num, src_device_num, depobj_count
    integer(c_size_t), intent(in) :: volume(*), dst_offsets(*), src_offsets(*), dst_dimensions(*), src_dimensions(*)
    integer(omp_depend_kind), optional :: depobj_list(*)
    if (depobj_count > 0 .and. .not. present(depobj_list)) return
    omp_target_memcpy_rect_async = omp_target_memcpy_rect(dst, src, element_size, num_dims, volume, dst_offsets, src_offsets, &
                                                          dst_dimensions, src_dimensions, dst_device_num, src_device_num)
  end function omp_target_memcpy_rect_async

  type(c_ptr) function omp_target_memset(ptr, val, count, device_num) bind(c)
    type(c_ptr), value :: ptr
    integer(c_int), value :: val, device_num
    integer(c_size_t), value :: count
    integer(int8), pointer :: content(:)
    omp_target_memset = ptr
    if (.not. c_associated(ptr) .or. .not. is_there(device_num)) return
    call c_f_pointer(ptr, content, [count])
    content = transfer(val, content, 1)
  end function omp_target_memset

  type(c_ptr) function omp_target_memset_async(ptr, val, count, device_num, depobj_count, depobj_list) bind(c)
    type(c_ptr), value :: ptr
    integer(c_int), value :: val, device_num, depobj_count
    integer(c_size_t), value :: count
    integer(omp_depend_kind), optional :: depobj_list(*)
    omp_target_memset_async = c_null_ptr
    if (depobj_count > 0 .and. .not. present(depobj_list)) return
    omp_target_memset_async = omp_target_memset(ptr, val, count, device_num)
  end function omp_target_memset_async

  integer(c_int) function omp_target_associate_ptr(host_ptr, device_ptr, size, device_offset, device_num) bind(c)
    type(c_ptr), value :: host_ptr, device_ptr
    integer(c_size_t), value :: size, device_offset
    integer(c_int), value :: device_num
    omp_target_associate_ptr = 22                    ! the memory of the only device is that of the program
    if (is_there(device_num) .and. size + device_offset < 0 .and. c_associated(host_ptr, device_ptr)) &
      omp_target_associate_ptr = 0
  end function omp_target_associate_ptr

  integer(c_int) function omp_target_disassociate_ptr(ptr, device_num) bind(c)
    type(c_ptr), value :: ptr
    integer(c_int), value :: device_num
    omp_target_disassociate_ptr = 22
    if (.not. c_associated(ptr) .and. device_num < -10) omp_target_disassociate_ptr = 0
  end function omp_target_disassociate_ptr

  integer(c_int) function omp_target_is_present(ptr, device_num) bind(c)
    type(c_ptr), value :: ptr
    integer(c_int), value :: device_num
    omp_target_is_present = merge(1_c_int, 0_c_int, c_associated(ptr) .and. is_there(device_num))
  end function omp_target_is_present

  type(c_ptr) function omp_get_mapped_ptr(ptr, device_num) bind(c)
    type(c_ptr), value :: ptr
    integer(c_int), value :: device_num
    omp_get_mapped_ptr = c_null_ptr
    if (is_there(device_num)) omp_get_mapped_ptr = ptr
  end function omp_get_mapped_ptr

end module fortrt_omp_lib
