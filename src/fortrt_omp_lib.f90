!> The module omp_lib for a program with one thread: every parallel region has a team of one.
!> What a program sets it can ask for again.
module fortrt_omp_lib
  use, intrinsic :: iso_fortran_env, only: int32, int64, real64
  use, intrinsic :: iso_c_binding, only: c_ptr, c_null_ptr, c_size_t, c_associated, c_int
  use fortrt_boxes, only: fortrt_take_memory, fortrt_give_memory
  use fortrt_clock, only: nanoseconds, steady_time
  implicit none
  public
  private :: int32, int64, real64, c_ptr, c_null_ptr, c_size_t, c_associated, c_int, fortrt_take_memory, fortrt_give_memory, &
             nanoseconds, steady_time, threads, teams, team_threads, device, levels, dynamic, nested, kind_of_schedule, &
             chunk_of_schedule

  integer, parameter :: openmp_version = 202011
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
  integer, parameter :: omp_initial_device = -1, omp_invalid_device = -4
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
  interface omp_set_num_threads
    module procedure omp_set_num_threads_4, omp_set_num_threads_8
  end interface omp_set_num_threads

  integer :: threads = 1, teams = 0, team_threads = 0, device = 0, levels = 1, chunk_of_schedule = 1
  integer(omp_sched_kind) :: kind_of_schedule = omp_sched_dynamic
  logical :: dynamic = .false., nested = .false.

contains

  subroutine omp_set_num_threads_4(num_threads)
    integer(int32), intent(in) :: num_threads
    if (num_threads > 0) threads = num_threads
  end subroutine omp_set_num_threads_4

  subroutine omp_set_num_threads_8(num_threads)
    integer(int64), intent(in) :: num_threads
    call omp_set_num_threads_4(int(num_threads, int32))
  end subroutine omp_set_num_threads_8

  integer function omp_get_num_threads()
    omp_get_num_threads = 1
  end function omp_get_num_threads

  integer function omp_get_max_threads()
    omp_get_max_threads = threads
  end function omp_get_max_threads

  integer function omp_get_thread_num()
    omp_get_thread_num = 0
  end function omp_get_thread_num

  integer function omp_get_num_procs()
    omp_get_num_procs = 1
  end function omp_get_num_procs

  integer function omp_get_thread_limit()
    omp_get_thread_limit = huge(1)
  end function omp_get_thread_limit

  logical function omp_in_parallel()
    omp_in_parallel = .false.
  end function omp_in_parallel

  logical function omp_in_final()
    omp_in_final = .false.
  end function omp_in_final

  logical function omp_in_explicit_task()
    omp_in_explicit_task = .false.
  end function omp_in_explicit_task

  subroutine omp_set_dynamic_4(dynamic_threads)
    logical(4), intent(in) :: dynamic_threads
    dynamic = dynamic_threads
  end subroutine omp_set_dynamic_4

  subroutine omp_set_dynamic_8(dynamic_threads)
    logical(8), intent(in) :: dynamic_threads
    dynamic = dynamic_threads
  end subroutine omp_set_dynamic_8

  logical function omp_get_dynamic()
    omp_get_dynamic = dynamic
  end function omp_get_dynamic

  subroutine omp_set_nested_4(is_nested)
    logical(4), intent(in) :: is_nested
    nested = is_nested
  end subroutine omp_set_nested_4

  subroutine omp_set_nested_8(is_nested)
    logical(8), intent(in) :: is_nested
    nested = is_nested
  end subroutine omp_set_nested_8

  logical function omp_get_nested()
    omp_get_nested = nested
  end function omp_get_nested

  logical function omp_get_cancellation()
    omp_get_cancellation = .false.
  end function omp_get_cancellation

  subroutine omp_set_schedule(kind, chunk_size)
    integer(omp_sched_kind), intent(in) :: kind
    integer, intent(in) :: chunk_size
    kind_of_schedule = kind
    chunk_of_schedule = max(chunk_size, 0)
  end subroutine omp_set_schedule

  subroutine omp_get_schedule(kind, chunk_size)
    integer(omp_sched_kind), intent(out) :: kind
    integer, intent(out) :: chunk_size
    kind = kind_of_schedule
    chunk_size = chunk_of_schedule
  end subroutine omp_get_schedule

  integer function omp_get_supported_active_levels()
    omp_get_supported_active_levels = 1
  end function omp_get_supported_active_levels

  subroutine omp_set_max_active_levels(max_levels)
    integer, intent(in) :: max_levels
    if (max_levels >= 0) levels = max_levels
  end subroutine omp_set_max_active_levels

  integer function omp_get_max_active_levels()
    omp_get_max_active_levels = levels
  end function omp_get_max_active_levels

  integer function omp_get_level()
    omp_get_level = 0
  end function omp_get_level

  integer function omp_get_active_level()
    omp_get_active_level = 0
  end function omp_get_active_level

  integer function omp_get_ancestor_thread_num(level)
    integer, intent(in) :: level
    omp_get_ancestor_thread_num = merge(0, -1, level == 0)
  end function omp_get_ancestor_thread_num

  integer function omp_get_team_size(level)
    integer, intent(in) :: level
    omp_get_team_size = merge(1, -1, level == 0)
  end function omp_get_team_size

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
    omp_get_num_teams = 1
  end function omp_get_num_teams

  integer function omp_get_team_num()
    omp_get_team_num = 0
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

  ! locks: 0 for an open one, otherwise how often it was set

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
    svar = 1
  end subroutine omp_set_lock

  subroutine omp_unset_lock(svar)
    integer(omp_lock_kind), intent(inout) :: svar
    svar = 0
  end subroutine omp_unset_lock

  logical function omp_test_lock(svar)
    integer(omp_lock_kind), intent(inout) :: svar
    omp_test_lock = svar == 0
    svar = 1
  end function omp_test_lock

  subroutine omp_init_nest_lock(nvar)
    integer(omp_nest_lock_kind), intent(out) :: nvar
    nvar = 0
  end subroutine omp_init_nest_lock

  subroutine omp_destroy_nest_lock(nvar)
    integer(omp_nest_lock_kind), intent(inout) :: nvar
    nvar = 0
  end subroutine omp_destroy_nest_lock

  subroutine omp_set_nest_lock(nvar)
    integer(omp_nest_lock_kind), intent(inout) :: nvar
    nvar = nvar + 1
  end subroutine omp_set_nest_lock

  subroutine omp_unset_nest_lock(nvar)
    integer(omp_nest_lock_kind), intent(inout) :: nvar
    nvar = nvar - 1
  end subroutine omp_unset_nest_lock

  integer function omp_test_nest_lock(nvar)
    integer(omp_nest_lock_kind), intent(inout) :: nvar
    nvar = nvar + 1
    omp_test_nest_lock = int(nvar)
  end function omp_test_nest_lock

  real(real64) function omp_get_wtime()
    omp_get_wtime = nanoseconds(steady_time)*1.0e-9_real64
  end function omp_get_wtime

  real(real64) function omp_get_wtick()
    omp_get_wtick = 1.0e-9_real64
  end function omp_get_wtick

  ! memory. In front of it stands the number of its bytes

  type(c_ptr) function omp_alloc(size, allocator)
    integer(c_size_t), value :: size
    integer(omp_allocator_handle_kind), value :: allocator
    integer(int64) :: address
    allocator = omp_default_mem_alloc
    call fortrt_take_memory(size + 16*allocator, address)
    omp_alloc = transfer(address + 16, omp_alloc)
    call note_bytes(omp_alloc, size + 16)
  end function omp_alloc

  subroutine note_bytes(ptr, bytes)
    use, intrinsic :: iso_c_binding, only: c_f_pointer
    type(c_ptr), intent(in) :: ptr
    integer(int64), intent(in) :: bytes
    integer(int64), pointer :: head
    type(c_ptr) :: start
    start = transfer(transfer(ptr, 0_int64) - 16, start)
    call c_f_pointer(start, head)
    head = bytes
  end subroutine note_bytes

  subroutine omp_free(ptr, allocator)
    use, intrinsic :: iso_c_binding, only: c_f_pointer
    type(c_ptr), value :: ptr
    integer(omp_allocator_handle_kind), value :: allocator
    integer(int64), pointer :: head
    integer(int64) :: address
    if (.not. c_associated(ptr) .or. allocator < 0) return
    address = transfer(ptr, address) - 16
    call c_f_pointer(transfer(address, ptr), head)
    call fortrt_give_memory(head, address)
  end subroutine omp_free

  integer(omp_allocator_handle_kind) function omp_get_default_allocator()
    omp_get_default_allocator = omp_default_mem_alloc
  end function omp_get_default_allocator

  logical function omp_target_is_present(ptr, device_num)
    type(c_ptr), value :: ptr
    integer(c_int), value :: device_num
    omp_target_is_present = c_associated(ptr) .and. device_num <= 0
  end function omp_target_is_present

  type(c_ptr) function omp_get_mapped_ptr(ptr, device_num)
    type(c_ptr), value :: ptr
    integer(c_int), value :: device_num
    omp_get_mapped_ptr = c_null_ptr
    if (device_num <= 0) omp_get_mapped_ptr = ptr
  end function omp_get_mapped_ptr

end module fortrt_omp_lib
