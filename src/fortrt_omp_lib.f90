!> The module omp_lib. fortrt_threads has the teams. There are no other devices and one team of teams.
module fortrt_omp_lib
  use, intrinsic :: iso_fortran_env, only: int8, int32, int64, real64
  use, intrinsic :: iso_c_binding, only: c_ptr, c_null_ptr, c_size_t, c_associated, c_int, c_f_pointer, &
                                         c_intptr_t, c_loc
  use fortrt_boxes, only: fortrt_box, count_elements, fortrt_take_memory, fortrt_give_memory, fortrt_copy_memory
  use fortrt_stop, only: end_text
  use fortrt_system, only: call_system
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
             nanoseconds, steady_time, teams, team_threads, device, fortrt_copy_memory, c_f_pointer, &
             allocated_memory, placed_memory, place_box, keep_place, note_place, places, places_lock, oldest_place, &
             construct_allocator, end_construct_allocator, &
             fortrt_box, count_elements, fortrt_take_aligned, is_there, &
             c_intptr_t, c_loc, host_text, &
             read_affinity_format, end_text, call_system, affinity_format, &
             affinity_text, add_field, processor_list, decimal_text, hexadecimal_text, interop_status, property_names, &
             host_device

  integer, parameter :: openmp_version = 202111
  integer(int64) :: places(2, 1000) = 0              !! addresses from place_box and their alignment
  integer(int32) :: places_lock = 0
  integer :: oldest_place = 0
  integer, parameter :: omp_lock_kind = int32, omp_nest_lock_kind = int64, omp_sched_kind = int32
  integer, parameter :: omp_proc_bind_kind = int32, omp_lock_hint_kind = int32, omp_sync_hint_kind = int32
  integer, parameter :: omp_pause_resource_kind = int32, omp_depend_kind = 2*int64, omp_event_handle_kind = int64
  integer, parameter :: omp_allocator_handle_kind = int64, omp_alloctrait_key_kind = int32, omp_alloctrait_val_kind = int64
  integer, parameter :: omp_memspace_handle_kind = int64, omp_interop_kind = int64, omp_interop_fr_kind = int32
  integer, parameter :: omp_interop_property_kind = int32, omp_interop_rc_kind = int32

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
    omp_cgroup_mem_alloc = 6, omp_pteam_mem_alloc = 7, omp_thread_mem_alloc = 8, &
    ompx_gnu_pinned_mem_alloc = 200, ompx_gnu_managed_mem_alloc = 201
  integer(omp_memspace_handle_kind), parameter :: omp_default_mem_space = 0, omp_large_cap_mem_space = 1, &
    omp_const_mem_space = 2, omp_high_bw_mem_space = 3, omp_low_lat_mem_space = 4, ompx_gnu_managed_mem_space = 200
  integer(omp_alloctrait_key_kind), parameter :: omp_atk_sync_hint = 1, omp_atk_alignment = 2, omp_atk_access = 3, &
    omp_atk_pool_size = 4, omp_atk_fallback = 5, omp_atk_fb_data = 6, omp_atk_pinned = 7, omp_atk_partition = 8
  integer(omp_alloctrait_val_kind), parameter :: omp_atv_default = -1, omp_atv_false = 0, omp_atv_true = 1, &
    omp_atv_contended = 3, omp_atv_uncontended = 4, omp_atv_serialized = 5, omp_atv_sequential = 5, omp_atv_private = 6, &
    omp_atv_all = 7, omp_atv_thread = 8, omp_atv_pteam = 9, omp_atv_cgroup = 10, &
    omp_atv_default_mem_fb = 11, omp_atv_null_fb = 12, &
    omp_atv_abort_fb = 13, omp_atv_allocator_fb = 14, omp_atv_environment = 15, omp_atv_nearest = 16, &
    omp_atv_blocked = 17, omp_atv_interleaved = 18
  integer, parameter :: omp_initial_device = -1, omp_default_device = -5, omp_invalid_device = -4
  integer(omp_interop_kind), parameter :: omp_interop_none = 0
  integer(omp_interop_fr_kind), parameter :: omp_ifr_cuda = 1, omp_ifr_cuda_driver = 2, omp_ifr_opencl = 3, omp_ifr_sycl = 4, &
    omp_ifr_hip = 5, omp_ifr_level_zero = 6, omp_ifr_hsa = 7, omp_ifr_last = 7
  integer(omp_interop_property_kind), parameter :: omp_ipr_fr_id = -1, omp_ipr_fr_name = -2, omp_ipr_vendor = -3, &
    omp_ipr_vendor_name = -4, omp_ipr_device_num = -5, omp_ipr_platform = -6, omp_ipr_device = -7, &
    omp_ipr_device_context = -8, omp_ipr_targetsync = -9, omp_ipr_first = omp_ipr_targetsync
  integer(omp_interop_rc_kind), parameter :: omp_irc_no_value = 1, omp_irc_success = 0, omp_irc_empty = -1, &
    omp_irc_out_of_range = -2, omp_irc_type_int = -3, omp_irc_type_ptr = -4, omp_irc_type_str = -5, omp_irc_other = -6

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

  interface omp_set_num_teams
    module procedure omp_set_num_teams_4, omp_set_num_teams_8
  end interface omp_set_num_teams
  interface omp_set_default_device
    module procedure omp_set_default_device_4, omp_set_default_device_8
  end interface omp_set_default_device
  interface omp_set_teams_thread_limit
    module procedure omp_set_teams_thread_limit_4, omp_set_teams_thread_limit_8
  end interface omp_set_teams_thread_limit
  interface omp_set_max_active_levels
    module procedure omp_set_max_active_levels_4, omp_set_max_active_levels_8
  end interface omp_set_max_active_levels
  interface omp_set_schedule
    module procedure omp_set_schedule_4, omp_set_schedule_8
  end interface omp_set_schedule
  interface omp_get_schedule
    module procedure omp_get_schedule_4, omp_get_schedule_8
  end interface omp_get_schedule
  interface omp_get_place_num_procs
    module procedure omp_get_place_num_procs_4, omp_get_place_num_procs_8
  end interface omp_get_place_num_procs
  interface omp_get_place_proc_ids
    module procedure omp_get_place_proc_ids_4, omp_get_place_proc_ids_8
  end interface omp_get_place_proc_ids
  interface omp_get_partition_place_nums
    module procedure omp_get_partition_place_nums_4, omp_get_partition_place_nums_8
  end interface omp_get_partition_place_nums
  interface omp_get_uid_from_device
    module procedure omp_get_uid_from_device_4, omp_get_uid_from_device_8
  end interface omp_get_uid_from_device
  interface omp_display_env
    module procedure omp_display_env_4, omp_display_env_8
  end interface omp_display_env

  character(len=:), allocatable, target :: affinity_format      !! not given: the usual one
  character(len=18), target :: host_device = 'OMP_INITIAL_DEVICE'
  character(len=14), target :: property_names(-9:-1) = ['targetsync    ', 'device_context', 'device        ', 'platform      ', &
                       'device_num    ', 'vendor_name   ', 'vendor        ', 'fr_name       ', 'fr_id         ']

  !> A lock that a thread can set again while it has it. The variable of the program has its address
  type :: nest_record
    integer(int32) :: word = 0
    integer :: count = 0
    integer(int64) :: owner = 0
  end type nest_record

  type :: allocator_record
    integer(int64) :: alignment = 16, pool = huge(0_int64), used = 0, fallback = omp_atv_default_mem_fb
    integer(int64) :: next = omp_default_mem_alloc
    integer(int32) :: word = 0
  end type allocator_record
  integer(int64), parameter :: predefined_allocators = 1000    ! greater numbers are addresses of records
  integer :: teams = 0, team_threads = 0, device = 0

  interface
    subroutine fortrt_lock_library()
    end subroutine fortrt_lock_library
    subroutine fortrt_unlock_library()
    end subroutine fortrt_unlock_library
  end interface
  private :: fortrt_lock_library, fortrt_unlock_library

  interface
    subroutine fortrt_take_aligned(bytes, alignment, address)
      import :: int64
      integer(int64), intent(in) :: bytes, alignment
      integer(int64), intent(out) :: address
    end subroutine fortrt_take_aligned
  end interface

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

  subroutine omp_set_schedule_4(kind, chunk_size)
    integer(omp_sched_kind), intent(in) :: kind
    integer(int32), intent(in) :: chunk_size
    type(settings), pointer :: set
    set => setting()
    set%schedule = min(max(int(kind), loop_static), loop_auto)
    set%chunk = max(chunk_size, 0)
  end subroutine omp_set_schedule_4

  subroutine omp_get_schedule_4(kind, chunk_size)
    integer(omp_sched_kind), intent(out) :: kind
    integer(int32), intent(out) :: chunk_size
    type(settings), pointer :: set
    set => setting()
    kind = int(set%schedule, omp_sched_kind)
    chunk_size = set%chunk
  end subroutine omp_get_schedule_4

  subroutine omp_set_schedule_8(kind, chunk_size)
    integer(omp_sched_kind), intent(in) :: kind
    integer(int64), intent(in) :: chunk_size
    call omp_set_schedule_4(kind, int(chunk_size, int32))
  end subroutine omp_set_schedule_8

  subroutine omp_get_schedule_8(kind, chunk_size)
    integer(omp_sched_kind), intent(out) :: kind
    integer(int64), intent(out) :: chunk_size
    integer(int32) :: size
    call omp_get_schedule_4(kind, size)
    chunk_size = size
  end subroutine omp_get_schedule_8

  integer function omp_get_supported_active_levels()
    omp_get_supported_active_levels = thread_limit
  end function omp_get_supported_active_levels

  subroutine omp_set_max_active_levels_4(max_levels)
    integer(int32), intent(in) :: max_levels
    type(settings), pointer :: set
    set => setting()
    if (max_levels >= 0) set%levels = min(max_levels, thread_limit)
  end subroutine omp_set_max_active_levels_4

  subroutine omp_set_max_active_levels_8(max_levels)
    integer(int64), intent(in) :: max_levels
    call omp_set_max_active_levels_4(int(max_levels, int32))
  end subroutine omp_set_max_active_levels_8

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

  integer function omp_get_place_num_procs_4(place_num)
    integer(int32), intent(in) :: place_num
    omp_get_place_num_procs_4 = min(place_num, 0)
    omp_get_place_num_procs_4 = 0
  end function omp_get_place_num_procs_4

  integer function omp_get_place_num_procs_8(place_num)
    integer(int64), intent(in) :: place_num
    omp_get_place_num_procs_8 = omp_get_place_num_procs_4(int(place_num, int32))
  end function omp_get_place_num_procs_8

  !> There are no places, so nothing is stored
  subroutine omp_get_place_proc_ids_4(place_num, ids)
    integer(int32), intent(in) :: place_num
    integer(int32), intent(inout) :: ids(*)
    if (place_num < 0) ids(1:0) = 0
  end subroutine omp_get_place_proc_ids_4

  subroutine omp_get_place_proc_ids_8(place_num, ids)
    integer(int64), intent(in) :: place_num
    integer(int64), intent(inout) :: ids(*)
    if (place_num < 0) ids(1:0) = 0
  end subroutine omp_get_place_proc_ids_8

  subroutine omp_get_partition_place_nums_4(place_nums)
    integer(int32), intent(inout) :: place_nums(*)
    place_nums(1:0) = 0
  end subroutine omp_get_partition_place_nums_4

  subroutine omp_get_partition_place_nums_8(place_nums)
    integer(int64), intent(inout) :: place_nums(*)
    place_nums(1:0) = 0
  end subroutine omp_get_partition_place_nums_8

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

  subroutine omp_set_num_teams_4(num_teams)
    integer(int32), intent(in) :: num_teams
    if (num_teams >= 0) teams = num_teams
  end subroutine omp_set_num_teams_4

  subroutine omp_set_num_teams_8(num_teams)
    integer(int64), intent(in) :: num_teams
    call omp_set_num_teams_4(int(num_teams, int32))
  end subroutine omp_set_num_teams_8

  integer function omp_get_max_teams()
    omp_get_max_teams = teams
  end function omp_get_max_teams

  subroutine omp_set_teams_thread_limit_4(thread_limit)
    integer(int32), intent(in) :: thread_limit
    if (thread_limit >= 0) team_threads = thread_limit
  end subroutine omp_set_teams_thread_limit_4

  subroutine omp_set_teams_thread_limit_8(thread_limit)
    integer(int64), intent(in) :: thread_limit
    call omp_set_teams_thread_limit_4(int(thread_limit, int32))
  end subroutine omp_set_teams_thread_limit_8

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

  subroutine omp_set_default_device_4(device_num)
    integer(int32), intent(in) :: device_num
    if (device_num /= omp_default_device) device = device_num
  end subroutine omp_set_default_device_4

  subroutine omp_set_default_device_8(device_num)
    integer(int64), intent(in) :: device_num
    call omp_set_default_device_4(int(device_num, int32))
  end subroutine omp_set_default_device_8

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

  ! memory: any alignment, and in front of it its first address, the number of bytes, the allocator and the size

  function allocated_memory(alignment, bytes, allocator, is_clear) result(ptr)
    integer(int64), intent(in) :: alignment, bytes
    integer(omp_allocator_handle_kind), intent(in) :: allocator
    logical, intent(in) :: is_clear
    type(c_ptr) :: ptr
    type(allocator_record), pointer :: one
    integer(int64), pointer :: head(:)
    integer(int8), pointer :: content(:)
    integer(int64) :: address, all, start, needed
    integer(omp_allocator_handle_kind) :: from
    logical :: fits
    ptr = c_null_ptr
    if (bytes <= 0) return
    from = allocator
    if (from == omp_null_allocator) from = omp_get_default_allocator()
    needed = max(alignment, 16_int64)
    do while (from > predefined_allocators)
      call c_f_pointer(transfer(from, ptr), one)
      call lock_word(one%word)
      fits = bytes <= one%pool - one%used
      if (fits) one%used = one%used + bytes
      call unlock_word(one%word)
      if (fits) then
        needed = max(needed, one%alignment)
        exit
      end if
      select case (one%fallback)
      case (omp_atv_null_fb)
        return
      case (omp_atv_abort_fb)
        error stop 'no memory in the pool of the allocator'
      case (omp_atv_allocator_fb)
        from = one%next
      case default
        from = omp_default_mem_alloc
      end select
    end do
    all = bytes + 32 + needed
    call fortrt_take_memory(all, start)
    address = start + 32
    address = address + modulo(-address, needed)
    call c_f_pointer(transfer(address - 32, ptr), head, [4])
    head = [start, all, int(from, int64), bytes]
    ptr = transfer(address, ptr)
    if (.not. is_clear) return
    call c_f_pointer(ptr, content, [bytes])
    content = 0_int8
  end function allocated_memory

  !> Memory for a variable of the directive allocate. free of C ends it like any other
  function placed_memory(bytes, alignment, allocator) result(address)
    integer(int64), intent(in) :: bytes, alignment
    integer(omp_allocator_handle_kind), intent(in) :: allocator
    integer(int64) :: address
    type(allocator_record), pointer :: one
    integer(int64) :: needed
    integer(omp_allocator_handle_kind) :: from
    from = allocator
    if (from == omp_null_allocator) from = omp_get_default_allocator()
    needed = max(alignment, 16_int64)
    if (from > predefined_allocators) then
      call c_f_pointer(transfer(from, c_null_ptr), one)
      needed = max(needed, one%alignment)
    end if
    call fortrt_take_aligned(max(bytes, 1_int64), needed, address)
  end function placed_memory

  !> The same for what the statement allocate has just made, before it gets a value
  subroutine place_box(box, alignment, allocator)
    type(fortrt_box), intent(inout) :: box
    integer(int64), intent(in) :: alignment
    integer(omp_allocator_handle_kind), intent(in) :: allocator
    type(allocator_record), pointer :: one
    integer(int64) :: bytes, needed
    bytes = count_elements(box)*box%length
    call fortrt_give_memory(bytes, box%address)
    box%address = placed_memory(bytes, alignment, allocator)
    needed = max(alignment, 16_int64)
    if (allocator > predefined_allocators) then
      call c_f_pointer(transfer(allocator, c_null_ptr), one)
      needed = max(needed, one%alignment)
    end if
    call note_place(box%address, needed)
  end subroutine place_box

  subroutine note_place(address, alignment)
    integer(int64), intent(in) :: address, alignment
    integer :: k
    call lock_word(places_lock)
    k = findloc(places(1, :), address, 1)            ! the memory was given back since
    if (k == 0) then
      oldest_place = mod(oldest_place, size(places, 2)) + 1
      k = oldest_place
    end if
    places(:, k) = [address, alignment]
    call unlock_word(places_lock)
  end subroutine note_place

  !> An assignment has given the variable other memory than that at old. It has to be aligned like that of place_box
  subroutine keep_place(box, old)
    type(fortrt_box), intent(inout) :: box
    integer(int64), intent(in) :: old
    integer(int64) :: alignment, bytes, address
    integer :: k
    if (old == 0 .or. box%address == old) return
    call lock_word(places_lock)
    k = findloc(places(1, :), old, 1)
    if (k > 0) alignment = places(2, k)
    call unlock_word(places_lock)
    if (k == 0) return
    bytes = max(count_elements(box)*box%length, 1_int64)
    call fortrt_take_aligned(bytes, alignment, address)
    call fortrt_copy_memory(address, box%address, bytes)
    call fortrt_give_memory(bytes, box%address)
    box%address = address
    call note_place(address, alignment)
  end subroutine keep_place

  type(c_ptr) function omp_alloc(size, allocator) bind(c)
    integer(c_size_t), value :: size
    integer(omp_allocator_handle_kind), value :: allocator
    omp_alloc = allocated_memory(16_int64, size, allocator, .false.)
  end function omp_alloc

  type(c_ptr) function omp_aligned_alloc(alignment, size, allocator) bind(c)
    integer(c_size_t), value :: alignment, size
    integer(omp_allocator_handle_kind), value :: allocator
    omp_aligned_alloc = allocated_memory(alignment, size, allocator, .false.)
  end function omp_aligned_alloc

  type(c_ptr) function omp_calloc(nmemb, size, allocator) bind(c)
    integer(c_size_t), value :: nmemb, size
    integer(omp_allocator_handle_kind), value :: allocator
    omp_calloc = omp_aligned_calloc(16_c_size_t, nmemb, size, allocator)
  end function omp_calloc

  type(c_ptr) function omp_aligned_calloc(alignment, nmemb, size, allocator) bind(c)
    integer(c_size_t), value :: alignment, nmemb, size
    integer(omp_allocator_handle_kind), value :: allocator
    omp_aligned_calloc = c_null_ptr
    if (size <= 0 .or. nmemb <= 0) return
    if (nmemb > huge(size)/2/size) return
    omp_aligned_calloc = allocated_memory(alignment, nmemb*size, allocator, .true.)
  end function omp_aligned_calloc

  type(c_ptr) function omp_realloc(ptr, size, allocator, free_allocator) bind(c)
    type(c_ptr), value :: ptr
    integer(c_size_t), value :: size
    integer(omp_allocator_handle_kind), value :: allocator, free_allocator
    integer(omp_allocator_handle_kind) :: next
    integer(int64), pointer :: head(:)
    integer(int64) :: from, to
    next = allocator
    if (next == omp_null_allocator) next = free_allocator
    if (.not. c_associated(ptr)) then
      omp_realloc = omp_alloc(size, next)
      return
    end if
    from = transfer(ptr, from)
    call c_f_pointer(transfer(from - 32, ptr), head, [4])
    if (next == omp_null_allocator) next = head(3)
    if (next == head(3)) call use_pool(next, -head(4))
    omp_realloc = omp_alloc(size, next)
    if (next == head(3)) call use_pool(next, head(4))
    if (c_associated(omp_realloc)) then
      to = transfer(omp_realloc, to)
      call fortrt_copy_memory(to, from, min(size, head(4)))
    else if (size > 0) then
      return
    end if
    call omp_free(transfer(from, ptr), free_allocator)
  end function omp_realloc

  subroutine use_pool(allocator, bytes)
    integer(int64), intent(in) :: allocator, bytes
    type(allocator_record), pointer :: one
    if (allocator <= predefined_allocators) return
    call c_f_pointer(transfer(allocator, c_null_ptr), one)
    call lock_word(one%word)
    one%used = one%used + bytes
    call unlock_word(one%word)
  end subroutine use_pool

  subroutine omp_free(ptr, allocator) bind(c)
    type(c_ptr), value :: ptr
    integer(omp_allocator_handle_kind), value :: allocator
    integer(int64), pointer :: head(:)
    if (.not. c_associated(ptr) .or. allocator < 0) return
    call c_f_pointer(transfer(transfer(ptr, 0_int64) - 32, ptr), head, [4])
    call use_pool(head(3), -head(4))
    call fortrt_give_memory(head(2), head(1))
  end subroutine omp_free

  !> The number of an allocator with traits is the address of its record
  integer(omp_allocator_handle_kind) function omp_init_allocator(memspace, ntraits, traits)
    integer(omp_memspace_handle_kind), intent(in) :: memspace
    integer, intent(in) :: ntraits
    type(omp_alloctrait), intent(in) :: traits(*)
    type(allocator_record), pointer :: one
    type(allocator_record) :: new
    integer(int64) :: value
    integer :: i
    omp_init_allocator = omp_null_allocator
    if (memspace < 0) return
    do i = 1, ntraits
      value = traits(i)%value
      if (value == omp_atv_default .and. traits(i)%key /= omp_atk_fb_data) cycle
      select case (traits(i)%key)
      case (omp_atk_alignment)
        if (value <= 0 .or. iand(value, value - 1) /= 0) return
        new%alignment = max(value, 16_int64)
      case (omp_atk_pool_size)
        new%pool = value
      case (omp_atk_fallback)
        if (value < omp_atv_default_mem_fb .or. value > omp_atv_allocator_fb) return
        new%fallback = value
      case (omp_atk_fb_data)
        new%next = value
      end select
    end do
    allocate (one)
    one = new
    omp_init_allocator = transfer(c_loc(one), omp_init_allocator)
  end function omp_init_allocator

  !> The allocator of a construct target with the clause uses_allocators. traits: address of their array
  function construct_allocator(memspace, count, traits) result(allocator)
    integer(int64), intent(in) :: memspace, count, traits
    integer(omp_allocator_handle_kind) :: allocator
    type(omp_alloctrait), pointer :: given(:)
    call c_f_pointer(transfer(traits, c_null_ptr), given, [count])
    allocator = omp_init_allocator(int(memspace, omp_memspace_handle_kind), int(count), given)
  end function construct_allocator

  subroutine end_construct_allocator(allocator)
    integer(int64), intent(in) :: allocator
    call omp_destroy_allocator(int(allocator, omp_allocator_handle_kind))
  end subroutine end_construct_allocator

  subroutine omp_destroy_allocator(allocator)
    integer(omp_allocator_handle_kind), intent(in) :: allocator
    type(allocator_record), pointer :: one
    if (allocator == omp_get_default_allocator()) call omp_set_default_allocator(omp_default_mem_alloc)
    if (allocator <= predefined_allocators) return
    call c_f_pointer(transfer(allocator, c_null_ptr), one)
    deallocate (one)
  end subroutine omp_destroy_allocator

  subroutine omp_set_default_allocator(allocator)
    integer(omp_allocator_handle_kind), intent(in) :: allocator
    type(settings), pointer :: set
    set => setting()
    set%allocator = allocator
  end subroutine omp_set_default_allocator

  integer(omp_allocator_handle_kind) function omp_get_default_allocator()
    type(settings), pointer :: set
    set => setting()
    omp_get_default_allocator = set%allocator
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
    if (is_there(device_num)) omp_target_alloc = allocated_memory(16_int64, size, omp_default_mem_alloc, .false.)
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
    content = transfer(val, 0_int8)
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

  ! ------ Affinity: threads are not bound to processors

  subroutine omp_set_affinity_format(format)
    character(len=*), intent(in) :: format
    affinity_format = format
  end subroutine omp_set_affinity_format

  integer function omp_get_affinity_format(buffer)
    character(len=*), intent(out) :: buffer
    if (.not. allocated(affinity_format)) call read_affinity_format()
    buffer = affinity_format
    omp_get_affinity_format = len(affinity_format)
  end function omp_get_affinity_format

  subroutine read_affinity_format()
    integer :: length, status
    call get_environment_variable('OMP_AFFINITY_FORMAT', length=length, status=status)
    if (status /= 0) then
      affinity_format = 'level %L thread %i affinity %A'
      return
    end if
    allocate (character(len=length) :: affinity_format)
    call get_environment_variable('OMP_AFFINITY_FORMAT', affinity_format)
  end subroutine read_affinity_format

  subroutine omp_display_affinity(format)
    character(len=*), intent(in) :: format
    character(len=:), allocatable :: text
    text = affinity_text(format)
    call fortrt_lock_library()
    call end_text(text)
    call fortrt_unlock_library()
  end subroutine omp_display_affinity

  integer function omp_capture_affinity(buffer, format)
    character(len=*), intent(out) :: buffer
    character(len=*), intent(in) :: format
    character(len=:), allocatable :: text
    text = affinity_text(format)
    buffer = text
    omp_capture_affinity = len(text)
  end function omp_capture_affinity

  !> %0.5L and %0.5{nesting_level}: at least 5 characters, with zeros, at the right. Without the point they stand at the left
  function affinity_text(given) result(text)
    character(len=*), intent(in) :: given
    character(len=:), allocatable :: text, format, name
    integer :: i, width, last
    logical :: has_zeros, is_right
    if (.not. allocated(affinity_format)) call read_affinity_format()
    format = given
    if (len(given) == 0) format = affinity_format
    text = ''
    i = 1
    do while (i <= len(format))
      if (format(i:i) /= '%' .or. i == len(format)) then
        text = text//format(i:i)
        i = i + 1
        cycle
      end if
      i = i + 1
      if (format(i:i) == '%') then
        text = text//'%'
        i = i + 1
        cycle
      end if
      has_zeros = format(i:i) == '0'
      if (has_zeros) i = i + 1
      is_right = .false.
      if (i <= len(format)) is_right = format(i:i) == '.'
      if (is_right) i = i + 1
      width = 0
      do while (i <= len(format))
        if (format(i:i) < '0' .or. format(i:i) > '9') exit
        width = min(10*width + iachar(format(i:i)) - 48, 10000)
        i = i + 1
      end do
      if (i > len(format)) return
      name = format(i:i)
      if (name == '{') then
        last = index(format(i:), '}')
        if (last == 0) return
        name = format(i + 1:i + last - 2)
        i = i + last - 1
      end if
      i = i + 1
      call add_field(text, name, width, has_zeros, is_right)
    end do
  end function affinity_text

  subroutine add_field(text, name, width, has_zeros, is_right)
    character(len=:), allocatable, intent(inout) :: text
    character(len=*), intent(in) :: name
    integer, intent(in) :: width
    logical, intent(in) :: has_zeros, is_right
    character(len=:), allocatable :: value
    integer(int64) :: number
    integer :: rest, sign
    logical :: is_number
    is_number = .true.
    select case (name)
    case ('t', 'team_num')
      value = decimal_text(omp_get_team_num())
    case ('T', 'num_teams')
      value = decimal_text(omp_get_num_teams())
    case ('L', 'nesting_level')
      value = decimal_text(omp_get_level())
    case ('n', 'thread_num')
      value = decimal_text(omp_get_thread_num())
    case ('N', 'num_threads')
      value = decimal_text(omp_get_num_threads())
    case ('a', 'ancestor_tnum')
      value = decimal_text(omp_get_ancestor_thread_num_4(omp_get_level() - 1))
    case ('H', 'host')
      value = host_text()
      is_number = .false.
    case ('P', 'process_id')
      call call_system(39_int64, 0_int64, 0_int64, 0_int64, number)
      value = decimal_text(int(number))
    case ('i', 'native_thread_id')
      call call_system(186_int64, 0_int64, 0_int64, 0_int64, number)
      value = '0x'//hexadecimal_text(number)
    case ('A', 'thread_affinity')
      value = processor_list()
      is_number = .false.
    case default
      value = 'undefined'
      is_number = .false.
    end select
    rest = max(width - len(value), 0)
    if (has_zeros .and. is_right .and. is_number) then
      sign = 0
      if (value(1:1) == '-') sign = 1
      if (value(1:min(len(value), 2)) == '0x') sign = 2
      text = text//value(1:sign)//repeat('0', rest)//value(sign + 1:)
    else if (is_right) then
      text = text//repeat(' ', rest)//value
    else
      text = text//value//repeat(' ', rest)
    end if
  end subroutine add_field

  function decimal_text(number) result(text)
    integer, intent(in) :: number
    character(len=:), allocatable :: text
    character(len=12) :: digits
    write (digits, '(i0)') number
    text = trim(digits)
  end function decimal_text

  function hexadecimal_text(number) result(text)
    integer(int64), intent(in) :: number
    character(len=:), allocatable :: text
    character(len=16) :: digits
    write (digits, '(z0)') number
    text = trim(digits)
  end function hexadecimal_text

  function host_text() result(text)
    character(len=:), allocatable :: text
    character(len=390), target :: names              ! system, host and others, each with 65 characters
    integer(int64) :: status
    integer :: length
    names = ' '
    call call_system(63_int64, transfer(c_loc(names), 0_int64), 0_int64, 0_int64, status)
    text = 'node'
    if (status /= 0) return
    length = index(names(66:130), achar(0)) - 1
    if (length > 0) text = names(66:65 + length)
  end function host_text

  function processor_list() result(text)             ! 0-3,8: those on which the system lets the thread run
    character(len=:), allocatable :: text
    integer(int64), target :: bits(16)
    integer(int64) :: status
    integer :: i, first
    logical :: is_set
    bits = 0
    call call_system(204_int64, 0_int64, 128_int64, transfer(c_loc(bits), 0_int64), status)
    text = ''
    first = -1
    do i = 0, 1024
      is_set = .false.
      if (i < 1024) is_set = btest(bits(i/64 + 1), mod(i, 64))
      if (is_set .and. first < 0) first = i
      if (is_set .or. first < 0) cycle
      if (len(text) > 0) text = text//','
      text = text//decimal_text(first)
      if (i - 1 > first) text = text//'-'//decimal_text(i - 1)
      first = -1
    end do
  end function processor_list

  subroutine omp_display_env_4(verbose)
    logical(4), intent(in) :: verbose
    character(len=5) :: answer
    type(settings), pointer :: set
    set => setting()
    call end_text('')
    call end_text('OPENMP DISPLAY ENVIRONMENT BEGIN')
    call end_text('  _OPENMP = '''//decimal_text(openmp_version)//'''')
    answer = merge('TRUE ', 'FALSE', set%dynamic)
    call end_text('  [host] OMP_DYNAMIC = '''//trim(answer)//'''')
    call end_text('  [host] OMP_NUM_THREADS = '''//decimal_text(omp_get_max_threads())//'''')
    call end_text('  [host] OMP_THREAD_LIMIT = '''//decimal_text(omp_get_thread_limit())//'''')
    call end_text('  [host] OMP_MAX_ACTIVE_LEVELS = '''//decimal_text(omp_get_max_active_levels())//'''')
    call end_text('  [host] OMP_NUM_TEAMS = '''//decimal_text(omp_get_max_teams())//'''')
    if (verbose) call end_text('  [host] OMP_PROC_BIND = ''FALSE''')
    call end_text('OPENMP DISPLAY ENVIRONMENT END')
  end subroutine omp_display_env_4

  subroutine omp_display_env_8(verbose)
    logical(8), intent(in) :: verbose
    call omp_display_env_4(logical(verbose, 4))
  end subroutine omp_display_env_8

  integer function omp_get_max_task_priority()
    omp_get_max_task_priority = 0
  end function omp_get_max_task_priority

  ! ------ The name of a device. The only one is that of the program

  function omp_get_uid_from_device_4(device_num) result(uid)
    integer(int32), intent(in) :: device_num
    character(len=:), pointer :: uid
    integer :: number
    uid => null()
    number = device_num
    if (number == omp_default_device) number = device
    if (number == omp_initial_device .or. number == 0) uid => host_device
  end function omp_get_uid_from_device_4

  function omp_get_uid_from_device_8(device_num) result(uid)
    integer(int64), intent(in) :: device_num
    character(len=:), pointer :: uid
    uid => omp_get_uid_from_device_4(int(device_num, int32))
  end function omp_get_uid_from_device_8

  integer(c_int) function omp_get_device_from_uid(uid)
    character(len=*), intent(in) :: uid
    omp_get_device_from_uid = omp_invalid_device
    if (uid == host_device .and. len(uid) == len(host_device)) omp_get_device_from_uid = omp_initial_device
  end function omp_get_device_from_uid

  ! ------ Objects for other systems: there are none, so every one is omp_interop_none

  integer(c_int) function omp_get_num_interop_properties(interop)
    integer(omp_interop_kind), value :: interop
    omp_get_num_interop_properties = int(0*interop)
  end function omp_get_num_interop_properties

  function interop_status(property_id) result(status)
    integer(omp_interop_property_kind), intent(in) :: property_id
    integer(omp_interop_rc_kind) :: status
    status = omp_irc_empty
    if (property_id < omp_ipr_first .or. property_id >= 0) status = omp_irc_out_of_range
  end function interop_status

  integer(c_intptr_t) function omp_get_interop_int(interop, property_id, ret_code)
    integer(omp_interop_kind), value :: interop
    integer(omp_interop_property_kind), value :: property_id
    integer(omp_interop_rc_kind), intent(out), optional :: ret_code
    omp_get_interop_int = 0*interop
    if (present(ret_code)) ret_code = interop_status(property_id)
  end function omp_get_interop_int

  type(c_ptr) function omp_get_interop_ptr(interop, property_id, ret_code)
    integer(omp_interop_kind), value :: interop
    integer(omp_interop_property_kind), value :: property_id
    integer(omp_interop_rc_kind), intent(out), optional :: ret_code
    omp_get_interop_ptr = c_null_ptr
    if (interop < 0) return
    if (present(ret_code)) ret_code = interop_status(property_id)
  end function omp_get_interop_ptr

  function omp_get_interop_str(interop, property_id, ret_code) result(text)
    integer(omp_interop_kind), value :: interop
    integer(omp_interop_property_kind), value :: property_id
    integer(omp_interop_rc_kind), intent(out), optional :: ret_code
    character(len=:), pointer :: text
    text => null()
    if (interop < 0) return
    if (present(ret_code)) ret_code = interop_status(property_id)
  end function omp_get_interop_str

  function omp_get_interop_name(interop, property_id) result(text)
    integer(omp_interop_kind), value :: interop
    integer(omp_interop_property_kind), value :: property_id
    character(len=:), pointer :: text
    text => null()
    if (interop < 0 .or. property_id < omp_ipr_first .or. property_id >= 0) return
    text => property_names(property_id)(1:len_trim(property_names(property_id)))
  end function omp_get_interop_name

  function omp_get_interop_type_desc(interop, property_id) result(text)
    integer(omp_interop_kind), value :: interop
    integer(omp_interop_property_kind), value :: property_id
    character(len=:), pointer :: text
    text => null()
    if (interop < 0 .or. property_id < omp_ipr_first) return
  end function omp_get_interop_type_desc

  function omp_get_interop_rc_desc(interop, ret_code) result(text)
    integer(omp_interop_kind), value :: interop
    integer(omp_interop_rc_kind), value :: ret_code
    character(len=:), pointer :: text
    character(len=61), target, save :: words(-5:1) = [ &
      'property type is string                                      ', &
      'property type is pointer                                     ', &
      'property type is integer                                     ', &
      'property ID is out of range                                  ', &
      'provided interoperability object is equal to omp_interop_none', &
      'successful                                                   ', &
      'no meaningful value available                                ']
    text => null()
    if (interop < 0 .or. ret_code < omp_irc_type_str .or. ret_code > omp_irc_no_value) return
    text => words(ret_code)(1:len_trim(words(ret_code)))
  end function omp_get_interop_rc_desc

end module fortrt_omp_lib
