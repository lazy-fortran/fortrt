!> The procedures of OpenMP for programs that declare them external and do not use the module omp_lib. Without these names the linker
!> takes them from the library of another compiler, which does not know the teams of fortrt_threads.
module fortrt_omp_external
  use, intrinsic :: iso_fortran_env, only: real64
  use, non_intrinsic :: fortrt_omp_lib
  implicit none
  private

contains

  integer function external_get_num_threads() bind(c, name='omp_get_num_threads_')
    external_get_num_threads = omp_get_num_threads()
  end function external_get_num_threads

  integer function external_get_max_threads() bind(c, name='omp_get_max_threads_')
    external_get_max_threads = omp_get_max_threads()
  end function external_get_max_threads

  integer function external_get_thread_num() bind(c, name='omp_get_thread_num_')
    external_get_thread_num = omp_get_thread_num()
  end function external_get_thread_num

  integer function external_get_num_procs() bind(c, name='omp_get_num_procs_')
    external_get_num_procs = omp_get_num_procs()
  end function external_get_num_procs

  integer function external_get_thread_limit() bind(c, name='omp_get_thread_limit_')
    external_get_thread_limit = omp_get_thread_limit()
  end function external_get_thread_limit

  subroutine external_set_num_threads(num_threads) bind(c, name='omp_set_num_threads_')
    integer, intent(in) :: num_threads
    call omp_set_num_threads(num_threads)
  end subroutine external_set_num_threads

  integer function number_of(value)                  ! a logical result has another kind than c_bool, which only GNU allows with bind(c)
    logical, intent(in) :: value
    number_of = 0
    if (value) number_of = 1
  end function number_of

  integer function external_in_parallel() bind(c, name='omp_in_parallel_')
    external_in_parallel = number_of(omp_in_parallel())
  end function external_in_parallel

  integer function external_in_final() bind(c, name='omp_in_final_')
    external_in_final = number_of(omp_in_final())
  end function external_in_final

  integer function external_in_explicit_task() bind(c, name='omp_in_explicit_task_')
    external_in_explicit_task = number_of(omp_in_explicit_task())
  end function external_in_explicit_task

  integer function external_get_dynamic() bind(c, name='omp_get_dynamic_')
    external_get_dynamic = number_of(omp_get_dynamic())
  end function external_get_dynamic

  integer function external_get_nested() bind(c, name='omp_get_nested_')
    external_get_nested = number_of(omp_get_nested())
  end function external_get_nested

  integer function external_get_cancellation() bind(c, name='omp_get_cancellation_')
    external_get_cancellation = number_of(omp_get_cancellation())
  end function external_get_cancellation

  integer function external_is_initial_device() bind(c, name='omp_is_initial_device_')
    external_is_initial_device = number_of(omp_is_initial_device())
  end function external_is_initial_device

  subroutine external_set_dynamic(dynamic_threads) bind(c, name='omp_set_dynamic_')
    logical, intent(in) :: dynamic_threads
    call omp_set_dynamic(dynamic_threads)
  end subroutine external_set_dynamic

  subroutine external_set_nested(nested) bind(c, name='omp_set_nested_')
    logical, intent(in) :: nested
    call omp_set_nested(nested)
  end subroutine external_set_nested

  integer function external_get_level() bind(c, name='omp_get_level_')
    external_get_level = omp_get_level()
  end function external_get_level

  integer function external_get_active_level() bind(c, name='omp_get_active_level_')
    external_get_active_level = omp_get_active_level()
  end function external_get_active_level

  integer function external_get_max_active_levels() bind(c, name='omp_get_max_active_levels_')
    external_get_max_active_levels = omp_get_max_active_levels()
  end function external_get_max_active_levels

  integer function external_get_supported_active_levels() bind(c, name='omp_get_supported_active_levels_')
    external_get_supported_active_levels = omp_get_supported_active_levels()
  end function external_get_supported_active_levels

  integer function external_get_proc_bind() bind(c, name='omp_get_proc_bind_')
    external_get_proc_bind = omp_get_proc_bind()
  end function external_get_proc_bind

  integer function external_get_num_places() bind(c, name='omp_get_num_places_')
    external_get_num_places = omp_get_num_places()
  end function external_get_num_places

  integer function external_get_place_num() bind(c, name='omp_get_place_num_')
    external_get_place_num = omp_get_place_num()
  end function external_get_place_num

  integer function external_get_partition_num_places() bind(c, name='omp_get_partition_num_places_')
    external_get_partition_num_places = omp_get_partition_num_places()
  end function external_get_partition_num_places

  integer function external_get_num_teams() bind(c, name='omp_get_num_teams_')
    external_get_num_teams = omp_get_num_teams()
  end function external_get_num_teams

  integer function external_get_team_num() bind(c, name='omp_get_team_num_')
    external_get_team_num = omp_get_team_num()
  end function external_get_team_num

  integer function external_get_max_teams() bind(c, name='omp_get_max_teams_')
    external_get_max_teams = omp_get_max_teams()
  end function external_get_max_teams

  integer function external_get_teams_thread_limit() bind(c, name='omp_get_teams_thread_limit_')
    external_get_teams_thread_limit = omp_get_teams_thread_limit()
  end function external_get_teams_thread_limit

  integer function external_get_num_devices() bind(c, name='omp_get_num_devices_')
    external_get_num_devices = omp_get_num_devices()
  end function external_get_num_devices

  integer function external_get_initial_device() bind(c, name='omp_get_initial_device_')
    external_get_initial_device = omp_get_initial_device()
  end function external_get_initial_device

  integer function external_get_device_num() bind(c, name='omp_get_device_num_')
    external_get_device_num = omp_get_device_num()
  end function external_get_device_num

  integer function external_get_default_device() bind(c, name='omp_get_default_device_')
    external_get_default_device = omp_get_default_device()
  end function external_get_default_device

  integer function external_get_max_task_priority() bind(c, name='omp_get_max_task_priority_')
    external_get_max_task_priority = omp_get_max_task_priority()
  end function external_get_max_task_priority

  integer function external_get_ancestor_thread_num(level) bind(c, name='omp_get_ancestor_thread_num_')
    integer, intent(in) :: level
    external_get_ancestor_thread_num = omp_get_ancestor_thread_num(level)
  end function external_get_ancestor_thread_num

  integer function external_get_team_size(level) bind(c, name='omp_get_team_size_')
    integer, intent(in) :: level
    external_get_team_size = omp_get_team_size(level)
  end function external_get_team_size

  integer function external_get_place_num_procs(place_num) bind(c, name='omp_get_place_num_procs_')
    integer, intent(in) :: place_num
    external_get_place_num_procs = omp_get_place_num_procs(place_num)
  end function external_get_place_num_procs

  subroutine external_set_max_active_levels(max_levels) bind(c, name='omp_set_max_active_levels_')
    integer, intent(in) :: max_levels
    call omp_set_max_active_levels(max_levels)
  end subroutine external_set_max_active_levels

  subroutine external_set_num_teams(num_teams) bind(c, name='omp_set_num_teams_')
    integer, intent(in) :: num_teams
    call omp_set_num_teams(num_teams)
  end subroutine external_set_num_teams

  subroutine external_set_teams_thread_limit(thread_limit) bind(c, name='omp_set_teams_thread_limit_')
    integer, intent(in) :: thread_limit
    call omp_set_teams_thread_limit(thread_limit)
  end subroutine external_set_teams_thread_limit

  subroutine external_set_default_device(device_num) bind(c, name='omp_set_default_device_')
    integer, intent(in) :: device_num
    call omp_set_default_device(device_num)
  end subroutine external_set_default_device

  subroutine external_set_schedule(kind, chunk_size) bind(c, name='omp_set_schedule_')
    integer, intent(in) :: kind, chunk_size
    call omp_set_schedule(kind, chunk_size)
  end subroutine external_set_schedule

  subroutine external_get_schedule(kind, chunk_size) bind(c, name='omp_get_schedule_')
    integer, intent(out) :: kind, chunk_size
    call omp_get_schedule(kind, chunk_size)
  end subroutine external_get_schedule

  subroutine external_init_lock(lock) bind(c, name='omp_init_lock_')
    integer(omp_lock_kind), intent(inout) :: lock
    call omp_init_lock(lock)
  end subroutine external_init_lock

  subroutine external_destroy_lock(lock) bind(c, name='omp_destroy_lock_')
    integer(omp_lock_kind), intent(inout) :: lock
    call omp_destroy_lock(lock)
  end subroutine external_destroy_lock

  subroutine external_set_lock(lock) bind(c, name='omp_set_lock_')
    integer(omp_lock_kind), intent(inout) :: lock
    call omp_set_lock(lock)
  end subroutine external_set_lock

  subroutine external_unset_lock(lock) bind(c, name='omp_unset_lock_')
    integer(omp_lock_kind), intent(inout) :: lock
    call omp_unset_lock(lock)
  end subroutine external_unset_lock

  integer function external_test_lock(lock) bind(c, name='omp_test_lock_')
    integer(omp_lock_kind), intent(inout) :: lock
    external_test_lock = number_of(omp_test_lock(lock))
  end function external_test_lock

  subroutine external_init_nest_lock(lock) bind(c, name='omp_init_nest_lock_')
    integer(omp_nest_lock_kind), intent(inout) :: lock
    call omp_init_nest_lock(lock)
  end subroutine external_init_nest_lock

  subroutine external_destroy_nest_lock(lock) bind(c, name='omp_destroy_nest_lock_')
    integer(omp_nest_lock_kind), intent(inout) :: lock
    call omp_destroy_nest_lock(lock)
  end subroutine external_destroy_nest_lock

  subroutine external_set_nest_lock(lock) bind(c, name='omp_set_nest_lock_')
    integer(omp_nest_lock_kind), intent(inout) :: lock
    call omp_set_nest_lock(lock)
  end subroutine external_set_nest_lock

  subroutine external_unset_nest_lock(lock) bind(c, name='omp_unset_nest_lock_')
    integer(omp_nest_lock_kind), intent(inout) :: lock
    call omp_unset_nest_lock(lock)
  end subroutine external_unset_nest_lock

  integer function external_test_nest_lock(lock) bind(c, name='omp_test_nest_lock_')
    integer(omp_nest_lock_kind), intent(inout) :: lock
    external_test_nest_lock = omp_test_nest_lock(lock)
  end function external_test_nest_lock

  real(real64) function external_get_wtime() bind(c, name='omp_get_wtime_')
    external_get_wtime = omp_get_wtime()
  end function external_get_wtime

  real(real64) function external_get_wtick() bind(c, name='omp_get_wtick_')
    external_get_wtick = omp_get_wtick()
  end function external_get_wtick

end module fortrt_omp_external
