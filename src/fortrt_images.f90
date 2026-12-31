!> Images: a program has one. So another image is never asked for and nothing has to wait.
module fortrt_images
  use, intrinsic :: iso_fortran_env, only: int64
  use, intrinsic :: iso_c_binding, only: c_loc
  use fortrt_boxes, only: fortrt_box, fortrt_copy_memory
  implicit none
  private
  public :: num_images_any, image_status_any, team_number_any
  public :: fortrt_form_team, fortrt_change_team, fortrt_end_team, fortrt_get_team, fortrt_team_status, fortrt_number_status
  public :: event_query_any
  public :: atomic_define_i8, atomic_define_l, atomic_ref_i8, atomic_ref_l, atomic_cas_i8, atomic_cas_l
  public :: atomic_add_any, atomic_and_any, atomic_or_any, atomic_xor_any
  public :: atomic_fetch_add_any, atomic_fetch_and_any, atomic_fetch_or_any, atomic_fetch_xor_any

  type :: event_record
    integer(int64) :: posts
  end type event_record

  ! A value of the type team_type is the place of the team in these tables. 0: the initial team
  integer(int64), allocatable :: numbers(:), parents(:)
  integer(int64) :: teams = 0, current = 0
  integer(int64), parameter :: stopped_image = 6000  ! as in iso_fortran_env

contains

  integer(int64) function fortrt_form_team(number) result(team)
    integer(int64), intent(in), value :: number
    integer(int64), allocatable :: more(:)
    if (.not. allocated(numbers)) allocate (numbers(16), parents(16))
    if (teams == size(numbers)) then
      allocate (more(2*teams))
      more(:teams) = numbers
      call move_alloc(more, numbers)
      allocate (more(2*teams))
      more(:teams) = parents
      call move_alloc(more, parents)
    end if
    teams = teams + 1
    numbers(teams) = number
    parents(teams) = current
    team = teams
  end function fortrt_form_team

  subroutine fortrt_change_team(team)
    integer(int64), intent(in), value :: team
    current = team
  end subroutine fortrt_change_team

  subroutine fortrt_end_team()
    if (current > 0) current = parents(current)
  end subroutine fortrt_end_team

  integer(int64) function fortrt_get_team(level) result(team)      ! as in iso_fortran_env, -1: the present one, -2: its parent
    integer(int64), intent(in), value :: level
    team = current
    if (level == -2 .and. current > 0) team = parents(current)
    if (level == -3) team = 0
  end function fortrt_get_team

  !> Status of a[i, team=t]: 0 if t is the current team or one it comes from, otherwise 1
  integer(int64) function fortrt_team_status(team) result(status)
    integer(int64), intent(in), value :: team
    integer(int64) :: at
    at = current
    do while (at /= team .and. at > 0)
      at = parents(at)
    end do
    status = merge(0, 1, at == team)
  end function fortrt_team_status

  !> Status of a[i, team_number=n]: 0 if a team formed together with the current one has the number, or for -1, the initial team
  integer(int64) function fortrt_number_status(number) result(status)
    integer(int64), intent(in), value :: number
    integer(int64) :: i
    status = 0
    if (number == -1) return
    if (current > 0) then
      do i = 1, teams
        if (numbers(i) == number .and. parents(i) == parents(current)) return
      end do
    end if
    status = 1
  end function fortrt_number_status

  subroutine clear(stat)
    integer(int64), intent(out), optional :: stat
    if (present(stat)) stat = 0
  end subroutine clear

  function num_images_any(team) result(count)
    type(fortrt_box), intent(in), optional :: team
    integer(int64) :: count
    count = 1
  end function num_images_any

  function team_number_any(team) result(number)
    type(fortrt_box), intent(in), optional :: team
    integer(int64) :: number
    integer(int64), target :: place
    place = current
    if (present(team)) call fortrt_copy_memory(transfer(c_loc(place), 0_int64), team%address, 8_int64)
    number = -1
    if (place > 0) number = numbers(place)
  end function team_number_any

  elemental function image_status_any(image) result(status)
    integer(int64), intent(in) :: image
    integer(int64) :: status
    status = 0
    if (image /= 1) status = stopped_image           ! there is no such image
  end function image_status_any

  subroutine event_query_any(event, count, stat)     ! the event is the number of its posts
    type(event_record), intent(in) :: event
    integer(int64), intent(out) :: count
    integer(int64), intent(out), optional :: stat
    count = event%posts
    call clear(stat)
  end subroutine event_query_any

  subroutine atomic_define_i8(atom, value, stat)
    integer(int64), intent(out) :: atom
    integer(int64), intent(in) :: value
    integer(int64), intent(out), optional :: stat
    atom = value
    call clear(stat)
  end subroutine atomic_define_i8

  subroutine atomic_define_l(atom, value, stat)
    logical, intent(out) :: atom
    logical, intent(in) :: value
    integer(int64), intent(out), optional :: stat
    atom = value
    call clear(stat)
  end subroutine atomic_define_l

  subroutine atomic_ref_i8(value, atom, stat)
    integer(int64), intent(out) :: value
    integer(int64), intent(in) :: atom
    integer(int64), intent(out), optional :: stat
    value = atom
    call clear(stat)
  end subroutine atomic_ref_i8

  subroutine atomic_ref_l(value, atom, stat)
    logical, intent(out) :: value
    logical, intent(in) :: atom
    integer(int64), intent(out), optional :: stat
    value = atom
    call clear(stat)
  end subroutine atomic_ref_l

  subroutine atomic_cas_i8(atom, old, compare, new, stat)
    integer(int64), intent(inout) :: atom
    integer(int64), intent(out) :: old
    integer(int64), intent(in) :: compare, new
    integer(int64), intent(out), optional :: stat
    old = atom
    if (old == compare) atom = new
    call clear(stat)
  end subroutine atomic_cas_i8

  subroutine atomic_cas_l(atom, old, compare, new, stat)
    logical, intent(inout) :: atom
    logical, intent(out) :: old
    logical, intent(in) :: compare, new
    integer(int64), intent(out), optional :: stat
    old = atom
    if (old .eqv. compare) atom = new
    call clear(stat)
  end subroutine atomic_cas_l

  subroutine atomic_add_any(atom, value, stat)
    integer(int64), intent(inout) :: atom
    integer(int64), intent(in) :: value
    integer(int64), intent(out), optional :: stat
    atom = atom + value
    call clear(stat)
  end subroutine atomic_add_any

  subroutine atomic_and_any(atom, value, stat)
    integer(int64), intent(inout) :: atom
    integer(int64), intent(in) :: value
    integer(int64), intent(out), optional :: stat
    atom = iand(atom, value)
    call clear(stat)
  end subroutine atomic_and_any

  subroutine atomic_or_any(atom, value, stat)
    integer(int64), intent(inout) :: atom
    integer(int64), intent(in) :: value
    integer(int64), intent(out), optional :: stat
    atom = ior(atom, value)
    call clear(stat)
  end subroutine atomic_or_any

  subroutine atomic_xor_any(atom, value, stat)
    integer(int64), intent(inout) :: atom
    integer(int64), intent(in) :: value
    integer(int64), intent(out), optional :: stat
    atom = ieor(atom, value)
    call clear(stat)
  end subroutine atomic_xor_any

  subroutine atomic_fetch_add_any(atom, value, old, stat)
    integer(int64), intent(inout) :: atom
    integer(int64), intent(in) :: value
    integer(int64), intent(out) :: old
    integer(int64), intent(out), optional :: stat
    old = atom
    call atomic_add_any(atom, value, stat)
  end subroutine atomic_fetch_add_any

  subroutine atomic_fetch_and_any(atom, value, old, stat)
    integer(int64), intent(inout) :: atom
    integer(int64), intent(in) :: value
    integer(int64), intent(out) :: old
    integer(int64), intent(out), optional :: stat
    old = atom
    call atomic_and_any(atom, value, stat)
  end subroutine atomic_fetch_and_any

  subroutine atomic_fetch_or_any(atom, value, old, stat)
    integer(int64), intent(inout) :: atom
    integer(int64), intent(in) :: value
    integer(int64), intent(out) :: old
    integer(int64), intent(out), optional :: stat
    old = atom
    call atomic_or_any(atom, value, stat)
  end subroutine atomic_fetch_or_any

  subroutine atomic_fetch_xor_any(atom, value, old, stat)
    integer(int64), intent(inout) :: atom
    integer(int64), intent(in) :: value
    integer(int64), intent(out) :: old
    integer(int64), intent(out), optional :: stat
    old = atom
    call atomic_xor_any(atom, value, stat)
  end subroutine atomic_fetch_xor_any

end module fortrt_images
