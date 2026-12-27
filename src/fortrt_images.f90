!> Images: a program has one. So another image is never asked for and nothing has to wait.
module fortrt_images
  use, intrinsic :: iso_fortran_env, only: int64
  use fortrt_boxes, only: fortrt_box
  implicit none
  private
  public :: num_images_any, image_status_any, team_number_any
  public :: event_query_any
  public :: atomic_define_i8, atomic_define_l, atomic_ref_i8, atomic_ref_l, atomic_cas_i8, atomic_cas_l
  public :: atomic_add_any, atomic_and_any, atomic_or_any, atomic_xor_any
  public :: atomic_fetch_add_any, atomic_fetch_and_any, atomic_fetch_or_any, atomic_fetch_xor_any

  type :: event_record
    integer(int64) :: posts
  end type event_record

contains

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
    number = -1
  end function team_number_any

  elemental function image_status_any(image) result(status)
    integer(int64), intent(in) :: image
    integer(int64) :: status
    status = 0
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
