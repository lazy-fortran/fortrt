!> Memory for values that live until a statement ends. The compiler marks the place
!> in front of the statement and releases everything behind it at its end.
module fortrt_temporaries
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  private
  public :: mark, take, release, end_later, count_ends, object_to_end, procedure_to_end, drop_ends

  interface
    subroutine fortrt_take_memory(bytes, address)
      import :: int64
      integer(int64), intent(in) :: bytes
      integer(int64), intent(out) :: address
    end subroutine fortrt_take_memory
    subroutine fortrt_give_memory(bytes, address)
      import :: int64
      integer(int64), intent(in) :: bytes, address
    end subroutine fortrt_give_memory
  end interface

  ! Each piece has at least twice the size of the one before
  integer, parameter :: piece_limit = 60
  integer(int64), parameter :: first_size = 65536
  integer(int64) :: start(piece_limit), size_of(piece_limit)
  integer(int64) :: top = 0                          ! the first free byte
  integer :: pieces = 0

  ! Values with a final procedure that end with the statement: the addresses of the object and of the procedure
  integer(int64), allocatable :: object(:), procedure_for(:)
  integer(int64) :: ends = 0

contains

  function mark() result(place)
    integer(int64) :: place
    place = top
  end function mark

  !> The address of new memory at a multiple of 16
  function take(bytes) result(address)
    integer(int64), intent(in) :: bytes
    integer(int64) :: address, needed
    needed = iand(max(bytes, 1_int64) + 15, not(15_int64))
    if (pieces == 0) then
      call add_piece(needed)
    else if (top + needed > start(pieces) + size_of(pieces)) then
      call add_piece(needed)
    end if
    address = top
    top = top + needed
  end function take

  subroutine add_piece(needed)
    integer(int64), intent(in) :: needed
    integer(int64) :: bytes
    bytes = first_size
    if (pieces > 0) bytes = 2*size_of(pieces)
    bytes = max(bytes, needed)
    pieces = pieces + 1
    size_of(pieces) = bytes
    call fortrt_take_memory(bytes, start(pieces))
    top = start(pieces)
  end subroutine add_piece

  !> Everything that was taken since mark gave this place
  subroutine release(place)
    integer(int64), intent(in) :: place
    do while (pieces > 1)
      if (place >= start(pieces) .and. place <= start(pieces) + size_of(pieces)) exit
      call fortrt_give_memory(size_of(pieces), start(pieces))
      pieces = pieces - 1
    end do
    top = place
    if (pieces == 1 .and. place == 0) top = start(1)
  end subroutine release

  subroutine end_later(address, procedure_address)
    integer(int64), value :: address, procedure_address
    integer(int64), allocatable :: more(:)
    integer(int64) :: places
    places = 0
    if (allocated(object)) places = size(object, kind=int64)
    if (ends == places) then
      places = max(2*places, 16_int64)
      allocate (more(places))
      if (ends > 0) more(1:ends) = object(1:ends)
      call move_alloc(more, object)
      allocate (more(places))
      if (ends > 0) more(1:ends) = procedure_for(1:ends)
      call move_alloc(more, procedure_for)
    end if
    ends = ends + 1
    object(ends) = address
    procedure_for(ends) = procedure_address
  end subroutine end_later

  function count_ends() result(count)
    integer(int64) :: count
    count = ends
  end function count_ends

  function object_to_end(number) result(address)
    integer(int64), value :: number
    integer(int64) :: address
    address = object(number)
  end function object_to_end

  function procedure_to_end(number) result(address)
    integer(int64), value :: number
    integer(int64) :: address
    address = procedure_for(number)
  end function procedure_to_end

  !> All but the first ones
  subroutine drop_ends(count)
    integer(int64), value :: count
    ends = count
  end subroutine drop_ends

end module fortrt_temporaries
