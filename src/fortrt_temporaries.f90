!> Memory for values that live until a statement ends. The compiler marks the place
!> in front of the statement and releases everything behind it at its end.
module fortrt_temporaries
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  private
  public :: mark, take, release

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

end module fortrt_temporaries
