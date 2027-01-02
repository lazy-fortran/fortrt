!> Memory for values that live until a statement ends. The compiler marks the place
!> in front of the statement and releases everything behind it at its end.
!> Each thread has its own.
module fortrt_temporaries
  use, intrinsic :: iso_c_binding, only: c_ptr, c_char, c_null_ptr, c_f_pointer
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  private
  public :: mark, take, release, end_later, count_ends, object_to_end, procedure_to_end, drop_ends, give_back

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
    subroutine fortrt_thread_memory(address)         ! 768 bytes that begin with zeros
      import :: c_ptr
      type(c_ptr), intent(out) :: address
    end subroutine fortrt_thread_memory
  end interface

  ! Each piece has at least twice the size of the one before
  integer, parameter :: piece_limit = 24
  integer(int64), parameter :: first_size = 16384    ! malloc of macOS needs much longer from 32768 on
  integer(int64), parameter :: largest_spare = 1048576         ! a statement in a loop takes as much each time
  type :: thread_record
    integer(int64) :: is_ended = 0                   ! not 0: start(1) and spare can be kept until the thread ends
    integer(int64) :: top = 0                        ! the first free byte
    integer(int64) :: first = 0, last = 0            ! byte of the present piece, and the one behind it
    integer(int64) :: start(piece_limit) = 0, size_of(piece_limit) = 0
    integer(int64) :: pieces = 0
    integer(int64) :: spare = 0, spare_size = 0      ! a piece that was given back
    ! Values with a final procedure that end with the statement: the addresses of the object and of the procedure
    integer(int64), allocatable :: object(:), procedure_for(:)
    integer(int64) :: ends = 0
  end type thread_record

contains

  ! A function would give a temporary value, and those need this procedure
  subroutine find_thread(t)
    type(thread_record), pointer, intent(out) :: t
    type(c_ptr) :: address
    call fortrt_thread_memory(address)
    call c_f_pointer(address, t)
  end subroutine find_thread

  ! mark, take and release stand in place of their calls, so they only look whether the present piece will do, and call nothing else

  function mark() result(place)
    integer(int64) :: place
    type(thread_record), pointer :: t
    type(c_ptr) :: record
    call fortrt_thread_memory(record)
    call c_f_pointer(record, t)
    place = t%top
  end function mark

  !> The address of new memory at a multiple of 16
  function take(bytes) result(address)
    integer(int64), intent(in) :: bytes
    integer(int64) :: address, top
    type(thread_record), pointer :: t
    type(c_ptr) :: record
    call fortrt_thread_memory(record)
    call c_f_pointer(record, t)
    address = t%top
    top = address + iand(max(bytes, 1_int64) + 15, not(15_int64))
    if (top <= t%last) then
      t%top = top
    else
      address = take_piece(bytes)
    end if
  end function take

  function take_piece(bytes) result(address)
    integer(int64), intent(in) :: bytes
    integer(int64) :: address, needed, k
    type(thread_record), pointer :: t
    call find_thread(t)
    needed = iand(max(bytes, 1_int64) + 15, not(15_int64))
    k = t%pieces + 1
    if (t%spare_size >= needed) then
      address = t%spare
      t%size_of(k) = t%spare_size
      t%spare_size = 0
    else
      t%size_of(k) = first_size
      if (k > 1) t%size_of(k) = 2*t%size_of(k - 1)
      t%size_of(k) = max(t%size_of(k), needed)
      call fortrt_take_memory(t%size_of(k), address)
    end if
    t%start(k) = address
    call use_piece(t, k)
    t%top = address + needed
  end function take_piece

  subroutine use_piece(t, k)                         ! 0: none
    type(thread_record), intent(inout) :: t
    integer(int64), intent(in) :: k
    t%pieces = k
    t%first = 0
    t%last = 0
    if (k == 0) return
    t%first = t%start(k)
    t%last = t%first + t%size_of(k)
  end subroutine use_piece

  !> Everything that was taken since mark gave this place
  subroutine release(place)
    integer(int64), intent(in) :: place
    type(thread_record), pointer :: t
    type(c_ptr) :: record
    call fortrt_thread_memory(record)
    call c_f_pointer(record, t)
    if (place >= t%first .and. place <= t%last) then
      t%top = place
    else
      call release_pieces(place)
    end if
  end subroutine release

  subroutine release_pieces(place)
    integer(int64), intent(in) :: place
    integer(int64) :: k
    type(thread_record), pointer :: t
    call find_thread(t)
    t%top = place
    do while (t%pieces > 0)
      if (place >= t%first .and. place <= t%last) exit
      k = t%pieces
      if (k == 1 .and. t%is_ended /= 0 .and. t%size_of(1) == first_size) then
        t%top = t%first                              ! place comes from the time before it
        return
      end if
      if (t%is_ended /= 0 .and. t%size_of(k) > t%spare_size .and. t%size_of(k) <= largest_spare) then
        if (t%spare_size > 0) call fortrt_give_memory(t%spare_size, t%spare)
        t%spare = t%start(k)
        t%spare_size = t%size_of(k)
      else
        call fortrt_give_memory(t%size_of(k), t%start(k))
      end if
      call use_piece(t, k - 1)
    end do
  end subroutine release_pieces

  subroutine end_later(address, procedure_address)
    integer(int64), value :: address, procedure_address
    integer(int64), allocatable :: more(:)
    integer(int64) :: places
    type(thread_record), pointer :: t
    call find_thread(t)
    places = 0
    if (allocated(t%object)) places = size(t%object, kind=int64)
    if (t%ends == places) then
      places = max(2*places, 16_int64)
      allocate (more(places))
      if (t%ends > 0) more(1:t%ends) = t%object(1:t%ends)
      call move_alloc(more, t%object)
      allocate (more(places))
      if (t%ends > 0) more(1:t%ends) = t%procedure_for(1:t%ends)
      call move_alloc(more, t%procedure_for)
    end if
    t%ends = t%ends + 1
    t%object(t%ends) = address
    t%procedure_for(t%ends) = procedure_address
  end subroutine end_later

  function count_ends() result(count)
    integer(int64) :: count
    type(thread_record), pointer :: t
    call find_thread(t)
    count = t%ends
  end function count_ends

  function object_to_end(number) result(address)
    integer(int64), value :: number
    integer(int64) :: address
    type(thread_record), pointer :: t
    call find_thread(t)
    address = t%object(number)
  end function object_to_end

  function procedure_to_end(number) result(address)
    integer(int64), value :: number
    integer(int64) :: address
    type(thread_record), pointer :: t
    call find_thread(t)
    address = t%procedure_for(number)
  end function procedure_to_end

  !> A section whose elements belong to several objects was changed in a copy.
  !> list: the number of elements, their bytes, the address of the copy, those of the elements
  subroutine give_back(list)
    integer(int64), intent(in) :: list(*)
    character(len=1, kind=c_char), pointer :: from(:), to(:)
    integer(int64) :: i, first
    call c_f_pointer(transfer(list(3), c_null_ptr), from, [list(1)*list(2)])
    do i = 1, list(1)
      call c_f_pointer(transfer(list(3 + i), c_null_ptr), to, [list(2)])
      first = (i - 1)*list(2)
      to = from(first + 1:first + list(2))
    end do
  end subroutine give_back

  !> All but the first ones
  subroutine drop_ends(count)
    integer(int64), value :: count
    type(thread_record), pointer :: t
    call find_thread(t)
    t%ends = count
  end subroutine drop_ends

end module fortrt_temporaries
