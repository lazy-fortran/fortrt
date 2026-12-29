!> An array as internal unit: its box ends with its last dimension, and here the memory behind it cannot be read.
program test_internal_unit
  use, intrinsic :: iso_c_binding, only: c_ptr, c_int, c_size_t, c_long, c_null_ptr, c_loc, c_f_pointer
  use, intrinsic :: iso_fortran_env, only: int8, int64
  use fortrt_boxes, only: fortrt_box
  use fortrt_transfer, only: set_internal, state, now
  implicit none
  interface
    function mmap(address, length, protection, flags, file, offset) result(place) bind(c)
      import :: c_ptr, c_int, c_size_t, c_long
      type(c_ptr), value :: address
      integer(c_size_t), value :: length
      integer(c_int), value :: protection, flags, file
      integer(c_long), value :: offset
      type(c_ptr) :: place
    end function mmap
    function mprotect(address, length, protection) result(status) bind(c)
      import :: c_ptr, c_int, c_size_t
      type(c_ptr), value :: address
      integer(c_size_t), value :: length
      integer(c_int), value :: protection
      integer(c_int) :: status
    end function mprotect
  end interface
  integer(c_int), parameter :: readable = 3, unreadable = 0, private_memory = 34
  integer(c_size_t), parameter :: page = 65536, box_bytes = 24 + 2*24        ! two dimensions
  character(len=4), target :: units(2, 4)
  integer(int8), pointer :: bytes(:)
  type(fortrt_box), pointer :: box
  type(c_ptr) :: memory

  memory = mmap(c_null_ptr, 2*page, readable, private_memory, -1_c_int, 0_c_long)
  call c_f_pointer(memory, bytes, [2*page])
  if (mprotect(c_loc(bytes(page + 1)), page, unreadable) /= 0) error stop 'internal unit: no protected memory'
  call c_f_pointer(c_loc(bytes(page - box_bytes + 1)), box)
  box%address = transfer(c_loc(units), 0_int64)
  box%length = 4
  box%rank = 2_int8
  box%dimension(:, 1) = [1_int64, 2_int64, 4_int64]
  box%dimension(:, 2) = [1_int64, 4_int64, 8_int64]
  now = 1                                            ! as begin does
  call set_internal(box)
  if (state(now)%elements /= 8) error stop 'internal unit: wrong number of records'
  if (state(now)%box%rank /= 2 .or. any(state(now)%box%dimension(:, 2) /= [1_int64, 4_int64, 8_int64])) &
    error stop 'internal unit: wrong dimensions'
  print *, 'internal unit: ok'
end program test_internal_unit
