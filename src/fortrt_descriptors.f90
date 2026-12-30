!> The functions of ISO_Fortran_binding.h for C, as clause 18.5.5 of Fortran 2023 describes them. Kinds of types and status values
!> are those of the header of gcc. A program gets this file only if its C files call one of them.
module fortrt_descriptors
  use, intrinsic :: iso_c_binding, only: c_ptr, c_int, c_int8_t, c_int16_t, c_size_t, c_ptrdiff_t, c_null_ptr, c_associated, &
                                         c_f_pointer, c_loc
  implicit none
  private
  public :: address, allocate_memory, deallocate_memory, establish, is_contiguous_array, section, select_part, set_pointer

  integer, parameter :: rank_limit = 15
  type, bind(c) :: dimension_record
    integer(c_ptrdiff_t) :: lower, extent, stride    !! stride in bytes
  end type dimension_record
  type, bind(c) :: descriptor
    type(c_ptr) :: base
    integer(c_size_t) :: length                      !! bytes of an element
    integer(c_int) :: version
    integer(c_int8_t) :: rank, attribute
    integer(c_int16_t) :: type
    type(dimension_record) :: dim(rank_limit)        !! exists only up to rank
  end type descriptor

  integer, parameter :: attribute_pointer = 0, attribute_allocatable = 1, attribute_other = 2
  integer, parameter :: success = 0, base_is_null = 2, base_is_not_null = 3, wrong_length = 4, wrong_rank = 5, wrong_type = 6, &
                        wrong_attribute = 7, wrong_extent = 8, wrong_stride = 9, wrong_descriptor = 10, no_memory = 11, &
                        out_of_bounds = 12
  integer, parameter :: type_character = 5, type_struct = 6, type_function = 8, type_other = -1

contains

  !> The address that is this number of bytes behind another one
  function behind(base, bytes) result(place)
    type(c_ptr), intent(in) :: base
    integer(c_ptrdiff_t), intent(in) :: bytes
    type(c_ptr) :: place
    place = transfer(transfer(base, bytes) + bytes, place)
  end function behind

  function address(source, subscripts) result(place) bind(c, name='CFI_address')
    type(descriptor), intent(in) :: source
    integer(c_ptrdiff_t), intent(in) :: subscripts(*)
    type(c_ptr) :: place
    integer(c_ptrdiff_t) :: bytes
    integer :: k
    bytes = 0
    do k = 1, source%rank
      bytes = bytes + (subscripts(k) - source%dim(k)%lower)*source%dim(k)%stride
    end do
    place = behind(source%base, bytes)
  end function address

  function allocate_memory(target, lower, upper, length) result(status) bind(c, name='CFI_allocate')
    type(descriptor), intent(inout) :: target
    integer(c_ptrdiff_t), intent(in) :: lower(*), upper(*)
    integer(c_size_t), value :: length
    integer(c_int) :: status
    integer(c_int8_t), pointer :: memory(:)
    integer(c_size_t) :: bytes
    integer :: k, failure
    status = wrong_attribute
    if (target%attribute == attribute_other) return
    status = base_is_not_null
    if (c_associated(target%base)) return
    if (iand(int(target%type), 255) == type_character .and. target%type > 0) target%length = length
    bytes = target%length
    do k = 1, target%rank
      target%dim(k)%lower = lower(k)
      target%dim(k)%extent = max(upper(k) - lower(k) + 1, 0_c_ptrdiff_t)
      target%dim(k)%stride = bytes
      bytes = bytes*target%dim(k)%extent
    end do
    status = no_memory
    allocate (memory(max(bytes, 1_c_size_t)), stat=failure)
    if (failure /= 0) return
    target%base = c_loc(memory(1))
    status = success
  end function allocate_memory

  function deallocate_memory(target) result(status) bind(c, name='CFI_deallocate')
    type(descriptor), intent(inout) :: target
    integer(c_int) :: status
    integer(c_int8_t), pointer :: memory(:)
    integer(c_size_t) :: bytes
    integer :: k
    status = wrong_attribute
    if (target%attribute == attribute_other) return
    status = base_is_null
    if (.not. c_associated(target%base)) return
    bytes = target%length
    do k = 1, target%rank
      bytes = bytes*target%dim(k)%extent
    end do
    call c_f_pointer(target%base, memory, [max(bytes, 1_c_size_t)])
    deallocate (memory)
    target%base = c_null_ptr
    status = success
  end function deallocate_memory

  function establish(target, base, attribute, type, length, rank, extents) result(status) bind(c, name='CFI_establish')
    type(descriptor), intent(inout) :: target
    type(c_ptr), value :: base
    integer(c_int8_t), value :: attribute, rank
    integer(c_int16_t), value :: type
    integer(c_size_t), value :: length
    integer(c_ptrdiff_t), intent(in), optional :: extents(*)
    integer(c_int) :: status
    integer(c_size_t) :: bytes
    integer :: k
    status = wrong_rank
    if (rank < 0 .or. rank > rank_limit) return
    status = wrong_attribute
    if (attribute < attribute_pointer .or. attribute > attribute_other) return
    status = wrong_type
    if (type < type_other .or. type == 0 .or. iand(int(type), 255) > type_function .and. type /= type_other) return
    status = base_is_not_null
    if (attribute == attribute_allocatable .and. c_associated(base)) return
    bytes = bytes_of_type(int(type), length)
    status = wrong_length                            ! a text or a type of the program has at least one byte, if there is one
    if (bytes == 0 .and. (c_associated(base) .or. attribute == attribute_other)) return
    if (rank > 0 .and. c_associated(base)) then
      status = wrong_extent
      if (.not. present(extents)) return
      if (any(extents(1:rank - 1) < 0) .or. extents(rank) < -1) return
    end if
    target%base = base
    target%length = bytes
    target%version = 1
    target%rank = rank
    target%attribute = attribute
    target%type = type
    status = success
    if (.not. c_associated(base)) return
    do k = 1, rank
      target%dim(k)%lower = 0
      target%dim(k)%extent = extents(k)
      target%dim(k)%stride = bytes
      bytes = bytes*extents(k)
    end do
  end function establish

  !> The length counts only for texts and types of the program
  function bytes_of_type(type, length) result(bytes)
    integer, intent(in) :: type
    integer(c_size_t), intent(in) :: length
    integer(c_size_t) :: bytes
    integer :: class, kind
    bytes = length
    if (type == type_other) return
    class = iand(type, 255)
    kind = ishft(type, -8)
    select case (class)
    case (1:3)
      bytes = kind
    case (4)
      bytes = 2*kind
    case (type_character, type_struct)
      bytes = length
    case (type_struct + 1:type_function)
      bytes = 8
    end select
    if (kind == 10 .and. (class == 3 .or. class == 4)) bytes = 16*(class - 2)
  end function bytes_of_type

  function is_contiguous_array(source) result(answer) bind(c, name='CFI_is_contiguous')
    type(descriptor), intent(in) :: source
    integer(c_int) :: answer
    integer(c_ptrdiff_t) :: bytes
    integer :: k
    answer = 1
    if (source%rank == 0) return
    if (source%dim(source%rank)%extent == -1) return           ! of an array that ends with *
    bytes = source%length
    do k = 1, source%rank
      if (source%dim(k)%extent == 0) return
    end do
    do k = 1, source%rank
      if (source%dim(k)%extent > 1 .and. source%dim(k)%stride /= bytes) answer = 0
      bytes = bytes*source%dim(k)%extent
    end do
  end function is_contiguous_array

  function section(target, source, lower, upper, step) result(status) bind(c, name='CFI_section')
    type(descriptor), intent(inout) :: target
    type(descriptor), intent(in) :: source
    integer(c_ptrdiff_t), intent(in), optional :: lower(*), upper(*), step(*)
    integer(c_int) :: status
    type(dimension_record) :: dim(rank_limit)
    integer(c_ptrdiff_t) :: first, last, by, bytes
    integer :: k, rank
    status = base_is_null
    if (.not. c_associated(source%base)) return
    status = wrong_attribute
    if (target%attribute == attribute_allocatable) return
    status = wrong_rank
    if (source%rank < 1) return
    status = wrong_length
    if (target%length /= source%length) return
    status = wrong_type
    if (target%type /= source%type) return
    rank = 0
    bytes = 0
    do k = 1, source%rank
      first = source%dim(k)%lower
      if (present(lower)) first = lower(k)
      by = 1
      if (present(step)) by = step(k)
      if (present(upper)) then
        last = upper(k)
      else
        status = wrong_descriptor
        if (source%dim(k)%extent == -1) return
        last = source%dim(k)%lower + source%dim(k)%extent - 1
      end if
      status = out_of_bounds
      if (by == 0) then                              ! one place of this dimension
        status = wrong_extent
        if (first /= last) return
        status = out_of_bounds
        if (is_outside(source%dim(k), first)) return
      else
        rank = rank + 1
        dim(rank)%lower = 0
        dim(rank)%extent = max((last - first + by)/by, 0_c_ptrdiff_t)
        dim(rank)%stride = by*source%dim(k)%stride
        if (dim(rank)%extent > 0) then
          if (is_outside(source%dim(k), first)) return
          if (is_outside(source%dim(k), first + (dim(rank)%extent - 1)*by)) return
        end if
      end if
      bytes = bytes + (first - source%dim(k)%lower)*source%dim(k)%stride
    end do
    status = wrong_rank
    if (rank /= target%rank) return
    target%base = behind(source%base, bytes)
    target%dim(1:rank) = dim(1:rank)
    status = success
  end function section

  function is_outside(dim, place) result(answer)
    type(dimension_record), intent(in) :: dim
    integer(c_ptrdiff_t), intent(in) :: place
    logical :: answer
    answer = place < dim%lower
    if (dim%extent /= -1 .and. place >= dim%lower + dim%extent) answer = .true.
  end function is_outside

  function select_part(target, source, displacement, length) result(status) bind(c, name='CFI_select_part')
    type(descriptor), intent(inout) :: target
    type(descriptor), intent(in) :: source
    integer(c_size_t), value :: displacement, length
    integer(c_int) :: status
    integer(c_size_t) :: bytes
    integer :: k
    status = base_is_null
    if (.not. c_associated(source%base)) return
    status = wrong_attribute
    if (target%attribute == attribute_allocatable) return
    status = wrong_rank
    if (target%rank /= source%rank) return
    status = wrong_descriptor
    if (source%rank > 0) then
      if (source%dim(source%rank)%extent == -1) return
    end if
    bytes = bytes_of_type(int(target%type), length)
    status = out_of_bounds
    if (displacement < 0 .or. displacement + bytes > source%length) return
    target%base = behind(source%base, int(displacement, c_ptrdiff_t))
    target%length = bytes
    do k = 1, source%rank
      target%dim(k)%lower = 0
      target%dim(k)%extent = source%dim(k)%extent
      target%dim(k)%stride = source%dim(k)%stride
    end do
    status = success
  end function select_part

  function set_pointer(target, source, lower) result(status) bind(c, name='CFI_setpointer')
    type(descriptor), intent(inout) :: target
    type(descriptor), intent(in), optional :: source
    integer(c_ptrdiff_t), intent(in), optional :: lower(*)
    integer(c_int) :: status
    integer :: k
    status = wrong_attribute
    if (target%attribute /= attribute_pointer) return
    status = success
    if (.not. present(source)) then
      target%base = c_null_ptr
      return
    end if
    if (.not. c_associated(source%base)) then
      if (source%attribute == attribute_allocatable) status = base_is_null
      if (status == success) target%base = c_null_ptr
      return
    end if
    status = wrong_length
    if (target%length /= source%length) return
    status = wrong_rank
    if (target%rank /= source%rank) return
    status = wrong_type
    if (target%type /= source%type) return
    if (source%rank > 0) then
      status = wrong_descriptor
      if (source%dim(source%rank)%extent == -1) return            ! assumed size
    end if
    target%base = source%base
    do k = 1, source%rank
      target%dim(k) = source%dim(k)
      if (present(lower)) target%dim(k)%lower = lower(k)
    end do
    status = success
  end function set_pointer

end module fortrt_descriptors
