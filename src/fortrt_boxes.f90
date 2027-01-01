!> Arrays, allocatable variables and pointers of which only the box is known: the
!> descriptor of ISO_Fortran_binding.h.
module fortrt_boxes
  use, intrinsic :: iso_fortran_env, only: int8, int16, int32, int64, real64
  use, intrinsic :: iso_c_binding, only: c_loc, c_f_pointer, c_null_ptr
  use fortrt_temporaries, only: take
  use fortrt_stop, only: fail
  implicit none
  private
  public :: fortrt_box, lower, extent, stride
  public :: fortrt_copy_memory
  public :: gather, scatter, is_same, keep_text, refit, make, new_memory, make_result, &
            count_elements, reach, copy_elements, close_up, &
            narrow, element_of, new_array, address_of, copy_bytes, is_contiguous_any, bound, bounds, fortrt_take_memory, for_c, &
            rank_or_star, fortrt_give_memory, fill_elements, packed_closure

  type :: fortrt_box
    integer(int64) :: address                        !! 0: not allocated or associated
    integer(int64) :: length                         !! bytes of an element
    integer :: version
    integer(int8) :: rank
    integer(int8) :: attribute                       !! for C: 0 pointer, 1 allocatable, 2 other
    integer(int16) :: type                           !! for C
    integer(int64) :: dimension(3, 15)               !! exists only up to rank
  end type fortrt_box
  integer, parameter :: lower = 1, extent = 2, stride = 3
  real(real64), parameter :: most_bytes = 2.0_real64**47       !! of a process
  integer(int64) :: closures(0:1023) = 0             !! addresses of pairs that packed_closure has made
  integer, parameter :: rule_size = 0, rule_lower = 1, rule_one = 3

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
    subroutine fortrt_copy_memory(to, from, bytes)
      import :: int64
      integer(int64), intent(in) :: to, from, bytes
    end subroutine fortrt_copy_memory
  end interface

contains

  function count_elements(box) result(count)
    type(fortrt_box), intent(in) :: box
    integer(int64) :: count
    integer :: k
    count = 1
    do k = 1, box%rank
      count = count*box%dimension(extent, k)
    end do
  end function count_elements

  !> The elements that a procedure may use in an array with one dimension. a(*) does not know its end
  pure function reach(box) result(count)
    type(fortrt_box), intent(in) :: box
    integer(int64) :: count
    count = box%dimension(extent, 1)
    if (count < 0) count = huge(count)
  end function reach

  !> size, lbound or ubound of one dimension of an array with a rank that only the box knows
  function bound(box, k, rule) result(value)
    type(fortrt_box), intent(in) :: box
    integer, intent(in) :: k, rule
    integer(int64) :: value
    if (k < 1 .or. k > box%rank) call fail('the array has no such dimension')
    value = 1
    if (rule == rule_one) return
    value = box%dimension(extent, k)
    if (rule == rule_size) return
    if (value == 0) then
      if (rule == rule_lower) value = 1
    else if (rule == rule_lower) then
      value = box%dimension(lower, k)
    else
      value = box%dimension(lower, k) + value - 1
    end if
  end function bound

  !> The same for all dimensions, as integers with this number of bytes
  subroutine bounds(result, box, rule, bytes)
    type(fortrt_box), intent(inout) :: result
    type(fortrt_box), intent(in) :: box
    integer, intent(in) :: rule, bytes
    integer(int64), target :: value
    integer(int64) :: shape(1)
    integer :: k
    shape(1) = box%rank
    call new_array(result, int(bytes, int64), 1, shape)
    do k = 1, box%rank
      value = bound(box, k, rule)
      call fortrt_copy_memory(result%address + (k - 1)*bytes, transfer(c_loc(value), value), int(bytes, int64))
    end do
  end subroutine bounds

  !> A procedure with a second word, that is the memory of the procedure around it, as one word: the address of a pair of both with
  !> the sign bit. A procedure can stand at an odd address, but none has this bit. The same pair is found again. Threads do no harm
  !> here: at worst one of them makes a pair once more
  function packed_closure(code, link) result(word)
    integer(int64), value :: code, link
    integer(int64) :: word, address
    integer(int64), target :: pair(2)
    integer :: place
    if (link == 0 .or. code == 0) then
      word = code
      return
    end if
    place = int(iand(ieor(ishft(code, -2), ishft(link, -4)), 1023_int64))
    address = closures(place)
    if (address /= 0) then
      call fortrt_copy_memory(transfer(c_loc(pair), address), address, 16_int64)
      if (pair(1) /= code .or. pair(2) /= link) address = 0
    end if
    if (address == 0) then
      pair = [code, link]
      call fortrt_take_memory(16_int64, address)
      call fortrt_copy_memory(address, transfer(c_loc(pair), address), 16_int64)
      closures(place) = address
    end if
    word = ibset(address, 63)
  end function packed_closure

  subroutine copy_bytes(to, from, bytes)             ! addresses
    integer(int64), intent(in) :: to, from, bytes
    call fortrt_copy_memory(to, from, bytes)
  end subroutine copy_bytes

  function is_contiguous_any(array) result(answer)
    type(fortrt_box), intent(in) :: array
    logical :: answer
    answer = count_elements(array) == 1              ! of an array without elements the distances decide, as with gfortran
    if (.not. answer) answer = has_no_gaps(array)
  end function is_contiguous_any

  function has_no_gaps(box) result(answer)
    type(fortrt_box), intent(in) :: box
    logical :: answer
    integer(int64) :: bytes
    integer :: k
    answer = .true.
    bytes = box%length
    do k = 1, box%rank
      if (box%dimension(stride, k) /= bytes) answer = .false.
      bytes = bytes*box%dimension(extent, k)
    end do
  end function has_no_gaps

  !> The rank, or -1 for an array that ends with *
  function rank_or_star(box) result(rank)
    type(fortrt_box), intent(in) :: box
    integer :: rank
    rank = box%rank
    if (rank == 0) return
    if (box%dimension(extent, rank) == -1) rank = -1
  end function rank_or_star

  !> The address of the box that a procedure with bind(c) gets, 0 for a missing argument. The indices of an argument that is neither
  !> allocatable nor a pointer begin with 0 there, so it gets another box. type 0: the box knows it already
  function for_c(box, copy, type, attribute) result(address)
    type(fortrt_box), intent(inout), target, optional :: box
    type(fortrt_box), intent(inout), target :: copy
    integer, intent(in) :: type, attribute
    integer(int64) :: address
    integer :: k
    address = 0
    if (.not. present(box)) return
    if (type /= 0) box%type = int(type, int16)
    box%attribute = int(attribute, int8)
    address = transfer(c_loc(box), address)
    if (attribute /= 2) return
    copy%address = box%address
    copy%length = box%length
    copy%version = 1
    copy%rank = box%rank
    copy%attribute = box%attribute
    copy%type = box%type
    do k = 1, box%rank
      copy%dimension(lower, k) = 0
      copy%dimension(extent:, k) = box%dimension(extent:, k)
    end do
    address = transfer(c_loc(copy), address)
  end function for_c

  !> All elements one behind the other, in memory of the present statement
  function gather(box) result(address)
    type(fortrt_box), intent(in) :: box
    integer(int64) :: address
    address = box%address
    if (address == 0 .or. has_no_gaps(box)) return
    address = take(count_elements(box)*box%length)
    call copy_elements(box, address, .true.)
  end function gather

  !> Another box for the elements that gather gave
  subroutine close_up(box, to, address, has_table)
    type(fortrt_box), intent(in) :: box
    type(fortrt_box), intent(inout) :: to
    integer(int64), value :: address
    integer(int32), value :: has_table
    integer(int64) :: bytes
    integer :: k
    call narrow(box, to, box%length)
    if (address /= box%address) then
      to%address = address
      bytes = box%length
      do k = 1, box%rank
        to%dimension(stride, k) = bytes
        bytes = bytes*box%dimension(extent, k)
      end do
    end if
    if (has_table /= 0) to%dimension(1, box%rank + 1) = box%dimension(1, box%rank + 1)
  end subroutine close_up

  !> The same array, but only the first bytes of each element: those of a parent type
  subroutine narrow(box, to, bytes)
    type(fortrt_box), intent(in) :: box
    type(fortrt_box), intent(inout) :: to
    integer(int64), value :: bytes
    integer :: k
    to%address = box%address
    to%length = bytes
    to%version = box%version
    to%rank = box%rank
    do k = 1, box%rank
      to%dimension(:, k) = box%dimension(:, k)
    end do
  end subroutine narrow

  !> The address of an element, whose number begins with 0
  function element_of(box, number) result(address)
    type(fortrt_box), intent(in) :: box
    integer(int64), value :: number
    integer(int64) :: address, rest
    integer :: k
    address = box%address
    rest = number
    do k = 1, box%rank
      address = address + mod(rest, box%dimension(extent, k))*box%dimension(stride, k)
      rest = rest/box%dimension(extent, k)
    end do
  end function element_of

  !> The same unit of up to 16 bytes, low and high, again and again
  subroutine fill_elements(address, bytes, unit, low, high)
    integer(int64), value :: address, bytes, unit, low, high
    integer(int64) :: i
    integer(int64), target :: words(2)
    words = [low, high]
    do i = 0, bytes - unit, unit
      call fortrt_copy_memory(address + i, transfer(c_loc(words(1)), 0_int64), unit)
    end do
  end subroutine fill_elements

  !> Back from the memory that gather gave
  subroutine scatter(box, address)
    type(fortrt_box), intent(in) :: box
    integer(int64), intent(in) :: address
    if (address /= box%address) call copy_elements(box, address, .false.)
  end subroutine scatter

  subroutine copy_elements(box, address, is_out)
    type(fortrt_box), intent(in) :: box
    integer(int64), intent(in) :: address
    logical, intent(in) :: is_out
    integer(int64) :: index(15), here, there, count, step, i
    integer :: k
    if (count_elements(box) == 0) return
    here = box%address
    there = address
    index = 0
    count = box%dimension(extent, 1)
    step = box%dimension(stride, 1)
    do
      if (step == box%length) then
        if (is_out) call fortrt_copy_memory(there, here, count*step)
        if (.not. is_out) call fortrt_copy_memory(here, there, count*step)
        there = there + count*step
        here = here + count*step
      else if (box%length == 8 .and. mod(step, 8_int64) == 0) then
        if (is_out) call copy_numbers(there, 1_int64, here, step/8, count)
        if (.not. is_out) call copy_numbers(here, step/8, there, 1_int64, count)
        there = there + count*8
        here = here + count*step
      else
        do i = 1, count
          if (is_out) call fortrt_copy_memory(there, here, box%length)
          if (.not. is_out) call fortrt_copy_memory(here, there, box%length)
          there = there + box%length
          here = here + step
        end do
      end if
      here = here - count*step
      k = 2
      do while (k <= box%rank)
        index(k) = index(k) + 1
        here = here + box%dimension(stride, k)
        if (index(k) < box%dimension(extent, k)) exit
        here = here - index(k)*box%dimension(stride, k)
        index(k) = 0
        k = k + 1
      end do
      if (k > box%rank) exit
    end do
  end subroutine copy_elements

  subroutine copy_numbers(to, to_step, from, from_step, count)   !! of 8 bytes, with their distances in numbers
    integer(int64), intent(in) :: to, to_step, from, from_step, count
    integer(int64), pointer, contiguous :: a(:), b(:)
    integer(int64) :: i
    call c_f_pointer(transfer(to, c_null_ptr), a, [1])
    call c_f_pointer(transfer(from, c_null_ptr), b, [1])
    call move(a, b)
  contains
    subroutine move(a, b)
      integer(int64), intent(inout) :: a(0:*)
      integer(int64), intent(in) :: b(0:*)
      do i = 0, count - 1
        a(i*to_step) = b(i*from_step)
      end do
    end subroutine move
  end subroutine copy_numbers

  !> associated(a, b)
  function is_same(a, b) result(answer)
    type(fortrt_box), intent(in) :: a, b
    logical :: answer
    integer :: k
    answer = .false.
    if (a%address == 0 .or. a%address /= b%address .or. a%length == 0) return
    if (a%rank /= b%rank .or. a%length /= b%length) return
    do k = 1, a%rank
      if (a%dimension(extent, k) /= b%dimension(extent, k) .or. a%dimension(extent, k) == 0) return
      if (a%dimension(stride, k) /= b%dimension(stride, k) .and. a%dimension(extent, k) > 1) return
    end do
    answer = .true.
  end function is_same

  !> target = text for an allocatable text whose length is free. The text can be a part of it.
  subroutine keep_text(target, text)
    type(fortrt_box), intent(inout) :: target
    character(len=*), intent(in), target :: text
    integer(int64) :: address
    if (target%address /= 0 .and. target%length == len(text, int64)) then
      if (address_of(text) /= target%address) call fortrt_copy_memory(target%address, address_of(text), target%length)
      return
    end if
    call fortrt_take_memory(len(text, int64), address)
    call fortrt_copy_memory(address, address_of(text), len(text, int64))
    if (target%address /= 0) call fortrt_give_memory(target%length, target%address)
    target%address = address
    target%length = len(text, int64)
  end subroutine keep_text

  function address_of(text) result(address)
    character(len=*), intent(in), target :: text
    integer(int64) :: address
    address = transfer(c_loc(text), address)
  end function address_of

  !> An allocatable array for a value with this shape. What it had is lost if the shape changes.
  !> The bounds change only with the shape
  subroutine refit(target, length, rank, shape, first)
    type(fortrt_box), intent(inout) :: target
    integer(int64), intent(in) :: length
    integer, intent(in) :: rank
    integer(int64), intent(in) :: shape(rank), first(rank)
    logical :: fits
    integer :: k
    if (target%address /= 0) then
      fits = target%length == length
      do k = 1, rank
        if (target%dimension(extent, k) /= shape(k)) fits = .false.
      end do
      if (fits) return
      call fortrt_give_memory(count_elements(target)*target%length, target%address)
    end if
    call make(target, length, rank, first, shape)
  end subroutine refit

  !> Memory for an allocatable variable or pointer. The address stays 0 if there is not enough
  subroutine make(target, length, rank, first, shape)
    type(fortrt_box), intent(inout) :: target
    integer(int64), intent(in) :: length
    integer, intent(in) :: rank
    integer(int64), intent(in) :: first(rank), shape(rank)
    real(real64) :: bytes
    integer :: k
    call set_shape(target, max(length, 0_int64), rank, first, shape)
    bytes = target%length
    do k = 1, rank
      bytes = bytes*shape(k)
    end do
    target%address = new_memory(count_elements(target)*target%length, bytes)
  end subroutine make

  !> Address of new memory, 0 if there is not enough. all_bytes: the same number, right even if it is too large for bytes
  function new_memory(bytes, all_bytes) result(address)
    integer(int64), intent(in) :: bytes
    real(real64), intent(in) :: all_bytes
    integer(int64) :: address
    address = 0
    if (all_bytes <= most_bytes) call fortrt_take_memory(bytes, address)
  end function new_memory

  subroutine set_shape(target, length, rank, first, shape)
    type(fortrt_box), intent(inout) :: target
    integer(int64), intent(in) :: length
    integer, intent(in) :: rank
    integer(int64), intent(in) :: first(rank), shape(rank)
    integer(int64) :: bytes
    integer :: k
    target%length = length
    target%version = 1
    target%rank = rank
    bytes = length
    do k = 1, rank
      target%dimension(lower, k) = first(k)
      target%dimension(extent, k) = shape(k)
      target%dimension(stride, k) = bytes
      bytes = bytes*shape(k)
    end do
  end subroutine set_shape

  !> A new array for a result, in memory of the present statement
  subroutine new_array(target, length, rank, shape)
    type(fortrt_box), intent(inout) :: target
    integer(int64), intent(in) :: length
    integer, intent(in) :: rank
    integer(int64), intent(in) :: shape(rank)
    integer(int64) :: first(15)
    first = 1
    call set_shape(target, length, rank, first, shape)
    target%address = take(count_elements(target)*length)
  end subroutine new_array

  !> The allocatable result of a function becomes memory of the statement with the call
  subroutine make_result(result)
    type(fortrt_box), intent(inout) :: result
    integer(int64) :: address, bytes
    integer :: k
    if (result%address == 0) return
    bytes = count_elements(result)*result%length
    address = take(bytes)
    call fortrt_copy_memory(address, result%address, bytes)
    call fortrt_give_memory(bytes, result%address)
    result%address = address
    do k = 1, result%rank
      result%dimension(lower, k) = 1
    end do
  end subroutine make_result

end module fortrt_boxes
