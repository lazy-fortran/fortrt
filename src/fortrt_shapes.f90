!> Intrinsic functions that give an array another shape or order: reshape, transpose, spread, pack, unpack, cshift, eoshift.
!> They know only the boxes, so one version works for all types. The result is new memory of the present statement.
!>
!> Every function brings its elements into one row first. Where the order of the dimensions changes, a second box
!> describes the same memory with its dimensions in another order.
module fortrt_shapes
  use, intrinsic :: iso_fortran_env, only: int8, int16, int32, int64
  use, intrinsic :: iso_c_binding, only: c_loc
  use fortrt_boxes, only: fortrt_box, extent, stride, gather, scatter, new_array, count_elements, address_of, copy_bytes
  use fortrt_temporaries, only: take
  use fortrt_stop, only: fail
  implicit none
  private
  public :: reshape_any, transpose_any, spread_any, pack_any, unpack_any, cshift_any, eoshift_any, eoshift_t, eoshift_w

contains

  subroutine reshape_any(result, source, shape, pad, order)
    type(fortrt_box), intent(inout) :: result
    type(fortrt_box), intent(in) :: source, shape
    type(fortrt_box), intent(in), optional :: pad, order
    type(fortrt_box) :: view
    integer(int64) :: sizes(15), row, total, known, step, from, places, place
    integer :: rank, k
    logical :: is_used(15)
    rank = int(shape%dimension(extent, 1))
    places = gather(shape)
    do k = 1, rank
      sizes(k) = max(number_at(places, shape%length, int(k - 1, int64)), 0_int64)
    end do
    call new_array(result, source%length, rank, sizes)
    total = count_elements(result)
    if (total == 0) return
    row = result%address
    if (present(order)) row = take(total*source%length)
    known = min(total, count_elements(source))
    if (known > 0) call copy_bytes(row, gather(source), known*source%length)
    if (present(pad) .and. known < total) then
      from = gather(pad)
      do while (known < total)
        step = min(total - known, count_elements(pad))
        if (step == 0) exit
        call copy_bytes(row + known*source%length, from, step*source%length)
        known = known + step
      end do
    end if
    if (.not. present(order)) return
    call copy_box(view, result)
    places = gather(order)
    is_used = .false.
    do k = 1, rank
      place = number_at(places, order%length, int(k - 1, int64))
      if (place < 1 .or. place > rank) call fail('Fortran runtime error: reshape has a wrong number in order')
      if (is_used(place)) call fail('Fortran runtime error: reshape has the same number twice in order')
      is_used(place) = .true.
      view%dimension(:, k) = result%dimension(:, place)
    end do
    call scatter(view, row)
  end subroutine reshape_any

  subroutine transpose_any(result, matrix)
    type(fortrt_box), intent(inout) :: result
    type(fortrt_box), intent(in) :: matrix
    type(fortrt_box) :: view
    integer(int64) :: sizes(2)
    call copy_box(view, matrix)
    view%dimension(:, 1) = matrix%dimension(:, 2)
    view%dimension(:, 2) = matrix%dimension(:, 1)
    sizes = view%dimension(extent, 1:2)
    call new_array(result, matrix%length, 2, sizes)
    if (count_elements(result) > 0) call copy_bytes(result%address, gather(view), count_elements(result)*matrix%length)
  end subroutine transpose_any

  subroutine spread_any(result, source, dim, ncopies)
    type(fortrt_box), intent(inout) :: result
    type(fortrt_box), intent(in) :: source
    integer(int64), intent(in) :: dim, ncopies
    type(fortrt_box) :: view
    integer(int64) :: sizes(15), i, row
    integer :: k
    sizes(dim) = max(ncopies, 0_int64)
    do k = 1, source%rank
      sizes(merge(k, k + 1, k < dim)) = source%dimension(extent, k)
    end do
    call new_array(result, source%length, source%rank + 1, sizes)
    if (count_elements(result) == 0) return
    if (source%rank == 0) then
      do i = 0, ncopies - 1
        call copy_bytes(result%address + i*source%length, source%address, source%length)
      end do
      return
    end if
    call copy_box(view, result)
    view%rank = source%rank
    do k = int(dim), source%rank
      view%dimension(:, k) = result%dimension(:, k + 1)
    end do
    row = gather(source)
    do i = 0, ncopies - 1
      view%address = result%address + i*result%dimension(stride, dim)
      call scatter(view, row)
    end do
  end subroutine spread_any

  subroutine pack_any(result, array, mask, vector)
    type(fortrt_box), intent(inout) :: result
    type(fortrt_box), intent(in) :: array, mask
    type(fortrt_box), intent(in), optional :: vector
    integer(int64) :: sizes(1), marks, row, i, n, total
    logical :: is_whole, takes_all
    total = count_elements(array)
    is_whole = mask%rank == 0
    marks = mask%address
    takes_all = .false.
    n = 0
    if (is_whole) then
      takes_all = number_at(marks, mask%length, 0_int64) /= 0
      if (takes_all) n = total
    else if (total > 0) then
      marks = gather(mask)
      do i = 0, total - 1
        if (number_at(marks, mask%length, i) /= 0) n = n + 1
      end do
    end if
    sizes(1) = n
    if (present(vector)) sizes(1) = vector%dimension(extent, 1)
    call new_array(result, array%length, 1, sizes)
    if (n > 0) then
      row = gather(array)
      n = 0
      do i = 0, total - 1
        if (.not. is_whole) takes_all = number_at(marks, mask%length, i) /= 0
        if (.not. takes_all) cycle
        call copy_bytes(result%address + n*array%length, row + i*array%length, array%length)
        n = n + 1
      end do
    end if
    if (present(vector) .and. n < sizes(1)) &
      call copy_bytes(result%address + n*array%length, gather(vector) + n*array%length, (sizes(1) - n)*array%length)
  end subroutine pack_any

  subroutine unpack_any(result, vector, mask, field)
    type(fortrt_box), intent(inout) :: result
    type(fortrt_box), intent(in) :: vector, mask, field
    integer(int64) :: sizes(15), marks, row, others, from, i, n, bytes
    integer :: k
    do k = 1, mask%rank
      sizes(k) = mask%dimension(extent, k)
    end do
    bytes = vector%length
    call new_array(result, bytes, int(mask%rank), sizes)
    if (count_elements(result) == 0) return
    marks = gather(mask)
    row = gather(vector)
    others = field%address
    if (field%rank > 0) others = gather(field)
    n = 0
    do i = 0, count_elements(result) - 1
      if (number_at(marks, mask%length, i) /= 0) then
        if (n == vector%dimension(extent, 1)) call fail('Fortran runtime error: unpack has too few elements in vector')
        from = row + n*bytes
        n = n + 1
      else
        from = others
        if (field%rank > 0) from = others + i*bytes
      end if
      call copy_bytes(result%address + i*bytes, from, bytes)
    end do
  end subroutine unpack_any

  subroutine cshift_any(result, array, shift, dim)
    type(fortrt_box), intent(inout) :: result
    type(fortrt_box), intent(in) :: array, shift
    integer(int64), intent(in), optional :: dim
    call move_rows(result, array, shift, 1, .true., ' ', dim=dim)
  end subroutine cshift_any

  subroutine eoshift_any(result, array, shift, boundary, dim)
    type(fortrt_box), intent(inout) :: result
    type(fortrt_box), intent(in) :: array, shift
    type(fortrt_box), intent(in), optional :: boundary
    integer(int64), intent(in), optional :: dim
    call move_rows(result, array, shift, 1, .false., achar(0), boundary, dim)
  end subroutine eoshift_any

  subroutine eoshift_t(result, array, shift, boundary, dim)
    type(fortrt_box), intent(inout) :: result
    type(fortrt_box), intent(in) :: array, shift
    type(fortrt_box), intent(in), optional :: boundary
    integer(int64), intent(in), optional :: dim
    call move_rows(result, array, shift, 1, .false., ' ', boundary, dim)
  end subroutine eoshift_t

  subroutine eoshift_w(result, array, shift, boundary, dim)      ! texts of kind 4
    type(fortrt_box), intent(inout) :: result
    type(fortrt_box), intent(in) :: array, shift
    type(fortrt_box), intent(in), optional :: boundary
    integer(int64), intent(in), optional :: dim
    character(len=4), parameter :: blank = ' '//achar(0)//achar(0)//achar(0)
    call move_rows(result, array, shift, 1, .false., blank, boundary, dim)
  end subroutine eoshift_w

  !> Each row along the dimension moves by its own shift, or all by the same one
  subroutine move_rows(result, array, shift, usual, is_circle, blank, boundary, dim)
    type(fortrt_box), intent(inout) :: result
    type(fortrt_box), intent(in) :: array, shift
    integer, intent(in) :: usual                     !! dimension if there is no dim
    logical, intent(in) :: is_circle
    character(len=*), intent(in), target :: blank    !! comes in without a boundary, repeated
    type(fortrt_box), intent(in), optional :: boundary
    integer(int64), intent(in), optional :: dim
    type(fortrt_box) :: view
    integer(int64) :: sizes(15), from, to, shifts, edges, edge, n, by, row, bytes, i, kept
    integer :: k, d
    d = usual
    if (present(dim)) d = int(dim)
    do k = 1, array%rank
      sizes(k) = array%dimension(extent, k)
    end do
    bytes = array%length
    call new_array(result, bytes, int(array%rank), sizes)
    if (count_elements(array) == 0) return
    call view_rows(view, array, d)
    from = gather(view)
    to = take(count_elements(array)*bytes)
    shifts = shift%address
    if (shift%rank > 0) shifts = gather(shift)
    edges = 0
    if (present(boundary)) then
      edges = boundary%address
      if (boundary%rank > 0) edges = gather(boundary)
    end if
    n = sizes(d)*bytes
    by = number_at(shifts, shift%length, 0_int64)
    do row = 0, count_elements(array)/sizes(d) - 1
      if (shift%rank > 0) by = number_at(shifts, shift%length, row)
      if (is_circle) then
        by = modulo(by, sizes(d))
        kept = n - by*bytes
        call copy_bytes(to + row*n, from + row*n + by*bytes, kept)
        if (by > 0) call copy_bytes(to + row*n + kept, from + row*n, by*bytes)
        cycle
      end if
      kept = max(sizes(d) - abs(by), 0_int64)*bytes
      if (kept > 0) call copy_bytes(to + row*n + max(-by, 0_int64)*bytes, from + row*n + max(by, 0_int64)*bytes, kept)
      edge = to + row*n
      if (by > 0) edge = edge + kept
      do i = 0, n - kept - 1, bytes
        if (edges == 0) then
          do k = 0, int(bytes) - 1, len(blank)
            call copy_bytes(edge + i + k, address_of(blank), len(blank, int64))
          end do
        else if (boundary%rank == 0) then
          call copy_bytes(edge + i, edges, bytes)
        else
          call copy_bytes(edge + i, edges + row*bytes, bytes)
        end if
      end do
    end do
    call view_rows(view, result, d)
    call scatter(view, to)
  end subroutine move_rows

  !> The same elements with dimension d as the first one
  subroutine view_rows(view, box, d)
    type(fortrt_box), intent(inout) :: view
    type(fortrt_box), intent(in) :: box
    integer, intent(in) :: d
    integer :: k
    call copy_box(view, box)
    view%dimension(:, 1) = box%dimension(:, d)
    do k = 2, d
      view%dimension(:, k) = box%dimension(:, k - 1)
    end do
  end subroutine view_rows

  subroutine copy_box(to, from)                      ! a box has no dimensions behind its rank
    type(fortrt_box), intent(inout) :: to
    type(fortrt_box), intent(in) :: from
    integer :: k
    to%address = from%address
    to%length = from%length
    to%version = from%version
    to%rank = from%rank
    do k = 1, from%rank
      to%dimension(:, k) = from%dimension(:, k)
    end do
  end subroutine copy_box

  !> Element i, from 0 on, of a row of integers or logicals
  function number_at(row, bytes, i) result(number)
    integer(int64), intent(in) :: row, bytes, i
    integer(int64) :: number
    integer(int64), target :: long
    integer(int32), target :: usual
    integer(int16), target :: short
    integer(int8), target :: tiny
    select case (bytes)
    case (8, 16)                                     ! of 16 bytes the first 8
      call copy_bytes(transfer(c_loc(long), 0_int64), row + bytes*i, 8_int64)
      number = long
    case (4)
      call copy_bytes(transfer(c_loc(usual), 0_int64), row + 4*i, 4_int64)
      number = usual
    case (2)
      call copy_bytes(transfer(c_loc(short), 0_int64), row + 2*i, 2_int64)
      number = short
    case default
      call copy_bytes(transfer(c_loc(tiny), 0_int64), row + i, 1_int64)
      number = tiny
    end select
  end function number_at

end module fortrt_shapes
