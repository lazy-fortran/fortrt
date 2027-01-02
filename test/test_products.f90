!> matmul of fortrt_products against sums in simple loops, for shapes around the sizes of its blocks and for all kinds of steps
!! The numbers are small and whole, so that every sum is exact in any order and with any rounding
program test_products
  use, intrinsic :: iso_fortran_env, only: int8, int64, real64
  use, intrinsic :: iso_c_binding, only: c_loc
  use fortrt_boxes, only: fortrt_box
  use fortrt_products, only: matmul_r8
  implicit none
  integer, parameter :: shapes(3, 30) = reshape([1, 1, 1, 2, 3, 2, 3, 3, 3, 1, 40, 9, 9, 40, 1, 64, 9, 1, 71, 23, 1, 5, 70, 1, &
    30, 3, 5, 65, 3, 4, 8, 8, 8, 7, 7, 7, 16, 24, 4, 17, 24, 5, 19, 45, 54, 9, 23, 6, 12, 25, 7, 23, 40, 23, 96, 192, 8, &
    97, 193, 9, 95, 191, 3, 200, 10, 10, 10, 400, 10, 10, 10, 200, 105, &
    200, 2, 0, 5, 5, 5, 0, 5, 5, 5, 0, 1, 1, 30, 8, 16, 1], [3, 30])
  integer :: i, wrong, a_form, b_form
  wrong = 0
  do i = 1, size(shapes, 2)
    do a_form = 0, 7
      do b_form = 0, 7
        call check(shapes(1, i), shapes(2, i), shapes(3, i), a_form, b_form)
      end do
    end do
  end do
  call check_packed()
  if (wrong > 0) error stop 'matmul: wrong products'
  print '(a)', 'matmul: ok'

contains

  subroutine check(m, n, p, a_form, b_form)
    integer, intent(in) :: m, n, p, a_form, b_form
    real(real64), allocatable, target :: a(:), b(:), c(:, :)
    type(fortrt_box) :: a_box, b_box, c_box
    integer(int64) :: a_first, a_row, a_term, b_first, b_term, b_column
    integer :: i
    call lay_out(m, n, a_form, a_first, a_row, a_term)
    call lay_out(n, p, b_form, b_first, b_term, b_column)
    allocate (a(3*m*n + 1), b(3*n*p + 1), c(m + 1, p + 1))
    do i = 1, size(a)
      a(i) = mod(i*37, 101) - 50
    end do
    do i = 1, size(b)
      b(i) = mod(i*53, 89) - 44
    end do
    c = -1
    a_box = box_of(transfer(c_loc(a), 0_int64) + 8*(a_first - 1), m, n, a_row, a_term)
    b_box = box_of(transfer(c_loc(b), 0_int64) + 8*(b_first - 1), n, p, b_term, b_column)
    c_box = box_of(transfer(c_loc(c), 0_int64), m, p, 1_int64, int(m, int64))
    call matmul_r8(c_box, a_box, b_box)
    call compare([m, n, p], a, [a_first, a_row, a_term], b, [b_first, b_term, b_column], c)
    if (p == 1) then
      b_box%rank = 1
      c = -1
      call matmul_r8(c_box, a_box, b_box)
      call compare([m, n, p], a, [a_first, a_row, a_term], b, [b_first, b_term, b_column], c)
    end if
    if (m == 1) then
      a_box%rank = 1
      a_box%dimension(:, 1) = a_box%dimension(:, 2)
      c = -1
      call matmul_r8(c_box, a_box, b_box)
      call compare([m, n, p], a, [a_first, a_row, a_term], b, [b_first, b_term, b_column], c)
    end if
  end subroutine check

  subroutine check_packed()                          ! numbers whose distance is no multiple of their bytes
    integer, parameter :: m = 3, n = 5, p = 2
    integer(int8), target :: memory(12*m*n)
    real(real64), target :: a(m*n), b(n*p), c(m + 1, p + 1)
    type(fortrt_box) :: a_box
    integer :: i
    do i = 1, m*n
      a(i) = i
      memory(12*i - 11:12*i - 4) = transfer(a(i), memory, 8)
    end do
    b = [(real(3 - i, real64), i=1, n*p)]
    c = -1
    a_box = box_of(transfer(c_loc(memory), 0_int64), m, n, 1_int64, int(m, int64))
    a_box%dimension(3, :2) = [12_int64, 12_int64*m]
    call matmul_r8(box_of(transfer(c_loc(c), 0_int64), m, p, 1_int64, int(m, int64)), a_box, &
                   box_of(transfer(c_loc(b), 0_int64), n, p, 1_int64, int(n, int64)))
    call compare([m, n, p], a, [1_int64, 1_int64, int(m, int64)], b, [1_int64, 1_int64, int(n, int64)], c)
  end subroutine check_packed

  subroutine compare(shape, a, a_steps, b, b_steps, found)     ! steps: the first number, then to the next row and column
    integer, intent(in) :: shape(3)
    integer(int64), intent(in) :: a_steps(3), b_steps(3)
    real(real64), intent(in) :: a(*), b(*), found(*)
    real(real64) :: expected
    integer :: i, j, k
    do j = 1, shape(3)
      do i = 1, shape(1)
        expected = 0
        do k = 1, shape(2)
          expected = expected + a(a_steps(1) + (i - 1)*a_steps(2) + (k - 1)*a_steps(3))* &
                     b(b_steps(1) + (k - 1)*b_steps(2) + (j - 1)*b_steps(3))
        end do
        if (abs(found(i + (j - 1)*shape(1)) - expected) > 0) wrong = wrong + 1
      end do
    end do
    do i = shape(1)*shape(3) + 1, (shape(1) + 1)*(shape(3) + 1)          ! nothing is written behind the result
      if (abs(found(i) + 1) > 0) wrong = wrong + 1
    end do
  end subroutine compare

  !> form: 0 and 1 without gaps, 2 and 3 with every third number, 4 and 5 backwards, 6 and 7 only
  !> from the last column or row. The odd ones are transposed
  subroutine lay_out(rows, columns, form, first, row, column)
    integer, intent(in) :: rows, columns, form
    integer(int64), intent(out) :: first, row, column
    integer(int64) :: step
    step = 1
    if (form/2 == 1) step = 3
    first = 1
    row = step
    column = step*rows
    if (mod(form, 2) == 1) then
      row = step*columns
      column = step
    end if
    if (form/2 == 2) then
      first = max(1, rows*columns)
      row = -row
      column = -column
    else if (form == 6) then
      first = 1 + rows*max(columns - 1, 0)
      column = -column
    else if (form == 7) then
      first = 1 + columns*max(rows - 1, 0)
      row = -row
    end if
  end subroutine lay_out

  function box_of(address, rows, columns, row, column) result(box)
    integer(int64), intent(in) :: address, row, column
    integer, intent(in) :: rows, columns
    type(fortrt_box) :: box
    box%address = address
    box%length = 8
    box%rank = 2_int8
    box%dimension(:, 1) = [1_int64, int(rows, int64), 8*row]
    box%dimension(:, 2) = [1_int64, int(columns, int64), 8*column]
  end function box_of

end program test_products

! The compiler supplies the operations of the system. This test needs memory for a copy of each matrix.
subroutine fortrt_copy_memory(to, from, bytes)
  use, intrinsic :: iso_c_binding, only: c_ptr, c_f_pointer
  use, intrinsic :: iso_fortran_env, only: int8, int64
  implicit none
  integer(int64), intent(in) :: to, from, bytes
  integer(int8), pointer :: target_bytes(:), source_bytes(:)

  call c_f_pointer(transfer(to, target_address()), target_bytes, [bytes])
  call c_f_pointer(transfer(from, target_address()), source_bytes, [bytes])
  target_bytes = source_bytes
contains
  type(c_ptr) function target_address()
    use, intrinsic :: iso_c_binding, only: c_null_ptr
    target_address = c_null_ptr
  end function target_address
end subroutine fortrt_copy_memory

subroutine fortrt_thread_memory(address)
  use, intrinsic :: iso_c_binding, only: c_loc
  use, intrinsic :: iso_fortran_env, only: int8, int64
  implicit none
  integer(int64), intent(out) :: address
  integer(int8), target, save :: memory(768) = 0_int8

  address = transfer(c_loc(memory), address)
end subroutine fortrt_thread_memory

subroutine fortrt_take_memory(bytes, address)
  use, intrinsic :: iso_c_binding, only: c_loc
  use, intrinsic :: iso_fortran_env, only: int8, int64
  implicit none
  integer(int64), intent(in) :: bytes
  integer(int64), intent(out) :: address
  integer(int8), pointer :: memory(:)

  allocate (memory(bytes))                           ! for the rest of the program
  address = transfer(c_loc(memory), address)
end subroutine fortrt_take_memory

subroutine fortrt_give_memory(bytes, address)
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  integer(int64), intent(in) :: bytes, address

  if (bytes < 0 .or. address == 0) error stop 'matmul: no memory'
end subroutine fortrt_give_memory
