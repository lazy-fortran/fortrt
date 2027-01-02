!> matmul for real matrices. Four columns of the result at once, and of each as many neighbouring rows as
!! fill a few registers, stay in registers for up to 192 products of each sum. a is read in blocks that the nearest caches hold.
!! Each sum gets its products one after the other, so the result does not depend on the processor's registers.
!! The library of ffc has this module a second time for real32, with the changes of make_command.f90
module fortrt_products
  use, intrinsic :: iso_fortran_env, only: int64, wp => real64
  use, intrinsic :: iso_c_binding, only: c_f_pointer, c_null_ptr
  use fortrt_boxes, only: fortrt_box, extent, stride, gather
  implicit none
  private
  public :: matmul_r8

  integer(int64), parameter :: most_rows = 96, most_terms = 192
  integer(int64), parameter :: bytes = storage_size(1.0_wp)/8
  integer(int64), parameter :: tile = 64/bytes       ! rows that four() likes best

contains

  !> to = matmul(x, y). to is a new array that already has its shape
  subroutine matmul_r8(to, x, y)
    type(fortrt_box), intent(in) :: to, x, y
    integer(int64) :: m, n, p, a_row, a_term, b_term, b_column, a_first, b_first
    real(wp), pointer, contiguous :: a(:), b(:), c(:)
    m = 1
    a_row = bytes
    n = x%dimension(extent, 1)
    a_term = x%dimension(stride, 1)
    if (x%rank == 2) then
      m = n
      a_row = a_term
      n = x%dimension(extent, 2)
      a_term = x%dimension(stride, 2)
    end if
    b_term = y%dimension(stride, 1)
    p = 1
    b_column = bytes
    if (y%rank == 2) then
      p = y%dimension(extent, 2)
      b_column = y%dimension(stride, 2)
    end if
    a_first = x%address
    b_first = y%address
    if (iand(ior(a_row, a_term), bytes - 1) /= 0) call close_gaps(x, m, a_first, a_row, a_term)
    if (iand(ior(b_term, b_column), bytes - 1) /= 0) call close_gaps(y, n, b_first, b_term, b_column)
    call c_f_pointer(transfer(a_first, c_null_ptr), a, [1])
    call c_f_pointer(transfer(b_first, c_null_ptr), b, [1])
    call c_f_pointer(transfer(to%address, c_null_ptr), c, [1])
    if (m > 0 .and. p > 0) call multiply(m, n, p, a, a_row/bytes, a_term/bytes, b, b_term/bytes, b_column/bytes, c)
  end subroutine matmul_r8

  !> The numbers of a packed structure can have a distance that is no multiple of their bytes
  subroutine close_gaps(x, rows, first, row, column)
    type(fortrt_box), intent(in) :: x
    integer(int64), intent(in) :: rows
    integer(int64), intent(out) :: first, row, column
    first = gather(x)
    row = bytes
    column = bytes*rows
  end subroutine close_gaps

  !> c + a*b for four columns c1 to c4 of c and b1 to b4 of b. a: m rows, n terms
  subroutine four(m, n, a, step, b1, b2, b3, b4, c1, c2, c3, c4)
    integer(int64), intent(in) :: m, n, step
    real(wp), intent(in) :: a(step, *), b1(*), b2(*), b3(*), b4(*)
    real(wp), intent(inout) :: c1(*), c2(*), c3(*), c4(*)
    real(wp) :: s1, s2, s3, s4
    integer(int64) :: i, k
    do i = 1, m
      s1 = c1(i); s2 = c2(i); s3 = c3(i); s4 = c4(i)
      do k = 1, n
        s1 = s1 + a(i, k)*b1(k)
        s2 = s2 + a(i, k)*b2(k)
        s3 = s3 + a(i, k)*b3(k)
        s4 = s4 + a(i, k)*b4(k)
      end do
      c1(i) = s1; c2(i) = s2; c3(i) = s3; c4(i) = s4
    end do
  end subroutine four

  !> The same for one column. If a does not fit into the nearest cache, its columns go through it eight at a time
  subroutine one(m, n, a, step, b, gap, c)
    integer(int64), intent(in) :: m, n, step, gap
    real(wp), intent(in) :: a(step, *), b(*)
    real(wp), intent(inout) :: c(*)
    integer(int64) :: i, k, at
    k = 0
    at = 1
    if (step*n > 4096) then
      do k = 0, n - 8, 8
        do i = 1, m
          c(i) = c(i) + a(i, k + 1)*b(at) + a(i, k + 2)*b(at + gap) + a(i, k + 3)*b(at + 2*gap) + a(i, k + 4)*b(at + 3*gap) &
            + a(i, k + 5)*b(at + 4*gap) + a(i, k + 6)*b(at + 5*gap) + a(i, k + 7)*b(at + 6*gap) + a(i, k + 8)*b(at + 7*gap)
        end do
        at = at + 8*gap
      end do
    end if
    call sum_rows(m, n - k, a(1, k + 1), step, b(at), gap, c)
  end subroutine one

  !> Its sums stay in registers
  subroutine sum_rows(m, n, a, step, b, gap, c)
    integer(int64), intent(in) :: m, n, step, gap
    real(wp), intent(in) :: a(step, *), b(*)
    real(wp), intent(inout) :: c(*)
    integer(int64) :: i, k
    real(wp) :: x
    do i = 1, m
      x = c(i)
      do k = 1, n
        x = x + a(i, k)*b(1 + (k - 1)*gap)
      end do
      c(i) = x
    end do
  end subroutine sum_rows

  !> The same for one column and a matrix whose rows are not neighbours in memory
  subroutine rows(m, n, a, a_row, a_term, b, b_term, c)
    integer(int64), intent(in) :: m, n, a_row, a_term, b_term
    real(wp), intent(in) :: a(*), b(*)
    real(wp), intent(inout) :: c(*)
    integer(int64) :: i, k
    real(wp) :: x
    do i = 1, m
      x = c(i)
      do k = 1, n
        x = x + a(1 + (i - 1)*a_row + (k - 1)*a_term)*b(1 + (k - 1)*b_term)
      end do
      c(i) = x
    end do
  end subroutine rows

  !> c = a*b. a(i, k) stands at 1 + (i - 1)*a_row + (k - 1)*a_term, b(k, j) at 1 + (k - 1)*b_term + (j - 1)*b_column
  subroutine multiply(m, n, p, a, a_row, a_term, b, b_term, b_column, c)
    integer(int64), intent(in) :: m, n, p, a_row, a_term, b_term, b_column
    real(wp), intent(in) :: a(*), b(*)
    real(wp), intent(out) :: c(m, *)
    integer(int64) :: i, j, k
    real(wp) :: x
    if (m*n*p <= 200) then
      do j = 1, p
        do i = 1, m
          x = 0
          do k = 1, n
            x = x + a(1 + (i - 1)*a_row + (k - 1)*a_term)*b(1 + (k - 1)*b_term + (j - 1)*b_column)
          end do
          c(i, j) = x
        end do
      end do
      return
    end if
    do j = 1, p
      do i = 1, m
        c(i, j) = 0
      end do
    end do
    if (a_row == 1 .and. a_term > 0 .and. (p == 1 .or. n < 4)) then
      do j = 1, p
        call one(m, n, a, a_term, b(1 + (j - 1)*b_column), b_term, c(1, j))
      end do
    else if (p == 1) then
      call rows(m, n, a, a_row, a_term, b, b_term, c)
    else if (m == 1) then                            ! a row of the result is the column of the other product
      call rows(p, n, b, b_column, b_term, a, a_term, c)
    else
      call in_blocks(m, n, p, a, a_row, a_term, b, b_term, b_column, c)
    end if
  end subroutine multiply

  subroutine in_blocks(m, n, p, a, a_row, a_term, b, b_term, b_column, c)
    integer(int64), intent(in) :: m, n, p, a_row, a_term, b_term, b_column
    real(wp), intent(in) :: a(*), b(*)
    real(wp), intent(inout) :: c(m, *)
    real(wp) :: columns(most_terms, 4), results(most_rows, 4), last(tile, most_terms)
    real(wp), allocatable :: panels(:, :, :)
    integer(int64) :: i, j, k, l, first, terms, top, height, full, left, place, at, next, panel
    logical :: is_copied
    is_copied = a_row /= 1 .or. a_term < 0 .or. a_term*n > 16384
    if (is_copied) allocate (panels(tile, min(n, most_terms), (min(m, most_rows) + tile - 1)/tile))
    do first = 0, n - 1, most_terms
      terms = min(n - first, most_terms)
      do top = 0, m - 1, most_rows
        height = min(m - top, most_rows)
        full = height - mod(height, tile)
        if (terms < 24 .and. .not. is_copied) full = height        ! filling the last tile would take longer
        left = height - full
        place = 1 + top*a_row + first*a_term
        if (is_copied) then
          do panel = 0, full/tile - 1
            at = place + panel*tile*a_row
            do k = 1, terms
              do i = 1, tile
                panels(i, k, panel + 1) = a(at + (i - 1)*a_row + (k - 1)*a_term)
              end do
            end do
          end do
        end if
        if (left > 0) then                           ! the last row fills the tile, so it gives no other exceptions
          do i = 1, tile
            at = place + (full + min(i, left) - 1)*a_row
            do k = 1, terms
              last(i, k) = a(at + (k - 1)*a_term)
            end do
          end do
        end if
        do j = 1, p, 4
          at = 1 + first*b_term + (j - 1)*b_column
          if (b_term == 1 .and. b_column > 0 .and. j + 3 <= p) then
            call rounds(b(at), b_column, c(top + 1, j), m)
            cycle
          end if
          do l = 1, 4                                ! copies of the last column fill up the others
            next = at + min(l - 1, p - j)*b_column
            do k = 1, terms
              columns(k, l) = b(next + (k - 1)*b_term)
            end do
          end do
          if (j + 3 <= p) then
            call rounds(columns, most_terms, c(top + 1, j), m)
            cycle
          end if
          do l = 1, 4
            next = min(j + l - 1, p)
            do i = 1, height
              results(i, l) = c(top + i, next)
            end do
          end do
          call rounds(columns, most_terms, results, most_rows)
          do l = j, p
            do i = 1, height
              c(top + i, l) = results(i, l - j + 1)
            end do
          end do
        end do
      end do
    end do

  contains

    subroutine rounds(b, b_step, c, c_step)          ! all rows of this block for four columns
      integer(int64), intent(in) :: b_step, c_step
      real(wp), intent(in) :: b(b_step, *)
      real(wp), intent(inout) :: c(c_step, *)
      real(wp) :: part(tile, 4)
      integer(int64) :: i, l, panel
      if (is_copied) then
        do panel = 0, full/tile - 1
          i = panel*tile + 1
          call four(tile, terms, panels(1, 1, panel + 1), tile, b(1, 1), b(1, 2), b(1, 3), b(1, 4), &
            c(i, 1), c(i, 2), c(i, 3), c(i, 4))
        end do
      else if (full > 0) then
        call four(full, terms, a(place), a_term, b(1, 1), b(1, 2), b(1, 3), b(1, 4), c(1, 1), c(1, 2), c(1, 3), c(1, 4))
      end if
      if (left == 0) return
      part = 0
      do l = 1, 4
        do i = 1, left
          part(i, l) = c(full + i, l)
        end do
      end do
      call four(tile, terms, last, tile, b(1, 1), b(1, 2), b(1, 3), b(1, 4), part(1, 1), part(1, 2), part(1, 3), part(1, 4))
      do l = 1, 4
        do i = 1, left
          c(full + i, l) = part(i, l)
        end do
      end do
    end subroutine rounds

  end subroutine in_blocks
end module fortrt_products
