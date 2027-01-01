!> gamma, log_gamma and the functions of Bessel against those of the compiler with 113 bits, in units in the last place
program test_special
  use, intrinsic :: iso_fortran_env, only: int64, real64
  use, intrinsic :: ieee_arithmetic, only: ieee_is_nan, ieee_value, ieee_positive_inf, ieee_quiet_nan
  use fortrt_special, only: gamma_r8, log_gamma_r8, bessel_j0_r8, bessel_j1_r8, bessel_y0_r8, bessel_y1_r8, &
                            bessel_jn_i8, bessel_yn_i8, bessel_jn_ns, bessel_yn_ns
  implicit none
  integer, parameter :: dp = real64, qp = 16, draws = 10000
  integer, parameter :: f_gamma = 1, f_log_gamma = 2, f_j0 = 3, f_j1 = 4, f_y0 = 5, f_y1 = 6
  character(len=9), parameter :: names(6) = ['gamma    ', 'log_gamma', 'J0       ', 'J1       ', 'Y0       ', 'Y1       ']
  real(dp), parameter :: limit = 1                   ! the largest error found is 0.91
  ! Next to a zero the result is a difference of sums of two reals, which end at 2**(-106)
  real(dp), parameter :: rest = 2.0_dp**(-109)
  integer :: wrong = 0, f
  call random_init(repeatable=.true., image_distinct=.true.)
  call check(f_gamma, -169.0_dp, -8.0_dp)
  call check(f_gamma, -8.0_dp, 0.0_dp)
  call check(f_gamma, 0.0_dp, 8.0_dp)
  call check(f_gamma, 7.9_dp, 8.1_dp)                ! where another formula begins
  call check(f_gamma, 8.0_dp, 171.6_dp)
  call check(f_log_gamma, -100.0_dp, -8.0_dp)
  call check(f_log_gamma, -8.0_dp, 0.0_dp)
  call check(f_log_gamma, 0.0_dp, 8.0_dp)
  call check(f_log_gamma, 0.999_dp, 1.001_dp)        ! near its zeros
  call check(f_log_gamma, 1.999_dp, 2.001_dp)
  call check(f_log_gamma, 8.0_dp, 1.0e10_dp)
  do f = f_j0, f_y1
    call check(f, 0.0_dp, 1.0_dp)
    call check(f, 0.0_dp, 30.0_dp)
    call check(f, 25.9_dp, 26.1_dp)
    call check(f, 26.0_dp, 1.0e4_dp)
    call check(f, 1.0e4_dp, 1.0e8_dp)
    call check_zeros(f)
  end do
  call check_orders()
  call check_rows()
  call check_rare()
  if (wrong > 0) error stop 'special functions: too far from those with 113 bits'
  print *, 'special functions: ok'

contains

  subroutine check(f, from, to)
    integer, intent(in) :: f
    real(dp), intent(in) :: from, to
    real(dp) :: part
    integer :: i
    do i = 1, draws
      call random_number(part)
      call compare(f, from + (to - from)*part)
    end do
  end subroutine check

  !> The reals next to zeros of a Bessel function, the first ones and some with large numbers: there a small error of the angle is large
  subroutine check_zeros(f)
    integer, intent(in) :: f
    real(dp) :: low, high, middle
    integer :: i
    do i = 1, 400
      low = i
      if (i > 200) low = 1.05_dp**i*10
      high = low + 1
      if (.not. value_of(f, low)*value_of(f, high) < 0) cycle
      do while (nearest(low, 1.0_dp) < high)
        middle = low + (high - low)/2
        if (value_of(f, low)*value_of(f, middle) > 0) then
          low = middle
        else
          high = middle
        end if
      end do
      call compare(f, low)
      call compare(f, high)
      call compare(f, low*(1 - 1.0e-12_dp))
    end do
  end subroutine check_zeros

  !> Each region of J_n(x) and Y_n(x) has its own way: n above and below x, small x, and x beyond the tables
  subroutine check_orders()
    integer, parameter :: orders(9) = [2, 3, 5, 12, 20, 21, 50, 300, 3000]
    real(dp), parameter :: border(7) = [1.0e-3_dp, 0.3_dp, 3.0_dp, 30.0_dp, 45.0_dp, 1.0e3_dp, 1.0e8_dp]
    real(dp) :: x, part
    integer :: i, k, n, r
    do k = 1, size(orders)
      n = orders(k)
      do r = 1, size(border) - 1
        do i = 1, 1000
          call random_number(part)
          x = border(r)*(border(r + 1)/border(r))**part
          call compare_order('J', n, x, bessel_jn_i8(int(n, int64), x), bessel_jn(n, real(x, qp)))
          call compare_order('Y', n, x, bessel_yn_i8(int(n, int64), x), bessel_yn(n, real(x, qp)))
        end do
      end do
    end do
    if (bessel_yn_i8(2_int64, 1.0e-299_dp) > -huge(x)) wrong = wrong + 1
    if (any([bessel_jn_i8(0_int64, 0.0_dp) - 1, bessel_jn_i8(3_int64, 0.0_dp), bessel_jn_i8(3000_int64, -0.0_dp)] /= 0)) wrong = wrong + 1
    if (abs(bessel_jn_i8(3_int64, -2.0_dp) + bessel_jn_i8(3_int64, 2.0_dp)) > 0) wrong = wrong + 1
  end subroutine check_orders

  subroutine check_rows()                            ! of orders with one call
    integer, parameter :: first(8) = [-2, 0, 2, 7, 30, 295, 990, 2990], count(4) = [0, 2, 3, 21]
    real(dp), parameter :: border(7) = [1.0e-3_dp, 0.3_dp, 3.0_dp, 30.0_dp, 300.0_dp, 3.0e3_dp, 1.0e8_dp]
    real(dp) :: x, part, y(22), z(22)
    integer :: i, k, m, n, r
    do k = 1, size(first)
      do r = 1, size(border) - 1
        do i = 1, 100
          call random_number(part)
          x = border(r)*(border(r + 1)/border(r))**part
          m = count(1 + mod(i, 4))
          y = 7
          z = 7
          call bessel_jn_ns(int(m, int64), int(first(k), int64), x, y)
          call bessel_yn_ns(int(m, int64), int(first(k), int64), x, z)
          if (any(abs([y(m + 1), z(m + 1)] - 7) > 0)) wrong = wrong + 1
          do n = first(k), first(k) + m - 1
            call compare_order('J', n, x, y(n - first(k) + 1), bessel_jn(n, real(x, qp)))
            call compare_order('Y', n, x, z(n - first(k) + 1), bessel_yn(n, real(x, qp)))
          end do
        end do
      end do
    end do
    call bessel_jn_ns(6_int64, 2_int64, -5.0_dp, y)
    call bessel_jn_ns(6_int64, 2_int64, 5.0_dp, z)
    if (any(abs(y(1:6) - z(1:6)*[1, -1, 1, -1, 1, -1]) > 0)) wrong = wrong + 1
  end subroutine check_rows

  subroutine compare_order(name, n, x, y, exact)
    character(len=1), intent(in) :: name
    integer, intent(in) :: n
    real(dp), intent(in) :: x, y
    real(qp), intent(in) :: exact
    if (abs(exact) > huge(y) .and. abs(y) > huge(y)) return
    if (abs(y - exact) <= limit*spacing(real(exact, dp))) return
    wrong = wrong + 1
    if (wrong < 20) print *, name, n, x, y, real(exact, dp)
  end subroutine compare_order

  function value_of(f, x) result(y)
    integer, intent(in) :: f
    real(dp), intent(in) :: x
    real(dp) :: y
    real(qp) :: exact
    call evaluate(f, x, y, exact)
    y = sign(1.0_dp, real(exact, dp))
  end function value_of

  subroutine compare(f, x)
    integer, intent(in) :: f
    real(dp), intent(in) :: x
    real(dp) :: y, error
    real(qp) :: exact
    call evaluate(f, x, y, exact)
    error = real(abs(y - exact)/spacing(real(exact, dp)), dp)
    if (error <= limit .or. abs(y - exact) <= rest) return           ! also not if it is no number
    wrong = wrong + 1
    if (wrong < 20) print *, names(f), x, y, error
  end subroutine compare

  subroutine check_rare()
    real(dp) :: places(9), y, expected
    real(qp) :: exact
    integer :: f, i
    places = [ieee_value(1.0_dp, ieee_quiet_nan), ieee_value(1.0_dp, ieee_positive_inf), 0.0_dp, -0.0_dp, 1.0e-310_dp, &
              1.0e-20_dp, 1.0_dp, 180.0_dp, 1.0e13_dp]
    do f = 1, size(names)
      do i = 1, size(places)
        call evaluate(f, places(i), y, exact)
        expected = real(exact, dp)
        if (ieee_is_nan(expected) .and. ieee_is_nan(y)) cycle
        if (abs(y) > huge(y) .and. abs(expected) > huge(y)) cycle
        if (abs(y - expected) <= spacing(expected)) cycle
        wrong = wrong + 1
        print *, names(f), places(i), y, expected
      end do
    end do
  end subroutine check_rare

  subroutine evaluate(f, x, y, exact)
    integer, intent(in) :: f
    real(dp), intent(in) :: x
    real(dp), intent(out) :: y
    real(qp), intent(out) :: exact
    select case (f)
    case (f_gamma)
      y = gamma_r8(x)
      exact = gamma(real(x, qp))
    case (f_log_gamma)
      y = log_gamma_r8(x)
      exact = log_gamma(real(x, qp))
    case (f_j0)
      y = bessel_j0_r8(x)
      exact = bessel_j0(real(x, qp))
    case (f_j1)
      y = bessel_j1_r8(x)
      exact = bessel_j1(real(x, qp))
    case (f_y0)
      y = bessel_y0_r8(x)
      exact = bessel_y0(real(x, qp))
    case default
      y = bessel_y1_r8(x)
      exact = bessel_y1(real(x, qp))
    end select
  end subroutine evaluate

end program test_special
