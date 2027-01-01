!> gamma, log_gamma and the functions of Bessel for real64. Each error is below 1 unit in the last place, see test/test_special.f90.
!>
!> Near the zeros and the poles the functions are polynomials of degree 9, one for each piece of the axis, with the coefficients of
!> tools/make_piece_tables.f90. Beyond, formulas for large arguments hold. Intermediate results are sums of two reals high + low,
!> whose low part is small only after the subroutine order. Where such a sum has too few digits, the result comes from
!> fortrt_mathematics, which has many.
module fortrt_special
  use, intrinsic :: iso_fortran_env, only: int64, real64
  use fortrt_ieee, only: fused => ieee_fma_r8
  use fortrt_mathematics, only: exact_gamma => gamma_r8, exact_log_gamma => log_gamma_r8, &
                                exact_j0 => bessel_j0_r8, exact_j1 => bessel_j1_r8, exact_y0 => bessel_y0_r8, &
                                exact_y1 => bessel_y1_r8, exact_jn => bessel_jn_i8, exact_yn => bessel_yn_i8
  use fortrt_fast_tables, only: pow_table, exp_table
  use fortrt_piece_tables, only: gamma_table, log_gamma_table, j0_table, j1_table, y0_table, y1_table
  implicit none
  private
  public :: outer_erfc, gamma_r8, log_gamma_r8, bessel_j0_r8, bessel_j1_r8, bessel_y0_r8, bessel_y1_r8, &
            bessel_jn_i8, bessel_yn_i8, bessel_jn_ns, bessel_yn_ns

  integer, parameter :: dp = real64
  integer, parameter :: entry_size = 13
  real(dp), parameter :: to_integer = 6755399441055744.0_dp          ! adding it rounds to an integer, which is then in the last bits
  integer(int64), parameter :: exponent_of_1 = shiftl(1023_int64, 52), fraction = shiftl(1_int64, 52) - 1
  integer(int64), parameter :: first_of_table = int(z'3FE6000000000000', int64) + shiftl(1_int64, 44)
  real(dp), parameter :: pi = 3.141592653589793_dp, pi_low = 1.2246467991473532e-16_dp
  real(dp), parameter :: half_pi = 1.5707963267948966_dp, half_pi_low = 6.123233995736766e-17_dp
  real(dp), parameter :: quarter_pi = 0.7853981633974483_dp, quarter_pi_low = 3.061616997868383e-17_dp
  real(dp), parameter :: half_log_2_pi = 0.9189385332046728_dp, half_log_2_pi_low = -3.8782941580672414e-17_dp
  real(dp), parameter :: root_2_by_pi = 0.7978845608028654_dp, root_2_by_pi_low = -4.98465440455546e-17_dp
  real(dp), parameter :: two_by_pi = 0.6366197723675814_dp, two_by_pi_low = -3.935735335036497e-17_dp
  real(dp), parameter :: per_root_pi = 0.5641895835477563_dp, per_root_pi_low = 7.66772980658294e-18_dp        ! 1/sqrt(pi)
  real(dp), parameter :: euler = 0.5772156649015329_dp
  integer(int64), parameter :: most_steps = 1000000, shortened = 1000, most_orders = 16
  real(dp), parameter :: last_piece = 40, largest_angle = 1.0e12_dp, half_e = 1.3591409142295225_dp, clearly = 0.015625_dp, &
                         near_zero = 2.44140625e-4_dp

contains

  ! ------ The gamma function

  pure elemental function gamma_r8(x) result(y)
    real(dp), intent(in) :: x
    real(dp) :: y
    real(dp) :: a, high, low, s, s_low, q, r
    if (x >= 1 .and. x < 8) then
      call gamma_piece(x, 0.0_dp, high, low)
      y = high + low
    else if (x >= 8 .and. x < 171.7_dp) then
      call stirling(x, high, low)
      call exponential(high, low, q, r)
      y = q + r
    else if (x < 1 .and. x > 1.0e-17_dp) then        ! gamma(1 + x)/x
      call gamma_piece(1.0_dp, x, high, low)
      call divide(high, low, x, 0.0_dp, q, r)
      y = q + r
    else if (x < -1.0e-17_dp .and. x > -170) then    ! -pi/(a sin(pi a) gamma(a))
      a = -x
      r = anint(a)
      if (abs(a - r) <= 0) then
        y = exact_gamma(x)
        return
      end if
      call sine_of_turns(a, s, s_low)
      if (a < 1) then                                ! a gamma(a) = gamma(1 + a)
        call gamma_piece(1.0_dp, a, high, low)
      else
        call multiply(s, s_low, a, 0.0_dp, q, r)
        s = q
        s_low = r
        if (a < 8) then
          call gamma_piece(a, 0.0_dp, high, low)
        else
          call stirling(a, high, low)
          call exponential(high, low, q, r)
          high = q
          low = r
        end if
      end if
      call order(high, low)
      call multiply(s, s_low, high, low, q, r)
      call divide(-pi, -pi_low, q, r, high, low)
      y = high + low
    else
      y = exact_gamma(x)
    end if
  end function gamma_r8

  pure elemental function log_gamma_r8(x) result(y)
    real(dp), intent(in) :: x
    real(dp) :: y
    real(dp) :: a, high, low, s, s_low, q, r
    if (x >= 0.5_dp .and. x < 8) then
      call log_gamma_piece(x, 0.0_dp, high, low)
      y = high + low
    else if (x >= 8 .and. x < 1.0e15_dp) then
      call stirling(x, high, low)
      y = high + low
    else if (x < 0.5_dp .and. x > 1.0e-300_dp) then  ! log_gamma(1 + x) - log(x)
      call log_gamma_piece(1.0_dp, x, high, low)
      call logarithm(x, q, r)
      call add(-q, -r, high, low, s, s_low)
      y = s + s_low
    else if (x < -1.0e-17_dp .and. x > -1.0e15_dp) then              ! log(pi/(a sin(pi a))) - log_gamma(a)
      a = -x
      r = anint(a)
      if (abs(a - r) <= 0) then
        y = exact_log_gamma(x)
        return
      end if
      call sine_of_turns(a, s, s_low)
      s_low = sign(1.0_dp, s)*s_low
      s = abs(s)
      if (a < 0.5_dp) then                           ! log(a) + log_gamma(a) = log_gamma(1 + a)
        call log_gamma_piece(1.0_dp, a, high, low)
      else
        call multiply(s, s_low, a, 0.0_dp, q, r)
        s = q
        s_low = r
        if (a < 8) then
          call log_gamma_piece(a, 0.0_dp, high, low)
        else
          call stirling(a, high, low)
        end if
      end if
      call divide(pi, pi_low, s, s_low, q, r)
      call logarithm(q, s, s_low)
      call add(s, s_low + r/q, -high, -low, q, r)
      y = q + r
      if (abs(y) < 0.25_dp) y = exact_log_gamma(x)          ! near a zero
    else
      y = exact_log_gamma(x)
    end if
  end function log_gamma_r8

  ! gamma(x + more): x is 1 or more is 0
  pure subroutine gamma_piece(x, more, high, low)
    real(dp), intent(in) :: x, more
    real(dp), intent(out) :: high, low
    integer(int64) :: i
    i = shiftr(transfer(x + more, 0_int64) + shiftl(1_int64, 46), 47) - 1023*32
    call take_piece(gamma_table(:, i), (x - gamma_table(1, i)) + more, high, low)
  end subroutine gamma_piece

  pure subroutine log_gamma_piece(x, more, high, low)
    real(dp), intent(in) :: x, more
    real(dp), intent(out) :: high, low
    integer(int64) :: i
    i = shiftr(transfer(x + more, 0_int64) + shiftl(1_int64, 46), 47) - 1022*32
    call take_piece(log_gamma_table(:, i), (x - log_gamma_table(1, i)) + more, high, low)
  end subroutine log_gamma_piece

  pure subroutine take_piece(c, t, high, low)        ! with the entry c, at the distance t from its centre
    real(dp), intent(in) :: c(entry_size), t
    real(dp), intent(out) :: high, low
    real(dp) :: s, square, p, v
    square = t*t
    p = ((c(6) + t*c(7)) + square*(c(8) + t*c(9))) + (square*square)*((c(10) + t*c(11)) + square*(c(12) + t*c(13)))
    s = c(4)*t
    high = c(2) + s
    v = high - c(2)
    low = ((c(2) - (high - v)) + (s - v)) + (fused(c(4), t, -s) + (c(3) + t*(c(5) + t*p)))
  end subroutine take_piece

  ! log(gamma(x)) for 8 <= x < 1e15: (x - 1/2) log(x) - x + log(2 pi)/2 and a series in 1/x
  pure subroutine stirling(x, high, low)
    real(dp), intent(in) :: x
    real(dp), intent(out) :: high, low
    real(dp) :: a, b, c, d, u, v, fourth, rest
    call logarithm(x, a, b)
    call multiply(a, b, x - 0.5_dp, 0.0_dp, c, d)
    u = 1/x
    v = u*u
    fourth = v*v
    rest = u*(8.3333333333333329e-02_dp + v*(((-2.7777777777777779e-03_dp + v*7.9365079365006984e-04_dp) + &
                                              fourth*(-5.9523809426003467e-04_dp + v*8.4175033571659401e-04_dp)) + &
                                             (fourth*fourth)*((-1.9173974226026388e-03_dp + v*6.3920473740349294e-03_dp) + &
                                                              fourth*(-2.8099069391018465e-02_dp + v*1.1589197685687651e-01_dp))))
    a = c - x                                        ! c > x
    b = ((c - a) - x) + d
    high = a + half_log_2_pi
    low = ((a - high) + half_log_2_pi) + (b + (half_log_2_pi_low + rest))
    call order(high, low)
  end subroutine stirling

  ! ------ The functions of Bessel

  pure elemental function bessel_j0_r8(x) result(y)
    real(dp), intent(in) :: x
    real(dp) :: y
    real(dp) :: a, high, low
    real(dp) :: base(6)
    integer(int64) :: turn
    integer :: i
    a = abs(x)
    if (a < last_piece) then
      i = int(4*a)
      call take_piece(j0_table(:, i), a - j0_table(1, i), high, low)
      y = high + low
    else
      call find_base(a, base, turn)
      call wave_0(base, .false., turn, .false., high, low)
      y = high + low
      if (.not. (a < largest_angle .and. y*y*a > near_zero*near_zero)) y = exact_j0(a)
    end if
  end function bessel_j0_r8

  pure elemental function bessel_j1_r8(x) result(y)
    real(dp), intent(in) :: x
    real(dp) :: y
    real(dp) :: a, high, low
    real(dp) :: base(6)
    integer(int64) :: turn
    integer :: i
    a = abs(x)
    if (a < last_piece) then
      i = int(4*a)
      call take_piece(j1_table(:, i), a - j1_table(1, i), high, low)
      y = high + low
      if (a < 1.0e-300_dp) y = exact_j1(a)
    else
      call find_base(a, base, turn)
      call wave_1(base, .false., turn, .false., high, low)
      y = high + low
      if (.not. (a < largest_angle .and. y*y*a > near_zero*near_zero)) y = exact_j1(a)
    end if
    y = sign(1.0_dp, x)*y
  end function bessel_j1_r8

  pure elemental function bessel_y0_r8(x) result(y)
    real(dp), intent(in) :: x
    real(dp) :: y
    real(dp) :: high, low
    real(dp) :: base(6)
    integer(int64) :: i, turn
    if (x >= 0.5_dp .and. x < last_piece) then
      i = piece_of_y(x)
      call take_piece(y0_table(:, i), x - y0_table(1, i), high, low)
      y = high + low
    else if (x < 0.5_dp .and. x > 1.0e-300_dp) then
      call small_y0(x, high, low)
      y = high + low
    else if (x >= last_piece) then
      call find_base(x, base, turn)
      call wave_0(base, .true., turn, .false., high, low)
      y = high + low
      if (.not. (x < largest_angle .and. y*y*x > near_zero*near_zero)) y = exact_y0(x)
    else
      y = exact_y0(x)
    end if
  end function bessel_y0_r8

  pure elemental function bessel_y1_r8(x) result(y)
    real(dp), intent(in) :: x
    real(dp) :: y
    real(dp) :: high, low
    real(dp) :: base(6)
    integer(int64) :: i, turn
    if (x >= 0.5_dp .and. x < last_piece) then
      i = piece_of_y(x)
      call take_piece(y1_table(:, i), x - y1_table(1, i), high, low)
      y = high + low
    else if (x < 0.5_dp .and. x > 1.0e-300_dp) then
      call small_y1(x, high, low)
      y = high + low
    else if (x >= last_piece) then
      call find_base(x, base, turn)
      call wave_1(base, .true., turn, .false., high, low)
      y = high + low
      if (.not. (x < largest_angle .and. y*y*x > near_zero*near_zero)) y = exact_y1(x)
    else
      y = exact_y1(x)
    end if
  end function bessel_y1_r8

  ! 2/pi ((log(x/2) + euler) J_0(x) + q - 3/2 q**2/4 + ...), q = x**2/4
  pure subroutine small_y0(x, high, low)
    real(dp), intent(in) :: x
    real(dp), intent(out) :: high, low
    real(dp) :: q, a, b, j, j_low, c, d
    q = 0.25_dp*(x*x)
    call logarithm(0.5_dp*x, a, b)
    high = a + euler
    low = ((a - high) + euler) + (b - 4.942915152430645e-18_dp)
    j = 1 - q
    j_low = ((1 - j) - q) + (q*q)*(0.25_dp + q*(-2.7777777777777776e-02_dp + q*(1.736111111111111e-03_dp + &
                                   q*(-6.944444444444444e-05_dp + q*(1.9290123456790124e-06_dp - q*3.936759889140842e-08_dp)))))
    call multiply(high, low, j, j_low, c, d)
    d = d + q*(1 + q*(-0.375_dp + q*(5.092592592592592e-02_dp + q*(-3.6168981481481482e-03_dp + q*(1.585648148148148e-04_dp + &
                                   q*(-4.726080246913580e-06_dp + q*1.0207455998229469e-07_dp))))))
    call multiply(c, d, two_by_pi, two_by_pi_low, high, low)
  end subroutine small_y0

  ! 2/pi (-1/x + log(x/2) J_1(x) - x/4 (...))
  pure subroutine small_y1(x, high, low)
    real(dp), intent(in) :: x
    real(dp), intent(out) :: high, low
    real(dp) :: q, a, b, rest
    q = 0.25_dp*(x*x)
    call logarithm(0.5_dp*x, a, b)
    rest = (0.5_dp*x)*(((a + euler) + (b - 0.5_dp)) + q*( &
           -0.5_dp*(a + euler) + 0.625_dp + q*( &
           8.333333333333333e-02_dp*(a + euler) - 1.388888888888889e-01_dp + q*( &
           -6.944444444444444e-03_dp*(a + euler) + 1.3599537037037037e-02_dp + q*( &
           3.472222222222222e-04_dp*(a + euler) - 7.581018518518518e-04_dp + q*( &
           -1.1574074074074073e-05_dp*(a + euler) + 2.7391975308641976e-05_dp + q*( &
           2.7557319223985893e-07_dp*(a + euler) - 6.948381204333586e-07_dp)))))))
    call divide(-1.0_dp, rest*x, x, 0.0_dp, a, b)
    call multiply(a, b, two_by_pi, two_by_pi_low, high, low)
  end subroutine small_y1

  pure function piece_of_y(x) result(i)              ! 16 for each power of 2 up to 4, then quarters
    real(dp), intent(in) :: x
    integer(int64) :: i
    if (x < 4) then
      i = shiftr(transfer(x, 0_int64), 48) - 1022*16
    else
      i = int(4*x, int64) + 32
    end if
  end function piece_of_y

  !> J_n(x) for n > 1. Up to n = x the recurrence J_(k+1) = 2k/x J_k - J_(k-1) is stable upwards, beyond it only downwards
  pure elemental function bessel_jn_i8(n, x) result(y)
    integer(int64), intent(in) :: n
    real(dp), intent(in) :: x
    real(dp) :: y
    real(dp) :: a, j0(2), j1(2), one(1)
    logical :: is_sure(1)
    a = abs(x)
    if (n == 0) then
      y = bessel_j0_r8(x)
      return
    else if (n == 1) then
      y = bessel_j1_r8(x)
      return
    else if (n < 0 .or. n > most_steps .or. .not. (a > 1.0e-100_dp .and. a < largest_angle)) then
      y = exact_jn(n, x)
      return
    end if
    if (n <= a) then
      is_sure = .false.
      if (n < shortened) then                        ! the error grows with n, beyond this too much for most numbers
        call first_orders(a, .false., j0, j1)
        call go_up(n, a, j0, j1, clearly*(1 + 0.0625_dp*n), one, is_sure)
      end if
      if (.not. is_sure(1)) then
        call better_orders(a, .false., j0, j1)
        call go_up(n, a, j0, j1, near_zero, one, is_sure)
      end if
    else if (n <= 20 .and. 2*a*a < real(n + 1, dp)) then
      call sum_powers(n, a, one(1))
      is_sure = one(1) > 1.0e-290_dp
    else
      call first_orders(a, .false., j0, j1)
      call go_down(n, a, j0, j1, one, is_sure)
    end if
    y = one(1)
    if (.not. is_sure(1)) then
      if (n*log(a*half_e/n) < -746) then             ! below the smallest number
        y = tiny(y)*tiny(y)
      else
        y = exact_jn(n, a)
      end if
    end if
    if (x < 0 .and. iand(n, 1_int64) == 1) y = -y
  end function bessel_jn_i8

  pure elemental function bessel_yn_i8(n, x) result(y)
    integer(int64), intent(in) :: n
    real(dp), intent(in) :: x
    real(dp) :: y
    real(dp) :: y0(2), y1(2), one(1)
    logical :: is_sure(1)
    if (n == 0) then
      y = bessel_y0_r8(x)
      return
    else if (n == 1) then
      y = bessel_y1_r8(x)
      return
    else if (n < 0 .or. n > most_steps .or. .not. (x > 1.0e-100_dp .and. x < largest_angle)) then
      y = exact_yn(n, x)
      return
    end if
    call first_orders(x, .true., y0, y1)
    call go_up(n, x, y0, y1, clearly*(1 + 0.0625_dp*n), one, is_sure)
    if (.not. is_sure(1) .and. abs(one(1)) < 1) then
      call better_orders(x, .true., y0, y1)
      call go_up(n, x, y0, y1, near_zero, one, is_sure)
    end if
    y = one(1)
    if (.not. is_sure(1)) then
      if (n*log(x*half_e/n) < -730) then             ! beyond the largest number
        y = -huge(y)*(1/x)*n
        y = y*huge(y)
      else
        y = exact_yn(n, x)
      end if
    end if
  end function bessel_yn_i8

  pure subroutine bessel_jn_ns(count, first, x, y)             ! J_n(x) for n = first, first + 1, ...
    integer(int64), intent(in) :: count, first
    real(dp), intent(in) :: x
    real(dp), intent(out) :: y(*)
    call take_orders(count, first, x, .false., y)
  end subroutine bessel_jn_ns

  pure subroutine bessel_yn_ns(count, first, x, y)
    integer(int64), intent(in) :: count, first
    real(dp), intent(in) :: x
    real(dp), intent(out) :: y(*)
    call take_orders(count, first, x, .true., y)
  end subroutine bessel_yn_ns

  pure subroutine take_orders(count, first, x, is_second, y)
    integer(int64), intent(in) :: count, first
    real(dp), intent(in) :: x
    logical, intent(in) :: is_second
    real(dp), intent(out) :: y(count)
    integer(int64) :: i, m
    i = 1
    do while (i <= count)
      m = min(count - i + 1, most_orders)
      call some_orders(first + i - 1, m, x, is_second, y(i:i + m - 1))
      i = i + m
    end do
  end subroutine take_orders

  pure subroutine some_orders(first, count, x, is_second, y)       ! with one way up and one way down for all of them
    integer(int64), intent(in) :: first, count
    real(dp), intent(in) :: x
    logical, intent(in) :: is_second
    real(dp), intent(out) :: y(count)
    real(dp) :: a, f0(2), f1(2), part
    logical :: is_sure(count)
    integer(int64) :: i, low, high, last
    is_sure = .false.
    a = abs(x)
    if (is_second) a = x
    last = first + count - 1
    low = max(1_int64, 3 - first)                    ! of order 2
    if (low < count .and. first > -most_steps .and. last <= most_steps .and. a > 1.0e-100_dp .and. a < largest_angle &
        .and. (is_second .or. last > 20 .or. 2*a*a >= real(last + 1, dp))) then
      high = count                                   ! the last one on the way up
      if (.not. is_second .and. a < last) high = int(a, int64) - first + 1
      part = clearly*(1 + 0.0625_dp*min(last, first + high - 1))
      if (is_second .or. high < low .or. last < shortened) then
        call first_orders(a, is_second, f0, f1)
      else
        call better_orders(a, is_second, f0, f1)
        part = near_zero
      end if
      if (high >= low) call go_up(first + low - 1, a, f0, f1, part, y(low:high), is_sure(low:high))
      low = max(low, high + 1)
      if (low <= count) call go_down(first + low - 1, a, f0, f1, y(low:count), is_sure(low:count))
    end if
    do i = 1, count
      if (.not. is_sure(i)) then
        if (is_second) then
          y(i) = bessel_yn_i8(first + i - 1, x)
        else
          y(i) = bessel_jn_i8(first + i - 1, x)
        end if
      else if (x < 0 .and. iand(first + i - 1, 1_int64) == 1) then
        y(i) = -y(i)
      end if
    end do
  end subroutine some_orders

  pure subroutine first_orders(x, is_second, f0, f1)               ! of J or Y
    real(dp), intent(in) :: x
    logical, intent(in) :: is_second
    real(dp), intent(out) :: f0(2), f1(2)
    integer(int64) :: i
    if (x >= last_piece) then
      call waves(x, is_second, .false., f0, f1)
    else if (.not. is_second) then
      i = int(4*x, int64)
      call take_piece(j0_table(:, i), x - j0_table(1, i), f0(1), f0(2))
      call take_piece(j1_table(:, i), x - j1_table(1, i), f1(1), f1(2))
    else if (x >= 0.5_dp) then
      i = piece_of_y(x)
      call take_piece(y0_table(:, i), x - y0_table(1, i), f0(1), f0(2))
      call take_piece(y1_table(:, i), x - y1_table(1, i), f1(1), f1(2))
    else
      call small_y0(x, f0(1), f0(2))
      call small_y1(x, f1(1), f1(2))
    end if
    call order(f0(1), f0(2))
    call order(f1(1), f1(2))
  end subroutine first_orders

  pure subroutine better_orders(x, is_second, f0, f1)              ! for orders near a zero
    real(dp), intent(in) :: x
    logical, intent(in) :: is_second
    real(dp), intent(out) :: f0(2), f1(2)
    if (x < last_piece) then
      call summed_orders(x, is_second, f0, f1)
    else
      call waves(x, is_second, .true., f0, f1)
    end if
  end subroutine better_orders

  pure subroutine waves(x, is_second, is_long, f0, f1)
    real(dp), intent(in) :: x
    logical, intent(in) :: is_second, is_long
    real(dp), intent(out) :: f0(2), f1(2)
    real(dp) :: base(6)
    integer(int64) :: turn
    call find_base(x, base, turn)
    call wave_0(base, is_second, turn, is_long, f0(1), f0(2))
    call wave_1(base, is_second, turn, is_long, f1(1), f1(2))
  end subroutine waves

  ! (x/2)**n/n! (1 - q/(n + 1) (1 - q/(2 (n + 2)) (1 - ...))), q = x**2/4 < (n + 1)/8
  pure subroutine sum_powers(n, x, y)
    integer(int64), intent(in) :: n
    real(dp), intent(in) :: x
    real(dp), intent(out) :: y
    real(dp) :: q, t, a, a_low, c, c_low, f
    integer(int64) :: k
    q = 0.25_dp*(x*x)
    t = 0
    do k = 9, 1, -1
      t = (q*(1 - t))/real(k*(n + k), dp)
    end do
    a = 1 - t
    a_low = (1 - a) - t
    f = 1                                            ! n! is exact up to 22!
    do k = 1, n
      call multiply(a, a_low, 0.5_dp*x, 0.0_dp, c, c_low)
      a = c
      a_low = c_low
      f = f*real(k, dp)
    end do
    call divide(a, a_low, f, 0.0_dp, c, c_low)
    y = c + c_low
  end subroutine sum_powers

  pure subroutine go_up(n, x, f0, f1, part, y, is_sure)
    integer(int64), intent(in) :: n
    real(dp), intent(in) :: x, f0(2), f1(2), part
    real(dp), intent(out) :: y(:)                     ! of the orders n, n + 1, ...
    logical, intent(out) :: is_sure(:)
    real(dp) :: u, u_low, a, a_low, b, b_low, c, c_low
    integer(int64) :: k
    call divide(2.0_dp, 0.0_dp, x, 0.0_dp, u, u_low)
    a = f0(1)
    a_low = f0(2)
    b = f1(1)
    b_low = f1(2)
    do k = 1, n - 1
      call next_order(real(k, dp), u, u_low, b, b_low, a, a_low, c, c_low)
      a = b
      a_low = b_low
      b = c
      b_low = c_low
    end do
    do k = 1, size(y, kind=int64)
      y(k) = b + b_low
      is_sure(k) = abs(y(k)) > part*abs(a) .and. abs(y(k)) < 1.0e290_dp
      if (k == size(y)) exit
      call next_order(real(n + k - 1, dp), u, u_low, b, b_low, a, a_low, c, c_low)
      a = b
      a_low = b_low
      b = c
      b_low = c_low
    end do
  end subroutine go_up

  pure subroutine next_order(k, u, u_low, b, b_low, a, a_low, c, c_low)               ! c = k u b - a. The low parts grow slowly
    real(dp), intent(in) :: k, u, u_low, b, b_low, a, a_low
    real(dp), intent(out) :: c, c_low
    real(dp) :: q, q_low, p, v, rest
    q = k*u
    q_low = fused(k, u, -q) + k*u_low
    p = q*b
    c = p - a
    v = c - p
    rest = (((p - (c - v)) - (a + v)) + (fused(q, b, -p) + q_low*b)) - a_low
    c_low = fused(q, b_low, rest)                    ! last, because the next step waits for it
  end subroutine next_order

  ! From an order so high that its function is nearly 0 down to the larger one of J_0 and J_1, which then gives the factor
  pure subroutine go_down(n, x, j0, j1, y, is_sure)
    integer(int64), intent(in) :: n
    real(dp), intent(in) :: x, j0(2), j1(2)
    real(dp), intent(out) :: y(:)                     ! of the orders n, n + 1, ...
    logical, intent(out) :: is_sure(:)
    real(dp) :: u, u_low, a, a_low, b, b_low, c, c_low, f(size(y)), f_low(size(y))
    integer(int64) :: k, i, last
    call divide(2.0_dp, 0.0_dp, x, 0.0_dp, u, u_low)
    a = 0
    b = 1
    last = n + size(y) - 1
    k = last
    do while (b < 3.0e19_dp)                         ! 2**65
      c = (k*u)*b - a
      a = b
      b = c
      k = k + 1
    end do
    a = 0
    a_low = 0
    b = 1.0e-200_dp
    b_low = 0
    f = 0
    f_low = 0
    do k = k, 1, -1                                  ! b has the order k
      if (k >= n .and. k <= last) then
        f(k - n + 1) = b
        f_low(k - n + 1) = b_low
      end if
      call next_order(real(k, dp), u, u_low, b, b_low, a, a_low, c, c_low)
      a = b
      a_low = b_low
      b = c
      b_low = c_low
      if (abs(b) > 1.0e200_dp) then
        a = a*1.0e-200_dp
        a_low = a_low*1.0e-200_dp
        b = b*1.0e-200_dp
        b_low = b_low*1.0e-200_dp
        f = f*1.0e-200_dp
        f_low = f_low*1.0e-200_dp
      end if
    end do
    call order(a, a_low)
    call order(b, b_low)
    if (abs(j0(1)) > abs(j1(1))) then
      call divide(j0(1), j0(2), b, b_low, c, c_low)
    else
      call divide(j1(1), j1(2), a, a_low, c, c_low)
    end if
    c = c*2.0_dp**200                                ! so that the low parts of the smallest products have all digits
    c_low = c_low*2.0_dp**200
    do i = 1, size(y, kind=int64)
      call order(f(i), f_low(i))
      call multiply(f(i), f_low(i), c, c_low, a, a_low)
      y(i) = (a + a_low)*2.0_dp**(-200)
      is_sure(i) = abs(f(i)) > 1.0e-250_dp .and. abs(y(i)) > tiny(y)
    end do
  end subroutine go_down

  ! J_0 and J_1 or Y_0 and Y_1 with about 64 digits of base 2 behind those of the largest value, for x < last_piece:
  ! 1 = J_0 + 2 (J_2 + J_4 + ...) gives the factor, and the series of Neumann
  ! pi/2 Y_0 = (log(x/2) + euler) J_0 + 2 (J_2 - J_4/2 + J_6/3 - ...),
  ! pi/2 Y_1 = (log(x/2) + euler - 1) J_1 - J_0/x + 3/2 J_3 - 5/6 J_5 + 7/12 J_7 - ...
  pure subroutine summed_orders(x, is_second, f0, f1)
    real(dp), intent(in) :: x
    logical, intent(in) :: is_second
    real(dp), intent(out) :: f0(2), f1(2)
    real(dp), parameter :: euler_low = -4.942915152430645e-18_dp
    real(dp) :: u(2), a(2), b(2), c(2), d(2), all(2), even(2), odd(2), half
    integer(int64) :: k
    call divide(2.0_dp, 0.0_dp, x, 0.0_dp, u(1), u(2))
    a(1) = 0
    b(1) = 1
    k = int(x, int64) + 1
    do while (b(1) < 1.0e33_dp)
      c(1) = (k*u(1))*b(1) - a(1)
      a(1) = b(1)
      b(1) = c(1)
      k = k + 1
    end do
    a = 0
    b = [1.0e-100_dp, 0.0_dp]
    all = 0
    even = 0
    odd = 0
    do k = k, 1, -1
      half = real(k/2, dp)
      if (iand(k, 1_int64) == 0) then
        call add(all(1), all(2), 2*b(1), 2*b(2), c(1), c(2))
        all = c
        if (is_second) then
          call divide(b(1), b(2), merge(half, -half, iand(k, 2_int64) /= 0), 0.0_dp, d(1), d(2))
          call add(even(1), even(2), d(1), d(2), c(1), c(2))
          even = c
        end if
      else if (is_second .and. k > 1) then
        call multiply(b(1), b(2), real(k, dp), 0.0_dp, c(1), c(2))
        half = half*(half + 1)
        call divide(c(1), c(2), merge(half, -half, iand(k, 2_int64) /= 0), 0.0_dp, d(1), d(2))
        call add(odd(1), odd(2), d(1), d(2), c(1), c(2))
        odd = c
      end if
      call next_order(real(k, dp), u(1), u(2), b(1), b(2), a(1), a(2), c(1), c(2))
      a = b
      b = c
    end do
    call order(a(1), a(2))
    call order(b(1), b(2))
    call add(all(1), all(2), b(1), b(2), c(1), c(2))
    all = c
    call divide(b(1), b(2), all(1), all(2), f0(1), f0(2))
    call divide(a(1), a(2), all(1), all(2), f1(1), f1(2))
    if (.not. is_second) return
    call divide(2*even(1), 2*even(2), all(1), all(2), a(1), a(2))
    call divide(odd(1), odd(2), all(1), all(2), b(1), b(2))
    call multiply(f0(1), f0(2), -0.5_dp*u(1), -0.5_dp*u(2), odd(1), odd(2))
    call logarithm(0.5_dp*x, c(1), c(2))
    call add(c(1), c(2), euler, euler_low, d(1), d(2))
    call multiply(d(1), d(2), f0(1), f0(2), c(1), c(2))
    call add(c(1), c(2), a(1), a(2), even(1), even(2))
    call multiply(even(1), even(2), two_by_pi, two_by_pi_low, f0(1), f0(2))
    call add(d(1), d(2), -1.0_dp, 0.0_dp, c(1), c(2))
    call multiply(c(1), c(2), f1(1), f1(2), d(1), d(2))
    call add(d(1), d(2), b(1), b(2), c(1), c(2))
    call add(c(1), c(2), odd(1), odd(2), d(1), d(2))
    call multiply(d(1), d(2), two_by_pi, two_by_pi_low, f1(1), f1(2))
  end subroutine summed_orders

  ! J_0(x) = sqrt(2/(pi x)) m cos(x - pi/4 + p/x), and Y_0 has the sine, which is the cosine a quarter of a turn later.
  ! m and p are series in 1/x**2
  pure subroutine wave_0(base, is_second, turn, is_long, high, low)
    real(dp), intent(in) :: base(6)
    logical, intent(in) :: is_second, is_long
    integer(int64), intent(in) :: turn
    real(dp), intent(out) :: high, low
    real(dp) :: v, m, p, w
    integer(int64) :: quarters
    v = base(1)*base(1)
    w = v*v
    m = v*(((-4.9867785050179081e-02_dp + v*8.2593518988914497e-02_dp) + w*(-4.3312897977339537e-01_dp + &
           v*4.6665672957898243e+00_dp)) + (w*w)*((-8.5244432429852495e+01_dp + v*2.3284456741730846e+03_dp) - &
           w*7.2086926054339419e+04_dp))
    p = v*(((6.5104166666666671e-02_dp - v*2.0957031249999480e-01_dp) + w*(1.6380658829976324e+00_dp - &
           v*2.3475127092429673e+01_dp)) + (w*w)*((5.3563819937275207e+02_dp - v*1.7832641415069349e+04_dp) + &
           w*((8.1121089660351572e+05_dp - v*4.5281926739796773e+07_dp) + w*2.1456153941807191e+09_dp)))
    quarters = turn + 1
    if (is_second) quarters = turn
    call wave(base, quarters, m, -0.125_dp, p, is_long, high, low)
  end subroutine wave_0

  pure subroutine wave_1(base, is_second, turn, is_long, high, low)                 ! J_1 with the sine, and Y_1 with minus the cosine
    real(dp), intent(in) :: base(6)
    logical, intent(in) :: is_second, is_long
    integer(int64), intent(in) :: turn
    real(dp), intent(out) :: high, low
    real(dp) :: v, m, p, w
    integer(int64) :: quarters
    v = base(1)*base(1)
    w = v*v
    m = v*(((1.4960335515053724e-01_dp - v*1.5427845999848272e-01_dp) + w*(6.4253471707964260e-01_dp - &
           v*6.1755671489664277e+00_dp)) + (w*w)*((1.0588412486360993e+02_dp - v*2.7816550667546690e+03_dp) + &
           w*8.4160467234109034e+04_dp))
    p = v*(((-1.6406250000000000e-01_dp + v*3.7089843749999424e-01_dp) + w*(-2.3693978444826032e+00_dp + &
           v*3.0624011261931368e+01_dp)) + (w*w)*((-6.5918264117135880e+02_dp + v*2.1151156109517357e+04_dp) + &
           w*((-9.3820265882316604e+05_dp + v*5.1480681381045736e+07_dp) - w*2.4150394102920752e+09_dp)))
    quarters = turn
    if (is_second) quarters = turn - 1
    call wave(base, quarters, m, 0.375_dp, p, is_long, high, low)
  end subroutine wave_1

  ! 1/x, 1/sqrt(x) and x - pi/4 - turn pi/2, each as a sum of two reals
  pure subroutine find_base(x, base, turn)
    real(dp), intent(in) :: x
    real(dp), intent(out) :: base(6)
    integer(int64), intent(out) :: turn
    real(dp) :: t, k, r, u, a, a_low, s, s_low
    u = 1/x
    base(1) = u
    base(2) = fused(-u, x, 1.0_dp)*u
    r = sqrt(u)
    base(3) = r
    base(4) = (0.5_dp*r)*x*(fused(-r, r, u) + base(2))
    t = x*two_by_pi + to_integer
    turn = transfer(t, 0_int64)
    k = t - to_integer
    r = fused(-k, half_pi, x)                        ! exact, as k is an integer
    a = k*half_pi_low
    a_low = fused(k, half_pi_low, -a)
    call add(r, 0.0_dp, -quarter_pi, -quarter_pi_low, s, s_low)
    call add(s, s_low, -a, -a_low, base(5), base(6))
  end subroutine find_base

  ! high + low = (sqrt(2/pi) + m) sin(angle + (start + p)/x + turn pi/2)/sqrt(x)
  pure subroutine wave(base, turn, m, start, p, is_long, high, low)
    real(dp), intent(in) :: base(6), m, start, p
    logical, intent(in) :: is_long
    integer(int64), intent(in) :: turn
    real(dp), intent(out) :: high, low
    real(dp) :: a, a_low, s, s_low, q, q_low
    q = start*base(1)
    q_low = fused(start, base(1), -q) + (start*base(2) + p*base(1))
    call add(base(5), base(6), q, q_low, a, a_low)
    if (is_long) then
      call long_sine(a, a_low, turn, s, s_low)
    else
      call sine(a, a_low, turn, s, s_low)
    end if
    a = root_2_by_pi + m
    a_low = ((root_2_by_pi - a) + m) + root_2_by_pi_low
    call multiply(a, a_low, s, s_low, q, q_low)
    call multiply(q, q_low, base(3), base(4), high, low)
  end subroutine wave

  ! ------ The error function

  !> erfc for the arguments that erfc_r8 of fortrt_fast leaves out, not below 6: exp(-x**2)/x and a series in 1/x**2
  pure elemental function outer_erfc(x) result(y)
    real(dp), intent(in) :: x
    real(dp) :: y
    real(dp), parameter :: shift = 44.3614195558365_dp, shift_low = 1.4841899608616317e-15_dp             ! 64 log(2)
    real(dp) :: v, w, s, a, b, c, d, high, low
    if (.not. x < 27.3_dp) then
      y = 0
      if (.not. x == x) y = x + x
      return
    end if
    v = 1/(x*x)
    w = v*v
    s = v*(((-2.8209479177387814e-01_dp + v*4.2314218766081541e-01_dp) + w*(-1.0578554691483411e+00_dp + &
           v*3.7024941390715815e+00_dp)) + (w*w)*(((-1.6661222402795751e+01_dp + v*9.1636420837178250e+01_dp) + &
           w*(-5.9558870716478805e+02_dp + v*4.4618006160794630e+03_dp)) + (w*w)*(((-3.7552372928098710e+04_dp + &
           v*3.3807641123016970e+05_dp) + w*(-2.9186695661070277e+06_dp + v*1.9801673767036323e+07_dp)) - &
           (w*w)*7.2736642183086663e+07_dp)))
    a = -x*x
    b = -fused(x, x, a)
    call add(a, b, shift, shift_low, c, d)
    call exponential(c, d, high, low)
    a = per_root_pi + s
    b = ((per_root_pi - a) + s) + per_root_pi_low
    call multiply(high, low, a, b, c, d)
    call divide(c, d, x, 0.0_dp, high, low)
    y = (high + low)*5.421010862427522e-20_dp        ! 2**(-64)
  end function outer_erfc

  ! ------ Parts

  ! sin(pi a), a > 0 and no integer
  pure subroutine sine_of_turns(a, s, s_low)
    real(dp), intent(in) :: a
    real(dp), intent(out) :: s, s_low
    real(dp) :: t, r, b
    t = 2*a + to_integer
    r = a - 0.5_dp*(t - to_integer)
    b = r*pi
    call sine(b, fused(r, pi, -b) + r*pi_low, transfer(t, 0_int64), s, s_low)
  end subroutine sine_of_turns

  ! sin(a + a_low + quarters pi/2), |a| < 2
  pure subroutine sine(a, a_low, quarters, s, s_low)
    real(dp), intent(in) :: a, a_low
    integer(int64), intent(in) :: quarters
    real(dp), intent(out) :: s, s_low
    real(dp), parameter :: third = 0.16666666666666666_dp, third_low = 9.25185853854297e-18_dp         ! of 1/2
    real(dp) :: r, r_low, square, fourth, h, v
    integer(int64) :: n
    r = a
    r_low = a_low
    n = quarters
    if (abs(a) > 0.8_dp) then
      call add(a, a_low, sign(half_pi, -a), sign(half_pi_low, -a), r, r_low)
      n = n + merge(1, -1, a > 0)
    end if
    square = r*r
    fourth = square*square
    if (iand(n, 1_int64) == 0) then
      h = r*third                                    ! r**3/6 gets its rounding errors back
      v = h*square
      s = r - v
      s_low = ((r - s) - v) - (fused(h, square, -v) + (h*fused(r, r, -square) + &
              square*(fused(r, third, -h) + r*third_low))) + r_low*(1 - 0.5_dp*square) + &
              r*fourth*((8.3333333333333332e-03_dp - square*1.9841269841269841e-04_dp) + &
              fourth*((2.7557319223985893e-06_dp - square*2.5052108385441720e-08_dp) + &
                      fourth*(1.6059043836821613e-10_dp - square*7.6471637318198164e-13_dp)) + &
              (fourth*fourth)*fourth*2.8114572543455206e-15_dp)
    else
      h = 0.5_dp*square
      s = 1 - h
      v = ((1 - s) - h) - 0.5_dp*fused(r, r, -square)
      s_low = v - r*r_low + fourth*(((4.1666666666666664e-02_dp - square*1.3888888888888889e-03_dp) + &
              fourth*(2.4801587301587302e-05_dp - square*2.7557319223985888e-07_dp)) + &
              (fourth*fourth)*((2.0876756987868100e-09_dp - square*1.1470745597729725e-11_dp) + &
                               fourth*4.7794773323873853e-14_dp))
    end if
    call order(s, s_low)
    if (iand(n, 2_int64) /= 0) then
      s = -s
      s_low = -s_low
    end if
  end subroutine sine

  ! The same with about 100 digits of base 2: Taylor's series in sums of two reals
  pure subroutine long_sine(a, a_low, quarters, s, s_low)
    real(dp), intent(in) :: a, a_low
    integer(int64), intent(in) :: quarters
    real(dp), intent(out) :: s, s_low
    real(dp) :: r, r_low, square, square_low, b, b_low, c, c_low
    integer(int64) :: n, k, first
    r = a
    r_low = a_low
    n = quarters
    if (abs(a) > 0.8_dp) then
      call add(a, a_low, sign(half_pi, -a), sign(half_pi_low, -a), r, r_low)
      n = n + merge(1, -1, a > 0)
    end if
    call multiply(r, r_low, -r, -r_low, square, square_low)
    first = 1 - iand(n, 1_int64)
    b = 1
    b_low = 0
    do k = 24 + first, 2 + first, -2                 ! 1 - r**2/((k - 1) k) (1 - ...)
      call multiply(b, b_low, square, square_low, c, c_low)
      call divide(c, c_low, real((k - 1)*k, dp), 0.0_dp, b, b_low)
      call add(1.0_dp, 0.0_dp, b, b_low, c, c_low)
      b = c
      b_low = c_low
    end do
    s = b
    s_low = b_low
    if (first == 1) call multiply(b, b_low, r, r_low, s, s_low)
    if (iand(n, 2_int64) /= 0) then
      s = -s
      s_low = -s_low
    end if
  end subroutine long_sine

  ! log(x) as in power_r8_r8 of fortrt_fast
  pure subroutine logarithm(x, high, low)
    real(dp), intent(in) :: x
    real(dp), intent(out) :: high, low
    real(dp), parameter :: ln2_1 = 6.9314718036912382e-01_dp, ln2_2 = 1.9082149292705877e-10_dp
    integer(int64) :: bits, place
    real(dp) :: k, m, d, r, r_low, large, sum, half, square
    bits = transfer(x, 0_int64) + (exponent_of_1 - first_of_table)
    k = real(shiftr(bits, 52) - 1023, dp)
    place = iand(shiftr(bits, 45), 127_int64)
    m = transfer(iand(bits, fraction) + first_of_table, m)
    d = m - pow_table(1, place)
    r = d*pow_table(2, place)
    r_low = fused(d, pow_table(2, place), -r)
    large = k*ln2_1 + pow_table(3, place)
    sum = large + r
    half = -0.5_dp*r
    square = half*r
    high = sum + square
    low = ((k*ln2_2 + pow_table(4, place)) + ((large - sum) + r)) + (((sum - high) + square) + &
          (fused(half, r, -square) + (fused(-r, r_low, r_low) + &
          r*(r*r)*((3.3333333333333337e-01_dp - r*2.5000000000000000e-01_dp) + (r*r)*((1.9999999998509066e-01_dp - &
          r*1.6666666665324825e-01_dp) + (r*r)*(1.4285971704373832e-01_dp - r*1.2500231676854584e-01_dp))))))
    sum = high + low
    low = (high - sum) + low
    high = sum
  end subroutine logarithm

  pure subroutine exponential(a, a_low, high, low)   ! exp(a + a_low), |a| < 710
    real(dp), intent(in) :: a, a_low
    real(dp), intent(out) :: high, low
    real(dp), parameter :: per_part = 1.8466496523378731e+02_dp, part_1 = 5.4152123481245726e-03_dp, &
                           part_2 = 1.8117553233174215e-19_dp
    real(dp) :: t, k, r, square
    integer(int64) :: bits, place
    t = a*per_part + to_integer
    k = t - to_integer
    bits = transfer(t, 0_int64)
    place = iand(bits, 127_int64)
    r = fused(-k, part_2, fused(-k, part_1, a)) + a_low
    square = r*r
    high = transfer(transfer(exp_table(2, place), 0_int64) + shiftl(bits, 45), high)
    low = high*((exp_table(1, place) + r) + (square*(0.5_dp + r*1.6666666666666666e-01_dp) + &
                                              (square*square)*(4.1666666666666664e-02_dp + r*8.3333333333333332e-03_dp)))
  end subroutine exponential

  pure subroutine order(high, low)                   ! abs(low) is not above abs(high)
    real(dp), intent(inout) :: high, low
    real(dp) :: s
    s = high + low
    low = (high - s) + low
    high = s
  end subroutine order

  pure subroutine add(a, a_low, b, b_low, c, c_low)
    real(dp), intent(in) :: a, a_low, b, b_low
    real(dp), intent(out) :: c, c_low
    real(dp) :: s, v, e
    s = a + b
    v = s - a
    e = ((a - (s - v)) + (b - v)) + (a_low + b_low)
    c = s + e
    c_low = (s - c) + e
  end subroutine add

  pure subroutine multiply(a, a_low, b, b_low, c, c_low)
    real(dp), intent(in) :: a, a_low, b, b_low
    real(dp), intent(out) :: c, c_low
    real(dp) :: p, e
    p = a*b
    e = fused(a, b, -p) + (a*b_low + a_low*b)
    c = p + e
    c_low = (p - c) + e
  end subroutine multiply

  pure subroutine divide(a, a_low, b, b_low, c, c_low)
    real(dp), intent(in) :: a, a_low, b, b_low
    real(dp), intent(out) :: c, c_low
    real(dp) :: q, e
    q = a/b
    e = ((fused(-q, b, a) - q*b_low) + a_low)/b
    c = q + e
    c_low = (q - c) + e
  end subroutine divide

end module fortrt_special
