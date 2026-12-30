!> The intrinsic functions beyond exp, log, sin and cos for reals. They work with pairs of reals, which have about 32 digits, so
!> the result is the number next to the exact value but for one call in many thousands. The Bessel functions have an error of
!> about one unit in the last place for large arguments. For real32 the compiler calls the same functions.
module fortrt_mathematics
  use, intrinsic :: iso_fortran_env, only: int64, real64
  use fortrt_pairs, only: pair, operator(+), operator(-), operator(*), operator(/), exact_sum, exact_product, root, exp_pair, &
                          log_pair, sin_pair, cos_pair, atan_pair, value, times_power, ln2, pi_half
  use fortrt_elementary, only: sin_r8, cos_r8, exp_r8, log_r8
  implicit none
  private
  public :: tan_r8, asin_r8, acos_r8, atan_r8, atan2_r8, sinh_r8, cosh_r8, tanh_r8, asinh_r8, acosh_r8, atanh_r8
  public :: sind_r8, cosd_r8, tand_r8, asind_r8, acosd_r8, atand_r8, atan2d_r8
  public :: sinpi_r8, cospi_r8, tanpi_r8, asinpi_r8, acospi_r8, atanpi_r8, atan2pi_r8
  public :: log10_r8, hypot_r8, gamma_r8, log_gamma_r8, erf_r8, erfc_r8, erfc_scaled_r8
  public :: bessel_j0_r8, bessel_j1_r8, bessel_y0_r8, bessel_y1_r8, bessel_jn_i8, bessel_yn_i8

  type(pair), parameter :: one = pair(1.0_real64, 0.0_real64)
  type(pair), parameter :: zero = pair(0.0_real64, 0.0_real64)
  type(pair), parameter :: degree = pair(0.017453292519943295_real64, 2.9486522708701687e-19_real64)       ! pi/180
  type(pair), parameter :: per_degree = pair(57.29577951308232_real64, -1.9878495670576283e-15_real64)
  type(pair), parameter :: per_pi = pair(0.3183098861837907_real64, -1.9678676675182486e-17_real64)
  type(pair), parameter :: pi = pair(3.141592653589793_real64, 1.2246467991473532e-16_real64)
  type(pair), parameter :: per_log_10 = pair(0.4342944819032518_real64, 1.098319650216765e-17_real64)
  type(pair), parameter :: half_log_2_pi = pair(0.9189385332046728_real64, -3.8782941580672414e-17_real64)
  type(pair), parameter :: two_by_root_pi = pair(1.1283791670955126_real64, 1.533545961316588e-17_real64)
  type(pair), parameter :: euler = pair(0.5772156649015329_real64, -4.942915152430645e-18_real64)
  real(real64), parameter :: tiny_argument = 1.0e-9_real64       ! below, one term more than x is enough
  real(real64), parameter :: near_limit = 25.0_real64            ! of the series of the Bessel functions

contains

  pure elemental function not_a_number(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = (x - x)/(x - x)
  end function not_a_number

  pure elemental function is_finite(x) result(answer)
    real(real64), intent(in) :: x
    logical :: answer
    answer = abs(x) <= huge(x)
  end function is_finite

  ! ------ Angles

  !> x = k pi/2 + r with abs(r) <= pi/4, for abs(x) < 10**6
  pure subroutine reduce(x, k, r)
    real(real64), intent(in) :: x
    integer, intent(out) :: k
    type(pair), intent(out) :: r
    k = nint(x/pi_half%high)
    r = exact_product(-real(k, real64), pi_half%high)
    r = (r + x) - exact_product(real(k, real64), pi_half%low)
    r = r - real(k, real64)*(-1.4973849048591698e-33_real64)     ! the third part of pi/2
  end subroutine reduce

  pure subroutine turned(k, r, s, c)                 ! sine and cosine of k pi/2 + r
    integer, intent(in) :: k
    type(pair), intent(in) :: r
    type(pair), intent(out) :: s, c
    select case (iand(k, 3))
    case (0)
      s = sin_pair(r)
      c = cos_pair(r)
    case (1)
      s = cos_pair(r)
      c = -sin_pair(r)
    case (2)
      s = -sin_pair(r)
      c = -cos_pair(r)
    case default
      s = -cos_pair(r)
      c = sin_pair(r)
    end select
  end subroutine turned

  pure elemental function tan_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    type(pair) :: r, s, c
    integer :: k
    if (.not. is_finite(x)) then
      y = not_a_number(x)
    else if (abs(x) < tiny_argument) then
      y = x + x**3/3
    else if (abs(x) < 1.0e6_real64) then
      call reduce(x, k, r)
      call turned(k, r, s, c)
      y = value(s/c)
    else
      y = sin_r8(x)/cos_r8(x)
    end if
  end function tan_r8

  pure subroutine turn_degrees(x, s, c)              ! nothing is rounded before the product with pi/180
    real(real64), intent(in) :: x
    type(pair), intent(out) :: s, c
    real(real64) :: rest
    integer :: k
    rest = mod(x, 360.0_real64)
    k = nint(rest/90)
    call turned(k, degree*(rest - 90*k), s, c)
  end subroutine turn_degrees

  pure subroutine turn_halves(x, s, c)
    real(real64), intent(in) :: x
    type(pair), intent(out) :: s, c
    real(real64) :: rest
    integer :: k
    rest = mod(x, 2.0_real64)
    k = nint(2*rest)
    call turned(k, pi*(rest - 0.5_real64*k), s, c)
  end subroutine turn_halves

  pure elemental function sind_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    type(pair) :: s, c
    y = not_a_number(x)
    if (.not. is_finite(x)) return
    call turn_degrees(x, s, c)
    y = value(s)
    if (y == 0) y = sign(y, x)*value(c)              ! gfortran's sign: sind(180.) is -0
  end function sind_r8

  pure elemental function cosd_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    type(pair) :: s, c
    y = not_a_number(x)
    if (.not. is_finite(x)) return
    call turn_degrees(x, s, c)
    y = value(c)
    if (y == 0) y = 0                                ! without a sign
  end function cosd_r8

  pure elemental function tand_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    type(pair) :: s, c
    y = not_a_number(x)
    if (.not. is_finite(x)) return
    call turn_degrees(x, s, c)
    if (value(s) == 0 .or. value(c) == 0) then       ! the sign of 0 and of the infinite value
      y = sind_r8(x)/cosd_r8(x)
    else
      y = quotient(s, c)
    end if
  end function tand_r8

  pure elemental function sinpi_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    type(pair) :: s, c
    y = not_a_number(x)
    if (.not. is_finite(x)) return
    call turn_halves(x, s, c)
    y = value(s)
    if (y == 0) y = sign(y, x)
  end function sinpi_r8

  pure elemental function cospi_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    type(pair) :: s, c
    y = not_a_number(x)
    if (.not. is_finite(x)) return
    call turn_halves(x, s, c)
    y = value(c)
    if (y == 0) y = 0                                ! without a sign
  end function cospi_r8

  pure elemental function tanpi_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    type(pair) :: s, c
    y = not_a_number(x)
    if (.not. is_finite(x)) return
    call turn_halves(x, s, c)
    if (value(s) == 0 .or. value(c) == 0) then
      y = sinpi_r8(x)/cospi_r8(x)
    else
      y = quotient(s, c)
    end if
  end function tanpi_r8

  pure elemental function quotient(s, c) result(y)   ! c can be 0
    type(pair), intent(in) :: s, c
    real(real64) :: y
    y = s%high/c%high
    if (is_finite(y)) y = value(s/c)
  end function quotient

  !> The angle of the point (x, y), both finite and not both 0
  pure elemental function angle(y, x) result(a)
    real(real64), intent(in) :: y, x
    type(pair) :: a
    real(real64) :: u, v, larger, smaller
    u = abs(x)
    v = abs(y)
    if (max(u, v) > 2.0_real64**900) then            ! products inside the division stay finite
      u = u*2.0_real64**(-200)
      v = v*2.0_real64**(-200)
    else if (max(u, v) < 2.0_real64**(-700)) then
      u = u*2.0_real64**300
      v = v*2.0_real64**300
    end if
    larger = max(u, v)
    smaller = min(u, v)
    if (smaller <= larger*2.0_real64**(-200)) then
      a = pair(smaller/larger, 0.0_real64)
    else
      a = atan_pair(pair(smaller, 0.0_real64)/larger)
    end if
    if (v > u) a = pi_half - a
    if (sign(1.0_real64, x) < 0) a = pi - a
    if (sign(1.0_real64, y) < 0) a = -a
  end function angle

  pure elemental function atan2_pair(y, x) result(a)
    real(real64), intent(in) :: y, x
    type(pair) :: a
    real(real64) :: u, v
    u = x
    v = y
    if (.not. (x == x .and. y == y)) then
      a = pair(x + y, 0.0_real64)
      return
    end if
    if (.not. (is_finite(x) .and. is_finite(y))) then            ! the direction of the infinite ones
      u = sign(merge(0.0_real64, 1.0_real64, is_finite(x)), x)
      v = sign(merge(0.0_real64, 1.0_real64, is_finite(y)), y)
    else if (abs(x) <= 0 .and. abs(y) <= 0) then
      u = sign(1.0_real64, x)
    end if
    a = angle(v, u)
  end function atan2_pair

  pure elemental function atan2_r8(y, x) result(z)
    real(real64), intent(in) :: y, x
    real(real64) :: z
    z = value(atan2_pair(y, x))
    if (abs(z) <= 0) z = sign(z, y)
  end function atan2_r8

  pure elemental function atan2d_r8(y, x) result(z)
    real(real64), intent(in) :: y, x
    real(real64) :: z
    z = value(atan2_pair(y, x)*per_degree)
    if (abs(z) <= 0) z = sign(z, y)
  end function atan2d_r8

  pure elemental function atan2pi_r8(y, x) result(z)
    real(real64), intent(in) :: y, x
    real(real64) :: z
    z = value(atan2_pair(y, x)*per_pi)
    if (abs(z) <= 0) z = sign(z, y)
  end function atan2pi_r8

  pure elemental function atan_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = atan2_r8(x, 1.0_real64)
  end function atan_r8

  pure elemental function atand_r8(y, x) result(z)
    real(real64), intent(in) :: y
    real(real64), intent(in), optional :: x
    real(real64) :: z
    if (present(x)) then
      z = atan2d_r8(y, x)
    else
      z = atan2d_r8(y, 1.0_real64)
    end if
  end function atand_r8

  pure elemental function atanpi_r8(y, x) result(z)
    real(real64), intent(in) :: y
    real(real64), intent(in), optional :: x
    real(real64) :: z
    if (present(x)) then
      z = atan2pi_r8(y, x)
    else
      z = atan2pi_r8(y, 1.0_real64)
    end if
  end function atanpi_r8

  pure elemental function other_side(x) result(c)    ! sqrt(1 - x**2)
    real(real64), intent(in) :: x
    type(pair) :: c
    c = root(exact_sum(1.0_real64, -x)*exact_sum(1.0_real64, x))
  end function other_side

  pure elemental function asin_pair(x) result(a)
    real(real64), intent(in) :: x
    type(pair) :: a
    if (.not. abs(x) <= 1) then
      a = pair(not_a_number(x), 0.0_real64)
    else if (abs(x) < tiny_argument) then
      a = exact_sum(x, x**3/6)
    else if (abs(x) < 0.7_real64) then
      a = atan_pair(pair(x, 0.0_real64)/other_side(x))
    else
      a = pi_half - atan_pair(other_side(x)/abs(x))
      if (x < 0) a = -a
    end if
  end function asin_pair

  pure elemental function acos_pair(x) result(a)
    real(real64), intent(in) :: x
    type(pair) :: a
    if (.not. abs(x) <= 1) then
      a = pair(not_a_number(x), 0.0_real64)
    else if (abs(x) < 0.7_real64) then
      a = pi_half - asin_pair(x)
    else
      a = atan_pair(other_side(x)/abs(x))
      if (x < 0) a = pi - a
    end if
  end function acos_pair

  pure elemental function asin_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = value(asin_pair(x))
    if (abs(x) <= 0) y = x
  end function asin_r8

  pure elemental function acos_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = value(acos_pair(x))
  end function acos_r8

  pure elemental function asind_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = value(asin_pair(x)*per_degree)
  end function asind_r8

  pure elemental function acosd_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = value(acos_pair(x)*per_degree)
  end function acosd_r8

  pure elemental function asinpi_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = value(asin_pair(x)*per_pi)
  end function asinpi_r8

  pure elemental function acospi_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = value(acos_pair(x)*per_pi)
  end function acospi_r8

  ! ------ Hyperbolic functions

  pure elemental function sinh_pair(x) result(s)     ! abs(x) < 700
    real(real64), intent(in) :: x
    type(pair) :: s, term, square
    integer :: i
    if (abs(x) > 0.3_real64) then
      s = exp_pair(pair(x, 0.0_real64))
      s = times_power(s - one/s, -1)
      return
    end if
    square = exact_product(x, x)
    s = pair(x, 0.0_real64)
    term = s
    do i = 2, 30, 2
      term = (term*square)/real(i*(i + 1), real64)
      s = s + term
      if (abs(term%high) <= abs(s%high)*1.0e-34_real64) exit
    end do
  end function sinh_pair

  pure elemental function cosh_pair(x) result(c)
    real(real64), intent(in) :: x
    type(pair) :: c
    c = exp_pair(pair(abs(x), 0.0_real64))
    c = times_power(c + one/c, -1)
  end function cosh_pair

  pure elemental function sinh_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    if (.not. is_finite(x) .or. abs(x) <= 0) then
      y = x
    else if (abs(x) < 1.0e-150_real64) then
      y = x
    else if (abs(x) < 700) then
      y = value(sinh_pair(x))
    else
      y = sign(large_cosh(abs(x)), x)
    end if
  end function sinh_r8

  pure elemental function cosh_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    if (.not. is_finite(x)) then
      y = x*x
    else if (abs(x) < 700) then
      y = value(cosh_pair(x))
    else
      y = large_cosh(abs(x))
    end if
  end function cosh_r8

  pure elemental function large_cosh(x) result(y)    ! exp(x)/2
    real(real64), intent(in) :: x
    real(real64) :: y
    if (x > 711) then
      y = x*huge(x)
    else
      y = value(exp_pair(exact_sum(x, -100.0_real64)))
      y = value((exp_pair(exact_sum(x, -100.0_real64))*exp_pair(pair(50.0_real64, 0.0_real64)))*2.0_real64**(-10))
      y = y*(exp_r8(50.0_real64)*2.0_real64**9)
    end if
  end function large_cosh

  pure elemental function tanh_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    if (abs(x) > 22) then
      y = sign(1.0_real64, x)
    else if (abs(x) < 1.0e-150_real64) then
      y = x
    else if (x == x) then
      y = value(sinh_pair(x)/cosh_pair(x))
    else
      y = x + x
    end if
  end function tanh_r8

  pure elemental function asinh_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    real(real64) :: a
    a = abs(x)
    if (.not. is_finite(x) .or. a < 1.0e-150_real64) then
      y = x
    else if (a < tiny_argument) then
      y = x - x**3/6
    else if (a < 1.0e100_real64) then
      y = sign(value(log_pair(root(exact_product(a, a) + 1.0_real64) + a)), x)
    else
      y = sign(value(log_pair(pair(a, 0.0_real64)) + ln2), x)
    end if
  end function asinh_r8

  pure elemental function acosh_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    if (.not. x >= 1) then
      y = not_a_number(x)
    else if (.not. is_finite(x)) then
      y = x
    else if (x < 1.0e100_real64) then
      y = value(log_pair(root(exact_sum(x, -1.0_real64)*exact_sum(x, 1.0_real64)) + x))
    else
      y = value(log_pair(pair(x, 0.0_real64)) + ln2)
    end if
  end function acosh_r8

  pure elemental function atanh_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    if (abs(x) < tiny_argument) then
      y = x + x**3/3
    else if (abs(x) < 1) then
      y = value(times_power(log_pair(exact_sum(1.0_real64, x)/exact_sum(1.0_real64, -x)), -1))
    else if (abs(x) <= 1) then
      y = x*huge(x)*2
    else
      y = not_a_number(x)
    end if
  end function atanh_r8

  ! ------ Logarithm to the base 10, distance

  pure elemental function log10_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    if (x > 0 .and. is_finite(x)) then
      y = value(log_pair(pair(x, 0.0_real64))*per_log_10)
    else
      y = log_r8(x)
    end if
  end function log10_r8

  pure elemental function hypot_r8(x, y) result(z)
    real(real64), intent(in) :: x, y
    real(real64) :: z
    real(real64) :: a, b, factor
    a = max(abs(x), abs(y))
    b = min(abs(x), abs(y))
    if (.not. (is_finite(x) .and. is_finite(y))) then
      z = abs(x) + abs(y)
      if (abs(x) > huge(x) .or. abs(y) > huge(y)) z = abs(merge(x, y, abs(x) > huge(x)))
      return
    end if
    z = a
    if (b <= a*2.0_real64**(-60)) return
    factor = 1
    if (a > 2.0_real64**500) factor = 2.0_real64**(-600)
    if (b < 2.0_real64**(-450)) factor = 2.0_real64**600
    if (a > 2.0_real64**500) factor = 2.0_real64**(-600)
    a = a*factor
    b = b*factor
    z = value(root(exact_product(a, a) + exact_product(b, b)))/factor
  end function hypot_r8

  ! ------ Gamma function

  !> log(gamma(z)) by Stirling's series, z >= 30
  pure elemental function stirling(z) result(s)
    type(pair), intent(in) :: z
    type(pair) :: s, square, w
    real(real64), parameter :: up(13) = [1.0_real64, -1.0_real64, 1.0_real64, -1.0_real64, 1.0_real64, -691.0_real64, 1.0_real64, &
      -3617.0_real64, 43867.0_real64, -174611.0_real64, 77683.0_real64, -236364091.0_real64, 657931.0_real64]
    real(real64), parameter :: down(13) = [12.0_real64, 360.0_real64, 1260.0_real64, 1680.0_real64, 1188.0_real64, &
        360360.0_real64, &
      156.0_real64, 122400.0_real64, 244188.0_real64, 125400.0_real64, 5796.0_real64, 1506960.0_real64, 300.0_real64]
    integer :: i
    w = one/z
    square = w*w
    s = pair(up(13), 0.0_real64)/down(13)
    do i = 12, 1, -1
      s = s*square + pair(up(i), 0.0_real64)/down(i)
    end do
    s = s*w + half_log_2_pi - z + (z - 0.5_real64)*log_pair(z)
  end function stirling

  !> gamma(x) = gamma(z)/below with z >= 30, x > 0
  pure subroutine move_up(x, z, below)
    real(real64), intent(in) :: x
    type(pair), intent(out) :: z, below
    z = pair(x, 0.0_real64)
    below = one
    do while (z%high < 30)
      below = below*z
      z = z + 1.0_real64
    end do
  end subroutine move_up

  pure elemental function gamma_pair(x) result(g)    ! 0 < x < 171.7
    real(real64), intent(in) :: x
    type(pair) :: g, z, below
    integer :: i
    if (abs(x - anint(x)) <= 0) then
      g = one
      do i = 2, nint(x) - 1
        g = g*real(i, real64)
      end do
    else
      call move_up(x, z, below)
      g = exp_pair(stirling(z) - 10.0_real64)/below*exp_pair(pair(10.0_real64, 0.0_real64))
    end if
  end function gamma_pair

  pure elemental function gamma_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    type(pair) :: s, c
    if (.not. is_finite(x)) then
      y = x
      if (x < 0) y = not_a_number(x)
    else if (abs(x) < 1.0e-17_real64) then
      y = 1/x
    else if (x > 171.7_real64) then
      y = x*huge(x)
    else if (x > 0) then
      y = value(gamma_pair(x))
    else if (abs(x - aint(x)) <= 0) then
      y = not_a_number(x)
    else if (x < -184) then
      y = sign(0.0_real64, sinpi_r8(x))
    else                                             ! gamma(x) gamma(1 - x) = pi/sin(pi x)
      call turn_halves(x, s, c)
      if (1 - x < 171) then
        y = value(pi/(s*(gamma_pair(-x)*(-x))))
      else
        y = value((pi/s)*exp_pair(-stirling(exact_sum(1.0_real64, -x))))
      end if
    end if
  end function gamma_r8

  pure elemental function log_gamma_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    type(pair) :: s, c, z, below
    if (.not. is_finite(x)) then
      y = abs(x)
    else if (abs(x) < 1.0e-17_real64) then
      y = -log_r8(abs(x))
    else if (x > 1.0e30_real64) then
      y = x*(log_r8(x) - 1)
    else if (x > 0) then
      call move_up(x, z, below)
      y = value(stirling(z) - log_pair(below))
    else if (abs(x - aint(x)) <= 0) then
      y = -x*huge(x)*2
    else
      call turn_halves(x, s, c)
      if (s%high < 0) s = -s
      call move_up(1 - x, z, below)
      y = value(log_pair(pi/s) - (stirling(z) - log_pair(below)))
    end if
  end function log_gamma_r8

  ! ------ Error function

  !> erf(x) = 2/sqrt(pi) exp(-x**2) (x + 2 x**3/3 + 4 x**5/15 + ...). All terms have the same sign
  pure elemental function erf_pair(x) result(s)      ! 0 <= x < 6
    real(real64), intent(in) :: x
    type(pair) :: s, term, square
    integer :: i
    square = exact_product(x, x)
    term = pair(x, 0.0_real64)
    s = term
    do i = 1, 200
      term = (term*times_power(square, 1))/real(2*i + 1, real64)
      s = s + term
      if (term%high <= s%high*1.0e-34_real64) exit
    end do
    s = s*exp_pair(-square)*two_by_root_pi
  end function erf_pair

  !> exp(x**2) erfc(x) as a continued fraction, x >= 5
  pure elemental function scaled_pair(x) result(s)
    real(real64), intent(in) :: x
    type(pair) :: s
    integer :: i
    s = pair(x, 0.0_real64)
    do i = 70, 1, -1
      s = pair(0.5_real64*i, 0.0_real64)/s + x
    end do
    s = times_power(two_by_root_pi, -1)/s
  end function scaled_pair

  pure elemental function erf_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    if (abs(x) < 1.0e-150_real64) then
      y = x*two_by_root_pi%high
    else if (abs(x) < 6) then
      y = sign(value(erf_pair(abs(x))), x)
    else if (x == x) then
      y = sign(1.0_real64, x)
    else
      y = x + x
    end if
  end function erf_r8

  pure elemental function erfc_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    if (x < -6) then
      y = 2
    else if (x < 0) then
      y = value(erf_pair(-x) + 1.0_real64)
    else if (x < 5) then
      y = value(one - erf_pair(x))
    else if (x < 27.3_real64) then
      y = value(scaled_pair(x)*exp_pair(-exact_product(x, x)))
    else if (x == x) then
      y = 0
    else
      y = x + x
    end if
  end function erfc_r8

  pure elemental function erfc_scaled_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    if (x < -26.7_real64) then
      y = huge(x)*abs(x)
    else if (x < -6) then
      y = value(times_power(exp_pair(exact_product(x, x)), 1))
    else if (x < 0) then
      y = value((erf_pair(-x) + 1.0_real64)*exp_pair(exact_product(x, x)))
    else if (x < 5) then
      y = value((one - erf_pair(x))*exp_pair(exact_product(x, x)))
    else if (x < 1.0e8_real64) then
      y = value(scaled_pair(x))
    else
      y = 0.5_real64*two_by_root_pi%high/x
    end if
  end function erfc_scaled_r8

  ! ------ Bessel functions (NIST Handbook of Mathematical Functions, chapter 10)

  !> The power series of J_n (10.2.2) for 0 <= x <= near_limit
  pure elemental function near_j(n, x) result(s)
    integer, intent(in) :: n
    real(real64), intent(in) :: x
    type(pair) :: s, term, square
    integer :: k
    term = one
    do k = 1, n
      term = (term*(0.5_real64*x))/real(k, real64)
    end do
    square = -times_power(exact_product(x, x), -2)
    s = term
    do k = 1, 200
      term = (term*square)/(real(k, real64)*real(n + k, real64))
      s = s + term
      if (abs(term%high) <= abs(s%high)*1.0e-34_real64 .and. k > x) exit
    end do
  end function near_j

  !> The series of Y_0 and Y_1 (10.8.1) for 0 < x <= near_limit
  pure elemental function near_y(n, x) result(s)
    integer, intent(in) :: n
    real(real64), intent(in) :: x
    type(pair) :: s, term, square, harmonic
    integer :: k
    square = -times_power(exact_product(x, x), -2)
    term = one
    if (n == 1) term = pair(0.5_real64*x, 0.0_real64)
    harmonic = zero                                  ! 1 + 1/2 + ... + 1/k, for n = 1 both sums
    if (n == 1) harmonic = one
    s = term*harmonic
    do k = 1, 200
      term = (term*square)/(real(k, real64)*real(n + k, real64))
      harmonic = harmonic + one/real(k, real64)
      if (n == 1) harmonic = harmonic + one/real(k + 1, real64)
      s = s + term*harmonic
      if (abs(term%high)*harmonic%high <= abs(s%high)*1.0e-34_real64 .and. k > x) exit
    end do
    if (n == 1) s = times_power(s, -1)
    s = (log_pair(pair(0.5_real64*x, 0.0_real64)) + euler)*near_j(n, x) - s
    if (n == 1) s = s - one/x
    s = times_power(s, 1)*per_pi
  end function near_y

  !> J_n and Y_n for n = 0, 1 and large x (10.17.3, 10.17.4)
  pure subroutine far_values(n, x, j, y)
    integer, intent(in) :: n
    real(real64), intent(in) :: x
    type(pair), intent(out) :: j, y
    type(pair) :: p, q, term, s, c, r, u, v
    integer :: k, quarter
    p = one
    q = zero
    term = one
    do k = 1, merge(60, 0, x < 1.0e40_real64)
      s = (term*real(4*n*n - (2*k - 1)**2, real64))/(8*k*x)
      if (abs(s%high) > abs(term%high)) exit
      term = s
      select case (iand(k, 3))
      case (0)
        p = p + term
      case (1)
        q = q + term
      case (2)
        p = p - term
      case default
        q = q - term
      end select
      if (abs(term%high) < 1.0e-33_real64) exit
    end do
    if (x < 1.0e6_real64) then
      call reduce(x, quarter, r)
      call turned(quarter, r, s, c)
    else
      s = pair(sin_r8(x), 0.0_real64)
      c = pair(cos_r8(x), 0.0_real64)
    end if
    u = c + s                                        ! sqrt(2) times cosine and sine of x - pi/4
    v = s - c
    if (n == 1) then
      r = u
      u = v
      v = -r
    end if
    if (x < 1.0e200_real64) then
      r = root(per_pi/x)
    else                                             ! the division would overflow
      r = times_power(root(per_pi/(x*2.0_real64**(-300))), -150)
    end if
    j = r*(p*u - q*v)
    y = r*(p*v + q*u)
  end subroutine far_values

  pure subroutine both_values(n, x, j, y)            ! n = 0, 1 and x > 0
    integer, intent(in) :: n
    real(real64), intent(in) :: x
    type(pair), intent(out) :: j, y
    if (x > near_limit) then
      call far_values(n, x, j, y)
    else
      j = near_j(n, x)
      y = near_y(n, x)
    end if
  end subroutine both_values

  pure elemental function bessel_j0_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = bessel_jn_i8(0_int64, x)
  end function bessel_j0_r8

  pure elemental function bessel_j1_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = bessel_jn_i8(1_int64, x)
  end function bessel_j1_r8

  pure elemental function bessel_y0_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = bessel_yn_i8(0_int64, x)
  end function bessel_y0_r8

  pure elemental function bessel_y1_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = bessel_yn_i8(1_int64, x)
  end function bessel_y1_r8

  pure elemental function bessel_jn_i8(n, x) result(y)
    integer(int64), intent(in) :: n
    real(real64), intent(in) :: x
    real(real64) :: y
    type(pair) :: before, now, after, ignored
    real(real64) :: a
    integer :: order, k
    a = abs(x)
    order = int(abs(n))
    y = 0
    if (.not. x == x) y = x + x
    if (.not. is_finite(x)) return
    if (a <= near_limit) then
      if (order < 400) y = value(near_j(order, a))
    else if (order <= a) then                        ! upwards from J_0 and J_1
      call far_values(0, a, before, ignored)
      call far_values(1, a, now, ignored)
      if (order == 0) now = before
      do k = 1, order - 1
        after = now*(2.0_real64*k)/a - before
        before = now
        now = after
      end do
      y = value(now)
    else
      y = below_j(order, a)
    end if
    if (btest(order, 0) .and. (x < 0 .neqv. n < 0)) y = -y
  end function bessel_jn_i8

  !> Downwards from an order where J is nearly 0, scaled by J_0 + 2 J_2 + 2 J_4 + ... = 1
  pure elemental function below_j(order, x) result(y)
    integer, intent(in) :: order
    real(real64), intent(in) :: x
    real(real64) :: y
    real(real64) :: before, now, after, total
    integer :: k
    before = 0
    now = 1.0e-290_real64
    total = 0
    y = 0
    do k = 2*(order + int(sqrt(100.0_real64*order))/2 + 10), 1, -1
      after = 2*k*now/x - before
      before = now
      now = after
      if (k - 1 == order) y = now
      if (btest(k, 0) .and. k > 1) total = total + 2*now
      if (abs(now) > 1.0e200_real64) then
        now = now*1.0e-200_real64
        before = before*1.0e-200_real64
        total = total*1.0e-200_real64
        y = y*1.0e-200_real64
      end if
    end do
    y = y/(total + now)
  end function below_j

  pure elemental function bessel_yn_i8(n, x) result(y)
    integer(int64), intent(in) :: n
    real(real64), intent(in) :: x
    real(real64) :: y
    type(pair) :: before, now, after, ignored
    integer :: order, k
    if (x <= 0) then
      y = -1/abs(x)
      if (x < 0) y = not_a_number(x)
      return
    end if
    y = 0
    if (.not. x == x) y = x + x
    if (.not. is_finite(x)) return
    order = int(abs(n))
    call both_values(0, x, ignored, before)
    now = before
    if (order > 0) call both_values(1, x, ignored, now)
    do k = 1, order - 1
      after = now*(2.0_real64*k)/x - before
      before = now
      now = after
      if (.not. is_finite(now%high)) exit
    end do
    y = now%high
    if (is_finite(y)) y = value(now)
    if (n < 0 .and. btest(order, 0)) y = -y
  end function bessel_yn_i8

end module fortrt_mathematics
