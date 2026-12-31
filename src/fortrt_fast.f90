!> exp, log, sin and cos for real64, short and without branches: the compiler writes them in place of their calls and can take
!> several numbers at once. The result is the same for each number of lanes. The error is below 0.7 units in the last place for exp,
!> 0.8 for log and 0.9 for sin and cos, see test/test_fast.f90.
!>
!> Each function reduces its argument, takes a polynomial of tools/make_fast_series.f90 for the rest, and adds the large term last,
!> as a sum of two reals. Arguments for which this does not hold, such as infinity, are rare and get the function of fortrt_elementary.
!> The compiler knows the functions rare_* and keeps all registers around their calls.
module fortrt_fast
  use, intrinsic :: iso_fortran_env, only: int64, real64
  use fortrt_elementary, only: exact_exp => exp_r8, exact_log => log_r8, exact_sin => sin_r8, exact_cos => cos_r8
  implicit none
  private
  public :: exp_r8, log_r8, sin_r8, cos_r8
  public :: rare_exp, rare_log, rare_sin, rare_cos

  integer, parameter :: dp = real64
  ! Adding it rounds a number below 2**51 to an integer, which is then in the last bits
  real(dp), parameter :: to_integer = 6755399441055744.0_dp
  real(dp), parameter :: per_ln2 = 1.4426950408889634_dp, per_half_pi = 0.6366197723675814_dp
  ! ln(2) and pi/2 as sums. The first parts have so few digits that their products with the integers below are exact
  real(dp), parameter :: ln2_1 = 6.9314718036912382e-01_dp, ln2_2 = 1.9082149292705877e-10_dp
  real(dp), parameter :: half_pi_1 = 1.5707963267341256e+00_dp, half_pi_2 = 6.0771005063039660e-11_dp, &
                         half_pi_3 = 2.0222662487959506e-21_dp
  real(dp), parameter :: largest_angle = 1.0e6_dp    ! its number of quarters has 20 bits
  integer(int64), parameter :: exponent_of_1 = shiftl(1023_int64, 52)
  integer(int64), parameter :: fraction = shiftl(1_int64, 52) - 1
  integer(int64), parameter :: root_half = 4604544271217802189_int64     ! bits of sqrt(1/2)

contains

  pure elemental function exp_r8(x) result(y)
    real(dp), intent(in) :: x
    real(dp) :: y
    real(dp) :: t, k, a, b, r, rest, square, fourth, p, one
    t = x*per_ln2 + to_integer                       ! x = k ln(2) + r + rest
    k = t - to_integer
    a = x - k*ln2_1
    b = k*ln2_2
    r = a - b
    rest = (a - r) - b
    square = r*r                                     ! exp(r) = 1 + r + r**2 p
    fourth = square*square
    p = ((0.5_dp + r*1.6666666666666671e-01_dp) + square*(4.1666666666666671e-02_dp + r*8.3333333333261411e-03_dp)) + &
        fourth*(((1.3888888888883752e-03_dp + r*1.9841269874800493e-04_dp) + &
                 square*(2.4801587325533363e-05_dp + r*2.7557255425746435e-06_dp)) + &
                fourth*((2.7557273661348637e-07_dp + r*2.5105206373957011e-08_dp) + square*2.0914679376583935e-09_dp))
    one = 1 + r
    y = one + (((r - (one - 1)) + rest) + square*p)  ! only two operations wait for p
    y = transfer(transfer(y, 0_int64) + shiftl(transfer(t, 0_int64), 52), y)
    y = rare_exp(y, .not. abs(x) <= 708, x)
  end function exp_r8

  pure elemental function log_r8(x) result(y)
    real(dp), intent(in) :: x
    real(dp) :: y
    integer(int64) :: bits
    real(dp) :: k, f, z, w, v, half, high, low, total, p
    ! x = 2**k (1 + f) with sqrt(1/2) < 1 + f < sqrt(2): bits has k in its exponent and the rest from sqrt(1/2) on in its fraction
    bits = transfer(x, 0_int64) + (exponent_of_1 - root_half)
    k = transfer(ior(shiftr(bits, 52), transfer(4503599627370496.0_dp, 0_int64)), k) - 4503599627371519.0_dp
    f = transfer(iand(bits, fraction) + root_half, f) - 1
    z = f*f                                          ! log(1 + f) = f - f**2/2 + f**3 p. A division would take longer
    w = z*z
    v = w*w
    p = (((3.3333333333333337e-01_dp + f*(-2.4999999999999931e-01_dp)) + &
          z*(1.9999999999993223e-01_dp + f*(-1.6666666666697305e-01_dp))) + &
         w*((1.4285714287591739e-01_dp + f*(-1.2499999997109267e-01_dp)) + &
            z*(1.1111110909841072e-01_dp + f*(-9.9999999963172700e-02_dp)))) + &
        v*((((9.0909198759982018e-02_dp + f*(-8.3333450564132036e-02_dp)) + &
            z*(7.6919881201337498e-02_dp + f*(-7.1422320491584701e-02_dp))) + &
            w*((6.6719855552712912e-02_dp + f*(-6.2650318695180632e-02_dp)) + &
               z*(5.8370183514649988e-02_dp + f*(-5.3682803880505482e-02_dp)))) + &
           v*((5.3718778906647800e-02_dp + f*(-6.1295619807279059e-02_dp)) + &
              z*(5.6664232420521800e-02_dp + f*(-2.5061228095282464e-02_dp))))
    half = 0.5_dp*z
    high = f - half
    low = (f - high) - half
    total = k*ln2_1 + high
    low = ((k*ln2_1 - total) + high) + (low + k*ln2_2)
    y = total + (low + f*z*p)
    y = rare_log(y, .not. abs(k) <= 1022, x)
  end function log_r8

  pure elemental function sin_r8(x) result(y)
    real(dp), intent(in) :: x
    real(dp) :: y
    y = rare_sin(wave(x, 0_int64), .not. abs(x) <= largest_angle, x)
  end function sin_r8

  pure elemental function cos_r8(x) result(y)
    real(dp), intent(in) :: x
    real(dp) :: y
    y = rare_cos(wave(x, 1_int64), .not. abs(x) <= largest_angle, x)
  end function cos_r8

  pure elemental function wave(x, quarters) result(y)          ! sin(x + quarters pi/2)
    real(dp), intent(in) :: x
    integer(int64), intent(in) :: quarters
    real(dp) :: y
    integer(int64) :: number, bits
    real(dp) :: t, k, a, b, r, back, rest, z, w, sine, cosine, half, one, p
    t = x*per_half_pi + to_integer                   ! x = k pi/2 + r - rest, where the series only need r
    k = t - to_integer
    a = x - k*half_pi_1
    b = k*half_pi_2
    r = a - b
    back = r - a                                     ! a can be smaller than b. The differences keep the sign of -0
    rest = k*half_pi_3 - ((a - (r - back)) - (b + back))
    z = r*r
    w = z*z
    half = 0.5_dp*z
    one = 1 - half
    p = (-1.6666666666666666e-01_dp + z*8.3333333333309480e-03_dp) + &
        w*((-1.9841269836758574e-04_dp + z*2.7557316102552439e-06_dp) + &
           w*(-2.5051131845003624e-08_dp + z*1.5918129294866608e-10_dp))
    sine = r - (rest*(one + w*4.1666666666666664e-02_dp) - z*r*p)          ! sin(r - rest) = sin(r) - rest cos(r)
    p = (4.1666666666666664e-02_dp + z*(-1.3888888888887398e-03_dp)) + &
        w*((2.4801587298765689e-05_dp + z*(-2.7557317271729793e-07_dp)) + &
           w*(2.0876146268403199e-09_dp + z*(-1.1382632425521717e-11_dp)))
    cosine = one + (((1 - one) - half) + (w*p + rest*(r - z*r*1.6666666666666666e-01_dp)))
    number = transfer(t, 0_int64) + quarters         ! odd: the cosine. The second bit turns the sign
    bits = transfer(sine, 0_int64)
    bits = ieor(bits, iand(ieor(bits, transfer(cosine, 0_int64)), -iand(number, 1_int64)))
    y = transfer(ieor(bits, shiftl(iand(number, 2_int64), 62)), y)
  end function wave

  pure elemental function rare_exp(y, is_rare, x) result(z)
    real(dp), intent(in) :: y, x
    logical, intent(in) :: is_rare
    real(dp) :: z
    z = y
    if (is_rare) z = exact_exp(x)
  end function rare_exp

  pure elemental function rare_log(y, is_rare, x) result(z)
    real(dp), intent(in) :: y, x
    logical, intent(in) :: is_rare
    real(dp) :: z
    z = y
    if (is_rare) z = exact_log(x)
  end function rare_log

  pure elemental function rare_sin(y, is_rare, x) result(z)
    real(dp), intent(in) :: y, x
    logical, intent(in) :: is_rare
    real(dp) :: z
    z = y
    if (is_rare) z = exact_sin(x)
  end function rare_sin

  pure elemental function rare_cos(y, is_rare, x) result(z)
    real(dp), intent(in) :: y, x
    logical, intent(in) :: is_rare
    real(dp) :: z
    z = y
    if (is_rare) z = exact_cos(x)
  end function rare_cos

end module fortrt_fast
