!> Elementary functions for real64 and real32, short and without branches: the compiler writes them in place of their calls and can
!> take several numbers at once. The result is the same for each number of lanes. Each error is below 1 unit in the last place, for
!> example 0.52 for exp of real64 and 0.502 for real32, see test/test_fast.f90. The functions short_* for real32 take no numbers of
!> 64 bits, for twice as many lanes, and have errors up to 0.91.
!>
!> Each function reduces its argument, takes a polynomial of tools/make_fast_series.f90 for the rest, and adds the large term last,
!> as a sum of two reals. Arguments for which this does not hold, such as infinity, are rare and get the exact function.
!> The compiler knows the functions rare_* and keeps all registers around their calls.
module fortrt_fast
  use, intrinsic :: iso_fortran_env, only: int32, int64, real32, real64
  use fortrt_ieee, only: fused => ieee_fma_r8, short_fused => ieee_fma_r4
  use fortrt_mathematics, only: exact_tan => tan_r8, exact_atan2 => atan2_r8, exact_sinh => sinh_r8, exact_cosh => cosh_r8, &
                                exact_log10 => log10_r8, exact_asinh => asinh_r8, exact_acosh => acosh_r8, &
                                exact_atanh => atanh_r8, exact_hypot => hypot_r8
  use fortrt_fast_tables, only: log_table, pow_table, erf_table, atan_table, exp_table, log2_table, erfc_table
  use fortrt_special, only: outer_erfc
  use fortrt_elementary, only: exact_exp => exp_r8, exact_log => log_r8, exact_sin => sin_r8, exact_cos => cos_r8, &
                                exact_power => power_r8_r8, exact_short_exp => exp_r4, exact_short_log => log_r4, &
                                exact_short_sin => sin_r4, exact_short_cos => cos_r4, exact_short_power => power_r4_r4
  implicit none
  private
  public :: power_r8_r8, rare_pow
  public :: exp_r8, log_r8, sin_r8, cos_r8, erf_r8, tan_r8, atan_r8, atan2_r8, asin_r8, acos_r8, sinh_r8, cosh_r8, tanh_r8
  public :: erfc_r8, log10_r8, asinh_r8, acosh_r8, atanh_r8, hypot_r8
  public :: rare_exp, rare_log, rare_sin, rare_cos, rare_tan, rare_atan2, rare_sinh, rare_cosh
  public :: rare_log10, rare_asinh, rare_acosh, rare_atanh, rare_hypot, rare_erfc
  public :: exp_r4, log_r4, sin_r4, cos_r4, power_r4_r4, short_exp_r4, short_log_r4, short_sin_r4, short_cos_r4
  public :: rare_exp_r4, rare_log_r4, rare_sin_r4, rare_cos_r4, rare_pow_r4

  integer, parameter :: dp = real64, sp = real32
  ! Adding it rounds a number below 2**51 to an integer, which is then in the last bits
  real(dp), parameter :: to_integer = 6755399441055744.0_dp
  real(dp), parameter :: per_ln2 = 1.4426950408889634_dp, per_half_pi = 0.6366197723675814_dp
  real(dp), parameter :: per_part = 1.8466496523378731e+02_dp, part_1 = 5.4152123481245726e-03_dp, & ! 128/ln(2), ln(2)/128
                         part_2 = 1.8117553233174215e-19_dp
  ! ln(2) and pi/2 as sums. The first parts have so few digits that their products with the integers below are exact
  real(dp), parameter :: ln2_1 = 6.9314718036912382e-01_dp, ln2_2 = 1.9082149292705877e-10_dp
  real(dp), parameter :: half_pi_1 = 1.5707963267341256e+00_dp, half_pi_2 = 6.0771005063039660e-11_dp, &
                         half_pi_3 = 2.0222662487959506e-21_dp
  real(dp), parameter :: half_pi_high = 1.5707963267948966_dp, half_pi_low = 6.123233995736766e-17_dp
  integer(int64), parameter :: first_of_arcs = (1023 - 5)*8 - 1
  integer(int64), parameter :: near_half = int(z'7FCE9F73AABB2400', int64)           ! minus the bits of r is near 1/(2 r)
  integer(int64), parameter :: sign_bit = shiftl(1_int64, 63)
  real(dp), parameter :: largest_angle = 1.0e6_dp    ! its number of quarters has 20 bits
  integer(int64), parameter :: exponent_of_1 = shiftl(1023_int64, 52)
  integer(int64), parameter :: fraction = shiftl(1_int64, 52) - 1
  integer(int64), parameter :: first_of_table = int(z'3FE6000000000000', int64) + shiftl(1_int64, 44)    ! see log_r8
  real(dp), parameter :: per_root_pi = 1.5335459613165881e-17_dp         ! what 2/sqrt(pi) has beyond 53 bits
  ! The same for real32
  real(sp), parameter :: short_to_integer = 12582912.0_sp, largest_short_angle = 1.0e5_sp
  real(sp), parameter :: short_ln2_1 = 6.93145752e-01_sp, short_ln2_2 = 1.42860677e-06_sp      ! for log. The first one has 15 bits
  real(sp), parameter :: short_ln2_high = 6.93147182e-01_sp, short_ln2_low = -1.90465421e-09_sp
  real(sp), parameter :: short_half_pi_1 = 1.57079625_sp, short_half_pi_2 = 7.54979013e-08_sp, &
                         short_half_pi_3 = -1.71512451e-15_sp
  integer(int32), parameter :: two_thirds = int(z'3F2AAAAB', int32), short_one = int(z'3F800000', int32)

contains

  pure elemental function exp_r8(x) result(y)
    real(dp), intent(in) :: x
    real(dp) :: y
    real(dp) :: t, k, r, square, p
    integer(int64) :: bits, place
    if (x < -746) then                               ! often in sums with exp(-x**2)
      y = 0
      return
    end if
    t = x*per_part + to_integer                      ! x = k ln(2)/128 + r, |r| < 0.0028
    k = t - to_integer
    bits = transfer(t, 0_int64)
    place = iand(bits, 127_int64)
    r = fused(-k, part_2, fused(-k, part_1, x))      ! the inner sum is exact
    square = r*r
    p = (exp_table(1, place) + r) + (square*(0.5_dp + r*1.6666666666666666e-01_dp) + &
                                     (square*square)*(4.1666666666666664e-02_dp + r*8.3333333333333332e-03_dp))
    y = transfer(transfer(exp_table(2, place), 0_int64) + shiftl(bits, 45), y)
    y = fused(y, p, y)
    y = rare_exp(y, .not. abs(x) <= 708, x)
  end function exp_r8

  !> exp for the rare arguments. Between -746 and -708 the result has fewer bits, which exact_exp looks for with many digits
  pure elemental function outer_exp(x) result(y)
    real(dp), intent(in) :: x
    real(dp) :: y
    if (x > -746 .and. x < -708) then
      y = exact_exp(x + 64)*1.603810890548638e-28_dp           ! exp(-64)
    else
      y = exact_exp(x)
    end if
  end function outer_exp

  ! x = 2**k z with 0.6875 <= z < 1.375. For each of 128 parts of this range, log_table has 1/c for a number c near the middle, and log(c).
  ! Then log(x) = k ln(2) + log(c) + log(1 + r) with r = z/c - 1, |r| < 2**(-7). log(c) is a multiple of 2**(-42) like the first part
  ! of ln(2), so that the sum of both is exact, and what it lacks of the true log(c) is below 2**(-66).
  ! The part with 1 has c = 1, so that the error stays small there.
  pure elemental function log_r8(x) result(y)
    real(dp), intent(in) :: x
    real(dp) :: y
    integer(int64) :: bits, place
    real(dp) :: k, z, r, square, large, high, low
    bits = transfer(x, 0_int64) + (exponent_of_1 - first_of_table)
    k = transfer(ior(shiftr(bits, 52), transfer(4503599627370496.0_dp, 0_int64)), k) - 4503599627371519.0_dp
    place = iand(shiftr(bits, 45), 127_int64)
    z = transfer(iand(bits, fraction) + first_of_table, z)
    r = fused(z, log_table(1, place), -1.0_dp)
    large = k*ln2_1 + log_table(2, place)
    high = large + r
    low = (large - high) + r
    square = r*r
    y = high + (low + (k*ln2_2 + square*((-0.5_dp + r*3.3333333333333331e-01_dp) + &
                                              square*((-2.4999999999049055e-01_dp + r*1.9999999999154716e-01_dp) + &
                                                      square*(-1.6666910458772180e-01_dp + r*1.4285930989869550e-01_dp)))))
    y = rare_log(y, .not. abs(k) <= 1022, x)
  end function log_r8

  ! exp(y log(x)). log(x) has 12 bits more than the result, as it is multiplied by up to 2**10: with the c and log(c) of pow_table, and
  ! sums of two parts
  pure elemental function power_r8_r8(x, y) result(z)
    real(dp), intent(in) :: x, y
    real(dp) :: z
    integer(int64) :: bits, place
    logical :: is_rare
    real(dp) :: k, m, d, r, r_low, large, sum, half, square, high, low, e, e_low, t, a, b, rest, fourth, p, one
    bits = transfer(x, 0_int64) + (exponent_of_1 - first_of_table)
    k = transfer(ior(shiftr(bits, 52), transfer(4503599627370496.0_dp, 0_int64)), k) - 4503599627371519.0_dp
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
    e = y*high
    e_low = y*low + fused(y, high, -e)
    t = e*per_ln2 + to_integer
    k = t - to_integer
    a = e - k*ln2_1
    b = k*ln2_2
    r = a - b
    rest = ((a - r) - b) + e_low
    square = r*r
    fourth = square*square
    p = ((0.5_dp + r*1.6666666666666671e-01_dp) + square*(4.1666666666666671e-02_dp + r*8.3333333333261411e-03_dp)) + &
        fourth*(((1.3888888888883752e-03_dp + r*1.9841269874800493e-04_dp) + &
                 square*(2.4801587325533363e-05_dp + r*2.7557255425746435e-06_dp)) + &
                fourth*((2.7557273661348637e-07_dp + r*2.5105206373957011e-08_dp) + square*2.0914679376583935e-09_dp))
    one = 1 + r
    p = square*p
    z = one + ((r - (one - 1)) + (rest*(one + p) + p))
    z = transfer(transfer(z, 0_int64) + shiftl(transfer(t, 0_int64), 52), z)
    is_rare = .not. (abs(e) <= 708 .and. x >= tiny(x) .and. x <= huge(x))
    z = rare_pow(merge(y, z, is_rare), is_rare, x)
  end function power_r8_r8

  ! erf(r + d) = erf(r) + 2/sqrt(pi) exp(-r**2) (d - r d**2 + ...) with |d| < 2**(-7), from erf_table. Only erf(r) is large
  pure elemental function erf_r8(x) result(y)
    real(dp), intent(in) :: x
    real(dp) :: y
    integer(int64) :: place
    real(dp) :: a, t, d, b, u, r, s, p, square
    a = abs(x)
    if (a > 5.9375_dp) then                          ! single calls leave here, loops with lanes calculate both ways
      y = sign(1.0_dp, x)
      return
    end if
    t = a + 105553116266496.0_dp                     ! 1.5*2**46: rounds to a multiple of 1/64
    place = iand(transfer(t, 0_int64), 511_int64)
    r = erf_table(1, place)
    s = erf_table(3, place)
    d = a - r
    u = r*d
    b = d*d
    square = u*u
    p = u*(((-1 + u*6.6666666666666663e-01_dp) + square*(-3.3333333333333331e-01_dp + u*1.3333333333333333e-01_dp)) + &
           (square*square)*(-4.4444444444444446e-02_dp + u*1.2698412698412698e-02_dp)) + &
        b*(((-3.3333333333333331e-01_dp + u*0.5_dp) + square*((-0.4_dp + u*2.2222222222222221e-01_dp) - &
           square*9.5238095238095233e-02_dp)) + &
           b*((0.1_dp - u*1.6666666666666666e-01_dp) + (square*1.4285714285714285e-01_dp - b*2.3809523809523808e-02_dp)))
    a = s*d
    t = erf_table(2, place) + a
    y = sign(t + (((erf_table(2, place) - t) + a) + (fused(s, d, -a) + d*(s*p + per_root_pi))), x)
  end function erf_r8

  ! erfc(c + d) = erfc(c) - 2/sqrt(pi) exp(-c**2) (d - c d**2 + ...) with |d| <= 2**(-8), from erfc_table, for x < 6.
  ! For negative x it is 2 - erfc(-x)
  pure elemental function erfc_r8(x) result(y)
    real(dp), intent(in) :: x
    real(dp) :: y
    integer(int64) :: place
    real(dp) :: a, t, c, d, b, u, s, p, square, base, side, high, low
    a = min(abs(x), 6.0_dp)
    t = a + 52776558133248.0_dp                      ! 1.5*2**45: rounds to a multiple of 1/128
    place = iand(transfer(t, 0_int64), 1023_int64)
    c = t - 52776558133248.0_dp
    d = a - c
    u = c*d
    b = d*d
    square = u*u
    p = u*(((-1 + u*6.6666666666666663e-01_dp) + square*(-3.3333333333333331e-01_dp + u*1.3333333333333333e-01_dp)) + &
           (square*square)*((-4.4444444444444446e-02_dp + u*1.2698412698412698e-02_dp) - square*3.1746031746031746e-03_dp)) + &
        b*(((-3.3333333333333331e-01_dp + u*0.5_dp) + square*((-0.4_dp + u*2.2222222222222221e-01_dp) + &
           square*(-9.5238095238095233e-02_dp + u*3.3333333333333333e-02_dp))) + &
           b*((0.1_dp - u*1.6666666666666666e-01_dp) + (square*1.4285714285714285e-01_dp - b*2.3809523809523808e-02_dp)))
    side = sign(1.0_dp, x)
    base = 1 - side
    high = base + side*erfc_table(1, place)
    low = ((base - high) + side*erfc_table(1, place)) + side*erfc_table(2, place)
    s = -side*erfc_table(3, place)
    a = s*d
    t = high + a
    y = t + (((high - t) + a) + (low + (fused(s, d, -a) + a*p)))
    y = rare_erfc(y, .not. x < 6, x)
  end function erfc_r8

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

  pure elemental function tan_r8(x) result(y)        ! sine over cosine, or for an odd number of quarters -cosine over sine
    real(dp), intent(in) :: x
    real(dp) :: y
    integer(int64) :: number
    real(dp) :: t, k, a, b, r, back, rest, z, w, half, one, low, above, above_low, below, below_low, per, q
    t = x*per_half_pi + to_integer                   ! as in wave
    k = t - to_integer
    a = x - k*half_pi_1
    b = k*half_pi_2
    r = a - b
    back = r - a
    rest = k*half_pi_3 - ((a - (r - back)) - (b + back))
    z = r*r
    w = z*z
    half = 0.5_dp*z
    one = 1 - half
    low = rest*(one + w*4.1666666666666664e-02_dp) - z*r*((-1.6666666666666666e-01_dp + z*8.3333333333309480e-03_dp) + &
               w*((-1.9841269836758574e-04_dp + z*2.7557316102552439e-06_dp) + &
               w*(-2.5051131845003624e-08_dp + z*1.5918129294866608e-10_dp)))
    above = r - low
    above_low = (r - above) - low
    low = (((1 - one) - half) - 0.5_dp*fused(r, r, -z)) + (w*((4.1666666666666664e-02_dp + z*(-1.3888888888887398e-03_dp)) + &
                                        w*((2.4801587298765689e-05_dp + z*(-2.7557317271729793e-07_dp)) + &
                                        w*(2.0876146268403199e-09_dp + z*(-1.1382632425521717e-11_dp)))) + &
                                rest*(r - z*r*1.6666666666666666e-01_dp))
    below = one + low
    below_low = (one - below) + low
    number = transfer(t, 0_int64)
    if (iand(number, 1_int64) /= 0) then
      q = above
      above = -below
      below = q
      q = above_low
      above_low = -below_low
      below_low = q
    end if
    per = 1/below
    q = above*per
    y = sign(q + (fused(-q, below, above) + (above_low - q*below_low))*per, q)
    y = rare_tan(y, .not. abs(x) <= largest_angle, x)
  end function tan_r8

  ! atan(a) = angle + atan(r) with r = (p a - q)/(q a + p), abs(r) < 1/32. atan_table has p, q and the angle as a sum
  pure elemental function atan_r8(x) result(y)
    real(dp), intent(in) :: x
    real(dp) :: y
    integer(int64) :: place
    real(dp) :: a, b, r
    a = abs(x)
    if (a > 1.0e30_dp) a = 1.0e30_dp
    b = a
    if (.not. b >= 0.03_dp) b = 0.03_dp
    if (b > 33) b = 33
    place = shiftr(transfer(b, 0_int64), 49) - first_of_arcs
    r = fused(atan_table(1, place), a, -atan_table(2, place))/fused(atan_table(2, place), a, atan_table(1, place))
    y = sign(atan_table(3, place) + (r + (atan_table(4, place) + arc_rest(r))), x)
  end function atan_r8

  pure elemental function atan2_r8(y, x) result(angle)         ! as atan, with a quotient whose parts have no error
    real(dp), intent(in) :: y, x
    real(dp) :: angle
    integer(int64) :: place
    real(dp) :: a, b, p, q, v, r, s, high, turned
    a = abs(y)
    b = abs(x)
    q = a/b
    if (.not. q >= 0.03_dp) q = 0.03_dp
    if (q > 33) q = 33
    place = shiftr(transfer(q, 0_int64), 49) - first_of_arcs
    p = atan_table(1, place)
    q = atan_table(2, place)
    v = q*b
    a = fused(p, a, -v) - fused(q, b, -v)
    b = fused(q, abs(y), p*b)
    s = 1/b
    r = a*s
    r = r + ((atan_table(4, place) + arc_rest(r)) + fused(-r, b, a)*s)
    high = atan_table(3, place)
    turned = 2*half_pi_high - high
    if (transfer(x, 0_int64) < 0) then
      r = (((2*half_pi_high - turned) - high) + 2*half_pi_low) - r
      high = turned
    end if
    angle = sign(high + r, y)
    s = abs(x) + abs(y)
    angle = rare_atan2(merge(x, angle, .not. (s > 1.0e-140_dp .and. s < 1.0e140_dp)), &
                       .not. (s > 1.0e-140_dp .and. s < 1.0e140_dp), y)
  end function atan2_r8

  pure elemental function arc_rest(r) result(y)      ! atan(r) - r for abs(r) < 1/32
    real(dp), intent(in) :: r
    real(dp) :: y
    real(dp) :: s
    s = r*r
    y = r*s*((-3.3333333333333270e-01_dp + s*1.9999999997886797e-01_dp) + &
             (s*s)*(-1.4285703464607349e-01_dp + s*1.1093375583013043e-01_dp))
  end function arc_rest

  ! For a > 1/2, asin(a) = pi/2 - 2 asin(s), s**2 = (1 - a)/2. The rest of the root is the second part
  pure elemental function asin_r8(x) result(y)
    real(dp), intent(in) :: x
    real(dp) :: y
    real(dp) :: a, z, s, p, root, high
    a = abs(x)
    z = a*a
    if (a > 0.5_dp) z = 0.5_dp*(1 - a)
    root = sqrt(z)
    s = a
    if (a > 0.5_dp) s = root
    p = s*z*arc_part(z)
    high = half_pi_high - 2*root
    y = high + (((half_pi_high - high) - 2*root) + (half_pi_low - 2*(p + rest_of_root(root, z))))
    y = sign(merge(y, a + p, a > 0.5_dp), x)
  end function asin_r8

  pure elemental function acos_r8(x) result(y)       ! from pi, pi/2 or 0 that what asin adds
    real(dp), intent(in) :: x
    real(dp) :: y
    real(dp) :: a, z, s, p, root, high, low, sum
    a = abs(x)
    z = a*a
    if (a > 0.5_dp) z = 0.5_dp*(1 - a)
    root = sqrt(z)
    s = a
    if (a > 0.5_dp) s = root
    p = s*z*arc_part(z)
    low = -2*(p + rest_of_root(root, z))
    s = ieor_sign(merge(-2*root, s, a > 0.5_dp), x)
    p = ieor_sign(merge(low, p, a > 0.5_dp), x)
    high = half_pi_high
    low = half_pi_low
    if (a > 0.5_dp) high = 0
    if (a > 0.5_dp) low = 0
    if (x < -0.5_dp) high = 2*half_pi_high
    if (x < -0.5_dp) low = 2*half_pi_low
    sum = high - s
    y = sum + (((high - sum) - s) + (low - p))
  end function acos_r8

  ! What root has to get to be the square root of z: (z - root**2)/(2 root). That is at most half a unit in the last place, for which
  ! the reciprocal from a difference of the exponents is near enough, with an error below 6 percent
  pure elemental function rest_of_root(root, z) result(rest)
    real(dp), intent(in) :: root, z
    real(dp) :: rest
    rest = fused(-root, root, z)*transfer(near_half - transfer(root, 0_int64), rest)
  end function rest_of_root

  pure elemental function arc_part(z) result(p)      ! (asin(r) - r)/r**3, z = r**2 < 1/4
    real(dp), intent(in) :: z
    real(dp) :: p
    real(dp) :: w, v
    w = z*z
    v = w*w
    p = ((1.6666666666666669e-01_dp + z*7.4999999999984329e-02_dp) + &
         w*(4.4642857146355429e-02_dp + z*3.0381944138531247e-02_dp)) + &
        v*(((2.2372172942149889e-02_dp + z*1.7352392720869973e-02_dp) + &
            w*(1.3971212973552933e-02_dp + z*1.1479177415184906e-02_dp)) + &
           v*(((1.0322814350185779e-02_dp + z*5.4575067186403581e-03_dp) + &
               w*(1.7400879442694021e-02_dp - z*1.4851887071247204e-02_dp)) + &
              v*2.8757851367421566e-02_dp))
  end function arc_part

  pure elemental function ieor_sign(x, y) result(z)  ! x with the other sign if y has one
    real(dp), intent(in) :: x, y
    real(dp) :: z
    z = transfer(ieor(transfer(x, 0_int64), iand(transfer(y, 0_int64), sign_bit)), z)
  end function ieor_sign

  pure elemental function sine_part(z) result(p)     ! (sinh(r) - r)/r**3, z = r**2
    real(dp), intent(in) :: z
    real(dp) :: p
    real(dp) :: w
    w = z*z
    p = ((1.6666666666666666e-01_dp + z*8.3333333333333332e-03_dp) + &
         w*((1.9841269841263304e-04_dp + z*2.7557319247204789e-06_dp) + &
         w*(2.5052071109214447e-08_dp + z*1.6086622436215554e-10_dp)))
  end function sine_part

  pure elemental function cosine_part(z) result(p)   ! (cosh(r) - 1)/z
    real(dp), intent(in) :: z
    real(dp) :: p
    real(dp) :: w
    w = z*z
    p = ((0.5_dp + z*4.1666666666666664e-02_dp) + w*((1.3888888888888892e-03_dp + z*2.4801587301575863e-05_dp) + &
         w*((2.7557319251195953e-07_dp + z*2.0876723766810705e-09_dp) + w*1.1490855116406560e-11_dp)))
  end function cosine_part

  ! sinh(k ln(2) + r) = sinh(k ln(2)) cosh(r) + cosh(k ln(2)) sinh(r)
  pure elemental function sinh_r8(x) result(y)
    real(dp), intent(in) :: x
    real(dp) :: y
    real(dp) :: a, t, k, b, c, r, rest, z, sine, cosine, up, down
    a = abs(x)
    t = a*per_ln2 + to_integer                       ! a = k ln(2) + r + rest
    k = t - to_integer
    b = a - k*ln2_1
    c = k*ln2_2
    r = b - c
    rest = (b - r) - c
    z = r*r
    sine = rest + z*r*sine_part(z)
    cosine = r*rest + z*cosine_part(z)
    up = transfer(shiftl(transfer(t, 0_int64) + 1022, 52), up)           ! 2**(k - 1) and 2**(-k - 1)
    down = transfer(shiftl(1022 - transfer(t, 0_int64), 52), down)
    b = up - down
    c = up + down
    y = sign(sum_of(b, c, r, (b*cosine + c*sine) + (((up - b) - down) + ((up - c) + down)*r)), x)
    y = rare_sinh(y, .not. a <= 708, x)
  end function sinh_r8

  pure elemental function cosh_r8(x) result(y)
    real(dp), intent(in) :: x
    real(dp) :: y
    real(dp) :: a, t, k, b, c, r, rest, z, sine, cosine, up, down
    a = abs(x)
    t = a*per_ln2 + to_integer                       ! a = k ln(2) + r + rest
    k = t - to_integer
    b = a - k*ln2_1
    c = k*ln2_2
    r = b - c
    rest = (b - r) - c
    z = r*r
    sine = rest + z*r*sine_part(z)
    cosine = r*rest + z*cosine_part(z)
    up = transfer(shiftl(transfer(t, 0_int64) + 1022, 52), up)           ! 2**(k - 1) and 2**(-k - 1)
    down = transfer(shiftl(1022 - transfer(t, 0_int64), 52), down)
    b = up - down
    c = up + down
    y = sum_of(c, b, r, (c*cosine + b*sine) + (((up - c) + down) + ((up - b) - down)*r))
    y = rare_cosh(y, .not. a <= 708, x)
  end function cosh_r8

  pure elemental function sum_of(a, b, r, low) result(y)       ! a + b r + low. a is the largest term or 0
    real(dp), intent(in) :: a, b, r, low
    real(dp) :: y
    real(dp) :: p
    p = b*r
    y = a + p
    y = y + (((a - y) + p) + (fused(b, r, -p) + low))
  end function sum_of

  pure elemental function tanh_r8(x) result(y)
    real(dp), intent(in) :: x
    real(dp) :: y
    real(dp) :: a, t, k, b, c, r, rest, z, sine, cosine, up, down, above, above_low, below, below_low, q
    a = abs(x)
    if (a > 22) a = 22                               ! tanh(a) is 1 from here on
    t = a*per_ln2 + to_integer                       ! a = k ln(2) + r + rest
    k = t - to_integer
    b = a - k*ln2_1
    c = k*ln2_2
    r = b - c
    rest = (b - r) - c
    z = r*r
    sine = rest + z*r*sine_part(z)
    cosine = r*rest + z*cosine_part(z)
    up = transfer(shiftl(transfer(t, 0_int64) + 1022, 52), up)           ! 2**(k - 1) and 2**(-k - 1)
    down = transfer(shiftl(1022 - transfer(t, 0_int64), 52), down)
    b = up - down
    c = up + down
    t = c*r
    above = b + t
    above_low = ((b - above) + t) + (fused(c, r, -t) + ((b*cosine + c*sine) + (((up - b) - down) + ((up - c) + down)*r)))
    t = b*r
    rest = fused(b, r, -t) + (c*cosine + b*sine)
    z = t + rest
    below = c + z
    below_low = ((c - below) + z) + (((t - z) + rest) + (((up - c) + down) + ((up - b) - down)*r))
    t = 1/below
    q = above*t
    y = sign(q + (fused(-q, below, above) + (above_low - q*below_low))*t, x)
  end function tanh_r8

  ! log(x + low) factor, where factor is a sum too. The method is that of log_r8
  pure elemental function log_of_sum(x, low, factor, factor_low) result(y)
    real(dp), intent(in) :: x, low, factor, factor_low
    real(dp) :: y
    integer(int64) :: bits, place
    real(dp) :: k, r, first, second, square, large, high, rest, p
    bits = transfer(x, 0_int64) + (exponent_of_1 - first_of_table)
    k = transfer(ior(shiftr(bits, 52), transfer(4503599627370496.0_dp, 0_int64)), k) - 4503599627371519.0_dp
    place = iand(shiftr(bits, 45), 127_int64)
    first = fused(transfer(iand(bits, fraction) + first_of_table, r), log_table(1, place), -1.0_dp)
    second = low*transfer(shiftl(2046_int64, 52) - iand(bits, not(fraction)), r)*log_table(1, place)       ! low/2**k/c
    r = first + second
    large = k*ln2_1 + log_table(2, place)
    high = large + r
    rest = ((large - high) + r) + ((first - r) + second)
    square = r*r
    rest = rest + (k*ln2_2 + square*((-0.5_dp + r*3.3333333333333331e-01_dp) + &
                                     square*((-2.4999999999049055e-01_dp + r*1.9999999999154716e-01_dp) + &
                                             square*(-1.6666910458772180e-01_dp + r*1.4285930989869550e-01_dp))))
    p = high*factor
    y = p + (fused(high, factor, -p) + (high*factor_low + rest*factor))
  end function log_of_sum

  pure elemental function log10_r8(x) result(y)
    real(dp), intent(in) :: x
    real(dp) :: y
    y = rare_log10(log_of_sum(x, 0.0_dp, 0.4342944819032518_dp, 1.098319650216765e-17_dp), &
                   .not. (x >= tiny(x) .and. x <= 1.0e300_dp), x)
  end function log10_r8

  pure elemental function asinh_r8(x) result(y)      ! log(1 + a + a**2/(1 + sqrt(1 + a**2)))
    real(dp), intent(in) :: x
    real(dp) :: y
    real(dp) :: a, b, u, h, t
    a = abs(x)
    b = a*a/(1 + sqrt(fused(a, a, 1.0_dp)))
    u = a + b
    h = 1 + u
    t = h - 1
    y = log_of_sum(h, ((1 - (h - t)) + (u - t)) + ((a - u) + b), 1.0_dp, 0.0_dp)
    y = rare_asinh(sign(y, x), .not. a <= 1.0e150_dp, x)
  end function asinh_r8

  pure elemental function acosh_r8(x) result(y)      ! log(x + g), g = sqrt(x**2 - 1)
    real(dp), intent(in) :: x
    real(dp) :: y
    real(dp) :: p, w, g, h
    p = x*x
    w = p - 1
    g = sqrt(w)
    h = x + g
    y = log_of_sum(h, ((x - h) + g) + (fused(-g, g, w) + (fused(x, x, -p) + ((p - w) - 1)))/(2*g + tiny(g)), 1.0_dp, 0.0_dp)
    y = rare_acosh(y, .not. (x >= 1 .and. x <= 1.0e150_dp), x)
  end function acosh_r8

  pure elemental function atanh_r8(x) result(y)      ! log(1 + 2a/(1 - a))/2
    real(dp), intent(in) :: x
    real(dp) :: y
    real(dp) :: a, d, per, q, h, t
    a = abs(x)
    d = 1 - a
    per = 1/d
    q = 2*a*per
    h = 1 + q
    t = h - 1
    y = log_of_sum(h, ((1 - (h - t)) + (q - t)) + (fused(-q, d, 2*a) - q*((1 - d) - a))*per, 0.5_dp, 0.0_dp)
    y = rare_atanh(sign(y, x), .not. a < 1, x)
  end function atanh_r8

  pure elemental function hypot_r8(x, y) result(z)
    real(dp), intent(in) :: x, y
    real(dp) :: z
    real(dp) :: square
    logical :: is_rare
    square = max(abs(x), abs(y))
    square = fused(square, square, min(abs(x), abs(y))**2)
    is_rare = .not. (abs(x) < 1.0e150_dp .and. abs(y) < 1.0e150_dp .and. (square > 1.0e-280_dp .or. abs(x) + abs(y) <= 0))
    z = sqrt(square)
    z = rare_hypot(merge(y, z, is_rare), is_rare, x)
  end function hypot_r8

  ! The functions for real32 that calculate with real64: in practice always the real next to the exact value
  pure elemental function exp_r4(x) result(y)        ! x = k ln(2) + r
    real(sp), intent(in) :: x
    real(sp) :: y
    real(dp) :: t, k, r, square
    t = fused(real(x, dp), per_ln2, to_integer)
    k = t - to_integer
    r = fused(-k, 0.6931471805599453_dp, real(x, dp))
    square = r*r
    r = (1 + r) + square*((5.0000000808069855e-01_dp + r*1.6666666790074061e-01_dp) + &
                          square*((4.1666263136058854e-02_dp + r*8.3332805081995035e-03_dp) + &
                                  square*(1.3946446562988130e-03_dp + r*1.9909646356375022e-04_dp)))
    y = real(transfer(transfer(r, 0_int64) + shiftl(transfer(t, 0_int64), 52), r), sp)
    y = rare_exp_r4(y, .not. abs(x) <= 88, x)
  end function exp_r4

  ! x = 2**k m with 2/3 <= m < 4/3, and log(m) = 2 artanh((m - 1)/(m + 1))
  pure elemental function log_r4(x) result(y)
    real(sp), intent(in) :: x
    real(sp) :: y
    integer(int64), parameter :: lowest = int(z'3FE5555555555555', int64)
    integer(int64) :: bits
    real(dp) :: k, m, s, z
    bits = transfer(real(x, dp), 0_int64) + (exponent_of_1 - lowest)
    k = transfer(ior(shiftr(bits, 52), transfer(4503599627370496.0_dp, 0_int64)), k) - 4503599627371519.0_dp
    m = transfer(iand(bits, fraction) + lowest, m)
    s = (m - 1)/(m + 1)
    s = s + s
    z = s*s
    y = real(fused(k, 0.6931471805599453_dp, s + (s*z)*((8.3333323562870321e-02_dp + z*1.2500431625683001e-02_dp) + &
                                                        (z*z)*(2.2255875604949948e-03_dp + z*4.7521268628385139e-04_dp))), sp)
    y = rare_log_r4(y, .not. (x > 0 .and. x <= huge(x)), x)
  end function log_r4

  pure elemental function sin_r4(x) result(y)        ! x = k pi + r
    real(sp), intent(in) :: x
    real(sp) :: y
    y = long_wave(x, 0.0_dp)
    y = rare_sin_r4(y, .not. abs(x) <= largest_short_angle, x)
  end function sin_r4

  pure elemental function cos_r4(x) result(y)        ! sin(x + pi/2)
    real(sp), intent(in) :: x
    real(sp) :: y
    y = long_wave(x, 0.5_dp)
    y = rare_cos_r4(y, .not. abs(x) <= largest_short_angle, x)
  end function cos_r4

  pure elemental function long_wave(x, turn) result(y)         ! sin(x + turn pi)
    real(sp), intent(in) :: x
    real(dp), intent(in) :: turn
    real(sp) :: y
    real(dp) :: t, k, r, z, w
    t = fused(real(x, dp), 0.3183098861837907_dp, turn) + to_integer
    k = (t - to_integer) - turn
    r = fused(-k, 2*half_pi_low, fused(-k, 2*half_pi_high, real(x, dp)))
    z = r*r
    w = z*z
    r = r*(1 - z*((1.6666666572953806e-01_dp - z*8.3333295291883689e-03_dp) + &       ! keeps the sign of -0
                  w*((1.9840707847942082e-04_dp - z*2.7518618902791824e-06_dp) + w*2.3787235025552832e-08_dp)))
    y = real(transfer(ieor(transfer(r, 0_int64), shiftl(transfer(t, 0_int64), 63)), r), sp)
  end function long_wave

  ! The same in real32 alone, which has twice as many lanes, with errors up to 1 unit in the last place
  ! x = k ln(2)_high + r, which is exact, and |r| < 0.35. What the small part of ln(2) adds is at most 2**(-22). For this exp(r) is
  ! close enough to a line
  pure elemental function short_exp_r4(x) result(y)
    real(sp), intent(in) :: x
    real(sp) :: y
    real(sp) :: t, k, r, square, p
    t = x*1.44269504_sp + short_to_integer
    k = t - short_to_integer
    r = short_fused(-k, short_ln2_high, x)
    square = r*r
    p = (0.5_sp + r*1.666651666e-01_sp) + square*((4.166645557e-02_sp + r*8.369089104e-03_sp) + square*1.393575803e-03_sp)
    y = 1 + (r + short_fused(square, p, k*(1.96179384e-09_sp + r*1.94274729e-09_sp)))
    y = transfer(transfer(y, 0_int32) + shiftl(transfer(t, 0_int32), 23), y)
    y = rare_exp_r4(y, .not. abs(x) <= 87, x)
  end function short_exp_r4

  ! x = 2**k (1 + f) with 2/3 <= 1 + f < 4/3
  pure elemental function short_log_r4(x) result(y)
    real(sp), intent(in) :: x
    real(sp) :: y
    integer(int32) :: bits
    real(sp) :: k, f, square, fourth, large, high, low, p
    bits = transfer(x, 0_int32) + (short_one - two_thirds)
    k = real(shiftr(bits, 23) - 127, sp)
    f = transfer(iand(bits, 8388607_int32) + two_thirds, f) - 1
    square = f*f
    large = k*short_ln2_1
    high = large + f
    low = (large - high) + f
    fourth = square*square
    p = ((3.333320618e-01_sp - f*2.499981374e-01_sp) + square*(2.001085132e-01_sp - f*1.667985320e-01_sp)) + &
        fourth*((1.399970800e-01_sp - f*1.219217628e-01_sp) + square*(1.401109695e-01_sp - f*1.286002994e-01_sp))
    y = high + (low + short_fused(-0.5_sp*f, f, k*short_ln2_2 + (f*square)*p))
    y = rare_log_r4(y, .not. abs(k) <= 125, x)       ! also if x is no normal positive number
  end function short_log_r4

  pure elemental function short_sin_r4(x) result(y)
    real(sp), intent(in) :: x
    real(sp) :: y
    y = rare_sin_r4(short_wave(x, 0_int32), .not. abs(x) <= largest_short_angle, x)
  end function short_sin_r4

  pure elemental function short_cos_r4(x) result(y)
    real(sp), intent(in) :: x
    real(sp) :: y
    y = rare_cos_r4(short_wave(x, 1_int32), .not. abs(x) <= largest_short_angle, x)
  end function short_cos_r4

  pure elemental function short_wave(x, quarters) result(y)    ! sin(x + quarters pi/2)
    real(sp), intent(in) :: x
    integer(int32), intent(in) :: quarters
    real(sp) :: y
    real(sp) :: t, k, first, second, lost, r, rest, z, sine, cosine, one
    integer(int32) :: number
    t = x*0.636619747_sp + short_to_integer
    k = t - short_to_integer
    first = short_fused(-k, short_half_pi_1, x)      ! exact, a multiple of 2**(-23)
    second = k*short_half_pi_2
    lost = short_fused(k, short_half_pi_2, -second)
    r = first - second
    rest = short_fused(k, short_half_pi_3, lost - ((first - r) - second))          ! near a zero r has few correct bits
    z = r*r
    sine = r - (rest + (r*z)*(1.666664630e-01_sp - z*(8.331789635e-03_sp - z*1.947612036e-04_sp)))     ! keeps the sign of -0
    one = short_fused(-0.5_sp, z, 1.0_sp)
    cosine = one + (short_fused(-0.5_sp, z, 1 - one) + &
                    ((z*z)*(4.166664556e-02_sp + z*(-1.388731296e-03_sp + z*2.443297126e-05_sp)) + r*rest))
    number = transfer(t, 0_int32) + quarters
    y = merge(cosine, sine, iand(number, 1_int32) /= 0)
    y = transfer(ieor(transfer(y, 0_int32), shiftl(iand(number, 2_int32), 30)), y)
  end function short_wave

  ! 2**(y log2(x)), with 128 parts for both functions
  pure elemental function power_r4_r4(x, y) result(z)
    real(sp), intent(in) :: x, y
    real(sp) :: z
    integer(int64) :: bits, place
    real(dp) :: k, r, square, e, t
    logical :: is_rare
    bits = transfer(real(x, dp), 0_int64) + (exponent_of_1 - first_of_table)
    k = transfer(ior(shiftr(bits, 52), transfer(4503599627370496.0_dp, 0_int64)), k) - 4503599627371519.0_dp
    place = iand(shiftr(bits, 45), 127_int64)
    r = fused(transfer(iand(bits, fraction) + first_of_table, r), log2_table(1, place), -1.0_dp)
    square = r*r
    e = (fused(k, 128.0_dp, log2_table(2, place)) + r*1.8466496522856278e+02_dp) + &
        square*((-9.2332482612539877e+01_dp + r*6.1556230863271125e+01_dp) - square*4.6167276686209185e+01_dp)
    e = e*y
    t = e + to_integer
    r = e - (t - to_integer)
    bits = transfer(t, 0_int64)
    place = iand(bits, 127_int64)
    k = transfer(transfer(exp_table(2, place), 0_int64) + shiftl(bits, 45), k)
    z = real(k*(1 + r*(5.4152156564278593e-03_dp + r*1.4662266866431354e-05_dp)), sp)
    is_rare = .not. (abs(real(e, sp)) <= 16128 .and. x >= tiny(x) .and. x <= huge(x))  ! 2**126
    z = rare_pow_r4(merge(y, z, is_rare), is_rare, x)
  end function power_r4_r4

  pure elemental function rare_exp(y, is_rare, x) result(z)
    real(dp), intent(in) :: y, x
    logical, intent(in) :: is_rare
    real(dp) :: z
    z = y
    if (is_rare) z = outer_exp(x)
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

  pure elemental function rare_tan(y, is_rare, x) result(z)
    real(dp), intent(in) :: y, x
    logical, intent(in) :: is_rare
    real(dp) :: z
    z = y
    if (is_rare) z = exact_tan(x)
  end function rare_tan

  pure elemental function rare_sinh(y, is_rare, x) result(z)
    real(dp), intent(in) :: y, x
    logical, intent(in) :: is_rare
    real(dp) :: z
    z = y
    if (is_rare) z = exact_sinh(x)
  end function rare_sinh

  pure elemental function rare_cosh(y, is_rare, x) result(z)
    real(dp), intent(in) :: y, x
    logical, intent(in) :: is_rare
    real(dp) :: z
    z = y
    if (is_rare) z = exact_cosh(x)
  end function rare_cosh

  pure elemental function rare_log10(y, is_rare, x) result(z)
    real(dp), intent(in) :: y, x
    logical, intent(in) :: is_rare
    real(dp) :: z
    z = y
    if (is_rare) z = exact_log10(x)
  end function rare_log10

  pure elemental function rare_asinh(y, is_rare, x) result(z)
    real(dp), intent(in) :: y, x
    logical, intent(in) :: is_rare
    real(dp) :: z
    z = y
    if (is_rare) z = exact_asinh(x)
  end function rare_asinh

  pure elemental function rare_acosh(y, is_rare, x) result(z)
    real(dp), intent(in) :: y, x
    logical, intent(in) :: is_rare
    real(dp) :: z
    z = y
    if (is_rare) z = exact_acosh(x)
  end function rare_acosh

  pure elemental function rare_atanh(y, is_rare, x) result(z)
    real(dp), intent(in) :: y, x
    logical, intent(in) :: is_rare
    real(dp) :: z
    z = y
    if (is_rare) z = exact_atanh(x)
  end function rare_atanh

  pure elemental function rare_atan2(y, is_rare, x) result(z)   ! y is the second argument if it is rare
    real(dp), intent(in) :: y, x
    logical, intent(in) :: is_rare
    real(dp) :: z
    z = y
    if (is_rare) z = exact_atan2(x, y)
  end function rare_atan2

  pure elemental function rare_pow(y, is_rare, x) result(z)     ! y is the second argument if it is rare
    real(dp), intent(in) :: y, x
    logical, intent(in) :: is_rare
    real(dp) :: z
    z = y
    if (is_rare) z = exact_power(x, y)
  end function rare_pow

  pure elemental function rare_hypot(y, is_rare, x) result(z)   ! y is the second argument if it is rare
    real(dp), intent(in) :: y, x
    logical, intent(in) :: is_rare
    real(dp) :: z
    z = y
    if (is_rare) z = exact_hypot(x, y)
  end function rare_hypot

  pure elemental function rare_erfc(y, is_rare, x) result(z)
    real(dp), intent(in) :: y, x
    logical, intent(in) :: is_rare
    real(dp) :: z
    z = y
    if (is_rare) z = outer_erfc(x)
  end function rare_erfc

  pure elemental function rare_exp_r4(y, is_rare, x) result(z)
    real(sp), intent(in) :: y, x
    logical, intent(in) :: is_rare
    real(sp) :: z
    z = y
    if (is_rare) z = exact_short_exp(x)
  end function rare_exp_r4

  pure elemental function rare_log_r4(y, is_rare, x) result(z)
    real(sp), intent(in) :: y, x
    logical, intent(in) :: is_rare
    real(sp) :: z
    z = y
    if (is_rare) z = exact_short_log(x)
  end function rare_log_r4

  pure elemental function rare_sin_r4(y, is_rare, x) result(z)
    real(sp), intent(in) :: y, x
    logical, intent(in) :: is_rare
    real(sp) :: z
    z = y
    if (is_rare) z = exact_short_sin(x)
  end function rare_sin_r4

  pure elemental function rare_cos_r4(y, is_rare, x) result(z)
    real(sp), intent(in) :: y, x
    logical, intent(in) :: is_rare
    real(sp) :: z
    z = y
    if (is_rare) z = exact_short_cos(x)
  end function rare_cos_r4

  pure elemental function rare_pow_r4(y, is_rare, x) result(z)  ! y is the second argument if it is rare
    real(sp), intent(in) :: y, x
    logical, intent(in) :: is_rare
    real(sp) :: z
    z = y
    if (is_rare) z = exact_short_power(x, y)
  end function rare_pow_r4

end module fortrt_fast
