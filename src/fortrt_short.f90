!> Elementary functions of real32 that calculate with real32 only, so that 32 bytes hold 8 of them. Each error is below 1 unit in the
!> last place, see test/test_short.f90. Programs take them with -O3, if the processor has a product and a sum with one rounding.
!>
!> The large term comes last, as in fortrt_fast, and what a rounded sum or product has lost goes into the small ones. Arguments for
!> which a form does not hold go to outer_..., behind one test for all lanes
module fortrt_short
  use, intrinsic :: iso_fortran_env, only: int32, real32, real64
  use fortrt_ieee, only: fused => ieee_fma_r4
  use fortrt_mathematics, only: tan_r8, log10_r8, asinh_r8, acosh_r8, atanh_r8, hypot_r8, atan2_r8
  implicit none
  private
  public :: tan_short_r4, atan_short_r4, atan2_short_r4, asin_short_r4, acos_short_r4, sinh_short_r4, cosh_short_r4, tanh_short_r4
  public :: log10_short_r4, asinh_short_r4, acosh_short_r4, atanh_short_r4, hypot_short_r4, erf_short_r4
  public :: outer_tan, outer_log10, outer_asinh, outer_acosh, outer_atanh, outer_hypot, outer_atan2
  public :: rare_tan, rare_log10, rare_asinh, rare_acosh, rare_atanh, rare_hypot, rare_atan2

  integer, parameter :: sp = real32, dp = real64
  real(sp), parameter :: to_integer = 12582912.0_sp                      ! adding it rounds to an integer, then in the last bits
  real(sp), parameter :: largest_angle = 1.0e5_sp
  ! Constants as sums. The first parts of ln2_1 and log10_2_1 have 15 bits, so that their products with exponents are exact
  real(sp), parameter :: half_pi_1 = 1.57079625_sp, half_pi_2 = 7.54979013e-08_sp, half_pi_3 = -1.71512451e-15_sp
  real(sp), parameter :: half_pi = 1.57079637_sp, half_pi_low = -4.37113883e-08_sp
  real(sp), parameter :: ln2 = 6.93147182e-01_sp, ln2_low = -1.90465421e-09_sp
  real(sp), parameter :: ln2_1 = 6.93145752e-01_sp, ln2_2 = 1.42860677e-06_sp
  real(sp), parameter :: log10_2_1 = 3.01025391e-01_sp, log10_2_2 = 4.60503907e-06_sp
  real(sp), parameter :: log10_e = 4.34294492e-01_sp, log10_e_low = -1.01030165e-08_sp
  integer(int32), parameter :: two_thirds = int(z'3F2AAAAB', int32), one_bits = int(z'3F800000', int32)

contains

  pure elemental function tan_short_r4(x) result(y)  ! x = k pi/2 + r - rest. For odd k -1/tan(r - rest)
    real(sp), intent(in) :: x
    real(sp) :: y
    real(sp) :: t, k, first, second, lost, r, rest, z, w, cube, part, high, low, per
    t = x*0.636619747_sp + to_integer
    k = t - to_integer
    first = fused(-k, half_pi_1, x)
    second = k*half_pi_2
    lost = fused(k, half_pi_2, -second)
    r = first - second
    rest = fused(k, half_pi_3, lost) - ((first - r) - second)
    z = r*r
    w = z*z
    cube = z*r
    part = fused(z, fused(w*w, fused(z, 4.410465714e-03_sp, 1.452399374e-05_sp), &
          fused(w, fused(z, 1.090068836e-02_sp, 2.125424892e-02_sp), fused(z, 5.406611785e-02_sp, 1.333259791e-01_sp))), &
                 3.333335221e-01_sp)
    high = fused(cube, part, r)
    low = fused(rest, high*high, rest) - fused(cube, part, (fused(z, r, -cube) + fused(r, r, -z)*r)*part)
    high = r - low
    per = -1/high
    y = merge(per + per*(fused(per, high, 1.0_sp) + per*((r - high) - low)), high, iand(transfer(t, 0_int32), 1_int32) /= 0)
    y = rare_tan(y, .not. abs(x) <= largest_angle, x)
  end function tan_short_r4

  pure elemental function atan_short_r4(x) result(y)
    real(sp), intent(in) :: x
    real(sp) :: y
    real(sp) :: a
    a = abs(x)
    if (a > 1.0e30_sp) a = 1.0e30_sp                 ! the same result, and infinity needs no care
    y = sign(arc(merge(1.0_sp, a, a > 1), merge(a, 1.0_sp, a > 1), merge(-1.0_sp, 1.0_sp, a > 1), merge(half_pi, 0.0_sp, a > 1)), x)
  end function atan_short_r4

  pure elemental function atan2_short_r4(y, x) result(angle)
    real(sp), intent(in) :: y, x
    real(sp) :: angle
    real(sp) :: a, b, small, large
    logical :: is_steep, is_rare
    a = abs(y)
    b = abs(x)
    is_steep = a > b
    small = merge(b, a, is_steep)
    large = merge(a, b, is_steep)
    angle = arc(small, large, merge(-1.0_sp, 1.0_sp, is_steep .neqv. x < 0), &
                merge(half_pi, merge(2*half_pi, 0.0_sp, x < 0), is_steep))
    angle = sign(angle, y)
    is_rare = .not. (large > 1.0e-25_sp .and. large < 1.0e25_sp) .or. small > 0 .and. small < 1.0e-30_sp*max(large, 1.0_sp) .or. &
              x /= x                                 ! the comparisons of a NaN choose the other one
    angle = rare_atan2(merge(x, angle, is_rare), is_rare, y)
  end function atan2_short_r4

  ! start + turn*atan(u/v), 0 <= u <= v. From u/v = 1/2 on it is pi/4 + atan((u - v)/(u + v)). start is a multiple of pi/2
  pure elemental function arc(u, v, turn, start) result(y)
    real(sp), intent(in) :: u, v, turn, start
    real(sp) :: y
    real(sp) :: above, below, lost, part, per, r, rest, z, p, high
    logical :: is_half
    is_half = 2*u > v
    above = merge(u - v, u, is_half)
    below = merge(v + u, v, is_half)
    lost = merge((v - below) + u, 0.0_sp, is_half)
    part = merge(turn*(0.5_sp*half_pi), 0.0_sp, is_half)
    per = 1/below
    r = above*per
    rest = (fused(-r, below, above) - r*lost)*per
    z = r*r
    p = fused((z*z)*(z*z), fused(z, 3.836286440e-02_sp, -7.955966890e-02_sp), &
        fused((z*z), fused(z, 1.093270183e-01_sp, -1.427094340e-01_sp), fused(z, 1.999941915e-01_sp, -3.333332539e-01_sp)))
    rest = turn*fused(r*z, p, rest)
    r = turn*r
    per = start + part
    high = per + r
    y = high + (((per - high) + r) + (fused(per, half_pi_low/half_pi, (start - per) + part) + rest))
  end function arc

  pure elemental function arc_sine_part(z) result(p) ! (asin(r) - r)/r**3, z = r**2 <= 1/4
    real(sp), intent(in) :: z
    real(sp) :: p
    p = fused((z*z)*(z*z), 4.216250032e-02_sp, &
        fused((z*z), fused(z, 2.417879552e-02_sp, 4.547145218e-02_sp), fused(z, 7.495276630e-02_sp, 1.666675359e-01_sp)))
  end function arc_sine_part

  ! asin(a) = pi/2 - 2 asin(s) with s**2 = (1 - a)/2
  pure elemental function asin_short_r4(x) result(y)
    real(sp), intent(in) :: x
    real(sp) :: y
    real(sp) :: a, z, s, p, high
    a = abs(x)
    z = merge(fused(-0.5_sp, a, 0.5_sp), a*a, a > 0.5_sp)
    s = sqrt(z)                                      ! in front of the choice, so that there is no branch
    s = merge(s, a, a > 0.5_sp)
    p = (s*z)*arc_sine_part(z)
    high = half_pi - 2*s
    y = high + (((half_pi - high) - 2*s) + (half_pi_low - 2*(p + rest_of_root(s, z))))
    y = merge(y, a + p, a > 0.5_sp)
    y = sign(y, x)
  end function asin_short_r4

  pure elemental function acos_short_r4(x) result(y) ! from pi, pi/2 or 0 that what asin adds
    real(sp), intent(in) :: x
    real(sp) :: y
    real(sp) :: a, z, s, p, high, start
    a = abs(x)
    z = merge(fused(-0.5_sp, a, 0.5_sp), a*a, a > 0.5_sp)
    s = sqrt(z)                                      ! in front of the choice, so that there is no branch
    s = merge(s, a, a > 0.5_sp)
    p = (s*z)*arc_sine_part(z)
    high = 2*(p + rest_of_root(s, z))
    p = merge(high, -p, a > 0.5_sp)
    s = merge(2*s, -a, a > 0.5_sp)
    s = sign(1.0_sp, x)*s
    start = merge(merge(2*half_pi, 0.0_sp, x < 0), half_pi, a > 0.5_sp)
    high = start + s
    y = high + (((start - high) + s) + (start*(half_pi_low/half_pi) + sign(1.0_sp, x)*p))
  end function acos_short_r4

  pure elemental function rest_of_root(root, z) result(rest)             ! sqrt(z) - root
    real(sp), intent(in) :: root, z
    real(sp) :: rest
    rest = fused(-root, root, z)/(2*root + tiny(root))
  end function rest_of_root

  ! The parts of sinh(a) and cosh(a) in units of 2, a = k ln(2) + r + rest: up is 2**(k - 2), down is 2**(-k - 2)
  pure elemental subroutine find_parts(a, r, sine, cosine, up, down)
    real(sp), intent(in) :: a
    real(sp), intent(out) :: r, sine, cosine, up, down
    real(sp) :: t, k, first, rest, z
    integer(int32) :: number
    t = a*1.44269504_sp + to_integer
    k = t - to_integer
    first = fused(-k, ln2, a)
    r = first - k*ln2_low
    rest = (first - r) - k*ln2_low
    z = r*r
    sine = rest + (z*r)*(1.666666716e-01_sp + z*(8.333191276e-03_sp + z*1.995932689e-04_sp))         ! sinh(r + rest) - r
    cosine = r*rest + z*(0.5_sp + z*(4.166645557e-02_sp + z*1.393575803e-03_sp))                     ! cosh(r + rest) - 1
    number = iand(transfer(t, 0_int32), 255_int32)
    up = transfer(shiftl(number + 125, 23), up)
    down = transfer(shiftl(max(125 - number, 0), 23), down)
  end subroutine find_parts

  pure elemental function sum_of(a, b, r, low) result(y)                 ! a + b r + low. a is the largest term or 0
    real(sp), intent(in) :: a, b, r, low
    real(sp) :: y
    real(sp) :: p
    p = b*r
    y = a + p
    y = y + (((a - y) + p) + (fused(b, r, -p) + low))
  end function sum_of

  pure elemental function sinh_short_r4(x) result(y)
    real(sp), intent(in) :: x
    real(sp) :: y
    real(sp) :: a, r, sine, cosine, up, down, b, c
    a = abs(x)
    if (a > 89.6_sp) a = 89.6_sp                     ! infinity from here on
    call find_parts(a, r, sine, cosine, up, down)
    b = up - down
    c = up + down
    y = sign(2*sum_of(b, c, r, (b*cosine + c*sine) + (((up - b) - down) + ((up - c) + down)*r)), x)
  end function sinh_short_r4

  pure elemental function cosh_short_r4(x) result(y)
    real(sp), intent(in) :: x
    real(sp) :: y
    real(sp) :: a, r, sine, cosine, up, down, b, c
    a = abs(x)
    if (a > 89.6_sp) a = 89.6_sp
    call find_parts(a, r, sine, cosine, up, down)
    b = up - down
    c = up + down
    y = 2*sum_of(c, b, r, (c*cosine + b*sine) + (((up - c) + down) + ((up - b) - down)*r))
  end function cosh_short_r4

  pure elemental function tanh_short_r4(x) result(y)
    real(sp), intent(in) :: x
    real(sp) :: y
    real(sp) :: a, r, sine, cosine, up, down, b, c, t, above, above_low, z, rest, below, below_low, per, q
    a = abs(x)
    if (a > 10) a = 10                               ! tanh(a) is 1 from here on
    call find_parts(a, r, sine, cosine, up, down)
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
    per = 1/below
    q = above*per
    y = sign(q + (fused(-q, below, above) + (above_low - q*below_low))*per, x)
  end function tanh_short_r4

  pure elemental function curved_part(f) result(p)   ! (log(1 + f) - f + f**2/2)/f, -1/3 <= f < 1/3
    real(sp), intent(in) :: f
    real(sp) :: p
    real(sp) :: square
    square = f*f
    p = square*fused(square*square, fused(square*square, fused(f, -1.143462807e-01_sp, 1.211922988e-01_sp), &
        fused(square, fused(f, -9.555543214e-02_sp, 1.072276160e-01_sp), fused(f, -1.252890378e-01_sp, 1.430754364e-01_sp))), &
        fused(square, fused(f, -1.666581333e-01_sp, 1.999947578e-01_sp), fused(f, -2.500000894e-01_sp, 3.333333731e-01_sp)))
  end function curved_part

  pure elemental function log10_short_r4(x) result(y)          ! x = 2**k (1 + f) with 2/3 <= 1 + f < 4/3
    real(sp), intent(in) :: x
    real(sp) :: y
    integer(int32) :: bits
    real(sp) :: k, f, large, p, high, rest, half
    bits = transfer(x, 0_int32) + (one_bits - two_thirds)
    k = real(shiftr(bits, 23) - 127, sp)
    f = transfer(iand(bits, 8388607_int32) + two_thirds, f) - 1
    large = k*log10_2_1
    p = f*log10_e
    high = large + p
    rest = fused(f, log10_e, -p) + f*log10_e_low
    rest = rest + ((large - high) + p)
    half = -0.5_sp*p                                 ! the next term is -p f/2
    p = half*f
    large = high + p
    rest = rest + (((high - large) + p) + (k*log10_2_2 + fused(half, f, fused(log10_e*f, curved_part(f), -p))))
    y = large + rest
    y = rare_log10(y, .not. abs(k) <= 125, x)
  end function log10_short_r4

  pure elemental function log_of_sum(x, low) result(y)         ! log(x + low), x >= 1
    real(sp), intent(in) :: x, low
    real(sp) :: y
    integer(int32) :: bits
    real(sp) :: k, first, second, f, large, high, rest, half
    bits = transfer(x, 0_int32) + (one_bits - two_thirds)
    k = real(shiftr(bits, 23) - 127, sp)
    first = transfer(iand(bits, 8388607_int32) + two_thirds, f) - 1
    second = low*transfer(shiftl(254_int32 - shiftr(bits, 23), 23), f)   ! low/2**k
    f = first + second
    large = k*ln2_1
    high = large + f
    rest = ((large - high) + f) + ((first - f) + second)
    half = -0.5_sp*f
    second = half*f
    first = high + second
    rest = rest + (((high - first) + second) + (k*ln2_2 + fused(half, f, fused(f, curved_part(f), -second))))
    y = first + rest
  end function log_of_sum

  pure elemental function asinh_short_r4(x) result(y)          ! log(1 + a + a**2/(1 + sqrt(1 + a**2)))
    real(sp), intent(in) :: x
    real(sp) :: y
    real(sp) :: a, b, u, h, t, p, d, root, per
    a = abs(x)
    p = a*a
    root = sqrt(fused(a, a, 1.0_sp))
    d = 1 + root
    per = 1/d
    b = p*per
    b = b + ((fused(-b, d, p) + fused(a, a, -p)) - b*((1 - d) + root))*per
    u = a + b
    h = 1 + u
    t = h - 1
    y = log_of_sum(h, ((1 - (h - t)) + (u - t)) + ((a - u) + b))
    y = rare_asinh(sign(y, x), .not. a <= 1.0e18_sp, x)
  end function asinh_short_r4

  pure elemental function acosh_short_r4(x) result(y)          ! log(x + g), g = sqrt(x**2 - 1)
    real(sp), intent(in) :: x
    real(sp) :: y
    real(sp) :: p, w, g, h
    p = x*x
    w = p - 1
    g = sqrt(w)
    h = x + g
    y = log_of_sum(h, ((x - h) + g) + (fused(-g, g, w) + (fused(x, x, -p) + ((p - w) - 1)))/(2*g + tiny(g)))
    y = rare_acosh(y, .not. (x >= 1 .and. x <= 1.0e18_sp), x)
  end function acosh_short_r4

  pure elemental function atanh_short_r4(x) result(y)          ! log(1 + 2a/(1 - a))/2
    real(sp), intent(in) :: x
    real(sp) :: y
    real(sp) :: a, d, per, q, h, t
    a = abs(x)
    d = 1 - a
    per = 1/d
    q = 2*a*per
    h = 1 + q
    t = h - 1
    y = 0.5_sp*log_of_sum(h, ((1 - (h - t)) + (q - t)) + (fused(-q, d, 2*a) - q*((1 - d) - a))*per)
    y = rare_atanh(sign(y, x), .not. a < 1, x)
  end function atanh_short_r4

  pure elemental function hypot_short_r4(x, y) result(z)
    real(sp), intent(in) :: x, y
    real(sp) :: z
    real(sp) :: square
    logical :: is_rare
    square = max(abs(x), abs(y))
    square = fused(square, square, min(abs(x), abs(y))**2)
    is_rare = .not. (abs(x) < 1.0e18_sp .and. abs(y) < 1.0e18_sp .and. square > 1.0e-30_sp)          ! max ignores a NaN
    z = sqrt(square)
    z = rare_hypot(merge(y, z, is_rare), is_rare, x)
  end function hypot_short_r4

  ! x (1 + p(x**2)), and from abs(x) = 1 on 1 - exp(g), where g is a polynomial for log(erfc(abs(x)))
  pure elemental function erf_short_r4(x) result(y)
    real(sp), intent(in) :: x
    real(sp) :: y
    real(sp) :: a, z, w, t, k, r, p, g, rest, near, far
    a = abs(x)
    z = a*a
    w = z*z
    near = fused(a, fused(w*w, fused(w, 7.919901691e-05_sp, fused(z, -8.030654280e-04_sp, 5.190725904e-03_sp)), &
        fused(w, fused(z, -2.685512416e-02_sp, 1.128361821e-01_sp), fused(z, -3.761262894e-01_sp, 1.283791661e-01_sp))), a)
    if (a > 4) a = 4                                 ! 1 from here on
    t = a - 1
    w = t*t
    p = fused(w*w, fused(w*w, fused(t, -3.096123692e-05_sp, 2.982386795e-04_sp), &
        fused(w, fused(t, -1.192066818e-03_sp, 2.556040185e-03_sp), fused(t, -3.008046187e-03_sp, 5.530812196e-04_sp))), &
        fused(w, fused(t, 8.844803087e-03_sp, -4.123909399e-02_sp), fused(t, -8.431531191e-01_sp, -2.638964653e+00_sp)))
    g = fused(t, p, -1.849605560e+00_sp)
    rest = fused(t, p, -1.849605560e+00_sp - g)
    t = g*1.44269504_sp + to_integer
    k = t - to_integer
    r = fused(-k, ln2, g) + rest
    w = r*r
    far = 1 + (r + w*((0.5_sp + r*1.666651666e-01_sp) + w*((4.166645557e-02_sp + r*8.369089104e-03_sp) + w*1.393575803e-03_sp)))
    far = 1 - transfer(transfer(far, 0_int32) + shiftl(transfer(t, 0_int32), 23), far)
    y = sign(merge(far, near, abs(x) >= 1), x)
  end function erf_short_r4

  ! ------ Arguments for which the forms above do not hold

  pure elemental function outer_tan(x) result(y)
    real(sp), intent(in) :: x
    real(sp) :: y
    y = real(tan_r8(real(x, dp)), sp)
  end function outer_tan

  pure elemental function outer_log10(x) result(y)
    real(sp), intent(in) :: x
    real(sp) :: y
    y = real(log10_r8(real(x, dp)), sp)
  end function outer_log10

  pure elemental function outer_asinh(x) result(y)
    real(sp), intent(in) :: x
    real(sp) :: y
    y = real(asinh_r8(real(x, dp)), sp)
  end function outer_asinh

  pure elemental function outer_acosh(x) result(y)
    real(sp), intent(in) :: x
    real(sp) :: y
    y = real(acosh_r8(real(x, dp)), sp)
  end function outer_acosh

  pure elemental function outer_atanh(x) result(y)
    real(sp), intent(in) :: x
    real(sp) :: y
    y = real(atanh_r8(real(x, dp)), sp)
  end function outer_atanh

  pure elemental function outer_atan2(x, y) result(z)
    real(sp), intent(in) :: x, y
    real(sp) :: z
    z = real(atan2_r8(real(x, dp), real(y, dp)), sp)
  end function outer_atan2

  pure elemental function outer_hypot(x, y) result(z)
    real(sp), intent(in) :: x, y
    real(sp) :: z
    z = real(hypot_r8(real(x, dp), real(y, dp)), sp)
  end function outer_hypot

  pure elemental function rare_tan(y, is_rare, x) result(z)
    real(sp), intent(in) :: y, x
    logical, intent(in) :: is_rare
    real(sp) :: z
    z = y
    if (is_rare) z = outer_tan(x)
  end function rare_tan

  pure elemental function rare_log10(y, is_rare, x) result(z)
    real(sp), intent(in) :: y, x
    logical, intent(in) :: is_rare
    real(sp) :: z
    z = y
    if (is_rare) z = outer_log10(x)
  end function rare_log10

  pure elemental function rare_asinh(y, is_rare, x) result(z)
    real(sp), intent(in) :: y, x
    logical, intent(in) :: is_rare
    real(sp) :: z
    z = y
    if (is_rare) z = outer_asinh(x)
  end function rare_asinh

  pure elemental function rare_acosh(y, is_rare, x) result(z)
    real(sp), intent(in) :: y, x
    logical, intent(in) :: is_rare
    real(sp) :: z
    z = y
    if (is_rare) z = outer_acosh(x)
  end function rare_acosh

  pure elemental function rare_atanh(y, is_rare, x) result(z)
    real(sp), intent(in) :: y, x
    logical, intent(in) :: is_rare
    real(sp) :: z
    z = y
    if (is_rare) z = outer_atanh(x)
  end function rare_atanh

  pure elemental function rare_atan2(y, is_rare, x) result(z)     ! y is the second argument if it is rare
    real(sp), intent(in) :: y, x
    logical, intent(in) :: is_rare
    real(sp) :: z
    z = y
    if (is_rare) z = outer_atan2(x, y)
  end function rare_atan2

  pure elemental function rare_hypot(y, is_rare, x) result(z)     ! y is the second argument if it is rare
    real(sp), intent(in) :: y, x
    logical, intent(in) :: is_rare
    real(sp) :: z
    z = y
    if (is_rare) z = outer_hypot(x, y)
  end function rare_hypot

end module fortrt_short
