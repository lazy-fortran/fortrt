!> The power of complex numbers in one pass: exp(p log(z)) with logarithm, angle, size and phase as sums of two reals. The error of
!> each part is below 1 unit in the last place, see test/test_complex.f90. Near the zeros of sine or cosine, for large exponents
!> and at the limits of the numbers the exact function of fortrt_complex gives the result.
module fortrt_quick
  use, intrinsic :: iso_fortran_env, only: int64, real64
  use fortrt_ieee, only: fused => ieee_fma_r8
  use fortrt_complex, only: exact_power => power_c8_c8
  use fortrt_fast_tables, only: pow_table, atan_table
  implicit none
  private
  public :: power_c8_c8

  integer, parameter :: dp = real64
  ! As in fortrt_fast
  real(dp), parameter :: to_integer = 6755399441055744.0_dp
  real(dp), parameter :: per_ln2 = 1.4426950408889634_dp, per_half_pi = 0.6366197723675814_dp
  real(dp), parameter :: ln2_1 = 6.9314718036912382e-01_dp, ln2_2 = 1.9082149292705877e-10_dp
  real(dp), parameter :: half_pi_1 = 1.5707963267341256e+00_dp, half_pi_2 = 6.0771005063039660e-11_dp, &
                         half_pi_3 = 2.0222662487959506e-21_dp
  real(dp), parameter :: pi_high = 3.1415926535897931_dp, pi_low = 1.2246467991473532e-16_dp
  real(dp), parameter :: sixth = 1.6666666666666666e-01_dp, sixth_low = 9.2518585385429707e-18_dp
  integer(int64), parameter :: first_of_arcs = (1023 - 5)*8 - 1
  integer(int64), parameter :: exponent_of_1 = shiftl(1023_int64, 52), fraction = shiftl(1_int64, 52) - 1
  integer(int64), parameter :: first_of_table = int(z'3FE6000000000000', int64) + shiftl(1_int64, 44)

contains

  pure elemental function power_c8_c8(z, p) result(w)
    complex(dp), intent(in) :: z, p
    complex(dp) :: w
    real(dp) :: large, small, size, length, length_low, angle, angle_low, u, u_low, v, v_low, one, tail, s, s_low, c, c_low, x, y
    real(dp) :: doubt
    integer(int64) :: exponent
    large = max(abs(real(z)), abs(aimag(z)))
    small = min(abs(real(z)), abs(aimag(z)))
    size = abs(real(p)) + abs(aimag(p))
    if (large > 1.0e-140_dp .and. large < 1.0e140_dp .and. size < 32) then
      call find_length(large, small, length, length_low)
      call find_angle(aimag(z), real(z), angle, angle_low)
      call add_products(real(p), length, length_low, -aimag(p), angle, angle_low, u, u_low)
      call add_products(real(p), angle, angle_low, aimag(p), length, length_low, v, v_low)
      if (abs(u) < 700) then
        call find_wave(v, v_low, s, s_low, c, c_low)
        ! The phase has an error of 7e-20 for each unit of doubt
        doubt = abs(real(p))*min(1.0_dp, 32*abs(angle)) + abs(aimag(p))*min(1.0_dp, 32*abs(length))
        if (doubt < 200*min(abs(s), abs(c))) then
          call find_size(u, u_low, one, tail, exponent)
          x = one*c
          x = x + (fused(one, c, -x) + fused(one, c_low, tail*(c + c_low)))
          y = one*s
          y = y + (fused(one, s, -y) + fused(one, s_low, tail*(s + s_low)))
          w = cmplx(transfer(transfer(x, 0_int64) + exponent, x), transfer(transfer(y, 0_int64) + exponent, y), dp)
          return
        end if
      end if
    end if
    w = exact_power(z, p)
  end function power_c8_c8

  pure subroutine find_length(large, small, high, low)           ! the logarithm of abs(z), as in power_r8_r8 of fortrt_fast
    real(dp), intent(in) :: large, small
    real(dp), intent(out) :: high, low
    integer(int64) :: bits, place
    real(dp) :: a, b, x, rest, k, m, d, r, r_low, base, sum, half, square
    a = large*large
    b = small*small
    x = a + b
    rest = (((a - x) + b) + (fused(large, large, -a) + fused(small, small, -b)))/x
    bits = transfer(x, 0_int64) + (exponent_of_1 - first_of_table)
    k = transfer(ior(shiftr(bits, 52), transfer(4503599627370496.0_dp, 0_int64)), k) - 4503599627371519.0_dp
    place = iand(shiftr(bits, 45), 127_int64)
    m = transfer(iand(bits, fraction) + first_of_table, m)
    d = m - pow_table(1, place)
    r = d*pow_table(2, place)
    r_low = fused(d, pow_table(2, place), -r)
    base = k*ln2_1 + pow_table(3, place)
    sum = base + r
    half = -0.5_dp*r
    square = half*r
    high = sum + square
    low = ((k*ln2_2 + pow_table(4, place)) + ((base - sum) + r)) + (((sum - high) + square) + &
          (fused(half, r, -square) + ((fused(-r, r_low, r_low) + rest) + &
          r*(r*r)*((3.3333333333333337e-01_dp - r*2.5000000000000000e-01_dp) + (r*r)*((1.9999999998509066e-01_dp - &
          r*1.6666666665324825e-01_dp) + (r*r)*(1.4285971704373832e-01_dp - r*1.2500231676854584e-01_dp))))))
    sum = high + low
    low = 0.5_dp*((high - sum) + low)
    high = 0.5_dp*sum
  end subroutine find_length

  pure subroutine find_angle(y, x, high, low)        ! as atan2_r8 of fortrt_fast, with what the parts of the quotient have beyond
    real(dp), intent(in) :: y, x                     ! 53 bits
    real(dp), intent(out) :: high, low
    integer(int64) :: place
    real(dp) :: a, b, p, q, t, v, f, g, above, above_low, below, below_low, per, r, back, s
    a = abs(y)
    b = abs(x)
    q = max(a/max(b, 0.03_dp*a), 0.03_dp)
    place = shiftr(transfer(min(q, 33.0_dp), 0_int64), 49) - first_of_arcs
    p = atan_table(1, place)
    q = atan_table(2, place)
    t = p*a
    v = q*b
    above = t - v
    above_low = fused(p, a, -t) - fused(q, b, -v)
    f = p*b
    g = q*a
    below = f + g
    back = below - f
    below_low = ((f - (below - back)) + (g - back)) + (fused(p, b, -f) + fused(q, a, -g))
    per = 1/below
    r = above*per
    s = r*r
    low = (atan_table(4, place) + r*s*((-3.3333333333333270e-01_dp + s*1.9999999997886797e-01_dp) + &
                                       (s*s)*(-1.4285703464607349e-01_dp + s*1.1093375583013043e-01_dp))) + &
          (fused(-r, below, above) + (above_low - r*below_low))*per
    t = atan_table(3, place)
    above = t + r
    low = ((t - above) + r) + low
    high = above + low
    low = (above - high) + low
    if (transfer(x, 0_int64) < 0) then
      t = pi_high - high
      low = ((pi_high - t) - high) + (pi_low - low)
      high = t
    end if
    if (transfer(y, 0_int64) < 0) then
      high = -high
      low = -low
    end if
  end subroutine find_angle

  pure subroutine add_products(a, x, x_low, b, y, y_low, sum, low)         ! a (x + x_low) + b (y + y_low)
    real(dp), intent(in) :: a, x, x_low, b, y, y_low
    real(dp), intent(out) :: sum, low
    real(dp) :: p, q, back
    p = a*x
    q = b*y
    sum = p + q
    back = sum - p
    low = ((p - (sum - back)) + (q - back)) + ((fused(a, x, -p) + a*x_low) + (fused(b, y, -q) + b*y_low))
  end subroutine add_products

  pure subroutine find_size(x, x_low, one, tail, exponent)       ! exp(x + x_low) = (one + tail) 2**k. exponent: k at its place
    real(dp), intent(in) :: x, x_low
    real(dp), intent(out) :: one, tail
    integer(int64), intent(out) :: exponent
    real(dp) :: t, k, a, b, r, rest, square, fourth, p
    t = x*per_ln2 + to_integer
    k = t - to_integer
    a = x - k*ln2_1
    b = k*ln2_2
    r = a - b
    rest = ((a - r) - b) + x_low
    square = r*r
    fourth = square*square
    p = ((0.5_dp + r*1.6666666666666671e-01_dp) + square*(4.1666666666666671e-02_dp + r*8.3333333333261411e-03_dp)) + &
        fourth*(((1.3888888888883752e-03_dp + r*1.9841269874800493e-04_dp) + &
                 square*(2.4801587325533363e-05_dp + r*2.7557255425746435e-06_dp)) + &
                fourth*((2.7557273661348637e-07_dp + r*2.5105206373957011e-08_dp) + square*2.0914679376583935e-09_dp))
    one = 1 + r
    p = square*p
    tail = (r - (one - 1)) + (rest*(one + p) + p)
    exponent = shiftl(transfer(t, 0_int64), 52)
  end subroutine find_size

  pure subroutine find_wave(x, x_low, s, s_low, c, c_low)        ! sine and cosine of x + x_low, as wave of fortrt_fast
    real(dp), intent(in) :: x, x_low
    real(dp), intent(out) :: s, s_low, c, c_low
    integer(int64) :: number, turn
    real(dp) :: turns, t, t_low, k, a, b, r, back, rest, z, z_low, w, half, one, fine, p
    turns = x*per_half_pi + to_integer
    k = turns - to_integer
    a = x - k*half_pi_1
    b = k*half_pi_2
    r = a - b
    back = r - a
    rest = (k*half_pi_3 - ((a - (r - back)) - (b + back))) - x_low
    z = r*r
    w = z*z
    half = 0.5_dp*z
    one = 1 - half
    z_low = fused(r, r, -z)
    fine = w*((4.1666666666666664e-02_dp + z*(-1.3888888888887398e-03_dp)) + &
              w*((2.4801587298765689e-05_dp + z*(-2.7557317271729793e-07_dp)) + &
                 w*(2.0876146268403199e-09_dp + z*(-1.1382632425521717e-11_dp))))
    t = z*r
    t_low = fused(z, r, -t) + z_low*r
    a = z*((8.3333333333309480e-03_dp + z*(-1.9841269836758574e-04_dp)) + &
           w*((2.7557316102552439e-06_dp + z*(-2.5051131845003624e-08_dp)) + w*1.5918129294866608e-10_dp))
    p = a - sixth
    b = ((-sixth - p) + a) - sixth_low
    s = r                                            ! sin(r - rest) = sin(r) - rest cos(r)
    s_low = fused(t, p, (t_low*p + t*b) - rest*(one + fine))
    c = one
    c_low = (((1 - one) - half) - 0.5_dp*z_low) + (fine + rest*(r + t*p))
    number = transfer(turns, 0_int64)
    if (iand(number, 1_int64) /= 0) then             ! sin(x + pi/2) = cos(x), cos(x + pi/2) = -sin(x)
      t = s
      s = c
      c = -t
      t = s_low
      s_low = c_low
      c_low = -t
    end if
    turn = shiftl(iand(number, 2_int64), 62)
    s = transfer(ieor(transfer(s, 0_int64), turn), s)
    s_low = transfer(ieor(transfer(s_low, 0_int64), turn), s_low)
    c = transfer(ieor(transfer(c, 0_int64), turn), c)
    c_low = transfer(ieor(transfer(c_low, 0_int64), turn), c_low)
  end subroutine find_wave

end module fortrt_quick
