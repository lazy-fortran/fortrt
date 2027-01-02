!> The intrinsic functions of complex numbers. Each part comes from correctly rounded real functions. Branch cuts and signs of
!> zeros are those of the standard (W. Kahan, Branch cuts for complex elementary functions, 1987).
module fortrt_complex
  use, intrinsic :: iso_fortran_env, only: int64, real32, real64
  use fortrt_elementary, only: exp_r8, log_r8, sin_r8, cos_r8, power_r8_r8, exp_parts, log_parts, sin_parts, scaled
  use fortrt_fast, only: quick_atan => atan_r8
  use fortrt_mathematics, only: atan2_r8, atan2_pair, sinh_r8, cosh_r8, hypot_r8, asinh_r8, asin_r8, acos_r8, acosh_r8
  use fortrt_model, only: exponent_r8, scale_r8
  use fortrt_pairs, only: pair, operator(+), operator(-), operator(*), exact_sum, exact_product, value, pi_half
  use fortrt_wide_complex, only: power_c16_c16
  implicit none
  private
  public :: abs_c8, exp_c8, log_c8, sqrt_c8, sin_c8, cos_c8, tan_c8, sinh_c8, cosh_c8, tanh_c8, asin_c8, acos_c8, atan_c8, &
            asinh_c8, acosh_c8, atanh_c8, power_c8_i8, power_c8_c8, power_c4_c4, quotient_c8, &
            power_c4_i8, quotient_c4

  integer, parameter :: r16 = 16
  real(real64), parameter :: half_pi = 1.5707963267948966_real64
  real(real64), parameter :: exp_limit = 700, tanh_limit = 22         ! where other formulas hold
  real(real64), parameter :: large = 1.0e140_real64, small = 1.0e-140_real64              ! their squares are normal numbers

contains

  pure elemental function log_of_size(x, y) result(r)            ! also near abs(z) = 1, where the logarithm is nearly 0
    real(real64), intent(in) :: x, y
    real(real64) :: r
    type(pair) :: a, b, c
    real(real64) :: high
    r = hypot_r8(x, y)
    if (r > 0.5_real64 .and. r < 2) then             ! from x**2 + y**2 - 1 with all digits
      a = exact_product(max(abs(x), abs(y)), max(abs(x), abs(y)))
      b = exact_product(min(abs(x), abs(y)), min(abs(x), abs(y)))
      c = exact_sum(a%high - 1, b%high)
      high = a%high - ((a%high - 1) + 1)             ! 0 above 1/2, otherwise below the last digit of the result
      r = 0.5_real64*log_of_sum(c%high, c%low + ((a%low + b%low) + high))
    else
      r = log_r8(r)
    end if
  end function log_of_size

  pure elemental function log_of_one_plus(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = x
    if (x > 1.0e-17_real64 .and. x <= huge(x)) y = log_of_sum(x, 0.0_real64)
  end function log_of_one_plus

  ! log(1 + x + x_low). Near 1 it is 2 (z + z**3/3 + z**5/5 + ...), z = x/(2 + x), and the rounding error of z comes back
  pure elemental function log_of_sum(x, x_low) result(y)
    real(real64), intent(in) :: x, x_low
    real(real64) :: y
    type(pair) :: m, p
    real(real64) :: z, w
    if (abs(x) < 0.0625_real64) then
      m = exact_sum(2.0_real64, x)
      z = x/m%high
      p = exact_product(z, m%high)
      w = (((x - p%high) - p%low) + (x_low - z*(m%low + x_low)))/m%high
      y = z*z
      y = 2*z + 2*(w + z*y*((0.3333333333333333_real64 + y*0.2_real64) + (y*y)*((0.14285714285714285_real64 + &
          y*0.1111111111111111_real64) + (y*y)*(0.09090909090909091_real64 + y*0.07692307692307693_real64))))
    else
      m = exact_sum(1.0_real64, x)
      y = log_r8(m%high) + (m%low + x_low)/m%high
    end if
  end function log_of_sum

  pure elemental subroutine find_sinh_cosh(x, s, c)  ! abs(x) < 700, with one exponential function for both
    real(real64), intent(in) :: x
    real(real64), intent(out) :: s, c
    real(real64) :: e, w
    if (abs(x) < 0.35_real64) then
      w = x*x
      s = x + x*w*((0.16666666666666666_real64 + w*0.008333333333333333_real64) + (w*w)*((0.0001984126984126984_real64 + &
          w*2.7557319223985893e-06_real64) + (w*w)*(2.505210838544172e-08_real64 + w*1.6059043836821613e-10_real64)))
      c = sqrt(1 + s*s)
    else
      e = exp_r8(abs(x))
      c = 0.5_real64*(e + 1/e)
      s = sign(0.5_real64*(e - 1/e), x)
    end if
  end subroutine find_sinh_cosh

  pure elemental function one_less_squares(x, y) result(r)       ! 1 - x**2 - y**2
    real(real64), intent(in) :: x, y
    real(real64) :: r
    r = value(exact_product(1 - x, 1 + x) + (-y*y))
  end function one_less_squares

  pure elemental function power_c8_c8(z, p) result(w)            ! the same bits as a constant
    complex(real64), intent(in) :: z, p
    complex(real64) :: w
    logical :: is_done
    call quick_power(z, p, .true., w, is_done)
    if (.not. is_done) call quick_power(z, p, .false., w, is_done)
    if (.not. is_done) w = cmplx(power_c16_c16(cmplx(z, kind=r16), cmplx(p, kind=r16)), kind=real64)
  end function power_c8_c8

  !> z**p = exp(u + i v) with u + i v = p log(z). is_done: both parts are rounded correctly, whatever the errors are
  !> within their bounds. Without is_short the angle has all digits of a pair
  pure subroutine quick_power(z, p, is_short, w, is_done)
    complex(real64), intent(in) :: z, p
    logical, intent(in) :: is_short
    complex(real64), intent(out) :: w
    logical, intent(out) :: is_done
    type(pair) :: a, b, squares, length, angle, u, v
    real(real64) :: large_part, small_part, error, angle_error, high, low, size_high, size_low, s, s_low, s_error, c, c_low, &
      c_error, &
                    x, y
    integer(int64) :: exponent
    logical :: is_x_done

    w = 0
    is_done = .false.
    large_part = max(abs(real(z)), abs(aimag(z)))
    small_part = min(abs(real(z)), abs(aimag(z)))
    if (.not. (large_part > small .and. large_part < large)) return
    if (.not. max(abs(real(p)), abs(aimag(p))) < 1.0e10_real64) return
    if (abs(aimag(z)) <= 0 .and. abs(aimag(p)) <= 0 .and. real(z) > 0) then                ! the positive real axis
      w = cmplx(power_r8_r8(real(z), real(p)), real(p)*aimag(z) + aimag(p)*log_r8(real(z)), real64)
      is_done = .true.
      return
    end if
    a = exact_product(large_part, large_part)
    b = exact_product(small_part, small_part)
    squares = a + b
    call log_parts(squares%high, high, low, error)
    length = exact_sum(high, low + squares%low/squares%high)
    length = pair(0.5_real64*length%high, 0.5_real64*length%low)
    if (is_short .and. small_part > 1.0e-30_real64*large_part) then
      call find_angle(large_part, small_part, angle)
      angle_error = 1.01_real64*angle%high*2.0_real64**(-64)
      if (abs(aimag(z)) > abs(real(z))) angle = pi_half - angle
      if (real(z) < 0) angle = (pi_half - angle) + pi_half
      if (aimag(z) < 0) angle = -angle
    else
      angle = atan2_pair(aimag(z), real(z))
      angle_error = abs(angle%high)*2.0_real64**(-95)
    end if
    u = length*real(p) - angle*aimag(p)
    v = angle*real(p) + length*aimag(p)
    if (.not. (abs(u%high) < 600 .and. abs(v%high) < 1.0e6_real64)) return
    ! Of u and v: those of the logarithm, and the last digits of products and sums
    error = (abs(real(p)) + abs(aimag(p)))*(error + abs(length%high)*2.0_real64**(-95) + angle_error + &
                                            abs(angle%high)*2.0_real64**(-95))
    if (error > 2.0_real64**(-56)) return
    call exp_parts(u%high, u%low, size_high, size_low, exponent)
    call sin_parts(v%high, 0_int64, s, s_low, s_error)
    call sin_parts(v%high, 128_int64, c, c_low, c_error)
    x = s_low + c*v%low
    c_low = c_low - s*v%low
    s_low = x
    ! Relative error of the size, absolute errors of sine and cosine with the square of v%low
    size_low = size_low/size_high
    s_error = s_error + error + v%low**2
    c_error = c_error + error + v%low**2
    error = error + 2.0_real64**(-64)
    call round_part(size_high, size_low, c, c_low, abs(c)*error + c_error, exponent, x, is_x_done)
    call round_part(size_high, size_low, s, s_low, abs(s)*error + s_error, exponent, y, is_done)
    is_done = is_done .and. is_x_done
    w = cmplx(x, y, real64)
  end subroutine quick_power

  !> atan(y/x), 1e-30 x < y <= x, from the point turned by the angle in usual precision. Sine and cosine are wrong by less
  !> than 2**(-65) of their size, which turns the point by less than 2**(-64) sin(angle) cos(angle)
  pure subroutine find_angle(x, y, angle)
    real(real64), intent(in) :: x, y
    type(pair), intent(out) :: angle
    type(pair) :: rest
    real(real64) :: first, s, s_low, c, c_low, error
    first = quick_atan(y/x)
    call sin_parts(first, 0_int64, s, s_low, error)
    call sin_parts(first, 128_int64, c, c_low, error)
    rest = exact_product(y, c) - exact_product(x, s)
    angle = exact_sum(first, (value(rest) + (y*c_low - x*s_low))/(x*c + y*s))
  end subroutine find_angle

  !> size (1 + size_low) (f + f_low) 2**exponent, rounded, if an error of f within its bound does not change the result
  pure subroutine round_part(size, size_low, f, f_low, error, exponent, x, is_done)
    real(real64), intent(in) :: size, size_low, f, f_low, error
    integer(int64), intent(in) :: exponent
    real(real64), intent(out) :: x
    logical, intent(out) :: is_done
    type(pair) :: a
    real(real64) :: low, bound
    a = exact_product(size, f)
    low = a%low + size*(f_low + f*size_low)
    bound = 1.01_real64*size*error
    x = a%high + (low - bound)
    is_done = abs(x - (a%high + (low + bound))) <= 0 .and. abs(x) > 1.0e-30_real64
    if (is_done) x = scaled(x, exponent)
  end subroutine round_part

  pure elemental function power_c4_c4(z, p) result(w)            ! in kind 8, so that the last step alone rounds
    complex(real32), intent(in) :: z, p
    complex(real32) :: w
    if (abs(real(z)) <= 0 .and. abs(aimag(z)) <= 0) then
      w = (0.0_real32, 0.0_real32)
      if (abs(real(p)) <= 0 .and. abs(aimag(p)) <= 0) w = (1.0_real32, 0.0_real32)
    else
      w = cmplx(exp_c8(cmplx(p, kind=real64)*log_c8(cmplx(z, kind=real64))), kind=real32)
    end if
  end function power_c4_c4

  ! ------ From here on tools/make_wide.f90 writes the functions for kind 16

  pure elemental function whole(x, y) result(z)
    real(real64), intent(in) :: x, y
    complex(real64) :: z
    z = cmplx(x, y, real64)
  end function whole

  pure elemental function abs_c8(z) result(r)
    complex(real64), intent(in) :: z
    real(real64) :: r
    r = hypot_r8(real(z), aimag(z))
  end function abs_c8

  pure elemental function exp_c8(z) result(w)
    complex(real64), intent(in) :: z
    complex(real64) :: w
    real(real64) :: r, half
    if (abs(aimag(z)) <= 0) then
      w = whole(exp_r8(real(z)), aimag(z))
    else if (real(z) > exp_limit) then
      half = exp_r8(real(z)/2)
      w = whole(half*cos_r8(aimag(z))*half, half*sin_r8(aimag(z))*half)
    else
      r = exp_r8(real(z))
      w = whole(r*cos_r8(aimag(z)), r*sin_r8(aimag(z)))
    end if
  end function exp_c8

  pure elemental function log_c8(z) result(w)
    complex(real64), intent(in) :: z
    complex(real64) :: w
    w = whole(log_of_size(real(z), aimag(z)), atan2_r8(aimag(z), real(z)))
  end function log_c8

  pure elemental function sqrt_c8(z) result(w)
    complex(real64), intent(in) :: z
    complex(real64) :: w
    real(real64) :: r
    r = max(abs(real(z)), abs(aimag(z)))
    if (r > small .and. r < large) then
      r = sqrt((abs(real(z)) + sqrt(real(z)*real(z) + aimag(z)*aimag(z)))*0.5_real64)
      if (real(z) >= 0) then
        w = whole(r, aimag(z)/(2*r))
      else
        w = whole(abs(aimag(z))/(2*r), sign(r, aimag(z)))
      end if
    else
      w = far_sqrt(z)
    end if
  end function sqrt_c8

  pure elemental function far_sqrt(z) result(w)
    complex(real64), intent(in) :: z
    complex(real64) :: w
    real(real64) :: x, y, factor, back, r
    x = real(z)
    y = aimag(z)
    if (abs(x) <= 0 .and. abs(y) <= 0) then
      w = whole(0.0_real64, y)
      return
    end if
    factor = 1
    back = 1
    if (max(abs(x), abs(y)) > 0.25_real64*huge(x)) then
      factor = 2.0_real64**(-4)
      back = 4
    else if (max(abs(x), abs(y)) < tiny(x)*2.0_real64**120) then
      factor = 2.0_real64**100
      back = 2.0_real64**(-50)
    end if
    x = x*factor
    y = y*factor
    r = sqrt((abs(x) + hypot_r8(x, y))*0.5_real64)
    if (x >= 0) then
      w = whole(r*back, y/(2*r)*back)
    else
      w = whole(abs(y)/(2*r)*back, sign(r, y)*back)
    end if
  end function far_sqrt

  pure elemental function sin_c8(z) result(w)
    complex(real64), intent(in) :: z
    complex(real64) :: w
    w = whole(sin_r8(real(z))*cosh_r8(aimag(z)), cos_r8(real(z))*sinh_r8(aimag(z)))
  end function sin_c8

  pure elemental function cos_c8(z) result(w)
    complex(real64), intent(in) :: z
    complex(real64) :: w
    w = whole(cos_r8(real(z))*cosh_r8(aimag(z)), -sin_r8(real(z))*sinh_r8(aimag(z)))
  end function cos_c8

  pure elemental function sinh_c8(z) result(w)
    complex(real64), intent(in) :: z
    complex(real64) :: w
    w = whole(sinh_r8(real(z))*cos_r8(aimag(z)), cosh_r8(real(z))*sin_r8(aimag(z)))
  end function sinh_c8

  pure elemental function cosh_c8(z) result(w)
    complex(real64), intent(in) :: z
    complex(real64) :: w
    w = whole(cosh_r8(real(z))*cos_r8(aimag(z)), sinh_r8(real(z))*sin_r8(aimag(z)))
  end function cosh_c8

  pure elemental function tanh_c8(z) result(w)
    complex(real64), intent(in) :: z
    complex(real64) :: w
    real(real64) :: t, s, c, below
    if (abs(real(z)) > tanh_limit) then
      s = exp_r8(-abs(real(z)))
      w = whole(sign(1.0_real64, real(z)), 4*sin_r8(aimag(z))*cos_r8(aimag(z))*s*s)
      return
    end if
    call find_sinh_cosh(real(z), s, c)
    t = cos_r8(aimag(z))
    below = s*s + t*t
    w = whole(s*c/below, sin_r8(aimag(z))*t/below)
  end function tanh_c8

  pure elemental function tan_c8(z) result(w)        ! -i tanh(i z)
    complex(real64), intent(in) :: z
    complex(real64) :: w
    w = tanh_c8(whole(-aimag(z), real(z)))
    w = whole(aimag(w), -real(w))
  end function tan_c8

  pure elemental function asinh_c8(z) result(w)      ! -i asin(i z)
    complex(real64), intent(in) :: z
    complex(real64) :: w
    w = asin_c8(whole(-aimag(z), real(z)))
    w = whole(aimag(w), -real(w))
  end function asinh_c8

  pure elemental function asin_c8(z) result(w)
    complex(real64), intent(in) :: z
    complex(real64) :: w, a, b
    if (abs(aimag(z)) <= 0 .and. abs(real(z)) <= 1) then
      w = whole(asin_r8(real(z)), aimag(z))
      return
    end if
    a = sqrt_c8(whole(1 - real(z), -aimag(z)))
    b = sqrt_c8(whole(1 + real(z), aimag(z)))
    w = whole(atan2_r8(real(z), real(a)*real(b) - aimag(a)*aimag(b)), asinh_r8(real(b)*(-aimag(a)) + aimag(b)*real(a)))
    w = whole(real(w), sign(aimag(w), aimag(z)))
  end function asin_c8

  pure elemental function acos_c8(z) result(w)
    complex(real64), intent(in) :: z
    complex(real64) :: w, a, b
    if (abs(aimag(z)) <= 0 .and. abs(real(z)) <= 1) then
      w = whole(acos_r8(real(z)), -aimag(z))
      return
    end if
    a = sqrt_c8(whole(1 - real(z), -aimag(z)))
    b = sqrt_c8(whole(1 + real(z), aimag(z)))
    w = whole(2*atan2_r8(real(a), real(b)), asinh_r8(real(b)*aimag(a) - aimag(b)*real(a)))
  end function acos_c8

  pure elemental function acosh_c8(z) result(w)
    complex(real64), intent(in) :: z
    complex(real64) :: w, a, b
    if (abs(aimag(z)) <= 0 .and. real(z) >= 1) then
      w = whole(acosh_r8(real(z)), aimag(z))
      return
    end if
    a = sqrt_c8(whole(real(z) - 1, aimag(z)))
    b = sqrt_c8(whole(real(z) + 1, aimag(z)))
    w = whole(asinh_r8(real(a)*real(b) + aimag(a)*aimag(b)), 2*atan2_r8(aimag(a), real(b)))
  end function acosh_c8

  pure elemental function atanh_c8(z) result(w)
    complex(real64), intent(in) :: z
    complex(real64) :: w
    real(real64) :: x, y, above, below
    x = abs(real(z))
    y = aimag(z)
    if (x > large .or. abs(y) > large) then
      w = whole(0.0_real64, sign(half_pi, y))
    else
      above = 4*x
      below = (1 - x)**2 + y*y
      w = whole(0.25_real64*log_of_one_plus(above/below), 0.5_real64*atan2_r8(2*y, one_less_squares(x, y)))
    end if
    w = whole(sign(real(w), real(z)), aimag(w))
  end function atanh_c8

  pure elemental function atan_c8(y) result(w)       ! -i atanh(i z)
    complex(real64), intent(in) :: y
    complex(real64) :: w
    w = atanh_c8(whole(-aimag(y), real(y)))
    w = whole(aimag(w), -real(w))
  end function atan_c8

  pure elemental function quotient_c8(a, b) result(w)
    complex(real64), intent(in) :: a, b
    complex(real64) :: w
    real(real64), parameter :: least = 1.0e-150_real64, most = 1.0e150_real64
    real(real64) :: largest, other
    largest = max(abs(real(b)), abs(aimag(b)))
    other = max(abs(real(a)), abs(aimag(a)))
    if (largest > least .and. max(largest, other) < most .and. (other > least .or. other <= 0)) then
      w = plain_quotient(a, b)
    else
      w = far_quotient(a, b)
    end if
  end function quotient_c8

  pure elemental function far_quotient(a, b) result(w)
    complex(real64), intent(in) :: a, b
    complex(real64) :: w
    integer(int64) :: up, down
    real(real64) :: largest, x, y
    largest = max(abs(real(b)), abs(aimag(b)))
    if (largest <= 0 .or. .not. largest <= huge(largest)) then
      w = whole(real(a)/largest, aimag(a)/largest)   ! infinite, 0 or not a number
      if (largest <= 0) w = whole(largest/largest, largest/largest)          ! by 0: not a number, as with gfortran
    else
      down = -exponent_r8(largest)
      up = 0
      if (max(abs(real(a)), abs(aimag(a))) <= huge(largest)) up = -exponent_r8(max(abs(real(a)), abs(aimag(a))))
      w = plain_quotient(whole(scale_r8(real(a), up), scale_r8(aimag(a), up)), &
                         whole(scale_r8(real(b), down), scale_r8(aimag(b), down)))
      x = scale_r8(real(w), down - up)
      y = scale_r8(aimag(w), down - up)
      w = whole(x, y)
    end if
  end function far_quotient

  ! As gfortran: through the ratio of the parts of b. One pair of divisions for both cases keeps it short, so that it is
  ! inlined: results that the next quotient needs must not go through memory
  pure elemental function plain_quotient(a, b) result(w)
    complex(real64), intent(in) :: a, b
    complex(real64) :: w
    real(real64) :: ratio, divisor, x, y, p, q, r, s
    p = real(a)
    q = aimag(a)
    r = real(b)
    s = aimag(b)
    if (abs(r) < abs(s)) then
      ratio = r/s
      divisor = r*ratio + s
      x = p*ratio + q
      y = q*ratio - p
    else
      ratio = s/r
      divisor = s*ratio + r
      x = q*ratio + p
      y = q - p*ratio
    end if
    w = whole(x/divisor, y/divisor)
  end function plain_quotient

  pure elemental function power_c8_i8(z, n) result(w)
    complex(real64), intent(in) :: z
    integer(int64), intent(in) :: n
    complex(real64) :: w, square
    integer(int64) :: rest
    w = (1.0_real64, 0.0_real64)
    square = z
    if (n < 0) square = quotient_c8((1.0_real64, 0.0_real64), z)
    rest = abs(n)
    do while (rest > 0)
      if (btest(rest, 0)) w = w*square
      rest = shiftr(rest, 1)
      if (rest > 0) square = square*square
    end do
  end function power_c8_i8

  pure elemental function quotient_c4(a, b) result(w)            ! rounded as by gfortran
    complex(real32), intent(in) :: a, b
    complex(real32) :: w
    real(real32), parameter :: least = 1.0e-18_real32, most = 1.0e18_real32
    real(real32) :: ratio, divisor, largest, other
    largest = max(abs(real(b)), abs(aimag(b)))
    other = max(abs(real(a)), abs(aimag(a)))
    if (.not. (min(largest, other) > least .and. max(largest, other) < most)) then
      w = cmplx(quotient_c8(cmplx(a, kind=real64), cmplx(b, kind=real64)), kind=real32)
    else if (abs(real(b)) < abs(aimag(b))) then
      ratio = real(b)/aimag(b)
      divisor = real(b)*ratio + aimag(b)
      w = cmplx((real(a)*ratio + aimag(a))/divisor, (aimag(a)*ratio - real(a))/divisor, real32)
    else
      ratio = aimag(b)/real(b)
      divisor = aimag(b)*ratio + real(b)
      w = cmplx((aimag(a)*ratio + real(a))/divisor, (aimag(a) - real(a)*ratio)/divisor, real32)
    end if
  end function quotient_c4

  pure elemental function power_c4_i8(z, n) result(w)
    complex(real32), intent(in) :: z
    integer(int64), intent(in) :: n
    complex(real32) :: w, square
    integer(int64) :: rest
    w = (1.0_real32, 0.0_real32)
    square = z
    if (n < 0) square = quotient_c4((1.0_real32, 0.0_real32), z)
    rest = abs(n)
    do while (rest > 0)
      if (btest(rest, 0)) w = w*square
      rest = shiftr(rest, 1)
      if (rest > 0) square = square*square
    end do
  end function power_c4_i8

end module fortrt_complex
