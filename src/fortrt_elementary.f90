!> exp, log, sin, cos and x**y for real32 and real64, correctly rounded: the result is the number of the format next
!> to the exact value. So it is the same on every processor and with every compiler.
!>
!> The method for each function: subtract the nearest entry of a table, take a short polynomial for the rest, and add both as
!> an unrounded sum high + low that has a known error. If high + low has the same rounded value with the error added and
!> subtracted, that is the result (Ziv's test). Otherwise fortrt_many_digits decides, about once in thousands of calls.
!>
!> The tables are made by tools/make_elementary_tables.f90. Their high parts are so short that the products with them
!> are exact. The polynomials are written by app/gen_elementary_series.f90 of fortsym.
!>
!> No operation needs a fused multiply-add. The result stays right if the compiler makes one of a product and a sum.
!> Infinity, NaN and the special cases of x**y are those of IEEE 754.
module fortrt_elementary
  use, intrinsic :: iso_fortran_env, only: int32, int64, real32, real64
  use fortrt_elementary_tables, only: ln2_high, ln2_low, ln2_4096_high, ln2_4096_middle, ln2_4096_low, pi_256_high, pi_256_middle, &
    pi_256_low, pi_256_short, pi_256_rest, pi_256_second, pi_256_third, power_high, power_low, fine_power_high, fine_power_low, &
    factor, log_high, log_low, sin_high, sin_low
  use fortrt_many_digits, only: exact_exp, exact_log, exact_sin, exact_cos, exact_power
  implicit none
  private
  public :: exp_r4, exp_r8, log_r4, log_r8, sin_r4, sin_r8, cos_r4, cos_r8, power_r4_r4, power_r4_i8, &
            power_r8_r8, power_r8_i8
  public :: exp_parts, log_parts, sin_parts, scaled

  ! Adding it rounds a number below 2**51 to an integer, which is then in the last bits
  real(real64), parameter :: to_integer = 6755399441055744.0_real64
  real(real64), parameter :: steps_exp = 5909.278887481194_real64      ! 4096/log(2)
  real(real64), parameter :: steps_sin = 81.48733086305042_real64      ! 256/pi
  real(real64), parameter :: exp_largest = 709.782712893384_real64     ! exp is infinite above
  integer(int64), parameter :: mantissa_bits = 2_int64**52 - 1
  integer(int64), parameter :: exponent_of_1 = shiftl(1023_int64, 52)
  integer(int64), parameter :: exponent_of_half = shiftl(1022_int64, 52)

contains

  ! ------ exp

  pure elemental function exp_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    real(real64) :: high, low, error
    integer(int64) :: exponent

    if (abs(x) < 2.0_real64**(-54)) then
      y = 1 + x
    else if (x >= -708 .and. x <= 709.75_real64) then
      call exp_parts(x, 0.0_real64, high, low, exponent)
      error = high*2.0_real64**(-66)
      y = high + (low - error)
      if (y == high + (low + error)) then
        y = scaled(y, exponent)
      else
        y = exact_exp(x, 53)
      end if
    else if (x > exp_largest) then
      y = x*huge(x)
    else if (x < -746) then
      y = 0
    else if (x == x) then
      y = exact_exp(x, 53)
    else
      y = x + x
    end if
  end function exp_r8

  !> exp(x + rest) = (high + low) 2**exponent with 1/2 < high < 2 and abs(x) < 746.
  !> The relative error is below 2**(-66), abs(rest) < 2**(-42).
  pure subroutine exp_parts(x, rest, high, low, exponent)
    real(real64), intent(in) :: x, rest
    real(real64), intent(out) :: high, low
    integer(int64), intent(out) :: exponent
    real(real64) :: k, r, r_low, t, t_low, p, q, a, b
    integer(int64) :: step
    integer :: i, j

    ! x = k log(2)/4096 + r
    k = x*steps_exp + to_integer
    step = transfer(k, step) - transfer(to_integer, step)
    k = k - to_integer
    a = x - k*ln2_4096_high
    b = k*ln2_4096_middle
    r = a - b
    p = r - a
    r_low = ((a - (r - p)) - (b + p)) + (rest - k*ln2_4096_low)
    ! 2**(k/4096) = 2**exponent (t + t_low)
    i = int(iand(shifta(step, 6), 63_int64))
    j = int(iand(step, 63_int64))
    exponent = shifta(step, 12)
    t = power_high(i)*fine_power_high(j)
    t_low = power_high(i)*fine_power_low(j) + power_low(i)*(fine_power_high(j) + fine_power_low(j))
    ! exp(r + r_low) - 1 = r + q
    q = r_low + r*(r_low + r*exp_tail(r))
    p = t*r
    a = t + p
    b = (p - (a - t)) + (t_low + (t_low*r + (t + t_low)*q))
    high = a + b
    low = b - (high - a)
  end subroutine exp_parts

  !> y 2**exponent for normal y and result
  pure elemental function scaled(y, exponent) result(z)
    real(real64), intent(in) :: y
    integer(int64), intent(in) :: exponent
    real(real64) :: z
    z = transfer(transfer(y, exponent) + shiftl(exponent, 52), z)
  end function scaled

  ! ------ log

  pure elemental function log_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    real(real64) :: high, low, error

    if (x > 0 .and. x <= huge(x)) then
      call log_parts(x, high, low, error)
      y = high + (low - error)
      if (y /= high + (low + error)) y = exact_log(x, high, 53)
    else if (x == 0) then
      y = -1/abs(x)
    else if (x < 0) then
      y = (x - x)/(x - x)
    else
      y = x + x
    end if
  end function log_r8

  !> log(x) = high + low, wrong by less than error. 0 < x < infinity
  pure subroutine log_parts(x, high, low, error)
    real(real64), intent(in) :: x
    real(real64), intent(out) :: high, low, error
    real(real64) :: m, m_high, e, z, z_low, a, b, c, c_low, s, t
    integer(int64) :: bits
    integer :: exponent, i

    ! x = m 2**e, about sqrt(1/2) < m < sqrt(2)
    bits = transfer(x, bits)
    exponent = int(shiftr(bits, 52)) - 1023
    if (exponent == -1023) then
      bits = transfer(x*2.0_real64**54, bits)
      exponent = int(shiftr(bits, 52)) - 1077
    end if
    bits = iand(bits, mantissa_bits)
    i = int(shiftr(bits, 45))
    if (i >= 53) then
      exponent = exponent + 1
      bits = ior(bits, exponent_of_half)
    else
      bits = ior(bits, exponent_of_1)
    end if
    m = transfer(bits, m)
    e = exponent
    ! z + z_low = factor m - 1, exact as factor has 9 bits and m_high 32
    m_high = transfer(iand(bits, not(2_int64**21 - 1)), m)
    a = factor(i)*m_high - 1
    b = factor(i)*(m - m_high)
    z = a + b
    c = z - a
    z_low = (a - (z - c)) + (b - c)
    ! log(1 + z) = z - z**2/2 + z**3 (1/3 - z/4 ...)
    a = first_bits(z)
    c = a*a
    c_low = (z + a)*(z - a)
    t = z*(z*z)*log_tail(z)
    t = t + (z_low - (z*z_low + 0.5_real64*c_low)) + (log_low(i) + e*ln2_low)
    a = log_high(i) + e*ln2_high
    s = a + z
    b = s - a
    b = (a - (s - b)) + (z - b)
    c = 0.5_real64*c
    a = s - c
    b = b + ((s - a) - c) + t
    high = a + b
    low = b - (high - a)
    error = abs(z)*2.0_real64**(-65) + abs(high)*2.0_real64**(-90)
  end subroutine log_parts

  ! ------ sin and cos

  pure elemental function sin_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    real(real64) :: high, low, error

    if (abs(x) < 2.0_real64**(-26)) then
      y = x
    else if (abs(x) < 2.0_real64**40) then
      call sin_parts(x, 0_int64, high, low, error)
      y = high + (low - error)
      if (y /= high + (low + error)) y = exact_sin(x, 53)
    else if (abs(x) <= huge(x)) then
      y = exact_sin(x, 53)
    else
      y = x - x
    end if
  end function sin_r8

  pure elemental function cos_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    real(real64) :: high, low, error

    if (abs(x) < 2.0_real64**(-27)) then
      y = 1
    else if (abs(x) < 2.0_real64**40) then
      call sin_parts(x, 128_int64, high, low, error)
      y = high + (low - error)
      if (y /= high + (low + error)) y = exact_cos(x, 53)
    else if (abs(x) <= huge(x)) then
      y = exact_cos(x, 53)
    else
      y = x - x
    end if
  end function cos_r8

  !> sin(x + quarter pi/256) = high + low, wrong by less than error. abs(x) < 2**40
  pure subroutine sin_parts(x, quarter, high, low, error)
    real(real64), intent(in) :: x
    integer(int64), intent(in) :: quarter
    real(real64), intent(out) :: high, low, error
    real(real64) :: r, r_low, w, a, b, p, s, s_low, t, t_low
    integer(int64) :: step
    integer :: i

    call subtract_steps(x, step, r, r_low, error)
    step = step + quarter
    ! sin and cos of step pi/256
    i = int(iand(step, 255_int64))
    if (i <= 128) then
      s = sin_high(i)
      s_low = sin_low(i)
      t = sin_high(128 - i)
      t_low = sin_low(128 - i)
    else
      s = sin_high(256 - i)
      s_low = sin_low(256 - i)
      t = -sin_high(i - 128)
      t_low = -sin_low(i - 128)
    end if
    ! s cos(r) + t sin(r)
    w = r*r
    a = first_bits(r)
    p = t*a
    b = t*(r - a) + (s_low + (t*r_low + t_low*r))
    a = s + p
    b = (p - (a - s)) + b
    b = b + ((t + t_low)*(r*w)*sin_tail(w) - (s + s_low)*(0.5_real64*w - w*w*cos_tail(w) + r*r_low))
    high = a + b
    low = b - (high - a)
    error = abs(high)*2.0_real64**(-65) + error
    if (btest(step, 8)) then
      high = -high
      low = -low
    end if
  end subroutine sin_parts

  !> x = step pi/256 + r + r_low, abs(x) < 2**40
  pure subroutine subtract_steps(x, step, r, r_low, error)
    real(real64), intent(in) :: x
    integer(int64), intent(out) :: step
    real(real64), intent(out) :: r, r_low, error
    real(real64) :: k, a, b, c, d, p, p_low

    k = x*steps_sin + to_integer
    step = transfer(k, step) - transfer(to_integer, step)
    k = k - to_integer
    if (abs(x) < 2.0_real64**20) then
      a = x - k*pi_256_short
      p = k*pi_256_second
      b = a - p
      c = b - a
      d = ((a - (b - c)) - (p + c)) - k*pi_256_third
      error = abs(k)*2.0_real64**(-110)
    else
      call multiply(k, pi_256_high, p, p_low)
      p = x - p
      a = p - p_low
      c = a - p
      d = (p - (a - c)) - (p_low + c)
      call multiply(k, pi_256_middle, p, p_low)
      b = a - p
      c = b - a
      d = d + ((a - (b - c)) - (p + c)) - (p_low + k*pi_256_low)
      error = 2.0_real64**(-110)
    end if
    r = b + d
    r_low = d - (r - b)
  end subroutine subtract_steps

  ! ------ x**y

  pure elemental function power_r8_r8(x, y) result(z)
    real(real64), intent(in) :: x, y
    real(real64) :: z
    real(real64) :: a, high, low, error, l, l_low, p, p_low
    integer(int64) :: exponent
    logical :: negative, is_done

    call special_power(x, y, z, is_done)
    if (is_done) return
    a = abs(x)
    negative = x < 0 .and. is_odd(y)
    call log_parts(a, l, l_low, error)
    p = y*l
    if (abs(p) < 2.0_real64**(-55)) then
      z = 1
    else if (p > 710) then
      z = 2*max(huge(z), a)
    else if (p < -746) then
      z = 0
    else if (p >= -708 .and. p <= 709.75_real64) then
      call multiply(y, l, p, p_low)
      call exp_parts(p, p_low + y*l_low, high, low, exponent)
      error = high*(2.0_real64**(-65) + abs(y)*error*1.01_real64)
      z = high + (low - error)
      if (z == high + (low + error)) then
        z = scaled(z, exponent)
      else
        call simple_power(a, y, 53, z, is_done)
        if (.not. is_done) z = exact_power(a, y, l, 53)
      end if
    else
      z = exact_power(a, y, l, 53)
    end if
    if (negative) z = -z
  end function power_r8_r8

  !> x**n. n above 2**53 is rounded
  pure elemental function power_r8_i8(x, n) result(z)
    real(real64), intent(in) :: x
    integer(int64), intent(in) :: n
    real(real64) :: z
    real(real64) :: high, low, error
    logical :: is_done

    call multiply_often(x, n, high, low, is_done)
    if (is_done) then
      error = abs(high)*2.0_real64**(-90)
      z = high + (low - error)
      if (z == high + (low + error)) return
    end if
    z = power_r8_r8(x, real(n, real64))
    if (x < 0 .and. btest(n, 0)) z = -abs(z)
  end function power_r8_i8

  !> x**n = high + low with a relative error below 2**(-90), if n is small and the result not too large or small.
  !> Each step doubles the relative error and adds less than 2**(-101), so 6 bits of n give less than 2**(-94).
  pure subroutine multiply_often(x, n, high, low, is_done)
    real(real64), intent(in) :: x
    integer(int64), intent(in) :: n
    real(real64), intent(out) :: high, low
    logical, intent(out) :: is_done
    real(real64) :: p, p_low, a
    integer :: i, count

    high = 1
    low = 0
    is_done = n > -64 .and. n < 64 .and. abs(x) > 2.0_real64**(-14) .and. abs(x) < 2.0_real64**14
    if (.not. is_done .or. n == 0) return
    count = int(abs(n))
    high = x
    do i = 30 - leadz(count), 0, -1
      call multiply(high, high, p, p_low)
      p_low = p_low + 2*(high*low)
      high = p + p_low
      low = p_low - (high - p)
      if (btest(count, i)) then
        call multiply(high, x, p, p_low)
        p_low = p_low + low*x
        high = p + p_low
        low = p_low - (high - p)
      end if
    end do
    if (n < 0) then
      a = 1/high
      call multiply(a, high, p, p_low)
      p_low = (((1 - p) - p_low) - a*low)*a
      high = a + p_low
      low = p_low - (high - a)
    end if
  end subroutine multiply_often

  !> x**y if x or y is 0, 1, infinite or NaN, or if x < 0 and y is not an integer
  pure subroutine special_power(x, y, z, is_done)
    real(real64), intent(in) :: x, y
    real(real64), intent(out) :: z
    logical, intent(out) :: is_done
    real(real64) :: a

    is_done = .true.
    a = abs(x)
    z = 1
    if (x > 0 .and. a <= huge(a) .and. abs(y) <= huge(y) .and. x /= 1 .and. y /= 0) then
      is_done = .false.
    else if (y == 0 .or. x == 1) then
      z = 1
    else if (x /= x .or. y /= y) then
      z = x + y
    else if (abs(y) > huge(y)) then
      if (a == 1) then
        z = 1
      else if ((a > 1) .eqv. (y > 0)) then
        z = abs(y)
      else
        z = 0
      end if
    else if (a == 0 .or. a > huge(a)) then
      if (y > 0) then
        z = a
      else
        z = 1/a
      end if
      if (is_odd(y)) z = sign(z, x)
    else if (y /= anint(y) .and. abs(y) < 2.0_real64**53) then
      z = (x - x)/(x - x)
    else
      is_done = .false.
    end if
  end subroutine special_power

  pure elemental function is_odd(y) result(answer)
    real(real64), intent(in) :: y
    logical :: answer
    answer = .false.
    if (abs(y) < 2.0_real64**53) then
      if (y == int(y, int64)) answer = btest(int(y, int64), 0)
    end if
  end function is_odd

  !> x**y where a few operations give it exactly or, for real64, with one rounding: Ziv's test cannot decide these results
  pure subroutine simple_power(x, y, digits, z, is_done)
    real(real64), intent(in) :: x, y
    integer, intent(in) :: digits
    real(real64), intent(out) :: z
    logical, intent(out) :: is_done
    real(real64) :: p, p_low
    integer :: i

    is_done = .false.
    z = 0
    if (y == 0.5_real64) then
      z = sqrt(x)
      is_done = .true.
    else if (abs(y) <= 64 .and. x > 2.0_real64**(-450) .and. x < 2.0_real64**450) then
      if (y /= int(y)) return
      z = x
      do i = 2, abs(int(y))
        ! Only the last product may be rounded
        call multiply(z, x, p, p_low)
        if (p > 2.0_real64**450 .or. p < 2.0_real64**(-450)) return
        z = p
        if (p_low /= 0 .and. (i < abs(int(y)) .or. y < 0 .or. digits < 53)) return
      end do
      is_done = .true.
      if (y < 0) then
        p = z
        z = 1/p
        if (digits < 53) call multiply(z, (p), p, p_low)
        if (digits < 53) is_done = p == 1 .and. p_low == 0
      end if
    end if
  end subroutine simple_power

  ! ------ real32: calculated in real64 with a relative error below 2**(-49)

  pure elemental function exp_r4(x) result(y)
    real(real32), intent(in) :: x
    real(real32) :: y

    if (x > 89) then
      y = x*huge(x)
    else if (x < -104) then
      y = 0
    else if (x == x) then
      call round_exp(real(x, real64), 2.0_real64**(-49), y)
      if (y < 0) y = real(exact_exp(real(x, real64), 24), real32)
    else
      y = x + x
    end if
  end function exp_r4

  !> exp(x) with a relative error, abs(x) < 105. -1 if this error leaves two results
  pure subroutine round_exp(x, error, y)
    real(real64), intent(in) :: x, error
    real(real32), intent(out) :: y
    real(real64) :: k, r, z
    integer(int64) :: step
    integer :: i, j

    k = x*steps_exp + to_integer
    step = transfer(k, step) - transfer(to_integer, step)
    k = k - to_integer
    r = (x - k*ln2_4096_high) - k*ln2_4096_middle
    i = int(iand(shifta(step, 6), 63_int64))
    j = int(iand(step, 63_int64))
    z = (power_high(i) + power_low(i))*(fine_power_high(j) + fine_power_low(j))
    z = scaled(z + z*(r + r*r*exp_tail_short(r)), shifta(step, 12))
    y = real(z - z*error, real32)
    if (y /= real(z + z*error, real32)) y = -1
  end subroutine round_exp

  pure elemental function log_r4(x) result(y)
    real(real32), intent(in) :: x
    real(real32) :: y
    real(real64) :: z, error

    if (x > 0 .and. x <= huge(x)) then
      z = short_log(real(x, real64))
      error = z*2.0_real64**(-49)
      y = real(z - error, real32)
      if (y /= real(z + error, real32)) y = real(exact_log(real(x, real64), z, 24), real32)
    else if (x == 0) then
      y = -1/abs(x)
    else if (x < 0) then
      y = (x - x)/(x - x)
    else
      y = x + x
    end if
  end function log_r4

  !> log(x) for x of 24 bits
  pure elemental function short_log(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    real(real64) :: z, e
    integer(int64) :: bits
    integer :: exponent, i

    bits = transfer(x, bits)
    exponent = int(shiftr(bits, 52)) - 1023
    bits = iand(bits, mantissa_bits)
    i = int(shiftr(bits, 45))
    if (i >= 53) then
      exponent = exponent + 1
      bits = ior(bits, exponent_of_half)
    else
      bits = ior(bits, exponent_of_1)
    end if
    e = exponent
    z = factor(i)*transfer(bits, z) - 1
    y = z*z*(-0.5_real64 + z*log_tail_short(z))
    y = (log_high(i) + e*ln2_high) + (z + (y + (log_low(i) + e*ln2_low)))
  end function short_log

  pure elemental function sin_r4(x) result(y)
    real(real32), intent(in) :: x
    real(real32) :: y

    if (abs(x) < 2.0_real32**(-12)) then
      y = x
      if (abs(x) > 2.0_real32**(-100)) y = real(real(x, real64)*(1 - real(x, real64)**2/6), real32)
    else if (abs(x) < 2.0_real32**20) then
      call round_sin(real(x, real64), 0_int64, y)
      if (y > 1) y = real(exact_sin(real(x, real64), 24), real32)
    else if (abs(x) <= huge(x)) then
      y = real(exact_sin(real(x, real64), 24), real32)
    else
      y = x - x
    end if
  end function sin_r4

  pure elemental function cos_r4(x) result(y)
    real(real32), intent(in) :: x
    real(real32) :: y

    if (abs(x) < 2.0_real32**(-13)) then
      y = 1
    else if (abs(x) < 2.0_real32**20) then
      call round_sin(real(x, real64), 128_int64, y)
      if (y > 1) y = real(exact_cos(real(x, real64), 24), real32)
    else if (abs(x) <= huge(x)) then
      y = real(exact_cos(real(x, real64), 24), real32)
    else
      y = x - x
    end if
  end function cos_r4

  !> sin(x + quarter pi/256), abs(x) < 2**20. 2 if the error leaves two results
  pure subroutine round_sin(x, quarter, y)
    real(real64), intent(in) :: x
    integer(int64), intent(in) :: quarter
    real(real32), intent(out) :: y
    real(real64) :: k, r, w, s, t, error
    integer(int64) :: step
    integer :: i

    k = x*steps_sin + to_integer
    step = transfer(k, step) - transfer(to_integer, step) + quarter
    k = k - to_integer
    r = (x - k*pi_256_short) - k*pi_256_rest
    i = int(iand(step, 255_int64))
    if (i <= 128) then
      s = sin_high(i) + sin_low(i)
      t = sin_high(128 - i) + sin_low(128 - i)
    else
      s = sin_high(256 - i) + sin_low(256 - i)
      t = -(sin_high(i - 128) + sin_low(i - 128))
    end if
    w = r*r
    s = s + (t*(r + r*w*sin_tail(w)) - s*(w*(0.5_real64 - w*cos_tail(w))))
    if (btest(step, 8)) s = -s
    error = abs(s)*2.0_real64**(-49) + abs(k)*2.0_real64**(-84)
    y = real(s - error, real32)
    if (y /= real(s + error, real32)) y = 2
  end subroutine round_sin

  pure elemental function power_r4_r4(x, y) result(z)
    real(real32), intent(in) :: x, y
    real(real32) :: z
    z = short_power(real(x, real64), real(y, real64))
  end function power_r4_r4

  !> x**n. n above 2**53 is rounded
  pure elemental function power_r4_i8(x, n) result(z)
    real(real32), intent(in) :: x
    integer(int64), intent(in) :: n
    real(real32) :: z
    real(real64) :: wide, square, error
    integer :: rest

    if (n > -64 .and. n < 64 .and. abs(x) > 2.0_real32**(-14) .and. abs(x) < 2.0_real32**14) then
      rest = int(abs(n))
      square = x
      wide = 1
      do while (rest > 0)
        if (btest(rest, 0)) wide = wide*square
        square = square*square
        rest = shiftr(rest, 1)
      end do
      if (n < 0) wide = 1/wide
      error = wide*2.0_real64**(-46)
      z = real(wide - error, real32)
      if (z == real(wide + error, real32)) return
    end if
    z = short_power(real(x, real64), real(n, real64))
    if (x < 0 .and. btest(n, 0)) z = -abs(z)
  end function power_r4_i8

  !> x**y for x of 24 bits
  pure elemental function short_power(x, y) result(z)
    real(real64), intent(in) :: x, y
    real(real32) :: z
    real(real64) :: a, l, p, wide
    logical :: is_done

    call special_power(x, y, wide, is_done)
    if (is_done) then
      z = real(wide, real32)
      return
    end if
    a = abs(x)
    l = short_log(a)
    p = y*l
    if (p > 89) then
      z = 2*max(huge(z), real(a, real32))
    else if (p < -104) then
      z = 0
    else
      call round_exp(p, (1 + abs(p))*2.0_real64**(-49), z)
      if (z < 0) then
        call simple_power(a, y, 24, wide, is_done)
        if (.not. is_done) wide = exact_power(a, y, l, 24)
        z = real(wide, real32)
      end if
    end if
    if (x < 0 .and. is_odd(y)) z = -z
  end function short_power

  ! ------ Arithmetic

  !> a b = p + p_low without error if nothing overflows or is subnormal.
  !> Each number is divided into two of 26 bits (Veltkamp, Dekker).
  pure subroutine multiply(a, b, p, p_low)
    real(real64), intent(in) :: a, b
    real(real64), intent(out) :: p, p_low
    real(real64) :: a_high, a_low, b_high, b_low

    a_high = nearest_bits(a)
    a_low = a - a_high
    b_high = nearest_bits(b)
    b_low = b - b_high
    p = (a*b)                                        ! parentheses: not part of a fused operation
    p_low = (((a_high*b_high - p) + a_high*b_low) + a_low*b_high) + a_low*b_low
  end subroutine multiply

  !> x without its last 27 bits
  pure elemental function first_bits(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = transfer(iand(transfer(x, 1_int64), not(2_int64**27 - 1)), y)
  end function first_bits

  !> x rounded to 26 bits
  pure elemental function nearest_bits(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = transfer(iand(transfer(x, 1_int64) + 2_int64**26, not(2_int64**27 - 1)), y)
  end function nearest_bits

  ! ------ Polynomials, as fortsym writes them
  elemental function exp_tail(r) result(value)
    !! For |r| <= 8.461E-05 with a rounding error below 1.111E-16
    real(real64), intent(in) :: r
    real(real64) :: value
    value = 0.5_real64 + r*(0.16666666666666666_real64 + r*0.041666666666666664_real64)
  end function exp_tail

  elemental function exp_tail_short(r) result(value)
    !! For |r| <= 8.461E-05 with a rounding error below 1.111E-16
    real(real64), intent(in) :: r
    real(real64) :: value
    value = 0.5_real64 + r*0.16666666666666666_real64
  end function exp_tail_short

  elemental function log_tail(z) result(value)
    !! For |z| <= 7.812E-03 with a rounding error below 7.497E-17
    real(real64), intent(in) :: z
    real(real64) :: value
    value = 0.3333333333333333_real64 + z*(-0.25_real64 + z*(0.2_real64 &
      + z*(-0.16666666666666666_real64 + z*(0.14285714285714285_real64 + z*(-0.125_real64 &
      + z*(0.1111111111111111_real64 + z*(-0.1_real64)))))))
  end function log_tail

  elemental function log_tail_short(z) result(value)
    !! For |z| <= 7.812E-03 with a rounding error below 7.497E-17
    real(real64), intent(in) :: z
    real(real64) :: value
    value = 0.3333333333333333_real64 + z*(-0.25_real64 + z*(0.2_real64 &
      + z*(-0.16666666666666666_real64 + z*0.14285714285714285_real64)))
  end function log_tail_short

  elemental function sin_tail(w) result(value)
    !! For |w| <= 3.765E-05 with a rounding error below 3.704E-17
    real(real64), intent(in) :: w
    real(real64) :: value
    value = -0.16666666666666666_real64 + w*(0.008333333333333333_real64 &
      + w*(-0.0001984126984126984_real64))
  end function sin_tail

  elemental function cos_tail(w) result(value)
    !! For |w| <= 3.765E-05 with a rounding error below 9.261E-18
    real(real64), intent(in) :: w
    real(real64) :: value
    value = 0.041666666666666664_real64 + w*(-0.001388888888888889_real64)
  end function cos_tail

end module fortrt_elementary
