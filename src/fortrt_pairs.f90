!> Arithmetic with sums of two reals, high + low, which have about 32 digits. No operation needs a fused multiply-add
!> (T. J. Dekker, Numerische Mathematik 18, 224, 1971).
module fortrt_pairs
  use, intrinsic :: iso_fortran_env, only: int64, real64
  implicit none
  private
  public :: pair, operator(+), operator(-), operator(*), operator(/), exact_sum, exact_product, root, exp_pair, log_pair, &
            sin_pair, cos_pair, atan_pair, value, times_power, ln2, pi_half

  type :: pair
    real(real64) :: high, low
  end type pair

  type(pair), parameter :: ln2 = pair(0.6931471805599453_real64, 2.3190468138462996e-17_real64)
  type(pair), parameter :: pi_half = pair(1.5707963267948966_real64, 6.123233995736766e-17_real64)

  interface operator(+)
    module procedure add, add_real
  end interface
  interface operator(-)
    module procedure subtract, subtract_real, negate
  end interface
  interface operator(*)
    module procedure multiply, multiply_real
  end interface
  interface operator(/)
    module procedure divide, divide_real
  end interface

contains

  pure elemental function value(a) result(x)
    type(pair), intent(in) :: a
    real(real64) :: x
    x = a%high + a%low
  end function value

  pure elemental function exact_sum(a, b) result(c)
    real(real64), intent(in) :: a, b
    type(pair) :: c
    real(real64) :: t
    c%high = a + b
    t = c%high - a
    c%low = (a - (c%high - t)) + (b - t)
  end function exact_sum

  pure elemental function exact_product(a, b) result(c)          ! abs(a), abs(b) < 2**995
    real(real64), intent(in) :: a, b
    type(pair) :: c
    real(real64) :: a_high, a_low, b_high, b_low
    a_high = first_bits(a)
    a_low = a - a_high
    b_high = first_bits(b)
    b_low = b - b_high
    c%high = a*b
    c%low = ((a_high*b_high - c%high) + a_high*b_low + a_low*b_high) + a_low*b_low
  end function exact_product

  pure elemental function first_bits(a) result(b)    ! 26 of them, the others are 0
    real(real64), intent(in) :: a
    real(real64) :: b
    b = transfer(iand(transfer(a, 0_int64), not(134217727_int64)), b)
  end function first_bits

  pure elemental function ordered(high, low) result(c)           ! abs(low) is not above abs(high)
    real(real64), intent(in) :: high, low
    type(pair) :: c
    c%high = high + low
    c%low = low - (c%high - high)
  end function ordered

  pure elemental function add(a, b) result(c)
    type(pair), intent(in) :: a, b
    type(pair) :: c, s, t
    s = exact_sum(a%high, b%high)
    t = exact_sum(a%low, b%low)
    s = ordered(s%high, s%low + t%high)
    c = ordered(s%high, s%low + t%low)
  end function add

  pure elemental function add_real(a, b) result(c)
    type(pair), intent(in) :: a
    real(real64), intent(in) :: b
    type(pair) :: c, s
    s = exact_sum(a%high, b)
    c = ordered(s%high, s%low + a%low)
  end function add_real

  pure elemental function negate(a) result(c)
    type(pair), intent(in) :: a
    type(pair) :: c
    c%high = -a%high
    c%low = -a%low
  end function negate

  pure elemental function subtract(a, b) result(c)
    type(pair), intent(in) :: a, b
    type(pair) :: c
    c = add(a, negate(b))
  end function subtract

  pure elemental function subtract_real(a, b) result(c)
    type(pair), intent(in) :: a
    real(real64), intent(in) :: b
    type(pair) :: c
    c = add_real(a, -b)
  end function subtract_real

  pure elemental function multiply(a, b) result(c)
    type(pair), intent(in) :: a, b
    type(pair) :: c, p
    p = exact_product(a%high, b%high)
    c = ordered(p%high, p%low + (a%high*b%low + a%low*b%high))
  end function multiply

  pure elemental function multiply_real(a, b) result(c)
    type(pair), intent(in) :: a
    real(real64), intent(in) :: b
    type(pair) :: c, p
    p = exact_product(a%high, b)
    c = ordered(p%high, p%low + a%low*b)
  end function multiply_real

  pure elemental function divide(a, b) result(c)
    type(pair), intent(in) :: a, b
    type(pair) :: c, rest
    real(real64) :: q, r, s
    q = a%high/b%high
    rest = subtract(a, multiply_real(b, q))
    r = rest%high/b%high
    rest = subtract(rest, multiply_real(b, r))
    s = rest%high/b%high
    c = ordered(q, r)
    c = add_real(c, s)
  end function divide

  pure elemental function divide_real(a, b) result(c)
    type(pair), intent(in) :: a
    real(real64), intent(in) :: b
    type(pair) :: c
    c = divide(a, pair(b, 0.0_real64))
  end function divide_real

  pure elemental function times_power(a, n) result(c)            ! a 2**n for normal results
    type(pair), intent(in) :: a
    integer, intent(in) :: n
    type(pair) :: c
    real(real64) :: factor
    factor = transfer(shiftl(int(n + 1023, int64), 52), factor)
    c%high = a%high*factor
    c%low = a%low*factor
  end function times_power

  pure elemental function root(a) result(c)
    type(pair), intent(in) :: a
    type(pair) :: c, rest
    real(real64) :: x
    c = pair(0.0_real64, 0.0_real64)
    if (a%high <= 0) return
    x = sqrt(a%high)
    rest = subtract(a, exact_product(x, x))
    c = ordered(x, rest%high/(2*x))
    rest = subtract(a, multiply(c, c))
    c = add_real(c, rest%high/(2*x))
  end function root

  !> exp(a) for abs(a) < 700: a = n log(2) + 64 r, a series for r, and squares
  pure elemental function exp_pair(a) result(c)
    type(pair), intent(in) :: a
    type(pair) :: c, r, term
    integer :: n, i
    n = nint(a%high/ln2%high)
    r = times_power(a - ln2*real(n, real64), -6)
    c = r
    term = r
    do i = 2, 13
      term = (term*r)/real(i, real64)
      c = c + term
      if (abs(term%high) < abs(c%high)*1.0e-34_real64) exit
    end do
    do i = 1, 6                                      ! exp(2 r) - 1 from exp(r) - 1, which keeps the digits
      c = times_power(c, 1) + c*c
    end do
    c = c + 1.0_real64
    if (n < -1000) then
      c = times_power(times_power(c, n + 100), -100)
    else
      c = times_power(c, min(n, 1000))
      if (n > 1000) c = times_power(c, n - 1000)
    end if
  end function exp_pair

  pure elemental function log_pair(a) result(c)      ! a > 0. One step of Newton's method from log of the first part
    type(pair), intent(in) :: a
    type(pair) :: c, m, y
    integer(int64) :: bits
    integer :: n
    real(real64) :: x, z, w, first
    m = a
    n = 0
    if (m%high < 1.0e-290_real64) then
      m = times_power(m, 100)
      n = -100
    else if (m%high > 1.0e290_real64) then           ! the power below has to be a normal number
      m = times_power(m, -100)
      n = 100
    end if
    bits = transfer(m%high, bits)
    n = n + int(shiftr(bits, 52)) - 1023
    m = times_power(m, 1023 - int(shiftr(bits, 52)))             ! 1 <= m < 2
    if (m%high > 1.4142135623730951_real64) then
      m = times_power(m, -1)
      n = n + 1
    end if
    if (abs(m%high - 1) < 0.001_real64) then         ! 2 (z + z**3/3 + ...) with all digits
      m = m - 1.0_real64
      y = m/(m + 2.0_real64)
      m = y*y
      c = m/11.0_real64 + 1.0_real64/9
      c = c*m + pair(0.14285714285714285_real64, 7.93016446160826e-18_real64)
      c = c*m + pair(0.2_real64, -1.1102230246251566e-17_real64)
      c = c*m + pair(0.3333333333333333_real64, 1.850371707708594e-17_real64)
      c = y*(c*m + 1.0_real64)
      c = ln2*real(n, real64) + times_power(c, 1)
      return
    end if
    x = m%high
    z = (x - 1)/(x + 1)                              ! log(x) = 2 (z + z**3/3 + ...), about 15 digits
    w = z*z
    first = 2*z*(1 + w*(1.0_real64/3 + w*(1.0_real64/5 + w*(1.0_real64/7 + w*(1.0_real64/9 + w*(1.0_real64/11 + &
            w*(1.0_real64/13 + w*(1.0_real64/15 + w*(1.0_real64/17 + w*(1.0_real64/19 + w*(1.0_real64/21)))))))))))
    y = m*exp_pair(pair(-first, 0.0_real64)) - 1.0_real64        ! log(m) = first + log(1 + y)
    c = (y - (y*y)/2.0_real64 + (y*y*y)/3.0_real64) + first
    c = ln2*real(n, real64) + c
  end function log_pair

  !> The series of the sine and the cosine, abs(a) < 1
  pure elemental function sin_pair(a) result(c)
    type(pair), intent(in) :: a
    type(pair) :: c, term, square
    integer :: i
    square = -(a*a)
    c = a
    term = a
    do i = 2, 40, 2
      term = (term*square)/real(i*(i + 1), real64)
      c = c + term
      if (abs(term%high) <= abs(c%high)*1.0e-34_real64) exit
    end do
  end function sin_pair

  pure elemental function cos_pair(a) result(c)
    type(pair), intent(in) :: a
    type(pair) :: c, term, square
    integer :: i
    square = -(a*a)
    c = pair(1.0_real64, 0.0_real64)
    term = c
    do i = 1, 40, 2
      term = (term*square)/real(i*(i + 1), real64)
      c = c + term
      if (abs(term%high) <= 1.0e-34_real64) exit
    end do
  end function cos_pair

  !> atan(a) = b + atan((a - tan(b))/(1 + a tan(b))) for a b that is close, of the usual precision. abs(a) <= 1
  pure elemental function atan_pair(a) result(c)
    type(pair), intent(in) :: a
    type(pair) :: c, rest, t, square
    real(real64) :: x, b
    integer :: i
    if (abs(a%high) < 0.01_real64) then
      rest = a
      b = 0
    else
      ! two halvings of the angle, then the first terms of the series
      x = a%high/(1 + sqrt(1 + a%high**2))
      x = x/(1 + sqrt(1 + x*x))
      b = 4*x*(1 - x*x*(1.0_real64/3 - x*x*(1.0_real64/5 - x*x*(1.0_real64/7 - x*x*(1.0_real64/9 - x*x*(1.0_real64/11 - &
          x*x*(1.0_real64/13)))))))
      t = sin_pair(pair(b, 0.0_real64))/cos_pair(pair(b, 0.0_real64))
      rest = (a - t)/(a*t + 1.0_real64)
    end if
    square = -(rest*rest)
    c = rest
    t = rest
    do i = 3, 21, 2
      t = t*square
      c = c + t/real(i, real64)
      if (abs(t%high) <= abs(c%high)*1.0e-34_real64) exit
    end do
    c = c + b
  end function atan_pair

end module fortrt_pairs
