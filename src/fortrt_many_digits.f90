!> exp, log, sin, cos and x**y, correctly rounded, with integers only. The fast functions in fortrt_elementary come
!> here when their digits do not decide how to round, so it is short instead of fast.
!>
!> A number is sum a(i) 2**(-28 i), i = 0 to n, never negative. It is calculated with n = 9 and, if that does not
!> decide, with n = 20. None of the results is a number of the format or the middle of two, except the ones that are
!> treated on their own. So it always ends.
module fortrt_many_digits
  use, intrinsic :: iso_fortran_env, only: int64, real64
  use fortrt_constants, only: half_pi, ln2, two_over_pi
  implicit none
  private
  public :: exact_exp, exact_log, exact_sin, exact_cos, exact_power, exact_angle
  public :: exp_series, sin_cos_series, log_digits, round_digits, set_digits    ! for the tables

  integer(int64), parameter :: base = 2_int64**28
  integer, parameter :: short = 9, long = 20
  integer, parameter :: unsure = 3                   ! last digits that can be wrong

contains

  ! ------ Arithmetic

  pure subroutine carry(a, n)
    integer, intent(in) :: n
    integer(int64), intent(inout) :: a(0:n)
    integer :: i
    do i = n, 1, -1
      a(i - 1) = a(i - 1) + ishft(a(i), -28)
      a(i) = iand(a(i), base - 1)
    end do
  end subroutine carry

  pure subroutine multiply(a, b, c, n)
    integer, intent(in) :: n
    integer(int64), intent(in) :: a(0:n), b(0:n)
    integer(int64), intent(out) :: c(0:n)
    integer(int64) :: sum
    integer :: i, k
    sum = 0
    do k = n, 0, -1
      do i = 0, k
        sum = sum + a(i)*b(k - i)
      end do
      if (k > 0) c(k) = iand(sum, base - 1)
      if (k == 0) c(k) = sum
      sum = ishft(sum, -28)
    end do
  end subroutine multiply

  pure subroutine divide(a, by, n)
    integer, intent(in) :: by, n
    integer(int64), intent(inout) :: a(0:n)
    integer(int64) :: rest
    integer :: i
    rest = 0
    do i = 0, n
      rest = rest*base + a(i)
      a(i) = rest/by
      rest = rest - a(i)*by
    end do
  end subroutine divide

  !> a - b, which is not negative
  pure subroutine subtract(a, b, c, n)
    integer, intent(in) :: n
    integer(int64), intent(in) :: a(0:n), b(0:n)
    integer(int64), intent(out) :: c(0:n)
    integer(int64) :: borrow
    integer :: i
    borrow = 0
    do i = n, 0, -1
      c(i) = a(i) - b(i) - borrow
      borrow = 0
      if (c(i) >= 0 .or. i == 0) cycle
      c(i) = c(i) + base
      borrow = 1
    end do
  end subroutine subtract

  pure function is_less(a, b, n) result(answer)
    integer, intent(in) :: n
    integer(int64), intent(in) :: a(0:n), b(0:n)
    logical :: answer
    integer :: i
    answer = .false.
    do i = 0, n
      if (a(i) == b(i)) cycle
      answer = a(i) < b(i)
      return
    end do
  end function is_less

  pure function is_zero(a, n) result(answer)
    integer, intent(in) :: n
    integer(int64), intent(in) :: a(0:n)
    logical :: answer
    integer :: i
    answer = .false.
    do i = 0, n
      if (a(i) /= 0) return
    end do
    answer = .true.
  end function is_zero

  !> a factor 2**exponent, with factor < 2**56
  pure subroutine scale_digits(a, factor, exponent, b, n)
    integer, intent(in) :: exponent, n
    integer(int64), intent(in) :: a(0:n), factor
    integer(int64), intent(out) :: b(0:n)
    integer(int64) :: part(0:2), low, high
    integer :: shift, digits, i, k, at
    digits = shiftr_down(exponent, 28)
    shift = exponent - 28*digits
    low = ishft(iand(factor, base - 1), shift)
    high = ishft(ishft(factor, -28), shift)
    part(0) = iand(low, base - 1)
    high = high + ishft(low, -28)
    part(1) = iand(high, base - 1)
    part(2) = ishft(high, -28)
    b = 0
    do k = 0, 2
      do i = 0, n
        at = i - k - digits
        if (at > n) exit
        if (at >= 0) then
          b(at) = b(at) + a(i)*part(k)
        else
          b(0) = b(0) + ishft(a(i)*part(k), 28*min(-at, 2))
        end if
      end do
      call carry(b, n)
    end do
  end subroutine scale_digits

  pure function shiftr_down(i, by) result(quotient)  ! i/by rounded down
    integer, intent(in) :: i, by
    integer :: quotient
    quotient = i/by
    if (i < quotient*by) quotient = quotient - 1
  end function shiftr_down

  ! ------ Series

  pure subroutine exp_series(r, e, n)                ! r < 1
    integer, intent(in) :: n
    integer(int64), intent(in) :: r(0:n)
    integer(int64), intent(out) :: e(0:n)
    integer(int64) :: term(0:n), next(0:n)
    integer :: k
    term = 0
    term(0) = 1
    e = term
    k = 0
    do
      k = k + 1
      call multiply(term, r, next, n)
      call divide(next, k, n)
      if (is_zero(next, n)) exit
      e = e + next
      term = next
    end do
    call carry(e, n)
  end subroutine exp_series

  pure subroutine sin_cos_series(r, s, c, n)         ! r < 1
    integer, intent(in) :: n
    integer(int64), intent(in) :: r(0:n)
    integer(int64), intent(out) :: s(0:n), c(0:n)
    integer(int64) :: term(0:n), next(0:n), part(0:n, 0:3)
    integer :: k
    part = 0
    term = 0
    term(0) = 1
    part(:, 0) = term
    k = 0
    do
      k = k + 1
      call multiply(term, r, next, n)
      call divide(next, k, n)
      if (is_zero(next, n)) exit
      part(:, mod(k, 4)) = part(:, mod(k, 4)) + next
      term = next
    end do
    do k = 0, 3
      call carry(part(:, k), n)
    end do
    call subtract(part(:, 1), part(:, 3), s, n)
    call subtract(part(:, 0), part(:, 2), c, n)
  end subroutine sin_cos_series

  !> log(m) for 1 <= m < 2, from a value near it: with a = ln 2 - log(m) + 2**-40 it is ln 2 - a + log(1 + d), d = m exp(a)/2 - 1
  pure subroutine log_digits(m, near, l, n)
    integer, intent(in) :: n
    integer(int64), intent(in) :: m(0:n)
    real(real64), intent(in) :: near
    integer(int64), intent(out) :: l(0:n)
    integer(int64), dimension(0:n) :: a, e, d, power, term, plus, minus
    integer :: k
    k = 1
    call set_digits(0.6931471805599453_real64 - near + 2.0_real64**(-40), a, n)
    call exp_series(a, e, n)
    call multiply(m, e, d, n)
    call divide(d, 2, n)
    d(0) = d(0) - 1
    plus = ln2(0:n)
    minus = a
    power = d
    do while (.not. is_zero(power, n))
      term = power
      call divide(term, k, n)
      if (mod(k, 2) == 1) plus = plus + term
      if (mod(k, 2) == 0) minus = minus + term
      call multiply(power, d, term, n)
      power = term
      k = k + 1
    end do
    call carry(plus, n)
    call carry(minus, n)
    l = 0
    if (is_less(minus, plus, n)) call subtract(plus, minus, l, n)
  end subroutine log_digits

  ! ------ Between digits and reals

  !> x = mantissa 2**exponent, x > 0
  pure subroutine split(x, mantissa, exponent)
    real(real64), intent(in) :: x
    integer(int64), intent(out) :: mantissa
    integer, intent(out) :: exponent
    integer(int64) :: bits
    bits = transfer(x, bits)
    mantissa = iand(bits, 2_int64**52 - 1)
    exponent = int(ishft(bits, -52)) - 1075
    if (exponent > -1075) mantissa = mantissa + 2_int64**52
    if (exponent == -1075) exponent = -1074
  end subroutine split

  pure subroutine set_digits(x, a, n)                ! x >= 0
    integer, intent(in) :: n
    real(real64), intent(in) :: x
    integer(int64), intent(out) :: a(0:n)
    integer(int64) :: one(0:n), mantissa
    integer :: exponent
    one = 0
    one(0) = 1
    call split(x, mantissa, exponent)
    call scale_digits(one, mantissa, exponent, a, n)
  end subroutine set_digits

  !> The value a 2**exponent rounded to a format with this number of digits and this exponent of its smallest number
  pure subroutine round_digits(a, exponent, digits, lowest, x, is_sure, n)
    integer, intent(in) :: exponent, digits, lowest, n
    integer(int64), intent(in) :: a(0:n)
    real(real64), intent(out) :: x
    logical, intent(out) :: is_sure
    integer(int64) :: mantissa, bits
    integer :: top, last, i, next
    is_sure = .false.
    x = 0
    top = 34                                         ! 2**top is the first bit
    do while (bit_of(top) == 0)
      top = top - 1
      if (top < -28*(n - unsure)) return
    end do
    last = max(top + 1 - digits, lowest - exponent)
    mantissa = 0
    do i = top, last, -1
      mantissa = 2*mantissa + bit_of(i)
    end do
    next = bit_of(last - 1)
    do i = last - 2, -28*(n - unsure), -1            ! 0111... and 1000... do not decide
      if (bit_of(i) == next) is_sure = .true.
      if (is_sure) exit
    end do
    if (last > top + 1) then                         ! less than half of the smallest number
      is_sure = .true.
      next = 0
    end if
    mantissa = mantissa + next
    if (mantissa == 0) return
    ! mantissa 2**(last + exponent), as bits of real64
    i = last + exponent
    do while (mantissa < 2_int64**52 .and. i > -1074)
      mantissa = 2*mantissa
      i = i - 1
    end do
    if (mantissa == 2_int64**53) then
      mantissa = 2_int64**52
      i = i + 1
    end if
    if (i > 971) then
      bits = ishft(2047_int64, 52)
    else if (mantissa < 2_int64**52) then
      bits = mantissa
    else
      bits = ishft(int(i + 1074, int64), 52) + mantissa
    end if
    x = transfer(bits, x)

  contains

    pure function bit_of(i) result(bit)
      integer, intent(in) :: i
      integer :: bit, digit
      digit = 0
      if (i < 0) digit = (27 - i)/28
      bit = 0
      if (i > 62) return
      if (digit <= n) bit = int(iand(ishft(a(digit), -(i + 28*digit)), 1_int64))
    end function bit_of
  end subroutine round_digits

  ! ------ Functions. digits: 53 or 24 of the result

  pure function lowest_of(digits) result(exponent)   ! of the smallest number of the format
    integer, intent(in) :: digits
    integer :: exponent
    exponent = -1074
    if (digits == 24) exponent = -149
  end function lowest_of

  pure subroutine exp_of_digits(t, is_negative, digits, y, is_sure, n)          ! exp(t) or exp(-t), t < 1100
    integer, intent(in) :: digits, n
    integer(int64), intent(in) :: t(0:n)
    logical, intent(in) :: is_negative
    real(real64), intent(out) :: y
    logical, intent(out) :: is_sure
    integer(int64), dimension(0:n) :: r, e, multiple
    integer :: k
    k = int((t(0) + t(1)*2.0_real64**(-28))*1.4426950408889634_real64)
    if (is_negative) k = k + 1
    call scale_digits(ln2(0:n), int(k, int64), 0, multiple, n)
    if (.not. is_negative .and. is_less(t, multiple, n)) then
      k = k - 1
      call scale_digits(ln2(0:n), int(k, int64), 0, multiple, n)
    end if
    if (is_negative .and. is_less(multiple, t, n)) then
      k = k + 1
      call scale_digits(ln2(0:n), int(k, int64), 0, multiple, n)
    end if
    if (is_negative) call subtract(multiple, t, r, n)
    if (.not. is_negative) call subtract(t, multiple, r, n)
    call exp_series(r, e, n)
    if (is_negative) k = -k
    call round_digits(e, k, digits, lowest_of(digits), y, is_sure, n)
  end subroutine exp_of_digits

  pure function exact_exp(x, digits) result(y)       ! 2**-60 < |x| < 1100
    real(real64), intent(in) :: x
    integer, intent(in) :: digits
    real(real64) :: y
    integer(int64) :: t(0:long)
    logical :: is_sure
    call set_digits(abs(x), t(0:short), short)
    call exp_of_digits(t(0:short), x < 0, digits, y, is_sure, short)
    if (is_sure) return
    call set_digits(abs(x), t, long)
    call exp_of_digits(t, x < 0, digits, y, is_sure, long)
  end function exact_exp

  !> |log(x)|. near: a value that differs by less than 2**-44
  pure subroutine log_of(x, near, l, n)
    integer, intent(in) :: n
    real(real64), intent(in) :: x, near
    integer(int64), intent(out) :: l(0:n)
    integer(int64), dimension(0:n) :: m, part, one
    integer(int64) :: mantissa
    integer :: exponent
    call split(x, mantissa, exponent)
    do while (mantissa < 2_int64**52)
      mantissa = 2*mantissa
      exponent = exponent - 1
    end do
    one = 0
    one(0) = 1
    call scale_digits(one, mantissa, -52, m, n)
    exponent = exponent + 52
    call log_digits(m, near - exponent*0.6931471805599453_real64, part, n)
    call scale_digits(ln2(0:n), int(abs(exponent), int64), 0, m, n)
    if (exponent >= 0) then
      l = m + part
      call carry(l, n)
    else
      call subtract(m, part, l, n)
    end if
  end subroutine log_of

  pure function exact_log(x, near, digits) result(y) ! x > 0, x /= 1
    real(real64), intent(in) :: x, near
    integer, intent(in) :: digits
    real(real64) :: y
    integer(int64) :: l(0:long)
    logical :: is_sure
    call log_of(x, near, l(0:short), short)
    call round_digits(l(0:short), 0, digits, lowest_of(digits), y, is_sure, short)
    if (.not. is_sure) then
      call log_of(x, near, l, long)
      call round_digits(l, 0, digits, lowest_of(digits), y, is_sure, long)
    end if
    if (x < 1) y = -y
  end function exact_log

  !> quadrant and distance r <= pi/4 of |x| to the next multiple of pi/2, is_below: x is below this multiple
  pure subroutine reduce(x, quadrant, r, is_below, n)
    integer, intent(in) :: n
    real(real64), intent(in) :: x
    integer, intent(out) :: quadrant
    integer(int64), intent(out) :: r(0:n)
    logical, intent(out) :: is_below
    integer(int64) :: part(0:2), mantissa, low, high, product(0:n + 2), one(0:n), f(0:n)
    integer :: exponent, digits, shift, i, k, at
    call split(x, mantissa, exponent)
    digits = shiftr_down(exponent, 28)
    shift = exponent - 28*digits
    low = ishft(iand(mantissa, base - 1), shift)
    high = ishft(ishft(mantissa, -28), shift) + ishft(low, -28)
    part = [iand(low, base - 1), iand(high, base - 1), ishft(high, -28)]
    do i = 0, n + 2                                  ! multiples of 2**28 are whole turns
      product(i) = 0
      do k = 0, 2
        at = i + digits + k
        if (at >= 1 .and. at <= ubound(two_over_pi, 1)) product(i) = product(i) + two_over_pi(at)*part(k)
      end do
    end do
    call carry(product, n + 2)
    quadrant = int(iand(product(0), 3_int64))
    f = product(0:n)
    f(0) = 0
    is_below = f(1) >= base/2
    if (is_below) then
      quadrant = mod(quadrant + 1, 4)
      one = 0
      one(0) = 1
      call subtract(one, f, r, n)
      f = r
    end if
    call multiply(f, half_pi(0:n), r, n)
  end subroutine reduce

  !> x = quadrant pi/2 + high + low for finite x > 0, without the whole turns. abs(high + low) <= pi/4
  pure subroutine exact_angle(x, quadrant, high, low)
    real(real64), intent(in) :: x
    integer, intent(out) :: quadrant
    real(real64), intent(out) :: high, low
    integer(int64) :: r(0:long), first(0:long), rest(0:long)
    logical :: is_below, is_sure
    call reduce(x, quadrant, r, is_below, long)
    call round_digits(r, 0, 53, lowest_of(53), high, is_sure, long)
    call set_digits(high, first, long)
    if (is_less(r, first, long)) then
      call subtract(first, r, rest, long)
      call round_digits(rest, 0, 53, lowest_of(53), low, is_sure, long)
      low = -low
    else
      call subtract(r, first, rest, long)
      call round_digits(rest, 0, 53, lowest_of(53), low, is_sure, long)
    end if
    if (is_below) then
      high = -high
      low = -low
    end if
  end subroutine exact_angle

  !> sin(|x| + turn pi/2)
  pure subroutine sin_of(x, turn, digits, y, is_sure, n)
    real(real64), intent(in) :: x
    integer, intent(in) :: turn, digits, n
    real(real64), intent(out) :: y
    logical, intent(out) :: is_sure
    integer(int64), dimension(0:n) :: r, s, c
    integer :: quadrant
    logical :: is_below
    call reduce(abs(x), quadrant, r, is_below, n)
    call sin_cos_series(r, s, c, n)
    quadrant = mod(quadrant + turn, 4)
    if (mod(quadrant, 2) == 0) then
      call round_digits(s, 0, digits, lowest_of(digits), y, is_sure, n)
      if (is_below) y = -y
    else
      call round_digits(c, 0, digits, lowest_of(digits), y, is_sure, n)
    end if
    if (quadrant >= 2) y = -y
  end subroutine sin_of

  pure function exact_sin(x, digits) result(y)       ! |x| > 2**-27
    real(real64), intent(in) :: x
    integer, intent(in) :: digits
    real(real64) :: y
    logical :: is_sure
    call sin_of(x, 0, digits, y, is_sure, short)
    if (.not. is_sure) call sin_of(x, 0, digits, y, is_sure, long)
    if (x < 0) y = -y
  end function exact_sin

  pure function exact_cos(x, digits) result(y)       ! |x| > 2**-28
    real(real64), intent(in) :: x
    integer, intent(in) :: digits
    real(real64) :: y
    logical :: is_sure
    call sin_of(x, 1, digits, y, is_sure, short)
    if (.not. is_sure) call sin_of(x, 1, digits, y, is_sure, long)
  end function exact_cos

  !> x**y for x > 0, x /= 1, 2**-60 < |y log(x)| < 1100. near: log(x) with an error below 2**-44
  pure function exact_power(x, y, near, digits) result(z)
    real(real64), intent(in) :: x, y, near
    integer, intent(in) :: digits
    real(real64) :: z
    integer(int64) :: l(0:long), t(0:long), mantissa
    integer :: exponent
    logical :: is_sure
    call find_exact_power(x, y, digits, z, is_sure)
    if (is_sure) return
    call split(abs(y), mantissa, exponent)
    call log_of(x, near, l(0:short), short)
    call scale_digits(l(0:short), mantissa, exponent, t(0:short), short)
    call exp_of_digits(t(0:short), x < 1 .neqv. y < 0, digits, z, is_sure, short)
    if (is_sure) return
    call log_of(x, near, l, long)
    call scale_digits(l, mantissa, exponent, t, long)
    call exp_of_digits(t, x < 1 .neqv. y < 0, digits, z, is_sure, long)
  end function exact_power

  !> A power that is a number with few bits, which could be the middle of two numbers of the format. x = m 2**e and y = n 2**f with
  !> odd m and n. With f < 0, m and 2**e have to be squares |f| times. Then m**y has to have less than 63 bits
  pure subroutine find_exact_power(x, y, digits, z, is_exact)
    real(real64), intent(in) :: x, y
    integer, intent(in) :: digits
    real(real64), intent(out) :: z
    logical, intent(out) :: is_exact
    integer(int64) :: m, n, root, value
    integer :: e, f, i
    is_exact = .false.
    z = 0
    call split(x, m, e)
    call split(abs(y), n, f)
    e = e + trailz(m)
    m = ishft(m, -trailz(m))
    f = f + trailz(n)
    n = ishft(n, -trailz(n))
    do while (f < 0)
      if (mod(e, 2) /= 0) return
      root = nint(sqrt(real(m, real64)), int64)
      if (root*root /= m) return
      if (m == 1 .and. e == 0) return
      m = root
      e = e/2
      f = f + 1
    end do
    if (m > 1 .and. (y < 0 .or. f > 6)) return
    if (f > 11 .or. n > 2100) return
    n = ishft(n, f)
    if (n > 2100) return
    if (y < 0) n = -n
    value = 1
    if (m > 1) then
      do i = 1, int(n)
        if (value > 2_int64**62/m) return
        value = value*m
      end do
    end if
    call round_exact(value, e*int(n), digits, lowest_of(digits), z)
    is_exact = .true.
  end subroutine find_exact_power

  !> value 2**exponent rounded, the middle to the even one
  pure subroutine round_exact(value, exponent, digits, lowest, z)
    integer(int64), intent(in) :: value
    integer, intent(in) :: exponent, digits, lowest
    real(real64), intent(out) :: z
    integer(int64) :: m, rest, half
    integer :: drop, e
    drop = 64 - leadz(value) - digits
    drop = max(drop, lowest - exponent, 0)
    z = 0
    if (drop > 63) return
    m = ishft(value, -drop)
    if (drop > 0) then
      rest = value - ishft(m, drop)
      half = ishft(1_int64, drop - 1)
      if (rest > half .or. (rest == half .and. mod(m, 2_int64) == 1)) m = m + 1
    end if
    e = exponent + drop
    z = real(m, real64)                              ! has at most 53 bits
    do while (e > 0 .and. z <= huge(z))
      z = z*2.0_real64**min(e, 1000)
      e = e - min(e, 1000)
    end do
    do while (e < 0 .and. z > 0)                     ! exact, the bits that do not fit are gone
      z = z*2.0_real64**max(e, -1000)
      e = e - max(e, -1000)
    end do
  end subroutine round_exact
end module fortrt_many_digits
