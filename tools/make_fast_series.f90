!> The coefficients of fortrt_fast: polynomials through the values of a function at the nodes of Chebyshev, which are close to the best
!> ones. Prints them for the module, and the largest error on the way.
program make_fast_series
  use, intrinsic :: iso_fortran_env, only: real32, real64, real128, int64
  implicit none
  integer, parameter :: wp = real128, exponential = 1, sine = 2, cosine = 3, logarithm = 4, &
    hyperbolic_sine = 5, hyperbolic_cosine = 6, arc_tangent = 7, arc_sine = 8, binary_logarithm = 9, binary_power = 10, &
    area_tangent = 11
  real(wp), parameter :: ln2 = log(2.0_wp), pi = acos(-1.0_wp)
  call show('exp_series', exponential, -ln2/2, ln2/2, 10)
  call show('sin_series', sine, 0.0_wp, (pi/4)**2, 5)
  call show('cos_series', cosine, 0.0_wp, (pi/4)**2, 5)
  call show('log_series', logarithm, -0.00395_wp, 0.00395_wp, 4)
  call show('power_series', logarithm, -0.00393_wp, 0.00393_wp, 5)
  call show('sinh_series', hyperbolic_sine, 0.0_wp, (ln2/2)**2, 5)
  call show('cosh_series', hyperbolic_cosine, 0.0_wp, (ln2/2)**2, 6)
  call show('atan_series', arc_tangent, 0.0_wp, 2.0_wp**(-10), 3)
  call show('asin_series', arc_sine, 0.0_wp, 0.25_wp, 12)
  call show('log_128_series', binary_logarithm, -0.0058_wp, 0.0058_wp, 3)
  call show('power_128_series', binary_power, -0.5_wp, 0.5_wp, 1)
  call show_fitted('exp_r4_series', exponential, -ln2/2, ln2/2, 5, real64)
  call show_fitted('log_r4_series', area_tangent, 0.0_wp, 0.16_wp, 3, real64)
  call show_fitted('wave_r4_series', sine, 0.0_wp, (pi/2)**2, 4, real64)
  call show_fitted('short_exp_series', exponential, -ln2/2, ln2/2, 4, real32)
  call show_fitted('short_log_series', logarithm, -1/3.0_wp, 1/3.0_wp, 7, real32)
  call show_fitted('short_sin_series', sine, 0.0_wp, (pi/4)**2, 2, real32)
  call show_fitted('short_cos_series', cosine, 0.0_wp, (pi/4)**2, 2, real32)
  call show_parts('ln2', ln2, [21, 0, 0])
  call show_parts('half_pi', pi/2, [20, 20, 0])

contains

  subroutine show(name, which, first, last, degree)
    character(len=*), intent(in) :: name
    integer, intent(in) :: which, degree
    real(wp), intent(in) :: first, last
    real(wp) :: a(degree + 1, degree + 2), x, largest, error
    real(real64) :: c(0:degree)
    integer :: i, k, n
    n = degree + 1
    do i = 1, n
      x = (first + last)/2 + (last - first)/2*cos(pi*(2*i - 1)/(2*n))
      a(i, 1) = 1
      do k = 2, n
        a(i, k) = a(i, k - 1)*x
      end do
      a(i, n + 1) = series(which, x)
    end do
    call solve(a)
    c = real(a(:, n + 1), real64)
    largest = 0
    do i = 0, 2000
      x = first + (last - first)*i/2000
      error = 0
      do k = degree, 0, -1
        error = error*x + c(k)
      end do
      largest = max(largest, abs(error - series(which, x)))
    end do
    print '(a, es9.2)', '  ! '//name//' ', largest
    print '(4x, z16.16, 3x, es24.16)', (transfer(c(k), 0_int64), c(k), k=0, degree)
  end subroutine show

  ! For real32, each rounded before the next ones are chosen, which make up for it. The sum over many nodes of the squares of the
  ! error times x**2 is the smallest one, since the module multiplies the polynomial by at least this
  subroutine show_fitted(name, which, first, last, degree, kind)
    character(len=*), intent(in) :: name
    integer, intent(in) :: which, degree, kind
    real(wp), intent(in) :: first, last
    integer, parameter :: nodes = 200
    real(wp) :: a(0:degree, 0:degree + 1), c(0:degree), x(nodes), rest(nodes)
    integer :: i, k, known
    do i = 1, nodes
      x(i) = (first + last)/2 + (last - first)/2*cos(pi*(2*i - 1)/(2*nodes))
      rest(i) = series(which, x(i))
    end do
    do known = 0, degree
      do k = known, degree
        do i = known, degree
          a(k, i) = sum(x**(k + i + 4))
        end do
        a(k, degree + 1) = sum(rest*x**(k + 4))
      end do
      call solve(a(known:, known:))
      c(known) = real(a(known, degree + 1), real64)
      if (kind == real32) c(known) = real(a(known, degree + 1), real32)
      rest = rest - c(known)*x**known
    end do
    print '(a)', '  ! '//name
    if (kind == real32) print '(es20.9)', c
    if (kind == real64) print '(es26.16)', c
  end subroutine show_fitted

  function series(which, x) result(y)                ! what stays when the first terms are taken away
    integer, intent(in) :: which
    real(wp), intent(in) :: x
    real(wp) :: y, term
    integer :: k
    y = 0
    term = 1
    do k = 0, 150
      select case (which)
      case (exponential)                             ! (exp(x) - 1 - x)/x**2
        y = y + term/gamma(real(k + 3, wp))
        term = term*x
      case (sine)                                    ! (sin(r) - r)/r**3, x = r**2
        y = y - term/gamma(real(2*k + 4, wp))
        term = -term*x
      case (cosine)                                  ! (cos(r) - 1 + x/2)/x**2, x = r**2
        y = y + term/gamma(real(2*k + 5, wp))
        term = -term*x
      case (logarithm)                               ! (log(1 + x) - x + x**2/2)/x**3
        y = y + term/(k + 3)
        term = -term*x
      case (hyperbolic_sine)                         ! (sinh(r) - r)/r**3, x = r**2
        y = y + term/gamma(real(2*k + 4, wp))
        term = term*x
      case (hyperbolic_cosine)                       ! (cosh(r) - 1)/x, x = r**2
        y = y + term/gamma(real(2*k + 3, wp))
        term = term*x
      case (arc_tangent)                             ! (atan(r) - r)/r**3, x = r**2
        y = y - term/(2*k + 3)
        term = -term*x
      case (area_tangent)                            ! (2 artanh(s/2) - s)/s**3, x = s**2
        y = y + term/(8*k + 12)
        term = term*x/4
      case (arc_sine)                                ! (asin(r) - r)/r**3, x = r**2
        if (k == 0) term = 0.5_wp
        y = y + term/(2*k + 3)
        term = term*x*(2*k + 3)/(2*k + 4)
      case (binary_logarithm)                        ! 128 log2(1 + x)/x
        y = y + term*128/(ln2*(k + 1))
        term = -term*x
      case (binary_power)                            ! (2**(x/128) - 1)/x
        term = term*ln2/(128*(k + 1))
        y = y + term
        term = term*x
      end select
    end do
  end function series

  subroutine solve(a)                                ! by elimination with the largest pivot
    real(wp), intent(inout) :: a(:, :)
    real(wp) :: row(size(a, 2))
    integer :: i, k, p
    do k = 1, size(a, 1)
      p = k - 1 + maxloc(abs(a(k:, k)), 1)
      row = a(p, :)
      a(p, :) = a(k, :)
      a(k, :) = row/row(k)
      do i = 1, size(a, 1)
        if (i /= k) a(i, :) = a(i, :) - a(i, k)*a(k, :)
      end do
    end do
  end subroutine solve

  subroutine show_parts(name, value, zeros)          ! as a sum of three reals. They end with so many zeros
    character(len=*), intent(in) :: name
    real(wp), intent(in) :: value
    integer, intent(in) :: zeros(3)
    real(real64) :: part
    real(wp) :: rest
    integer :: i
    rest = value
    do i = 1, merge(3, 2, zeros(2) > 0)              ! 113 bits of the value are known
      part = real(rest, real64)
      part = transfer(iand(transfer(part, 0_int64), not(shiftl(1_int64, zeros(i)) - 1)), part)
      rest = rest - part
      print '(a, i0, 2x, z16.16, 3x, es24.16)', '  '//name//'_', i, transfer(part, 0_int64), part
    end do
  end subroutine show_parts

end program make_fast_series
