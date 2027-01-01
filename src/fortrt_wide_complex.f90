!> The intrinsic functions of complex numbers of kind 16, which serve kind 10 too. tools/make_wide.f90 writes the
!> functions behind the line of dashes from fortrt_complex.f90.
module fortrt_wide_complex
  use, intrinsic :: iso_fortran_env, only: int64
  use fortrt_wide_functions, only: exp_r16, log_r16, log_plus_1, sin_r16, cos_r16, atan2_r16, sinh_r16, cosh_r16, &
                                   hypot_r16, asinh_r16, asin_r16, acos_r16, acosh_r16, exponent_r16, scale_r16
  implicit none
  private
  public :: abs_c16, exp_c16, log_c16, sqrt_c16, sin_c16, cos_c16, tan_c16, sinh_c16, cosh_c16, tanh_c16, asin_c16, &
            acos_c16, atan_c16, asinh_c16, acosh_c16, atanh_c16, power_c16_i8, power_c16_c16, quotient_c16
  integer, parameter :: r16 = 16
  real(r16), parameter :: half_pi = 1.570796326794896619231321691639751442099_r16
  real(r16), parameter :: exp_limit = 11000, tanh_limit = 45         ! where other formulas hold
  real(r16), parameter :: large = 1.0e2400_r16, small = 1.0e-2400_r16                     ! their squares are normal numbers

contains

  pure elemental function log_of_size(x, y) result(r)            ! also near abs(z) = 1, where the logarithm is nearly 0
    real(r16), intent(in) :: x, y
    real(r16) :: r
    r = hypot_r16(x, y)
    if (r > 0.5_r16 .and. r < 2) then
      r = 0.5_r16*log_of_one_plus(-one_less_squares(max(abs(x), abs(y)), min(abs(x), abs(y))))
    else
      r = log_r16(r)
    end if
  end function log_of_size

  pure elemental function log_of_one_plus(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y
    y = log_plus_1(x)
  end function log_of_one_plus

  pure elemental subroutine find_sinh_cosh(x, s, c)
    real(r16), intent(in) :: x
    real(r16), intent(out) :: s, c
    s = sinh_r16(x)
    c = cosh_r16(x)
  end subroutine find_sinh_cosh

  pure elemental function one_less_squares(x, y) result(r)       ! 1 - x**2 - y**2
    real(r16), intent(in) :: x, y
    real(r16) :: r
    r = (1 - x)*(1 + x) - y*y
  end function one_less_squares

  pure elemental function power_c16_c16(z, p) result(w)
    complex(r16), intent(in) :: z, p
    complex(r16) :: w
    if (abs(real(z)) <= 0 .and. abs(aimag(z)) <= 0) then
      w = (0.0_r16, 0.0_r16)
      if (abs(real(p)) <= 0 .and. abs(aimag(p)) <= 0) w = (1.0_r16, 0.0_r16)
    else
      w = exp_c16(p*log_c16(z))
    end if
  end function power_c16_c16

  ! ------ From here on tools/make_wide.f90 writes the functions

  pure elemental function whole(x, y) result(z)
    real(r16), intent(in) :: x, y
    complex(r16) :: z
    z = cmplx(x, y, r16)
  end function whole

  pure elemental function abs_c16(z) result(r)
    complex(r16), intent(in) :: z
    real(r16) :: r
    r = hypot_r16(real(z), aimag(z))
  end function abs_c16

  pure elemental function exp_c16(z) result(w)
    complex(r16), intent(in) :: z
    complex(r16) :: w
    real(r16) :: r, half
    if (abs(aimag(z)) <= 0) then
      w = whole(exp_r16(real(z)), aimag(z))
    else if (real(z) > exp_limit) then
      half = exp_r16(real(z)/2)
      w = whole(half*cos_r16(aimag(z))*half, half*sin_r16(aimag(z))*half)
    else
      r = exp_r16(real(z))
      w = whole(r*cos_r16(aimag(z)), r*sin_r16(aimag(z)))
    end if
  end function exp_c16

  pure elemental function log_c16(z) result(w)
    complex(r16), intent(in) :: z
    complex(r16) :: w
    w = whole(log_of_size(real(z), aimag(z)), atan2_r16(aimag(z), real(z)))
  end function log_c16

  pure elemental function sqrt_c16(z) result(w)
    complex(r16), intent(in) :: z
    complex(r16) :: w
    real(r16) :: x, y, factor, back, r
    x = real(z)
    y = aimag(z)
    if (abs(x) <= 0 .and. abs(y) <= 0) then
      w = whole(0.0_r16, y)
      return
    end if
    factor = 1
    back = 1
    if (max(abs(x), abs(y)) > 0.25_r16*huge(x)) then
      factor = 2.0_r16**(-4)
      back = 4
    else if (max(abs(x), abs(y)) < tiny(x)*2.0_r16**120) then
      factor = 2.0_r16**100
      back = 2.0_r16**(-50)
    end if
    x = x*factor
    y = y*factor
    r = sqrt((abs(x) + hypot_r16(x, y))*0.5_r16)
    if (x >= 0) then
      w = whole(r*back, y/(2*r)*back)
    else
      w = whole(abs(y)/(2*r)*back, sign(r, y)*back)
    end if
  end function sqrt_c16

  pure elemental function sin_c16(z) result(w)
    complex(r16), intent(in) :: z
    complex(r16) :: w
    w = whole(sin_r16(real(z))*cosh_r16(aimag(z)), cos_r16(real(z))*sinh_r16(aimag(z)))
  end function sin_c16

  pure elemental function cos_c16(z) result(w)
    complex(r16), intent(in) :: z
    complex(r16) :: w
    w = whole(cos_r16(real(z))*cosh_r16(aimag(z)), -sin_r16(real(z))*sinh_r16(aimag(z)))
  end function cos_c16

  pure elemental function sinh_c16(z) result(w)
    complex(r16), intent(in) :: z
    complex(r16) :: w
    w = whole(sinh_r16(real(z))*cos_r16(aimag(z)), cosh_r16(real(z))*sin_r16(aimag(z)))
  end function sinh_c16

  pure elemental function cosh_c16(z) result(w)
    complex(r16), intent(in) :: z
    complex(r16) :: w
    w = whole(cosh_r16(real(z))*cos_r16(aimag(z)), sinh_r16(real(z))*sin_r16(aimag(z)))
  end function cosh_c16

  pure elemental function tanh_c16(z) result(w)
    complex(r16), intent(in) :: z
    complex(r16) :: w
    real(r16) :: t, s, c, below
    if (abs(real(z)) > tanh_limit) then
      s = exp_r16(-abs(real(z)))
      w = whole(sign(1.0_r16, real(z)), 4*sin_r16(aimag(z))*cos_r16(aimag(z))*s*s)
      return
    end if
    call find_sinh_cosh(real(z), s, c)
    t = cos_r16(aimag(z))
    below = s*s + t*t
    w = whole(s*c/below, sin_r16(aimag(z))*t/below)
  end function tanh_c16

  pure elemental function tan_c16(z) result(w)        ! -i tanh(i z)
    complex(r16), intent(in) :: z
    complex(r16) :: w
    w = tanh_c16(whole(-aimag(z), real(z)))
    w = whole(aimag(w), -real(w))
  end function tan_c16

  pure elemental function asinh_c16(z) result(w)      ! -i asin(i z)
    complex(r16), intent(in) :: z
    complex(r16) :: w
    w = asin_c16(whole(-aimag(z), real(z)))
    w = whole(aimag(w), -real(w))
  end function asinh_c16

  pure elemental function asin_c16(z) result(w)
    complex(r16), intent(in) :: z
    complex(r16) :: w, a, b
    if (abs(aimag(z)) <= 0 .and. abs(real(z)) <= 1) then
      w = whole(asin_r16(real(z)), aimag(z))
      return
    end if
    a = sqrt_c16(whole(1 - real(z), -aimag(z)))
    b = sqrt_c16(whole(1 + real(z), aimag(z)))
    w = whole(atan2_r16(real(z), real(a)*real(b) - aimag(a)*aimag(b)), asinh_r16(real(b)*(-aimag(a)) + aimag(b)*real(a)))
    w = whole(real(w), sign(aimag(w), aimag(z)))
  end function asin_c16

  pure elemental function acos_c16(z) result(w)
    complex(r16), intent(in) :: z
    complex(r16) :: w, a, b
    if (abs(aimag(z)) <= 0 .and. abs(real(z)) <= 1) then
      w = whole(acos_r16(real(z)), -aimag(z))
      return
    end if
    a = sqrt_c16(whole(1 - real(z), -aimag(z)))
    b = sqrt_c16(whole(1 + real(z), aimag(z)))
    w = whole(2*atan2_r16(real(a), real(b)), asinh_r16(real(b)*aimag(a) - aimag(b)*real(a)))
  end function acos_c16

  pure elemental function acosh_c16(z) result(w)
    complex(r16), intent(in) :: z
    complex(r16) :: w, a, b
    if (abs(aimag(z)) <= 0 .and. real(z) >= 1) then
      w = whole(acosh_r16(real(z)), aimag(z))
      return
    end if
    a = sqrt_c16(whole(real(z) - 1, aimag(z)))
    b = sqrt_c16(whole(real(z) + 1, aimag(z)))
    w = whole(asinh_r16(real(a)*real(b) + aimag(a)*aimag(b)), 2*atan2_r16(aimag(a), real(b)))
  end function acosh_c16

  pure elemental function atanh_c16(z) result(w)
    complex(r16), intent(in) :: z
    complex(r16) :: w
    real(r16) :: x, y, above, below
    x = abs(real(z))
    y = aimag(z)
    if (x > large .or. abs(y) > large) then
      w = whole(0.0_r16, sign(half_pi, y))
    else
      above = 4*x
      below = (1 - x)**2 + y*y
      w = whole(0.25_r16*log_of_one_plus(above/below), 0.5_r16*atan2_r16(2*y, one_less_squares(x, y)))
    end if
    w = whole(sign(real(w), real(z)), aimag(w))
  end function atanh_c16

  pure elemental function atan_c16(y) result(w)       ! -i atanh(i z)
    complex(r16), intent(in) :: y
    complex(r16) :: w
    w = atanh_c16(whole(-aimag(y), real(y)))
    w = whole(aimag(w), -real(w))
  end function atan_c16

  pure elemental function quotient_c16(a, b) result(w)
    complex(r16), intent(in) :: a, b
    complex(r16) :: w
    integer(int64) :: up, down
    real(r16) :: largest, x, y
    largest = max(abs(real(b)), abs(aimag(b)))
    if (largest > small .and. largest < large .and. &
        max(abs(real(a)), abs(aimag(a))) < large .and. max(abs(real(a)), abs(aimag(a))) > small) then
      w = plain_quotient(a, b)
    else if (largest <= 0 .or. .not. largest <= huge(largest)) then
      w = whole(real(a)/largest, aimag(a)/largest)   ! infinite, 0 or not a number
      if (largest <= 0) w = whole(largest/largest, largest/largest)          ! by 0: not a number, as with gfortran
    else
      down = -exponent_r16(largest)
      up = 0
      if (max(abs(real(a)), abs(aimag(a))) <= huge(largest)) up = -exponent_r16(max(abs(real(a)), abs(aimag(a))))
      w = plain_quotient(whole(scale_r16(real(a), up), scale_r16(aimag(a), up)), &
                         whole(scale_r16(real(b), down), scale_r16(aimag(b), down)))
      x = scale_r16(real(w), down - up)
      y = scale_r16(aimag(w), down - up)
      w = whole(x, y)
    end if
  end function quotient_c16

  pure elemental function plain_quotient(a, b) result(w)         ! as gfortran: through the ratio of the parts of b
    complex(r16), intent(in) :: a, b
    complex(r16) :: w
    real(r16) :: ratio, divisor
    if (abs(real(b)) < abs(aimag(b))) then
      ratio = real(b)/aimag(b)
      divisor = real(b)*ratio + aimag(b)
      w = whole((real(a)*ratio + aimag(a))/divisor, (aimag(a)*ratio - real(a))/divisor)
    else
      ratio = aimag(b)/real(b)
      divisor = aimag(b)*ratio + real(b)
      w = whole((aimag(a)*ratio + real(a))/divisor, (aimag(a) - real(a)*ratio)/divisor)
    end if
  end function plain_quotient

  pure elemental function power_c16_i8(z, n) result(w)
    complex(r16), intent(in) :: z
    integer(int64), intent(in) :: n
    complex(r16) :: w, square
    integer(int64) :: rest
    w = (1.0_r16, 0.0_r16)
    square = z
    if (n < 0) square = quotient_c16((1.0_r16, 0.0_r16), z)
    rest = abs(n)
    do while (rest > 0)
      if (btest(rest, 0)) w = w*square
      rest = shiftr(rest, 1)
      if (rest > 0) square = square*square
    end do
  end function power_c16_i8

end module fortrt_wide_complex
