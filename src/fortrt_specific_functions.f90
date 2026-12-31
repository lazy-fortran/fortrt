! The specific names of intrinsic functions that can stand as an argument or target (16.8): call integrate(dsin, ...)
module fortrt_specific_functions
  use, intrinsic :: iso_fortran_env, only: real32, real64
  implicit none
  private
  public :: specific_abs, specific_acos, specific_aint, specific_alog, specific_alog10, specific_anint, specific_asin, &
            specific_atan, specific_cos, specific_cosh, specific_exp, specific_sin, specific_sinh, specific_sqrt, &
            specific_tan, specific_tanh, specific_dabs, specific_dacos, specific_dint, specific_dlog, specific_dlog10, &
            specific_dnint, specific_dasin, specific_datan, specific_dcos, specific_dcosh, specific_dexp, &
            specific_dsin, specific_dsinh, specific_dsqrt, specific_dtan, specific_dtanh, specific_aimag, &
            specific_cabs, specific_ccos, specific_cexp, specific_clog, specific_conjg, specific_csin, specific_csqrt, &
            specific_amod, specific_atan2, specific_dim, specific_sign, specific_dmod, specific_datan2, specific_ddim, &
            specific_dsign, specific_dprod, specific_iabs, specific_mod, specific_idim, specific_isign, specific_nint, &
            specific_idnint, specific_len, specific_index, specific_log, specific_log10, &
            specific_derf, specific_derfc
  public :: specific_acosh, specific_dacosh, specific_asinh, specific_dasinh, specific_atanh, specific_datanh, &
            specific_dimag, specific_dconjg, specific_zcos, specific_zexp, specific_zlog, specific_zsin, specific_zsqrt, &
            specific_cdcos, specific_cdexp, specific_cdlog, specific_cdsin, specific_cdsqrt, specific_zabs, specific_cdabs

contains

  ! These are no specific names, but other compilers take them as arguments: those of the default kind
  elemental function specific_log(x) result(y)
    real(real32), intent(in) :: x
    real(real32) :: y
    y = log(x)
  end function specific_log

  elemental function specific_log10(x) result(y)
    real(real32), intent(in) :: x
    real(real32) :: y
    y = log10(x)
  end function specific_log10

  elemental function specific_derf(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = erf(x)
  end function specific_derf

  elemental function specific_derfc(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = erfc(x)
  end function specific_derfc

  elemental function specific_abs(x) result(y)
    real(real32), intent(in) :: x
    real(real32) :: y
    y = abs(x)
  end function specific_abs

  elemental function specific_acos(x) result(y)
    real(real32), intent(in) :: x
    real(real32) :: y
    y = acos(x)
  end function specific_acos

  elemental function specific_aint(x) result(y)
    real(real32), intent(in) :: x
    real(real32) :: y
    y = aint(x)
  end function specific_aint

  elemental function specific_alog(x) result(y)
    real(real32), intent(in) :: x
    real(real32) :: y
    y = log(x)
  end function specific_alog

  elemental function specific_alog10(x) result(y)
    real(real32), intent(in) :: x
    real(real32) :: y
    y = log10(x)
  end function specific_alog10

  elemental function specific_anint(x) result(y)
    real(real32), intent(in) :: x
    real(real32) :: y
    y = anint(x)
  end function specific_anint

  elemental function specific_asin(x) result(y)
    real(real32), intent(in) :: x
    real(real32) :: y
    y = asin(x)
  end function specific_asin

  elemental function specific_atan(x) result(y)
    real(real32), intent(in) :: x
    real(real32) :: y
    y = atan(x)
  end function specific_atan

  elemental function specific_cos(x) result(y)
    real(real32), intent(in) :: x
    real(real32) :: y
    y = cos(x)
  end function specific_cos

  elemental function specific_cosh(x) result(y)
    real(real32), intent(in) :: x
    real(real32) :: y
    y = cosh(x)
  end function specific_cosh

  elemental function specific_exp(x) result(y)
    real(real32), intent(in) :: x
    real(real32) :: y
    y = exp(x)
  end function specific_exp

  elemental function specific_sin(x) result(y)
    real(real32), intent(in) :: x
    real(real32) :: y
    y = sin(x)
  end function specific_sin

  elemental function specific_sinh(x) result(y)
    real(real32), intent(in) :: x
    real(real32) :: y
    y = sinh(x)
  end function specific_sinh

  elemental function specific_sqrt(x) result(y)
    real(real32), intent(in) :: x
    real(real32) :: y
    y = sqrt(x)
  end function specific_sqrt

  elemental function specific_tan(x) result(y)
    real(real32), intent(in) :: x
    real(real32) :: y
    y = tan(x)
  end function specific_tan

  elemental function specific_tanh(x) result(y)
    real(real32), intent(in) :: x
    real(real32) :: y
    y = tanh(x)
  end function specific_tanh

  elemental function specific_dabs(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = abs(x)
  end function specific_dabs

  elemental function specific_dacos(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = acos(x)
  end function specific_dacos

  elemental function specific_dint(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = aint(x)
  end function specific_dint

  elemental function specific_dlog(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = log(x)
  end function specific_dlog

  elemental function specific_dlog10(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = log10(x)
  end function specific_dlog10

  elemental function specific_dnint(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = anint(x)
  end function specific_dnint

  elemental function specific_dasin(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = asin(x)
  end function specific_dasin

  elemental function specific_datan(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = atan(x)
  end function specific_datan

  elemental function specific_dcos(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = cos(x)
  end function specific_dcos

  elemental function specific_dcosh(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = cosh(x)
  end function specific_dcosh

  elemental function specific_dexp(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = exp(x)
  end function specific_dexp

  elemental function specific_dsin(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = sin(x)
  end function specific_dsin

  elemental function specific_dsinh(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = sinh(x)
  end function specific_dsinh

  elemental function specific_dsqrt(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = sqrt(x)
  end function specific_dsqrt

  elemental function specific_dtan(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = tan(x)
  end function specific_dtan

  elemental function specific_dtanh(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = tanh(x)
  end function specific_dtanh

  elemental function specific_aimag(x) result(y)
    complex(real32), intent(in) :: x
    real(real32) :: y
    y = aimag(x)
  end function specific_aimag

  elemental function specific_cabs(x) result(y)
    complex(real32), intent(in) :: x
    real(real32) :: y
    y = abs(x)
  end function specific_cabs

  elemental function specific_ccos(x) result(y)
    complex(real32), intent(in) :: x
    complex(real32) :: y
    y = cos(x)
  end function specific_ccos

  elemental function specific_cexp(x) result(y)
    complex(real32), intent(in) :: x
    complex(real32) :: y
    y = exp(x)
  end function specific_cexp

  elemental function specific_clog(x) result(y)
    complex(real32), intent(in) :: x
    complex(real32) :: y
    y = log(x)
  end function specific_clog

  elemental function specific_conjg(x) result(y)
    complex(real32), intent(in) :: x
    complex(real32) :: y
    y = conjg(x)
  end function specific_conjg

  elemental function specific_csin(x) result(y)
    complex(real32), intent(in) :: x
    complex(real32) :: y
    y = sin(x)
  end function specific_csin

  elemental function specific_csqrt(x) result(y)
    complex(real32), intent(in) :: x
    complex(real32) :: y
    y = sqrt(x)
  end function specific_csqrt

  elemental function specific_amod(a, b) result(y)
    real(real32), intent(in) :: a, b
    real(real32) :: y
    y = mod(a, b)
  end function specific_amod

  elemental function specific_atan2(a, b) result(y)
    real(real32), intent(in) :: a, b
    real(real32) :: y
    y = atan2(a, b)
  end function specific_atan2

  elemental function specific_dim(a, b) result(y)
    real(real32), intent(in) :: a, b
    real(real32) :: y
    y = dim(a, b)
  end function specific_dim

  elemental function specific_sign(a, b) result(y)
    real(real32), intent(in) :: a, b
    real(real32) :: y
    y = sign(a, b)
  end function specific_sign

  elemental function specific_dmod(a, b) result(y)
    real(real64), intent(in) :: a, b
    real(real64) :: y
    y = mod(a, b)
  end function specific_dmod

  elemental function specific_datan2(a, b) result(y)
    real(real64), intent(in) :: a, b
    real(real64) :: y
    y = atan2(a, b)
  end function specific_datan2

  elemental function specific_ddim(a, b) result(y)
    real(real64), intent(in) :: a, b
    real(real64) :: y
    y = dim(a, b)
  end function specific_ddim

  elemental function specific_dsign(a, b) result(y)
    real(real64), intent(in) :: a, b
    real(real64) :: y
    y = sign(a, b)
  end function specific_dsign

  elemental function specific_dprod(a, b) result(y)
    real(real32), intent(in) :: a, b
    real(real64) :: y
    y = real(a, real64)*real(b, real64)
  end function specific_dprod

  elemental function specific_iabs(x) result(y)
    integer, intent(in) :: x
    integer :: y
    y = abs(x)
  end function specific_iabs

  elemental function specific_mod(a, b) result(y)
    integer, intent(in) :: a, b
    integer :: y
    y = mod(a, b)
  end function specific_mod

  elemental function specific_idim(a, b) result(y)
    integer, intent(in) :: a, b
    integer :: y
    y = dim(a, b)
  end function specific_idim

  elemental function specific_isign(a, b) result(y)
    integer, intent(in) :: a, b
    integer :: y
    y = sign(a, b)
  end function specific_isign

  elemental function specific_nint(x) result(y)
    real(real32), intent(in) :: x
    integer :: y
    y = nint(x)
  end function specific_nint

  elemental function specific_idnint(x) result(y)
    real(real64), intent(in) :: x
    integer :: y
    y = nint(x)
  end function specific_idnint

  elemental function specific_len(x) result(y)
    character(len=*), intent(in) :: x
    integer :: y
    y = len(x)
  end function specific_len

  elemental function specific_index(a, b) result(y)
    character(len=*), intent(in) :: a, b
    integer :: y
    y = index(a, b)
  end function specific_index

  elemental function specific_acosh(x) result(y)
    real(real32), intent(in) :: x
    real(real32) :: y
    y = acosh(x)
  end function specific_acosh

  elemental function specific_dacosh(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = acosh(x)
  end function specific_dacosh

  elemental function specific_asinh(x) result(y)
    real(real32), intent(in) :: x
    real(real32) :: y
    y = asinh(x)
  end function specific_asinh

  elemental function specific_dasinh(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = asinh(x)
  end function specific_dasinh

  elemental function specific_atanh(x) result(y)
    real(real32), intent(in) :: x
    real(real32) :: y
    y = atanh(x)
  end function specific_atanh

  elemental function specific_datanh(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = atanh(x)
  end function specific_datanh

  elemental function specific_dimag(x) result(y)
    complex(real64), intent(in) :: x
    real(real64) :: y
    y = aimag(x)
  end function specific_dimag

  elemental function specific_dconjg(x) result(y)
    complex(real64), intent(in) :: x
    complex(real64) :: y
    y = conjg(x)
  end function specific_dconjg

  elemental function specific_zcos(x) result(y)
    complex(real64), intent(in) :: x
    complex(real64) :: y
    y = cos(x)
  end function specific_zcos

  elemental function specific_zexp(x) result(y)
    complex(real64), intent(in) :: x
    complex(real64) :: y
    y = exp(x)
  end function specific_zexp

  elemental function specific_zlog(x) result(y)
    complex(real64), intent(in) :: x
    complex(real64) :: y
    y = log(x)
  end function specific_zlog

  elemental function specific_zsin(x) result(y)
    complex(real64), intent(in) :: x
    complex(real64) :: y
    y = sin(x)
  end function specific_zsin

  elemental function specific_zsqrt(x) result(y)
    complex(real64), intent(in) :: x
    complex(real64) :: y
    y = sqrt(x)
  end function specific_zsqrt

  elemental function specific_cdcos(x) result(y)
    complex(real64), intent(in) :: x
    complex(real64) :: y
    y = cos(x)
  end function specific_cdcos

  elemental function specific_cdexp(x) result(y)
    complex(real64), intent(in) :: x
    complex(real64) :: y
    y = exp(x)
  end function specific_cdexp

  elemental function specific_cdlog(x) result(y)
    complex(real64), intent(in) :: x
    complex(real64) :: y
    y = log(x)
  end function specific_cdlog

  elemental function specific_cdsin(x) result(y)
    complex(real64), intent(in) :: x
    complex(real64) :: y
    y = sin(x)
  end function specific_cdsin

  elemental function specific_cdsqrt(x) result(y)
    complex(real64), intent(in) :: x
    complex(real64) :: y
    y = sqrt(x)
  end function specific_cdsqrt

  elemental function specific_zabs(x) result(y)
    complex(real64), intent(in) :: x
    real(real64) :: y
    y = abs(x)
  end function specific_zabs

  elemental function specific_cdabs(x) result(y)
    complex(real64), intent(in) :: x
    real(real64) :: y
    y = abs(x)
  end function specific_cdabs

end module fortrt_specific_functions
