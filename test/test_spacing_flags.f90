!> spacing raises no flag for a finite number, and gives no number for an infinite one
program test_spacing_flags
  use, intrinsic :: iso_fortran_env, only: real32, real64
  use, intrinsic :: ieee_exceptions, only: ieee_get_flag, ieee_set_flag, ieee_invalid, ieee_divide_by_zero, ieee_all
  use fortrt_model, only: spacing_r4, spacing_r8
  use fortrt_wide_functions, only: spacing_r10, spacing_r16
  implicit none
  integer, parameter :: r10 = selected_real_kind(18), r16 = 16
  real(real32), volatile :: a
  real(real64), volatile :: b
  real(r10), volatile :: c
  real(r16), volatile :: d
  logical :: is_invalid, is_divided
  a = 1.5
  b = 1.5
  c = 1.5
  d = 1.5
  call ieee_set_flag(ieee_all, .false.)
  if (abs(spacing_r4(a) - epsilon(a)) > 0) error stop 'spacing_r4'
  if (abs(spacing_r8(b) - epsilon(b)) > 0) error stop 'spacing_r8'
  if (precision(c) == 18 .and. abs(spacing_r10(c) - epsilon(c)) > 0) error stop 'spacing_r10'
  if (abs(spacing_r16(d) - epsilon(d)) > 0) error stop 'spacing_r16'
  call ieee_get_flag(ieee_invalid, is_invalid)
  call ieee_get_flag(ieee_divide_by_zero, is_divided)
  if (is_invalid .or. is_divided) error stop 'spacing: a flag for a finite number'
  b = huge(b)
  b = 2*b
  if (spacing_r8(b) <= huge(b)) error stop 'spacing_r8: a number for an infinite one'
  print '(a)', 'spacing: right and without flags for four kinds'
end program test_spacing_flags
