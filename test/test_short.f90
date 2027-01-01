!> The functions of fortrt_short against those of the compiler for real64. The limits are in units in the last place.
program test_short
  use, intrinsic :: iso_fortran_env, only: int32, int64, real32, real64
  use, intrinsic :: ieee_arithmetic, only: ieee_is_nan
  use fortrt_short
  implicit none
  integer, parameter :: sp = real32, dp = real64, functions = 14
  character(len=5), parameter :: names(functions) = ['tan  ', 'atan ', 'asin ', 'acos ', 'sinh ', 'cosh ', 'tanh ', 'log10', &
                                                     'asinh', 'acosh', 'atanh', 'atan2', 'hypot', 'erf  ']
  real(dp) :: largest(functions) = 0
  real(sp) :: worst(functions) = 0, x, y
  integer(int64) :: i, step
  integer :: f
  character(len=20) :: text
  step = 997                                         ! of all numbers. 1 takes minutes
  if (command_argument_count() > 0) then
    call get_command_argument(1, text)
    read (text, *) step
  end if
  do i = -2_int64**31, 2_int64**31 - 1, step
    x = transfer(int(i, int32), x)
    y = transfer(int(ieor(ishft(i, 7), i), int32), y)
    if (mod(i, 2_int64) == 0) y = x*(1.5_sp + sin(real(mod(i, 100000_int64), sp)))         ! as large as x
    call compare(1, tan_short_r4(x), tan(real(x, dp)))
    call compare(2, atan_short_r4(x), atan(real(x, dp)))
    call compare(3, asin_short_r4(x), asin(real(x, dp)))
    call compare(4, acos_short_r4(x), acos(real(x, dp)))
    call compare(5, sinh_short_r4(x), sinh(real(x, dp)))
    call compare(6, cosh_short_r4(x), cosh(real(x, dp)))
    call compare(7, tanh_short_r4(x), tanh(real(x, dp)))
    call compare(8, log10_short_r4(x), log10(real(x, dp)))
    call compare(9, asinh_short_r4(x), asinh(real(x, dp)))
    call compare(10, acosh_short_r4(x), acosh(real(x, dp)))
    call compare(11, atanh_short_r4(x), atanh(real(x, dp)))
    call compare(12, atan2_short_r4(x, y), atan2(real(x, dp), real(y, dp)))
    call compare(13, hypot_short_r4(x, y), hypot(real(x, dp), real(y, dp)))
    call compare(14, erf_short_r4(x), erf(real(x, dp)))
  end do
  do f = 1, functions
    if (largest(f) >= 1 .or. step /= 997) print '(a, f9.4, es16.8)', names(f), largest(f), worst(f)
  end do
  if (any(largest >= 1)) error stop 'functions of real32: too far from those of real64'
  print '(a)', 'functions of real32: ok'

contains

  subroutine compare(f, y, exact)
    integer, intent(in) :: f
    real(sp), intent(in) :: y
    real(dp), intent(in) :: exact
    real(sp) :: nearest
    real(dp) :: error
    nearest = real(exact, sp)
    error = 0
    if (ieee_is_nan(nearest)) then
      if (.not. ieee_is_nan(y)) error = 1000
    else if (abs(nearest) > huge(nearest)) then
      if (transfer(y, 0_int32) /= transfer(nearest, 0_int32)) error = 1001
    else if (ieee_is_nan(y) .or. abs(exact) <= 0 .and. transfer(y, 0_int32) /= transfer(nearest, 0_int32)) then
      error = 1002                                   ! a zero keeps its sign
    else
      error = abs(y - exact)/max(spacing(nearest), 2.0_sp**(-149))
    end if
    if (error <= largest(f)) return
    largest(f) = error
    worst(f) = x
  end subroutine compare
end program test_short
