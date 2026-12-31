!> The short exp, log, sin and cos against those of the compiler with 113 bits. The limits are in units in the last place.
program test_fast
  use, intrinsic :: iso_fortran_env, only: int64, real64
  use, intrinsic :: ieee_arithmetic, only: ieee_is_nan, ieee_value, ieee_positive_inf, ieee_quiet_nan
  use fortrt_fast, only: exp_r8, log_r8, sin_r8, cos_r8
  implicit none
  integer, parameter :: dp = real64, qp = 16, draws = 100000
  integer, parameter :: f_exp = 1, f_log = 2, f_sin = 3, f_cos = 4
  character(len=3), parameter :: names(4) = ['exp', 'log', 'sin', 'cos']
  real(dp), parameter :: limits(4) = [0.7_dp, 0.8_dp, 0.9_dp, 0.9_dp]
  integer :: wrong = 0

  call random_init(repeatable=.true., image_distinct=.true.)
  call check(f_exp, -708.0_dp, 708.0_dp)
  call check(f_exp, -0.4_dp, 0.4_dp)
  call check(f_log, 0.6_dp, 1.6_dp)
  call check(f_log, 0.99_dp, 1.01_dp)
  call check(f_log, 1.0e-300_dp, 1.0e300_dp)
  call check(f_sin, -0.8_dp, 0.8_dp)
  call check(f_sin, -1.0e6_dp, 1.0e6_dp)
  call check(f_sin, 3.1415_dp, 3.1416_dp)            ! near a zero
  call check(f_cos, -0.8_dp, 0.8_dp)
  call check(f_cos, -1.0e6_dp, 1.0e6_dp)
  call check(f_cos, 1.5707_dp, 1.5708_dp)
  call check_rare()
  if (wrong > 0) error stop 'fast functions: too far from those with 113 bits'
  print *, 'fast functions: ok'

contains

  subroutine check(f, from, to)
    integer, intent(in) :: f
    real(dp), intent(in) :: from, to
    real(dp) :: x, y, error, part
    real(qp) :: exact
    integer :: i, far
    far = 0
    do i = 1, draws
      call random_number(part)
      x = from + (to - from)*part
      select case (f)
      case (f_exp)
        y = exp_r8(x)
        exact = exp(real(x, qp))
      case (f_log)
        y = log_r8(x)
        exact = log(real(x, qp))
      case (f_sin)
        y = sin_r8(x)
        exact = sin(real(x, qp))
      case default
        y = cos_r8(x)
        exact = cos(real(x, qp))
      end select
      error = real(abs(y - exact)/spacing(real(exact, dp)), dp)
      if (error <= limits(f)) cycle                  ! also not if it is no number
      far = far + 1
      if (far == 1) print *, names(f), x, error
    end do
    wrong = wrong + far
  end subroutine check

  subroutine check_rare()                            ! arguments outside the range of the polynomials
    real(dp) :: infinity, none
    infinity = ieee_value(infinity, ieee_positive_inf)
    none = ieee_value(none, ieee_quiet_nan)
    call expect('exp(-800)', exp_r8(-800.0_dp) <= 0)
    call expect('exp(800)', exp_r8(800.0_dp) >= infinity)
    call expect('exp(-740)', abs(exp_r8(-740.0_dp) - exp(-740.0_qp)) <= tiny(1.0_dp)*epsilon(1.0_dp))
    call expect('exp(-infinity)', exp_r8(-infinity) <= 0)
    call expect('exp(nan)', ieee_is_nan(exp_r8(none)))
    call expect('log(0)', log_r8(0.0_dp) <= -infinity)
    call expect('log(infinity)', log_r8(infinity) >= infinity)
    call expect('log(-1)', ieee_is_nan(log_r8(-1.0_dp)))
    call expect('log(1)', abs(log_r8(1.0_dp)) <= 0)
    call expect('log(1e-310)', abs(log_r8(1.0e-310_dp) - log(real(1.0e-310_dp, qp))) <= spacing(700.0_dp))
    call expect('sin(infinity)', ieee_is_nan(sin_r8(infinity)))
    call expect('sin(-0)', transfer(sin_r8(-0.0_dp), 0_int64) == transfer(-0.0_dp, 0_int64))
    call expect('sin(1e22)', abs(sin_r8(1.0e22_dp) - sin(1.0e22_qp)) <= epsilon(1.0_dp))
    call expect('cos(1e22)', abs(cos_r8(1.0e22_dp) - cos(1.0e22_qp)) <= epsilon(1.0_dp))
    call expect('cos(0)', abs(cos_r8(0.0_dp) - 1) <= 0)
  end subroutine check_rare

  subroutine expect(what, is_right)
    character(len=*), intent(in) :: what
    logical, intent(in) :: is_right
    if (is_right) return
    wrong = wrong + 1
    print *, what
  end subroutine expect

end program test_fast
