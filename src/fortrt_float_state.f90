!> The state of the processor's real arithmetic for compilers other than ffc, in the form of MXCSR of x86-64. ffc has these
!> two procedures itself, so its build leaves this file out.
subroutine fortrt_get_float_state(state)
  use, intrinsic :: iso_fortran_env, only: int64
  use, intrinsic :: ieee_exceptions, only: ieee_all, ieee_get_flag, ieee_get_halting_mode, ieee_support_halting
  use, intrinsic :: ieee_arithmetic, only: ieee_round_type, ieee_get_rounding_mode, ieee_down, ieee_up, ieee_to_zero, operator(==)
  implicit none
  integer(int64), intent(inout) :: state
  integer, parameter :: flag_bit(5) = [3, 2, 0, 4, 5]            ! in the order of ieee_all
  logical :: is_raised(5), is_halting(5), is_asked
  type(ieee_round_type) :: way
  integer :: i
  call ieee_get_flag(ieee_all, is_raised)
  call ieee_get_halting_mode(ieee_all, is_halting)
  call ieee_get_rounding_mode(way)
  is_asked = btest(state, 16)                        ! if the processor never halts
  state = 256                                        ! small numbers without all digits do not halt
  if (is_asked .and. .not. ieee_support_halting(ieee_all(1))) state = ibset(state, 16)
  do i = 1, size(flag_bit)
    if (is_raised(i)) state = ibset(state, flag_bit(i))
    if (.not. is_halting(i)) state = ibset(state, flag_bit(i) + 7)
  end do
  if (way == ieee_down .or. way == ieee_to_zero) state = ibset(state, 13)
  if (way == ieee_up .or. way == ieee_to_zero) state = ibset(state, 14)
end subroutine fortrt_get_float_state

subroutine fortrt_set_float_state(state)
  use, intrinsic :: iso_fortran_env, only: int64
  use, intrinsic :: ieee_exceptions, only: ieee_all, ieee_set_flag, ieee_set_halting_mode
  use, intrinsic :: ieee_arithmetic, only: ieee_set_rounding_mode, ieee_nearest, ieee_down, ieee_up, ieee_to_zero
  implicit none
  integer(int64), intent(inout) :: state
  integer, parameter :: flag_bit(5) = [3, 2, 0, 4, 5]
  integer :: i
  call ieee_set_halting_mode(ieee_all, .false.)      ! a flag that is set does not halt
  do i = 1, size(flag_bit)
    call ieee_set_flag(ieee_all(i), btest(state, flag_bit(i)))
    call ieee_set_halting_mode(ieee_all(i), .not. btest(state, flag_bit(i) + 7))
  end do
  select case (int(ibits(state, 13, 2)))
  case (0)
    call ieee_set_rounding_mode(ieee_nearest)
  case (1)
    call ieee_set_rounding_mode(ieee_down)
  case (2)
    call ieee_set_rounding_mode(ieee_up)
  case default
    call ieee_set_rounding_mode(ieee_to_zero)
  end select
end subroutine fortrt_set_float_state
