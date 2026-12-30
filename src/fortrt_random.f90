!> Random numbers: xoshiro256** (D. Blackman, S. Vigna, ACM Transactions on Mathematical Software 47, 36, 2021). The seed has
!> eight default integers. Without one, the numbers of each run are others.
module fortrt_random
  use, intrinsic :: iso_fortran_env, only: int32, int64, real32, real64
  use, intrinsic :: iso_c_binding, only: c_loc
  use fortrt_boxes, only: fortrt_box, stride, reach, copy_bytes
  use fortrt_stop, only: fail
  use fortrt_clock, only: nanoseconds, real_time
  implicit none
  private
  public :: random_number_r4, random_number_r8, random_number_i8, random_number_u8, random_number_u4, random_number_u2, &
               random_number_u1, random_number_r10, random_number_r16, &
             random_seed_any, random_init_any

  integer, parameter :: r10 = selected_real_kind(18), r16 = selected_real_kind(33)
  integer(int64) :: state(4) = 0
  logical :: is_seeded = .false.
  integer(int64) :: seeds = 0                        ! from the clock

  ! Seeds are used with the keys of libgfortran, last word first, so that a program gets the numbers it gets from gfortran.
  integer(int64), parameter :: keys(4) = [int(z'bd0c5b6e50c2df49', int64), int(z'd46061cd46e1df38', int64), &
    int(z'bb4f4d4ed6103544', int64), int(z'114a583d0756ad39', int64)]

contains

  subroutine draw(bits)
    integer(int64), intent(out) :: bits
    integer(int64) :: t
    if (.not. is_seeded) call seed_by_time()
    bits = turned(state(2)*5, 7)*9
    t = shiftl(state(2), 17)
    state(3) = ieor(state(3), state(1))
    state(4) = ieor(state(4), state(2))
    state(2) = ieor(state(2), state(3))
    state(1) = ieor(state(1), state(4))
    state(3) = ieor(state(3), t)
    state(4) = turned(state(4), 45)
  end subroutine draw

  pure function turned(x, k) result(y)
    integer(int64), intent(in) :: x
    integer, intent(in) :: k
    integer(int64) :: y
    y = ior(shiftl(x, k), shiftr(x, 64 - k))
  end function turned

  subroutine fill_state(start)                       ! splitmix64
    integer(int64), intent(in) :: start
    integer(int64) :: sum, z
    integer :: i
    sum = start
    do i = 1, 4
      sum = sum - 7046029254386353131_int64
      z = sum
      z = ieor(z, shiftr(z, 30))*(-4658895280553007687_int64)
      z = ieor(z, shiftr(z, 27))*(-7723592293110705685_int64)
      state(i) = ieor(z, shiftr(z, 31))
    end do
    is_seeded = .true.
  end subroutine fill_state

  subroutine seed_by_time()
    seeds = seeds + 1                                ! the clock of macOS goes on only once in a microsecond
    call fill_state(ieor(ieor(nanoseconds(real_time), shiftl(nanoseconds(1), 20)), shiftl(seeds, 48)))
  end subroutine seed_by_time

  subroutine random_number_r8(harvest)
    real(real64), intent(out) :: harvest
    integer(int64) :: bits
    call draw(bits)
    harvest = shiftr(bits, 11)*2.0_real64**(-53)
  end subroutine random_number_r8

  subroutine random_number_r4(harvest)
    real(real32), intent(out) :: harvest
    integer(int64) :: bits
    call draw(bits)
    harvest = real(shiftr(bits, 40), real32)*2.0_real32**(-24)
  end subroutine random_number_r4

  subroutine random_number_i8(harvest)
    integer(int64), intent(out) :: harvest
    call draw(harvest)
  end subroutine random_number_i8

  subroutine random_number_u8(harvest)               ! for the smaller kinds the first bits of the same number
    integer(int64), intent(out) :: harvest
    call draw(harvest)
  end subroutine random_number_u8

  subroutine random_number_u4(harvest)
    integer(int64), intent(out) :: harvest
    call draw(harvest)
    harvest = ishft(harvest, -32)
  end subroutine random_number_u4

  subroutine random_number_u2(harvest)
    integer(int64), intent(out) :: harvest
    call draw(harvest)
    harvest = ishft(harvest, -48)
  end subroutine random_number_u2

  subroutine random_number_u1(harvest)
    integer(int64), intent(out) :: harvest
    call draw(harvest)
    harvest = ishft(harvest, -56)
  end subroutine random_number_u1

  subroutine random_number_r16(x)
    real(r16), intent(out) :: x
    integer(int64) :: high, low
    call random_number_u8(high)
    call random_number_u8(low)
    x = (without_sign(high) + without_sign(shiftl(shiftr(low, 15), 15))*2.0_r16**(-64))*2.0_r16**(-64)       ! 113 bits
  end subroutine random_number_r16

  subroutine random_number_r10(x)
    real(r10), intent(out) :: x
    integer(int64) :: bits
    call random_number_u8(bits)
    x = real(without_sign(bits)*2.0_r16**(-64), r10)
  end subroutine random_number_r10

  pure function without_sign(bits) result(x)
    integer(int64), intent(in) :: bits
    real(r16) :: x
    x = bits
    if (bits < 0) x = x + 2.0_r16**64
  end function without_sign

  subroutine random_seed_any(size, put, get)
    integer(int64), intent(out), optional :: size
    type(fortrt_box), intent(in), optional :: put, get
    integer(int32), target :: word
    integer(int64) :: words(8)
    integer :: i
    if (count([present(size), present(put), present(get)]) > 1) &
      call fail('RANDOM_SEED should have at most one argument present.')
    if (present(size)) size = 8
    if (present(put)) then
      words = 0
      do i = 1, int(min(reach(put), 8_int64))
        call copy_bytes(transfer(c_loc(word), 0_int64), put%address + (i - 1)*put%dimension(stride, 1), 4_int64)
        words(9 - i) = iand(int(word, int64), 4294967295_int64)
      end do
      do i = 1, 4
        state(i) = ieor(ior(words(2*i - 1), shiftl(words(2*i), 32)), keys(i))
      end do
      is_seeded = .true.
      if (all(state == 0)) call fill_state(0_int64)
    else if (present(get)) then
      if (.not. is_seeded) call seed_by_time()
      do i = 1, int(min(reach(get), 8_int64))
        words(1) = ieor(state((10 - i)/2), keys((10 - i)/2))
        if (iand(i, 1) == 1) words(1) = shiftr(words(1), 32)
        word = transfer(words(1), word)
        call copy_bytes(get%address + (i - 1)*get%dimension(stride, 1), transfer(c_loc(word), 0_int64), 4_int64)
      end do
    else if (.not. present(size)) then
      call seed_by_time()
    end if
  end subroutine random_seed_any

  subroutine random_init_any(repeatable, image_distinct)
    logical, intent(in) :: repeatable, image_distinct
    if (repeatable) call fill_state(merge(1_int64, 0_int64, image_distinct))
    if (.not. repeatable) call seed_by_time()
  end subroutine random_init_any

end module fortrt_random
