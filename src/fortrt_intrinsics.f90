!> Intrinsic functions that are no single operation of the processor. The compiler finds them by their name and the type of the
!> first argument: _i8 integers with 64 bits, _t texts, _any arrays of any type.
module fortrt_intrinsics
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  private
  public :: leadz_i8, trailz_i8, popcnt_i8, poppar_i8, ishftc_i8, modulo_i8, &
            adjustl_t, adjustr_t, repeat_t, scan_t, verify_t, index_t

contains

  !> Zeros in front of the first 1 of 64 bits
  pure function leadz_i8(i) result(count)
    integer(int64), intent(in) :: i
    integer :: count, step
    integer(int64) :: rest
    count = 64
    if (i == 0) return
    count = 0
    rest = i
    step = 32
    do while (step > 0)
      if (ishft(rest, step - 64) == 0) then
        count = count + step
        rest = ishft(rest, step)
      end if
      step = step/2
    end do
  end function leadz_i8

  pure function trailz_i8(i) result(count)
    integer(int64), intent(in) :: i
    integer :: count
    count = 64
    if (i /= 0) count = 63 - leadz_i8(iand(i, -i))
  end function trailz_i8

  pure function popcnt_i8(i) result(count)
    integer(int64), intent(in) :: i
    integer :: count
    integer(int64) :: rest
    count = 0
    rest = i
    do while (rest /= 0)
      rest = iand(rest, rest - 1)
      count = count + 1
    end do
  end function popcnt_i8

  pure function poppar_i8(i) result(odd)
    integer(int64), intent(in) :: i
    integer :: odd
    odd = iand(popcnt_i8(i), 1)
  end function poppar_i8

  !> The lowest size bits turned to the left, the others stay
  pure function ishftc_i8(i, shift, size) result(turned)
    integer(int64), intent(in) :: i, shift, size
    integer(int64) :: turned, by, mask, part
    mask = -1
    if (size < 64) mask = ishft(1_int64, int(size)) - 1
    by = modulo(shift, size)
    part = iand(i, mask)
    turned = ior(iand(i, not(mask)), iand(ior(ishft(part, int(by)), ishft(part, int(by - size))), mask))
  end function ishftc_i8

  !> The remainder with the sign of p
  pure function modulo_i8(a, p) result(rest)
    integer(int64), intent(in) :: a, p
    integer(int64) :: rest
    rest = mod(a, p)
    if (rest /= 0 .and. ieor(rest, p) < 0) rest = rest + p
  end function modulo_i8

  pure function adjustl_t(string) result(text)
    character(len=*), intent(in) :: string
    character(len=len(string)) :: text
    integer :: first
    do first = 1, len(string)
      if (string(first:first) /= ' ') exit
    end do
    text = string(first:)
  end function adjustl_t

  pure function adjustr_t(string) result(text)
    character(len=*), intent(in) :: string
    character(len=len(string)) :: text
    integer :: last
    last = len_trim(string)
    text = ' '
    text(len(string) - last + 1:) = string(1:last)
  end function adjustr_t

  pure function repeat_t(string, ncopies) result(text)
    character(len=*), intent(in) :: string
    integer(int64), intent(in) :: ncopies
    character(len=len(string)*ncopies) :: text
    integer(int64) :: i, n
    n = len(string)
    do i = 0, ncopies - 1
      text(i*n + 1:(i + 1)*n) = string
    end do
  end function repeat_t

  pure function scan_t(string, set, back) result(place)
    character(len=*), intent(in) :: string, set
    logical, intent(in), optional :: back
    integer :: place
    place = find_letter(string, set, back, .true.)
  end function scan_t

  pure function verify_t(string, set, back) result(place)
    character(len=*), intent(in) :: string, set
    logical, intent(in), optional :: back
    integer :: place
    place = find_letter(string, set, back, .false.)
  end function verify_t

  pure function find_letter(string, set, back, is_member) result(place)
    character(len=*), intent(in) :: string, set
    logical, intent(in), optional :: back
    logical, intent(in) :: is_member
    integer :: place, i, k
    logical :: from_end, found
    from_end = .false.
    if (present(back)) from_end = back
    place = 0
    do i = 1, len(string)
      found = .false.
      do k = 1, len(set)
        if (string(i:i) == set(k:k)) found = .true.
      end do
      if (found .eqv. is_member) then
        place = i
        if (.not. from_end) return
      end if
    end do
  end function find_letter

  pure function index_t(string, substring, back) result(place)
    character(len=*), intent(in) :: string, substring
    logical, intent(in), optional :: back
    integer :: place, i, n
    logical :: from_end
    from_end = .false.
    if (present(back)) from_end = back
    place = 0
    n = len(substring)
    do i = 1, len(string) - n + 1
      if (string(i:i + n - 1) == substring) then
        place = i
        if (.not. from_end) return
      end if
    end do
  end function index_t

end module fortrt_intrinsics
