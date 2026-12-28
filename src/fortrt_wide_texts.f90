!> Operations on texts of kind 4. A character has 4 bytes, the first one is the lowest. The arguments are the bytes
!> of the texts, so their lengths are multiples of 4. Places count characters, as in the language.
module fortrt_wide_texts
  use fortrt_stop, only: fail
  implicit none
  private
  public :: assign_wide, compare_wide, trimmed_wide, widen, narrow, code_at, put_code, encode, decode, &
            adjustl_w, adjustr_w, scan_w, verify_w, index_w, split_w

contains

  pure function code_at(text, i) result(code)        !! of character i
    character(len=*), intent(in) :: text
    integer, intent(in) :: i
    integer :: code, at
    at = 4*i
    code = ior(ior(ichar(text(at - 3:at - 3)), ishft(ichar(text(at - 2:at - 2)), 8)), &
               ior(ishft(ichar(text(at - 1:at - 1)), 16), ishft(ichar(text(at:at)), 24)))
  end function code_at

  pure subroutine put_code(text, i, code)
    character(len=*), intent(inout) :: text
    integer, intent(in) :: i, code
    integer :: k, at
    at = 4*i - 4
    do k = 1, 4
      text(at + k:at + k) = char(iand(ishft(code, 8 - 8*k), 255))
    end do
  end subroutine put_code

  !> target = source: cut, or filled with spaces. forward = 0 if source and target
  !> overlap and the target stands behind the source.
  subroutine assign_wide(target, source, forward)
    character(len=*), intent(inout) :: target
    character(len=*), intent(in) :: source
    integer, intent(in) :: forward
    integer :: i, count
    count = min(len(target), len(source))
    if (forward /= 0) then
      do i = 1, count
        target(i:i) = source(i:i)
      end do
    else
      do i = count, 1, -1
        target(i:i) = source(i:i)
      end do
    end if
    do i = count/4 + 1, len(target)/4
      call put_code(target, i, 32)
    end do
  end subroutine assign_wide

  !> -1, 0, 1: a stands in front of b, is equal, stands behind it. The shorter one counts
  !> as filled with spaces.
  function compare_wide(a, b) result(order)
    character(len=*), intent(in) :: a, b
    integer :: order, i, x, y
    order = 0
    do i = 1, max(len(a), len(b))/4
      x = 32
      y = 32
      if (4*i <= len(a)) x = code_at(a, i)
      if (4*i <= len(b)) y = code_at(b, i)
      if (x /= y) then
        order = 1
        if (x < y) order = -1
        return
      end if
    end do
  end function compare_wide

  pure function trimmed_wide(text) result(length)    !! bytes without the spaces at the end
    character(len=*), intent(in) :: text
    integer :: length
    do length = len(text), 4, -4
      if (code_at(text, length/4) /= 32) return
    end do
    length = 0
  end function trimmed_wide

  !> A text of kind 1 as one of kind 4
  subroutine widen(target, source)
    character(len=*), intent(inout) :: target
    character(len=*), intent(in) :: source
    integer :: i
    do i = 1, len(source)
      call put_code(target, i, ichar(source(i:i)))
    end do
  end subroutine widen

  !> A text of kind 4 as one of kind 1. A character that is missing there becomes a question mark
  subroutine narrow(target, source)
    character(len=*), intent(inout) :: target
    character(len=*), intent(in) :: source
    integer :: i, code
    do i = 1, len(target)
      code = code_at(source, i)
      if (code < 0 .or. code > 255) code = 63
      target(i:i) = char(code)
    end do
  end subroutine narrow

  !> One character as UTF-8: its bytes and their number
  pure subroutine encode(code, bytes, count)
    integer, intent(in) :: code
    character(len=4), intent(out) :: bytes
    integer, intent(out) :: count
    integer :: k, rest
    bytes = ' '
    count = 1
    if (code >= 128) count = 2
    if (code >= 2048) count = 3
    if (code >= 65536) count = 4
    if (count == 1) then
      bytes(1:1) = char(iand(code, 127))
      return
    end if
    rest = code
    do k = count, 2, -1
      bytes(k:k) = char(ior(128, iand(rest, 63)))
      rest = ishft(rest, -6)
    end do
    bytes(1:1) = char(iand(ior(ishft(240, 4 - count), rest), 255))
  end subroutine encode

  !> The character that begins at a place of a text in UTF-8. count: its bytes, 0 if there is none
  pure subroutine decode(text, first, code, count)
    character(len=*), intent(in) :: text
    integer, intent(in) :: first
    integer, intent(out) :: code, count
    integer :: k, byte
    count = 0
    code = ichar(text(first:first))
    if (code >= 128 .and. code < 192 .or. code >= 248) return
    count = 1
    if (code < 128) return
    if (code >= 192) count = 2
    if (code >= 224) count = 3
    if (code >= 240) count = 4
    if (first + count - 1 > len(text)) then
      count = 0
      return
    end if
    code = iand(code, ishft(127, -count))
    do k = 1, count - 1
      byte = ichar(text(first + k:first + k))
      if (iand(byte, 192) /= 128) then
        count = 0
        return
      end if
      code = ior(ishft(code, 6), iand(byte, 63))
    end do
  end subroutine decode

  pure function adjustl_w(string) result(text)
    character(len=*), intent(in) :: string
    character(len=len(string)) :: text
    integer :: i, first, count
    count = len(string)/4
    do first = 1, count
      if (code_at(string, first) /= 32) exit
    end do
    text(1:len(string) - 4*(first - 1)) = string(4*first - 3:)
    do i = count - first + 2, count
      call put_code(text, i, 32)
    end do
  end function adjustl_w

  pure function adjustr_w(string) result(text)
    character(len=*), intent(in) :: string
    character(len=len(string)) :: text
    integer :: i, last
    last = trimmed_wide(string)
    do i = 1, (len(string) - last)/4
      call put_code(text, i, 32)
    end do
    text(len(string) - last + 1:) = string(1:last)
  end function adjustr_w

  pure function scan_w(string, set, back) result(place)
    character(len=*), intent(in) :: string, set
    logical, intent(in), optional :: back
    integer :: place
    place = find_code(string, set, back, .true.)
  end function scan_w

  pure function verify_w(string, set, back) result(place)
    character(len=*), intent(in) :: string, set
    logical, intent(in), optional :: back
    integer :: place
    place = find_code(string, set, back, .false.)
  end function verify_w

  pure function find_code(string, set, back, is_member) result(place)
    character(len=*), intent(in) :: string, set
    logical, intent(in), optional :: back
    logical, intent(in) :: is_member
    integer :: place, i, k
    logical :: from_end, found
    from_end = .false.
    if (present(back)) from_end = back
    place = 0
    do i = 1, len(string)/4
      found = .false.
      do k = 1, len(set)/4
        if (code_at(string, i) == code_at(set, k)) found = .true.
      end do
      if (found .eqv. is_member) then
        place = i
        if (.not. from_end) return
      end if
    end do
  end function find_code

  !> pos goes to the next character of set behind it, or in front of it
  subroutine split_w(string, set, pos, back)
    character(len=*), intent(in) :: string, set
    integer, intent(inout) :: pos
    logical, intent(in), optional :: back
    integer :: step
    step = 1
    if (present(back)) step = merge(-1, 1, back)
    if (pos + step < merge(1, 0, step > 0) .or. pos + step > len(string)/4 + 1) call fail('the position is outside of the text')
    do
      pos = pos + step
      if (pos < 1 .or. pos > len(string)/4) exit
      if (find_code(string(4*pos - 3:4*pos), set, .false., .true.) > 0) exit
    end do
    pos = min(max(pos, 0), len(string)/4 + 1)
  end subroutine split_w

  pure function index_w(string, substring, back) result(place)
    character(len=*), intent(in) :: string, substring
    logical, intent(in), optional :: back
    integer :: place, at
    logical :: from_end
    from_end = .false.
    if (present(back)) from_end = back
    place = 0
    do at = 0, len(string) - len(substring), 4
      if (string(at + 1:at + len(substring)) == substring) then
        place = at/4 + 1
        if (.not. from_end) return
      end if
    end do
  end function index_w

end module fortrt_wide_texts
