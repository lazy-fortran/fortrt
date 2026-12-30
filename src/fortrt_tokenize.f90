!> tokenize: the tokens of a text or their first and last positions
module fortrt_tokenize
  use, intrinsic :: iso_fortran_env, only: int64
  use, intrinsic :: iso_c_binding, only: c_loc
  use fortrt_boxes, only: fortrt_box, address_of, copy_bytes, count_elements, fortrt_give_memory, make
  use fortrt_wide_texts, only: scan_w
  implicit none
  private
  public :: tokenize_t, tokenize_w, tokenize_any

contains

  subroutine tokenize_t(string, set, tokens, separator)
    character(len=*), intent(in) :: string, set
    type(fortrt_box), intent(inout) :: tokens
    type(fortrt_box), intent(inout), optional :: separator
    call cut(string, set, 1, tokens, separator)
  end subroutine tokenize_t

  subroutine tokenize_w(string, set, tokens, separator)
    character(len=*), intent(in) :: string, set
    type(fortrt_box), intent(inout) :: tokens
    type(fortrt_box), intent(inout), optional :: separator
    call cut(string, set, 4, tokens, separator)
  end subroutine tokenize_w

  !> The positions, in integers of any two kinds
  subroutine tokenize_any(string, set, first, last)
    character(len=*), intent(in) :: string, set
    type(fortrt_box), intent(inout) :: first, last
    integer(int64) :: at, behind, count, i
    count = count_tokens(string, set, 1)
    call renew(first, first%length, count)
    call renew(last, last%length, count)
    at = 1
    do i = 1, count
      behind = end_of(string, set, 1, at)
      call put(first, i, at)
      call put(last, i, behind - 1)
      at = behind + 1
    end do
  end subroutine tokenize_any

  !> width: bytes of a character
  subroutine cut(string, set, width, tokens, separator)
    character(len=*), intent(in) :: string, set
    integer, intent(in) :: width
    type(fortrt_box), intent(inout) :: tokens
    type(fortrt_box), intent(inout), optional :: separator
    character(len=:), allocatable :: line
    integer(int64) :: at, behind, count, longest, i
    count = count_tokens(string, set, width)
    longest = 0
    at = 1
    do i = 1, count
      behind = end_of(string, set, width, at)
      longest = max(longest, behind - at)
      at = behind + 1
    end do
    call renew(tokens, longest*width, count)
    if (present(separator)) call renew(separator, int(width, int64), max(count - 1, 0_int64))
    allocate (character(len=longest*width) :: line)
    at = 1
    do i = 1, count
      behind = end_of(string, set, width, at)
      call blank(line, width)
      line(:(behind - at)*width) = string((at - 1)*width + 1:(behind - 1)*width)
      if (longest > 0) call copy_bytes(tokens%address + (i - 1)*tokens%length, address_of(line), tokens%length)
      if (present(separator) .and. i < count) &
        call copy_bytes(separator%address + (i - 1)*width, address_of(string((behind - 1)*width + 1:behind*width)), &
                        int(width, int64))
      at = behind + 1
    end do
  end subroutine cut

  subroutine blank(line, width)
    character(len=*), intent(inout) :: line
    integer, intent(in) :: width
    integer :: i
    line = repeat(achar(0), len(line))
    do i = 1, len(line), width
      line(i:i) = ' '
    end do
  end subroutine blank

  function count_tokens(string, set, width) result(count)
    character(len=*), intent(in) :: string, set
    integer, intent(in) :: width
    integer(int64) :: count, at
    count = 0
    if (len(string) == 0) return
    at = 1
    do while (at <= len(string)/width + 1)
      at = end_of(string, set, width, at) + 1
      count = count + 1
    end do
  end function count_tokens

  !> The place of the first separator from at on, or the one behind the text
  function end_of(string, set, width, at) result(place)
    character(len=*), intent(in) :: string, set
    integer, intent(in) :: width
    integer(int64), intent(in) :: at
    integer(int64) :: place
    integer :: found
    if (width == 1) then
      found = scan(string(at:), set)
    else
      found = scan_w(string((at - 1)*width + 1:), set)
    end if
    place = at + found - 1
    if (found == 0) place = len(string)/width + 1
  end function end_of

  subroutine renew(box, length, count)
    type(fortrt_box), intent(inout) :: box
    integer(int64), intent(in) :: length, count
    if (box%address /= 0) call fortrt_give_memory(count_elements(box)*box%length, box%address)
    call make(box, length, 1, [1_int64], [count])
  end subroutine renew

  subroutine put(box, i, number)
    type(fortrt_box), intent(in) :: box
    integer(int64), intent(in) :: i, number
    integer(int64), target :: copy
    copy = number                                    ! the lowest bytes stand first
    call copy_bytes(box%address + (i - 1)*box%length, transfer(c_loc(copy), 0_int64), box%length)
  end subroutine put

end module fortrt_tokenize
