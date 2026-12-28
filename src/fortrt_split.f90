!> split for texts of kind 1 and, as bytes, of kind 4
module fortrt_split
  use fortrt_stop, only: fail
  use fortrt_wide_texts, only: scan_w
  implicit none
  private
  public :: split_t, split_w

contains

  !> pos goes to the next character of set behind it, or in front of it
  subroutine split_t(string, set, pos, back)
    character(len=*), intent(in) :: string, set
    integer, intent(inout) :: pos
    logical, intent(in), optional :: back
    integer :: step
    step = 1
    if (present(back)) step = merge(-1, 1, back)
    if (pos + step < merge(1, 0, step > 0) .or. pos + step > len(string) + 1) call fail('the position is outside of the text')
    do
      pos = pos + step
      if (pos < 1 .or. pos > len(string)) exit
      if (scan(string(pos:pos), set) > 0) exit
    end do
    pos = min(max(pos, 0), len(string) + 1)
  end subroutine split_t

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
      if (scan_w(string(4*pos - 3:4*pos), set) > 0) exit
    end do
    pos = min(max(pos, 0), len(string)/4 + 1)
  end subroutine split_w

end module fortrt_split
