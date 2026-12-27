!> Values as the edit descriptors of a format show them.
module fortrt_edit
  use, intrinsic :: iso_fortran_env, only: int64, real64
  use fortrt_number, only: write_number, write_fixed, write_scientific
  implicit none
  private
  public :: edit_record, mode_record, put_integer, put_bits, put_real, put_list_real

  type :: edit_record
    character(len=1) :: letter                       !! I B O Z F E D G L A, N for EN, S for ES
    integer :: width, digits, exponent               !! -1: not given
  end type edit_record

  !> What sign=, decimal= and the descriptors P, BZ and so on change
  type :: mode_record
    integer :: scale = 0
    logical :: has_plus = .false., has_comma = .false., has_zeros = .false.
  end type mode_record

contains

  subroutine fill(text, n)                           ! of stars
    character(len=*), intent(inout) :: text
    integer, intent(in) :: n
    integer :: i
    do i = 1, n
      text(i:i) = '*'
    end do
  end subroutine fill

  !> The first length characters to the right end of a field with this width, 0: as wide as they are
  subroutine set_right(text, length, width, n)
    character(len=*), intent(inout) :: text
    integer, intent(in) :: length, width
    integer, intent(out) :: n
    integer :: i, by
    n = length
    if (width <= 0) return
    n = width
    if (length > width) then
      call fill(text, width)
      return
    end if
    by = width - length
    if (by == 0) return
    do i = length, 1, -1
      text(i + by:i + by) = text(i:i)
    end do
    do i = 1, by
      text(i:i) = ' '
    end do
  end subroutine set_right

  subroutine put_integer(value, edit, mode, text, n)
    integer(int64), intent(in) :: value
    type(edit_record), intent(in) :: edit
    type(mode_record), intent(in) :: mode
    character(len=*), intent(inout) :: text
    integer, intent(out) :: n
    character(len=24) :: digits
    integer :: length, first, zeros, i
    call write_number(value, digits, length)
    first = 1
    n = 0
    if (digits(1:1) == '-') then
      first = 2
      n = 1
      text(1:1) = '-'
    else if (mode%has_plus) then
      n = 1
      text(1:1) = '+'
    end if
    if (value == 0 .and. edit%digits == 0) then      ! only spaces, for a width of 0 a single one
      call set_right(text, 0, max(edit%width, 1), n)
      return
    end if
    zeros = edit%digits - (length - first + 1)
    do i = 1, zeros
      n = n + 1
      text(n:n) = '0'
    end do
    do i = first, length
      n = n + 1
      text(n:n) = digits(i:i)
    end do
    length = n
    call set_right(text, length, edit%width, n)
  end subroutine put_integer

  subroutine put_bits(value, bits, edit, text, n)    ! bits: of a digit
    integer(int64), intent(in) :: value
    integer, intent(in) :: bits
    type(edit_record), intent(in) :: edit
    character(len=*), intent(inout) :: text
    integer, intent(out) :: n
    character(len=16), parameter :: letters = '0123456789ABCDEF'
    integer(int64) :: rest
    integer :: count, i, d
    count = 0
    rest = value
    do while (rest /= 0)
      count = count + 1
      rest = ishft(rest, -bits)
    end do
    if (count == 0 .and. edit%digits /= 0) count = 1
    count = max(count, edit%digits)
    if (count == 0) then
      call set_right(text, 0, max(edit%width, 1), n)
      return
    end if
    rest = value
    do i = count, 1, -1
      d = int(iand(rest, ishft(1_int64, bits) - 1)) + 1
      text(i:i) = letters(d:d)
      rest = ishft(rest, -bits)
    end do
    call set_right(text, count, edit%width, n)
  end subroutine put_bits

  ! ------ Real numbers

  subroutine put_real(x, bytes, edit, mode, text, n)
    real(real64), intent(in) :: x
    integer, intent(in) :: bytes
    type(edit_record), intent(in) :: edit
    type(mode_record), intent(in) :: mode
    character(len=*), intent(inout) :: text
    integer, intent(out) :: n
    integer :: i
    if (x /= x .or. abs(x) > huge(x)) then
      call put_no_number(x, max(edit%width, 0), mode, text, n)
      return
    end if
    select case (edit%letter)
    case ('F')
      call put_fixed(x, edit%width, max(edit%digits, 0), mode, text, n)
    case ('G')
      call put_general(x, bytes, edit, mode, text, n)
    case default
      call put_exponent(x, edit, mode, text, n)
    end select
    if (.not. mode%has_comma) return
    do i = 1, n
      if (text(i:i) == '.') text(i:i) = ','
    end do
  end subroutine put_real

  subroutine put_no_number(x, width, mode, text, n)
    real(real64), intent(in) :: x
    integer, intent(in) :: width
    type(mode_record), intent(in) :: mode
    character(len=*), intent(inout) :: text
    integer, intent(out) :: n
    integer :: sign
    if (x /= x) then
      text(1:3) = 'NaN'
      call set_right(text, 3, width, n)
      return
    end if
    sign = 0
    if (x < 0) then
      text(1:1) = '-'
      sign = 1
    else if (mode%has_plus .and. (width == 0 .or. width > 3)) then
      text(1:1) = '+'
      sign = 1
    end if
    if (width == 0 .or. width >= 8 + sign) then
      text(sign + 1:sign + 8) = 'Infinity'
      call set_right(text, sign + 8, width, n)
    else
      text(sign + 1:sign + 3) = 'Inf'
      call set_right(text, sign + 3, width, n)
    end if
  end subroutine put_no_number

  function is_negative(x) result(answer)             ! also -0.0
    real(real64), intent(in) :: x
    logical :: answer
    answer = transfer(x, 0_int64) < 0
  end function is_negative

  subroutine put_sign(x, mode, text, n)
    real(real64), intent(in) :: x
    type(mode_record), intent(in) :: mode
    character(len=*), intent(inout) :: text
    integer, intent(out) :: n
    n = 0
    if (is_negative(x)) then
      text(1:1) = '-'
      n = 1
    else if (mode%has_plus) then
      text(1:1) = '+'
      n = 1
    end if
  end subroutine put_sign

  subroutine put_fixed(x, width, places, mode, text, n)
    real(real64), intent(in) :: x
    integer, intent(in) :: width, places
    type(mode_record), intent(in) :: mode
    character(len=*), intent(inout) :: text
    integer, intent(out) :: n
    character(len=1200) :: digits                    ! those of x*10**scale without the point
    integer :: count, i, before, lost, length
    call write_fixed(abs(x), max(places + mode%scale, 0), digits, count)
    if (count == 0) then
      n = max(width, 1)
      call fill(text, n)
      return
    end if
    length = 0
    do i = 1, count
      if (digits(i:i) == '.') cycle
      length = length + 1
      digits(length:length) = digits(i:i)
    end do
    lost = max(-(places + mode%scale), 0)            ! places in front of the point that vanish
    length = max(length - lost, 0)
    call put_sign(x, mode, text, n)
    before = length - places                         ! digits in front of the point
    i = 1
    do while (i < before)                            ! no zeros at the beginning
      if (digits(i:i) /= '0') exit
      i = i + 1
    end do
    if (before <= 0) then
      if (width > n + 1 + places) call append(text, n, '0')
    else if (before - i == 0 .and. digits(i:i) == '0') then
      if (width > n + 1 + places .or. places == 0) call append(text, n, '0')
    else
      do i = i, before
        call append(text, n, digits(i:i))
      end do
    end if
    call append(text, n, '.')
    do i = before + 1, length
      if (i < 1) call append(text, n, '0')
      if (i >= 1) call append(text, n, digits(i:i))
    end do
    length = n
    call set_right(text, length, width, n)
  end subroutine put_fixed

  subroutine append(text, n, letter)
    character(len=*), intent(inout) :: text
    integer, intent(inout) :: n
    character(len=1), intent(in) :: letter
    if (n == len(text)) return
    n = n + 1
    text(n:n) = letter
  end subroutine append

  !> count digits of abs(x), rounded, and the exponent of the first one
  subroutine find_digits(x, count, digits, exponent)
    real(real64), intent(in) :: x
    integer, intent(in) :: count
    character(len=*), intent(inout) :: digits
    integer, intent(out) :: exponent
    character(len=1100) :: text
    integer :: n, i, k
    call write_scientific(abs(x), max(count, 1) - 1, text, n)
    k = 0
    i = 1
    do while (text(i:i) /= 'e')
      if (text(i:i) /= '.') then
        k = k + 1
        digits(k:k) = text(i:i)
      end if
      i = i + 1
    end do
    exponent = 0
    do k = i + 2, n
      exponent = 10*exponent + ichar(text(k:k)) - ichar('0')
    end do
    if (text(i + 1:i + 1) == '-') exponent = -exponent
  end subroutine find_digits

  subroutine put_exponent(x, edit, mode, text, n)    ! E, ES, EN
    real(real64), intent(in) :: x
    type(edit_record), intent(in) :: edit
    type(mode_record), intent(in) :: mode
    character(len=*), intent(inout) :: text
    integer, intent(out) :: n
    character(len=1100) :: digits
    integer :: places, before, count, exponent, i, sign, length
    places = max(edit%digits, 0)
    select case (edit%letter)
    case ('S')
      before = 1
      call find_digits(x, places + 1, digits, exponent)
    case ('N')
      call find_digits(x, 20, digits, exponent)      ! so many that nothing is rounded up to the next power of ten
      before = modulo(exponent, 3) + 1
      count = exponent
      call find_digits(x, places + before, digits, exponent)
      if (exponent > count) then                     ! rounded up to a power of ten
        before = modulo(exponent, 3) + 1
        digits(1:1) = '1'
        do i = 2, places + before
          digits(i:i) = '0'
        end do
      end if
    case default
      before = mode%scale
      count = places + before
      if (before > 0) count = places + 1
      call find_digits(x, count, digits, exponent)
      if (count <= 0) digits(1:1) = '0'
    end select
    count = places + before
    if (edit%letter /= 'S' .and. edit%letter /= 'N' .and. before > 0) count = places + 1
    exponent = exponent + 1 - before
    if (x == 0) exponent = 0
    call put_sign(x, mode, text, n)
    sign = n
    if (before <= 0) call append(text, n, '0')
    do i = 1, before
      call append(text, n, digits(i:i))
    end do
    call append(text, n, '.')
    do i = before, -1
      call append(text, n, '0')
    end do
    do i = max(before, 0) + 1, count
      call append(text, n, digits(i:i))
    end do
    i = n + 1
    call put_power(exponent, edit%exponent, text, n)
    if (edit%letter == 'D' .and. n >= i) then
      if (text(i:i) == 'E') text(i:i) = 'D'
    end if
    if (n < 0) then
      n = max(edit%width, 1)
      call fill(text, n)
      return
    end if
    if (before <= 0 .and. edit%width > 0 .and. n == edit%width + 1) then   ! without the zero in front of the point
      do i = sign + 1, n - 1
        text(i:i) = text(i + 1:i + 1)
      end do
      n = n - 1
    end if
    length = n
    call set_right(text, length, edit%width, n)
  end subroutine put_exponent

  subroutine put_power(exponent, digits, text, n)    ! E+05, +105, with e digits E+005. n = -1 if it does not fit
    integer, intent(in) :: exponent, digits
    character(len=*), intent(inout) :: text
    integer, intent(inout) :: n
    character(len=8) :: number
    integer :: length, i, wanted
    call write_number(int(abs(exponent), int64), number, length)
    wanted = digits
    if (wanted < 0) wanted = 2
    if (digits >= 0 .and. digits < length .and. digits > 0) then
      n = -1
      return
    end if
    if (digits >= 0 .or. length <= 2) call append(text, n, 'E')
    if (exponent < 0) call append(text, n, '-')
    if (exponent >= 0) call append(text, n, '+')
    do i = length + 1, wanted
      call append(text, n, '0')
    end do
    do i = 1, length
      call append(text, n, number(i:i))
    end do
  end subroutine put_power

  !> G: like F with blanks instead of the exponent if the number fits, otherwise like E
  subroutine put_general(x, bytes, edit, mode, text, n)
    real(real64), intent(in) :: x
    integer, intent(in) :: bytes
    type(edit_record), intent(in) :: edit
    type(mode_record), intent(in) :: mode
    character(len=*), intent(inout) :: text
    integer, intent(out) :: n
    type(edit_record) :: inner
    type(mode_record) :: plain
    character(len=1100) :: digits
    integer :: exponent, blanks, i
    if (edit%width <= 0 .and. edit%digits < 0) then  ! G0
      call put_list_real(x, bytes, 0, mode, text, n)
      return
    end if
    inner = edit
    plain = mode
    plain%scale = 0
    blanks = 4
    if (edit%exponent > 0) blanks = edit%exponent + 2
    if (edit%width <= 0) blanks = 0
    call find_digits(x, max(edit%digits, 1), digits, exponent)
    exponent = exponent + 1
    if (x == 0) exponent = 1
    if (exponent >= 0 .and. exponent <= max(edit%digits, 1) .and. edit%digits /= 0) then
      call put_fixed(x, max(edit%width - blanks, 0), edit%digits - exponent, plain, text, n)
      if (edit%width > 0 .and. (edit%width <= blanks .or. text(1:1) == '*')) then
        n = edit%width
        call fill(text, n)
        return
      end if
      do i = 1, blanks
        call append(text, n, ' ')
      end do
      return
    end if
    inner%letter = 'E'
    if (edit%width <= 0 .and. bytes == 8 .and. edit%exponent < 0) inner%exponent = 3
    call put_exponent(x, inner, mode, text, n)
  end subroutine put_general

  !> For *: 9 or 17 digits. width = 0: without blanks
  subroutine put_list_real(x, bytes, width, mode, text, n)
    real(real64), intent(in) :: x
    integer, intent(in) :: bytes, width              ! -1: a part of a complex number, whose exponent form has one more digit
    type(mode_record), intent(in) :: mode
    character(len=*), intent(inout) :: text
    integer, intent(out) :: n
    type(edit_record) :: edit
    type(mode_record) :: plain
    character(len=40) :: digits
    integer :: count, exponent, i
    if (x /= x .or. abs(x) > huge(x)) then
      call put_no_number(x, max(width, 0), mode, text, n)
      return
    end if
    plain = mode
    plain%scale = 0
    count = 9
    if (bytes == 8) count = 17
    call find_digits(x, count, digits, exponent)
    exponent = exponent + 1
    if (x == 0) exponent = 1
    if (exponent >= 0 .and. exponent <= count) then
      call put_fixed(x, 60, count - exponent, plain, text, n)    ! with the zero in front of the point
      i = 1
      do while (text(i:i) == ' ')
        i = i + 1
      end do
      text(1:n - i + 1) = text(i:n)
      n = n - i + 1
      if (width > 0) then
        do i = 1, 4 + bytes/8
          call append(text, n, ' ')
        end do
      end if
    else
      if (width >= 0) count = count - 1
      edit = edit_record('S', 0, count, 2 + bytes/8)
      call put_exponent(x, edit, plain, text, n)
    end if
    if (mode%has_comma) then
      do i = 1, n
        if (text(i:i) == '.') text(i:i) = ','
      end do
    end if
    i = n
    call set_right(text, i, max(width, 0), n)
  end subroutine put_list_real

end module fortrt_edit
