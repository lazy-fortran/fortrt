!> Values as the edit descriptors of a format show them.
module fortrt_edit
  use, intrinsic :: iso_fortran_env, only: int64, real64
  use fortrt_number, only: write_number, write_fixed, write_scientific, round_digits
  use fortrt_wide_numbers, only: wide_number, unpack_short, find_wide_digits, negate_bits, digit_limit, c_nan, c_infinite, c_zero
  implicit none
  private
  public :: edit_record, mode_record, any_real, real_of, put_integer, put_long, put_unsigned, put_bits, put_real, put_list_real, &
            long_limit

  integer, parameter :: long_limit = 5400            ! characters of any number. huge(1.0_16) has 4932 digits

  type :: edit_record
    character(len=1) :: letter                       !! I B O Z F E D G L A, N for EN, S for ES
    integer :: width, digits, exponent               !! -1: not given
  end type edit_record

  !> What sign=, decimal= and the descriptors P, BZ and so on change
  type :: mode_record
    integer :: scale = 0
    logical :: has_plus = .false., has_comma = .false., has_zeros = .false.
    logical :: has_unsigned_zeros = .false.          !! what is rounded to zero has no minus
    character(len=1) :: rounding = ' '               !! U D Z C as in RU, RD, RZ and RC, everything else is to the nearest
    character(len=1) :: zero = ' '                   !! in front of the point: P always, S never, otherwise if there is room
  end type mode_record

  !> A real number of any kind. wide is set for kinds 10 and 16, narrow for the others
  type :: any_real
    integer :: kind = 8
    real(real64) :: narrow = 0
    type(wide_number) :: wide
  end type any_real

  character(len=1) :: way = ' '                      ! of rounding the present number: Z to zero, A away from it, C

  interface put_real
    module procedure put_any_real, put_real64
  end interface put_real

  interface put_list_real
    module procedure put_any_list_real, put_list_real64
  end interface put_list_real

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
    integer :: length
    call write_number(value, digits, length)
    call put_digits(digits, length, edit, mode, text, n)
  end subroutine put_integer

  subroutine put_long(high, low, edit, mode, text, n)   ! an integer with 128 bits
    integer(int64), intent(in) :: high, low
    type(edit_record), intent(in) :: edit
    type(mode_record), intent(in) :: mode
    character(len=*), intent(inout) :: text
    integer, intent(out) :: n
    integer(int64) :: own_high, own_low
    own_high = high
    own_low = low
    if (high < 0) call negate_bits(own_high, own_low)
    call put_parts(own_high, own_low, high < 0, edit, mode, text, n)
  end subroutine put_long

  subroutine put_unsigned(high, low, edit, mode, text, n)        ! an integer without sign
    integer(int64), intent(in) :: high, low
    type(edit_record), intent(in) :: edit
    type(mode_record), intent(in) :: mode
    character(len=*), intent(inout) :: text
    integer, intent(out) :: n
    call put_parts(high, low, .false., edit, mode, text, n)
  end subroutine put_unsigned

  subroutine put_parts(high, low, is_negative, edit, mode, text, n)
    integer(int64), intent(in) :: high, low          ! of the absolute value
    logical, intent(in) :: is_negative
    type(edit_record), intent(in) :: edit
    type(mode_record), intent(in) :: mode
    character(len=*), intent(inout) :: text
    integer, intent(out) :: n
    character(len=40) :: digits
    integer(int64) :: part(4), rest                  ! 32 bits each
    integer :: length, i, k
    part = [iand(low, 4294967295_int64), ishft(low, -32), iand(high, 4294967295_int64), ishft(high, -32)]
    k = len(digits)
    do
      rest = 0
      do i = 4, 1, -1
        rest = ior(ishft(rest, 32), part(i))
        part(i) = rest/10
        rest = rest - 10*part(i)
      end do
      digits(k:k) = achar(iachar('0') + int(rest))
      if (all(part == 0)) exit
      k = k - 1
    end do
    if (is_negative) then
      k = k - 1
      digits(k:k) = '-'
    end if
    length = len(digits) - k + 1
    digits(1:length) = digits(k:)
    call put_digits(digits, length, edit, mode, text, n)
  end subroutine put_parts

  subroutine put_digits(digits, length, edit, mode, text, n)
    character(len=*), intent(in) :: digits           ! with a minus sign for negative numbers
    integer, intent(in) :: length
    type(edit_record), intent(in) :: edit
    type(mode_record), intent(in) :: mode
    character(len=*), intent(inout) :: text
    integer, intent(out) :: n
    integer :: first, zeros, i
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
    if (digits(1:1) == '0' .and. edit%digits == 0) then  ! only spaces, for a width of 0 a single one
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
    i = n
    call set_right(text, i, edit%width, n)
  end subroutine put_digits

  subroutine put_bits(high, low, bits, edit, text, n)   ! bits: of a digit
    integer(int64), intent(in) :: high, low
    integer, intent(in) :: bits
    type(edit_record), intent(in) :: edit
    character(len=*), intent(inout) :: text
    integer, intent(out) :: n
    character(len=16), parameter :: letters = '0123456789ABCDEF'
    integer(int64) :: rest, above
    integer :: count, i, d
    count = 0
    rest = low
    above = high
    do while (rest /= 0 .or. above /= 0)
      count = count + 1
      rest = ior(ishft(rest, -bits), ishft(above, 64 - bits))
      above = ishft(above, -bits)
    end do
    if (count == 0 .and. edit%digits /= 0) count = 1
    count = max(count, edit%digits)
    if (count == 0) then
      call set_right(text, 0, max(edit%width, 1), n)
      return
    end if
    rest = low
    above = high
    do i = count, 1, -1
      d = int(iand(rest, ishft(1_int64, bits) - 1)) + 1
      text(i:i) = letters(d:d)
      rest = ior(ishft(rest, -bits), ishft(above, 64 - bits))
      above = ishft(above, -bits)
    end do
    call set_right(text, count, edit%width, n)
  end subroutine put_bits

  ! ------ Real numbers

  function real_of(x, kind) result(number)           ! of kind 4 or 8
    real(real64), intent(in) :: x
    integer, intent(in) :: kind
    type(any_real) :: number
    number%kind = kind
    number%narrow = x
  end function real_of

  subroutine put_real64(x, edit, mode, text, n)
    real(real64), intent(in) :: x
    type(edit_record), intent(in) :: edit
    type(mode_record), intent(in) :: mode
    character(len=*), intent(inout) :: text
    integer, intent(out) :: n
    call put_real(real_of(x, 8), edit, mode, text, n)
  end subroutine put_real64

  subroutine put_list_real64(x, kind, width, mode, text, n)
    real(real64), intent(in) :: x
    integer, intent(in) :: kind, width
    type(mode_record), intent(in) :: mode
    character(len=*), intent(inout) :: text
    integer, intent(out) :: n
    call put_list_real(real_of(x, kind), width, mode, text, n)
  end subroutine put_list_real64

  function is_nan(x) result(answer)
    type(any_real), intent(in) :: x
    logical :: answer
    answer = x%narrow /= x%narrow
    if (x%kind > 8) answer = x%wide%class == c_nan
  end function is_nan

  function is_infinite(x) result(answer)
    type(any_real), intent(in) :: x
    logical :: answer
    answer = abs(x%narrow) > huge(x%narrow)
    if (x%kind > 8) answer = x%wide%class == c_infinite
  end function is_infinite

  function is_zero(x) result(answer)
    type(any_real), intent(in) :: x
    logical :: answer
    answer = abs(x%narrow) <= 0
    if (x%kind > 8) answer = x%wide%class == c_zero
  end function is_zero

  !> The digits of a wide number, abs(x) = 0.DIGITS 10**point, of which so many are needed at least
  subroutine find_all_digits(x, needed, digits, count, point)
    type(wide_number), intent(in) :: x
    integer, intent(in) :: needed
    character(len=*), intent(inout) :: digits
    integer, intent(out) :: count, point
    character(len=1) :: digit(digit_limit)
    integer :: i
    count = 1
    point = 1
    digits(1:1) = '0'
    if (x%class == c_zero) return
    call find_wide_digits(x, max(needed, 1), digit, count, point)
    do i = 1, count
      digits(i:i) = digit(i)
    end do
  end subroutine find_all_digits

  function wide_of(x) result(wide)
    type(any_real), intent(in) :: x
    type(wide_number) :: wide
    if (x%kind > 8) wide = x%wide
    if (x%kind <= 8) call unpack_short(8, transfer(x%narrow, 0_int64), wide)
  end function wide_of

  !> As round_digits, but in the present way
  subroutine cut_digits(digits, count, point, keep)
    character(len=*), intent(inout) :: digits
    integer, intent(inout) :: count, point
    integer, intent(in) :: keep
    logical :: is_up
    if (way /= ' ' .and. keep < count) then
      is_up = way == 'A' .and. verify(digits(max(keep, 0) + 1:count), '0') > 0
      if (is_up .and. keep < 0) then                 ! one unit of the last place
        digits(1:1) = '1'
        count = 1
        point = point - keep + 1
        return
      end if
      if (way == 'C' .and. keep >= 0) is_up = digits(keep + 1:keep + 1) >= '5'
      if (keep >= 0) then
        digits(keep + 1:keep + 1) = merge('9', '0', is_up)
        count = keep + 1
      end if
    end if
    call round_digits(digits, count, point, keep)
  end subroutine cut_digits

  !> The digits of abs(x) with so many places without the point, at least one digit. length = 0: too many.
  !> places < 0: without the last digits in front of the point
  subroutine find_fixed_digits(x, places, digits, length)
    type(any_real), intent(in) :: x
    integer, intent(in) :: places
    character(len=*), intent(inout) :: digits
    integer, intent(out) :: length
    character(len=digit_limit) :: all
    integer :: count, i, point
    type(wide_number) :: wide
    length = 0
    if (x%kind <= 8 .and. way == ' ' .and. places >= 0) then
      call write_fixed(abs(x%narrow), places, digits, count)
      do i = 1, count
        if (digits(i:i) == '.') cycle
        length = length + 1
        digits(length:length) = digits(i:i)
      end do
      return
    end if
    wide = wide_of(x)
    call find_all_digits(wide, places + 2 + max(wide%exponent, -40000)*1234/4096, all, count, point)       ! 1234/4096 > log10(2)
    call cut_digits(all, count, point, point + places)
    if (max(point, 1) + places > len(digits)) return
    do i = min(point, 1), point + places
      if (i < 1 .and. point >= 1) cycle
      length = length + 1
      digits(length:length) = '0'
      if (i >= 1 .and. i <= count) digits(length:length) = all(i:i)
    end do
    if (length > 0) return
    length = 1
    digits(1:1) = '0'
  end subroutine find_fixed_digits

  subroutine put_any_real(x, edit, mode, text, n)
    type(any_real), intent(in) :: x
    type(edit_record), intent(in) :: edit
    type(mode_record), intent(in) :: mode
    character(len=*), intent(inout) :: text
    integer, intent(out) :: n
    type(any_real) :: y
    integer :: i
    way = ' '
    if (mode%rounding == 'Z' .or. mode%rounding == 'C') way = mode%rounding
    if (mode%rounding == 'U') way = merge('Z', 'A', is_negative(x))
    if (mode%rounding == 'D') way = merge('A', 'Z', is_negative(x))
    if (is_nan(x) .or. is_infinite(x)) then
      call put_no_number(x, max(edit%width, 0), mode, text, n)
      return
    end if
    select case (edit%letter)
    case ('F')
      call put_fixed(x, edit%width, max(edit%digits, 0), mode, text, n)
      if (mode%has_unsigned_zeros .and. is_negative(x)) then
        if (scan(text(1:n), '123456789*') == 0) then
          y = x
          y%narrow = abs(x%narrow)
          y%wide%is_negative = .false.
          call put_fixed(y, edit%width, max(edit%digits, 0), mode, text, n)
        end if
      end if
    case ('G')
      call put_general(x, edit, mode, text, n)
    case default
      call put_exponent(x, edit, mode, text, n)
    end select
    if (.not. mode%has_comma) return
    do i = 1, n
      if (text(i:i) == '.') text(i:i) = ','
    end do
  end subroutine put_any_real

  subroutine put_no_number(x, width, mode, text, n)
    type(any_real), intent(in) :: x
    integer, intent(in) :: width
    type(mode_record), intent(in) :: mode
    character(len=*), intent(inout) :: text
    integer, intent(out) :: n
    integer :: sign
    if (is_nan(x)) then
      text(1:3) = 'NaN'
      call set_right(text, 3, width, n)
      return
    end if
    sign = 0
    if (is_negative(x)) then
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
    type(any_real), intent(in) :: x
    logical :: answer
    answer = transfer(x%narrow, 0_int64) < 0
    if (x%kind > 8) answer = x%wide%is_negative
  end function is_negative

  subroutine put_sign(x, mode, text, n)
    type(any_real), intent(in) :: x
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
    type(any_real), intent(in) :: x
    integer, intent(in) :: width, places
    type(mode_record), intent(in) :: mode
    character(len=*), intent(inout) :: text
    integer, intent(out) :: n
    character(len=long_limit) :: digits              ! those of x*10**scale without the point
    integer :: i, before, length
    logical :: has_zero
    call find_fixed_digits(x, places + mode%scale, digits, length)
    if (length == 0) then
      n = max(width, 1)
      call fill(text, n)
      return
    end if
    call put_sign(x, mode, text, n)
    has_zero = mode%zero == 'P' .or. mode%zero /= 'S' .and. width > n + 1 + places
    before = length - places                         ! digits in front of the point
    i = 1
    do while (i < before)                            ! no zeros at the beginning
      if (digits(i:i) /= '0') exit
      i = i + 1
    end do
    if (before <= 0) then
      if (has_zero) call append(text, n, '0')
    else if (before - i == 0 .and. digits(i:i) == '0') then
      if (has_zero .or. places == 0) call append(text, n, '0')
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
    type(any_real), intent(in) :: x
    integer, intent(in) :: count
    character(len=*), intent(inout) :: digits
    integer, intent(out) :: exponent
    character(len=1100) :: text
    integer :: n, i, k
    if (x%kind > 8 .or. way /= ' ') then
      call find_first_digits(wide_of(x), max(count, 1), digits, exponent)
      return
    end if
    call write_scientific(abs(x%narrow), max(count, 1) - 1, text, n)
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

  subroutine find_first_digits(x, count, digits, exponent)
    type(wide_number), intent(in) :: x
    integer, intent(in) :: count
    character(len=*), intent(inout) :: digits
    integer, intent(out) :: exponent
    character(len=digit_limit) :: all
    integer :: given, point, i
    call find_all_digits(x, count, all, given, point)
    call cut_digits(all, given, point, count)
    do i = 1, min(count, len(digits))
      digits(i:i) = '0'
      if (i <= given) digits(i:i) = all(i:i)
    end do
    exponent = point - 1
    if (x%class == c_zero) exponent = 0
  end subroutine find_first_digits

  subroutine put_exponent(x, edit, mode, text, n)    ! E, ES, EN
    type(any_real), intent(in) :: x
    type(edit_record), intent(in) :: edit
    type(mode_record), intent(in) :: mode
    character(len=*), intent(inout) :: text
    integer, intent(out) :: n
    character(len=1100) :: digits
    character(len=1) :: wanted_way
    integer :: places, before, count, exponent, i, sign, length, wanted
    places = max(edit%digits, 0)
    select case (edit%letter)
    case ('S')
      before = 1
      call find_digits(x, places + 1, digits, exponent)
    case ('N')
      wanted_way = way
      if (way == 'A') way = 'Z'
      call find_digits(x, 20, digits, exponent)      ! so many that nothing is rounded up to the next power of ten
      way = wanted_way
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
    if (is_zero(x)) exponent = 0
    call put_sign(x, mode, text, n)
    sign = n
    if (before <= 0 .and. mode%zero /= 'S') call append(text, n, '0')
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
    wanted = edit%exponent
    if (edit%width <= 0 .and. wanted < 0) wanted = exponent_digits(x)
    call put_power(exponent, wanted, text, n)
    if (edit%letter == 'D' .and. n >= i) then
      if (text(i:i) == 'E') text(i:i) = 'D'
    end if
    if (n < 0) then
      n = edit%width
      if (n <= 0) n = count + 1
      call fill(text, n)
      return
    end if
    wanted = edit%width
    if (wanted <= 0) then                            ! what gfortran takes for a width of 0
      wanted = 42
      if (x%kind == 4) wanted = 16
      if (x%kind == 8) wanted = 25
    end if
    if (before <= 0 .and. mode%zero == ' ' .and. n > wanted) then              ! without the zero in front of the point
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
    if (digits > 0 .and. digits < length .or. digits < 0 .and. length > 3) then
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
  subroutine put_general(x, edit, mode, text, n)
    type(any_real), intent(in) :: x
    type(edit_record), intent(in) :: edit
    type(mode_record), intent(in) :: mode
    character(len=*), intent(inout) :: text
    integer, intent(out) :: n
    type(edit_record) :: inner
    type(mode_record) :: plain
    character(len=1100) :: digits
    integer :: exponent, blanks, i
    if (edit%width <= 0 .and. edit%digits < 0) then  ! G0
      call put_list_real(x, 0, mode, text, n)
      i = index(text(:n), '0')
      if (mode%zero == 'S' .and. i > 0 .and. i < min(n, 3)) then
        if (text(i + 1:i + 1) == '.' .or. text(i + 1:i + 1) == ',') then       ! 0.5, -0.5
          text(i:n - 1) = text(i + 1:n)
          n = n - 1
        end if
      end if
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
    if (is_zero(x)) exponent = 1
    if (exponent >= 0 .and. exponent <= max(edit%digits, 1) .and. edit%digits /= 0) then
      call put_fixed(x, max(edit%width - blanks, 0), edit%digits - exponent, plain, text, n)
      if (edit%width > 0 .and. (edit%width <= blanks .or. text(1:1) == '*')) then
        n = edit%width
        call fill(text, n)
        return
      end if
      if (edit%width <= 0 .and. mode%zero /= 'S') call add_zero(text, n)
      do i = 1, blanks
        call append(text, n, ' ')
      end do
      return
    end if
    inner%letter = 'E'
    call put_exponent(x, inner, mode, text, n)
  end subroutine put_general

  subroutine add_zero(text, n)                       ! 0.5 for .5
    character(len=*), intent(inout) :: text
    integer, intent(inout) :: n
    integer :: i
    i = scan(text(1:n), '.,')
    if (i > 1) then
      if (scan(text(i - 1:i - 1), '+-') == 0) return
    end if
    if (i == 0 .or. i == n .or. n == len(text)) return
    text(i + 1:n + 1) = text(i:n)
    text(i:i) = '0'
    n = n + 1
  end subroutine add_zero

  function exponent_digits(x) result(digits)         ! where the format does not give them
    type(any_real), intent(in) :: x
    integer :: digits
    digits = -1
    if (x%kind == 8) digits = 3
    if (x%kind > 8) digits = 4
  end function exponent_digits

  !> For *: 9, 17, 21 or 36 digits. width = 0: without blanks
  subroutine put_any_list_real(x, width, mode, text, n)
    type(any_real), intent(in) :: x
    integer, intent(in) :: width                     ! -1: a part of a complex number, whose exponent form has one more digit
    type(mode_record), intent(in) :: mode
    character(len=*), intent(inout) :: text
    integer, intent(out) :: n
    type(edit_record) :: edit
    type(mode_record) :: plain
    character(len=40) :: digits
    integer :: count, exponent, i, power
    if (is_nan(x) .or. is_infinite(x)) then
      call put_no_number(x, max(width, 0), mode, text, n)
      return
    end if
    plain = mode
    plain%scale = 0
    count = 9
    if (x%kind == 8) count = 17
    if (x%kind == 10) count = 21
    if (x%kind == 16) count = 36
    power = max(exponent_digits(x), 2)
    call find_digits(x, count, digits, exponent)
    exponent = exponent + 1
    if (is_zero(x)) exponent = 1
    if (exponent >= 0 .and. exponent <= count) then
      call put_fixed(x, 48, count - exponent, plain, text, n)    ! with the zero in front of the point
      i = 1
      do while (text(i:i) == ' ')
        i = i + 1
      end do
      text(1:n - i + 1) = text(i:n)
      n = n - i + 1
      if (width > 0) then
        do i = 1, 2 + power
          call append(text, n, ' ')
        end do
      end if
    else
      if (width >= 0) count = count - 1
      edit = edit_record('S', 0, count, power)
      if (width == 0) then                           ! G0
        plain%scale = mode%scale
        edit%letter = 'E'
        if (mode%scale == 0) edit%digits = count + 1
      end if
      call put_exponent(x, edit, plain, text, n)
    end if
    if (mode%has_comma) then
      do i = 1, n
        if (text(i:i) == '.') text(i:i) = ','
      end do
    end if
    i = n
    call set_right(text, i, max(width, 0), n)
  end subroutine put_any_list_real

end module fortrt_edit
