!> The grammar of a format, for formats that a program calculates, and in ffc for constant ones.
!> Numbers behind -> are places in the text, as the messages mark them. In the language of the seed, because ffc uses it as well
module fortrt_format_rules
  implicit none
  private
  public :: check_format

  integer, parameter :: depth_limit = 20
  character(len=1), parameter :: c_end = achar(0)
  integer :: at                                      ! the last character read
  logical :: is_old                                  ! widths can be missing

contains

  !> place = 0: the format is right. Behind the parenthesis that closes it anything can stand. In a constant format gfortran only
  !> warns of a missing comma, but it wants something behind each comma
  subroutine check_format(text, is_constant, is_legacy, place, message)
    character(len=*), intent(in) :: text
    logical, intent(in) :: is_constant, is_legacy
    integer, intent(out) :: place
    character(len=60), intent(out) :: message
    integer :: depth, count, before
    character(len=1) :: c
    logical :: has_count, has_sign, needs_comma, is_behind_scale
    is_old = is_legacy
    message = ' '
    place = 0
    at = 0
    call next(text, c)
    if (c /= '(') then
      message = 'Missing initial left parenthesis in format'
      place = at
      return
    end if
    depth = 1
    before = at
    needs_comma = .false.
    is_behind_scale = .false.
    do while (message == ' ')
      before = at
      call next(text, c)
      if (c == ')') then
        depth = depth - 1
        if (depth == 0) return
        needs_comma = .true.
        cycle
      end if
      if (needs_comma .and. c == ',') then
        needs_comma = .false.
        if (is_constant) then
          call next(text, c)
          if (c == ')' .and. .not. is_old) then
            message = 'Missing item in format'
            exit
          end if
          call back(text)
        end if
        cycle
      end if
      if (c == '/' .or. c == ':') then
        needs_comma = .false.
        call next(text, c)
        if (c /= ',') call back(text)
        cycle
      end if
      if (needs_comma .and. c /= c_end .and. .not. is_constant) then
        message = 'Missing comma between descriptors'
        exit
      end if
      if (c == ',' .and. is_old) cycle
      needs_comma = .true.
      ! the number in front
      if (index('0123456789', c) == 0 .and. is_behind_scale .and. index('FEDGPX''"$()', c) == 0 .and. .not. is_old) then
        message = 'Comma required after P descriptor'
        exit
      end if
      is_behind_scale = .false.
      has_sign = c == '-' .or. c == '+'
      if (has_sign) call next(text, c)
      call read_number(text, c, count, has_count)
      if (has_sign .and. .not. has_count) then
        message = 'Expected integer in format'
        exit
      end if
      if (c == 'P') then
        if (.not. has_count) message = 'P descriptor requires leading scale factor'
        needs_comma = .false.
        call next(text, c)
        is_behind_scale = c /= ',' .and. c /= ')' .and. c /= '/' .and. c /= ':'
        if (c /= ',') call back(text)
        cycle
      end if
      if (has_sign .or. (has_count .and. count == 0)) then
        message = 'Expected P edit descriptor in format'
        exit
      end if
      select case (c)
      case ('(')
        depth = depth + 1
        needs_comma = .false.
        if (depth > depth_limit) message = 'Too many parentheses in format'
      case ('*')
        if (has_count) call refuse(c, message)
        call next(text, c)
        if (c /= '(') message = 'Expected left parenthesis in format'
        depth = depth + 1
        needs_comma = .false.
      case ('/')                                     ! 3/
        needs_comma = .false.
        call next(text, c)
        if (c /= ',') call back(text)
      case ('''', '"')
        if (has_count) call refuse(c, message)
        call skip_text(text, c, message)
        needs_comma = .false.
        call next(text, c)
        if (c /= ',') call back(text)
      case ('H')
        at = at + count
        if (.not. has_count .or. at > len(text)) message = 'Missing count of the descriptor H in format'
        needs_comma = .false.
        call next(text, c)
        if (c /= ',') call back(text)
      case ('X')
      case ('$', '\')
        if (has_count) call refuse(c, message)
      case default
        call check_descriptor(text, c, message)
      end select
    end do
    place = max(at, before)
    if (at > len(text)) place = len(text)
  end subroutine check_format

  subroutine next(text, c)                           ! without blanks, large
    character(len=*), intent(in) :: text
    character(len=1), intent(out) :: c
    do
      at = at + 1
      c = c_end
      if (at > len(text)) return
      c = text(at:at)
      if (c == ' ' .or. c == achar(9)) cycle
      if (c >= 'a' .and. c <= 'z') c = achar(ichar(c) - 32)
      return
    end do
  end subroutine next

  subroutine back(text)                              ! the last character is read once more
    character(len=*), intent(in) :: text
    at = min(at, len(text) + 1) - 1
  end subroutine back

  subroutine read_number(text, c, value, has_value)  ! that begins with c. Then c is the character behind it
    character(len=*), intent(in) :: text
    character(len=1), intent(inout) :: c
    integer, intent(out) :: value
    logical, intent(out) :: has_value
    value = 0
    has_value = .false.
    do while (c >= '0' .and. c <= '9')
      has_value = .true.
      if (value < 100000) value = 10*value + ichar(c) - ichar('0')
      call next(text, c)
    end do
  end subroutine read_number

  subroutine refuse(c, message)
    character(len=1), intent(in) :: c
    character(len=60), intent(inout) :: message
    if (message /= ' ') return
    message = 'Unexpected element '' '' in format'
    message(21:21) = c
    if (c == c_end) message = 'Unexpected end of format string'
  end subroutine refuse

  subroutine skip_text(text, quote, message)         ! a doubled quote is one in the text
    character(len=*), intent(in) :: text
    character(len=1), intent(in) :: quote
    character(len=60), intent(inout) :: message
    character(len=1) :: c
    do
      at = at + 1
      if (at > len(text)) exit
      c = text(at:at)
      if (c /= quote) cycle
      if (at == len(text)) return
      c = text(at + 1:at + 1)
      if (c /= quote) return
      at = at + 1
    end do
    message = 'Unterminated character constant in format'
  end subroutine skip_text

  subroutine check_descriptor(text, given, message)
    character(len=*), intent(in) :: text
    character(len=1), intent(in) :: given
    character(len=60), intent(inout) :: message
    character(len=1) :: letter, c
    letter = given
    if (letter == c_end) then
      call refuse(letter, message)
      return
    end if
    call next(text, c)
    select case (letter)
    case ('I', 'B', 'O', 'Z')
      if (letter == 'B' .and. (c == 'N' .or. c == 'Z')) return
      call check_width(text, c, message, .true.)
      if (message == ' ' .and. c == '.') then
        call next(text, c)
        call check_width(text, c, message, .true.)
      end if
      call back(text)
    case ('A')
      call check_width(text, c, message, .false.)
      call back(text)
    case ('L')
      if (c == 'Z') then                             ! LZ, LZS, LZP
        call next(text, c)
        if (c /= 'S' .and. c /= 'P') call back(text)
        return
      end if
      call check_width(text, c, message, .false.)
      call back(text)
    case ('T')
      if (c == 'L' .or. c == 'R') call next(text, c)
      if (.not. (c >= '0' .and. c <= '9')) then
        message = 'Positive width required in format'
        return
      end if
      if (c == '0') then
        call next(text, c)
        if (.not. (c >= '0' .and. c <= '9')) message = 'Positive width required in format'
      end if
      call check_width(text, c, message, .false.)
      call back(text)
    case ('S')
      if (c /= 'S' .and. c /= 'P' .and. c /= 'U') call back(text)
    case ('R')
      if (index('UDZNCP', c) == 0) call refuse(c, message)
    case ('D')
      if (c == 'C' .or. c == 'P') return
      if (c == 'T') then
        call check_defined(text, message)
        return
      end if
      call check_real(text, c, message, .false., .false.)
    case ('E')
      if (c == 'N' .or. c == 'S' .or. c == 'X') call next(text, c)
      call check_real(text, c, message, .true., .false.)
    case ('F')
      call check_real(text, c, message, .false., .false.)
    case ('G')
      call check_real(text, c, message, .true., .true.)
    case default
      call refuse(letter, message)
    end select
  end subroutine check_descriptor

  subroutine check_width(text, c, message, is_needed)
    character(len=*), intent(in) :: text
    character(len=1), intent(inout) :: c
    character(len=60), intent(inout) :: message
    logical, intent(in) :: is_needed
    integer :: value
    logical :: has_value
    call read_number(text, c, value, has_value)
    if (has_value .or. .not. is_needed .or. is_old) return
    message = 'Nonnegative width required in format'
    if (c == c_end) call refuse(c, message)
  end subroutine check_width

  subroutine check_real(text, c, message, has_exponent, is_general)      ! w.dEe
    character(len=*), intent(in) :: text
    character(len=1), intent(inout) :: c
    character(len=60), intent(inout) :: message
    logical, intent(in) :: has_exponent, is_general
    call check_width(text, c, message, .true.)
    if (message /= ' ') return
    if (c /= '.') then
      if (.not. is_general .and. .not. is_old) message = 'Period required in format'
      call back(text)
      return
    end if
    call next(text, c)
    call check_width(text, c, message, .true.)
    if (message == ' ' .and. has_exponent .and. c == 'E') then
      call next(text, c)
      call check_width(text, c, message, .true.)
    end if
    call back(text)
  end subroutine check_real

  subroutine check_defined(text, message)            ! dt'text'(1, -2)
    character(len=*), intent(in) :: text
    character(len=60), intent(inout) :: message
    character(len=1) :: c
    integer :: value
    logical :: has_value
    call next(text, c)
    if (c == '''' .or. c == '"') then
      call skip_text(text, c, message)
      if (message /= ' ') return
      call next(text, c)
    end if
    if (c /= '(') then
      call back(text)
      return
    end if
    do
      call next(text, c)
      if (c == '-' .or. c == '+') call next(text, c)
      call read_number(text, c, value, has_value)
      if (.not. has_value .or. (c /= ',' .and. c /= ')')) then
        call refuse(c, message)
        return
      end if
      if (c == ')') return
    end do
  end subroutine check_defined

end module fortrt_format_rules
