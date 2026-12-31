!> Input and output statements. For each statement the compiler calls begin, then set_number, set_text or set_internal for its
!> specifiers, start, one of the item procedures for each value, and finish. A function in an item can do the same in between.
module fortrt_transfer
  use, intrinsic :: iso_fortran_env, only: int32, int64, real32, real64
  use, intrinsic :: iso_c_binding, only: c_loc
  use fortrt_boxes, only: fortrt_box, lower, extent, stride, count_elements, copy_elements, address_of, element_of, &
                          is_contiguous_any
  use fortrt_edit, only: edit_record, mode_record, any_real, real_of, put_integer, put_long, put_unsigned, put_bits, &
               put_real, put_list_real, &
                         long_limit
  use fortrt_format_rules, only: check_format
  use fortrt_number, only: read_number, write_number
  use fortrt_stop, only: fail, warn
  use fortrt_wide_texts, only: code_at, put_code, encode, decode
  use fortrt_wide, only: half_number, half_bits, half_of_double
  use fortrt_wide_numbers, only: wide_number, unpack_wide, pack_wide, unpack_short, read_wide
  use fortrt_units, only: unit, units, find_unit, new_unit, connect, disconnect, finish_all, flush_unit, read_line, read_block, &
                          read_exactly, write_line, write_line_part, write_text, need, start_line, place_of, move_to, &
                          back_one_line, back_one_block, end_here, clear_unit, f_input, f_output, f_error, f_internal, &
                          a_sequential, a_direct, a_stream
  use fortrt_units, only: read_memory
  implicit none
  private
  public :: begin, set_number, set_text, set_internal, set_wide_internal, set_format, wants_defined, open_defined, &
               close_defined, start,  item, items, get_number, get_text, finish, finish_program
  public :: state, now, o_write, b_complex, b_character, b_wide_text, b_unsigned, b_kind_10, is_kind_10, put, end_line, next_line, &
               next_letter, letter_behind, step, skip_to_value, is_comma, &
            integer_at, write_list_item, read_list_item, set_error, large_text, join_next_line     ! for fortrt_namelist

  interface
    ! Between them no other thread can be in a statement for input or output
    subroutine fortrt_lock_library()
    end subroutine fortrt_lock_library
    subroutine fortrt_unlock_library()
    end subroutine fortrt_unlock_library
    subroutine fortrt_copy_memory(to, from, bytes)
      import :: int64
      integer(int64), intent(in) :: to, from, bytes
    end subroutine fortrt_copy_memory
  end interface

  ! The numbers that the compiler uses, see fortran_transfer.f90 of ffc
  integer, parameter :: o_read = 1, o_write = 2, o_open = 3, o_close = 4, o_inquire = 5, o_backspace = 6, o_endfile = 7, &
                        o_rewind = 8, o_flush = 9, o_wait = 10, o_length = 11
  integer, parameter :: s_unit = 1, s_format = 2, s_list = 3, s_advance = 4, s_rec = 5, s_pos = 6, s_handled = 7, s_blank = 8, &
                        s_decimal = 9, s_delim = 10, s_pad = 11, s_round = 12, s_sign = 13, s_file = 14, s_status = 15, &
                        s_access = 16, s_form = 17, s_recl = 18, s_position = 19, s_action = 20, s_encoding = 21, &
                        s_asynchronous = 22, s_newunit = 23, s_size = 24, s_iomsg = 25, s_exist = 26, s_opened = 27, &
                        s_number = 28, s_named = 29, s_name = 30, s_sequential = 31, s_direct = 32, s_stream = 33, &
                        s_formatted = 34, s_unformatted = 35, s_nextrec = 36, s_read = 37, s_write = 38, s_readwrite = 39, &
                        s_iolength = 40, s_id = 41, s_pending = 42, s_leading_zero = 43, s_convert = 44, s_variable_format = 45, &
                        s_old_widths = 46, s_unsigned_zeros = 47, s_carriage = 48, s_share = 49, s_readonly = 50
  integer, parameter :: b_integer = 1, b_real = 2, b_complex = 3, b_logical = 4, b_character = 5
  integer, parameter :: b_kind_10 = 10               ! is added to b_real and b_complex
  integer, parameter :: b_unsigned = 14              ! an integer without sign
  integer, parameter :: b_wide_text = 15             ! a text of kind 4
  integer, parameter :: h_error = 1, h_end = 2, h_record = 4                 ! bits of s_handled

  integer, parameter :: depth_limit = 20
  type :: group_record
    integer :: start = 0                             ! first character behind (
    integer(int64) :: rest = 0                       ! how often it is still repeated
  end type group_record

  type :: transfer_record
    integer :: operation = 0, u = 0, status = 0, handled = 0
    character(len=:), allocatable :: message
    logical :: has_format = .false., is_list = .false., advances = .true., is_internal = .false., is_started = .false.
    type(mode_record) :: mode
    logical :: has_pad = .true.
    character(len=1) :: blank = ' ', decimal = ' ', sign = ' ', pad = ' '    !! ' ': not given
    character(len=1) :: delimiter = ' '
    logical :: has_delimiter = .false.
    logical :: is_group = .false.                    ! of a namelist
    logical :: is_repeated = .false.                 ! behind 3*
    integer(int64) :: record = 0, position = 0       ! rec= and pos=
    logical :: is_broken = .false.                   ! the file ends in the record
    logical :: has_record = .false., has_position = .false.
    integer :: behind_text = 0                       ! position behind the last characters that were written
    integer :: left = 0                              ! where the statement began in an open line: T counts from there
    integer(int64) :: size = 0                       ! characters read, bytes of iolength
    integer :: number = 0
    logical :: has_number = .false.
    ! A value that a procedure of the program reads or writes with statements for this unit
    integer :: child_number = 0
    logical :: has_child = .false., is_child = .false.
    ! An internal unit
    integer(int64) :: address = 0, element_bytes = 0, step = 0, elements = 0, element = 0
    logical :: is_one_text = .false.                 ! a scalar
    logical :: is_wide = .false.                     ! of kind 4. Its line is UTF-8
    type(fortrt_box), allocatable :: box             ! an array whose elements have other distances
    ! The format
    character(len=:), allocatable :: format
    integer :: at = 0, depth = 0, revert_to = 0
    integer :: width_at = 0                          ! where the width of the present descriptor stands
    integer(int64) :: revert_times = 0
    type(group_record) :: group(depth_limit)
    integer(int64) :: repeats = 0                    ! of the present descriptor
    type(edit_record) :: edit = edit_record(' ', -1, -1, -1)
    logical :: found_edit = .false.
    logical :: has_old_widths = .false.              ! i means i12
    logical :: has_least_widths = .false.            ! or i0, as for flang
    logical :: has_dollar = .false.                  ! the end of the format does not end the line
    ! Lists
    integer :: values = 0                            ! so far
    integer :: records = 0                           ! read so far
    integer :: list_items = 0                        ! read so far
    logical :: is_behind_text = .false., is_done = .false., has_comma = .false.
    character(len=:), allocatable :: value
    logical :: is_null = .false.
    integer(int64) :: value_repeats = 0
    ! open, close, inquire
    character(len=:), allocatable :: file
    character(len=1) :: file_status = 'U', access = ' ', form = ' ', place = ' ', action = ' '
    logical :: is_utf8 = .false., has_encoding = .false., is_asynchronous = .false.
    integer(int64) :: transfer = -1                  ! that WAIT names with id=
    logical :: is_turned = .false.                   !! convert='big_endian'
    character(len=1) :: carriage = 'L', share = ' '
    logical :: is_protected = .false.                !! readonly
    integer(int64) :: record_bytes = 0
    logical :: has_record_bytes = .false.
    character(len=8) :: format_word = ' '            !! a specifier that only a formatted file can have
    logical :: exists = .false.
  end type transfer_record

  integer, parameter :: transfer_limit = 40
  type(transfer_record) :: state(transfer_limit)
  integer :: now = 0                                 ! the present statement
  integer, parameter :: first_new = -10              ! number that newunit= gives, further ones below it
  integer :: last_new = 0                            ! the lowest one that newunit= gave
  integer :: scratch_files = 0
  character(len=5400) :: field
  integer, parameter :: values_limit = 100
  character(len=300), target :: defined_kind(transfer_limit)       ! iotype of the value that a procedure transfers
  integer(int32), target :: defined_value(values_limit, transfer_limit)
  integer :: defined_length, defined_values
  character(len=*), parameter :: behind_end = &
    'Sequential READ or WRITE not allowed after EOF marker, possibly use REWIND or BACKSPACE'
  character(len=*), parameter :: no_procedure = 'Missing DTIO procedure or intrinsic type passed'

contains

  ! ------ Statements

  subroutine begin(operation)
    integer, intent(in) :: operation
    type(transfer_record) :: empty
    call fortrt_lock_library()
    if (now == transfer_limit) call fail('too many statements for input and output inside each other')
    now = now + 1
    state(now) = empty
    state(now)%operation = operation
  end subroutine begin

  subroutine set_error(status, message)              ! the first one stays
    integer, intent(in) :: status
    character(len=*), intent(in) :: message
    if (state(now)%status /= 0) return
    state(now)%status = status
    state(now)%message = message
  end subroutine set_error

  subroutine set_number(which, value)
    integer, intent(in) :: which
    integer(int64), intent(in) :: value
    select case (which)
    case (s_unit)
      if (abs(value) > huge(0)) then
        state(now)%number = -1 - huge(0)
        if (state(now)%operation /= o_inquire .and. value > 0) call set_error(5005, 'Unit number in I/O statement too large')
        if (state(now)%operation /= o_inquire) call set_error(5005, 'Unit number in I/O statement too small')
      else
        state(now)%number = int(value)
      end if
      state(now)%has_number = .true.
    case (s_list)
      state(now)%is_group = value == 2
      state(now)%is_list = .true.
      state(now)%has_format = .true.
    case (s_rec)
      state(now)%record = value
      state(now)%has_record = .true.
    case (s_pos)
      state(now)%position = value
      state(now)%has_position = .true.
    case (s_id)
      state(now)%transfer = value
    case (s_old_widths)
      state(now)%has_old_widths = .true.
      state(now)%has_least_widths = value == 2
    case (s_unsigned_zeros)
      state(now)%mode%has_unsigned_zeros = .true.
    case (s_convert)
      state(now)%is_turned = .true.
    case (s_share)
      state(now)%share = 'N'
      if (value == 2) state(now)%share = 'R'
    case (s_readonly)
      state(now)%is_protected = .true.
    case (s_handled)
      state(now)%handled = int(value)
    case (s_recl)
      state(now)%record_bytes = value
      state(now)%has_record_bytes = .true.
    end select
  end subroutine set_number

  function first_letter(text) result(letter)         ! large
    character(len=*), intent(in) :: text
    character(len=1) :: letter
    integer :: i
    letter = ' '
    do i = 1, len(text)
      if (text(i:i) == ' ') cycle
      letter = large(text(i:i))
      return
    end do
  end function first_letter

  function large(letter) result(other)
    character(len=1), intent(in) :: letter
    character(len=1) :: other
    other = letter
    if (letter >= 'a' .and. letter <= 'z') other = achar(iachar(letter) - 32)
  end function large

  subroutine set_text(which, text)
    integer, intent(in) :: which
    character(len=*), intent(in) :: text
    character(len=1) :: letter
    if (which == s_format .or. which == s_variable_format) then
      state(now)%format = text
      state(now)%has_format = .true.
      if (which == s_variable_format) call check_present_format()
      return
    end if
    call check_word(which, text)
    letter = first_letter(text)
    select case (which)
    case (s_advance)
      state(now)%advances = letter /= 'N'
    case (s_blank)
      state(now)%blank = letter
      state(now)%mode%has_zeros = letter == 'Z'
    case (s_decimal)
      state(now)%decimal = letter
      state(now)%mode%has_comma = letter == 'C'
    case (s_delim)
      state(now)%delimiter = ' '
      state(now)%has_delimiter = .true.
      if (letter == 'A') state(now)%delimiter = ''''
      if (letter == 'Q') state(now)%delimiter = '"'
    case (s_pad)
      state(now)%pad = letter
      state(now)%has_pad = letter /= 'N'
    case (s_sign)
      state(now)%sign = letter
      if (large_text(text) == 'PROCESSOR_DEFINED') state(now)%sign = 'D'
      state(now)%mode%has_plus = letter == 'P'
    case (s_round)
      state(now)%mode%rounding = letter
    case (s_file)
      state(now)%file = trim(text)
      if (index(text, achar(0)) > 0) state(now)%file = text(1:index(text, achar(0)) - 1)       ! as for the system
    case (s_status)
      state(now)%file_status = letter
    case (s_access)
      state(now)%access = letter
      if (letter == 'S') state(now)%access = second_letter(text)
      if (letter == 'A' .and. state(now)%place /= ' ' .and. state(now)%place /= 'P') &
        call set_error(5002, 'Conflicting ACCESS and POSITION flags in OPEN statement')
      if (letter == 'A') state(now)%place = 'P'      ! append, an old form
    case (s_form)
      state(now)%form = letter
      if (letter == 'B') then                        ! binary: a stream for ifort and flang
        state(now)%form = 'U'
        state(now)%access = 'T'
      end if
    case (s_position)
      if (state(now)%access == 'A' .and. second_letter(text) /= 'P') &
        call set_error(5002, 'Conflicting ACCESS and POSITION flags in OPEN statement')
      state(now)%place = second_letter(text)         ! asis, rewind, append
    case (s_action)
      state(now)%action = letter
      if (large_text(text) == 'READWRITE') state(now)%action = 'B'
    case (s_encoding)
      state(now)%is_utf8 = letter == 'U'
      state(now)%has_encoding = .true.
    case (s_asynchronous)
      state(now)%is_asynchronous = letter == 'Y'
    case (s_convert)
      state(now)%is_turned = letter == 'B' .or. letter == 'S'
    case (s_carriage)
      state(now)%carriage = letter
    case (s_share)
      state(now)%share = 'N'
      if (large_text(text) == 'DENYRW') state(now)%share = 'R'
    end select
  end subroutine set_text

  !> The specifiers with a fixed set of values
  subroutine check_word(which, text)
    integer, intent(in) :: which
    character(len=*), intent(in) :: text
    character(len=15) :: name
    character(len=60) :: words
    character(len=30) :: place
    select case (which)
    case (s_advance)
      name = 'ADVANCE'
      words = 'YES,NO'
    case (s_blank)
      name = 'BLANK'
      words = 'NULL,ZERO'
    case (s_decimal)
      name = 'DECIMAL'
      words = 'POINT,COMMA'
    case (s_delim)
      name = 'DELIM'
      words = 'NONE,APOSTROPHE,QUOTE'
    case (s_pad)
      name = 'PAD'
      words = 'YES,NO'
    case (s_sign)
      name = 'SIGN'
      words = 'PLUS,SUPPRESS,PROCESSOR_DEFINED'
    case (s_round)
      name = 'ROUND'
      words = 'UP,DOWN,ZERO,NEAREST,COMPATIBLE,PROCESSOR_DEFINED'
    case (s_status)
      name = 'STATUS'
      words = 'OLD,NEW,REPLACE,SCRATCH,UNKNOWN'
      if (state(now)%operation == o_close) words = 'KEEP,DELETE'
    case (s_access)
      name = 'ACCESS'
      words = 'SEQUENTIAL,DIRECT,STREAM,APPEND'
    case (s_form)
      name = 'FORM'
      words = 'FORMATTED,UNFORMATTED,BINARY'
    case (s_position)
      name = 'POSITION'
      words = 'ASIS,REWIND,APPEND'
    case (s_action)
      name = 'ACTION'
      words = 'READ,WRITE,READWRITE'
    case (s_encoding)
      name = 'ENCODING'
      words = 'DEFAULT,UTF-8'
    case (s_carriage)
      name = 'CARRIAGECONTROL'
      words = 'FORTRAN,LIST,NONE'
    case (s_share)
      name = 'SHARE'
      words = 'DENYRW,DENYNONE'
    case (s_asynchronous)
      name = 'ASYNCHRONOUS'
      words = 'YES,NO'
    case default
      return
    end select
    if (state(now)%operation == o_open) then
      select case (which)
      case (s_blank, s_decimal, s_delim, s_pad, s_sign, s_round, s_encoding)
        if (state(now)%format_word == ' ') state(now)%format_word = name(1:8)
      end select
    end if
    if (is_one_of(text, trim(words))) return
    place = ' parameter in OPEN statement'
    if (state(now)%operation == o_close) place = ' parameter in CLOSE statement'
    if (state(now)%operation == o_read .or. state(now)%operation == o_write) then
      call set_error(5002, 'Bad '//trim(name)//' parameter in data transfer statement')
    else
      call set_error(5002, 'Bad '//trim(name)//trim(place))
    end if
  end subroutine check_word

  function is_one_of(text, words) result(answer)     ! words: large, with commas between them
    character(len=*), intent(in) :: text, words
    logical :: answer
    integer :: first, last, at, i
    first = max(verify(text, ' '), 1)
    last = len_trim(text)
    answer = .true.
    at = 1
    do while (at <= len(words))
      i = 0
      do while (at + i <= len(words) .and. first + i <= last)
        if (large(text(first + i:first + i)) /= words(at + i:at + i)) exit
        i = i + 1
      end do
      if (first + i > last .and. i > 0) then
        if (at + i > len(words)) return
        if (words(at + i:at + i) == ',') return
      end if
      i = index(words(at:), ',')
      if (i == 0) exit
      at = at + i
    end do
    answer = .false.
  end function is_one_of

  function second_letter(text) result(letter)
    character(len=*), intent(in) :: text
    character(len=1) :: letter
    integer :: i
    letter = ' '
    do i = 1, len(text) - 1
      if (text(i:i) /= ' ') exit
    end do
    if (i < len(text)) letter = large(text(i + 1:i + 1))
  end function second_letter

  function large_text(text) result(other)
    character(len=*), intent(in) :: text
    character(len=:), allocatable :: other
    integer :: i
    other = trim(adjustl(text))
    do i = 1, len(other)
      other(i:i) = large(other(i:i))
    end do
  end function large_text

  subroutine set_internal(box)                       ! a text, or an array with a record in each element
    type(fortrt_box), intent(in) :: box
    state(now)%is_internal = .true.
    state(now)%address = box%address
    state(now)%element_bytes = box%length
    state(now)%elements = count_elements(box)
    state(now)%is_one_text = box%rank == 0
    state(now)%step = box%length
    if (box%rank > 0) state(now)%step = box%dimension(stride, 1)
    if (box%rank > 1) then                           ! memory behind the last dimension belongs to others
      if (.not. allocated(state(now)%box)) allocate (state(now)%box)
      state(now)%box%address = box%address
      state(now)%box%length = box%length
      state(now)%box%version = box%version
      state(now)%box%rank = box%rank
      state(now)%box%attribute = box%attribute
      state(now)%box%type = box%type
      state(now)%box%dimension(:, :box%rank) = box%dimension(:, :box%rank)
    end if
    state(now)%element = 0
  end subroutine set_internal

  subroutine set_wide_internal(box)
    type(fortrt_box), intent(in) :: box
    call set_internal(box)
    state(now)%is_wide = .true.
  end subroutine set_wide_internal

  subroutine set_format(box)                         ! the elements of an array behind each other
    type(fortrt_box), intent(in) :: box
    character(len=:), allocatable, target :: text
    integer(int64) :: count
    count = count_elements(box)
    allocate (character(len=count*box%length) :: text)
    call copy_elements(box, address_of(text), .true.)
    state(now)%format = text
    state(now)%has_format = .true.
    call check_present_format()
  end subroutine set_format

  subroutine check_present_format()                  ! the compiler has checked a constant one
    integer :: place
    character(len=60) :: message
    call check_format(state(now)%format, .false., .false., place, message)
    if (place > 0) call set_format_error(trim(message), place)
  end subroutine check_present_format

  ! ------ Values that a procedure of the program reads or writes: dt in a format, or the type has such a procedure

  function wants_defined() result(answer)            ! the next descriptor is dt
    logical :: answer
    answer = .true.
    if (state(now)%status /= 0) state(now)%values = state(now)%values + 1
    if (state(now)%status /= 0) return
    call find_edit(.true.)
    answer = state(now)%edit%letter == 'Y'
    state(now)%repeats = state(now)%repeats + 1
  end function wants_defined

  !> Gives the arguments unit, iotype (address and length) and v_list for the procedure. 0: do not call it
  function open_defined(unit_number, kind, values, message) result(answer)
    integer(int32), intent(out) :: unit_number
    integer(int64), intent(out) :: kind(2)
    type(fortrt_box), intent(inout) :: values
    character(len=256), intent(out) :: message
    integer :: answer
    message = ' '
    defined_kind(now) = 'LISTDIRECTED'
    defined_length = 12
    defined_values = 0
    if (state(now)%is_group) then
      defined_kind(now) = 'NAMELIST'
      defined_length = 8
    else if (state(now)%has_format .and. .not. state(now)%is_list .and. state(now)%status == 0) then
      call find_edit(.true.)
      if (state(now)%edit%letter /= 'Y') call set_error(5006, no_procedure)
      call find_defined_kind()
    else if (state(now)%is_list .and. state(now)%operation == o_read .and. state(now)%status == 0) then
      call skip_to_value()
      if (state(now)%status == -1 .and. state(now)%is_child) then        ! the procedure perhaps reads nothing
        state(now)%status = 0
        deallocate (state(now)%message)
        unit(state(now)%u)%is_behind_end = .false.
      end if
    else if (state(now)%is_list) then
      call put(' ')
      state(now)%is_behind_text = .false.
    end if
    kind(1) = address_of(defined_kind(now))
    kind(2) = defined_length
    values%address = transfer(c_loc(defined_value(1, now)), 0_int64)
    values%length = 4
    values%version = 0
    values%rank = 1
    values%dimension(lower, 1) = 1
    values%dimension(extent, 1) = defined_values
    values%dimension(stride, 1) = 4
    state(now)%child_number = state(now)%number
    if (state(now)%is_internal) state(now)%child_number = -1000 - now
    unit_number = int(state(now)%child_number, int32)
    answer = 0
    if (state(now)%status == 0) answer = 1
    state(now)%has_child = answer == 1
  end function open_defined

  !> dt'text'(1, 2) at the start of the present descriptor
  subroutine find_defined_kind()
    integer :: i, n
    character(len=1) :: quote, letter
    i = state(now)%edit%digits
    n = 2
    defined_kind(now) = 'DT'
    quote = ' '
    if (i <= len(state(now)%format)) quote = state(now)%format(i:i)
    if (quote == '''' .or. quote == '"') then
      i = i + 1
      do while (i <= len(state(now)%format))
        if (state(now)%format(i:i) == quote) then
          i = i + 1
          if (i > len(state(now)%format)) exit
          if (state(now)%format(i:i) /= quote) exit
        end if
        if (n < len(defined_kind(now))) n = n + 1
        defined_kind(now)(n:n) = state(now)%format(i:i)
        i = i + 1
      end do
    end if
    defined_length = n
    do while (i < len(state(now)%format))
      if (state(now)%format(i:i) /= ' ') exit
      i = i + 1
    end do
    if (i > len(state(now)%format)) return
    if (state(now)%format(i:i) /= '(') return
    call read_values(i + 1)
  end subroutine find_defined_kind

  subroutine read_values(first)                      ! 1, -2)
    integer, intent(in) :: first
    integer :: i, sign, value
    character(len=1) :: letter
    logical :: has_digit
    sign = 1
    value = 0
    has_digit = .false.
    do i = first, len(state(now)%format)
      letter = state(now)%format(i:i)
      if (letter == '-') sign = -1
      if (letter >= '0' .and. letter <= '9') then
        value = 10*value + iachar(letter) - iachar('0')
        has_digit = .true.
      end if
      if (letter /= ',' .and. letter /= ')') cycle
      if (has_digit .and. defined_values < values_limit) then
        defined_values = defined_values + 1
        defined_value(defined_values, now) = sign*value
      end if
      sign = 1
      value = 0
      has_digit = .false.
      if (letter == ')') return
    end do
  end subroutine read_values

  subroutine close_defined(status, message)
    integer, value :: status
    character(len=256), intent(in) :: message
    state(now)%has_child = .false.
    if (status /= 0) call set_error(status, trim(message))
    if (status == 0 .and. message /= ' ') state(now)%message = trim(message)
  end subroutine close_defined

  subroutine start_child()                           ! goes on in the record of the statement around the procedure
    integer :: around
    around = now - 1
    state(now)%is_child = .true.
    state(now)%u = state(around)%u
    state(now)%is_internal = state(around)%is_internal
    state(now)%address = state(around)%address
    state(now)%element_bytes = state(around)%element_bytes
    state(now)%step = state(around)%step
    state(now)%elements = state(around)%elements
    if (allocated(state(around)%box)) state(now)%box = state(around)%box
    state(now)%element = state(around)%element
    state(now)%has_pad = state(around)%has_pad
    if (.not. state(now)%has_delimiter .and. state(around)%has_delimiter) then       ! not that of a namelist by itself
      state(now)%delimiter = state(around)%delimiter
      state(now)%has_delimiter = state(around)%has_delimiter
    end if
    if (state(now)%operation == o_read) then
      state(now)%values = state(around)%values
      state(now)%has_comma = state(around)%has_comma
      state(now)%is_done = state(around)%is_done
      state(now)%advances = .false.                  ! F2023 12.6.4.8.3
    end if
    if (state(now)%has_format .neqv. state(around)%has_format) call set_error(5004, 'the unit has another form')
    if (state(now)%has_format .and. .not. state(now)%is_list) call open_format()
  end subroutine start_child

  subroutine finish_child()
    integer :: around
    around = now - 1
    state(around)%element = state(now)%element
    if (state(now)%operation /= o_read) return
    state(around)%size = state(around)%size + state(now)%size
    state(around)%values = state(now)%values
    state(around)%has_comma = state(now)%has_comma
    state(around)%is_done = state(now)%is_done
  end subroutine finish_child

  subroutine start()                                 ! of a transfer, behind its specifiers
    integer :: u
    logical :: is_reading
    if (state(now)%operation == o_length) return
    is_reading = state(now)%operation == o_read
    if (state(now)%status /= 0) return
    if (.not. state(now)%has_number .and. .not. state(now)%is_internal) then
      state(now)%number = 6
      if (is_reading) state(now)%number = 5
    end if
    if (now > 1 .and. .not. state(now)%is_internal) then
      if (state(now - 1)%has_child .and. state(now - 1)%child_number == state(now)%number) then
        call start_child()
        state(now)%is_started = .true.
        return
      end if
    end if
    if (state(now)%is_internal) then
      call new_unit(u)
      if (u == 0) call fail('too many units')
      state(now)%u = u
      unit(u)%is_utf8 = state(now)%is_wide
      call start_line(u)
    else
      u = find_unit(state(now)%number)
      if (u == 0 .and. state(now)%number < 0) then
        call set_error(5002, 'Unit number is negative and unit was not already opened with OPEN(NEWUNIT=...)')
        return
      end if
      if (u == 0) call open_usual(state(now)%number, u)
      state(now)%u = u
      if (state(now)%status /= 0) return
      if (state(now)%decimal == ' ') state(now)%mode%has_comma = unit(u)%has_comma
      if (state(now)%sign == ' ') state(now)%mode%has_plus = unit(u)%sign == 'P'
      if (state(now)%mode%rounding == ' ') state(now)%mode%rounding = unit(u)%rounding
      if (state(now)%blank == ' ') state(now)%mode%has_zeros = unit(u)%has_zeros
      if (state(now)%pad == ' ') state(now)%has_pad = unit(u)%has_pad
      if (.not. state(now)%has_delimiter) then
        state(now)%delimiter = unit(u)%delimiter
        state(now)%has_delimiter = unit(u)%has_delimiter
      end if
      call check_transfer(u, is_reading)
      if (state(now)%status /= 0) return
      if (state(now)%has_position) then
        call end_here(u)
        call move_to(u, state(now)%position - 1)
      end if
      if (state(now)%has_record) then
        unit(u)%next_record = state(now)%record
        call move_to(u, (state(now)%record - 1)*unit(u)%record_bytes)
      end if
      if (is_reading .and. unit(u)%has_written) call end_here(u)
      if (.not. is_reading .and. .not. unit(u)%has_written) then
        if (unit(u)%is_open_line .and. unit(u)%file >= 0) &        ! behind what was read of the line
          call move_to(u, unit(u)%line_start + min(unit(u)%position, unit(u)%length))
        call start_line(u)
        unit(u)%has_written = .true.
      end if
      if (.not. is_reading) call need(u, 1)
    end if
    state(now)%is_started = .true.
    if (state(now)%has_format .and. .not. state(now)%is_list) call open_format()
    if (is_reading) call read_first()
  end subroutine start

  !> What the connection does not allow. Numbers and messages are those of gfortran, as programs compare with them
  subroutine check_transfer(u, is_reading)
    integer, intent(in) :: u
    logical, intent(in) :: is_reading
    integer :: access
    access = unit(u)%access
    if (is_reading .and. .not. unit(u)%can_read) call set_error(5007, 'Cannot read from file opened for WRITE')
    if (.not. is_reading .and. .not. unit(u)%can_write) call set_error(5007, 'Cannot write to file opened for READ')
    if (unit(u)%has_open_form) unit(u)%is_formatted = state(now)%has_format
    unit(u)%has_open_form = .false.
    if (unit(u)%is_formatted .neqv. state(now)%has_format) then
      if (state(now)%is_group) call set_error(5001, 'Namelist formatting for unit connected with FORM=''UNFORMATTED''')
      if (state(now)%has_format) call set_error(5001, 'Format present for UNFORMATTED data transfer')
      call set_error(5001, 'Missing format for FORMATTED data transfer')
    end if
    if (state(now)%has_record) then
      if (access == a_sequential) call set_error(5001, 'Record number not allowed for sequential access data transfer')
      if (access == a_stream) call set_error(5001, 'Record number not allowed for stream access data transfer')
      if (state(now)%record <= 0) call set_error(5002, 'Record number must be positive')
    else if (access == a_direct) then
      call set_error(5003, 'Direct access data transfer requires record number')
    end if
    if (state(now)%has_position) then
      if (access /= a_stream) call set_error(5002, 'POS=specifier not allowed, Try OPEN with ACCESS=''stream''')
      if (state(now)%position <= 0) call set_error(5002, 'POS=specifier must be positive')
    end if
    if (unit(u)%is_behind_end .and. access == a_sequential .and. unit(u)%file >= 0) call set_error(5001, behind_end)
  end subroutine check_transfer

  subroutine open_usual(number, u)                   ! fort.10
    integer, intent(in) :: number
    integer, intent(out) :: u
    character(len=20) :: text
    integer :: n, error
    call new_unit(u)
    unit(u)%number = number
    unit(u)%is_formatted = state(now)%has_format
    unit(u)%is_turned = state(now)%is_turned
    call write_number(int(number, int64), text, n)
    call connect(u, 'fort.'//text(1:n), 'U', ' ', error)
    if (error /= 0) then
      call clear_unit(u)
      call set_error(error, 'Cannot open file ''fort.'//text(1:n)//''': '//reason_of(error))
    end if
  end subroutine open_usual

  subroutine read_first()                            ! the record in which the statement begins
    integer :: u
    logical :: has_ended, is_broken
    u = state(now)%u
    if (unit(u)%is_open_line .and. .not. state(now)%is_internal) then
      state(now)%left = unit(u)%position
      if (unit(u)%position < unit(u)%length .or. unit(u)%has_line_end) return
      call set_error(-1, 'End of file')
      unit(u)%is_behind_end = unit(u)%file /= f_input
      return
    end if
    has_ended = .false.
    if (state(now)%has_format) then
      call next_line()
    else if (unit(u)%access == a_sequential) then
      call read_block(u, has_ended, is_broken)
      state(now)%is_broken = is_broken
      if (has_ended) call set_error(-1, 'End of file')
      unit(u)%is_behind_end = has_ended
    else
      call start_line(u)
      if (unit(u)%access /= a_direct) return
      call read_exactly(u, unit(u)%record_bytes, has_ended)
      unit(u)%next_record = unit(u)%next_record + 1
      if (has_ended .and. unit(u)%length == 0) call set_error(5002, 'Non-existing record number')
    end if
  end subroutine read_first

  subroutine next_line()                             ! of input with a format
    integer :: u
    logical :: has_ended
    integer(int64) :: from
    u = state(now)%u
    if (state(now)%status /= 0) return
    state(now)%left = 0
    state(now)%records = state(now)%records + 1
    if (state(now)%is_internal) then
      call start_line(u)
      if (state(now)%element >= state(now)%elements) then
        call set_error(-1, 'End of file')
        return
      end if
      from = present_element()
      state(now)%element = state(now)%element + 1
      call need(u, int(state(now)%element_bytes))
      if (state(now)%is_wide) then
        call put_wide_text(from, state(now)%element_bytes)
        unit(u)%position = 0
        return
      end if
      call fortrt_copy_memory(address_of(unit(u)%line), from, state(now)%element_bytes)
      unit(u)%length = int(state(now)%element_bytes)
      return
    end if
    if (unit(u)%access == a_direct) then
      call start_line(u)
      call read_exactly(u, unit(u)%record_bytes, has_ended)
      unit(u)%next_record = unit(u)%next_record + 1
      ! A slash can go to a record that does not exist
      if (has_ended .and. unit(u)%length == 0 .and. state(now)%records == 1) &
        call set_error(5002, 'Non-existing record number')
      return
    end if
    if (unit(u)%is_behind_end) then
      call set_error(5001, behind_end)
      return
    end if
    call read_line(u, has_ended)
    if (has_ended) then
      call set_error(-1, 'End of file')
      unit(u)%is_behind_end = unit(u)%file /= f_input
    end if
  end subroutine next_line

  function present_element() result(address)         ! of an internal unit
    integer(int64) :: address
    address = state(now)%address + state(now)%element*state(now)%step
    if (allocated(state(now)%box)) address = element_of(state(now)%box, state(now)%element)
  end function present_element

  !> The present record is complete
  subroutine end_line()
    integer :: u, i
    integer(int64) :: to
    u = state(now)%u
    if (state(now)%operation == o_read) then
      call next_line()
      return
    end if
    if (state(now)%is_internal) then
      if (state(now)%element >= state(now)%elements) then
        call set_error(-1, 'End of file')
        return
      end if
      if (state(now)%is_wide) then
        call end_wide_element(present_element())
        state(now)%element = state(now)%element + 1
        call start_line(u)
        return
      end if
      if (unit(u)%length > state(now)%element_bytes) then
        call set_error(-2, 'End of record')          ! the unit keeps its text
        return
      end if
      call fill_line(int(state(now)%element_bytes))
      to = present_element()
      state(now)%element = state(now)%element + 1
      call fortrt_copy_memory(to, address_of(unit(u)%line), state(now)%element_bytes)
      call start_line(u)
    else if (unit(u)%access == a_direct) then
      if (unit(u)%length > unit(u)%record_bytes) then
        if (state(now)%has_format) call set_error(-2, 'End of record')
        call set_error(5015, 'Write exceeds length of DIRECT access record')
        unit(u)%length = int(unit(u)%record_bytes)
      end if
      i = unit(u)%length
      call fill_line(int(unit(u)%record_bytes))
      if (.not. state(now)%has_format) then
        do i = i + 1, unit(u)%length
          unit(u)%line(i:i) = achar(0)
        end do
      end if
      call write_line(u, .false.)
      unit(u)%is_open_line = .false.
      unit(u)%next_record = unit(u)%next_record + 1
    else
      if (unit(u)%record_bytes > 0 .and. unit(u)%length > unit(u)%record_bytes) then
        call set_error(-2, 'End of record')
        unit(u)%length = int(unit(u)%record_bytes)
      end if
      call write_line(u, .true.)
    end if
  end subroutine end_line

  subroutine end_wide_element(to)                    ! the line of UTF-8 as a text of kind 4
    integer(int64), intent(in) :: to
    integer :: u, at
    integer(int64) :: i, code
    u = state(now)%u
    at = 0
    do i = 0, state(now)%element_bytes - 1, 4
      code = 32
      if (at < unit(u)%length) call next_code(at, code)
      call store_integer(code, 4_int64, to + i)
    end do
    if (at < unit(u)%length) call set_error(-2, 'End of record')
  end subroutine end_wide_element

  subroutine next_code(at, code)                     ! at: bytes of the line in front of the character
    integer, intent(inout) :: at
    integer(int64), intent(out) :: code
    integer :: u, value, count
    u = state(now)%u
    if (unit(u)%is_utf8) then
      call decode(unit(u)%line(1:unit(u)%length), at + 1, value, count)
      if (count == 0) then
        call set_error(5011, 'Invalid UTF-8 encoding')
        count = 1
      end if
    else
      value = ichar(unit(u)%line(at + 1:at + 1))
      count = 1
    end if
    code = value
    at = at + count
  end subroutine next_code

  !> A text of kind 4 as the unit wants it: UTF-8, or bytes with question marks for what does not fit
  subroutine put_wide_text(address, bytes)
    integer(int64), intent(in) :: address, bytes
    integer(int64) :: i, code
    character(len=4) :: letters
    integer :: count
    do i = 0, bytes - 1, 4
      code = integer_at(address + i, 4_int64)
      if (unit(state(now)%u)%is_utf8) then
        call encode(int(code), letters, count)
      else
        if (code < 0 .or. code > 255) code = 63
        letters(1:1) = char(int(code))
        count = 1
      end if
      call put(letters(1:count))
    end do
  end subroutine put_wide_text

  subroutine put_usual_text(address, bytes)
    integer(int64), intent(in) :: address, bytes
    integer(int64) :: i
    character(len=4) :: letters
    integer :: count
    if (.not. state(now)%is_wide) then
      call put_memory(address, bytes)
      return
    end if
    do i = 0, bytes - 1
      call encode(int(iand(integer_at(address + i, 1_int64), 255_int64)), letters, count)
      call put(letters(1:count))
    end do
  end subroutine put_usual_text

  subroutine fill_line(length)                       ! with blanks
    integer, intent(in) :: length
    integer :: u, i
    u = state(now)%u
    call need(u, length)
    do i = unit(u)%length + 1, length
      unit(u)%line(i:i) = ' '
    end do
    unit(u)%length = max(unit(u)%length, length)
  end subroutine fill_line

  subroutine put(text)                               ! at the position in the line
    character(len=*), intent(in) :: text
    integer :: u, p
    u = state(now)%u
    p = unit(u)%position
    if (p > unit(u)%length) call fill_line(p)
    call need(u, p + len(text))
    unit(u)%line(p + 1:p + len(text)) = text
    unit(u)%position = p + len(text)
    state(now)%behind_text = unit(u)%position
    unit(u)%length = max(unit(u)%length, unit(u)%position)
  end subroutine put

  subroutine put_memory(address, bytes)
    integer(int64), intent(in) :: address, bytes
    integer :: u, p
    u = state(now)%u
    p = unit(u)%position
    if (p > unit(u)%length) call fill_line(p)
    call need(u, p + int(bytes))
    call fortrt_copy_memory(address_of(unit(u)%line) + p, address, bytes)
    unit(u)%position = p + int(bytes)
    state(now)%behind_text = unit(u)%position
    unit(u)%length = max(unit(u)%length, unit(u)%position)
  end subroutine put_memory

  ! ------ Values

  !> All elements of an array
  subroutine items(base, box)
    integer, intent(in) :: base
    type(fortrt_box), intent(in) :: box
    integer(int64) :: index(15), address, count, i
    integer :: k
    count = count_elements(box)
    if (state(now)%operation == o_length) then
      state(now)%size = state(now)%size + count*box%length
      return
    end if
    if (count > 0 .and. .not. state(now)%has_format .and. state(now)%status == 0) then
      if (.not. unit(state(now)%u)%is_turned .and. is_contiguous_any(box)) then
        call copy_bytes(count*box%length, box%address)
        return
      end if
    end if
    index = 0
    address = box%address
    do i = 1, count
      if (state(now)%status /= 0 .and. i > 1) return
      call item(base, box%length, address)
      do k = 1, box%rank
        index(k) = index(k) + 1
        address = address + box%dimension(stride, k)
        if (index(k) < box%dimension(extent, k)) exit
        address = address - index(k)*box%dimension(stride, k)
        index(k) = 0
      end do
    end do
  end subroutine items

  recursive subroutine item(base, bytes, address)
    integer, intent(in) :: base
    integer(int64), intent(in) :: bytes, address
    if (state(now)%status == -1) call find_missing_procedure()
    if (state(now)%status /= 0) then
      state(now)%values = state(now)%values + 1
      return
    end if
    if (state(now)%operation == o_length) then
      state(now)%size = state(now)%size + bytes
      return
    end if
    state(now)%values = state(now)%values + 1
    if (.not. state(now)%has_format) then
      call copy_item(base, bytes, address)
    else if (is_kind_10(base)) then
      call formatted_item(base - b_kind_10, bytes/16*10, address)
    else
      call formatted_item(base, bytes, address)
    end if
  end subroutine item

  recursive subroutine formatted_item(base, bytes, address)
    integer, intent(in) :: base
    integer(int64), intent(in) :: bytes, address     ! bytes: 10 for a real number of kind 10
    if (state(now)%is_list) then
      if (state(now)%operation == o_read) call read_list_item(base, bytes, address)
      if (state(now)%operation == o_write) call write_list_item(base, bytes, address)
    else if (base == b_complex) then
      call edit_item(b_real, bytes/2, address)
      if (state(now)%status == 0) call edit_item(b_real, bytes/2, second_part(bytes, address))
    else
      call edit_item(base, bytes, address)
    end if
  end subroutine formatted_item

  function second_part(bytes, address) result(place) ! the imaginary part. Numbers of kind 10 stand in 16 bytes
    integer(int64), intent(in) :: bytes, address
    integer(int64) :: place
    place = address + bytes/2
    if (bytes == 20) place = address + 16
  end function second_part

  subroutine copy_item(base, bytes, address)         ! without a format
    integer, intent(in) :: base
    integer(int64), intent(in) :: bytes, address
    character(len=32), target :: turned
    integer :: u
    u = state(now)%u
    if (.not. unit(u)%is_turned .or. bytes > 32 .or. base == b_character .or. base == b_wide_text) then
      call copy_bytes(bytes, address)
    else if (state(now)%operation == o_write) then
      call fortrt_copy_memory(address_of(turned), address, bytes)
      call turn_bytes(base, turned(1:bytes))
      call copy_bytes(bytes, address_of(turned))
    else
      call copy_bytes(bytes, address_of(turned))
      if (state(now)%status /= 0) return
      call turn_bytes(base, turned(1:bytes))
      call fortrt_copy_memory(address, address_of(turned), bytes)
    end if
  end subroutine copy_item

  subroutine turn_bytes(base, text)                  ! of one number, or of both parts of a complex one
    integer, intent(in) :: base
    character(len=*), intent(inout) :: text
    character(len=1) :: byte
    integer :: size, first, i, other
    size = len(text)
    if (base == b_complex .or. base == b_complex + b_kind_10) size = size/2
    do first = 1, len(text), size
      do i = first, first + size/2 - 1
        other = 2*first + size - 1 - i
        byte = text(i:i)
        text(i:i) = text(other:other)
        text(other:other) = byte
      end do
    end do
  end subroutine turn_bytes

  subroutine copy_bytes(bytes, address)              ! without a format
    use fortrt_system, only: last_error, is_folder
    integer(int64), intent(in) :: bytes, address
    integer :: u
    integer(int64) :: rest
    logical :: has_ended
    u = state(now)%u
    if (state(now)%operation == o_write) then
      call put_memory(address, bytes)
      return
    end if
    if (unit(u)%access == a_stream) then
      call start_line(u)
      call read_memory(u, address, bytes, has_ended)
      if (has_ended .and. last_error == is_folder) call set_error(is_folder, reason_of(is_folder))
      if (has_ended) call set_error(-1, 'End of file')
      return
    end if
    if (state(now)%status /= 0) return
    if (unit(u)%position + bytes > unit(u)%length) then
      rest = unit(u)%length - unit(u)%position       ! the first elements get their values
      if (rest > 0) call fortrt_copy_memory(address, address_of(unit(u)%line) + unit(u)%position, rest)
      unit(u)%position = unit(u)%length
      if (state(now)%is_broken) return               ! end_items reports it
      call set_error(5016, 'I/O past end of record on unformatted file')
      return
    end if
    call fortrt_copy_memory(address, address_of(unit(u)%line) + unit(u)%position, bytes)
    unit(u)%position = unit(u)%position + int(bytes)
  end subroutine copy_bytes

  function is_kind_10(base) result(answer)
    integer, intent(in) :: base
    logical :: answer
    answer = base == b_real + b_kind_10 .or. base == b_complex + b_kind_10
  end function is_kind_10

  function integer_at(address, bytes) result(value)
    integer(int64), intent(in) :: address, bytes
    integer(int64), target :: value
    integer :: unused
    value = 0
    call fortrt_copy_memory(transfer(c_loc(value), 0_int64), address, bytes)
    unused = 64 - 8*int(bytes)
    if (unused > 0) value = shifta(ishft(value, unused), unused)
  end function integer_at

  function high_bits_at(address, bytes) result(value)   ! behind the first 64
    integer(int64), intent(in) :: address, bytes
    integer(int64) :: value
    value = 0
    if (bytes > 8) value = bits_at(address + 8, bytes - 8)
  end function high_bits_at

  function bits_at(address, bytes) result(value)     ! without a sign
    integer(int64), intent(in) :: address, bytes
    integer(int64), target :: value
    value = 0
    call fortrt_copy_memory(transfer(c_loc(value), 0_int64), address, min(bytes, 8_int64))
  end function bits_at

  function real_at(address, bytes) result(value)
    integer(int64), intent(in) :: address, bytes
    type(any_real) :: value
    select case (bytes)
    case (2)                                         ! as those with 4 bytes
      value = real_of(real(half_number(int(bits_at(address, bytes), int32)), real64), 4)
    case (4)
      value = real_of(real(transfer(int(integer_at(address, bytes), int32), 0.0_real32), real64), 4)
    case (8)
      value = real_of(transfer(integer_at(address, bytes), 0.0_real64), 8)
    case default
      value%kind = int(bytes)
      call unpack_wide(value%kind, bits_at(address, 8_int64), bits_at(address + 8, bytes - 8), value%wide)
    end select
  end function real_at

  subroutine store_integer(value, bytes, address)
    integer(int64), intent(in), target :: value
    integer(int64), intent(in) :: bytes, address
    call fortrt_copy_memory(address, transfer(c_loc(value), 0_int64), bytes)
  end subroutine store_integer

  !> The number in this text, which has the form that read_number knows
  subroutine store_real(text, bytes, address, ok)
    character(len=*), intent(in) :: text
    integer(int64), intent(in) :: bytes, address
    logical, intent(out) :: ok
    real(real32) :: short
    real(real64) :: value
    type(wide_number) :: wide
    integer(int64) :: first, second
    character(len=1) :: letters(len(text))
    integer :: i, behind
    if (bytes == 4) then
      call read_number(text, short, ok)
      if (.not. ok) then                             ! too large, as read_real has looked at the letters
        short = transfer(2139095040_int32, short)
        if (text(1:1) == '-') short = -short
        ok = .true.
      end if
      if (ok) call store_integer(int(transfer(short, 0_int32), int64), bytes, address)
      return
    end if
    if (bytes <= 8) then
      call read_number(text, value, ok)
      if (.not. ok) then
        value = transfer(9218868437227405312_int64, value)
        if (text(1:1) == '-') value = -value
        ok = .true.
      end if
      if (ok .and. bytes == 2) then
        call store_integer(int(half_bits(half_of_double(value)), int64), bytes, address)
      else if (ok) then
        call store_integer(transfer(value, 0_int64), bytes, address)
      end if
      return
    end if
    if (scan(text, '0123456789') == 0) then          ! Inf, NaN
      call read_number(text, value, ok)
      call unpack_short(8, transfer(value, 0_int64), wide)
    else
      do i = 1, len(text)
        letters(i) = text(i:i)
      end do
      i = 1
      if (letters(1) == '-' .or. letters(1) == '+') i = 2
      call read_wide(letters, i, size(letters), wide, behind)
      wide%is_negative = letters(1) == '-'
      ok = behind > size(letters)
    end if
    if (.not. ok) return
    call pack_wide(int(bytes), wide, first, second)
    call store_integer(first, 8_int64, address)
    call store_integer(second, 8_int64, address + 8)
  end subroutine store_real

  ! ------ Formats

  subroutine open_format()
    integer :: i
    i = 1
    do while (i < len(state(now)%format))
      if (state(now)%format(i:i) /= ' ') exit
      i = i + 1
    end do
    if (len(state(now)%format) == 0) then
      call set_format_error('Unexpected end of format string', 1)
    else if (state(now)%format(i:i) /= '(') then
      call set_format_error('Missing initial left parenthesis in format', i)
    end if
    state(now)%at = i + 1
    state(now)%depth = 0
    state(now)%revert_to = i + 1
    state(now)%revert_times = 1
    state(now)%repeats = 0
  end subroutine open_format

  subroutine set_format_error(message, at)           ! with the format and a mark below its character number at
    character(len=*), intent(in) :: message
    integer, intent(in) :: at
    call set_error(5006, message//achar(10)//state(now)%format//achar(10)//repeat(' ', max(at - 1, 0))//'^')
  end subroutine set_format_error

  !> The code of the present character of the format as a capital letter, behind all blanks. 0: the format has ended
  function here() result(code)
    integer :: code, at, length
    at = state(now)%at
    length = len(state(now)%format)
    code = 0
    do while (at <= length)
      code = iachar(state(now)%format(at:at))
      if (code /= 32) exit
      code = 0
      at = at + 1
    end do
    state(now)%at = at
    if (code >= 97 .and. code <= 122) code = code - 32
  end function here

  subroutine skip_blanks()                           ! before the present place is kept
    integer :: code
    code = here()
  end subroutine skip_blanks

  subroutine read_count(value)                       ! -1: no number
    integer, intent(out) :: value
    integer :: code
    value = -1
    code = here()
    do while (code >= 48 .and. code <= 57)
      value = 10*max(value, 0) + code - 48
      state(now)%at = state(now)%at + 1
      code = here()
    end do
  end subroutine read_count

  !> Goes on in the format until the descriptor of a value, does what stands before it. Without a value to come it ends there, at a
  !> colon or at the end of the format
  subroutine find_edit(has_value)
    logical, intent(in) :: has_value
    integer :: count, value, u
    character(len=1) :: letter
    logical :: is_negative
    u = state(now)%u
    do while (state(now)%status == 0)
      if (state(now)%repeats > 0) then
        if (has_value) state(now)%repeats = state(now)%repeats - 1
        return
      end if
      letter = achar(here())
      is_negative = letter == '-'
      if (letter == '+' .or. letter == '-') state(now)%at = state(now)%at + 1
      call read_count(count)
      if (is_negative) count = -count
      letter = achar(here())
      state(now)%at = state(now)%at + 1
      select case (letter)
      case (',')
      case ('*')                                     ! *( ... )
        call open_group(huge(1_int64))
        state(now)%at = state(now)%at + 1
      case ('(')
        call open_group(int(max(count, 1), int64))
      case (')')
        if (state(now)%depth > 0) then
          call end_group()
        else
          if (.not. has_value) return
          if (.not. state(now)%found_edit) then
            call set_error(5006, 'Insufficient data descriptors in format after reversion')
            return
          end if
          state(now)%found_edit = .false.
          if (.not. state(now)%has_dollar) call end_line()
          state(now)%at = state(now)%revert_to
          state(now)%repeats = 0
          if (state(now)%revert_times /= 1) then
            call open_group(state(now)%revert_times)
          end if
        end if
      case ('''', '"')
        call put_quoted(letter)
      case ('H')
        if (state(now)%operation == o_write) call put(state(now)%format(state(now)%at:state(now)%at + count - 1))
        state(now)%at = state(now)%at + count
      case ('X')
        if (unit(u)%is_utf8 .and. state(now)%operation == o_read) then
          call skip_characters(max(count, 1))
        else
          unit(u)%position = unit(u)%position + max(count, 1)
        end if
      case ('/')
        do value = 1, max(count, 1)
          if (.not. (has_value .or. state(now)%advances .or. unit(u)%has_line_end .or. unit(u)%length == 0) .and. &
              state(now)%operation == o_read) then
            call start_line(u)                       ! nothing is behind the last line, and nothing is wanted from there
          else if (state(now)%is_one_text .and. .not. has_value .and. state(now)%operation == o_read) then
            exit                                     ! as gfortran and flang
          else
            call end_line()
          end if
        end do
      case (':')
        if (.not. has_value) return
      case ('P')
        state(now)%mode%scale = count
      case ('T')
        letter = achar(here())
        if (letter == 'L' .or. letter == 'R') state(now)%at = state(now)%at + 1
        call read_count(value)
        if (letter == 'L') value = max(unit(u)%position - value, state(now)%left)
        if (letter == 'R') value = unit(u)%position + value
        if (letter /= 'L' .and. letter /= 'R') value = state(now)%left + value - 1
        unit(u)%position = value
      case ('S')
        state(now)%mode%has_plus = here() == iachar('P')
        if (here() == iachar('P') .or. here() == iachar('S')) state(now)%at = state(now)%at + 1
      case ('R')                                     ! RU, RD, RZ, RN, RC, RP
        state(now)%mode%rounding = achar(here())
        state(now)%at = state(now)%at + 1
      case ('L')
        if (here() == iachar('Z') .or. here() == iachar('P')) then   ! LZ, LZP, LZS
          state(now)%at = state(now)%at + 1
          state(now)%mode%zero = ' '
          if (here() == iachar('P') .or. here() == iachar('S')) then
            state(now)%mode%zero = achar(here())
            state(now)%at = state(now)%at + 1
          end if
        else
          call read_edit(letter, max(count, 1))
        end if
      case ('B')
        if (here() == iachar('N') .or. here() == iachar('Z')) then
          state(now)%mode%has_zeros = here() == iachar('Z')
          state(now)%at = state(now)%at + 1
        else
          call read_edit(letter, max(count, 1))
        end if
      case ('D')
        if (here() == iachar('C') .or. here() == iachar('P')) then
          state(now)%mode%has_comma = here() == iachar('C')
          state(now)%at = state(now)%at + 1
        else if (here() == iachar('T')) then               ! dt'text'(1, 2)
          call skip_defined(max(count, 1))
        else
          call read_edit(letter, max(count, 1))
        end if
      case ('E')
        if (here() == iachar('N') .or. here() == iachar('S') .or. here() == iachar('X')) then
          letter = achar(here())
          state(now)%at = state(now)%at + 1
        end if
        call read_edit(letter, max(count, 1))
      case ('I', 'O', 'Z', 'F', 'G', 'A')
        call read_edit(letter, max(count, 1))
      case ('$')                                     ! as with advance='no'
        state(now)%advances = .false.
        state(now)%has_dollar = .true.
      case default
        if (letter == achar(0)) call set_format_error('Unexpected end of format string', state(now)%at - 1)
        call set_format_error('Unexpected element '''//letter//''' in format', state(now)%at - 1)
      end select
    end do
  end subroutine find_edit

  subroutine open_group(times)                       ! behind (, or in front of it for *
    integer(int64), intent(in) :: times
    if (state(now)%depth == depth_limit) then
      call set_format_error('Too many parentheses in format', state(now)%at)
      return
    end if
    state(now)%depth = state(now)%depth + 1
    state(now)%group(state(now)%depth)%start = state(now)%at
    if (here() == iachar('(')) state(now)%group(state(now)%depth)%start = state(now)%at + 1
    state(now)%group(state(now)%depth)%rest = times
    if (state(now)%depth == 1) then
      state(now)%revert_to = state(now)%group(1)%start
      state(now)%revert_times = times
      if (times == 1) state(now)%revert_times = -1   ! a group all the same
    end if
  end subroutine open_group

  subroutine end_group()
    integer :: d
    d = state(now)%depth
    state(now)%group(d)%rest = state(now)%group(d)%rest - 1
    if (state(now)%group(d)%rest > 0) then
      state(now)%at = state(now)%group(d)%start
    else
      state(now)%depth = d - 1
    end if
  end subroutine end_group

  subroutine put_quoted(quote)
    character(len=1), intent(in) :: quote
    integer :: i
    i = state(now)%at
    do while (i <= len(state(now)%format))
      if (state(now)%format(i:i) == quote) then
        i = i + 1
        if (i > len(state(now)%format)) exit
        if (state(now)%format(i:i) /= quote) exit
      end if
      if (state(now)%operation == o_write) call put(state(now)%format(i:i))
      if (state(now)%operation == o_read) unit(state(now)%u)%position = unit(state(now)%u)%position + 1
      i = i + 1
    end do
    state(now)%at = i
  end subroutine put_quoted

  subroutine skip_defined(count)                     ! digits of the descriptor Y: where its text begins
    integer, intent(in) :: count
    character(len=1) :: letter, quote
    state(now)%at = state(now)%at + 1
    call skip_blanks()
    state(now)%edit = edit_record('Y', -1, state(now)%at, -1)
    state(now)%repeats = count
    state(now)%found_edit = .true.
    quote = achar(here())
    if (quote == '''' .or. quote == '"') then
      do                                             ! a doubled quote begins the next part
        state(now)%at = state(now)%at + 1
        letter = achar(here())
        if (letter == achar(0)) return
        if (letter /= quote) cycle
        state(now)%at = state(now)%at + 1
        if (here() /= iachar(quote)) exit
      end do
    end if
    if (here() /= iachar('(')) return
    do while (here() /= iachar(')') .and. here() /= 0)
      state(now)%at = state(now)%at + 1
    end do
    state(now)%at = state(now)%at + 1
  end subroutine skip_defined

  subroutine read_edit(letter, count)                ! width, digits and exponent
    character(len=1), intent(in) :: letter
    integer, intent(in) :: count
    type(edit_record) :: edit
    edit = edit_record(letter, -1, -1, -1)
    state(now)%has_dollar = .false.                  ! only one behind the last value counts
    call skip_blanks()
    state(now)%width_at = state(now)%at
    call read_count(edit%width)
    if (here() == iachar('.')) then
      state(now)%at = state(now)%at + 1
      call read_count(edit%digits)
      if (index('ENSXG', letter) > 0 .and. here() == iachar('E')) then
        state(now)%at = state(now)%at + 1
        call read_count(edit%exponent)
      end if
    end if
    state(now)%edit = edit
    state(now)%repeats = count
    state(now)%found_edit = .true.
  end subroutine read_edit

  subroutine edit_item(given, bytes, address)
    integer, intent(in) :: given
    integer(int64), intent(in) :: bytes, address
    type(edit_record) :: edit
    character(len=1) :: letter
    integer :: base
    call find_edit(.true.)
    if (state(now)%status /= 0) return
    edit = state(now)%edit
    base = given
    if (edit%letter == 'A' .and. base /= b_wide_text) base = b_character       ! old programs keep texts in numbers
    if (edit%letter == 'G' .and. edit%width == 0 .and. state(now)%operation == o_read) then
      call set_format_error('Zero width in format descriptor', state(now)%width_at)
      return
    else if (edit%letter == 'G') then
      select case (base)
      case (b_integer, b_unsigned)
        edit%letter = 'I'
        if (edit%width == 0) edit%digits = -1
        edit%digits = -1
      case (b_logical)
        edit%letter = 'L'
        if (edit%width <= 0) edit%width = 1
      case (b_character, b_wide_text)
        edit%letter = 'A'
        if (edit%width == 0) edit%width = -1
      end select
    end if
    letter = edit%letter
    if (state(now)%has_old_widths .and. edit%width < 0) call set_old_width(edit, bytes)
    if (letter == 'Y') then
      call set_error(5006, no_procedure)
      return
    end if
    if (letter == 'I' .and. base /= b_integer .and. base /= b_unsigned) then
      call set_type_error('INTEGER or UNSIGNED', base)
      return
    else if (index('FEDNSXG', letter) > 0 .and. base /= b_real) then
      call set_type_error('REAL', base)
      return
    else if (letter == 'G' .and. edit%width > 0 .and. edit%digits < 0) then
      call set_format_error('Period required in format', state(now)%at)
      return
    end if
    if (state(now)%operation == o_write) call write_field(edit, base, bytes, address)
    if (state(now)%operation == o_read) call read_field(edit, base, bytes, address)
  end subroutine edit_item

  !> A value without a procedure for dt is the first error, also at the end of the file
  subroutine find_missing_procedure()
    if (.not. state(now)%has_format .or. state(now)%is_list .or. state(now)%records /= 1) return
    if (state(now)%at /= state(now)%revert_to) return
    if (index(large_text(adjustl(state(now)%format(state(now)%at:))), 'DT') /= 1) return
    state(now)%status = 0
    call set_error(5006, no_procedure)
  end subroutine find_missing_procedure

  subroutine set_old_width(edit, bytes)              ! of DEC, as option -fdec-format-defaults of gfortran
    type(edit_record), intent(inout) :: edit
    integer(int64), intent(in) :: bytes
    integer, parameter :: whole(5) = [7, 7, 12, 23, 44], real_widths(3:5) = [15, 25, 42], digits(3:5) = [7, 16, 33]
    integer :: k
    k = min(64 - leadz(bytes), 5)       ! 1 for a byte, 5 for 16
    if (index('IBOZ', edit%letter) > 0) edit%width = whole(k)
    if (state(now)%has_least_widths .and. index('IBOZ', edit%letter) > 0) edit%width = 0
    if (index('FEDG', edit%letter) == 0 .or. k < 3) return
    edit%width = real_widths(k)
    edit%digits = digits(k)
  end subroutine set_old_width

  subroutine set_type_error(wanted, base)
    character(len=*), intent(in) :: wanted
    integer, intent(in) :: base
    character(len=20) :: text
    character(len=9) :: name
    integer :: n
    call write_number(int(state(now)%values, int64), text, n)
    name = 'INTEGER'
    if (base == b_unsigned) name = 'UNSIGNED'
    if (base == b_real) name = 'REAL'
    if (base == b_logical) name = 'LOGICAL'
    if (base == b_character .or. base == b_wide_text) name = 'CHARACTER'
    call set_format_error('Expected '//wanted//' for item '//text(1:n)//' in formatted transfer, got '//trim(name), &
                          state(now)%at - 1)
  end subroutine set_type_error

  subroutine write_field(edit, base, bytes, address)
    type(edit_record), intent(in) :: edit
    integer, intent(in) :: base
    integer(int64), intent(in) :: bytes, address
    integer :: n, i
    select case (edit%letter)
    case ('A')
      n = int(bytes)
      if (base == b_wide_text) n = n/4
      do i = 1, edit%width - n
        call put(' ')
      end do
      if (edit%width >= 0) n = min(n, edit%width)
      if (base == b_wide_text) call put_wide_text(address, 4_int64*n)
      if (base /= b_wide_text) call put_usual_text(address, int(n, int64))
      return
    case ('L')
      do i = 1, edit%width - 1
        call put(' ')
      end do
      if (integer_at(address, min(bytes, 8_int64)) /= 0) call put('T')
      if (integer_at(address, min(bytes, 8_int64)) == 0) call put('F')
      return
    case ('I')
      call put_whole_number(base, bytes, address, edit, n)
    case ('B')
      call put_bits(high_bits_at(address, bytes), bits_at(address, bytes), 1, edit, field, n)
    case ('O')
      call put_bits(high_bits_at(address, bytes), bits_at(address, bytes), 3, edit, field, n)
    case ('Z')
      call put_bits(high_bits_at(address, bytes), bits_at(address, bytes), 4, edit, field, n)
    case default
      if (base /= b_real) return
      ! With kP and d digits there have to be digits in front of the point or behind it
      if ((edit%letter == 'E' .or. edit%letter == 'D' .or. (edit%letter == 'G' .and. edit%digits == 0 .and. edit%width > 0)) &
          .and. edit%digits >= 0) then
        if ((state(now)%mode%scale <= -edit%digits .or. state(now)%mode%scale >= edit%digits + 2) .and. &
            is_finite(address, bytes)) then
          call set_error(5006, 'Scale factor out of range in format specifier ''E'' or ''D''')
          return
        end if
      end if
      call put_real(real_at(address, bytes), edit, state(now)%mode, field, n)
    end select
    call put(field(1:n))
  end subroutine write_field

  function is_finite(address, bytes) result(answer)  ! a real number
    integer(int64), intent(in) :: address, bytes
    logical :: answer
    select case (bytes)
    case (2)
      answer = iand(ishft(bits_at(address, bytes), -10), 31_int64) /= 31
    case (4)
      answer = iand(ishft(bits_at(address, bytes), -23), 255_int64) /= 255
    case (8)
      answer = iand(ishft(bits_at(address, bytes), -52), 2047_int64) /= 2047
    case (10)
      answer = iand(high_bits_at(address, bytes), 32767_int64) /= 32767
    case default
      answer = iand(ishft(high_bits_at(address, bytes), -48), 32767_int64) /= 32767
    end select
  end function is_finite

  subroutine put_whole_number(base, bytes, address, edit, n)
    integer, intent(in) :: base
    integer(int64), intent(in) :: bytes, address
    type(edit_record), intent(in) :: edit
    integer, intent(out) :: n
    if (base == b_unsigned) then
      call put_unsigned(high_bits_at(address, bytes), bits_at(address, bytes), edit, state(now)%mode, field, n)
    else if (bytes == 16) then
      call put_long(integer_at(address + 8, 8_int64), integer_at(address, 8_int64), edit, state(now)%mode, field, n)
    else
      call put_integer(integer_at(address, bytes), edit, state(now)%mode, field, n)
    end if
  end subroutine put_whole_number

  !> The next characters of the record, with blanks if it is too short. n = -1: it is, and the value stays as it is
  subroutine take_field(width, n)
    integer, intent(in) :: width
    integer, intent(out) :: n
    integer :: u, i, p, behind
    character(len=1) :: comma
    u = state(now)%u
    n = min(max(width, 0), len(field))
    p = unit(u)%position
    behind = p + n
    if (unit(u)%access /= a_direct) then             ! a comma ends a field, as in old programs
      comma = ','
      if (state(now)%mode%has_comma) comma = ';'
      do i = p + 1, min(p + n, unit(u)%length)
        if (unit(u)%line(i:i) /= comma) cycle
        n = i - p - 1
        behind = i
        exit
      end do
    end if
    if (p + n > unit(u)%length) then
      if (is_too_short()) then
        n = -1
        return
      end if
      behind = max(p, unit(u)%length)
    end if
    state(now)%size = state(now)%size + min(n, max(unit(u)%length - p, 0))
    do i = 1, n
      field(i:i) = ' '
      if (p + i <= unit(u)%length) field(i:i) = unit(u)%line(p + i:p + i)
    end do
    unit(u)%position = behind
  end subroutine take_field

  !> The record ends in a field. With pad='yes' blanks follow, and it is an error only for advance='no'
  function is_too_short() result(answer)
    logical :: answer
    integer :: u
    u = state(now)%u
    answer = .not. state(now)%has_pad
    if (unit(u)%access == a_stream .and. .not. unit(u)%has_line_end .and. unit(u)%position >= unit(u)%length) then
      call set_error(-1, 'End of file')
      unit(u)%is_behind_end = .true.
      answer = .true.
    end if
    if (answer .and. state(now)%advances .and. .not. unit(u)%has_line_end) call set_error(-1, 'End of file')
    if (answer .or. .not. state(now)%advances) call set_error(-2, 'End of record')
  end function is_too_short

  function has_text_behind() result(answer)          ! gfortran reads a character variable without the blanks at its end
    logical :: answer
    integer :: u, i
    u = state(now)%u
    answer = .false.
    do i = unit(u)%position + 1, unit(u)%length
      if (unit(u)%line(i:i) /= ' ') answer = .true.
    end do
  end function has_text_behind

  function item_width(most) result(width)            ! blanks and what stands behind them up to a blank or comma
    integer, intent(in) :: most
    integer :: width, u, p
    u = state(now)%u
    p = unit(u)%position
    width = 0
    do while (width < most .and. p + width < unit(u)%length)
      if (unit(u)%line(p + width + 1:p + width + 1) /= ' ') exit
      width = width + 1
    end do
    do while (width < most .and. p + width < unit(u)%length)
      if (index(' ,;/', unit(u)%line(p + width + 1:p + width + 1)) > 0) exit
      width = width + 1
    end do
    width = max(width, 1)
  end function item_width

  subroutine read_field(edit, base, bytes, address)
    type(edit_record), intent(in) :: edit
    integer, intent(in) :: base
    integer(int64), intent(in) :: bytes, address
    integer(int64) :: value, high
    integer :: n, width, i, u, p
    logical :: ok
    if (edit%width == 0 .and. .not. (state(now)%has_least_widths .and. index('IBOZ', edit%letter) > 0)) then
      if (index('IBOZ', edit%letter) > 0) call set_format_error('Positive integer required in format', state(now)%width_at)
      if (edit%letter /= 'L') call set_format_error('Zero width in format descriptor', state(now)%width_at)
      if (state(now)%status /= 0) return
    end if
    if (edit%letter == 'A' .and. (base == b_wide_text .or. unit(state(now)%u)%is_utf8)) then
      call read_characters(edit%width, base, bytes, address)
      return
    else if (edit%letter == 'A') then
      u = state(now)%u
      p = unit(u)%position
      width = edit%width
      if (width < 0) width = int(bytes)
      if (p + width > unit(u)%length) then
        if (is_too_short()) return
        width = max(unit(u)%length - p, 0)
      end if
      state(now)%size = state(now)%size + min(width, max(unit(u)%length - p, 0))
      call fill_memory(address, bytes)
      n = max(width - int(bytes), 0)                 ! the last characters of a field that is too wide
      i = min(width - n, unit(u)%length - p - n)
      if (i > 0) call fortrt_copy_memory(address, address_of(unit(u)%line) + p + n, int(i, int64))
      unit(u)%position = min(p + width, max(p, unit(u)%length))
      return
    end if
    width = edit%width
    if (width <= 0) width = max(min(unit(state(now)%u)%length - unit(state(now)%u)%position, 40), 1)
    if (edit%width <= 0 .and. edit%letter == 'L') width = 1
    if (edit%width == 0) width = item_width(width)
    call take_field(width, n)
    if (n < 0) return
    select case (edit%letter)
    case ('L')
      call read_logical(field(1:n), value, ok)
      if (ok) call store_integer(value, min(bytes, 8_int64), address)
    case ('B', 'O', 'Z')
      call read_bits(field(1:n), edit%letter, high, value, ok)
      if (ok) call store_integer(value, min(bytes, 8_int64), address)
      if (ok .and. bytes > 8) call store_integer(high, bytes - 8, address + 8)
    case ('I')
      ok = .false.
      if (n > 0) ok = field(n:n) == ' '
      if (ok .and. state(now)%is_internal) ok = has_text_behind()
      call close_blanks(n)
      if (n == 1 .and. ok) then                      ! a sign with blanks behind it is 0 for gfortran
        if (field(1:1) == '-' .or. field(1:1) == '+') field(1:1) = '0'
      end if
      if (n == 0) then
        n = 1
        field(1:1) = '0'
      end if
      if (base == b_unsigned) call read_unsigned(field(1:n), bytes, address, ok)
      if (base /= b_unsigned) call read_whole_number(field(1:n), bytes, address, ok)
    case default
      call close_blanks(n)
      call read_real(n, edit%digits, base, bytes, address, ok)
    end select
    if (ok) return
    select case (edit%letter)                        ! the messages of gfortran
    case ('L')
      call set_error(5010, 'Bad value on logical read')
    case ('I')
      if (verify(field(1:n), ' +-0123456789') == 0 .and. scan(field(1:n), '0123456789') > 0) &
        call set_error(5011, 'Value overflowed during integer read')
      call set_error(5010, 'Bad value during integer read')
    case ('B', 'O', 'Z')
      call set_error(5010, 'Bad value during integer read')
    case default
      call set_error(5010, 'Bad value during floating point read')
    end select
  end subroutine read_field

  !> The last characters of a field, each one with 1 or 4 bytes in the value
  subroutine read_characters(given, base, bytes, address)
    integer, intent(in) :: given, base
    integer(int64), intent(in) :: bytes, address
    integer(int64) :: code, step
    integer :: count, width, i, u, p
    u = state(now)%u
    p = unit(u)%position
    step = 1
    if (base == b_wide_text) step = 4
    count = int(bytes/step)
    width = given
    if (width < 0) width = count
    call fill_text(address, bytes, step)
    do i = 1, width
      if (p >= unit(u)%length) then
        if (is_too_short()) return
        exit
      end if
      call next_code(p, code)
      state(now)%size = state(now)%size + 1
      if (i > width - count) call store_code(address, step, int(i - max(width - count, 0) - 1, int64), code)
    end do
    unit(u)%position = p
  end subroutine read_characters

  subroutine skip_characters(count)
    integer, intent(in) :: count
    integer :: u, i, p
    integer(int64) :: code
    u = state(now)%u
    p = unit(u)%position
    do i = 1, count
      if (p < unit(u)%length) then
        call next_code(p, code)
      else
        p = p + 1
      end if
    end do
    unit(u)%position = p
  end subroutine skip_characters

  subroutine store_code(address, step, i, code)      ! step: bytes of a character
    integer(int64), intent(in) :: address, step, i, code
    integer(int64) :: value
    value = code
    if (step == 1 .and. code > 255) value = 63
    call store_integer(value, step, address + i*step)
  end subroutine store_code

  subroutine fill_text(address, bytes, step)
    integer(int64), intent(in) :: address, bytes, step
    integer(int64) :: i
    do i = 0, bytes/step - 1
      call store_code(address, step, i, 32_int64)
    end do
  end subroutine fill_text

  !> A value of a list
  subroutine store_wide_text(text, address, bytes)
    character(len=*), intent(in) :: text
    integer(int64), intent(in) :: address, bytes
    integer(int64) :: i
    integer :: at, code, count
    call fill_text(address, bytes, 4_int64)
    at = 1
    do i = 0, bytes/4 - 1
      if (at > len(text)) exit
      code = ichar(text(at:at))
      count = 1
      if (unit(state(now)%u)%is_utf8) call decode(text, at, code, count)
      if (count == 0) then
        call set_error(5011, 'Invalid UTF-8 encoding')
        return
      end if
      call store_code(address, 4_int64, i, int(code, int64))
      at = at + count
    end do
  end subroutine store_wide_text

  subroutine fill_memory(address, bytes)             ! with blanks
    integer(int64), intent(in) :: address, bytes
    character(len=1), target :: blank
    integer(int64) :: i
    blank = ' '
    do i = 0, bytes - 1
      call fortrt_copy_memory(address + i, transfer(c_loc(blank), 0_int64), 1_int64)
    end do
  end subroutine fill_memory

  subroutine close_blanks(n)                         ! blanks inside a number vanish or are zeros
    integer, intent(inout) :: n
    integer :: i, count
    count = 0
    do i = 1, n
      if (field(i:i) == ' ' .and. .not. (state(now)%mode%has_zeros .and. count > 0)) cycle
      if (field(i:i) == ' ') then                    ! behind the letter of an exponent or a sign
        if (scan(field(count:count), 'EDQedq+-') > 0) cycle
      end if
      count = count + 1
      field(count:count) = field(i:i)
      if (field(count:count) == ' ') field(count:count) = '0'
    end do
    n = count
  end subroutine close_blanks

  subroutine read_whole_number(text, bytes, address, ok)
    character(len=*), intent(in) :: text
    integer(int64), intent(in) :: bytes, address
    logical, intent(out) :: ok
    integer(int64) :: value
    if (bytes == 16) then
      call read_long(text, address, ok)
      return
    end if
    call read_number(text, value, ok)
    if (ok .and. bytes < 8) ok = value < ishft(1_int64, 8*int(bytes) - 1) .and. value >= -ishft(1_int64, 8*int(bytes) - 1)
    if (ok) call store_integer(value, bytes, address)
  end subroutine read_whole_number

  subroutine read_long(text, address, ok)            ! an integer with 128 bits
    character(len=*), intent(in) :: text
    integer(int64), intent(in) :: address
    logical, intent(out) :: ok
    integer(int64) :: part(4)
    logical :: is_negative
    call read_parts(text, part, is_negative, ok)
    if (.not. ok) return
    if (is_negative) ok = part(4) >= 2147483648_int64 .or. all(part == 0)
    if (.not. is_negative) ok = part(4) < 2147483648_int64
    if (.not. ok) return
    call store_integer(ior(ishft(part(2), 32), part(1)), 8_int64, address)
    call store_integer(ior(ishft(part(4), 32), part(3)), 8_int64, address + 8)
  end subroutine read_long

  !> Negative numbers become 2**bits - n, as with gfortran
  subroutine read_unsigned(text, bytes, address, ok)
    character(len=*), intent(in) :: text
    integer(int64), intent(in) :: bytes, address
    logical, intent(out) :: ok
    integer(int64) :: part(4), low, high
    logical :: is_negative
    call read_parts(text, part, is_negative, ok)
    if (.not. ok) return
    low = ior(ishft(part(2), 32), part(1))
    high = ior(ishft(part(4), 32), part(3))
    if (.not. is_negative) then
      if (bytes < 16) ok = high == 0
      if (bytes < 8 .and. ok) ok = ishft(low, -8*int(bytes)) == 0
    end if
    if (.not. ok) return
    call store_integer(low, min(bytes, 8_int64), address)
    if (bytes > 8) call store_integer(high, 8_int64, address + 8)
  end subroutine read_unsigned

  subroutine read_parts(text, part, is_negative, ok)
    character(len=*), intent(in) :: text
    integer(int64), intent(out) :: part(4)           ! 32 bits each
    logical, intent(out) :: is_negative, ok
    integer(int64) :: rest
    integer :: i, k, first, last
    is_negative = .false.
    part = 0
    first = verify(text, ' ')
    last = len_trim(text)
    ok = first > 0
    if (.not. ok) return
    if (scan(text(first:first), '+-') > 0) first = first + 1
    ok = first <= last
    part = 0
    do i = first, last
      rest = iachar(text(i:i)) - iachar('0')
      if (rest < 0 .or. rest > 9) ok = .false.
      do k = 1, 4
        rest = rest + 10*part(k)
        part(k) = iand(rest, 4294967295_int64)
        rest = ishft(rest, -32)
      end do
      if (rest /= 0) ok = .false.
    end do
    if (.not. ok) return
    is_negative = text(max(first - 1, 1):max(first - 1, 1)) == '-'
    if (is_negative) then
      rest = 1
      do k = 1, 4
        rest = rest + 4294967295_int64 - part(k)
        part(k) = iand(rest, 4294967295_int64)
        rest = ishft(rest, -32)
      end do
    end if
  end subroutine read_parts

  subroutine read_logical(text, value, ok)
    character(len=*), intent(in) :: text
    integer(int64), intent(out) :: value
    logical, intent(out) :: ok
    character(len=1) :: letter
    integer :: i
    value = 0
    i = 1
    do while (i < len(text))
      if (text(i:i) /= ' ') exit
      i = i + 1
    end do
    letter = large(text(i:i))
    if (letter == '.' .and. i < len(text)) letter = large(text(i + 1:i + 1))
    if (letter == 'T') value = 1
    ok = letter == 'T' .or. letter == 'F'
  end subroutine read_logical

  subroutine read_bits(text, letter, high, value, ok)
    character(len=*), intent(in) :: text
    character(len=1), intent(in) :: letter
    integer(int64), intent(out) :: high, value
    logical, intent(out) :: ok
    integer :: i, bits, d
    bits = 4
    if (letter == 'O') bits = 3
    if (letter == 'B') bits = 1
    value = 0
    high = 0
    ok = .true.
    do i = 1, len(text)
      if (text(i:i) == ' ' .and. .not. state(now)%mode%has_zeros) cycle
      d = max(index('0123456789ABCDEF', large(text(i:i))) - 1, merge(0, -1, text(i:i) == ' '))
      if (d < 0 .or. d >= ishft(1, bits)) ok = .false.
      high = ior(ishft(high, bits), ishft(value, bits - 64))
      value = ior(ishft(value, bits), int(max(d, 0), int64))
    end do
  end subroutine read_bits

  !> The number in field(1:n): 1.5, 15 with digits behind an implied point, 1+5, 1d5
  !> A sign, digits and perhaps a point and an exponent with one to four digits. can_miss_*: the number needs it otherwise
  pure function is_plain_number(text, can_miss_point, can_miss_exponent) result(answer)
    character(len=*), intent(in) :: text
    logical, intent(in) :: can_miss_point, can_miss_exponent
    logical :: answer, has_point
    integer :: i, first, digits
    answer = .false.
    has_point = .false.
    digits = 0
    first = 1
    if (text(1:1) == '-' .or. text(1:1) == '+') first = 2
    do i = first, len(text)
      if (text(i:i) >= '0' .and. text(i:i) <= '9') then
        digits = digits + 1
      else if (text(i:i) == '.' .and. .not. has_point) then
        has_point = .true.
      else
        exit
      end if
    end do
    if (digits == 0 .or. .not. (has_point .or. can_miss_point)) return
    if (i > len(text)) then
      answer = can_miss_exponent
      return
    end if
    if (text(i:i) /= 'E' .and. text(i:i) /= 'e') return
    if (i == len(text)) return
    i = i + 1
    if (text(i:i) == '-' .or. text(i:i) == '+') i = i + 1
    digits = len(text) - i + 1
    if (digits < 1 .or. digits > 4) return
    do i = i, len(text)
      if (text(i:i) < '0' .or. text(i:i) > '9') return
    end do
    answer = .true.
  end function is_plain_number

  subroutine read_real(n, places, base, bytes, address, ok)
    integer, intent(in) :: n, places, base
    integer(int64), intent(in) :: bytes, address
    logical, intent(out) :: ok
    character(len=long_limit + 20) :: text
    character(len=1) :: letter
    integer :: i, k, exponent, sign
    logical :: has_point, has_exponent
    if (base /= b_real) then
      ok = .false.
      return
    end if
    ok = .true.
    if (n == 0) then
      call store_real('0', bytes, address, ok)
      return
    end if
    if (is_plain_number(field(1:n), places <= 0, state(now)%mode%scale == 0) .and. .not. state(now)%mode%has_comma) then
      call store_real(field(1:n), bytes, address, ok)
      return
    end if
    has_point = .false.
    has_exponent = .false.
    k = 0
    i = 1
    do while (i <= n)
      letter = large(field(i:i))
      if (state(now)%mode%has_comma .and. state(now)%is_list .and. letter == '.') ok = .false.
      if (state(now)%mode%has_comma .and. letter == ',') letter = '.'
      if (letter == '.') then
        if (has_point) ok = .false.
        has_point = .true.
      end if
      if (letter == 'I' .or. letter == 'N') then     ! Inf, NaN
        k = index(field(1:n), '(') - 1               ! NaN(0x33)
        if (k < 1) then
          k = n
        else if (field(n:n) /= ')') then
          ok = .false.
        end if
        text = large_text(field(1:k))
        i = 1
        if (scan(text(1:1), '+-') > 0) i = 2
        if (text(i:) /= 'INF' .and. text(i:) /= 'INFINITY' .and. text(i:) /= 'NAN') ok = .false.
        if (.not. ok) return
        call store_real(field(1:k), bytes, address, ok)
        return
      end if
      if (index('EDQ', letter) > 0 .or. (index('+-', letter) > 0 .and. i > 1)) then
        has_exponent = .true.
        exit
      end if
      if (scan(letter, '0123456789.+-') == 0) ok = .false.
      k = k + 1
      text(k:k) = letter
      i = i + 1
    end do
    if (scan(field(1:n), '0123456789') == 0 .and. (state(now)%is_list .or. scan(field(1:n), '.') == 0 .and. n > 1)) ok = .false.
    if (n == 1 .and. field(1:1) == '-') text(1:1) = '+'      ! a sign alone is zero
    if (.not. ok) return
    if (verify(text(1:k), '+-.') == 0) then          ! a point alone is zero
      k = k + 1
      text(k:k) = '0'
    end if
    exponent = 0
    if (has_exponent) then
      sign = 1
      if (index('EDQ', letter) > 0) i = i + 1
      if (i <= n) then
        if (field(i:i) == '-') sign = -1
        if (field(i:i) == '-' .or. field(i:i) == '+') i = i + 1
      end if
      ok = i <= n .or. (state(now)%has_old_widths .and. index('EDQ', letter) > 0)      ! 8e is 8e0 for DEC
      do i = i, n
        if (index('0123456789', field(i:i)) == 0) ok = .false.
        if (exponent < 100000) exponent = 10*exponent + iachar(field(i:i)) - iachar('0')
      end do
      if (exponent > 9999 .and. .not. state(now)%is_list) ok = .false.
      exponent = sign*exponent
    else
      exponent = -state(now)%mode%scale
    end if
    if (.not. has_point) exponent = exponent - max(places, 0)
    text(k + 1:k + 1) = 'e'
    call write_number(int(exponent, int64), text(k + 2:), i)
    k = k + 1 + i
    if (ok) call store_real(text(1:k), bytes, address, ok)
  end subroutine read_real

  ! ------ Lists: format *

  subroutine write_list_item(base, bytes, address)
    integer, intent(in) :: base
    integer(int64), intent(in) :: bytes, address
    character(:), allocatable :: item
    integer :: u, first
    u = state(now)%u
    first = unit(u)%length
    call put_list_item(base, bytes, address)
    if (.not. state(now)%is_internal .or. state(now)%is_wide .or. state(now)%is_group .or. first == 0) return
    if (unit(u)%length <= state(now)%element_bytes .or. state(now)%element + 1 >= state(now)%elements) return
    item = unit(u)%line(first + 1:unit(u)%length)    ! it begins the next element
    unit(u)%length = first
    call end_line()
    if (item(1:1) /= ' ') call put(' ')
    call put(item)
  end subroutine write_list_item

  subroutine put_list_item(base, bytes, address)
    integer, intent(in) :: base
    integer(int64), intent(in) :: bytes, address
    type(edit_record) :: edit
    integer :: n, width
    logical :: is_plain_text
    is_plain_text = (base == b_character .or. base == b_wide_text) .and. state(now)%delimiter == ' '
    if (.not. (is_plain_text .and. state(now)%is_behind_text) .and. .not. state(now)%is_group) call put(' ')
    state(now)%is_behind_text = is_plain_text
    select case (base)
    case (b_character)
      if (is_plain_text) call put_usual_text(address, bytes)
      if (.not. is_plain_text) call put_delimited(bytes, address, 1_int64)
      return
    case (b_wide_text)
      if (is_plain_text) call put_wide_text(address, bytes)
      if (.not. is_plain_text) call put_delimited(bytes, address, 4_int64)
      return
    case (b_logical)
      if (integer_at(address, bytes) /= 0) call put('T')
      if (integer_at(address, bytes) == 0) call put('F')
      return
    case (b_integer, b_unsigned)
      width = 11
      if (bytes == 1) width = 4
      if (bytes == 2) width = 6
      if (bytes == 8) width = 20
      if (bytes == 16) width = 40
      edit = edit_record('I', width, -1, -1)
      call put_whole_number(base, bytes, address, edit, n)
    case (b_real)
      call put_list_real(real_at(address, bytes), list_width(bytes), state(now)%mode, field, n)
    case default
      call put_list_complex(bytes, address, n)
    end select
    if (state(now)%is_group .and. (base /= b_real .or. state(now)%is_repeated)) field(1:n) = adjustl(field(1:n))
    if (state(now)%is_group .and. base == b_complex) n = len_trim(field(1:n))
    call put(field(1:n))
  end subroutine put_list_item

  function list_width(bytes) result(width)           ! of a real number
    integer(int64), intent(in) :: bytes
    integer :: width
    width = 7 + 9*int(max(bytes, 4_int64))/4
    if (bytes == 10) width = 30
    if (bytes == 16) width = 45
  end function list_width

  subroutine put_delimited(bytes, address, step)     ! 'it''s'. step: bytes of a character
    integer(int64), intent(in) :: bytes, address, step
    integer(int64) :: i
    call put(state(now)%delimiter)
    do i = 0, bytes - 1, step
      if (step == 1) call put_usual_text(address + i, step)
      if (step == 4) call put_wide_text(address + i, step)
      if (integer_at(address + i, step) == ichar(state(now)%delimiter)) call put(state(now)%delimiter)
    end do
    call put(state(now)%delimiter)
  end subroutine put_delimited

  subroutine put_list_complex(bytes, address, n)
    integer(int64), intent(in) :: bytes, address
    integer, intent(out) :: n
    character(len=80) :: first, second
    character(len=1) :: separator
    integer :: a, b, width, i
    separator = ','
    if (state(now)%mode%has_comma) separator = ';'
    call put_list_real(real_at(address, bytes/2), -1, state(now)%mode, first, a)
    call put_list_real(real_at(second_part(bytes, address), bytes/2), -1, state(now)%mode, second, b)
    if (index(first(1:a), 'Inf') > 0) a = index(first(1:a), 'Inf') + 2      ! Infinity stands only alone
    if (index(second(1:b), 'Inf') > 0) b = index(second(1:b), 'Inf') + 2
    width = 2*list_width(bytes/2) + 3
    n = max(width, a + b + 3)
    do i = 1, n
      field(i:i) = ' '
    end do
    field(n - a - b - 2:n) = '('//first(1:a)//separator//second(1:b)//')'
  end subroutine put_list_complex

  ! Reading. The position is that of the next character. A value ends in front of its separator, which the next one reads

  function next_letter() result(letter)              ! a line feed at the end of the record
    character(len=1) :: letter
    letter = letter_behind(0)
  end function next_letter

  function letter_behind(distance) result(letter)
    integer, intent(in) :: distance
    character(len=1) :: letter
    integer :: u, i
    u = state(now)%u
    i = unit(u)%position + distance + 1
    letter = achar(10)
    if (i > unit(u)%length) return
    letter = unit(u)%line(i:i)
    if (letter == achar(9) .or. letter == achar(10) .or. letter == achar(13)) letter = ' '      ! also in a text
  end function letter_behind

  subroutine step()
    unit(state(now)%u)%position = unit(state(now)%u)%position + 1
  end subroutine step

  subroutine skip_to_value()                         ! over blanks and ends of records
    do while (state(now)%status == 0)
      if (next_letter() == achar(10) .or. (state(now)%is_group .and. next_letter() == '!')) then
        call next_line()
      else if (next_letter() == ' ') then
        call step()
      else
        return
      end if
    end do
  end subroutine skip_to_value

  subroutine join_next_line()                        ! behind the present one, at the same position
    character(len=:), allocatable :: text
    integer :: u, position
    u = state(now)%u
    position = unit(u)%position
    text = unit(u)%line(1:unit(u)%length)//' '
    call next_line()
    if (state(now)%status /= 0) return
    text = text//unit(u)%line(1:unit(u)%length)
    call start_line(u)
    call put(text)
    unit(u)%position = position
  end subroutine join_next_line

  function is_separator(letter) result(answer)
    character(len=1), intent(in) :: letter
    logical :: answer
    answer = letter == ' ' .or. letter == achar(10) .or. letter == '/' .or. &
             is_comma(letter) .or. (letter == '!' .and. state(now)%is_group)
  end function is_separator

  function is_comma(letter) result(answer)
    character(len=1), intent(in) :: letter
    logical :: answer
    answer = letter == ','
    if (state(now)%mode%has_comma) answer = letter == ';'
  end function is_comma

  subroutine read_value(base)                        ! into value, is_null if there is none
    integer, intent(in) :: base
    character(len=1) :: letter
    integer :: count, digits, before
    if (state(now)%is_done) return
    if (state(now)%value_repeats > 0) then
      state(now)%value_repeats = state(now)%value_repeats - 1
      return
    end if
    state(now)%is_null = .false.
    call skip_to_value()
    if (state(now)%status /= 0) return
    if (state(now)%values > 1 .and. is_comma(next_letter()) .and. .not. state(now)%has_comma) then
      call step()
      call skip_to_value()
      if (state(now)%status /= 0) return
    else if (state(now)%values == 1 .and. state(now)%records > 1 .and. is_comma(next_letter()) .and. &
             .not. state(now)%is_group) then
      call step()                                    ! as gfortran: a null value cannot begin behind an empty record
      call skip_to_value()
      if (state(now)%status /= 0) return
    end if
    state(now)%has_comma = .false.
    if (next_letter() == '/') then
      state(now)%is_done = .true.
      state(now)%is_null = .true.
      return
    end if
    if (is_comma(next_letter())) then
      call step()
      state(now)%has_comma = .true.                  ! the one in front of the next value
      state(now)%is_null = .true.
      return
    end if
    ! 3*2.5
    before = unit(state(now)%u)%position
    count = 0
    digits = 0
    do
      letter = next_letter()
      if (letter < '0' .or. letter > '9' .or. digits == 9) exit
      count = 10*count + iachar(letter) - iachar('0')
      digits = digits + 1
      call step()
    end do
    if (letter == '*' .and. digits > 0) then
      if (count == 0) then
        call set_repeat_error('Zero')
        return
      end if
      call step()
      state(now)%value_repeats = count - 1
      if (is_separator(next_letter())) then
        state(now)%is_null = .true.
        return
      end if
    else
      if (digits > 0 .and. (base == b_logical .or. base == b_complex)) then
        call set_repeat_error('Bad')
        return
      end if
      unit(state(now)%u)%position = before
    end if
    letter = next_letter()
    state(now)%value = ''
    if (base == b_character .and. (letter == '''' .or. letter == '"')) then
      call read_quoted(letter)
    else if (base == b_complex .and. letter == '(') then
      call read_until(')')
      if (.not. is_separator(next_letter())) state(now)%value = ''
    else if (base == b_character .and. state(now)%is_group) then
      call set_error(5010, 'Missing quote while reading item 1')
    else
      call take_letters(unit(state(now)%u)%line, unit(state(now)%u)%length, unit(state(now)%u)%position)
    end if
  end subroutine read_value

  subroutine take_letters(line, length, position)    ! up to the next separator into value
    character(len=*), intent(in) :: line
    integer, intent(in) :: length
    integer, intent(inout) :: position
    character(len=1) :: letter, comma
    integer :: i
    logical :: is_group
    comma = ','
    if (state(now)%mode%has_comma) comma = ';'
    is_group = state(now)%is_group
    do i = position + 1, length
      letter = line(i:i)
      if (letter == ' ' .or. letter == comma .or. letter == '/' .or. letter == achar(10) .or. letter == achar(9) .or. &
          letter == achar(13) .or. (letter == '!' .and. is_group)) exit
    end do
    state(now)%value = line(position + 1:i - 1)
    position = i - 1
  end subroutine take_letters

  subroutine set_repeat_error(kind)                  ! of 3*2.5
    character(len=*), intent(in) :: kind
    character(len=20) :: text
    integer :: n
    call write_number(int(state(now)%list_items, int64), text, n)
    call set_error(5010, kind//' repeat count in item '//text(1:n)//' of list input')
  end subroutine set_repeat_error

  subroutine read_quoted(quote)
    character(len=1), intent(in) :: quote
    call step()
    do while (state(now)%status == 0)
      if (next_letter() == achar(10)) then
        call next_line()
        cycle
      end if
      if (next_letter() == quote) then
        call step()
        if (next_letter() /= quote) return
      end if
      state(now)%value = state(now)%value//unit(state(now)%u)%line(unit(state(now)%u)%position + 1: &
                                                                 unit(state(now)%u)%position + 1)
      call step()
    end do
  end subroutine read_quoted

  subroutine read_until(last)                        ! without blanks
    character(len=1), intent(in) :: last
    character(len=1) :: letter, before
    logical :: has_gap, is_wrong                     ! a number cannot go on behind a blank or in the next record
    integer :: depth                                 ! of (nan(0x1), 2)
    depth = 0
    before = '('
    has_gap = .false.
    is_wrong = .false.
    do while (state(now)%status == 0)
      letter = next_letter()
      if (letter == achar(10) .or. letter == ' ') then
        has_gap = before /= '(' .and. .not. is_comma(before)
        if (letter == achar(10)) call next_line()
        if (letter == ' ') call step()
        cycle
      end if
      call step()
      if (has_gap .and. letter /= last .and. .not. is_comma(letter)) is_wrong = .true.
      has_gap = .false.
      before = letter
      state(now)%value = state(now)%value//letter
      if (letter == '(') depth = depth + 1
      if (letter == last .and. depth <= 1) exit
      if (letter == last) depth = depth - 1
    end do
    if (is_wrong) state(now)%value = ''
  end subroutine read_until

  subroutine read_list_item(base, bytes, address)
    integer, intent(in) :: base
    integer(int64), intent(in) :: bytes, address
    integer(int64) :: value
    integer :: n, i, middle
    logical :: ok
    character(len=20) :: text
    character(len=1) :: separator
    state(now)%list_items = state(now)%list_items + 1
    if (base == b_wide_text) call read_value(b_character)
    if (base /= b_wide_text) call read_value(base)
    if (state(now)%status /= 0 .or. state(now)%is_null) return
    n = min(len(state(now)%value), len(field))
    ok = .true.
    select case (base)
    case (b_character)
      call fill_memory(address, bytes)
      call fortrt_copy_memory(address, address_of(state(now)%value), min(len(state(now)%value, int64), bytes))
    case (b_wide_text)
      call store_wide_text(state(now)%value, address, bytes)
    case (b_logical)
      call read_logical(state(now)%value, value, ok)
      if (ok) call store_integer(value, bytes, address)
    case (b_unsigned)
      call read_unsigned(state(now)%value, bytes, address, ok)
    case (b_integer)
      call read_whole_number(state(now)%value, bytes, address, ok)
    case (b_real)
      field(1:n) = state(now)%value(1:n)
      call read_real(n, 0, base, bytes, address, ok)
    case default
      separator = ','
      if (state(now)%mode%has_comma) separator = ';'
      middle = index(state(now)%value, separator)
      ok = middle > 2 .and. n > middle + 1
      if (ok) then
        i = middle - 2
        field(1:i) = state(now)%value(2:middle - 1)
        call read_real(i, 0, b_real, bytes/2, address, ok)
        i = n - middle - 1
        field(1:i) = state(now)%value(middle + 1:n - 1)
        if (ok) call read_real(i, 0, b_real, bytes/2, second_part(bytes, address), ok)
      end if
    end select
    if (ok) return
    call write_number(int(state(now)%list_items, int64), text, n)
    select case (base)                               ! the messages of gfortran
    case (b_integer, b_unsigned)
      if (n > 0 .and. verify(state(now)%value, '+-0123456789') == 0) &
        call set_error(5010, 'Integer overflow while reading item '//text(1:n))
      call set_error(5010, 'Bad integer for item '//text(1:n)//' in list input')
    case (b_logical)
      call set_error(5010, 'Bad logical value while reading item '//text(1:n))
    case (b_real)
      call set_error(5010, 'Bad real number in item '//text(1:n)//' of list input')
    case default
      if (n > 0 .and. index(state(now)%value, '(') == 1) &
        call set_error(5010, 'Bad complex floating point number for item '//text(1:n))
      call set_error(5010, 'Bad complex value in item '//text(1:n)//' of list input')
    end select
  end subroutine read_list_item

  ! ------ The end of a statement

  subroutine end_items()                             ! of a transfer
    integer :: u
    u = state(now)%u
    if (state(now)%operation == o_length .or. .not. state(now)%is_started) return
    if (state(now)%operation == o_read .and. state(now)%status == -1) call forget_end(u)
    if (state(now)%has_format .and. .not. state(now)%is_list) call find_edit(.false.)
    if (state(now)%is_child) then
      call finish_child()
      return
    end if
    if (state(now)%is_internal) then
      if (state(now)%operation == o_write .and. state(now)%status == 0) call end_line()
      if (state(now)%operation == o_write .and. state(now)%status /= 0 .and. .not. state(now)%is_wide .and. &
          state(now)%element < state(now)%elements .and. unit(u)%length > 0 .and. &
          unit(u)%length <= state(now)%element_bytes) &
        call fortrt_copy_memory(present_element(), address_of(unit(u)%line), int(unit(u)%length, int64))
      call clear_unit(u)
      return
    end if
    if (state(now)%operation == o_read) then
      if (state(now)%is_broken) call set_error(5017, 'Unformatted file structure has been corrupted')
      if (state(now)%has_format .and. .not. state(now)%advances .and. state(now)%status == 0) then
        unit(u)%is_open_line = .true.
      else if (.not. (unit(u)%access == a_stream .and. .not. state(now)%has_format)) then
        call start_line(u)
      end if
    else if (state(now)%has_format) then
      if (state(now)%status /= 0 .and. unit(u)%length == 0) return
      if (state(now)%advances .or. unit(u)%access == a_direct) then
        call end_line()
      else
        if (unit(u)%position > unit(u)%length) call fill_line(unit(u)%position)
        unit(u)%position = max(unit(u)%position, state(now)%behind_text)      ! TL with nothing behind it does not count
        call write_line_part(u)
      end if
    else if (unit(u)%access == a_sequential) then
      if (unit(u)%record_bytes > 0 .and. unit(u)%length > unit(u)%record_bytes) then
        call set_error(5016, 'I/O past end of record on unformatted file')
        call start_line(u)
        return
      end if
      call write_mark(u, unit(u)%length)
      call write_text(u, unit(u)%line(1:unit(u)%length))
      call write_mark(u, unit(u)%length)
      call start_line(u)
    else if (unit(u)%access == a_stream) then
      call write_text(u, unit(u)%line(1:unit(u)%length))
      call start_line(u)
    else
      call end_line()
    end if
  end subroutine end_items

  !> Without a value and without going to the next record, nothing was read, so the end of the file does not matter
  subroutine forget_end(u)
    integer, intent(in) :: u
    if (state(now)%values > 0 .or. state(now)%advances .or. state(now)%is_list .or. .not. state(now)%has_format) return
    if (state(now)%is_internal .or. state(now)%is_child .or. index(state(now)%format, '/') > 0) return
    state(now)%status = 0
    deallocate (state(now)%message)
    unit(u)%is_behind_end = .false.
  end subroutine forget_end

  subroutine write_mark(u, bytes)
    integer, intent(in) :: u, bytes
    integer :: i, place
    do i = 0, 3
      place = i
      if (unit(u)%is_turned) place = 3 - i
      call write_text(u, achar(iand(ishft(bytes, -8*place), 255)))
    end do
  end subroutine write_mark

  !> The status for iostat. Without anybody who handles it, an error ends the program
  function finish() result(status)
    integer :: status, wanted
    select case (state(now)%operation)
    case (o_read, o_write, o_length)
      call end_items()
      if (state(now)%is_asynchronous .and. state(now)%u > 0) call end_asynchronous(state(now)%u)
    case (o_open)
      call open_unit()
    case (o_close)
      call close_unit()
    case (o_inquire)
      call inquire_unit()
    case default
      call place_unit()
    end select
    status = state(now)%status
    if (status /= 0) then
      wanted = h_error
      if (status == -1) wanted = h_end
      if (status == -2) wanted = h_record
      if (iand(state(now)%handled, wanted) == 0) then
        call finish_all()
        call fail(state(now)%message)
      end if
    end if
    now = now - 1
    call fortrt_unlock_library()
  end function finish

  !> An error that the statement does not handle belongs to WAIT
  subroutine end_asynchronous(u)
    integer, intent(in) :: u
    unit(u)%transfers = unit(u)%transfers + 1
    if (state(now)%status == 0 .or. state(now)%handled /= 0 .or. unit(u)%late_status /= 0) return
    unit(u)%late_status = state(now)%status
    unit(u)%late_message = state(now)%message
    state(now)%status = 0
  end subroutine end_asynchronous

  subroutine find_late_error(u)
    integer, intent(in) :: u
    if (unit(u)%late_status == 0) return
    call set_error(unit(u)%late_status, unit(u)%late_message)
    unit(u)%late_status = 0
  end subroutine find_late_error

  subroutine finish_program()
    call finish_all()
  end subroutine finish_program

  ! ------ Files

  subroutine open_unit()
    integer :: u, error, n
    character(len=20) :: text
    character(len=1) :: status
    logical :: is_same
    if (state(now)%is_protected .and. (state(now)%action == 'W' .or. state(now)%action == 'B')) &
      call set_error(5002, 'ACTION conflicts with READONLY in OPEN statement')
    if (state(now)%is_protected) state(now)%action = 'R'
    call check_open()
    if (state(now)%status /= 0) return
    if (.not. state(now)%has_number) then
      state(now)%number = first_new                  ! the first free one, as with gfortran
      do while (find_unit(state(now)%number) > 0)
        state(now)%number = state(now)%number - 1
      end do
      last_new = min(last_new, state(now)%number)
    end if
    u = find_unit(state(now)%number)
    if (u == 0 .and. state(now)%has_number .and. state(now)%number < 0) then
      call set_error(5002, 'Bad unit number in OPEN statement')
      return
    end if
    is_same = .false.
    if (u > 0) then
      if (.not. allocated(state(now)%file)) then
        is_same = .true.
      else if (allocated(unit(u)%name)) then
        is_same = unit(u)%file >= 0 .and. unit(u)%name == state(now)%file
      end if
      if (.not. is_same) call disconnect(u, .false.)
    end if
    if (is_same) then
      call change_modes(u)
      return
    end if
    call new_unit(u)
    if (u == 0) call fail('too many units')
    status = state(now)%file_status
    if (.not. allocated(state(now)%file)) then
      if (status == 'S') then
        scratch_files = scratch_files + 1
        call write_number(int(scratch_files, int64), text, n)
        state(now)%file = 'fort.scratch.'//text(1:n)
      else
        call write_number(int(state(now)%number, int64), text, n)
        state(now)%file = 'fort.'//text(1:n)
      end if
    end if
    call connect(u, state(now)%file, status, state(now)%action, error)
    if (error /= 0) then
      call clear_unit(u)
      call set_error(error, 'Cannot open file '''//state(now)%file//''': '//reason_of(error))
      return
    end if
    unit(u)%number = state(now)%number
    if (state(now)%access == 'D') unit(u)%access = a_direct
    if (state(now)%access == 'T') unit(u)%access = a_stream
    unit(u)%is_formatted = unit(u)%access == a_sequential
    if (state(now)%form /= ' ') unit(u)%is_formatted = state(now)%form == 'F'
    unit(u)%record_bytes = state(now)%record_bytes
    unit(u)%is_turned = state(now)%is_turned
    unit(u)%carriage = state(now)%carriage
    unit(u)%share = state(now)%share
    unit(u)%is_protected = state(now)%is_protected
    call set_modes(u)
    if (state(now)%place == 'P') call go_to_end(u)
    if (state(now)%place == 'E' .or. state(now)%place == 'P') unit(u)%place = state(now)%place
  end subroutine open_unit

  function reason_of(error) result(text)             ! of the numbers of the system for opening a file
    integer, intent(in) :: error
    character(len=:), allocatable :: text
    character(len=20) :: digits
    integer :: n
    select case (error)
    case (2)
      text = 'No such file or directory'
    case (13)
      text = 'Permission denied'
    case (17)
      text = 'File exists'
    case (20)
      text = 'Not a directory'
    case (21)
      text = 'Is a directory'
    case (24)
      text = 'Too many open files'
    case (30)
      text = 'Read-only file system'
    case default
      call write_number(int(error, int64), digits, n)
      text = 'error '//digits(1:n)//' of the system'
    end select
  end function reason_of

  subroutine check_open()                            ! specifiers that do not fit to each other
    logical :: is_unformatted
    if (state(now)%access == 'D') then
      if (.not. state(now)%has_record_bytes) call set_error(5003, 'Missing RECL parameter in OPEN statement')
      if (state(now)%place /= ' ') call set_error(5002, 'Cannot use POSITION with direct access files')
    end if
    if (state(now)%has_record_bytes .and. state(now)%record_bytes <= 0) &
      call set_error(5002, 'RECL parameter is non-positive in OPEN statement')
    if (state(now)%file_status == 'S' .and. allocated(state(now)%file)) &
      call set_error(5002, 'FILE parameter must not be present in OPEN statement')
    is_unformatted = state(now)%form == 'U' .or. state(now)%form == ' ' .and. &
                     (state(now)%access == 'D' .or. state(now)%access == 'T')
    if (is_unformatted .and. state(now)%format_word /= ' ') &
      call set_error(5001, trim(state(now)%format_word)//' parameter conflicts with UNFORMATTED form in OPEN statement')
  end subroutine check_open

  subroutine set_modes(u)
    integer, intent(in) :: u
    unit(u)%has_comma = state(now)%mode%has_comma
    unit(u)%sign = state(now)%sign
    unit(u)%rounding = state(now)%mode%rounding
    unit(u)%has_zeros = state(now)%mode%has_zeros
    unit(u)%has_pad = state(now)%has_pad
    unit(u)%is_utf8 = state(now)%is_utf8
    unit(u)%is_asynchronous = state(now)%is_asynchronous
    unit(u)%delimiter = state(now)%delimiter
    unit(u)%has_delimiter = state(now)%has_delimiter
  end subroutine set_modes

  subroutine change_modes(u)                         ! of a unit that is open already: only what the statement gives
    integer, intent(in) :: u
    if (state(now)%decimal /= ' ') unit(u)%has_comma = state(now)%mode%has_comma
    if (state(now)%sign /= ' ') unit(u)%sign = state(now)%sign
    if (state(now)%mode%rounding /= ' ') unit(u)%rounding = state(now)%mode%rounding
    if (state(now)%blank /= ' ') unit(u)%has_zeros = state(now)%mode%has_zeros
    if (state(now)%pad /= ' ') unit(u)%has_pad = state(now)%has_pad
    if (state(now)%has_encoding) unit(u)%is_utf8 = state(now)%is_utf8
    if (.not. state(now)%has_delimiter) return
    unit(u)%delimiter = state(now)%delimiter
    unit(u)%has_delimiter = .true.
  end subroutine change_modes

  subroutine go_to_end(u)
    use fortrt_system, only: file_size
    integer, intent(in) :: u
    call flush_unit(u)
    call move_to(u, max(file_size(unit(u)%file), 0_int64))
  end subroutine go_to_end

  subroutine close_unit()
    integer :: u
    if (state(now)%status /= 0) return
    u = find_unit(state(now)%number)
    if (u > 0) then
      call find_late_error(u)
      if (unit(u)%is_protected .and. state(now)%file_status == 'D') then
        call warn('STATUS set to DELETE on CLOSE but file protected by READONLY specifier')
        state(now)%file_status = 'K'
      end if
      call disconnect(u, state(now)%file_status == 'D')
    end if
    if (u == 0 .and. state(now)%number < 0 .and. (state(now)%number > first_new .or. state(now)%number < last_new)) &
      call set_error(5002, 'Bad unit number in CLOSE statement')
  end subroutine close_unit

  subroutine place_unit()                            ! backspace, endfile, rewind, flush
    use fortrt_system, only: file_size
    integer :: u, i
    integer(int64) :: place
    u = find_unit(state(now)%number)
    if (u == 0) then
      if (state(now)%operation == o_wait .or. state(now)%operation == o_rewind) return
      if (state(now)%operation == o_flush) call set_error(-5005, 'Specified UNIT in FLUSH is not connected')
      if (state(now)%operation == o_backspace) call set_error(5005, 'Unattached unit')
      if (state(now)%number < 0) call set_error(5002, 'Bad unit number in statement')
      if (state(now)%status /= 0) return
      state(now)%has_format = .true.
      call open_usual(state(now)%number, u)
      if (state(now)%status /= 0) return
      unit(u)%has_open_form = .true.
    end if
    state(now)%u = u
    if (state(now)%operation == o_wait .and. state(now)%transfer >= unit(u)%transfers) then
      call set_error(5019, 'Bad ID in WAIT statement')
    else
      call find_late_error(u)
    end if
    if (state(now)%status /= 0) return
    if (unit(u)%file == f_input .and. state(now)%operation == o_rewind) then
      call move_to(u, 0_int64)                       ! the standard input can be a file
      unit(u)%is_open_line = .false.
      unit(u)%length = 0
      unit(u)%position = 0
      unit(u)%is_behind_end = .false.
      return
    end if
    if (unit(u)%file < 0) return
    if (unit(u)%access == a_direct) then
      if (state(now)%operation == o_rewind) call set_error(5002, 'Cannot REWIND a file opened for DIRECT access')
      if (state(now)%operation == o_backspace) call set_error(5001, 'Cannot BACKSPACE a file opened for DIRECT access')
      if (state(now)%operation == o_endfile) call set_error(5001, 'Cannot perform ENDFILE on a file opened for DIRECT access')
      if (state(now)%status /= 0) return
    end if
    select case (state(now)%operation)
    case (o_flush)
      call flush_unit(u)
    case (o_rewind)
      call end_here(u)
      call move_to(u, 0_int64)
      if (file_size(unit(u)%file) <= 0) unit(u)%used = 0       ! /dev/null has nothing of what was written
      unit(u)%is_behind_end = .false.
      unit(u)%place = 'E'
    case (o_endfile)
      if (unit(u)%is_behind_end) call set_error(5001, 'Cannot perform ENDFILE on a file already positioned after the EOF marker')
      if (state(now)%status /= 0) return
      unit(u)%has_written = .true.
      call end_here(u)
      unit(u)%is_behind_end = .true.
    case (o_backspace)
      if (unit(u)%access == a_stream .and. .not. unit(u)%is_formatted) then
        call set_error(5001, 'Cannot BACKSPACE an unformatted stream file')
        return
      end if
      call end_here(u)
      unit(u)%place = 'E'
      if (unit(u)%is_behind_end) then
        unit(u)%is_behind_end = .false.
        return
      end if
      place = place_of(u)
      i = 0
      if (unit(u)%is_formatted) call back_one_line(u)
      if (.not. unit(u)%is_formatted) call back_one_block(u)
    end select
  end subroutine place_unit

  subroutine inquire_unit()
    use fortrt_system, only: can_use, find_file
    integer :: i
    integer(int64) :: device, number, other_device, other_number
    state(now)%u = 0
    if (allocated(state(now)%file)) then
      state(now)%exists = can_use(state(now)%file, 0)
      i = find_unit(6)
      call find_file(state(now)%file, device, number)
      do i = 1, units
        if (.not. unit(i)%is_open .or. .not. allocated(unit(i)%name) .or. unit(i)%file < 0) cycle
        call find_file(unit(i)%name, other_device, other_number)
        if (unit(i)%name == state(now)%file .or. (number /= 0 .and. number == other_number .and. device == other_device)) &
          state(now)%u = i
      end do
    else
      state(now)%u = find_unit(state(now)%number)
      if (state(now)%number == -1 .or. (state(now)%number < -1000 .and. state(now)%number >= -1000 - transfer_limit)) then
        call set_error(5018, 'Inquire statement identifies an internal file')
      end if
      state(now)%exists = state(now)%number >= 0 .or. state(now)%u > 0
    end if
  end subroutine inquire_unit

  !> What the last statement found, asked behind finish
  function get_number(which) result(value)
    use fortrt_system, only: file_size, size_of_name
    integer, intent(in) :: which
    integer(int64) :: value
    integer :: k, u
    k = now + 1
    u = state(k)%u
    value = 0
    select case (which)
    case (s_newunit)
      value = state(k)%number
    case (s_size, s_iolength)
      value = state(k)%size
      if (state(k)%operation /= o_inquire) return
      value = -1
      if (u > 0) then
        call flush_unit(u)
        if (unit(u)%file >= 0) value = file_size(unit(u)%file)
      else if (allocated(state(k)%file)) then
        value = size_of_name(state(k)%file)
      end if
    case (s_id)
      if (u > 0) value = unit(u)%transfers - 1
    case (s_exist)
      if (state(k)%exists) value = 1
    case (s_opened)
      if (u > 0) value = 1
    case (s_number)
      value = -1
      if (u > 0) value = unit(u)%number
    case (s_named)
      if (u > 0) then
        if (unit(u)%file >= 0 .and. .not. unit(u)%is_scratch) value = 1
      end if
      if (allocated(state(k)%file)) value = 1
    case (s_recl)
      value = -1
      if (u > 0) value = huge(value) - huge(0) - 1   ! what gfortran says. The lower half is huge(0)
      if (u > 0) then
        if (unit(u)%file < 0) value = huge(0)
        if (unit(u)%record_bytes > 0) value = unit(u)%record_bytes
        if (unit(u)%access == a_stream) value = -2
      end if
    case (s_nextrec)
      if (u > 0) then
        if (unit(u)%access == a_direct) value = unit(u)%next_record
      end if
    case (s_pos)
      if (u > 0) value = place_of(u) + 1
    end select
  end function get_number

  subroutine get_text(which, text)
    use fortrt_system, only: file_size
    integer, intent(in) :: which
    character(len=*), intent(inout) :: text
    integer :: k, u
    integer(int64) :: place
    k = now + 1
    u = state(k)%u
    if (which == s_iomsg) then
      if (allocated(state(k)%message)) text = state(k)%message
      return
    end if
    if (which == s_name) then
      if (allocated(state(k)%file)) text = state(k)%file
      if (u > 0) then
        if (allocated(unit(u)%name)) text = unit(u)%name
        if (unit(u)%file == f_input) text = 'stdin'
        if (unit(u)%file == f_output) text = 'stdout'
        if (unit(u)%file == f_error) text = 'stderr'
      end if
      return
    end if
    text = 'UNDEFINED'
    if (which == s_sequential .or. which == s_direct .or. which == s_stream .or. which == s_formatted .or. &
        which == s_encoding .or. which == s_unformatted .or. which == s_read .or. which == s_convert .or. &
        which == s_write .or. which == s_readwrite) text = 'UNKNOWN'
    if (u == 0) return
    if (.not. unit(u)%is_formatted) then             ! what only a file with formats has
      select case (which)
      case (s_blank, s_decimal, s_delim, s_pad, s_encoding)
        text = 'UNDEFINED'
        return
      end select
    end if
    select case (which)
    case (s_access)
      text = 'SEQUENTIAL'
      if (unit(u)%access == a_direct) text = 'DIRECT'
      if (unit(u)%access == a_stream) text = 'STREAM'
    case (s_form)
      text = 'UNFORMATTED'
      if (unit(u)%is_formatted) text = 'FORMATTED'
    case (s_action)
      text = 'READWRITE'
      if (.not. unit(u)%can_write) text = 'READ'
      if (.not. unit(u)%can_read) text = 'WRITE'
    case (s_sequential)
      call set_answer(unit(u)%access == a_sequential, text)
    case (s_direct)
      call set_answer(unit(u)%access == a_direct, text)
    case (s_stream)
      call set_answer(unit(u)%access == a_stream, text)
    case (s_formatted)
      call set_answer(unit(u)%is_formatted, text)
    case (s_unformatted)
      call set_answer(.not. unit(u)%is_formatted, text)
    case (s_read)
      call set_answer(unit(u)%can_read, text)
    case (s_write)
      call set_answer(unit(u)%can_write, text)
    case (s_readwrite)
      call set_answer(unit(u)%can_read .and. unit(u)%can_write, text)
    case (s_blank)
      text = 'NULL'
      if (unit(u)%has_zeros) text = 'ZERO'
    case (s_decimal)
      text = 'POINT'
      if (unit(u)%has_comma) text = 'COMMA'
    case (s_delim)
      text = 'NONE'
      if (unit(u)%delimiter == '''') text = 'APOSTROPHE'
      if (unit(u)%delimiter == '"') text = 'QUOTE'
    case (s_pad)
      call set_answer(unit(u)%has_pad, text)
    case (s_position)
      text = 'ASIS'
      if (unit(u)%access == a_direct) text = 'UNDEFINED'
      if (unit(u)%access == a_direct) return
      if (unit(u)%file < 0) return
      call flush_unit(u)
      place = place_of(u)
      if (place == 0 .and. unit(u)%place == 'E') text = 'REWIND'
      if (place > 0) text = 'UNSPECIFIED'
      if ((place > 0 .or. unit(u)%place == 'P' .or. unit(u)%is_behind_end) .and. place >= file_size(unit(u)%file)) text = 'APPEND'
    case (s_convert)
      text = 'LITTLE_ENDIAN'
      if (unit(u)%is_turned) text = 'BIG_ENDIAN'
    case (s_carriage)
      text = 'LIST'
      if (unit(u)%carriage == 'N') text = 'NONE'
      if (unit(u)%carriage == 'F') text = 'FORTRAN'
    case (s_share)
      text = 'NODENY'
      if (unit(u)%share == 'R') text = 'DENYRW'
      if (unit(u)%share == 'N') text = 'DENYNONE'
    case (s_sign)
      text = 'PROCESSOR_DEFINED'
      if (unit(u)%sign == 'P') text = 'PLUS'
      if (unit(u)%sign == 'S') text = 'SUPPRESS'
    case (s_round)
      text = 'PROCESSOR_DEFINED'
      if (unit(u)%rounding == 'U') text = 'UP'
      if (unit(u)%rounding == 'D') text = 'DOWN'
      if (unit(u)%rounding == 'Z') text = 'ZERO'
      if (unit(u)%rounding == 'N') text = 'NEAREST'
      if (unit(u)%rounding == 'C') text = 'COMPATIBLE'
    case (s_encoding)
      text = 'DEFAULT'
      if (unit(u)%is_utf8) text = 'UTF-8'
    case (s_asynchronous)
      call set_answer(unit(u)%is_asynchronous, text)
    end select
  end subroutine get_text

  subroutine set_answer(is_so, text)
    logical, intent(in) :: is_so
    character(len=*), intent(inout) :: text
    text = 'NO'
    if (is_so) text = 'YES'
  end subroutine set_answer

end module fortrt_transfer
