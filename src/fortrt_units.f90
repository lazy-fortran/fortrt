!> Units: the connection of a number with a file, and the record that is read or
!> written at present. Units 6 and 0 write each record at once.
module fortrt_units
  use, intrinsic :: iso_fortran_env, only: int64
  use fortrt_system, only: open_file, close_file, read_file, write_file, set_place, file_size, cut_file, remove_file, can_use, &
                           last_error, read_memory_of, for_reading, for_writing, for_both, make_new, make_missing
  use fortrt_boxes, only: address_of, fortrt_copy_memory
  use fortrt_stop, only: fail
  implicit none
  private
  public :: unit_record, unit, units, find_unit, new_unit, connect, disconnect, finish_all, flush_all, flush_unit
  public :: read_memory
  public :: read_line, read_block, read_exactly, write_line, write_line_part, write_text, need, start_line, place_of, move_to, &
            back_one_line, &
            back_one_block, end_here, clear_unit
  public :: f_input, f_output, f_error, f_internal, a_sequential, a_direct, a_stream

  integer, parameter :: f_input = -1, f_output = -2, f_error = -3, f_internal = -4       !! instead of the number of a file
  integer, parameter :: a_sequential = 1, a_direct = 2, a_stream = 3
  integer, parameter :: room = 65536

  type :: unit_record                                !! clear_unit gives the first values
    logical :: is_open = .false.
    integer :: number = 0
    integer :: file = 0
    integer :: access
    logical :: is_formatted, can_read, can_write, is_scratch = .false., has_open_form = .false.
    logical :: has_comma = .false., has_zeros = .false., has_pad
    character(len=1) :: delimiter
    logical :: has_delimiter = .false.
    logical :: is_utf8 = .false.
    logical :: is_asynchronous = .false.
    integer :: transfers = 0                         !! asynchronous ones so far. The last one has the number transfers - 1
    integer :: late_status = 0                       !! of an error in one of them, which WAIT or CLOSE says
    character(len=:), allocatable :: late_message
    character(len=1) :: carriage                     !! what ends a line: L a line feed, N nothing, F the first letter says it
    character(len=1) :: share                        !! R denyrw, N denynone
    logical :: is_protected = .false.                !! readonly: close does not delete the file
    logical :: is_turned = .false.                   !! the highest byte of a number without a format comes first
    character(len=1) :: rounding, sign               !! sign: P, S, D as given, blank if not
    integer(int64) :: record_bytes = 0
    integer(int64) :: next_record                    !! of a direct file
    character(len=:), allocatable :: name
    ! A part of the file
    character(len=:), allocatable :: buffer
    integer(int64) :: start = 0                      !! its place in the file
    integer :: used = 0, at = 0                      !! bytes in the buffer, those before the next one
    logical :: is_changed = .false.
    integer :: unchanged = 0                         !! bytes at the beginning that the file has. A pipe takes no byte twice
    logical :: has_written = .false.                 !! last, so the file ends here
    ! The present record
    character(len=:), allocatable :: line
    integer :: length = 0, position = 0              !! position: characters before the next one
    logical :: is_open_line = .false.                !! the last statement did not advance
    logical :: is_behind_end = .false.
    character(len=1) :: place                        !! asis, rewind or append in open, R behind rewind
    integer(int64) :: line_start = 0                 !! place of the line that was read last
    logical :: has_line_end                          !! not so for the last one of some files
  end type unit_record

  integer, parameter :: unit_limit = 1000
  type(unit_record) :: unit(unit_limit)
  integer :: units = 0                               ! the highest one that was in use
  logical :: is_started = .false.

contains

  subroutine start_units()
    is_started = .true.
    call open_standard(1, 5, f_input)
    call open_standard(2, 6, f_output)
    call open_standard(3, 0, f_error)
  end subroutine start_units

  subroutine open_standard(u, number, file)
    integer, intent(in) :: u, number, file
    units = max(units, u)
    call clear_unit(u)
    unit(u)%is_open = .true.
    unit(u)%number = number
    unit(u)%file = file
    unit(u)%can_read = file == f_input
    unit(u)%can_write = file /= f_input
  end subroutine open_standard

  function find_unit(number) result(u)               ! 0: not connected
    integer, intent(in) :: number
    integer :: u
    if (.not. is_started) call start_units()
    do u = 1, units
      if (unit(u)%is_open .and. unit(u)%number == number .and. unit(u)%file /= f_internal) return
    end do
    u = 0
  end function find_unit

  !> number = -1 and a file -4 for an internal one. The caller fills the rest
  subroutine new_unit(u)
    integer, intent(out) :: u
    if (.not. is_started) call start_units()
    do u = 1, unit_limit
      if (.not. unit(u)%is_open) then
        units = max(units, u)
        call clear_unit(u)
        unit(u)%is_open = .true.
        return
      end if
    end do
    u = 0
  end subroutine new_unit

  subroutine clear_unit(u)                           ! keeps the memory of the line and the buffer
    integer, intent(in) :: u
    unit(u)%is_open = .false.
    unit(u)%number = 0
    unit(u)%file = f_internal
    unit(u)%access = a_sequential
    unit(u)%is_formatted = .true.
    unit(u)%can_read = .true.
    unit(u)%can_write = .true.
    unit(u)%is_scratch = .false.
    unit(u)%has_open_form = .false.
    unit(u)%has_comma = .false.
    unit(u)%sign = ' '
    unit(u)%has_zeros = .false.
    unit(u)%has_pad = .true.
    unit(u)%delimiter = ' '
    unit(u)%has_delimiter = .false.
    unit(u)%is_utf8 = .false.
    unit(u)%is_asynchronous = .false.
    unit(u)%transfers = 0
    unit(u)%late_status = 0
    unit(u)%is_turned = .false.
    unit(u)%carriage = 'L'
    unit(u)%share = ' '
    unit(u)%is_protected = .false.
    unit(u)%rounding = ' '
    unit(u)%record_bytes = 0
    unit(u)%next_record = 1
    unit(u)%start = 0
    unit(u)%used = 0
    unit(u)%at = 0
    unit(u)%is_changed = .false.
    unit(u)%unchanged = 0
    unit(u)%has_written = .false.
    unit(u)%length = 0
    unit(u)%position = 0
    unit(u)%is_open_line = .false.
    unit(u)%is_behind_end = .false.
    unit(u)%place = 'A'
    unit(u)%line_start = 0
    unit(u)%has_line_end = .true.
  end subroutine clear_unit

  !> status: O old, N new, R replace, S scratch, U unknown. action: R, W, B both, blank: what is possible
  !> error = 0 if it worked
  subroutine connect(u, name, status, action, error)
    integer, intent(in) :: u
    character(len=*), intent(in) :: name
    character(len=1), intent(in) :: status, action
    integer, intent(out) :: error
    integer :: flags, file, tries, first
    flags = 0
    if (status == 'N') flags = make_new
    if (status == 'R' .or. status == 'U' .or. status == 'S') flags = make_missing
    if (status == 'U' .and. action == 'R') flags = 0
    first = for_both
    if (action == 'R') first = for_reading
    if (action == 'W') first = for_writing
    do tries = 1, 3
      if (tries == 2) first = for_reading
      if (tries == 3) first = for_writing
      call open_file(name, first + flags, file)
      if (file >= 0 .or. action /= ' ' .or. last_error == 2 .or. last_error == 17) exit
      if (last_error == 21 .and. flags /= 0) exit    ! a folder, which macOS would open for reading
    end do
    error = last_error
    if (file < 0) return
    error = 0
    unit(u)%file = file
    unit(u)%name = name
    unit(u)%can_read = first /= for_writing
    unit(u)%can_write = first /= for_reading
    if (.not. allocated(unit(u)%buffer)) allocate (character(len=room) :: unit(u)%buffer)
    if (status == 'R') call cut_file(file, 0_int64)
    if (status == 'S') then
      unit(u)%is_scratch = .true.
      call remove_file(name)
    end if
  end subroutine connect

  subroutine disconnect(u, is_deleted)
    integer, intent(in) :: u
    logical, intent(in) :: is_deleted
    if (unit(u)%file >= 0) then
      call end_here(u)
      call close_file(unit(u)%file)
      if (is_deleted .and. .not. unit(u)%is_scratch) call remove_file(unit(u)%name)
    end if
    call clear_unit(u)
  end subroutine disconnect

  subroutine finish_all()                            ! at the end of the program
    integer :: u
    if (.not. is_started) return
    do u = 1, units
      if (unit(u)%is_open .and. unit(u)%file >= 0) call disconnect(u, .false.)
    end do
  end subroutine finish_all

  ! ------ Bytes of the file

  subroutine flush_all()                             ! before another program starts
    integer :: u
    if (.not. is_started) return
    do u = 1, units
      if (unit(u)%is_open .and. unit(u)%file >= 0) call flush_unit(u)
    end do
  end subroutine flush_all

  subroutine flush_unit(u)
    integer, intent(in) :: u
    if (.not. unit(u)%is_changed) return
    call set_place(unit(u)%file, unit(u)%start + unit(u)%unchanged)
    call write_file(unit(u)%file, unit(u)%buffer(unit(u)%unchanged + 1:unit(u)%used))
    unit(u)%is_changed = .false.
  end subroutine flush_unit

  function place_of(u) result(place)                 ! of the next byte, from 0
    integer, intent(in) :: u
    integer(int64) :: place
    place = unit(u)%start + unit(u)%at
  end function place_of

  subroutine move_to(u, place)
    integer, intent(in) :: u
    integer(int64), intent(in) :: place
    if (place >= unit(u)%start .and. place <= unit(u)%start + unit(u)%used) then
      unit(u)%at = int(place - unit(u)%start)
      return
    end if
    call flush_unit(u)
    if (unit(u)%file == f_input) call set_place(0, place)      ! no effect for a pipe
    unit(u)%start = place
    unit(u)%used = 0
    unit(u)%at = 0
  end subroutine move_to

  subroutine next_byte(u, byte)                      ! -1: end of the file
    integer, intent(in) :: u
    integer, intent(out) :: byte
    integer :: count
    byte = -1
    if (unit(u)%file < 0 .and. unit(u)%file /= f_input) return
    if (unit(u)%at == unit(u)%used) then
      call flush_unit(u)
      unit(u)%start = unit(u)%start + unit(u)%used
      unit(u)%used = 0
      unit(u)%at = 0
      if (unit(u)%file == f_input) then
        if (.not. allocated(unit(u)%buffer)) allocate (character(len=room) :: unit(u)%buffer)
        call read_file(0, unit(u)%buffer, count)
      else
        call set_place(unit(u)%file, unit(u)%start)
        call read_file(unit(u)%file, unit(u)%buffer, count)
      end if
      unit(u)%used = count
      if (count == 0) return
    end if
    unit(u)%at = unit(u)%at + 1
    byte = ichar(unit(u)%buffer(unit(u)%at:unit(u)%at))
  end subroutine next_byte

  subroutine write_text(u, text)
    integer, intent(in) :: u
    character(len=*), intent(in) :: text
    integer :: done, count
    if (unit(u)%file < 0) then                       ! at once, so it keeps its place among the texts that C writes
      call write_file(-1 - unit(u)%file, text)       ! 1 or 2
      return
    end if
    done = 0
    if (len(text) >= room) then
      call flush_unit(u)
      unit(u)%start = place_of(u)
      unit(u)%used = 0
      unit(u)%at = 0
      call set_place(unit(u)%file, unit(u)%start)
      call write_file(unit(u)%file, text)
      unit(u)%start = unit(u)%start + len(text)
      return
    end if
    do while (done < len(text))
      if (unit(u)%at == room) then
        call flush_unit(u)
        unit(u)%start = unit(u)%start + room
        unit(u)%at = 0
        unit(u)%used = 0
      end if
      count = min(len(text) - done, room - unit(u)%at)
      if (.not. unit(u)%is_changed .or. unit(u)%at < unit(u)%unchanged) unit(u)%unchanged = unit(u)%at
      unit(u)%buffer(unit(u)%at + 1:unit(u)%at + count) = text(done + 1:done + count)
      unit(u)%at = unit(u)%at + count
      unit(u)%used = max(unit(u)%used, unit(u)%at)
      unit(u)%is_changed = .true.
      done = done + count
    end do
  end subroutine write_text

  !> In front of a change of the direction: an open line ends, and a sequential file has nothing behind what was written last
  subroutine end_here(u)
    integer, intent(in) :: u
    if (unit(u)%file < 0) return
    if (unit(u)%has_written) then
      if (unit(u)%is_open_line .and. unit(u)%length > 0) call write_text(u, unit(u)%line(1:unit(u)%length))
      if (unit(u)%is_open_line .and. unit(u)%access == a_sequential .and. unit(u)%carriage == 'L') call write_text(u, achar(10))
      call flush_unit(u)
      if (unit(u)%access == a_sequential .or. (unit(u)%access == a_stream .and. unit(u)%is_formatted)) then
        call cut_file(unit(u)%file, place_of(u))
        unit(u)%used = unit(u)%at
      end if
    end if
    call flush_unit(u)
    unit(u)%has_written = .false.
    unit(u)%is_open_line = .false.
    unit(u)%length = 0
    unit(u)%position = 0
  end subroutine end_here

  ! ------ Records

  subroutine need(u, count)                          ! room for a line of this length
    integer, intent(in) :: u, count
    character(len=:), allocatable :: larger
    if (count < 0 .or. count == huge(count)) call fail('Fortran runtime error: a record of more than 2147483646 characters')
    if (.not. allocated(unit(u)%line)) then
      allocate (character(len=max(count, 200)) :: unit(u)%line)
    else if (count > len(unit(u)%line)) then
      allocate (character(len=min(2_int64*count, huge(count) - 1_int64)) :: larger)
      larger(1:unit(u)%length) = unit(u)%line(1:unit(u)%length)
      call move_alloc(larger, unit(u)%line)
    end if
  end subroutine need

  subroutine start_line(u)
    integer, intent(in) :: u
    call need(u, 1)
    unit(u)%length = 0
    unit(u)%position = 0
    unit(u)%is_open_line = .false.
  end subroutine start_line

  subroutine read_line(u, has_ended)
    integer, intent(in) :: u
    logical, intent(out) :: has_ended
    integer :: byte, first, count
    logical :: has_some
    call start_line(u)
    has_ended = .false.
    has_some = .false.
    unit(u)%line_start = place_of(u)
    unit(u)%has_line_end = .true.
    do
      first = unit(u)%at + 1
      count = 0
      do while (first + count <= unit(u)%used)       ! what the buffer has of the line
        if (unit(u)%buffer(first + count:first + count) == achar(10)) exit
        if (unit(u)%buffer(first + count:first + count) == achar(13)) exit
        count = count + 1
      end do
      if (count > 0) then
        has_some = .true.
        call need(u, unit(u)%length + count)
        unit(u)%line(unit(u)%length + 1:unit(u)%length + count) = unit(u)%buffer(first:first + count - 1)
        unit(u)%length = unit(u)%length + count
        unit(u)%at = unit(u)%at + count
      end if
      call next_byte(u, byte)
      if (byte == 10) exit
      if (byte == 13 .and. unit(u)%file /= f_input) then       ! alone it ends a line as well
        call next_byte(u, byte)
        if (byte /= 10 .and. byte >= 0) call move_to(u, place_of(u) - 1)
        exit
      end if
      if (byte < 0) then
        unit(u)%has_line_end = .false.
        has_ended = .not. has_some
        exit
      end if
      has_some = .true.
      call need(u, unit(u)%length + 1)
      unit(u)%length = unit(u)%length + 1
      unit(u)%line(unit(u)%length:unit(u)%length) = achar(byte)
    end do
    if (unit(u)%length == 0) return
    if (unit(u)%line(unit(u)%length:unit(u)%length) == achar(13)) unit(u)%length = unit(u)%length - 1
  end subroutine read_line

  subroutine read_exactly(u, count, has_ended)       ! more bytes for the present record
    integer, intent(in) :: u
    integer(int64), intent(in) :: count
    logical, intent(out) :: has_ended
    integer(int64) :: before
    call need(u, int(unit(u)%length + count))
    before = place_of(u)
    call read_memory(u, address_of(unit(u)%line) + unit(u)%length, count, has_ended)
    if (unit(u)%file >= 0) unit(u)%length = unit(u)%length + int(place_of(u) - before)
    if (unit(u)%file < 0 .and. .not. has_ended) unit(u)%length = unit(u)%length + int(count)
  end subroutine read_exactly

  !> Large parts go into the memory at once, small ones through the buffer
  subroutine read_memory(u, address, count, has_ended)
    integer, intent(in) :: u
    integer(int64), intent(in) :: address, count
    logical, intent(out) :: has_ended
    integer(int64) :: done, part
    integer :: byte
    character(len=1), target :: letter
    done = 0
    has_ended = .false.
    do while (done < count)
      part = min(count - done, int(unit(u)%used - unit(u)%at, int64))
      if (part > 0) then
        call fortrt_copy_memory(address + done, address_of(unit(u)%buffer) + unit(u)%at, part)
        unit(u)%at = unit(u)%at + int(part)
      else if (unit(u)%file >= 0 .and. count - done >= room) then
        call flush_unit(u)
        call set_place(unit(u)%file, place_of(u))
        call read_memory_of(unit(u)%file, address + done, count - done, part)
        unit(u)%start = place_of(u) + part
        unit(u)%used = 0
        unit(u)%at = 0
        has_ended = part == 0
      else
        call next_byte(u, byte)
        has_ended = byte < 0
        letter = achar(max(byte, 0))
        part = 1
        if (.not. has_ended) call fortrt_copy_memory(address + done, address_of(letter), part)
      end if
      if (has_ended) return
      done = done + part
    end do
  end subroutine read_memory

  subroutine write_line(u, is_ended)                 ! what the line has now
    integer, intent(in) :: u
    logical, intent(in) :: is_ended
    if (is_ended .and. unit(u)%carriage == 'F') then
      call write_controlled(u, unit(u)%length, .true.)
    else
      if (is_ended .and. unit(u)%carriage == 'L') then
        call need(u, unit(u)%length + 1)
        unit(u)%length = unit(u)%length + 1
        unit(u)%line(unit(u)%length:unit(u)%length) = achar(10)
      end if
      call write_text(u, unit(u)%line(1:unit(u)%length))
    end if
    unit(u)%length = 0
    unit(u)%position = 0
    unit(u)%is_open_line = .not. is_ended
  end subroutine write_line

  !> The first letter moves the paper: carriagecontrol='fortran' of DEC
  subroutine write_controlled(u, length, is_ended)
    integer, intent(in) :: u, length
    logical, intent(in) :: is_ended
    character(len=1) :: letter
    letter = ' '
    if (length > 0) letter = unit(u)%line(1:1)
    select case (letter)
    case ('+', achar(0))
    case ('0')
      call write_text(u, achar(10)//achar(10))
    case ('1')
      call write_text(u, achar(12))
    case default
      call write_text(u, achar(10))
    end select
    call write_text(u, unit(u)%line(2:length))
    if (is_ended .and. letter /= '$' .and. letter /= achar(0)) call write_text(u, achar(13))
  end subroutine write_controlled

  !> The line up to the position, where the next statement goes on. What is behind it stays in the line
  subroutine write_line_part(u)
    integer, intent(in) :: u
    integer :: i, rest
    if (unit(u)%carriage == 'F') call write_controlled(u, unit(u)%position, .false.)
    if (unit(u)%carriage /= 'F') call write_text(u, unit(u)%line(1:unit(u)%position))
    rest = unit(u)%length - unit(u)%position
    do i = 1, rest
      unit(u)%line(i:i) = unit(u)%line(unit(u)%position + i:unit(u)%position + i)
    end do
    unit(u)%length = rest
    unit(u)%position = 0
    unit(u)%is_open_line = .true.
  end subroutine write_line_part

  !> A record without format: its bytes between two numbers of 4 bytes with their count, as by gfortran
  subroutine read_block(u, has_ended, is_broken)
    integer, intent(in) :: u
    logical, intent(out) :: has_ended
    logical, intent(out) :: is_broken                !! the file ends in the record
    integer(int64) :: count
    is_broken = .false.
    call start_line(u)
    call read_exactly(u, 4_int64, has_ended)
    if (has_ended) return
    count = number_at(u, 1)
    unit(u)%length = 0
    call read_exactly(u, count, is_broken)
    if (is_broken) return
    call move_to(u, place_of(u) + 4)
  end subroutine read_block

  function number_at(u, first) result(value)
    integer, intent(in) :: u, first
    integer(int64) :: value
    integer :: i, place
    value = 0
    do i = 3, 0, -1
      place = first + i
      if (unit(u)%is_turned) place = first + 3 - i
      value = 256*value + ichar(unit(u)%line(place:place))
    end do
  end function number_at

  ! ------ Back

  subroutine back_one_line(u)
    integer, intent(in) :: u
    integer(int64) :: place, i
    integer :: byte
    place = place_of(u)
    if (place == 0) return
    do i = place - 2, 0, -1
      call move_to(u, i)
      call next_byte(u, byte)
      if (byte == 10) return
    end do
    call move_to(u, 0_int64)
  end subroutine back_one_line

  subroutine back_one_block(u)
    integer, intent(in) :: u
    integer(int64) :: place
    logical :: has_ended
    place = place_of(u)
    if (place == 0) return
    call move_to(u, place - 4)
    call start_line(u)
    call read_exactly(u, 4_int64, has_ended)
    call move_to(u, place - 8 - number_at(u, 1))
    call start_line(u)
  end subroutine back_one_block


end module fortrt_units
