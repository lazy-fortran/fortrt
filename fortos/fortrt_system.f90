!> System operations on FortOS. Files are contents of its store, asked for by the messages of store/requests.f90 there.
!> A file that is written stands in memory and goes into the store when it is closed, in one step.
module fortrt_system
  use, intrinsic :: iso_fortran_env, only: int64
  use, intrinsic :: iso_c_binding, only: c_loc
  use fortrt_boxes, only: address_of, fortrt_copy_memory
  implicit none
  private
  public :: open_file, close_file, read_file, write_file, set_place, file_size, cut_file, remove_file, can_use, last_error, &
            call_system, find_file, is_folder, system_nanoseconds, system_processors, read_command_words, &
            read_environment_words, read_memory_of, size_of_name
  public :: for_reading, for_writing, for_both, make_new, make_missing

  interface
    subroutine fortrt_system_call(number, a, b, c, d, e, f, result)
      import :: int64
      integer(int64), intent(in) :: number, a, b, c, d, e, f
      integer(int64), intent(out) :: result
    end subroutine fortrt_system_call
    subroutine get_byte(byte)
      integer, intent(out) :: byte
    end subroutine get_byte
    subroutine put_byte(byte)
      integer, intent(in) :: byte
    end subroutine put_byte
    subroutine put_error_byte(byte)
      integer, intent(in) :: byte
    end subroutine put_error_byte
  end interface

  integer, parameter :: for_reading = 0, for_writing = 1, for_both = 2
  integer, parameter :: make_missing = 64, make_new = 64 + 128
  integer, parameter :: is_missing = 2, is_there = 17, is_folder = 21, is_invalid = 22, is_full = 28, not_supported = 38
  integer, parameter :: is_bad = 9, is_in_use = 16, is_not_empty = 39
  integer :: last_error = 0

  ! Requests, and where their numbers stand in the head
  integer(int64), parameter :: hash_of_value = 3, claim = 8, release = 9, find_path = 12, read_content = 13, list_path = 14, &
                               put_whole = 21, begin_value = 22, add_part = 23, finish_value = 24, change_path = 32
  integer, parameter :: head_length = 16, at_operation = 2, at_first = 10
  integer(int64), parameter :: small = 72, part_limit = 1048576     ! bytes that stand in the entry itself, and in one message
  integer, parameter :: format_bits = 61440, folder_mode = 16384, file_mode = 32768, usual_rights = 420
  ! Places in the common memory in bytes
  integer(int64), parameter :: at_asked = 0, at_answered = 64, at_length = 128, at_room = 136, at_answer_length = 144, &
                               at_head = 192, at_bytes = 4096, page = 2097152
  integer(int64), parameter :: own_memory = 4, objects = 5
  integer, parameter :: patience = 500               ! ticks until another program has ended its change
  integer(int64) :: head(head_length) = 0
  integer(int64) :: connection = 0, memory = 0, memory_bytes = 0

  type :: file_state
    logical :: is_used = .false., is_changed = .false., is_removed = .false., is_loaded = .false.
    integer :: access = for_reading, mode = 0        !! mode 0: nothing is there
    integer(int64) :: length = 0, hash(4) = 0, place = 0
    character(len=small) :: content = ' '
    character(len=:), allocatable :: path
    character(len=:), allocatable :: bytes           !! all of it when it is loaded, with room behind
  end type file_state
  integer, parameter :: most_files = 100, first_file = 3
  type(file_state) :: files(most_files)

contains

  subroutine call_system(number, a, b, c, result, d)
    integer(int64), intent(in) :: number, a, b, c
    integer(int64), intent(out) :: result
    integer(int64), intent(in), optional :: d
    result = -int(not_supported, int64)
    last_error = not_supported
  end subroutine call_system

  ! ------ Messages

  function kernel(operation, handle, a, b, c) result(answer)
    integer(int64), intent(in) :: operation, handle
    integer(int64), intent(in) :: a, b, c
    integer(int64) :: answer
    call fortrt_system_call(operation, handle, a, b, c, 0_int64, 0_int64, answer)
  end function kernel

  subroutine put_number(place, value)                ! into the common memory
    integer(int64), intent(in) :: place, value
    integer(int64), target :: number
    number = value
    call fortrt_copy_memory(memory + place, transfer(c_loc(number), 0_int64), 8_int64)
  end subroutine put_number

  function get_number(place) result(value)
    integer(int64), intent(in) :: place
    integer(int64) :: value
    integer(int64), target :: number
    number = 0
    call fortrt_copy_memory(transfer(c_loc(number), 0_int64), memory + place, 8_int64)
    value = number
  end function get_number

  subroutine leave()
    integer(int64) :: ignored
    if (memory /= 0) ignored = kernel(56_int64, own_memory, memory, 0_int64, 0_int64)
    if (connection /= 0) ignored = kernel(53_int64, connection, 0_int64, 0_int64, 0_int64)
    memory = 0
    memory_bytes = 0
    connection = 0
  end subroutine leave

  subroutine join(room)                              ! connects, with a common memory for messages of this size
    integer(int64), intent(in) :: room
    character(len=5), target :: name
    integer(int64), target :: bytes
    integer(int64) :: handle, sent, ignored
    if (connection == 0) then
      name = 'store'
      connection = max(kernel(58_int64, objects, address_of(name), 5_int64, 0_int64), 0_int64)
    end if
    if (connection == 0 .or. room <= memory_bytes - at_bytes) return
    if (memory /= 0) ignored = kernel(56_int64, own_memory, memory, 0_int64, 0_int64)
    memory = 0
    bytes = (room + at_bytes + page - 1)/page*page
    sent = -1
    handle = kernel(54_int64, own_memory, bytes, 0_int64, 0_int64)
    if (handle > 0) then
      memory = kernel(55_int64, handle, 2_int64, bytes, 0_int64)
      if (memory /= 0) sent = kernel(51_int64, connection, transfer(c_loc(bytes), 0_int64), 8_int64, handle)
      ignored = kernel(53_int64, handle, 0_int64, 0_int64, 0_int64)
    end if
    memory_bytes = bytes
    if (sent /= 8) call leave()
  end subroutine join

  !> The numbers of the question stand in the head, afterwards those of the answer. count bytes at from go along, up to room bytes
  !> come to the address to. got < 0: refused
  subroutine ask(operation, from, count, to, room, got)
    integer(int64), intent(in) :: operation, from, count, to, room
    integer(int64), intent(out) :: got
    integer(int64), target :: numbers(head_length), items(4)
    integer(int64) :: turn
    got = -1
    last_error = not_supported
    call join(max(count, room))
    if (connection == 0) return
    numbers = head
    numbers(at_operation) = operation
    call fortrt_copy_memory(memory + at_head, transfer(c_loc(numbers), 0_int64), 8_int64*head_length)
    if (count > 0) call fortrt_copy_memory(memory + at_bytes, from, count)
    call put_number(at_length, count)
    call put_number(at_room, room)
    turn = get_number(at_asked)
    items = [4 + ishft(turn, 8), memory + at_answered, 1_int64, connection]     ! another number, or the end of the store
    call put_number(at_asked, turn + 1)
    if (kernel(59_int64, objects, transfer(c_loc(items), 0_int64), 2_int64, -1_int64) /= 1) then
      call leave()
      return
    end if
    last_error = is_invalid
    turn = get_number(at_answer_length)
    call fortrt_copy_memory(transfer(c_loc(numbers), 0_int64), memory + at_head, 8_int64*head_length)
    head = numbers
    if (turn < 0 .or. turn > room .or. (head(at_operation) /= 1 .and. head(at_operation) /= 2)) return
    if (head(at_operation) == 2) then
      last_error = is_in_use
      return
    end if
    last_error = 0
    got = turn
    if (got > 0) call fortrt_copy_memory(to, memory + at_bytes, got)
  end subroutine ask

  subroutine begin_change()                          ! only one program at a time changes files
    integer(int64), target :: nothing(2)
    integer(int64) :: got, ignored
    integer :: turn
    nothing = 0
    do turn = 1, patience
      call ask(claim, 0_int64, 0_int64, 0_int64, 0_int64, got)
      if (last_error /= is_in_use) return
      ignored = kernel(59_int64, objects, transfer(c_loc(nothing), 0_int64), 0_int64, 2_int64)          ! sleeps a tick
    end do
  end subroutine begin_change

  subroutine end_change()                            ! an error that is there stays
    integer(int64) :: got
    integer :: error
    error = last_error
    call ask(release, 0_int64, 0_int64, 0_int64, 0_int64, got)
    last_error = error
  end subroutine end_change

  !> The system knows no working folder. A program of a person has it behind its words and a zero, for all others it is /
  function whole(name) result(path)
    character(len=*), intent(in) :: name
    character(len=:), allocatable :: path
    character(len=600), target :: words
    integer :: first, last
    path = name
    if (index(name, '/') == 1) return
    call read_words(words, last)
    first = index(words(:last), achar(0)) + 1
    path = '/'//name
    if (first > 1 .and. first < last) path = words(first:last)//path   ! not of / itself
  end function whole

  subroutine read_words(words, count)
    character(len=600), intent(out), target :: words
    integer, intent(out) :: count
    integer(int64) :: length
    words = ' '
    call fortrt_system_call(23_int64, 5_int64, address_of(words), 0_int64, 0_int64, 0_int64, 0_int64, length)
    count = int(min(max(length, 0_int64), 600_int64))
  end subroutine read_words

  subroutine find(path, state)                       ! nothing there is no error
    character(len=*), intent(in) :: path
    type(file_state), intent(inout) :: state
    character(len=len(path)), target :: text
    character(len=small), target :: content
    integer(int64) :: got
    text = path
    content = ' '
    head(at_first) = 1
    call ask(find_path, address_of(text), len(text, int64), address_of(content), small, got)
    state%mode = 0
    if (got < 0) return
    state%mode = int(head(at_first))
    state%length = head(at_first + 1)
    state%hash = head(at_first + 3:at_first + 6)
    state%content = content
  end subroutine find

  subroutine put_entry(path, state)                  ! it stands at this path from now on, nothing with mode 0
    character(len=*), intent(in) :: path
    type(file_state), intent(in) :: state
    character(len=len(path) + small), target :: text
    integer(int64) :: count, got
    count = len(path)
    text = path
    if (iand(state%mode, format_bits) == file_mode .and. state%length <= small) then
      text(len(path) + 1:) = state%content
      count = count + state%length
    end if
    head(at_first) = len(path)
    head(at_first + 1) = state%mode
    head(at_first + 2) = state%length
    head(at_first + 3:at_first + 6) = state%hash
    call ask(change_path, address_of(text), count, 0_int64, 0_int64, got)
    if (last_error == is_invalid) last_error = is_missing
  end subroutine put_entry

  subroutine keep(state)                             ! the content goes into the store, its hash into the state
    type(file_state), intent(inout) :: state
    integer(int64) :: got, done, step, from
    state%hash = 0
    state%content = ' '
    if (state%length <= small) then
      if (state%length > 0) state%content = state%bytes(1:state%length)
      return
    end if
    from = address_of(state%bytes)
    if (state%length <= part_limit) then
      call ask(put_whole, from, state%length, 0_int64, 0_int64, got)
    else
      head(at_first) = state%length
      call ask(begin_value, 0_int64, 0_int64, 0_int64, 0_int64, got)
      done = 0
      do while (last_error == 0 .and. done < state%length)
        step = min(part_limit, state%length - done)
        call ask(add_part, from + done, step, 0_int64, 0_int64, got)
        done = done + step
      end do
      if (last_error == 0) call ask(finish_value, 0_int64, 0_int64, 0_int64, 0_int64, got)
    end if
    if (last_error == 0) call ask(hash_of_value, 0_int64, 0_int64, 0_int64, 0_int64, got)
    state%hash = head(at_first:at_first + 3)
    if (last_error /= 0) last_error = is_full
  end subroutine keep

  subroutine store(state)
    type(file_state), intent(inout) :: state
    last_error = 0
    if (.not. state%is_changed .or. state%is_removed) return
    call begin_change()
    if (last_error /= 0) return
    call keep(state)
    if (last_error == 0) call put_entry(state%path, state)
    call end_change()
    state%is_changed = last_error /= 0
  end subroutine store

  subroutine make_temporary_folder()                 ! a new store has none
    type(file_state) :: state
    call find('/tmp', state)
    if (state%mode /= 0 .or. last_error /= 0) return
    state%mode = folder_mode + 511
    state%length = 0
    state%hash = 0
    call begin_change()
    if (last_error /= 0) return
    call put_entry('/tmp', state)
    call end_change()
  end subroutine make_temporary_folder

  ! ------ Open files

  function is_open(file) result(answer)
    integer, intent(in) :: file
    logical :: answer
    answer = .false.
    if (file >= first_file .and. file < first_file + most_files) answer = files(file - first_file + 1)%is_used
    last_error = 0
    if (.not. answer) last_error = is_bad
  end function is_open

  subroutine open_file(name, flags, file)
    character(len=*), intent(in) :: name
    integer, intent(in) :: flags
    integer, intent(out) :: file
    character(len=:), allocatable :: path
    type(file_state) :: empty
    integer :: k
    file = -1
    path = whole(name)
    do k = 1, most_files
      if (.not. files(k)%is_used) exit
    end do
    last_error = is_full
    if (k > most_files) return
    files(k) = empty
    if (index(path, '/tmp/') == 1 .and. iand(flags, make_missing) /= 0) call make_temporary_folder()
    call find(path, files(k))
    if (last_error /= 0) return
    files(k)%path = path
    files(k)%access = iand(flags, 3)
    if (files(k)%mode == 0) then
      last_error = is_missing
      if (iand(flags, make_missing) == 0) return
      files(k)%mode = file_mode + usual_rights
      files(k)%length = 0
      files(k)%hash = 0
      files(k)%is_changed = .true.
      call store(files(k))                           ! there from now on, for others as well
    else if (iand(flags, make_new) == make_new) then
      last_error = is_there
    else if (iand(files(k)%mode, format_bits) == folder_mode .and. files(k)%access /= for_reading) then
      last_error = is_folder
    end if
    if (last_error /= 0) return
    files(k)%is_used = .true.
    file = k + first_file - 1
  end subroutine open_file

  subroutine close_file(file)
    integer, intent(in) :: file
    type(file_state) :: empty
    if (.not. is_open(file)) return
    call store(files(file - first_file + 1))
    files(file - first_file + 1) = empty
  end subroutine close_file

  subroutine read_file(file, text, count)
    integer, intent(in) :: file
    character(len=*), intent(inout), target :: text
    integer, intent(out) :: count
    integer(int64) :: got
    integer :: byte
    if (file == 0) then                              ! a line of the input, so nobody waits for more than was sent
      count = 0
      do while (count < len(text))
        call get_byte(byte)
        if (byte < 0) return
        count = count + 1
        text(count:count) = achar(byte)
        if (byte == 10) return
      end do
      return
    end if
    call read_memory_of(file, address_of(text), len(text, int64), got)
    count = int(got)
  end subroutine read_file

  subroutine read_memory_of(file, address, bytes, count)
    integer, intent(in) :: file
    integer(int64), intent(in) :: address, bytes
    integer(int64), intent(out) :: count
    integer :: k
    count = 0
    if (.not. is_open(file)) return
    k = file - first_file + 1
    if (iand(files(k)%mode, format_bits) == folder_mode) then
      last_error = is_folder
      return
    end if
    count = max(min(bytes, files(k)%length - files(k)%place), 0_int64)
    if (count == 0) return
    call read_at(files(k), files(k)%place, address, count)
    files(k)%place = files(k)%place + count
  end subroutine read_memory_of

  subroutine read_at(state, place, address, count)   ! fewer bytes if there are many
    type(file_state), intent(in), target :: state
    integer(int64), intent(in) :: place, address
    integer(int64), intent(inout) :: count
    integer(int64) :: got
    if (state%is_loaded) then
      call fortrt_copy_memory(address, address_of(state%bytes) + place, count)
    else if (state%length <= small) then
      call fortrt_copy_memory(address, address_of(state%content) + place, count)
    else
      count = min(count, part_limit)
      head(at_first:at_first + 3) = state%hash
      head(at_first + 4) = place
      head(at_first + 5) = count
      call ask(read_content, 0_int64, 0_int64, address, count, got)
      count = max(got, 0_int64)
    end if
  end subroutine read_at

  subroutine grow(state, length)                     ! brings the content into memory, with zeros up to a larger length
    type(file_state), intent(inout) :: state
    integer(int64), intent(in) :: length
    character(len=:), allocatable :: larger
    integer(int64) :: done, step, room
    if (.not. state%is_loaded .or. length > len(state%bytes, int64)) then
      room = max(length, state%length, 4096_int64)
      if (state%is_loaded) room = max(room, 2*len(state%bytes, int64))
      allocate (character(len=room) :: larger)
      done = 0
      do while (done < min(length, state%length))
        step = min(length, state%length) - done
        call read_at(state, done, address_of(larger) + done, step)
        if (step == 0) return
        done = done + step
      end do
      call move_alloc(larger, state%bytes)
      state%is_loaded = .true.
    end if
    if (length > state%length) state%bytes(state%length + 1:length) = repeat(achar(0), int(length - state%length))
    state%length = length
    state%is_changed = .true.
    last_error = 0
  end subroutine grow

  function size_of_name(name) result(bytes)
    character(len=*), intent(in) :: name
    integer(int64) :: bytes
    type(file_state) :: state
    character(len=:), allocatable :: path
    integer :: k
    path = whole(name)
    bytes = -1
    do k = 1, most_files                             ! what is written there now
      if (.not. files(k)%is_used .or. files(k)%is_removed) cycle
      if (files(k)%path == path) bytes = files(k)%length
    end do
    if (bytes >= 0) return
    call find(path, state)
    if (state%mode /= 0) bytes = state%length
    if (state%mode == 0 .and. last_error == 0) last_error = is_missing
  end function size_of_name

  subroutine write_file(file, text)
    integer, intent(in) :: file
    character(len=*), intent(in), target :: text
    integer :: k
    if (file == 1 .or. file == 2) then               ! output and messages of errors
      do k = 1, len(text)
        if (file == 1) call put_byte(ichar(text(k:k)))
        if (file == 2) call put_error_byte(ichar(text(k:k)))
      end do
      return
    end if
    if (.not. is_open(file) .or. len(text) == 0) return
    k = file - first_file + 1
    last_error = is_bad
    if (files(k)%access == for_reading) return
    call grow(files(k), max(files(k)%length, files(k)%place + len(text)))
    if (last_error /= 0) return
    call fortrt_copy_memory(address_of(files(k)%bytes) + files(k)%place, address_of(text), len(text, int64))
    files(k)%place = files(k)%place + len(text)
  end subroutine write_file

  subroutine set_place(file, place)
    integer, intent(in) :: file
    integer(int64), intent(in) :: place
    if (is_open(file)) files(file - first_file + 1)%place = place
  end subroutine set_place

  function file_size(file) result(bytes)             ! -1: it has none
    integer, intent(in) :: file
    integer(int64) :: bytes
    bytes = -1
    if (is_open(file)) bytes = files(file - first_file + 1)%length
  end function file_size

  subroutine cut_file(file, bytes)
    integer, intent(in) :: file
    integer(int64), intent(in) :: bytes
    if (.not. is_open(file)) return
    if (bytes /= files(file - first_file + 1)%length) call grow(files(file - first_file + 1), bytes)
  end subroutine cut_file

  subroutine remove_file(name)                       ! a file, or a folder with nothing in it
    character(len=*), intent(in) :: name
    character(len=:), allocatable, target :: path
    character(len=1), target :: first
    type(file_state) :: state
    integer(int64) :: got
    integer :: k
    path = whole(name)
    call begin_change()
    if (last_error /= 0) return
    call find(path, state)
    if (last_error == 0 .and. state%mode == 0) last_error = is_missing
    if (last_error == 0 .and. iand(state%mode, format_bits) == folder_mode) then
      call ask(list_path, address_of(path), len(path, int64), address_of(first), 1_int64, got)
      last_error = 0
      if (got /= 0) last_error = is_not_empty
    end if
    if (last_error == 0) then
      state%mode = 0
      state%length = 0
      state%hash = 0
      call put_entry(path, state)
      do k = 1, most_files                           ! who has it open goes on with a file that has no name
        if (.not. files(k)%is_used) cycle
        if (files(k)%path == path) files(k)%is_removed = .true.
      end do
    end if
    call end_change()
  end subroutine remove_file

  function can_use(name, mode) result(answer)        ! who runs programs here may do all with files
    character(len=*), intent(in) :: name
    integer, intent(in) :: mode
    logical :: answer
    type(file_state) :: state
    call find(whole(name), state)
    answer = state%mode /= 0
    if (.not. answer .and. last_error == 0) last_error = is_missing
  end function can_use

  !> The store knows files by their names, so the number comes from the name
  subroutine find_file(name, device, number)
    character(len=*), intent(in) :: name
    integer(int64), intent(out) :: device, number
    character(len=:), allocatable :: path
    integer(int64), parameter :: modulus = 2147483647
    integer(int64) :: first, second
    integer :: i
    device = 0
    number = 0
    if (.not. can_use(name, 0)) return
    path = whole(name)
    first = 1
    second = 1
    do i = 1, len(path)
      first = mod(first*257 + ichar(path(i:i)), modulus)
      second = mod(second*263 + ichar(path(i:i)), modulus)
    end do
    device = 1
    number = ishft(first, 31) + second
  end subroutine find_file

  function system_nanoseconds(clock) result(time)    !! 1: since the start. All others are the time of day
    integer, intent(in) :: clock
    integer(int64) :: time
    call fortrt_system_call(29_int64, 6_int64, merge(1_int64, 0_int64, clock == 1), 0_int64, 0_int64, 0_int64, 0_int64, time)
  end function system_nanoseconds

  function system_processors() result(count)         !! a process of FortOS has one thread
    integer :: count
    count = 1
  end function system_processors

  subroutine read_command_words(text, count)
    character(len=*), intent(inout) :: text
    integer, intent(out) :: count
    character(len=600), target :: raw
    integer :: i, n
    logical :: in_word
    count = 0
    if (len(text) < 8) return
    text(1:8) = 'program'//achar(0)
    count = 8
    call read_words(raw, n)
    if (index(raw(:n), achar(0)) > 0) n = index(raw(:n), achar(0)) - 1           ! behind it is the working folder
    in_word = .false.
    do i = 1, n
      if (raw(i:i) == ' ' .or. raw(i:i) == achar(9)) then
        if (in_word .and. count < len(text)) then
          count = count + 1
          text(count:count) = achar(0)
          in_word = .false.
        end if
      else if (count < len(text)) then
        count = count + 1
        text(count:count) = raw(i:i)
        in_word = .true.
      end if
    end do
    if (in_word .and. count < len(text)) then
      count = count + 1
      text(count:count) = achar(0)
    end if
  end subroutine read_command_words

  !> The system gives a program no variables. Its person has one folder, and programs look for it under this name
  subroutine read_environment_words(text, count)
    character(len=*), intent(inout) :: text
    integer, intent(out) :: count
    character(len=*), parameter :: home = 'HOME=/root'//achar(0)
    count = min(len(home), len(text))
    text(1:count) = home(1:count)
  end subroutine read_environment_words

end module fortrt_system
