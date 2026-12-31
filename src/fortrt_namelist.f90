!> Input and output of a namelist group. Before the transfer the compiler describes every variable of the group, and the components
!> of derived types behind their variable, one level deeper: add_part. Then transfer_group reads or writes all of them.
module fortrt_namelist
  use, intrinsic :: iso_fortran_env, only: int64
  use fortrt_boxes, only: fortrt_box, lower_bound => lower, extent, stride
  use fortrt_number, only: write_number
  use fortrt_transfer, only: state, now, o_write, b_complex, b_character, b_wide_text, b_unsigned, is_kind_10, b_kind_10, put, &
                             end_line, next_line, next_letter, step, skip_to_value, &
                             is_comma, letter_behind, integer_at, write_list_item, read_list_item, set_error, large_text, &
                                 join_next_line
  implicit none
  private
  public :: add_part, transfer_group, next_object

  integer, parameter :: b_derived = 6, b_parent = 7 ! b_parent: its components belong to the type that contains it, too
  integer, parameter :: b_defined = 1000            ! and more: a procedure of the program reads or writes each element
  integer, parameter :: rank_limit = 15

  type :: part_record
    integer :: level = 0, base = 0, rank = 0
    integer(int64) :: address = 0                    ! of a component: in the first element of what contains it
    integer(int64) :: offset = 0                     ! of a component: from the beginning of what contains it
    integer(int64) :: bytes = 0
    integer(int64) :: lower(rank_limit) = 1, extent(rank_limit) = 1, stride(rank_limit) = 0
    character(len=:), allocatable :: name
  end type part_record
  type(part_record), allocatable :: parts(:)
  integer :: count = 0

  type :: place_record                               ! what stands in front of = in the input
    integer :: part = 0, rank = 0
    integer(int64) :: address = 0, bytes = 0
    integer(int64) :: first(rank_limit) = 0, extent(rank_limit) = 1, stride(rank_limit) = 0
    logical :: is_element = .false.                  ! the values begin at one element
  end type place_record

  ! next_object goes back to the program for each such element. For output the walk through the parts then begins again and
  ! writes nothing until it is behind that element. For input the place in front of = is kept
  logical :: is_open = .false., is_silent = .false.
  integer :: top = 0, met = 0, done = 0              ! elements of the variable top, found in this walk, and written before it
  integer :: found = 0                               ! part of the element that is given to the program, 0: none
  integer(int64) :: found_address = 0
  type(place_record) :: pending
  integer(int64) :: pending_index(rank_limit), pending_address
  logical :: is_pending = .false.

contains

  subroutine add_part(level, base, box, name)
    integer, intent(in) :: level, base
    type(fortrt_box), intent(in) :: box
    character(len=*), intent(in) :: name
    type(part_record), allocatable :: more(:)
    integer :: k, p
    if (.not. allocated(parts)) allocate (parts(16))
    if (count == size(parts)) then
      allocate (more(2*count))
      more(1:count) = parts
      call move_alloc(more, parts)
    end if
    count = count + 1
    parts(count)%level = level
    parts(count)%base = base
    parts(count)%rank = box%rank
    parts(count)%address = box%address
    parts(count)%offset = 0
    parts(count)%bytes = box%length
    if (is_kind_10(base)) then
      parts(count)%base = base - b_kind_10
      parts(count)%bytes = box%length/16*10
    end if
    parts(count)%name = large_text(name)
    do k = 1, box%rank
      parts(count)%lower(k) = box%dimension(lower_bound, k)
      parts(count)%extent(k) = box%dimension(extent, k)
      parts(count)%stride(k) = box%dimension(stride, k)
    end do
    if (level == 1) return
    p = count
    do while (parts(p)%level >= level)
      p = p - 1
    end do
    parts(count)%offset = box%address - parts(p)%address
  end subroutine add_part

  subroutine transfer_group(name)                    ! without such elements
    character(len=*), intent(in) :: name
    integer(int64) :: number, address
    number = next_object(name, address)
  end subroutine transfer_group

  !> 0: all is done. Otherwise the number behind b_defined and 1 more, for the element at the address
  function next_object(name, address) result(number)
    character(len=*), intent(in) :: name
    integer(int64), intent(out) :: address
    integer(int64) :: number
    number = 0
    address = 0
    found = 0
    if (state(now)%status == 0) then
      if (state(now)%operation == o_write) call write_group(name)
      if (state(now)%operation /= o_write) call read_group(large_text(name))
    end if
    if (found > 0 .and. state(now)%status == 0) then
      number = parts(found)%base - b_defined + 1
      address = found_address
      return
    end if
    count = 0
    is_open = .false.
    is_pending = .false.
  end function next_object

  subroutine write_group(name)
    character(len=*), intent(in) :: name
    if (.not. is_open) then
      if (state(now)%delimiter == ' ' .and. .not. state(now)%has_delimiter) state(now)%delimiter = '"'
      if (state(now)%is_internal) call put(' ')
      call put('&'//large_text(name))
      top = 1
      done = 0
      is_open = .true.
    end if
    do while (top <= count)
      if (parts(top)%level == 1) then
        met = 0
        is_silent = done > 0
        call write_part(top, parts(top)%address, '')
        if (found > 0) return
      end if
      top = top + 1
      done = 0
    end do
    call break_line()
    call put(' /')
  end subroutine write_group

  !> The next element in the order of the elements. has_ended: that was the last one
  subroutine advance(rank, extents, strides, index, address, has_ended)
    integer, intent(in) :: rank
    integer(int64), intent(in) :: extents(:), strides(:)
    integer(int64), intent(inout) :: index(:), address
    logical, intent(out) :: has_ended
    integer :: k
    has_ended = .false.
    do k = 1, rank
      index(k) = index(k) + 1
      address = address + strides(k)
      if (index(k) < extents(k)) return
      address = address - index(k)*strides(k)
      index(k) = 0
    end do
    has_ended = .true.
  end subroutine advance

  function has_value(p) result(answer)               ! no object with components
    integer, intent(in) :: p
    logical :: answer
    answer = parts(p)%base < b_derived .or. parts(p)%base == b_wide_text .or. parts(p)%base == b_unsigned
  end function has_value

  ! ------ Output

  recursive subroutine write_part(p, address, prefix)
    integer, intent(in) :: p
    integer(int64), intent(in) :: address
    character(len=*), intent(in) :: prefix
    integer(int64) :: index(rank_limit), at
    integer :: q
    logical :: has_ended
    if (has_value(p)) then
      call write_values(p, address, prefix//parts(p)%name)
      return
    end if
    if (parts(p)%base > b_defined .and. .not. is_silent) then
      call break_line()
      call put(' '//prefix//parts(p)%name//'=')
    end if
    if (any(parts(p)%extent(1:parts(p)%rank) == 0)) return
    index = 0
    at = address
    has_ended = .false.
    do while (.not. has_ended)
      if (parts(p)%base > b_defined) then
        met = met + 1
        if (met == done) is_silent = .false.
        if (met > done) then
          done = met
          found = p
          found_address = at
          return
        end if
      end if
      do q = p + 1, count
        if (parts(q)%level <= parts(p)%level) exit
        if (parts(q)%level == parts(p)%level + 1) &
          call write_part(q, at + parts(q)%offset, prefix//parts(p)%name//subscripts(p, index)//'%')
        if (found > 0) return
      end do
      call advance(parts(p)%rank, parts(p)%extent, parts(p)%stride, index, at, has_ended)
    end do
  end subroutine write_part

  function subscripts(p, index) result(text)         ! (1,2)
    integer, intent(in) :: p
    integer(int64), intent(in) :: index(:)
    character(len=:), allocatable :: text
    character(len=20) :: digits
    integer :: k, n
    text = ''
    if (parts(p)%rank == 0) return
    do k = 1, parts(p)%rank
      call write_number(parts(p)%lower(k) + index(k), digits, n)
      text = text//','//digits(1:n)
    end do
    text = '('//text(2:)//')'
  end function subscripts

  subroutine write_values(p, address, name)          ! equal ones that follow each other as 3*1
    integer, intent(in) :: p
    integer(int64), intent(in) :: address
    character(len=*), intent(in) :: name
    integer(int64) :: index(rank_limit), at, before, repeats
    character(len=20) :: digits
    character(len=1) :: separator
    integer :: n, in_line
    logical :: has_ended, is_same
    if (is_silent) return
    call break_line()
    call put(' '//name//'=')
    if (any(parts(p)%extent(1:parts(p)%rank) == 0)) return
    separator = ','
    if (state(now)%mode%has_comma) separator = ';'
    index = 0
    at = address
    repeats = 1
    in_line = 1
    has_ended = .false.
    do while (.not. has_ended)
      before = at
      call advance(parts(p)%rank, parts(p)%extent, parts(p)%stride, index, at, has_ended)
      is_same = .false.
      if (.not. has_ended) is_same = is_equal(before, at, parts(p)%bytes)
      if (is_same) then
        repeats = repeats + 1
        cycle
      end if
      if (repeats > 1) then
        call write_number(repeats, digits, n)
        call put(' '//digits(1:n)//'*')
      end if
      in_line = in_line + 1
      if (parts(p)%base == b_complex) in_line = in_line + 1
      state(now)%is_repeated = repeats > 1
      call write_list_item(parts(p)%base, parts(p)%bytes, before)
      if (parts(p)%base /= b_character .and. parts(p)%base /= b_wide_text .or. state(now)%delimiter /= ' ' .or. in_line > 5) &
          call put(separator)
      repeats = 1
      if (in_line > 5) then
        in_line = 0
        call break_line()
        call put(' ')
      end if
    end do
  end subroutine write_values

  subroutine break_line()                            ! a single text is one record for the whole group
    if (state(now)%is_internal .and. state(now)%elements == 1) then
      call put(' ')
    else
      call end_line()
    end if
  end subroutine break_line

  function is_equal(a, b, bytes) result(answer)
    integer(int64), intent(in) :: a, b, bytes
    logical :: answer
    integer(int64) :: i
    answer = .true.
    do i = 0, bytes - 1
      if (integer_at(a + i, 1_int64) /= integer_at(b + i, 1_int64)) answer = .false.
    end do
  end function is_equal

  ! ------ Input

  subroutine read_group(name)
    character(len=*), intent(in) :: name
    if (.not. is_open) call find_group(name)
    is_open = .true.
    if (is_pending) call read_pending()
    if (state(now)%status == 0 .and. found == 0) call read_objects()
  end subroutine read_group

  subroutine find_group(name)
    character(len=*), intent(in) :: name
    character(len=1) :: letter, before
    logical :: is_found
    is_found = .false.
    before = ' '
    do while (.not. is_found)
      letter = next_letter()
      if (letter == achar(10) .or. letter == '!') then
        call next_line()
        letter = ' '
      else if ((letter == '&' .or. letter == '$') .and. scan(before, ' /'//char(191)) > 0) then      ! or UTF-8 begins
        call step()
        is_found = large_text(word()) == name
        if (.not. is_found) call skip_group()
        letter = ' '
      else
        call step()
      end if
      before = letter
      if (state(now)%status /= 0) return
    end do
  end subroutine find_group

  subroutine read_objects()
    character(len=:), allocatable :: name_behind
    character(len=1) :: letter
    do
      call skip_to_value()
      if (state(now)%status /= 0) return
      letter = next_letter()
      if (letter == '/') return
      if (letter == '&' .or. letter == '$') then
        call step()
        name_behind = large_text(word())
        if (name_behind /= '' .and. name_behind /= 'END') call set_error(5010, 'no end of the namelist')
        return
      end if
      if (is_comma(letter)) then
        call step()
      else
        call read_object()
      end if
      if (state(now)%status /= 0 .or. found > 0) return
    end do
  end subroutine read_objects

  subroutine skip_group()                            ! another one, behind its name: until / or &
    character(len=1) :: letter, quote
    quote = ' '
    do while (state(now)%status == 0)
      letter = next_letter()
      if (letter == achar(10) .or. (letter == '!' .and. quote == ' ')) then
        call next_line()
        cycle
      end if
      if (quote == ' ' .and. (letter == '&' .or. letter == '$')) return
      call step()
      if (quote == ' ' .and. letter == '/') return
      if (letter == quote) then
        quote = ' '
      else if (quote == ' ' .and. (letter == '''' .or. letter == '"')) then
        quote = letter
      end if
    end do
  end subroutine skip_group

  function is_in_name(letter) result(answer)
    character(len=1), intent(in) :: letter
    logical :: answer
    answer = (letter >= 'a' .and. letter <= 'z') .or. (letter >= 'A' .and. letter <= 'Z') .or. &
             (letter >= '0' .and. letter <= '9') .or. letter == '_' .or. letter == '$'
  end function is_in_name

  function word() result(text)
    character(len=:), allocatable :: text
    text = ''
    do while (is_in_name(next_letter()))
      text = text//next_letter()
      call step()
    end do
  end function word

  subroutine skip_blanks()
    do while (next_letter() == ' ')
      call step()
    end do
  end subroutine skip_blanks

  recursive subroutine find_part(first, level, name, p)          ! p: 0 if there is none
    integer, intent(in) :: first, level
    character(len=*), intent(in) :: name
    integer, intent(out) :: p
    integer :: q
    p = 0
    do q = first, count
      if (parts(q)%level < level) return
      if (parts(q)%level > level) cycle
      if (parts(q)%name == name) p = q
      if (p == 0 .and. parts(q)%base == b_parent) call find_part(q + 1, level + 1, name, p)
      if (p > 0) return
    end do
  end subroutine find_part

  subroutine place_of_part(p, address, place)        ! all of it
    integer, intent(in) :: p
    integer(int64), intent(in) :: address
    type(place_record), intent(out) :: place
    place%part = p
    place%rank = parts(p)%rank
    place%address = address
    place%bytes = parts(p)%bytes
    place%extent = parts(p)%extent
    place%stride = parts(p)%stride
  end subroutine place_of_part

  subroutine read_object()                           ! a(2)%b = 1, 2
    type(place_record) :: place
    character(len=:), allocatable :: name, whole
    integer :: p, inner
    logical :: has_subscripts, has_ended
    name = word()
    call find_part(1, 1, large_text(name), p)
    if (p == 0) then
      call set_error(5010, 'Cannot match namelist object name '//name)
      return
    end if
    whole = name
    call place_of_part(p, parts(p)%address, place)
    has_subscripts = .false.
    do while (state(now)%status == 0)
      call skip_to_value()
      if (state(now)%status /= 0) return
      select case (next_letter())
      case ('=')
        call step()
        exit
      case ('(')
        call step()
        if (place%rank > 0 .and. .not. has_subscripts) then
          call read_subscripts(place, whole)
          has_subscripts = .true.
        else if (parts(place%part)%base == b_character .or. parts(place%part)%base == b_wide_text) then
          call read_substring(place, whole)
        else
          call set_error(5010, 'Qualifier for a scalar or non-character namelist object '//whole)
        end if
      case ('%')
        call step()
        call skip_blanks()
        name = word()
        call find_part(place%part + 1, parts(place%part)%level + 1, large_text(name), inner)
        if (inner == 0) then
          call set_error(5010, 'Cannot match namelist object name '//name)
        else
          whole = whole//'%'//name
          call enter_component(inner, whole, place)
          has_subscripts = parts(inner)%rank == 0
        end if
      case default
        call set_error(5010, 'Equal sign must follow namelist object name '//whole)
      end select
    end do
    if (state(now)%status /= 0) return
    state(now)%values = 0
    state(now)%value_repeats = 0
    state(now)%has_comma = .false.
    has_ended = .false.
    if (parts(place%part)%base > b_defined) then
      if (any(place%extent(1:place%rank) == 0)) return
      pending = place
      pending_index = place%first
      pending_address = place%address + sum(place%first*place%stride)
      is_pending = .true.
      call give_pending()
      return
    end if
    call read_place(place, has_ended)
    if (state(now)%status == 0 .and. state(now)%value_repeats > 0) call set_error(5010, 'more values than elements')
  end subroutine read_object

  subroutine give_pending()                          ! to the program, unless the values have ended
    is_pending = .not. is_at_end()
    if (.not. is_pending) return
    state(now)%values = state(now)%values + 1
    state(now)%has_comma = .false.
    found = pending%part
    found_address = pending_address
  end subroutine give_pending

  subroutine read_pending()                          ! the next element
    logical :: is_last
    call advance(pending%rank, pending%extent, pending%stride, pending_index, pending_address, is_last)
    is_pending = .not. is_last
    if (is_pending) call give_pending()
  end subroutine read_pending

  subroutine enter_component(inner, name, place)     ! name: for a message
    integer, intent(in) :: inner
    character(len=*), intent(in) :: name
    type(place_record), intent(inout) :: place
    type(place_record) :: component
    integer(int64) :: offset
    offset = parts(inner)%offset                     ! also in a parent, which stands at the beginning
    if (place%is_element) then
      place%address = place%address + sum(place%first*place%stride)
      place%rank = 0
      place%is_element = .false.
    end if
    if (place%rank > 0 .and. parts(inner)%rank > 0) then
      call set_error(5010, 'Multiple sub-objects with non-zero rank in namelist object '//name)
      return
    end if
    if (place%rank == 0) then
      call place_of_part(inner, place%address + offset, component)
      place = component
    else
      place%part = inner
      place%address = place%address + offset
      place%bytes = parts(inner)%bytes
    end if
  end subroutine enter_component

  subroutine read_integer(value, is_given)
    integer(int64), intent(inout) :: value
    logical, intent(out) :: is_given
    integer(int64) :: number
    logical :: is_negative
    call skip_to_value()
    is_negative = next_letter() == '-'
    if (is_negative .or. next_letter() == '+') call step()
    number = 0
    is_given = .false.
    do while (next_letter() >= '0' .and. next_letter() <= '9')
      number = 10*number + iachar(next_letter()) - iachar('0')
      is_given = .true.
      call step()
    end do
    if (is_negative) number = -number
    if (is_given) value = number
    call skip_to_value()
  end subroutine read_integer

  !> 3, 2:4, ::2. The values that are not given stay. place: in a message, for a part of a text or an array with this name
  subroutine read_range(from, to, by, is_range, place, name)
    integer(int64), intent(inout) :: from, to, by
    logical, intent(out) :: is_range
    character(len=*), intent(in) :: place, name
    logical :: has_from, is_given
    call read_integer(from, has_from)
    is_range = next_letter() == ':'
    if (is_range) then
      call step()
      call read_integer(to, is_given)
      if (next_letter() == ':') then
        call step()
        call read_integer(by, is_given)
        if (.not. is_given) by = 0
      end if
    else
      to = from
      if (.not. has_from) call set_error(5010, 'Bad character in '//place//' for namelist variable '//name)
    end if
    if (scan(next_letter(), ',):') == 0) call set_error(5010, 'Bad character in '//place//' for namelist variable '//name)
  end subroutine read_range

  subroutine read_subscripts(place, name)            ! behind (
    type(place_record), intent(inout) :: place
    character(len=*), intent(in) :: name             ! for a message
    character(len=1) :: digit
    integer(int64) :: from, to, by, last
    integer :: k, p
    logical :: is_range, has_range, is_single(rank_limit)
    p = place%part
    has_range = .false.
    do k = 1, place%rank
      from = parts(p)%lower(k)
      last = from + place%extent(k) - 1
      to = last
      by = 1
      digit = achar(iachar('0') + mod(k, 10))
      call read_range(from, to, by, is_range, 'index', name)
      if (by == 0) call set_error(5010, 'Bad range in index '//digit//' for namelist variable '//name)
      if (state(now)%status /= 0) return
      if (from < parts(p)%lower(k) .or. from > last .or. to < parts(p)%lower(k) .or. to > last) then
        call set_error(5010, 'Index '//digit//' out of range for namelist variable '//name)
        return
      end if
      place%first(k) = from - parts(p)%lower(k)
      if (is_range) then
        has_range = .true.
        place%extent(k) = max(0_int64, (to - from + by)/by)
        place%address = place%address + place%first(k)*place%stride(k)
        place%stride(k) = place%stride(k)*by
        place%first(k) = 0
      end if
      if (state(now)%status /= 0) return
      if (next_letter() /= merge(')', ',', k == place%rank)) then
        call set_error(5010, 'Bad number of index fields for namelist variable '//name)
        return
      end if
      call step()
      is_single(k) = .not. is_range
    end do
    place%is_element = .not. has_range
    if (.not. has_range) return
    do k = 1, place%rank
      if (.not. is_single(k)) cycle
      place%address = place%address + place%first(k)*place%stride(k)
      place%first(k) = 0
      place%extent(k) = 1
    end do
  end subroutine read_subscripts

  subroutine read_substring(place, name)             ! behind (
    type(place_record), intent(inout) :: place
    character(len=*), intent(in) :: name             ! for a message
    integer(int64) :: from, to, by, unit_bytes       ! unit_bytes: those of a character
    logical :: is_range
    unit_bytes = 1
    if (parts(place%part)%base == b_wide_text) unit_bytes = 4
    from = 1
    to = place%bytes/unit_bytes
    by = 1
    call read_range(from, to, by, is_range, 'substring qualifier', name)
    if (.not. is_range) call set_error(5010, 'Missing colon in substring qualifier for namelist variable '//name)
    if (from < 1 .or. to > place%bytes/unit_bytes .or. by /= 1 .or. next_letter() /= ')') then
      call set_error(5010, 'Substring out of range for namelist variable '//name)
      return
    end if
    call step()
    place%address = place%address + (from - 1)*unit_bytes
    place%bytes = max(0_int64, to - from + 1)*unit_bytes
  end subroutine read_substring

  recursive subroutine read_place(place, has_ended)  ! has_ended: no values any more
    type(place_record), intent(in) :: place
    logical, intent(inout) :: has_ended
    type(place_record) :: component
    integer(int64) :: index(rank_limit), at
    integer :: p, q
    logical :: is_last, is_single
    if (any(place%extent(1:place%rank) == 0)) return
    p = place%part
    index = place%first
    is_single = place%is_element .and. .not. has_value(p)        ! values go on behind an element only without components
    at = place%address + sum(index*place%stride)
    is_last = .false.
    do while (.not. is_last)
      if (has_value(p)) then
        has_ended = is_at_end()
        if (has_ended .or. state(now)%status /= 0) return
        state(now)%values = state(now)%values + 1
        call read_list_item(parts(p)%base, place%bytes, at)
      else if (parts(p)%base > b_defined) then
        call set_error(5010, 'values for a whole object with input by a procedure')
      else
        do q = p + 1, count
          if (parts(q)%level <= parts(p)%level) exit
          if (parts(q)%level > parts(p)%level + 1) cycle
          call place_of_part(q, at + parts(q)%offset, component)
          call read_place(component, has_ended)
          if (has_ended .or. state(now)%status /= 0) return
        end do
      end if
      if (state(now)%status /= 0) return
      if (is_single) return
      call advance(place%rank, place%extent, place%stride, index, at, is_last)
    end do
  end subroutine read_place

  function is_at_end() result(answer)                ! of the values: the next name or the end of the group
    logical :: answer
    character(len=1) :: letter
    answer = .false.
    if (state(now)%value_repeats > 0) return
    call skip_to_value()
    if (state(now)%status /= 0) return
    if (state(now)%values > 0 .and. .not. state(now)%has_comma .and. is_comma(next_letter())) then
      call step()
      state(now)%has_comma = .true.
      call skip_to_value()
      if (state(now)%status /= 0) return
    end if
    letter = next_letter()
    answer = letter == '/' .or. letter == '&' .or. letter == '$'
    if (is_in_name(letter) .and. (letter < '0' .or. letter > '9')) answer = answer .or. is_name_ahead()
  end function is_at_end

  function is_name_ahead() result(answer)            ! a(1:2)%b =
    logical :: answer
    integer :: i, depth, p
    character(len=1) :: letter
    character(len=:), allocatable :: text
    answer = .false.
    text = ''
    i = 0
    depth = 0
    do
      letter = letter_behind(i)
      if (letter == '(') depth = depth + 1
      if (letter == ')') depth = depth - 1
      if (letter == achar(10) .or. (letter == '=' .and. depth == 0)) exit
      if (depth == 0 .and. .not. (is_in_name(letter) .or. letter == '%' .or. letter == ')')) exit
      text = text//letter
      i = i + 1
    end do
    if (scan(text, '(%') > 0) text = text(:scan(text, '(%') - 1)
    call find_part(1, 1, large_text(text), p)
    do while (letter == ' ' .or. (letter == achar(10) .and. p > 0))        ! infinity can be a value and a name
      if (letter == achar(10)) call join_next_line()
      if (state(now)%status /= 0) return
      i = i + 1
      letter = letter_behind(i)
    end do
    answer = letter == '=' .or. letter == '%' .or. (letter == '(' .and. depth == 0)
  end function is_name_ahead

end module fortrt_namelist
