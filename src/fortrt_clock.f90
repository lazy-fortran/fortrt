!> Date, time and the time a program has used, from Linux.
module fortrt_clock
  use, intrinsic :: iso_fortran_env, only: int8, int16, int64, real64
  use, intrinsic :: iso_c_binding, only: c_loc
  use fortrt_boxes, only: fortrt_box, stride, extent, copy_bytes
  use fortrt_system, only: call_system, open_file, read_file, close_file, for_reading
  implicit none
  private
  public :: nanoseconds, real_time, steady_time, cpu_time_r8, system_clock_i1, system_clock_i2, system_clock_i4, system_clock_i8, &
               system_clock_r4, system_clock_r8, &
               date_and_time_any, &
            split_time, find_offset, fill_numbers

  integer, parameter :: real_time = 0, steady_time = 1, used_time = 2          !! clocks of Linux
  integer(int64), parameter :: second = 1000000000

contains

  function nanoseconds(clock) result(time)
    integer, intent(in) :: clock
    integer(int64) :: time, ignored
    integer(int64), target :: parts(2)
    parts = 0
    call call_system(228_int64, int(clock, int64), transfer(c_loc(parts), 0_int64), 0_int64, ignored)
    time = parts(1)*second + parts(2)
  end function nanoseconds

  subroutine cpu_time_r8(time)
    real(real64), intent(out) :: time
    time = nanoseconds(used_time)*1.0e-9_real64
  end subroutine cpu_time_r8

  ! The first argument decides: default integers get milliseconds, others nanoseconds

  subroutine system_clock_i1(count, count_rate, count_max)
    integer(int64), intent(out), optional :: count, count_max
    real(real64), intent(out), optional :: count_rate
    call system_clock_i2(count, count_rate, count_max)
    if (present(count)) count = -huge(1_int8)
  end subroutine system_clock_i1

  subroutine system_clock_i2(count, count_rate, count_max)       ! too short for a clock
    integer(int64), intent(out), optional :: count, count_max
    real(real64), intent(out), optional :: count_rate
    if (present(count)) count = -huge(1_int16)
    if (present(count_rate)) count_rate = 0
    if (present(count_max)) count_max = 0
  end subroutine system_clock_i2

  subroutine system_clock_i4(count, count_rate, count_max)
    integer(int64), intent(out), optional :: count, count_max
    real(real64), intent(out), optional :: count_rate
    if (present(count)) count = modulo(nanoseconds(steady_time)/1000000, 2147483648_int64)
    if (present(count_rate)) count_rate = 1000
    if (present(count_max)) count_max = 2147483647
  end subroutine system_clock_i4

  subroutine system_clock_i8(count, count_rate, count_max)
    integer(int64), intent(out), optional :: count, count_max
    real(real64), intent(out), optional :: count_rate
    if (present(count)) count = nanoseconds(steady_time)
    if (present(count_rate)) count_rate = 1.0e9_real64
    if (present(count_max)) count_max = huge(count_max)
  end subroutine system_clock_i8

  subroutine system_clock_r4(count, count_rate, count_max)
    integer(int64), intent(out), optional :: count, count_max
    real(real64), intent(out), optional :: count_rate
    call system_clock_i4(count, count_rate, count_max)
  end subroutine system_clock_r4

  subroutine system_clock_r8(count, count_rate, count_max)       ! only the rate is asked for, as a real
    integer(int64), intent(out), optional :: count, count_max
    real(real64), intent(out), optional :: count_rate
    call system_clock_i8(count, count_rate, count_max)
  end subroutine system_clock_r8

  subroutine date_and_time_any(date, time, zone, values)
    character(len=*), intent(out), optional :: date, time, zone
    type(fortrt_box), intent(in), optional :: values
    integer(int64) :: now, offset, t(8), v(8)
    character(len=1) :: sign
    now = nanoseconds(real_time)
    call find_offset(now/second, offset)
    call split_time(now/second + offset, t)
    v = [t(6), t(5), t(4), offset/60, t(3), t(2), t(1), modulo(now, second)/1000000]
    if (present(date)) date = digits(v(1), 4)//digits(v(2), 2)//digits(v(3), 2)
    if (present(time)) time = digits(v(5), 2)//digits(v(6), 2)//digits(v(7), 2)//'.'//digits(v(8), 3)
    sign = '+'
    if (offset < 0) sign = '-'
    if (present(zone)) zone = sign//digits(abs(v(4))/60, 2)//digits(modulo(abs(v(4)), 60_int64), 2)
    if (present(values)) call fill_numbers(values, v)
  end subroutine date_and_time_any

  !> Seconds since 1970 as second, minute, hour, day, month, year, day of the week from Sunday = 0 and day of the
  !> year from 0
  pure subroutine split_time(time, t)
    integer(int64), intent(in) :: time
    integer(int64), intent(out) :: t(8)
    integer(int64) :: seconds, days, era, day_of_era, year_of_era, day_of_year, month, leap
    days = (time - modulo(time, 86400_int64))/86400
    seconds = modulo(time, 86400_int64)
    t(1) = modulo(seconds, 60_int64)
    t(2) = modulo(seconds/60, 60_int64)
    t(3) = seconds/3600
    t(7) = modulo(days + 4, 7_int64)
    days = days + 719468                             ! since 1 March of the year 0
    era = (days - modulo(days, 146097_int64))/146097
    day_of_era = modulo(days, 146097_int64)
    year_of_era = (day_of_era - day_of_era/1460 + day_of_era/36524 - day_of_era/146096)/365
    day_of_year = day_of_era - (365*year_of_era + year_of_era/4 - year_of_era/100)
    month = (5*day_of_year + 2)/153
    t(4) = day_of_year - (153*month + 2)/5 + 1
    t(5) = month + merge(3, -9, month < 10)
    t(6) = year_of_era + 400*era + merge(1, 0, t(5) <= 2)
    leap = merge(1, 0, modulo(t(6), 4_int64) == 0 .and. (modulo(t(6), 100_int64) /= 0 .or. modulo(t(6), 400_int64) == 0))
    t(8) = merge(day_of_year - 306, day_of_year + 59 + leap, t(5) <= 2)
  end subroutine split_time

  subroutine fill_numbers(box, numbers)              ! an array of integers of any kind. The first bytes are the lowest ones
    type(fortrt_box), intent(in) :: box
    integer(int64), intent(in) :: numbers(:)
    integer(int64), target :: number
    integer :: i
    do i = 1, int(min(box%dimension(extent, 1), size(numbers, kind=int64)))
      number = numbers(i)
      call copy_bytes(box%address + (i - 1)*box%dimension(stride, 1), transfer(c_loc(number), 0_int64), &
                      min(box%length, 8_int64))
    end do
  end subroutine fill_numbers

  pure function digits(number, count) result(text)
    integer(int64), intent(in) :: number
    integer, intent(in) :: count
    character(len=count) :: text
    integer(int64) :: rest
    integer :: i
    rest = number
    do i = count, 1, -1
      text(i:i) = achar(48 + int(modulo(rest, 10_int64)))
      rest = rest/10
    end do
  end function digits

  !> Seconds between local time and that of Greenwich, from the file of the time zone (RFC 8536)
  subroutine find_offset(now, offset)
    integer(int64), intent(in) :: now
    integer(int64), intent(out) :: offset
    character(len=8192) :: text
    integer :: file, bytes, at, times, types, i, chosen
    integer(int64) :: counts(6)
    offset = 0
    call open_file('/etc/localtime', for_reading, file)
    if (file < 0) return
    call read_file(file, text, bytes)
    call close_file(file)
    if (bytes < 88 .or. text(1:4) /= 'TZif') return
    at = 0
    call read_counts(text, at, counts)
    if (text(5:5) >= '2') then                       ! a second table with times of 8 bytes follows the first one
      at = 44 + int(counts(4)*5 + counts(5)*6 + counts(6) + counts(3)*8 + counts(2) + counts(1))
      if (at + 44 > bytes) return
      call read_counts(text, at, counts)
      times = int(counts(4))
      types = at + 44 + 9*times
      if (types + 6*int(counts(5)) > bytes) return
      chosen = 0
      do i = 1, times
        if (number_of(text(at + 37 + 8*i:at + 44 + 8*i)) <= now) chosen = ichar(text(at + 44 + 8*times + i:at + 44 + 8*times + i))
      end do
      offset = number_of(text(types + 6*chosen + 1:types + 6*chosen + 4))
    end if
  end subroutine find_offset

  subroutine read_counts(text, at, counts)
    character(len=*), intent(in) :: text
    integer, intent(in) :: at
    integer(int64), intent(out) :: counts(6)
    integer :: i
    do i = 1, 6
      counts(i) = number_of(text(at + 17 + 4*i:at + 20 + 4*i))
    end do
  end subroutine read_counts

  pure function number_of(text) result(number)       ! the highest byte first, with a sign
    character(len=*), intent(in) :: text
    integer(int64) :: number
    integer :: i
    number = 0
    if (ichar(text(1:1)) > 127) number = -1
    do i = 1, len(text)
      number = ior(shiftl(number, 8), int(ichar(text(i:i)), int64))
    end do
  end function number_of

end module fortrt_clock
