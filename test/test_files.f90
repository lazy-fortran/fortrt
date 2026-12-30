!> Files by the statements of Fortran alone, so that every compiler can run it and tell what is right. On FortOS it tests
!> fortos/fortrt_system.f90: `make test-program` there runs the program that `ffc --system=fortos` makes of this file.
program test_files
  use, intrinsic :: iso_fortran_env, only: int8, int64, iostat_end
  implicit none
  character(len=*), parameter :: folder = '/tmp/', name = folder//'fortrt files.txt'
  integer :: failures = 0

  call lines()
  call bytes()
  call long_content()
  call direct()
  call names()
  call scratch()
  call home()
  if (failures == 0) print '(a)', 'All files work'
  if (failures > 0) print '(a)', 'Not all files work'
  if (failures > 0) error stop 1

contains

  subroutine check(is_right, what)
    logical, intent(in) :: is_right
    character(len=*), intent(in) :: what
    if (is_right) return
    failures = failures + 1
    print '(a)', 'wrong: '//what
  end subroutine check

  subroutine lines()
    character(len=40) :: line
    integer :: unit, ios, n, k
    logical :: is_there
    open (newunit=unit, file=name, status='replace', action='write', iostat=ios)
    call check(ios == 0, 'a new file')
    write (unit, '(a)') 'first'
    write (unit, '(a, i0)') 'number ', 42
    close (unit)
    open (newunit=unit, file=name, status='old', position='append', action='write', iostat=ios)
    call check(ios == 0, 'a file to append to')
    write (unit, '(a)') 'last'
    close (unit)
    inquire (file=name, exist=is_there, size=n)
    call check(is_there .and. n == 21, 'its size')
    open (newunit=unit, file=name, status='old', action='read')
    read (unit, '(a)') line
    call check(line == 'first', 'the first line')
    read (unit, '(7x, i2)') k
    call check(k == 42, 'the number')
    read (unit, '(a)') line
    call check(line == 'last', 'the appended line')
    read (unit, '(a)', iostat=ios) line
    call check(ios == iostat_end, 'the end')
    rewind (unit)
    read (unit, '(a)') line
    call check(line == 'first', 'the first line again')
    close (unit)
    open (newunit=unit, file=name, status='replace')
    write (unit, '(a)') 'new'
    close (unit)
    inquire (file=name, size=n)
    call check(n == 4, 'nothing of the old content in a replaced file')
    open (newunit=unit, file=name, status='new', iostat=ios)
    call check(ios /= 0, 'a new file must not be there')
    open (newunit=unit, file=folder//'missing', status='old', iostat=ios)
    call check(ios /= 0, 'an old file must be there')
  end subroutine lines

  subroutine bytes()
    integer(int8) :: some(5), part(3)
    integer :: unit
    integer(int64) :: n
    some = [integer(int8) :: 0, -1, 10, 13, 127]
    open (newunit=unit, file=name, access='stream', form='unformatted', status='replace')
    write (unit) some
    write (unit, pos=2) 7_int8
    write (unit, pos=9) 9_int8
    read (unit, pos=1) part
    call check(all(part == [integer(int8) :: 0, 7, 10]), 'a byte written in the middle')
    read (unit, pos=6) part
    call check(all(part == 0), 'zeros in front of a byte behind the end')
    inquire (unit=unit, size=n)
    call check(n == 9, 'the size of an open file')
    close (unit)
    inquire (file=name, size=n)
    call check(n == 9, 'and when it is closed')
  end subroutine bytes

  !> More than a message to the store holds
  subroutine long_content()
    integer, parameter :: n = 700001
    integer, allocatable :: written(:), found(:)
    integer :: unit, k
    integer(int64) :: length
    allocate (written(n), found(n))
    do k = 1, n
      written(k) = 7919*k
    end do
    open (newunit=unit, file=name, access='stream', form='unformatted', status='replace', action='write')
    write (unit) written
    close (unit)
    inquire (file=name, size=length)
    call check(length == 4_int64*n, 'the size of a long file')
    open (newunit=unit, file=name, access='stream', form='unformatted', status='old')
    read (unit) found
    call check(all(found == written), 'its content')
    write (unit, pos=4*(n - 1) + 1) -5
    read (unit, pos=1) found
    call check(all(found(:n - 1) == written(:n - 1)) .and. found(n) == -5, 'with a change at its end')
    close (unit, status='delete')
  end subroutine long_content

  subroutine direct()
    integer :: unit, k, value
    open (newunit=unit, file=name, access='direct', recl=4, form='unformatted', status='replace')
    do k = 5, 1, -1
      write (unit, rec=k) k*k
    end do
    close (unit)
    open (newunit=unit, file=name, access='direct', recl=4, form='unformatted', status='old', action='read')
    read (unit, rec=4) value
    call check(value == 16, 'a record of a direct file')
    close (unit)
  end subroutine direct

  subroutine names()
    integer :: unit, number
    logical :: is_there, is_open
    open (newunit=unit, file=name, status='old')
    inquire (file=name, opened=is_open, number=number)
    call check(is_open .and. number == unit, 'the unit of a name')
    inquire (file=folder//'other', opened=is_open, exist=is_there)
    call check(.not. is_open .and. .not. is_there, 'a name of nothing')
    close (unit, status='delete')
    inquire (file=name, exist=is_there)
    call check(.not. is_there, 'a deleted file')
  end subroutine names

  subroutine scratch()
    integer :: unit, k
    character(len=300) :: file
    logical :: is_there
    open (newunit=unit, status='scratch')
    write (unit, '(i0)') 17
    rewind (unit)
    read (unit, *) k
    call check(k == 17, 'a scratch file')
    inquire (unit=unit, name=file)
    close (unit)
    is_there = .false.
    if (len_trim(file) > 0) inquire (file=file, exist=is_there)
    call check(.not. is_there, 'which is gone when it is closed')
  end subroutine scratch
  subroutine home()                                  ! where programs keep the files of their person
    character(len=300) :: folder
    integer :: length
    call get_environment_variable('HOME', folder, length)
    call check(length > 1 .and. folder(1:1) == '/', 'the folder of the person')
  end subroutine home
end program test_files
