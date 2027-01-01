!> Intrinsic functions that are no single operation of the processor. The compiler finds them by their name and the type of the
!> first argument: _i8 integers with 64 bits, _r8 reals with 64 bits, _t texts, _any arrays of any type.
module fortrt_intrinsics
  use, intrinsic :: iso_fortran_env, only: int64, real64
  implicit none
  private
  public :: high_product_i8
  public :: leadz_i8, trailz_i8, popcnt_i8, poppar_i8, ishftc_i8, modulo_i8, power_i8_i8, power_u8_u8, &
            aint_r8, anint_r8, nint_r8, dim_i8, dim_r8, floor_r8, ceiling_r8, mod_r8, modulo_r8, &
            adjustl_t, adjustr_t, repeat_t, f_c_string_t, scan_t, verify_t, index_t

contains

  !> Zeros in front of the first 1 of 64 bits
  pure function leadz_i8(i) result(count)
    integer(int64), intent(in) :: i
    integer :: count
    integer(int64) :: ones
    ones = ior(i, ishft(i, -1))                      ! from the first bit on
    ones = ior(ones, ishft(ones, -2))
    ones = ior(ones, ishft(ones, -4))
    ones = ior(ones, ishft(ones, -8))
    ones = ior(ones, ishft(ones, -16))
    ones = ior(ones, ishft(ones, -32))
    count = 64 - popcnt_i8(ones)
  end function leadz_i8

  !> The upper 64 bits of the product of two numbers without sign. ffc has an instruction in place of its calls
  pure function high_product_i8(a, b) result(high)
    integer(int64), intent(in) :: a, b
    integer(int64) :: high
    integer(int64), parameter :: half = 2_int64**32 - 1
    integer(int64) :: a_high, a_low, b_high, b_low, middle, carry
    a_high = ishft(a, -32)
    a_low = iand(a, half)
    b_high = ishft(b, -32)
    b_low = iand(b, half)
    middle = a_high*b_low + ishft(a_low*b_low, -32)
    carry = iand(middle, half) + a_low*b_high
    high = a_high*b_high + ishft(middle, -32) + ishft(carry, -32)
  end function high_product_i8

  !> i**n. A result with more bits loses the first ones, as with repeated multiplication
  pure function power_i8_i8(i, n) result(power)
    integer(int64), intent(in) :: i, n
    integer(int64) :: power, square, rest
    if (n < 0) then
      power = 0
      if (i == 0) power = 1/i                        ! undefined, ends the program like a division by 0
      if (i == 1 .or. (i == -1 .and. .not. btest(n, 0))) power = 1
      if (i == -1 .and. btest(n, 0)) power = -1
      return
    end if
    power = 1
    square = i
    rest = n
    do while (rest > 0)
      if (btest(rest, 0)) power = power*square
      square = square*square
      rest = ishft(rest, -1)
    end do
  end function power_i8_i8

  !> Integers without sign as the same bits
  pure function power_u8_u8(i, n) result(power)
    integer(int64), intent(in) :: i, n
    integer(int64) :: power, square, rest
    power = 1
    square = i
    rest = n
    do while (rest /= 0)
      if (btest(rest, 0)) power = power*square
      square = square*square
      rest = ishft(rest, -1)
    end do
  end function power_u8_u8

  pure function trailz_i8(i) result(count)
    integer(int64), intent(in) :: i
    integer :: count
    count = popcnt_i8(iand(not(i), i - 1))           ! the zeros at the end as ones
  end function trailz_i8

  pure function popcnt_i8(i) result(count)
    integer(int64), intent(in) :: i
    integer :: count
    integer(int64), parameter :: pairs = 6148914691236517205_int64, fours = 3689348814741910323_int64, &
                                 eights = 1085102592571150095_int64            ! every second bit, two, four of them
    integer(int64) :: sums
    sums = i - iand(ishft(i, -1), pairs)             ! of two bits, of four and so on
    sums = iand(sums, fours) + iand(ishft(sums, -2), fours)
    sums = iand(sums + ishft(sums, -4), eights)
    sums = sums + ishft(sums, -8)
    sums = sums + ishft(sums, -16)
    count = int(iand(sums + ishft(sums, -32), 127_int64))
  end function popcnt_i8

  pure function poppar_i8(i) result(odd)
    integer(int64), intent(in) :: i
    integer :: odd
    odd = iand(popcnt_i8(i), 1)
  end function poppar_i8

  !> The lowest size bits turned to the left, the others stay
  pure function ishftc_i8(i, shift, size) result(turned)
    integer(int64), intent(in) :: i, shift, size
    integer(int64) :: turned, by, mask, part
    mask = -1
    if (size < 64) mask = ishft(1_int64, int(size)) - 1
    by = modulo(shift, size)
    part = iand(i, mask)
    turned = ior(iand(i, not(mask)), iand(ior(ishft(part, int(by)), ishft(part, int(by - size))), mask))
  end function ishftc_i8

  !> The remainder with the sign of p
  pure function modulo_i8(a, p) result(rest)
    integer(int64), intent(in) :: a, p
    integer(int64) :: rest
    rest = mod(a, p)
    if (rest /= 0 .and. ieor(rest, p) < 0) rest = rest + p
  end function modulo_i8

  pure function adjustl_t(string) result(text)
    character(len=*), intent(in) :: string
    character(len=len(string)) :: text
    integer :: first
    do first = 1, len(string)
      if (string(first:first) /= ' ') exit
    end do
    text = string(first:)
  end function adjustl_t

  pure function adjustr_t(string) result(text)
    character(len=*), intent(in) :: string
    character(len=len(string)) :: text
    integer :: last
    last = len_trim(string)
    text = ' '
    text(len(string) - last + 1:) = string(1:last)
  end function adjustr_t

  pure function repeat_t(string, ncopies) result(text)
    character(len=*), intent(in) :: string
    integer(int64), intent(in) :: ncopies
    character(len=len(string)*ncopies) :: text
    integer(int64) :: i, n
    n = len(string)
    do i = 0, ncopies - 1
      text(i*n + 1:(i + 1)*n) = string
    end do
  end function repeat_t

  pure function f_c_string_t(string, asis) result(text)
    character(len=*), intent(in) :: string
    logical, intent(in), optional :: asis
    character(len=:), allocatable :: text
    integer :: n
    n = len_trim(string)
    if (present(asis)) then
      if (asis) n = len(string)
    end if
    text = string(1:n)//achar(0)
  end function f_c_string_t

  pure function scan_t(string, set, back) result(place)
    character(len=*), intent(in) :: string, set
    logical, intent(in), optional :: back
    integer :: place
    place = find_letter(string, set, back, .true.)
  end function scan_t

  pure function verify_t(string, set, back) result(place)
    character(len=*), intent(in) :: string, set
    logical, intent(in), optional :: back
    integer :: place
    place = find_letter(string, set, back, .false.)
  end function verify_t

  pure function find_letter(string, set, back, is_member) result(place)
    character(len=*), intent(in) :: string, set
    logical, intent(in), optional :: back
    logical, intent(in) :: is_member
    integer :: place, i, k, code
    integer(int64) :: members(0:3)                   ! one bit for each letter
    logical :: from_end, found, has_members
    from_end = .false.
    if (present(back)) from_end = back
    place = 0
    has_members = len(string) > 2 .and. len(set) > 4
    if (has_members) then
      members = 0
      do k = 1, len(set)
        code = ichar(set(k:k))
        members(code/64) = ibset(members(code/64), mod(code, 64))
      end do
    end if
    do i = 1, len(string)
      if (has_members) then
        code = ichar(string(i:i))
        found = btest(members(code/64), mod(code, 64))
      else
        found = .false.
        do k = 1, len(set)
          found = string(i:i) == set(k:k)
          if (found) exit
        end do
      end if
      if (found .eqv. is_member) then
        place = i
        if (.not. from_end) return
      end if
    end do
  end function find_letter

  pure function index_t(string, substring, back) result(place)
    character(len=*), intent(in) :: string, substring
    logical, intent(in), optional :: back
    integer :: place, i, n
    logical :: from_end
    from_end = .false.
    if (present(back)) from_end = back
    place = 0
    n = len(substring)
    do i = 1, len(string) - n + 1
      if (string(i:i + n - 1) == substring) then
        place = i
        if (.not. from_end) return
      end if
    end do
  end function index_t

  ! ------ Reals to integers. From 2**52 on every real is one

  pure elemental function aint_r8(a) result(x)
    real(real64), intent(in) :: a
    real(real64) :: x
    x = a
    if (abs(a) < 2.0_real64**52) x = sign(real(int(a, int64), real64), a)
  end function aint_r8

  pure elemental function anint_r8(a) result(x)      ! a half goes away from 0
    real(real64), intent(in) :: a
    real(real64) :: x
    x = aint_r8(a)
    if (abs(a - x) >= 0.5_real64) x = x + sign(1.0_real64, a)
  end function anint_r8

  pure elemental function nint_r8(a) result(i)
    real(real64), intent(in) :: a
    integer(int64) :: i
    i = int(a, int64)
    if (abs(a) >= 2.0_real64**52) return
    if (abs(a - i) >= 0.5_real64) i = i + merge(1, -1, a > 0)
  end function nint_r8

  pure elemental function floor_r8(a) result(i)
    real(real64), intent(in) :: a
    integer(int64) :: i
    i = int(a, int64)
    if (i > a) i = i - 1
  end function floor_r8

  pure elemental function ceiling_r8(a) result(i)
    real(real64), intent(in) :: a
    integer(int64) :: i
    i = int(a, int64)
    if (i < a) i = i + 1
  end function ceiling_r8

  !> a - int(a/p) p, without any rounding: a long division of the mantissas
  pure elemental function mod_r8(a, p) result(rest)
    real(real64), intent(in) :: a, p
    real(real64) :: rest
    integer(int64) :: x, y
    integer :: i, k, step

    rest = a
    if (abs(a) < abs(p)) return
    if (.not. (abs(a) <= huge(a) .and. abs(p) > 0)) then
      rest = (a*p)/(a*p)                             ! NaN
      return
    end if
    call divide_exponent(abs(a), x, i)
    call divide_exponent(abs(p), y, k)
    x = mod(x, y)
    do while (i > k .and. x > 0)
      step = min(i - k, 10)
      x = mod(ishft(x, step), y)
      i = i - step
    end do
    if (x == 0) k = 0
    rest = real(x, real64)                           ! x 2**k in two steps, as 2**k can be too small
    if (k < -1000) rest = transfer(ishft(int(k + 1123, int64), 52), rest)*rest*2.0_real64**(-100)
    if (k >= -1000) rest = transfer(ishft(int(k + 1023, int64), 52), rest)*rest
    rest = sign(rest, a)
  end function mod_r8

  pure subroutine divide_exponent(a, mantissa, exponent)         ! a = mantissa 2**exponent
    real(real64), intent(in) :: a
    integer(int64), intent(out) :: mantissa
    integer, intent(out) :: exponent
    integer(int64) :: bits
    bits = transfer(a, bits)
    mantissa = iand(bits, 2_int64**52 - 1)
    exponent = int(ishft(bits, -52)) - 1075
    if (exponent > -1075) mantissa = mantissa + 2_int64**52
    if (exponent == -1075) exponent = -1074
  end subroutine divide_exponent

  pure elemental function modulo_r8(a, p) result(rest)           ! a - floor(a/p) p
    real(real64), intent(in) :: a, p
    real(real64) :: rest
    rest = mod_r8(a, p)
    if (rest == 0) rest = sign(rest, p)
    if (rest /= 0 .and. (rest < 0 .neqv. p < 0)) rest = rest + p
  end function modulo_r8

  pure elemental function dim_i8(x, y) result(difference)        ! 0 for a negative difference
    integer(int64), intent(in) :: x, y
    integer(int64) :: difference
    difference = 0
    if (x > y) difference = x - y
  end function dim_i8

  pure elemental function dim_r8(x, y) result(difference)
    real(real64), intent(in) :: x, y
    real(real64) :: difference
    difference = 0
    if (.not. x <= y) difference = x - y
  end function dim_r8

end module fortrt_intrinsics
