!> The arithmetic with 113 and 64 bits, text in both directions and integers with 128 bits against those of the compiler.
program test_wide_numbers
  use, intrinsic :: iso_fortran_env, only: int32, int64, real32, real64
  use, intrinsic :: ieee_arithmetic, only: ieee_round_type, ieee_set_rounding_mode, ieee_nearest, ieee_up, ieee_down, ieee_to_zero
  use fortrt_wide_numbers
  use fortrt_wide, only: operate, compare, root, from_real, to_real, from_integer, to_integer, change_kind, operate_long, &
                         compare_long, shift_long, long_to_real, long_from_real, &
                         long_to_wide, long_from_wide
  implicit none
  integer, parameter :: r10 = selected_real_kind(18), r16 = 16, i16 = 16, draws = 40000
  integer :: i, wrong = 0
  real(r16) :: a, b
  integer(i16) :: m, n

  do i = 1, draws
    call draw(a)
    call draw(b)
    if (mod(i, 3) == 0) b = a*(1 + scale(real(mod(i, 7), r16), -100))      ! differences lose almost all digits
    if (mod(i, 50) == 0) b = sign(0.0_r16, b)        ! both are 0 in every 350th round
    if (mod(i, 7) == 0) a = sign(0.0_r16, a)
    call check_arithmetic(a, b)
    call check_bits(a, b, 16, a + b, 'operate: a + b')
    call check_bits(a, b, 17, a - b, 'operate: a - b')
    call check_bits(a, b, 18, a*b, 'operate: a*b')
    call check_bits(a, b, 19, a/b, 'operate: a/b')
    call check_bits(a, -nearest(a, 1.0), 16, a - nearest(a, 1.0), 'operate: neighbours')
    call check_bits(nearest(a, -1.0), a, 19, nearest(a, -1.0)/a, 'operate: quotient below 1')
    call check_conversions(a)
    call check_root(abs(a))
    call check_root(anint(1.0e15_r16*fraction(a))**2)          ! exact, and its neighbours
    call check_root(nearest(anint(1.0e15_r16*fraction(a))**2 + 1, -1.0))
    call check_root(nearest(anint(1.0e15_r16*fraction(a))**2, 1.0))
    call check_direction(ieee_up, ', upwards', a, b)
    call check_direction(ieee_down, ', downwards', a, b)
    call check_direction(ieee_to_zero, ', to zero', a, b)
    call check_order(a, b)
    call check_order(-a, -b)
    call check_order(a, nearest(a, 1.0))
    call check_order(a, a)
    if (precision(1.0_r10) == 18) call check_short_arithmetic(real(a, r10), real(b, r10))
    if (mod(i, 20) == 0 .and. abs(a) <= huge(a)) call check_text(abs(a))
    call draw_integer(m)
    call draw_integer(n)
    if (n == 0) n = 3
    if (mod(i, 9) == 0 .and. m /= 0) n = m
    call check_integers(m, n, mod(i, 128))
  end do
  if (wrong > 0) error stop 'wide numbers: results differ from those of the compiler'
  print *, 'wide numbers: ok'

contains

  subroutine draw(x)                                 ! also subnormal numbers
    real(r16), intent(out) :: x
    real(real64) :: h(4)
    integer :: e
    call random_number(h)
    x = 1 + h(1) + h(2)*2.0_r16**(-53)
    e = int((h(3) - 0.5_real64)*60)
    if (h(4) < 0.2_real64) e = int((h(3) - 0.5_real64)*33000)
    x = scale(x, e)
    if (h(2) < 0.5_real64) x = -x
  end subroutine draw

  subroutine draw_integer(x)
    integer(i16), intent(out) :: x
    real(real64) :: h(5)
    call random_number(h)
    x = int(h(1)*2.0_real64**30, i16)*2_i16**90 + int(h(2)*2.0_real64**30, i16)*2_i16**50 + int(h(3)*2.0_real64**30, i16)
    x = shifta(x, int(h(4)*120))
    if (h(5) > 0.5_real64) x = -x
  end subroutine draw_integer

  subroutine report(is_right, name)
    logical, intent(in) :: is_right
    character(*), intent(in) :: name
    if (is_right) return
    wrong = wrong + 1
    if (wrong < 10) print *, 'wrong: ', name
  end subroutine report

  function unpacked(x) result(y)
    real(r16), intent(in) :: x
    type(wide_number) :: y
    integer(int64) :: both(2)
    both = transfer(x, both)
    call unpack_wide(16, both(1), both(2), y)
  end function unpacked

  function packed(x) result(y)
    type(wide_number), intent(in) :: x
    real(r16) :: y
    integer(int64) :: both(2)
    call pack_wide(16, x, both(1), both(2))
    y = transfer(both, y)
  end function packed

  elemental function same(x, y) result(answer)
    real(r16), intent(in) :: x, y
    logical :: answer
    answer = x == y .or. (x /= x .and. y /= y)
  end function same

  subroutine check_bits(a, b, operation, expected, name)
    real(r16), intent(in) :: a, b, expected
    integer, intent(in) :: operation
    character(*), intent(in) :: name
    integer(int64) :: c(2)
    call operate(operation, 16, c, transfer(b, c), transfer(a, c))
    if (expected /= expected) call report(same(transfer(c, a), expected), name)
    if (expected == expected) call report(all(c == transfer(expected, c)), name)      ! also the sign of 0
  end subroutine check_bits

  !> The numbers are volatile, so that the compiler calculates all results anew in this direction
  subroutine check_direction(direction, name, given_a, given_b)
    type(ieee_round_type), intent(in) :: direction
    character(*), intent(in) :: name
    real(r16), intent(in) :: given_a, given_b
    real(r16), volatile :: a, b, c, tiny_one, large
    real(r10), volatile :: x, y, z
    real(real64), volatile :: double
    real(real32), volatile :: single
    integer(int64) :: bits, wide(2)
    integer :: k
    a = given_a
    b = given_b
    tiny_one = scale(1.0_r16, -16490)
    large = huge(large)
    call ieee_set_rounding_mode(direction)
    c = a + b
    call check_bits((a), (b), 16, (c), 'a + b'//name)
    c = a - b
    call check_bits((a), (b), 17, (c), 'a - b'//name)
    c = a - a
    call check_bits((a), (a), 17, (c), 'a - a'//name)
    c = a*b
    call check_bits((a), (b), 18, (c), 'a*b'//name)
    c = a/b
    call check_bits((a), (b), 19, (c), 'a/b'//name)
    c = tiny_one*a
    call check_bits((tiny_one), (a), 18, (c), 'very small'//name)
    c = large*a
    call check_bits((large), (a), 18, (c), 'very large'//name)
    double = real(a, real64)
    call to_real(16, 8, bits, transfer((a), wide))
    call report(bits == transfer((double), bits) .or. a /= a, 'real(a, 8)'//name)
    single = real(a, real32)
    call to_real(16, 4, bits, transfer((a), wide))
    call report(int(bits, int32) == transfer((single), 1_int32) .or. a /= a, 'real(a, 4)'//name)
    if (precision(1.0_r10) == 18) then
      x = real(a, r10)
      call change_kind(16, 10, wide, transfer((a), wide))
      call check_short(wide, (x), 'real(a, 10)'//name)
      y = real(b, r10)
      do k = 16, 19
        if (k == 16) z = x + y
        if (k == 17) z = x - y
        if (k == 18) z = x*y
        if (k == 19) z = x/y
        call operate(k, 10, wide, transfer((y), wide, 2), transfer((x), wide, 2))
        call check_short(wide, (z), achar(iachar('0') + k - 16)//' of kind 10'//name)
      end do
    end if
    call ieee_set_rounding_mode(ieee_nearest)
  end subroutine check_direction

  subroutine check_short(c, expected, name)
    integer(int64), intent(in) :: c(2)
    real(r10), intent(in) :: expected
    character(*), intent(in) :: name
    integer(int64) :: bits(2)
    bits = transfer(expected, bits, 2)
    call report((c(1) == bits(1) .and. iand(ieor(c(2), bits(2)), 65535_int64) == 0) .or. expected /= expected, name)
  end subroutine check_short

  subroutine check_root(a)
    real(r16), intent(in) :: a
    integer(int64) :: c(2)
    call root(16, c, transfer(a, c))
    call report(all(c == transfer(sqrt(a), c)) .or. a /= a, 'root')
  end subroutine check_root

  subroutine check_conversions(a)
    real(r16), intent(in) :: a
    integer(int64) :: c(2), bits, n
    real(real64) :: x
    real(r16) :: middle
    integer :: i
    x = real(fraction(a), real64)
    call from_real(16, c, x)
    call report(all(c == transfer(real(x, r16), c)), 'real(real64, 16)')
    do i = -1, 2                                     ! the middle of two numbers and its neighbours
      middle = real(x, r16)
      if (i < 2) middle = middle + spacing(x)*0.5_r16
      if (abs(i) == 1) middle = nearest(middle, real(i))
      call to_real(16, 8, bits, transfer(middle, c))
      call report(bits == transfer(real(middle, real64), bits), 'real(real(16), 8)')
    end do
    n = int(scale(fraction(a), mod(abs(exponent(a)), 63)), int64)
    call from_integer(16, c, n)
    call report(all(c == transfer(real(n, r16), c)), 'real(int64, 16)')
    if (abs(a) < 9.0e18_r16) call report(to_integer(16, transfer(a, c)) == int(a, int64), 'int(real(16))')
  end subroutine check_conversions

  subroutine check_order(a, b)
    real(r16), intent(in) :: a, b
    integer(int64) :: x(2), y(2)
    logical :: is_true(6)
    integer :: k
    x = transfer(a, x)
    y = transfer(b, y)
    is_true = [a == b, a /= b, a < b, a <= b, a > b, a >= b]
    do k = 1, 6
      call report(compare(26 + k, 16, y, x) == merge(1, 0, is_true(k)), 'compare')
    end do
  end subroutine check_order

  subroutine check_arithmetic(a, b)
    real(r16), intent(in) :: a, b
    type(wide_number) :: z
    integer(int64) :: bits
    call add_numbers(unpacked(a), unpacked(b), z)
    call report(same(packed(z), a + b), 'a + b')
    call multiply_numbers(unpacked(a), unpacked(b), z)
    call report(same(packed(z), a*b), 'a*b')
    call divide_numbers(unpacked(a), unpacked(b), z)
    call report(same(packed(z), a/b), 'a/b')
    call root_of_number(unpacked(abs(a)), z)
    call report(same(packed(z), sqrt(abs(a))), 'sqrt(a)')
    call pack_short(8, unpacked(a), bits)
    call report(same(real(transfer(bits, 1.0_real64), r16), real(real(a, real64), r16)), 'real(a, 8)')
    call pack_short(4, unpacked(a), bits)
    call report(same(real(transfer(int(bits, int32), 1.0_real32), r16), real(real(a, real32), r16)), 'real(a, 4)')
  end subroutine check_arithmetic

  function short_unpacked(x) result(y)
    real(r10), intent(in) :: x
    type(wide_number) :: y
    integer(int64) :: both(2)
    both = 0
    both = transfer(x, both, 2)
    call unpack_wide(10, both(1), iand(both(2), 65535_int64), y)
  end function short_unpacked

  function short_packed(x) result(y)
    type(wide_number), intent(in) :: x
    real(r10) :: y
    integer(int64) :: both(2)
    call pack_wide(10, x, both(1), both(2))
    y = transfer(both, y)
  end function short_packed

  subroutine check_short_arithmetic(a, b)
    real(r10), intent(in) :: a, b
    type(wide_number) :: z
    call add_numbers(short_unpacked(a), short_unpacked(b), z)
    call report(same(real(short_packed(z), r16), real(a + b, r16)), 'a + b of kind 10')
    call multiply_numbers(short_unpacked(a), short_unpacked(b), z)
    call report(same(real(short_packed(z), r16), real(a*b, r16)), 'a*b of kind 10')
    call divide_numbers(short_unpacked(a), short_unpacked(b), z)
    call report(same(real(short_packed(z), r16), real(a/b, r16)), 'a/b of kind 10')
    call root_of_number(short_unpacked(abs(a)), z)
    call report(same(real(short_packed(z), r16), real(sqrt(abs(a)), r16)), 'sqrt(a) of kind 10')
  end subroutine check_short_arithmetic

  subroutine check_text(a)
    real(r16), intent(in) :: a
    character(len=60) :: line
    character(len=1) :: text(60), digit(digit_limit)
    type(wide_number) :: z
    real(r16) :: c
    integer :: k, behind, count, point
    write (line, '(es50.35e4)') a
    line = adjustl(line)
    read (line, *) c
    do k = 1, 60
      text(k) = line(k:k)
    end do
    call read_wide(text, 1, len_trim(line), z, behind)
    call report(same(packed(z), c) .and. behind == len_trim(line) + 1, 'read '//trim(line))
    if (.not. a > 0) return
    write (line, '(es50.42e4)') a
    line = adjustl(line)
    call find_wide_digits(unpacked(a), 0, digit, count, point)
    read (line(index(line, 'E') + 1:), *) k
    call report(line(1:1) == digit(1) .and. all([(line(k:k), k = 3, 30)] == digit(2:29)), 'digits of '//trim(line))
    read (line(index(line, 'E') + 1:), *) k
    call report(point == k + 1, 'exponent of '//trim(line))
    do k = 20, 60, 20
      call check_first_digits(unpacked(a), k)
    end do
    call check_middle(unpacked(a))
  end subroutine check_text

  !> With fewer digits the first ones are the same, and what follows is on the same side of a half
  subroutine check_first_digits(x, needed)
    type(wide_number), intent(in) :: x
    integer, intent(in) :: needed
    character(len=1) :: all(digit_limit), some(digit_limit)
    integer :: count, given, point, first, k
    logical :: is_same
    call find_wide_digits(x, 0, all, count, first)
    call find_wide_digits(x, needed, some, given, point)
    is_same = point == first
    do k = 1, needed + 1
      if (k <= count .and. k <= given) is_same = is_same .and. all(k) == some(k)
      if (k <= count .neqv. k <= given) is_same = .false.
    end do
    if (any(all(needed + 2:count) /= '0') .neqv. any(some(needed + 2:given) /= '0')) is_same = .false.
    call report(is_same, 'first digits')
  end subroutine check_first_digits

  !> The middle of two numbers, written with all of its digits, and with a digit more
  subroutine check_middle(x)
    type(wide_number), intent(in) :: x
    type(wide_number) :: middle, z
    character(len=1) :: text(digit_limit + 100)       ! the smallest numbers get more digits by it
    integer :: count, point, behind, k
    character(len=8) :: power
    middle = x
    middle%low = ior(middle%low, 16384_int64)
    call find_wide_digits(middle, 0, text, count, point)
    if (count > 900) return
    write (power, '(a, i0)') 'e', point - count
    do k = 1, 8
      text(count + k) = power(k:k)
    end do
    call read_wide(text, 1, count + len_trim(power), z, behind)
    call report(z%exponent == middle%exponent .and. z%high == middle%high .and. z%low == middle%low, 'the middle')
    write (power, '(a, i0)') '1e', point - count - 1
    do k = 1, 8
      text(count + k) = power(k:k)
    end do
    call read_wide(text, 1, count + len_trim(power), z, behind)
    call report(z%exponent == middle%exponent .and. z%high == middle%high .and. z%low > middle%low, 'behind the middle')
  end subroutine check_middle

  function halves(x) result(both)
    integer(i16), intent(in) :: x
    integer(int64) :: both(2)
    both = transfer(x, both)
  end function halves

  subroutine check_operation(operation, a, b, expected, name)
    integer, intent(in) :: operation
    integer(i16), intent(in) :: a, b, expected
    character(*), intent(in) :: name
    integer(int64) :: c(2)
    call operate_long(operation, c, halves(b), halves(a))
    call report(all(c == halves(expected)), name)
  end subroutine check_operation

  subroutine check_integers(a, b, by)
    integer(i16), intent(in) :: a, b
    integer, intent(in) :: by
    integer(i16), parameter :: half = 2_i16**65
    integer(int64) :: c(2), bits
    integer :: k
    logical :: is_true(6)
    real(real64) :: x
    call check_operation(16, a/2, b/2, a/2 + b/2, 'integers: a + b')
    call check_operation(17, a/2, b/2, a/2 - b/2, 'integers: a - b')
    call check_operation(18, a/half, b/half, (a/half)*(b/half), 'integers: a*b')
    call check_operation(19, a, b, a/b, 'integers: a/b')
    call check_operation(20, a, b, mod(a, b), 'integers: mod(a, b)')
    is_true = [a == b, a /= b, a < b, a <= b, a > b, a >= b]
    do k = 1, 6
      call report(compare_long(26 + k, halves(b), halves(a)) == merge(1, 0, is_true(k)), 'integers: comparison')
    end do
    call shift_long(24, 1, c, by, halves(a))
    call report(all(c == halves(ishft(a, by))), 'integers: ishft(a, n)')
    call shift_long(25, 0, c, by, halves(a))
    call report(all(c == halves(ishft(a, -by))), 'integers: ishft(a, -n)')
    call shift_long(25, 1, c, by, halves(a))
    call report(all(c == halves(shifta(a, by))), 'integers: shifta(a, n)')
    call long_to_real(8, bits, halves(a))
    call report(abs(transfer(bits, x) - real(a, real64)) <= 0, 'real(integer)')
    x = real(a, real64)/3
    call long_from_real(c, x)
    call report(all(c == halves(int(x, i16))), 'int(real)')
    call long_to_wide(16, c, halves(a))
    call report(same(transfer(c, 1.0_r16), real(a, r16)), 'real(integer, 16)')
    call long_from_wide(16, c, transfer(real(a, r16)/7, c))
    call report(all(c == halves(int(real(a, r16)/7, i16))), 'int(real of kind 16)')
  end subroutine check_integers
end program test_wide_numbers
