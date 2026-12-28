!> Bits of integers of kind 16.
module fortrt_wide_bits
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  private
  integer, parameter :: i16 = 16
  public :: popcnt_i16, poppar_i16, leadz_i16, trailz_i16, ibits_i16, ishftc_i16, mvbits_i16, maskl_i16, maskr_i16, &
            dshiftl_i16, dshiftr_i16, bge_i16, bgt_i16, ble_i16, blt_i16

contains

  pure function words(i) result(both)                ! the second one has the sign
    integer(i16), intent(in) :: i
    integer(int64) :: both(2)
    both = transfer(i, both)
  end function words

  pure elemental function popcnt_i16(i) result(count)
    integer(i16), intent(in) :: i
    integer(int64) :: count
    integer(int64) :: both(2)
    both = words(i)
    count = popcnt(both(1)) + popcnt(both(2))
  end function popcnt_i16

  pure elemental function poppar_i16(i) result(parity)
    integer(i16), intent(in) :: i
    integer(int64) :: parity
    parity = iand(popcnt_i16(i), 1_int64)
  end function poppar_i16

  pure elemental function leadz_i16(i) result(count)
    integer(i16), intent(in) :: i
    integer(int64) :: count
    integer(int64) :: both(2)
    both = words(i)
    count = leadz(both(2))
    if (both(2) == 0) count = 64 + leadz(both(1))
  end function leadz_i16

  pure elemental function trailz_i16(i) result(count)
    integer(i16), intent(in) :: i
    integer(int64) :: count
    integer(int64) :: both(2)
    both = words(i)
    count = trailz(both(1))
    if (both(1) == 0) count = 64 + trailz(both(2))
  end function trailz_i16

  pure elemental function maskr_i16(n) result(mask)  ! n times 1 at the right
    integer(int64), intent(in) :: n
    integer(i16) :: mask
    mask = -1
    if (n < 128) mask = shiftl(1_i16, int(n)) - 1
  end function maskr_i16

  pure elemental function maskl_i16(n) result(mask)
    integer(int64), intent(in) :: n
    integer(i16) :: mask
    mask = not(maskr_i16(128 - n))
  end function maskl_i16

  pure elemental function ibits_i16(i, pos, len) result(part)
    integer(i16), intent(in) :: i
    integer(int64), intent(in) :: pos, len
    integer(i16) :: part
    part = 0
    if (pos < 128) part = iand(shiftr(i, int(pos)), maskr_i16(len))
  end function ibits_i16

  pure elemental function ishftc_i16(i, shift, size) result(turned)
    integer(i16), intent(in) :: i
    integer(int64), intent(in) :: shift, size
    integer(i16) :: turned, mask, part
    integer :: by
    mask = maskr_i16(size)
    by = int(modulo(shift, size))
    part = iand(i, mask)
    turned = i
    if (by > 0) turned = ior(iand(i, not(mask)), iand(ior(shiftl(part, by), shiftr(part, int(size) - by)), mask))
  end function ishftc_i16

  pure elemental subroutine mvbits_i16(from, frompos, len, to, topos)
    integer(i16), intent(in) :: from
    integer(int64), intent(in) :: frompos, len, topos
    integer(i16), intent(inout) :: to
    integer(i16) :: mask
    if (len == 0) return
    mask = shiftl(maskr_i16(len), int(topos))
    to = ior(iand(to, not(mask)), shiftl(ibits_i16(from, frompos, len), int(topos)))
  end subroutine mvbits_i16

  pure elemental function dshiftl_i16(i, j, shift) result(k)     ! the left half of i and j one behind the other
    integer(i16), intent(in) :: i, j
    integer(int64), intent(in) :: shift
    integer(i16) :: k
    k = i
    if (shift >= 128) k = j
    if (shift > 0 .and. shift < 128) k = ior(shiftl(i, int(shift)), shiftr(j, int(128 - shift)))
  end function dshiftl_i16

  pure elemental function dshiftr_i16(i, j, shift) result(k)
    integer(i16), intent(in) :: i, j
    integer(int64), intent(in) :: shift
    integer(i16) :: k
    k = dshiftl_i16(i, j, 128 - shift)
  end function dshiftr_i16

  pure elemental function bgt_i16(i, j) result(answer)
    integer(i16), intent(in) :: i, j
    logical :: answer
    integer(i16) :: first
    first = shiftl(1_i16, 127)
    answer = ieor(i, first) > ieor(j, first)
  end function bgt_i16

  pure elemental function bge_i16(i, j) result(answer)
    integer(i16), intent(in) :: i, j
    logical :: answer
    answer = .not. bgt_i16(j, i)
  end function bge_i16

  pure elemental function blt_i16(i, j) result(answer)
    integer(i16), intent(in) :: i, j
    logical :: answer
    answer = bgt_i16(j, i)
  end function blt_i16

  pure elemental function ble_i16(i, j) result(answer)
    integer(i16), intent(in) :: i, j
    logical :: answer
    answer = .not. bgt_i16(i, j)
  end function ble_i16
end module fortrt_wide_bits
