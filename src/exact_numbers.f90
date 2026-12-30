! Real numbers with up to 392 bits, calculated with integers: for the values of constants, which are rounded only once at the end.
! So the compiler writes the same bytes on every machine. An operation is exact up to its last limb.
module exact_numbers
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  private
  public :: exact_number, c_zero, c_finite, c_infinite, c_nan, digits, use_digits, set_integer, set_special, negate, add, &
            subtract, multiply, divide, multiply_small, divide_small, scale_bits, root, compare, cut_fraction, round_to_integer, &
            get_int64, first_bit, round_bits, is_odd, get_limbs

  integer, parameter :: c_zero = 0, c_finite = 1, c_infinite = 2, c_nan = 3
  integer, parameter :: limb_bits = 28, limb_limit = 14
  integer(int64), parameter :: base = 268435456
  !> The value 0.abc... * base**exponent with the limbs a, b, c, and a is not 0
  type :: exact_number
    logical :: is_negative
    integer :: class
    integer :: exponent
    integer(int64) :: limb(limb_limit)
  end type exact_number
  integer :: digits = limb_limit                     ! limbs that are used now

contains

  subroutine use_digits(count)
    integer, intent(in) :: count
    digits = min(count, limb_limit)
  end subroutine use_digits

  subroutine set_special(x, class, is_negative)
    type(exact_number), intent(out) :: x
    integer, intent(in) :: class
    logical, intent(in) :: is_negative
    integer :: i
    x%class = class
    x%is_negative = is_negative
    x%exponent = 0
    do i = 1, limb_limit
      x%limb(i) = 0
    end do
  end subroutine set_special

  subroutine set_integer(x, value)                   ! not the smallest one, which has no positive counterpart
    type(exact_number), intent(out) :: x
    integer(int64), intent(in) :: value
    integer(int64) :: rest
    call set_special(x, c_zero, value < 0)
    if (value == 0) return
    rest = abs(value)
    x%class = c_finite
    x%exponent = 3
    x%limb(3) = mod(rest, base)
    rest = rest/base
    x%limb(2) = mod(rest, base)
    x%limb(1) = rest/base
    call normalize(x)
  end subroutine set_integer

  subroutine normalize(x)
    type(exact_number), intent(inout) :: x
    integer :: i, places
    if (x%class /= c_finite) return
    places = 0
    do while (places < digits)
      if (x%limb(places + 1) /= 0) exit
      places = places + 1
    end do
    if (places == 0) return
    if (places == digits) then
      x%class = c_zero
      x%exponent = 0
      return
    end if
    do i = 1, digits - places
      x%limb(i) = x%limb(i + places)
    end do
    do i = digits - places + 1, digits
      x%limb(i) = 0
    end do
    x%exponent = x%exponent - places
  end subroutine normalize

  subroutine negate(x)
    type(exact_number), intent(inout) :: x
    x%is_negative = .not. x%is_negative
  end subroutine negate

  function compare_sizes(a, b) result(order)         ! of |a| and |b|: -1, 0 or 1
    type(exact_number), intent(in) :: a, b
    integer :: order, i
    order = 0
    if (a%class /= b%class) then
      order = 1
      if (a%class < b%class) order = -1
      return
    end if
    if (a%class /= c_finite) return
    if (a%exponent /= b%exponent) then
      order = 1
      if (a%exponent < b%exponent) order = -1
      return
    end if
    do i = 1, digits
      if (a%limb(i) /= b%limb(i)) then
        order = 1
        if (a%limb(i) < b%limb(i)) order = -1
        return
      end if
    end do
  end function compare_sizes

  function compare(a, b) result(order)               ! not for NaN
    type(exact_number), intent(in) :: a, b
    integer :: order
    if (a%class == c_zero .and. b%class == c_zero) then
      order = 0
    else if (a%class == c_zero) then
      order = -1
      if (b%is_negative) order = 1
    else if (b%class == c_zero .or. (a%is_negative .neqv. b%is_negative)) then
      order = 1
      if (a%is_negative) order = -1
    else
      order = compare_sizes(a, b)
      if (a%is_negative) order = -order
    end if
  end function compare

  subroutine add(a, b, c)
    type(exact_number), intent(in) :: a, b
    type(exact_number), intent(out) :: c
    type(exact_number) :: large, small
    integer :: order, shift, i
    integer(int64) :: carry
    if (a%class == c_nan .or. b%class == c_nan) then
      call set_special(c, c_nan, .false.)
      return
    end if
    if (a%class == c_infinite .and. b%class == c_infinite .and. (a%is_negative .neqv. b%is_negative)) then
      call set_special(c, c_nan, .false.)
      return
    end if
    if (a%class == c_zero .and. b%class == c_zero) then
      call set_special(c, c_zero, a%is_negative .and. b%is_negative)
      return
    end if
    if (b%class == c_zero .or. a%class == c_infinite) then
      c = a
      return
    end if
    if (a%class == c_zero .or. b%class == c_infinite) then
      c = b
      return
    end if
    order = compare_sizes(a, b)
    large = a
    small = b
    if (order < 0) then
      large = b
      small = a
    end if
    c = large
    shift = large%exponent - small%exponent
    carry = 0
    if (a%is_negative .eqv. b%is_negative) then
      do i = digits, 1, -1
        carry = carry + large%limb(i)
        if (i > shift) carry = carry + small%limb(i - shift)
        c%limb(i) = mod(carry, base)
        carry = carry/base
      end do
      if (carry > 0) call push_limb(c, carry)
    else
      if (order == 0) then
        call set_special(c, c_zero, .false.)
        return
      end if
      do i = digits, 1, -1
        carry = carry + large%limb(i)
        if (i > shift) carry = carry - small%limb(i - shift)
        if (carry < 0) then
          c%limb(i) = carry + base
          carry = -1
        else
          c%limb(i) = carry
          carry = 0
        end if
      end do
      call normalize(c)
    end if
  end subroutine add

  subroutine push_limb(x, first)
    type(exact_number), intent(inout) :: x
    integer(int64), intent(in) :: first
    integer :: i
    do i = digits, 2, -1
      x%limb(i) = x%limb(i - 1)
    end do
    x%limb(1) = first
    x%exponent = x%exponent + 1
  end subroutine push_limb

  subroutine subtract(a, b, c)
    type(exact_number), intent(in) :: a, b
    type(exact_number), intent(out) :: c
    type(exact_number) :: turned
    turned = b
    turned%is_negative = .not. b%is_negative
    call add(a, turned, c)
  end subroutine subtract

  subroutine multiply(a, b, c)
    type(exact_number), intent(in) :: a, b
    type(exact_number), intent(out) :: c
    integer(int64) :: column(2*limb_limit), carry
    integer :: i, k, first
    logical :: is_negative
    is_negative = a%is_negative .neqv. b%is_negative
    if (a%class == c_nan .or. b%class == c_nan) then
      call set_special(c, c_nan, .false.)
      return
    end if
    if (a%class == c_infinite .or. b%class == c_infinite) then
      call set_special(c, c_infinite, is_negative)
      if (a%class == c_zero .or. b%class == c_zero) c%class = c_nan
      return
    end if
    call set_special(c, c_zero, is_negative)
    if (a%class == c_zero .or. b%class == c_zero) return
    c%class = c_finite
    do i = 1, 2*limb_limit
      column(i) = 0
    end do
    do i = 1, digits
      if (a%limb(i) == 0) cycle
      do k = 1, digits
        column(i + k) = column(i + k) + a%limb(i)*b%limb(k)
      end do
    end do
    carry = 0
    do i = 2*digits, 1, -1
      carry = carry + column(i)
      column(i) = mod(carry, base)
      carry = carry/base
    end do
    first = 0
    if (column(1) == 0) first = 1
    do i = 1, digits
      c%limb(i) = column(first + i)
    end do
    c%exponent = a%exponent + b%exponent - first
  end subroutine multiply

  subroutine multiply_small(x, factor)               ! 0 < factor < 2**31
    type(exact_number), intent(inout) :: x
    integer(int64), intent(in) :: factor
    integer(int64) :: carry
    integer :: i
    if (x%class /= c_finite) return
    carry = 0
    do i = digits, 1, -1
      carry = carry + x%limb(i)*factor
      x%limb(i) = mod(carry, base)
      carry = carry/base
    end do
    do while (carry > 0)
      call push_limb(x, mod(carry, base))
      carry = carry/base
    end do
  end subroutine multiply_small

  subroutine divide_small(x, divisor)                ! 0 < divisor < 2**31
    type(exact_number), intent(inout) :: x
    integer(int64), intent(in) :: divisor
    integer(int64) :: rest, last
    integer :: i, k
    if (x%class /= c_finite) return
    rest = 0
    do i = 1, digits
      rest = rest*base + x%limb(i)
      x%limb(i) = rest/divisor
      rest = mod(rest, divisor)
    end do
    do k = 1, 2                                      ! the limbs that become free at the end get their value, too
      if (x%limb(1) /= 0) return
      do i = 1, digits - 1
        x%limb(i) = x%limb(i + 1)
      end do
      rest = rest*base
      last = rest/divisor
      x%limb(digits) = last
      rest = mod(rest, divisor)
      x%exponent = x%exponent - 1
    end do
    call normalize(x)
  end subroutine divide_small

  subroutine scale_bits(x, places)                   ! x*2**places
    type(exact_number), intent(inout) :: x
    integer, intent(in) :: places
    integer :: limbs, rest
    if (x%class /= c_finite) return
    limbs = places/limb_bits
    rest = places - limbs*limb_bits
    if (rest < 0) then
      rest = rest + limb_bits
      limbs = limbs - 1
    end if
    x%exponent = x%exponent + limbs
    if (rest > 0) call multiply_small(x, ishft(1_int64, rest))
  end subroutine scale_bits

  function first_bit(x) result(place)                ! |x| is in [2**place, 2**(place + 1))
    type(exact_number), intent(in) :: x
    integer :: place
    integer(int64) :: top
    place = (x%exponent - 1)*limb_bits - 1
    top = x%limb(1)
    do while (top > 0)
      top = top/2
      place = place + 1
    end do
  end function first_bit

  subroutine invert(x, y)                            ! 1/x of a finite x, by Newton's rule
    type(exact_number), intent(in) :: x
    type(exact_number), intent(out) :: y
    type(exact_number) :: one, two, m, t
    integer(int64) :: head
    integer :: place, bits
    place = first_bit(x)
    m = x
    m%is_negative = .false.
    call scale_bits(m, 30 - place)
    call get_int64(m, head)                          ! its first 31 bits
    call scale_bits(m, -30)                          ! in [1, 2)
    call set_integer(y, 4611686018427387904_int64/head)
    call scale_bits(y, -32)
    call set_integer(two, 2_int64)
    call set_integer(one, 1_int64)
    bits = 28
    do while (bits < digits*limb_bits)
      call multiply(m, y, t)
      call subtract(two, t, one)
      call multiply(y, one, t)
      y = t
      bits = 2*bits
    end do
    call scale_bits(y, -place)
    y%is_negative = x%is_negative
  end subroutine invert

  subroutine divide(a, b, c)
    type(exact_number), intent(in) :: a, b
    type(exact_number), intent(out) :: c
    type(exact_number) :: inverse
    if (a%class == c_nan .or. b%class == c_nan .or. a%class == b%class .and. a%class /= c_finite) then
      call set_special(c, c_nan, .false.)
    else if (b%class == c_zero .or. a%class == c_infinite) then
      call set_special(c, c_infinite, a%is_negative .neqv. b%is_negative)
    else if (b%class == c_infinite .or. a%class == c_zero) then
      call set_special(c, c_zero, a%is_negative .neqv. b%is_negative)
    else
      call invert(b, inverse)
      call multiply(a, inverse, c)
      call settle(a, b, c)
    end if
  end subroutine divide

  ! 6/3 has to be 2 and not 1.999...: a quotient that differs only in its last limbs from a shorter one is this one, if it fits
  subroutine settle(a, b, c)
    type(exact_number), intent(in) :: a, b
    type(exact_number), intent(inout) :: c
    type(exact_number) :: short, product
    call shorten(c, short)
    call multiply(short, b, product)
    if (compare(product, a) == 0) c = short
  end subroutine settle

  subroutine shorten(x, short)                       ! rounded to two limbs less
    type(exact_number), intent(in) :: x
    type(exact_number), intent(out) :: short
    type(exact_number) :: half
    integer :: i
    half = x
    do i = 1, digits
      half%limb(i) = 0
    end do
    half%limb(1) = base/2
    half%exponent = x%exponent - digits + 2
    call add(x, half, short)
    do i = digits - 1 + short%exponent - x%exponent, digits
      short%limb(i) = 0
    end do
  end subroutine shorten

  subroutine root(x, y)
    type(exact_number), intent(in) :: x
    type(exact_number), intent(out) :: y
    type(exact_number) :: m, t, u, three
    integer(int64) :: head, guess, next
    integer :: place, bits
    if (x%class /= c_finite .or. x%is_negative) then
      y = x
      if (x%is_negative .and. x%class /= c_zero) call set_special(y, c_nan, .false.)
      return
    end if
    place = first_bit(x)
    if (mod(place, 2) /= 0) place = place - 1
    m = x
    call scale_bits(m, 60 - place)
    call get_int64(m, head)                          ! in [2**60, 2**62)
    guess = 2147483647
    do
      next = (guess + head/guess)/2
      if (next >= guess) exit
      guess = next
    end do
    call scale_bits(m, -60)
    call set_integer(y, 4611686018427387904_int64/guess)               ! 1/root(m), then 28 bits are right
    call scale_bits(y, -32)
    call set_integer(three, 3_int64)
    bits = 27
    do while (bits < digits*limb_bits)               ! y = y (3 - m y y)/2
      call multiply(y, y, t)
      call multiply(m, t, u)
      call subtract(three, u, t)
      call multiply(y, t, u)
      call scale_bits(u, -1)
      y = u
      bits = 2*bits - 1
    end do
    call multiply(m, y, t)
    call shorten(t, u)
    call multiply(u, u, y)
    if (compare(y, m) == 0) t = u
    y = t
    call scale_bits(y, place/2)
  end subroutine root

  subroutine cut_fraction(x)                         ! towards 0
    type(exact_number), intent(inout) :: x
    integer :: i
    if (x%class /= c_finite) return
    if (x%exponent <= 0) then
      x%class = c_zero
      x%exponent = 0
      return
    end if
    do i = x%exponent + 1, digits
      x%limb(i) = 0
    end do
  end subroutine cut_fraction

  subroutine round_to_integer(x)                     ! the middle away from 0
    type(exact_number), intent(inout) :: x
    type(exact_number) :: half, sum
    if (x%class /= c_finite) return
    call set_integer(half, 1_int64)
    call scale_bits(half, -1)
    half%is_negative = x%is_negative
    call add(x, half, sum)
    call cut_fraction(sum)
    sum%is_negative = x%is_negative
    x = sum
  end subroutine round_to_integer

  function is_odd(x) result(answer)                  ! of a whole number
    type(exact_number), intent(in) :: x
    logical :: answer
    answer = .false.
    if (x%class /= c_finite .or. x%exponent < 1 .or. x%exponent > digits) return
    answer = mod(x%limb(x%exponent), 2_int64) == 1
  end function is_odd

  subroutine get_int64(x, value)                     ! without the fraction. |x| < 2**63
    type(exact_number), intent(in) :: x
    integer(int64), intent(out) :: value
    integer :: i
    value = 0
    if (x%class /= c_finite) return
    do i = 1, x%exponent
      value = value*base
      if (i <= digits) value = value + x%limb(i)
    end do
    if (x%is_negative) value = -value
  end subroutine get_int64

  ! |x| rounded to a multiple of 2**last, the middle to even: 2**last*(high*2**62 + low), at most 124 bits
  subroutine round_bits(x, last, high, low)
    type(exact_number), intent(in) :: x
    integer, intent(in) :: last
    integer(int64), intent(out) :: high, low
    type(exact_number) :: m
    integer(int64) :: part
    integer :: i, k
    logical :: is_up, has_more
    high = 0
    low = 0
    if (x%class /= c_finite) return
    m = x
    m%is_negative = .false.
    call scale_bits(m, -last)
    do i = 1, min(m%exponent, digits)
      do k = limb_bits - 1, 0, -1
        high = 2*high + ishft(low, -61)
        low = iand(ishft(low, 1), 4611686018427387903_int64) + iand(ishft(m%limb(i), -k), 1_int64)
      end do
    end do
    do i = digits + 1, m%exponent
      do k = 1, limb_bits
        high = 2*high + ishft(low, -61)
        low = iand(ishft(low, 1), 4611686018427387903_int64)
      end do
    end do
    if (m%exponent < 0 .or. m%exponent >= digits) return
    part = m%limb(m%exponent + 1)
    has_more = mod(part, base/2) /= 0
    do i = m%exponent + 2, digits
      if (m%limb(i) /= 0) has_more = .true.
    end do
    is_up = part >= base/2 .and. (has_more .or. mod(low, 2_int64) == 1)
    if (.not. is_up) return
    low = low + 1
    if (low == 4611686018427387904_int64) then
      low = 0
      high = high + 1
    end if
  end subroutine round_bits

  subroutine get_limbs(high, low, last, x)           ! the inverse: x = 2**last*(high*2**62 + low)
    integer(int64), intent(in) :: high, low
    integer, intent(in) :: last
    type(exact_number), intent(out) :: x
    type(exact_number) :: a, b
    call set_integer(a, high)
    call scale_bits(a, 62)
    call set_integer(b, low)
    call add(a, b, x)
    call scale_bits(x, last)
  end subroutine get_limbs

end module exact_numbers
