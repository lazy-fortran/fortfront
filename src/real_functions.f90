! Real and complex constants: reading a literal number, rounding to a kind, and the intrinsic functions that have such a result
module real_functions
  use, intrinsic :: iso_fortran_env, only: int64
  use buffers, only: buffer
  use fortran_tokens, only: skip_continuation
  use messages, only: has_unsigned_zeros
  use exact_numbers, only: exact_number, c_zero, c_finite, c_infinite, c_nan, set_integer, set_special, negate, add, subtract, &
                           multiply, divide, multiply_small, scale_bits, root, compare, cut_fraction, round_to_integer, first_bit, &
                           round_bits, get_limbs, get_int64
  use exact_functions, only: find_pi, find_exp, find_log, find_log_of_base, find_sine, find_tangent, find_arcsine, &
                             find_arccosine, find_arctangent, find_arctangent_of_two, find_sinh, find_tanh, find_arsinh, &
                             find_arcosh, find_artanh, find_power, find_gamma, find_log_gamma, find_bessel, &
                             find_erf, find_hypot, u_radian, &
                             u_degree, u_pi, is_small
  implicit none
  private
  public :: read_number, round_to_kind, apply_function, apply_to_complex, multiply_complex, divide_complex, raise_complex, &
            set_property, pack_number

contains

  subroutine read_number(source, first, last, x)     ! 1.5e-3_8, 2d0, perhaps with the end of a line inside
    type(buffer), intent(in) :: source
    integer, intent(in) :: first, last
    type(exact_number), intent(out) :: x
    type(exact_number) :: digit, ten, power, t
    character(len=1) :: letter
    integer :: i, places, exponent
    logical :: is_behind, in_exponent, is_negative
    call set_special(x, c_zero, .false.)
    places = 0
    exponent = 0
    is_behind = .false.
    in_exponent = .false.
    is_negative = .false.
    i = first
    do while (i <= last)
      if (source%c(i) == '&') call skip_continuation(source, i)
      letter = source%c(i)
      if (letter == '_') exit
      if (letter == '.') then
        is_behind = .true.
      else if (letter == '-') then
        is_negative = .true.
      else if (letter >= '0' .and. letter <= '9') then
        if (in_exponent) then
          exponent = min(10*exponent + ichar(letter) - ichar('0'), 100000)
        else
          call multiply_small(x, 10_int64)
          call set_integer(digit, int(ichar(letter) - ichar('0'), int64))
          t = x
          call add(t, digit, x)
          if (is_behind) places = places + 1
        end if
      else if (letter /= '+' .and. letter /= ' ') then
        in_exponent = .true.
      end if
      i = i + 1
    end do
    if (is_negative) exponent = -exponent
    exponent = exponent - places
    if (exponent == 0 .or. x%class /= c_finite) return
    call set_integer(ten, 10_int64)
    call set_integer(digit, int(abs(exponent), int64))
    call find_power(ten, digit, power)
    t = x
    if (exponent > 0) call multiply(t, power, x)
    if (exponent < 0) call divide(t, power, x)
  end subroutine read_number

  subroutine get_format(kind, bits, largest)         ! digits of a kind, and the place of the first one of its largest number
    integer, intent(in) :: kind
    integer, intent(out) :: bits, largest
    bits = 53
    largest = 1023
    if (kind == 2) bits = 11
    if (kind == 2) largest = 15
    if (kind == 4) bits = 24
    if (kind == 4) largest = 127
    if (kind == 10) bits = 64
    if (kind == 16) bits = 113
    if (kind >= 10) largest = 16383
  end subroutine get_format

  !> x as a number of this kind. One that is too large becomes c_nan, which stands for: not known
  subroutine round_to_kind(x, kind)
    type(exact_number), intent(inout) :: x
    integer, intent(in) :: kind
    integer(int64) :: high, low
    integer :: bits, largest, last
    logical :: is_negative
    if (x%class == c_infinite) x%class = c_nan
    if (x%class /= c_finite) return
    is_negative = x%is_negative
    call get_format(kind, bits, largest)
    last = max(first_bit(x), 1 - largest) - bits + 1
    call round_bits(x, last, high, low)
    if (high == 0 .and. low == 0) then
      call set_special(x, c_zero, is_negative)
      return
    end if
    call get_limbs(high, low, last, x)
    x%is_negative = is_negative
    if (first_bit(x) > largest) x%class = c_nan
  end subroutine round_to_kind

  !> The bits of a number that is rounded to this kind. second: those behind the first 64
  subroutine pack_number(x, kind, first, second)
    type(exact_number), intent(in) :: x
    integer, intent(in) :: kind
    integer(int64), intent(out) :: first, second
    integer(int64) :: high, low, exponent, sign
    integer :: bits, largest
    call get_format(kind, bits, largest)
    high = 0
    low = 0
    exponent = 0
    if (x%class == c_finite) then
      call round_bits(x, max(first_bit(x), 1 - largest) - bits + 1, high, low)
      if (first_bit(x) >= 1 - largest) exponent = first_bit(x) + largest
    end if
    sign = 0
    if (x%is_negative) sign = 1
    second = 0
    if (kind <= 8) then
      first = ior(ishft(exponent, bits - 1), iand(low, ishft(1_int64, bits - 1) - 1))
      first = ior(first, ishft(sign, 8*kind - 1))
      return
    end if
    first = ior(low, ishft(high, 62))
    if (kind == 10) then                             ! its first bit is there, too
      second = ior(exponent, ishft(sign, 15))
    else
      second = ior(iand(ishft(high, -2), ishft(1_int64, 48) - 1), ior(ishft(exponent, 48), ishft(sign, 63)))
    end if
  end subroutine pack_number

  subroutine set_property(name, kind, x)             ! epsilon, tiny and huge of a kind
    character(len=1), intent(in) :: name
    integer, intent(in) :: kind
    type(exact_number), intent(out) :: x
    type(exact_number) :: one, t
    integer :: bits, largest
    call get_format(kind, bits, largest)
    call set_integer(one, 1_int64)
    x = one
    if (name == 'e') call scale_bits(x, 1 - bits)
    if (name == 't') call scale_bits(x, 1 - largest)
    if (name /= 'h') return
    t = one
    call scale_bits(t, -bits)
    call subtract(one, t, x)
    call scale_bits(x, largest + 1)
  end subroutine set_property

  !> The function with this name of one, two or three real arguments. c_nan: not known
  recursive subroutine apply_function(name, a, count, kind, y)
    character(len=*), intent(in) :: name
    type(exact_number), intent(in) :: a(:)
    integer, intent(in) :: count, kind               ! kind: of the first argument
    type(exact_number), intent(out) :: y
    type(exact_number) :: t, u, pi
    integer :: i
    integer(int64) :: places
    call set_special(y, c_nan, .false.)
    do i = 1, count
      if (a(i)%class == c_nan .or. a(i)%class == c_infinite) return
    end do
    call find_pi(pi)
    select case (name)
    case ('exp')
      call find_exp(a(1), y)
    case ('log')
      call find_log(a(1), y)
    case ('log10')
      call find_log_of_base(a(1), 10_int64, y)
    case ('sqrt')
      if (a(1)%class == c_zero) y = a(1)
      if (a(1)%class == c_finite .and. .not. a(1)%is_negative) call root(a(1), y)
    case ('sin')
      call find_sine(a(1), u_radian, .false., y)
    case ('cos')
      call find_sine(a(1), u_radian, .true., y)
    case ('tan')
      call find_tangent(a(1), u_radian, y)
    case ('sind')
      call find_sine(a(1), u_degree, .false., y)
    case ('cosd')
      call find_sine(a(1), u_degree, .true., y)
    case ('tand')
      call find_tangent(a(1), u_degree, y)
    case ('sinpi')
      call find_sine(a(1), u_pi, .false., y)
    case ('cospi')
      call find_sine(a(1), u_pi, .true., y)
    case ('tanpi')
      call find_tangent(a(1), u_pi, y)
    case ('asin', 'asind', 'asinpi')
      call find_arcsine(a(1), y)
    case ('acos', 'acosd', 'acospi')
      call find_arccosine(a(1), y)
    case ('atan', 'atand', 'atanpi', 'atan2', 'atan2d', 'atan2pi')
      if (count == 1) call find_arctangent(a(1), y)
      if (count == 2) call find_arctangent_of_two(a(1), a(2), y)
    case ('sinh')
      call find_sinh(a(1), .true., y)
    case ('cosh')
      call find_sinh(a(1), .false., y)
    case ('tanh')
      call find_tanh(a(1), y)
    case ('asinh')
      call find_arsinh(a(1), y)
    case ('acosh')
      call find_arcosh(a(1), y)
    case ('atanh')
      call find_artanh(a(1), y)
    case ('hypot')
      call find_hypot(a(1), a(2), y)
    case ('gamma')
      call find_gamma(a(1), y)
    case ('log_gamma')
      call set_integer(t, 1_int64)
      call set_integer(u, 2_int64)
      if (compare(a(1), t) == 0 .or. compare(a(1), u) == 0) then
        call set_special(y, c_zero, .false.)
      else
        call find_log_gamma(a(1), y)
      end if
    case ('bessel_j0')
      call find_bessel(0_int64, a(1), y)
    case ('bessel_j1')
      call find_bessel(1_int64, a(1), y)
    case ('bessel_jn')
      call get_int64(a(1), places)
      if (count == 2) call find_bessel(places, a(2), y)
    case ('erf')
      call find_erf(a(1), .false., .false., y)
    case ('erfc')
      call find_erf(a(1), .true., .false., y)
    case ('erfc_scaled')
      call find_erf(a(1), .true., .true., y)
    case ('aint')
      y = a(1)
      call cut_fraction(y)
    case ('anint')
      y = a(1)
      call round_to_integer(y)
      if (y%class == c_zero) y%is_negative = a(1)%is_negative
    case ('abs')
      y = a(1)
      y%is_negative = .false.
    case ('sign')
      y = a(1)
      y%is_negative = a(2)%is_negative .and. .not. (has_unsigned_zeros .and. a(2)%class == c_zero)
    case ('dim')
      call subtract(a(1), a(2), y)
      if (y%is_negative) call set_special(y, c_zero, .false.)
    case ('dprod')
      call multiply(a(1), a(2), y)
    case ('mod', 'modulo')
      if (a(2)%class == c_zero) return
      call find_rest(a(1), a(2), name == 'modulo', y)
    case ('min', 'max')
      y = a(1)
      if (name == 'min' .and. compare(a(2), a(1)) < 0) y = a(2)
      if (name == 'max' .and. compare(a(2), a(1)) > 0) y = a(2)
    case ('fraction', 'set_exponent')
      y = a(1)
      if (y%class /= c_finite) return
      places = 0
      if (name == 'set_exponent') call get_int64(a(2), places)
      if (abs(places) < 100000) call scale_bits(y, int(places) - first_bit(y) - 1)
      if (abs(places) >= 100000) y%class = c_nan
    case ('scale')
      y = a(1)
      call get_int64(a(2), places)
      if (abs(places) < 100000 .and. y%class == c_finite) call scale_bits(y, int(places))
      if (abs(places) >= 100000) y%class = c_nan
    case ('spacing', 'rrspacing')
      call find_spacing(a(1), kind, name == 'rrspacing', y)
    case default
      return
    end select
    if (y%class /= c_finite) return
    i = len(name)
    if (name(1:1) /= 'a' .or. i < 5) return
    if (name(i:i) == 'd') then
      call multiply_small(y, 180_int64)
      t = y
      call divide(t, pi, y)
    else if (name(i:i) == 'i') then
      t = y
      call divide(t, pi, y)
    end if
  end subroutine apply_function

  subroutine find_rest(x, p, has_sign_of_p, rest)    ! mod and modulo
    type(exact_number), intent(in) :: x, p
    logical, intent(in) :: has_sign_of_p
    type(exact_number), intent(out) :: rest
    type(exact_number) :: whole, t
    call divide(x, p, whole)
    if (whole%class == c_finite) then
      if (first_bit(whole) > 150) then               ! x has more digits than fit
        call set_special(rest, c_nan, .false.)
        return
      end if
    end if
    call round_near(whole)
    call cut_fraction(whole)
    call multiply(whole, p, t)
    call subtract(x, t, rest)
    if (rest%class == c_zero) then
      rest%is_negative = x%is_negative
      if (has_sign_of_p) rest%is_negative = p%is_negative
    else if (has_sign_of_p .and. (rest%is_negative .neqv. p%is_negative)) then
      t = rest
      call add(t, p, rest)
    end if
  end subroutine find_rest

  subroutine round_near(x)                           ! a quotient that is whole except for the error of the division
    type(exact_number), intent(inout) :: x
    type(exact_number) :: whole, error
    whole = x
    call round_to_integer(whole)
    call subtract(x, whole, error)
    if (error%class == c_zero) return
    if (whole%class == c_zero) return
    if (first_bit(error) < first_bit(whole) - 340) x = whole
  end subroutine round_near

  subroutine find_spacing(x, kind, is_inverse, y)
    type(exact_number), intent(in) :: x
    integer, intent(in) :: kind
    logical, intent(in) :: is_inverse
    type(exact_number), intent(out) :: y
    integer :: bits, largest
    call get_format(kind, bits, largest)
    if (is_inverse) then
      y = x
      y%is_negative = .false.
      if (x%class == c_finite) call scale_bits(y, bits - 1 - first_bit(x))
      return
    end if
    call set_integer(y, 1_int64)
    if (x%class /= c_finite) call scale_bits(y, 1 - largest)
    if (x%class == c_finite) call scale_bits(y, max(first_bit(x) - bits + 1, 1 - largest))
  end subroutine find_spacing

  ! ------ Complex numbers

  subroutine multiply_complex(a, b, c, d, x, y)      ! (a + ib)(c + id) = x + iy
    type(exact_number), intent(in) :: a, b, c, d
    type(exact_number), intent(out) :: x, y
    type(exact_number) :: s, t
    call multiply(a, c, s)
    call multiply(b, d, t)
    call subtract(s, t, x)
    call multiply(a, d, s)
    call multiply(b, c, t)
    call add(s, t, y)
  end subroutine multiply_complex

  subroutine divide_complex(a, b, c, d, x, y)        ! (a + ib)/(c + id)
    type(exact_number), intent(in) :: a, b, c, d
    type(exact_number), intent(out) :: x, y
    type(exact_number) :: s, t, size, other
    call multiply(c, c, s)
    call multiply(d, d, t)
    call add(s, t, size)
    if (size%class == c_zero) then
      call set_special(x, c_nan, .false.)
      y = x
      return
    end if
    other = d
    call negate(other)
    call multiply_complex(a, b, c, other, s, t)
    call divide(s, size, x)
    call divide(t, size, y)
  end subroutine divide_complex

  subroutine raise_complex(a, b, c, d, is_whole, x, y)           ! (a + ib)**(c + id). is_whole: the exponent is an integer
    type(exact_number), intent(in) :: a, b, c, d
    logical, intent(in) :: is_whole
    type(exact_number), intent(out) :: x, y
    type(exact_number) :: s, t, u, v
    integer(int64) :: n
    logical :: is_product
    is_product = is_whole
    if (.not. is_whole .and. d%class == c_zero .and. c%class /= c_nan .and. c%class /= c_infinite) then
      s = c                                          ! (3, 3)**4.0 is exact, too
      call cut_fraction(s)
      if (compare(s, c) == 0 .and. is_small(s, 20)) is_product = .true.
    end if
    if (is_product) then
      call get_int64(c, n)
      call set_integer(x, 1_int64)
      call set_special(y, c_zero, .false.)
      s = a
      t = b
      if (abs(n) > 1000000) x%class = c_nan
      if (abs(n) > 1000000) return
      n = abs(n)
      do while (n > 0)
        if (mod(n, 2_int64) == 1) then
          call multiply_complex(x, y, s, t, u, v)
          x = u
          y = v
        end if
        call multiply_complex(s, t, s, t, u, v)
        s = u
        t = v
        n = n/2
      end do
      if (.not. c%is_negative) return
      call set_integer(u, 1_int64)
      call set_special(v, c_zero, .false.)
      s = x
      t = y
      call divide_complex(u, v, s, t, x, y)
      return
    end if
    call apply_to_complex('log', a, b, s, t)
    if (s%class == c_nan .or. t%class == c_nan) then
      x = s
      x%class = c_nan
      y = x
      return
    end if
    call multiply_complex(s, t, c, d, u, v)
    call apply_to_complex('exp', u, v, x, y)
  end subroutine raise_complex

  !> The function with this name of a + ib. A number on a branch cut is not known
  recursive subroutine apply_to_complex(name, a, b, x, y)
    character(len=*), intent(in) :: name
    type(exact_number), intent(in) :: a, b
    type(exact_number), intent(out) :: x, y
    type(exact_number) :: s, t, u, v, one, none, size
    logical :: is_real, is_imaginary
    call set_special(x, c_nan, .false.)
    y = x
    if (a%class == c_nan .or. b%class == c_nan) return
    call set_integer(one, 1_int64)
    call set_special(none, c_zero, .false.)
    call find_hypot(a, b, size)
    is_real = b%class == c_zero
    is_imaginary = a%class == c_zero
    select case (name)
    case ('exp')
      call find_exp(a, s)
      call find_sine(b, u_radian, .true., t)
      call find_sine(b, u_radian, .false., u)
      call multiply(s, t, x)
      call multiply(s, u, y)
    case ('log')
      if (size%class == c_zero) return
      call find_log(size, x)
      call find_arctangent_of_two(b, a, y)
    case ('abs')
      x = size
      y = none
    case ('sqrt')
      if (size%class == c_zero) then
        x = none
        y = b
        return
      end if
      s = a
      s%is_negative = .false.
      call add(size, s, t)
      call scale_bits(t, -1)
      call root(t, s)
      t = s
      call scale_bits(t, 1)
      call divide(b, t, u)
      if (is_real) u = b
      if (.not. a%is_negative .or. is_imaginary) then
        x = s
        y = u
      else
        x = u
        x%is_negative = .false.
        y = s
        y%is_negative = b%is_negative
      end if
    case ('sin')                                     ! -i sinh(ib - a)
      s = b
      call negate(s)
      call apply_to_complex('sinh', s, a, u, v)
      x = v
      y = u
      call negate(y)
    case ('cos')
      s = b
      call negate(s)
      call apply_to_complex('cosh', s, a, x, y)
    case ('tan')
      s = b
      call negate(s)
      call apply_to_complex('tanh', s, a, u, v)
      x = v
      y = u
      call negate(y)
    case ('sinh', 'cosh')
      call find_sinh(a, name == 'sinh', s)
      call find_sinh(a, name /= 'sinh', t)
      call find_sine(b, u_radian, .true., u)
      call find_sine(b, u_radian, .false., v)
      call multiply(s, u, x)
      call multiply(t, v, y)
    case ('tanh')
      call apply_to_complex('sinh', a, b, s, t)
      call apply_to_complex('cosh', a, b, u, v)
      call divide_complex(s, t, u, v, x, y)
    case ('asinh')                                   ! log(z + root(z*z + 1)), with an odd z for the digits
      if (is_imaginary .and. compare(size, one) >= 0) return
      if (is_real) then
        call find_arsinh(a, x)
        y = b
        return
      end if
      if (is_imaginary) then                         ! i asin(b)
        x = a
        call find_arcsine(b, y)
        return
      end if
      if (a%is_negative) then
        s = a
        t = b
        call negate(s)
        call negate(t)
        call apply_to_complex('asinh', s, t, x, y)
        call negate(x)
        call negate(y)
        return
      end if
      call multiply_complex(a, b, a, b, s, t)
      u = s
      call add(u, one, s)
      call apply_to_complex('sqrt', s, t, u, v)
      call add(u, a, s)
      call add(v, b, t)
      call apply_to_complex('log', s, t, x, y)
    case ('asin')                                    ! -i asinh(ib - a)
      s = b
      call negate(s)
      call apply_to_complex('asinh', s, a, u, v)
      x = v
      y = u
      call negate(y)
    case ('acos')
      call apply_to_complex('asin', a, b, s, t)
      if (s%class == c_nan) return
      call find_pi(u)
      call scale_bits(u, -1)
      call subtract(u, s, x)
      y = t
      call negate(y)
    case ('acosh')                                   ! +i acos(z) or -i acos(z)
      call apply_to_complex('acos', a, b, s, t)
      if (s%class == c_nan) return
      x = t
      y = s
      if (b%is_negative) call negate(y)
      if (.not. b%is_negative) call negate(x)
    case ('atanh')                                   ! (log(1 + z) - log(1 - z))/2
      if (is_real) then
        if (compare(size, one) < 0) call find_artanh(a, x)
        y = b
        return
      end if
      call add(one, a, s)
      call apply_to_complex('log', s, b, u, v)
      call subtract(one, a, s)
      t = b
      call negate(t)
      call apply_to_complex('log', s, t, one, none)
      call subtract(u, one, x)
      call subtract(v, none, y)
      call scale_bits(x, -1)
      call scale_bits(y, -1)
    case ('atan')                                    ! -i atanh(ib - a)
      s = b
      call negate(s)
      call apply_to_complex('atanh', s, a, u, v)
      x = v
      y = u
      call negate(y)
    end select
  end subroutine apply_to_complex

end module real_functions
