! The mathematical functions of Fortran for exact_number. What cannot be calculated well enough here gives c_nan, and the program
! calculates it when it runs.
module exact_functions
  use, intrinsic :: iso_fortran_env, only: int64
  use exact_numbers, only: exact_number, c_zero, c_finite, c_infinite, c_nan, digits, set_integer, set_special, negate, add, &
                           subtract, multiply, divide, multiply_small, divide_small, scale_bits, root, compare, cut_fraction, &
                           round_to_integer, get_int64, first_bit, is_odd
  implicit none
  private
  public :: find_pi, find_exp, find_log, find_log_of_base, find_sine, find_tangent, find_arcsine, find_arccosine, find_arctangent, &
            find_arctangent_of_two, find_sinh, find_tanh, find_arsinh, find_arcosh, find_artanh, find_power, find_gamma, &
            find_log_gamma, find_bessel, find_erf, find_hypot
  public :: u_radian, u_degree, u_pi, is_small

  integer, parameter :: u_radian = 1, u_degree = 2, u_pi = 3         ! what an angle is measured in
  integer, parameter :: most_terms = 75
  type(exact_number) :: pi, log_2
  type(exact_number) :: stirling(most_terms)
  integer :: ready_digits = 0, stirling_digits = 0

contains

  subroutine prepare()
    type(exact_number) :: t
    if (ready_digits == digits) return
    ready_digits = digits
    call sum_inverse(5_int64, .true., pi)            ! pi = 16 atan(1/5) - 4 atan(1/239)
    call multiply_small(pi, 16_int64)
    call sum_inverse(239_int64, .true., t)
    call multiply_small(t, 4_int64)
    call replace_by_difference(pi, t)
    call sum_inverse(26_int64, .false., log_2)       ! 18 atanh(1/26) - 2 atanh(1/4801) + 8 atanh(1/8749)
    call multiply_small(log_2, 18_int64)
    call sum_inverse(4801_int64, .false., t)
    call multiply_small(t, 2_int64)
    call replace_by_difference(log_2, t)
    call sum_inverse(8749_int64, .false., t)
    call multiply_small(t, 8_int64)
    call add_to(log_2, t)
  end subroutine prepare

  subroutine sum_inverse(k, has_signs, y)            ! atan(1/k) or atanh(1/k)
    integer(int64), intent(in) :: k
    logical, intent(in) :: has_signs
    type(exact_number), intent(out) :: y
    type(exact_number) :: power, term
    integer(int64) :: i
    call set_integer(power, 1_int64)
    call divide_small(power, k)
    y = power
    i = 1
    do while (matters(power, y))
      call divide_small(power, k*k)
      if (has_signs) call negate(power)
      i = i + 2
      term = power
      call divide_small(term, i)
      call add_to(y, term)
    end do
  end subroutine sum_inverse

  function matters(term, sum) result(answer)
    type(exact_number), intent(in) :: term, sum
    logical :: answer
    answer = term%class == c_finite
    if (answer .and. sum%class == c_finite) answer = term%exponent > sum%exponent - digits - 1
  end function matters

  subroutine add_to(x, y)
    type(exact_number), intent(inout) :: x
    type(exact_number), intent(in) :: y
    type(exact_number) :: t
    call add(x, y, t)
    x = t
  end subroutine add_to

  subroutine replace_by_difference(x, y)
    type(exact_number), intent(inout) :: x
    type(exact_number), intent(in) :: y
    type(exact_number) :: t
    call subtract(x, y, t)
    x = t
  end subroutine replace_by_difference

  subroutine multiply_by(x, y)
    type(exact_number), intent(inout) :: x
    type(exact_number), intent(in) :: y
    type(exact_number) :: t
    call multiply(x, y, t)
    x = t
  end subroutine multiply_by

  subroutine find_pi(y)
    type(exact_number), intent(out) :: y
    call prepare()
    y = pi
  end subroutine find_pi

  function is_small(x, place) result(answer)         ! |x| < 2**place
    type(exact_number), intent(in) :: x
    integer, intent(in) :: place
    logical :: answer
    answer = x%class == c_zero
    if (x%class == c_finite) answer = first_bit(x) < place
  end function is_small

  ! ------ Exponential function

  subroutine find_exp(x, y)
    type(exact_number), intent(in) :: x
    type(exact_number), intent(out) :: y
    type(exact_number) :: k, r, term, t
    integer(int64) :: places, i
    call prepare()
    call set_integer(y, 1_int64)
    if (x%class == c_zero) return
    if (x%class == c_nan .or. .not. is_small(x, 20)) then
      call set_special(y, c_nan, .false.)
      return
    end if
    call divide(x, log_2, k)
    call round_to_integer(k)
    call get_int64(k, places)
    call multiply(k, log_2, t)
    call subtract(x, t, r)
    call scale_bits(r, -12)
    term = r
    call add_to(y, r)
    i = 1
    do while (matters(term, y))
      i = i + 1
      call multiply_by(term, r)
      call divide_small(term, i)
      call add_to(y, term)
    end do
    do i = 1, 12
      t = y
      call multiply_by(y, t)
    end do
    call scale_bits(y, int(places))
  end subroutine find_exp

  subroutine find_sinh(x, has_minus, y)              ! or cosh
    type(exact_number), intent(in) :: x
    logical, intent(in) :: has_minus
    type(exact_number), intent(out) :: y
    type(exact_number) :: e, one, inverse, square, term
    integer(int64) :: i
    if (has_minus .and. is_small(x, -1)) then
      y = x
      term = x
      call multiply(x, x, square)
      i = 1
      do while (matters(term, y))
        i = i + 2
        call multiply_by(term, square)
        call divide_small(term, i*(i - 1))
        call add_to(y, term)
      end do
      return
    end if
    call find_exp(x, e)
    call set_integer(one, 1_int64)
    call divide(one, e, inverse)
    if (has_minus) call subtract(e, inverse, y)
    if (.not. has_minus) call add(e, inverse, y)
    call scale_bits(y, -1)
  end subroutine find_sinh

  subroutine find_tanh(x, y)
    type(exact_number), intent(in) :: x
    type(exact_number), intent(out) :: y
    type(exact_number) :: s, c
    if (.not. is_small(x, 8)) then                   ! the next number to 1 is what has to be rounded
      call set_special(y, c_nan, .false.)
      return
    end if
    call find_sinh(x, .true., s)
    call find_sinh(x, .false., c)
    call divide(s, c, y)
  end subroutine find_tanh

  ! ------ Logarithm

  subroutine sum_artanh(x, y)                        ! |x| < 0.2
    type(exact_number), intent(in) :: x
    type(exact_number), intent(out) :: y
    type(exact_number) :: square, power, term
    integer(int64) :: i
    y = x
    power = x
    call multiply(x, x, square)
    i = 1
    do while (matters(power, y))
      i = i + 2
      call multiply_by(power, square)
      term = power
      call divide_small(term, i)
      call add_to(y, term)
    end do
  end subroutine sum_artanh

  subroutine find_log(x, y)
    type(exact_number), intent(in) :: x
    type(exact_number), intent(out) :: y
    type(exact_number) :: m, one, above, below, t
    integer :: place
    call prepare()
    if (x%class /= c_finite .or. x%is_negative) then
      call set_special(y, c_nan, .false.)
      return
    end if
    place = first_bit(x)
    m = x
    call scale_bits(m, -place)                       ! in [1, 2)
    call set_integer(t, 11_int64)
    call scale_bits(t, -3)
    if (compare(m, t) > 0) then                      ! in [0.69, 1.375]
      call scale_bits(m, -1)
      place = place + 1
    end if
    call set_integer(one, 1_int64)
    call subtract(m, one, above)
    call add(m, one, below)
    call divide(above, below, t)
    call sum_artanh(t, y)
    call scale_bits(y, 1)
    if (place == 0) return
    t = log_2
    call multiply_small(t, int(abs(place), int64))
    if (place < 0) call negate(t)
    call add_to(y, t)
  end subroutine find_log

  subroutine find_log_of_base(x, number, y)          ! to the base 10 or 2
    type(exact_number), intent(in) :: x
    integer(int64), intent(in) :: number
    type(exact_number), intent(out) :: y
    type(exact_number) :: a, b
    call find_log(x, a)
    call set_integer(y, number)
    call find_log(y, b)
    call divide(a, b, y)
  end subroutine find_log_of_base

  subroutine find_artanh(x, y)
    type(exact_number), intent(in) :: x
    type(exact_number), intent(out) :: y
    type(exact_number) :: one, above, below, t
    if (is_small(x, -3)) then
      call sum_artanh(x, y)
      return
    end if
    call set_integer(one, 1_int64)
    call add(one, x, above)
    call subtract(one, x, below)
    call divide(above, below, t)
    call find_log(t, y)                              ! c_nan if |x| >= 1
    call scale_bits(y, -1)
  end subroutine find_artanh

  subroutine find_arsinh(x, y)
    type(exact_number), intent(in) :: x
    type(exact_number), intent(out) :: y
    type(exact_number) :: one, r, t, size
    call set_integer(one, 1_int64)
    call multiply(x, x, t)
    call add_to(t, one)
    call root(t, r)
    if (is_small(x, -1)) then
      call divide(x, r, t)
      call find_artanh(t, y)
      return
    end if
    size = x
    size%is_negative = .false.
    call add_to(r, size)
    call find_log(r, y)
    if (x%is_negative) call negate(y)
  end subroutine find_arsinh

  subroutine find_arcosh(x, y)                       ! 2 arsinh(root((x - 1)/2)), which keeps its digits near 1
    type(exact_number), intent(in) :: x
    type(exact_number), intent(out) :: y
    type(exact_number) :: one, t, r
    call set_integer(one, 1_int64)
    if (compare(x, one) < 0) then
      call set_special(y, c_nan, .false.)
      return
    end if
    call subtract(x, one, t)
    call scale_bits(t, -1)
    call root(t, r)
    call find_arsinh(r, y)
    call scale_bits(y, 1)
  end subroutine find_arcosh

  ! ------ Angles

  subroutine reduce(x, unit, r, quarter)             ! x = quarter*pi/2 + r, and r is in radians
    type(exact_number), intent(in) :: x
    integer, intent(in) :: unit
    type(exact_number), intent(out) :: r
    integer, intent(out) :: quarter
    type(exact_number) :: k, t
    integer(int64) :: turns
    call prepare()
    quarter = 0
    r = x
    if (x%class /= c_finite) return
    if (.not. is_small(x, 60)) then
      call set_special(r, c_nan, .false.)
      return
    end if
    k = x
    if (unit == u_pi) call scale_bits(k, 1)
    if (unit == u_degree) call divide_small(k, 90_int64)
    if (unit == u_radian) then
      call divide(x, pi, k)
      call scale_bits(k, 1)
    end if
    call round_to_integer(k)
    call get_int64(k, turns)
    quarter = int(iand(turns, 3_int64))
    t = k
    if (unit == u_pi) call scale_bits(t, -1)
    if (unit == u_degree) call multiply_small(t, 90_int64)
    if (unit == u_radian) then
      call multiply(k, pi, t)
      call scale_bits(t, -1)
    end if
    call subtract(x, t, r)
    if (unit /= u_radian) call multiply_by(r, pi)
    if (unit == u_degree) call divide_small(r, 180_int64)
  end subroutine reduce

  subroutine sum_angle(r, is_cosine, y)              ! |r| < 0.8
    type(exact_number), intent(in) :: r
    logical, intent(in) :: is_cosine
    type(exact_number), intent(out) :: y
    type(exact_number) :: square, term
    integer(int64) :: i
    i = 1
    term = r
    if (is_cosine) then
      i = 0
      call set_integer(term, 1_int64)
    end if
    y = term
    call multiply(r, r, square)
    do while (matters(term, y))
      i = i + 2
      call multiply_by(term, square)
      call divide_small(term, i*(i - 1))
      call negate(term)
      call add_to(y, term)
    end do
  end subroutine sum_angle

  subroutine find_sine(x, unit, is_cosine, y)
    type(exact_number), intent(in) :: x
    integer, intent(in) :: unit
    logical, intent(in) :: is_cosine
    type(exact_number), intent(out) :: y
    type(exact_number) :: r
    integer :: quarter
    call reduce(x, unit, r, quarter)
    if (r%class == c_nan .or. r%class == c_infinite) then
      call set_special(y, c_nan, .false.)
      return
    end if
    if (is_cosine) quarter = mod(quarter + 1, 4)
    call sum_angle(r, mod(quarter, 2) == 1, y)
    if (quarter >= 2) call negate(y)
  end subroutine find_sine

  subroutine find_tangent(x, unit, y)
    type(exact_number), intent(in) :: x
    integer, intent(in) :: unit
    type(exact_number), intent(out) :: y
    type(exact_number) :: s, c
    call find_sine(x, unit, .false., s)
    call find_sine(x, unit, .true., c)
    call divide(s, c, y)
  end subroutine find_tangent

  recursive subroutine find_arctangent(x, y)
    type(exact_number), intent(in) :: x
    type(exact_number), intent(out) :: y
    type(exact_number) :: one, t, r, square, power, term
    integer(int64) :: i
    integer :: halvings
    call prepare()
    if (x%class == c_infinite .or. x%class == c_nan) then
      call set_special(y, c_nan, .false.)
      return
    end if
    call set_integer(one, 1_int64)
    if (.not. is_small(x, 1)) then                   ! pi/2 - atan(1/x)
      call divide(one, x, t)
      call find_arctangent(t, r)
      t = pi
      t%is_negative = x%is_negative
      call scale_bits(t, -1)
      call subtract(t, r, y)
      return
    end if
    t = x
    halvings = 0
    do while (.not. is_small(t, -3))                 ! atan(x) = 2 atan(x/(1 + root(1 + x*x)))
      call multiply(t, t, power)
      call add_to(power, one)
      call root(power, r)
      call add_to(r, one)
      call divide(t, r, power)
      t = power
      halvings = halvings + 1
    end do
    y = t
    power = t
    call multiply(t, t, square)
    i = 1
    do while (matters(power, y))
      i = i + 2
      call multiply_by(power, square)
      call negate(power)
      term = power
      call divide_small(term, i)
      call add_to(y, term)
    end do
    call scale_bits(y, halvings)
  end subroutine find_arctangent

  subroutine find_arcsine(x, y)                      ! atan(x/root((1 - x)(1 + x)))
    type(exact_number), intent(in) :: x
    type(exact_number), intent(out) :: y
    type(exact_number) :: one, above, below, t, r
    call prepare()
    call set_integer(one, 1_int64)
    call add(one, x, above)
    call subtract(one, x, below)
    call multiply(above, below, t)
    if (t%class == c_zero) then
      y = pi
      call scale_bits(y, -1)
      y%is_negative = x%is_negative
      return
    end if
    call root(t, r)                                  ! c_nan if |x| > 1
    call divide(x, r, t)
    call find_arctangent(t, y)
  end subroutine find_arcsine

  subroutine find_arccosine(x, y)                    ! 2 atan(root((1 - x)/(1 + x)))
    type(exact_number), intent(in) :: x
    type(exact_number), intent(out) :: y
    type(exact_number) :: one, above, below, t, r
    call prepare()
    call set_integer(one, 1_int64)
    call subtract(one, x, above)
    call add(one, x, below)
    if (below%class == c_zero) then
      y = pi
      return
    end if
    call divide(above, below, t)
    call root(t, r)
    call find_arctangent(r, y)
    call scale_bits(y, 1)
  end subroutine find_arccosine

  subroutine find_arctangent_of_two(y, x, angle)     ! atan2(y, x)
    type(exact_number), intent(in) :: y, x
    type(exact_number), intent(out) :: angle
    type(exact_number) :: t
    call prepare()
    if (y%class == c_zero .or. y%class /= c_finite .and. y%class /= c_zero .or. x%class == c_nan .or. x%class == c_infinite) then
      call set_special(angle, c_nan, .false.)
      if (y%class /= c_zero .or. x%class /= c_finite) return
      call set_special(angle, c_zero, y%is_negative)
      if (.not. x%is_negative) return
      angle = pi
      angle%is_negative = y%is_negative
      return
    end if
    if (x%class == c_zero) then
      angle = pi
      call scale_bits(angle, -1)
      angle%is_negative = y%is_negative
      return
    end if
    call divide(y, x, t)
    call find_arctangent(t, angle)
    if (.not. x%is_negative) return
    t = pi
    t%is_negative = y%is_negative
    call add_to(angle, t)
  end subroutine find_arctangent_of_two

  subroutine find_hypot(x, y, r)
    type(exact_number), intent(in) :: x, y
    type(exact_number), intent(out) :: r
    type(exact_number) :: a, b, sum
    call multiply(x, x, a)
    call multiply(y, y, b)
    call add(a, b, sum)
    call root(sum, r)
  end subroutine find_hypot

  ! ------ Powers

  subroutine find_power(x, exponent, y)              ! of a positive x, or with a whole exponent
    type(exact_number), intent(in) :: x, exponent
    type(exact_number), intent(out) :: y
    type(exact_number) :: whole, factor, t, one
    integer(int64) :: n
    whole = exponent
    call cut_fraction(whole)
    if (whole%class == c_nan .or. whole%class == c_infinite .or. x%class == c_nan .or. x%class == c_infinite) then
      call set_special(y, c_nan, .false.)
      return
    end if
    if (compare(whole, exponent) /= 0 .or. .not. is_small(whole, 20)) then
      call set_special(y, c_nan, .false.)
      if (x%class /= c_finite .or. x%is_negative) return
      call find_log(x, t)
      call multiply_by(t, exponent)
      call find_exp(t, y)
      return
    end if
    call get_int64(whole, n)
    call set_integer(one, 1_int64)
    y = one
    factor = x
    n = abs(n)
    do while (n > 0)
      if (mod(n, 2_int64) == 1) call multiply_by(y, factor)
      t = factor
      n = n/2
      if (n > 0) call multiply_by(factor, t)
    end do
    if (.not. whole%is_negative) return
    call divide(one, y, t)
    y = t
  end subroutine find_power

  ! ------ Gamma function

  ! B(2k)/(2k(2k - 1)) from the tangent numbers, which are sums of positive numbers
  subroutine prepare_stirling()
    type(exact_number) :: tangent(most_terms), t, one, power
    integer :: k, j
    if (stirling_digits == digits) return
    stirling_digits = digits
    call set_integer(one, 1_int64)
    tangent(1) = one
    do k = 2, most_terms
      t = tangent(k - 1)
      call multiply_small(t, int(k - 1, int64))
      tangent(k) = t
    end do
    do k = 2, most_terms
      do j = k, most_terms
        t = tangent(j)
        call multiply_small(t, int(j - k + 2, int64))
        tangent(j) = t
        if (j > k) then
          t = tangent(j - 1)
          call multiply_small(t, int(j - k, int64))
          power = tangent(j)
          call add_to(power, t)
          tangent(j) = power
        end if
      end do
    end do
    do k = 1, most_terms
      power = one
      call scale_bits(power, 2*k)
      call subtract(power, one, t)
      call multiply_by(t, power)
      call multiply_small(t, int(2*k - 1, int64))
      call divide(tangent(k), t, power)
      if (mod(k, 2) == 0) call negate(power)
      stirling(k) = power
    end do
  end subroutine prepare_stirling

  subroutine find_shifted(x, y, product)             ! log(gamma(x + n)) and x(x + 1)...(x + n - 1), for a positive x
    type(exact_number), intent(in) :: x
    type(exact_number), intent(out) :: y, product
    type(exact_number) :: z, one, t, u, square, power, limit
    integer :: k
    call prepare()
    call prepare_stirling()
    call set_integer(one, 1_int64)
    call set_integer(limit, 60_int64)
    product = one
    z = x
    do while (compare(z, limit) < 0)
      call multiply_by(product, z)
      call add_to(z, one)
    end do
    call find_log(z, t)                              ! (z - 1/2) log(z) - z + log(2 pi)/2 + ...
    u = one
    call scale_bits(u, -1)
    call subtract(z, u, y)
    call multiply_by(y, t)
    call replace_by_difference(y, z)
    u = pi
    call scale_bits(u, 1)
    call find_log(u, t)
    call scale_bits(t, -1)
    call add_to(y, t)
    call divide(one, z, power)
    call multiply(power, power, square)
    do k = 1, most_terms
      if (.not. matters(power, y)) exit
      call multiply(power, stirling(k), t)
      call add_to(y, t)
      call multiply_by(power, square)
    end do
  end subroutine find_shifted

  subroutine find_reflected(x, y, factor)            ! y = 1 - x and factor = pi/sin(pi x), for a negative x
    type(exact_number), intent(in) :: x
    type(exact_number), intent(out) :: y, factor
    type(exact_number) :: one, s
    call prepare()
    call set_integer(one, 1_int64)
    call subtract(one, x, y)
    call find_sine(x, u_pi, .false., s)
    call divide(pi, s, factor)
    if (s%class == c_zero) factor%class = c_nan
  end subroutine find_reflected

  recursive subroutine find_gamma(x, y)
    type(exact_number), intent(in) :: x
    type(exact_number), intent(out) :: y
    type(exact_number) :: t, product, other
    if (x%class /= c_finite .or. .not. is_small(x, 14)) then
      call set_special(y, c_nan, .false.)
      return
    end if
    if (x%is_negative) then
      call find_reflected(x, other, t)
      call find_gamma(other, product)
      call divide(t, product, y)
      return
    end if
    call find_shifted(x, t, product)
    call find_exp(t, other)
    call divide(other, product, y)
  end subroutine find_gamma

  recursive subroutine find_log_gamma(x, y)
    type(exact_number), intent(in) :: x
    type(exact_number), intent(out) :: y
    type(exact_number) :: t, product, other
    if (x%class /= c_finite) then
      call set_special(y, c_nan, .false.)
      return
    end if
    if (x%is_negative) then
      call find_reflected(x, other, t)
      t%is_negative = .false.
      call find_log(t, y)
      call find_log_gamma(other, t)
      call replace_by_difference(y, t)
      return
    end if
    call find_shifted(x, y, product)
    call find_log(product, t)
    call replace_by_difference(y, t)
  end subroutine find_log_gamma

  ! ------ Error function

  !> J of the order n: (x/2)**n/n! (1 - (x/2)**2/(1 (n + 1)) + (x/2)**4/(1 2 (n + 1)(n + 2)) - ...)
  subroutine find_bessel(n, x, y)
    integer(int64), intent(in) :: n
    type(exact_number), intent(in) :: x
    type(exact_number), intent(out) :: y
    type(exact_number) :: half, square, term
    integer(int64) :: i
    call prepare()
    call set_special(y, c_nan, .false.)
    if (.not. is_small(x, 5) .or. n < 0 .or. n > 100) return           ! the terms of a large x cancel each other
    half = x
    if (x%class == c_finite) call scale_bits(half, -1)
    call set_integer(term, 1_int64)
    do i = 1, n
      call multiply_by(term, half)
      call divide_small(term, i)
    end do
    y = term
    call multiply(half, half, square)
    i = 1
    do while (matters(term, y) .or. i < 40)
      call multiply_by(term, square)
      call divide_small(term, i)
      call divide_small(term, n + i)
      call negate(term)
      call add_to(y, term)
      i = i + 1
    end do
  end subroutine find_bessel

  subroutine find_erf(x, is_rest, is_scaled, y)      ! erf(x), erfc(x) = 1 - erf(x) or erfc(x)*exp(x*x)
    type(exact_number), intent(in) :: x
    logical, intent(in) :: is_rest, is_scaled
    type(exact_number), intent(out) :: y
    type(exact_number) :: square, e, term, one, t, u
    integer(int64) :: i
    call prepare()
    if (x%class /= c_finite .and. x%class /= c_zero .or. .not. is_small(x, 7)) then
      call set_special(y, c_nan, .false.)
      return
    end if
    call set_integer(one, 1_int64)
    call multiply(x, x, square)
    call find_exp(square, e)
    call root(pi, u)
    call set_integer(t, 12_int64)
    if (is_rest .and. compare(x, t) > 0) then        ! 1/(x root(pi)) (1 - 1/(2 x x) + 3/(2 x x)**2 - ...)
      y = one
      term = one
      call scale_bits(square, 1)
      i = 1
      do while (matters(term, y))
        t = term
        call multiply_small(t, i)
        call divide(t, square, term)
        call negate(term)
        if (2*i > 144) exit
        call add_to(y, term)
        i = i + 2
      end do
      call multiply(x, u, t)
      call divide(y, t, term)
      y = term
      if (is_scaled) return
      call divide(y, e, term)
      y = term
      return
    end if
    y = x                                            ! 2/root(pi) exp(-x x) (x + 2 x**3/3 + 4 x**5/(3*5) + ...)
    term = x
    call scale_bits(square, 1)
    i = 1
    do while (matters(term, y))
      i = i + 2
      call multiply_by(term, square)
      call divide_small(term, i)
      call add_to(y, term)
    end do
    call multiply(u, e, t)
    call scale_bits(y, 1)
    call divide(y, t, term)
    y = term
    if (.not. is_rest) return
    call subtract(one, term, y)
    if (is_scaled) call multiply_by(y, e)
  end subroutine find_erf

end module exact_functions
