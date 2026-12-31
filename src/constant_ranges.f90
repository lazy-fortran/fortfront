!> Results of constant expressions that their type cannot hold
!!
!! 1.0/0.0, sqrt(-1.0) and int(1e10) are mistakes, also where the program never comes. huge(1.0)*2 is none here, because many
!! programs find infinity in this way and gfortran takes it
module constant_ranges
  use, intrinsic :: iso_fortran_env, only: int64
  use messages, only: wraps_numbers, reject
  use fortran_tokens, only: token, k_text, k_boz, k_hollerith
  use exact_numbers, only: exact_number, c_zero, c_finite, c_nan, set_integer, compare, first_bit, get_int64, round_to_integer, &
    cut_fraction
  use real_functions, only: round_to_kind
  use tree, only: node, e_binary, e_intrinsic, e_literal, e_named
  use expressions, only: op_divide
  use symbols, only: types, is_unsigned, b_integer, b_real, b_complex
  use intrinsics, only: intrinsic, c_reduction, i_abs, i_int, i_nint, i_floor, i_ceiling, i_dim, i_sum, i_product
  use constant_values, only: find_function_name, find_number_of_intrinsic, find_number, find_value, &
    is_constant_expression, is_too_large
  implicit none
  private

  public :: check_division, check_function_range

contains

  function can_be_checked(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    answer = .false.
    if (wraps_numbers .or. node(n)%rank /= 0 .or. node(n)%type <= 0) return
    if (types(node(n)%type)%base < b_integer .or. types(node(n)%type)%base > b_complex) return
    if (is_unsigned(node(n)%type) .or. types(node(n)%type)%kind == 0) return
    answer = is_constant_expression(n)
  end function can_be_checked

  function fits_kind(value, kind) result(answer)
    integer(int64), intent(in) :: value
    integer, intent(in) :: kind
    logical :: answer
    integer(int64) :: rest
    answer = .true.
    if (kind >= 8) return
    rest = ishft(value, -(8*kind - 1))               ! without the bits that fit
    answer = rest == 0 .or. rest == ishft(-1_int64, -(8*kind - 1))
  end function fits_kind

  subroutine check_division(n)                       ! 1.0/0.0. Whole numbers are checked elsewhere
    integer, intent(in) :: n
    type(exact_number) :: a, b
    integer :: left
    logical :: is_known
    if (node(n)%kind /= e_binary .or. node(n)%symbol /= op_divide) return
    if (.not. can_be_checked(n) .or. types(node(n)%type)%base == b_integer) return
    left = node(n)%child
    call find_number(left, a, b, is_known)
    if (.not. is_known) return
    call find_number((node(left)%next), a, b, is_known)
    if (.not. is_known) return
    if (a%class == c_zero .and. b%class == c_zero) call reject(node(n)%token, 'division by zero')
  end subroutine check_division

  subroutine check_size(n, a, b)                     ! of a real or complex result before it is rounded
    integer, intent(in) :: n
    type(exact_number), intent(in) :: a, b
    type(exact_number) :: x, y
    x = a
    y = b
    if (types(node(n)%type)%base == b_real) y = a
    if (x%class == c_nan .or. y%class == c_nan) return
    call round_to_kind(x, types(node(n)%type)%kind)
    call round_to_kind(y, types(node(n)%type)%kind)
    if (x%class == c_nan .or. y%class == c_nan) call reject(node(n)%token, 'result too large')
  end subroutine check_size

  subroutine check_function_range(n)                 ! of an intrinsic function
    integer, intent(in) :: n
    type(exact_number) :: x, y, a, b
    character(len=12) :: name
    integer(int64) :: value, other
    integer :: argument, rule, base
    logical :: is_known
    if (node(n)%kind /= e_intrinsic) return
    if (.not. can_be_checked(n)) return
    argument = node(node(n)%child)%next
    if (argument == 0) return
    if (node(argument)%kind == e_named .or. node(argument)%type <= 0) return
    rule = intrinsic(node(n)%symbol)%rule
    base = types(node(argument)%type)%base
    is_too_large = .false.
    if (types(node(n)%type)%base == b_integer) then
      if (intrinsic(node(n)%symbol)%class == c_reduction) then
        if (rule == i_sum .or. rule == i_product) call find_value(n, value, is_known)
        if (is_too_large) call reject(node(n)%token, 'result too large')
      else if (base == b_integer .and. (rule == i_int .or. rule == i_abs)) then
        if (is_unsigned(node(argument)%type)) return
        if (node(argument)%kind == e_literal) then   ! z'ff' has no type
          base = token(node(argument)%token)%kind
          if (base == k_text .or. base == k_boz .or. base == k_hollerith) return
        end if
        call find_value(argument, value, is_known)
        if (.not. is_known) return
        if (rule == i_abs) value = abs(value)
        if (.not. fits_kind(value, types(node(n)%type)%kind)) call reject(node(n)%token, 'result too large')
      else if (base == b_integer .and. rule == i_dim .and. types(node(n)%type)%kind <= 4) then
        call find_value(argument, value, is_known)
        if (.not. is_known .or. node(argument)%next == 0) return
        if (node(node(argument)%next)%kind == e_named) return
        call find_value((node(argument)%next), other, is_known)
        if (.not. is_known .or. value <= other) return
        if (.not. fits_kind(value - other, types(node(n)%type)%kind)) call reject(node(n)%token, 'result too large')
      else if (base == b_real .and. (rule == i_int .or. rule == i_nint .or. rule == i_floor .or. rule == i_ceiling)) then
        call find_number(argument, x, y, is_known)
        if (.not. is_known .or. x%class /= c_finite .or. types(node(n)%type)%kind > 8) return
        if (rule == i_nint) call round_to_integer(x)
        if (rule /= i_nint) call cut_fraction(x)
        if (x%class /= c_finite) return
        if (first_bit(x) < 63) then
          call get_int64(x, value)
          if (fits_kind(value, types(node(n)%type)%kind)) return
        else if (first_bit(x) == 63 .and. x%is_negative .and. types(node(n)%type)%kind == 8) then
          return                                     ! perhaps -2**63
        end if
        call reject(node(n)%token, 'result too large')
      end if
      return
    end if
    if (intrinsic(node(n)%symbol)%class == c_reduction) then
      if (rule == i_sum .or. rule == i_product) call find_number(n, x, y, is_known)
      if (is_too_large) call reject(node(n)%token, 'result too large')
      return
    end if
    call find_number(argument, a, b, is_known)
    if (.not. is_known) return
    call find_function_name(n, name)
    if (base == b_real) call check_argument(argument, name, a)
    if (name == 'tan' .or. name == 'tand' .or. name == 'tanpi') return       ! programs look for infinity here
    call find_number_of_intrinsic(n, x, y, is_known)
    if (is_known) call check_size(n, x, y)
  end subroutine check_function_range

  subroutine check_argument(n, name, a)              ! n: the first argument, a its value
    integer, intent(in) :: n
    character(len=*), intent(in) :: name
    type(exact_number), intent(in) :: a
    type(exact_number) :: one, size, second, unused
    integer :: order
    logical :: is_known, is_right
    call set_integer(one, 1_int64)
    size = a
    if (size%class /= c_zero) size%is_negative = .false.
    order = compare(size, one)
    is_right = .true.
    select case (name)
    case ('log', 'log10')
      is_right = a%class /= c_zero .and. .not. a%is_negative
    case ('sqrt')
      is_right = a%class == c_zero .or. .not. a%is_negative
    case ('asin', 'acos', 'asind', 'acosd', 'asinpi', 'acospi')
      is_right = order <= 0
    case ('atanh')
      is_right = order < 0
    case ('acosh')
      is_right = order >= 0 .and. .not. a%is_negative
    case ('gamma', 'log_gamma')
      is_right = a%class /= c_zero
    case ('atan2', 'atan2d', 'atan2pi', 'mod', 'modulo')
      if (node(n)%next == 0) return
      if (node(node(n)%next)%kind == e_named .or. a%class /= c_zero .and. name(1:3) == 'ata') return
      call find_number((node(n)%next), second, unused, is_known)
      is_right = .not. is_known .or. second%class /= c_zero
    end select
    if (.not. is_right) call reject(node(n)%token, 'the function has no value for this argument')
  end subroutine check_argument
end module constant_ranges
