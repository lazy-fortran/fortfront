! Constants: digits and characters in the source, values of integer and logical expressions, and what counts as constant (10.1.12).
module constant_values
  use, intrinsic :: iso_fortran_env, only: int64
  use intrinsics, only: c_impure
  use rule_numbers, only: r_lower_bound, r_assumed_implied_spec
  use symbols, only: a_assumed, l_assumed
  use fortran_tokens, only: source_text, spelling, token, skip_continuation, symbol_code, k_symbol, k_text, k_boz, k_hollerith, &
                            k_name, reads_structures
  use names, only: enter_text
  use exact_numbers, only: exact_number, c_zero, c_finite, c_infinite, c_nan, set_integer, set_special, &
                           negate, add, subtract, multiply, &
                           divide, compare, cut_fraction, round_to_integer, first_bit, get_int64
  use exact_functions, only: find_power
  use real_functions, only: read_number, round_to_kind, apply_function, apply_to_complex, multiply_complex, divide_complex, &
                            raise_complex, set_property
  use messages, only: reject, has_escapes, is_extended, wraps_numbers, lacks_real_10
  use tree, only: node, e_name, e_literal, e_unary, e_binary, e_member, e_section, e_empty, e_named, e_constructor, e_typed, &
                  e_implied_do, e_complex, e_choice, e_parentheses, e_element, e_part, e_substring, e_intrinsic, e_structure
  use expressions, only: w_true, op_power, op_multiply, op_divide, op_add, op_subtract, op_equal, op_not_equal, op_less, &
                         op_less_equal, op_greater, op_greater_equal, op_and, op_or, op_equivalent, op_different
  use symbols, only: b_derived, b_character, &
                     symbol, types, scope, entry, is_unsigned, b_integer, b_real, b_complex, b_logical, b_typeless, b_nothing, &
                     s_constant, &
               s_variable, s_component, &
               s_parameter, s_function, &
                     s_subroutine, a_explicit, a_implied, a_assumed_size, b_unknown, s_unknown, s_intrinsic
  use intrinsics, only: intrinsic, argument, c_elemental, c_inquiry, c_reduction, i_maxval, i_minval, i_sum, i_product, &
               i_count, i_any, i_all, i_reshape, i_iand, i_ior, i_ieor, i_ishft, i_mod, i_min, i_max, i_abs, &
               i_int, i_ichar, i_len, i_len_trim, i_trim, i_transfer, &
                        i_size, i_kind, i_selected_int, i_selected_logical, i_selected_unsigned, i_is_end, i_is_eor, &
                        i_selected_real, i_bit_size, i_huge, i_not, &
                            i_shiftl, i_shiftr, &
                        i_shifta, i_modulo, i_range, i_precision, i_digits, i_rank, i_storage, i_selected_char, i_popcnt, &
                        i_leadz, i_trailz, i_sign, i_ibset, i_ibclr, i_btest, i_merge, i_logical, i_iachar, i_dim, i_c_sizeof, &
                        i_allocated, i_associated, i_present, i_shape, i_lbound, i_ubound, i_minexponent, i_maxexponent, i_radix, &
                        i_nint, i_floor, i_ceiling, i_achar, i_char, i_new_line
  implicit none
  private
  public :: read_escape, find_function_name, find_number_of_intrinsic
  public :: find_character, find_number, find_number_behind, find_known_number, can_be_number, forget_numbers
  public :: find_start, filled_length, is_control, find_range, find_element, get_long_bits, get_integer, get_character, &
               next_character, &
               text_length, &
            find_value, is_constant, is_constant_expression

  logical :: was_escape                              ! the last character of a text
  integer(int64) :: elements_before = -1             ! an array stands for its element behind so many others. -1: for itself
  integer, parameter :: want_integer = 1, want_number = 2, want_all = 3
  integer :: wanted = want_integer                   ! of an array: an element as integer or found_x + i*found_y, or all of them
  type(exact_number) :: found_x, found_y, total_x, total_y
  integer, parameter :: fold_limit = 100000          ! elements of an array that are added up here
  integer :: fold_rule, fold_count                   ! sum, product and so on, and how many elements there were
  logical :: fold_failed
  logical :: keeps_special = .false.                 ! also infinity and what is no number are known values
  logical, public :: has_wrapped = .false.           ! a result with kind 8 has lost its upper bits
  logical, public :: is_too_large = .false.          ! a sum or product left its kind
  integer(int64) :: fold_value
  integer, parameter :: kept_limit = 64
  integer :: kept_symbol(kept_limit), kept_start(kept_limit)     ! constants whose value has been found
  type(exact_number) :: kept_x(kept_limit), kept_y(kept_limit)

contains

  function sum_of_bits(a, b) result(c)               ! modulo 2**64
    integer(int64), intent(in) :: a, b
    integer(int64) :: c, low, high
    low = iand(a, 4294967295_int64) + iand(b, 4294967295_int64)
    high = ishft(a, -32) + ishft(b, -32) + ishft(low, -32)
    c = ior(ishft(high, 32), iand(low, 4294967295_int64))
  end function sum_of_bits

  function product_of_bits(a, b) result(c)           ! modulo 2**64
    integer(int64), intent(in) :: a, b
    integer(int64) :: c
    integer :: i
    c = 0
    do i = 0, 63
      if (iand(ishft(b, -i), 1_int64) == 1) c = sum_of_bits(c, ishft(a, i))
    end do
  end function product_of_bits

  ! ------ Literals

  subroutine get_integer(n, value, is_known)         ! not known: more than 64 bits
    integer, intent(in) :: n
    integer(int64), intent(out) :: value
    logical, intent(out) :: is_known
    integer(int64), parameter :: largest = 9223372036854775807_int64
    integer(int64) :: digit
    integer :: i, t
    t = node(n)%token
    value = 0
    is_known = .true.
    if (is_unsigned(node(n)%type)) then
      call get_unsigned(n, value, is_known)
      return
    end if
    do i = token(t)%place, token(t)%place + token(t)%length - 1
      digit = ichar(source_text%c(i)) - ichar('0')
      if (value > (largest - digit)/10) then
        is_known = .false.
        if (types(node(n)%type)%kind == 16) return
        if (.not. wraps_numbers) call reject(t, 'number too large')
        is_known = .true.
        value = product_of_bits(value, 10_int64)
        value = sum_of_bits(value, digit)
      else
        value = 10*value + digit
      end if
    end do
    if (wraps_numbers) call cut(value, 8*min(types(node(n)%type)%kind, 8))
    if (types(node(n)%type)%kind <= 4) then
      if (value > ishft(1_int64, 8*types(node(n)%type)%kind - 1) - 1) call reject(t, 'number too large')
    end if
  end subroutine get_integer

  subroutine get_unsigned(n, value, is_known)        ! 4294967295u
    integer, intent(in) :: n
    integer(int64), intent(out) :: value
    logical, intent(out) :: is_known
    integer(int64) :: digit
    integer :: i, t
    t = node(n)%token
    value = 0
    is_known = .true.
    do i = token(t)%place, token(t)%place + token(t)%length - 2
      digit = ichar(source_text%c(i)) - ichar('0')
      if (value < 0 .or. value > 1844674407370955161_int64 .or. (value == 1844674407370955161_int64 .and. digit > 5)) &
        is_known = .false.
      if (is_known) value = sum_of_bits(product_of_bits(value, 10_int64), digit)
    end do
    if (.not. is_known .and. types(node(n)%type)%kind < 16) call reject(t, 'number too large')
    call wrap(node(n)%type, value)                   ! gfortran only warns
  end subroutine get_unsigned

  ! The next character of a text in the source. at = 0 before the first call and after the last character
  subroutine get_character(t, at, byte)
    integer, intent(in) :: t
    integer, intent(inout) :: at
    integer, intent(out) :: byte
    integer :: first, last, i
    was_escape = .false.
    first = token(t)%place
    last = first + token(t)%length - 1
    if (token(t)%kind == k_hollerith) then           ! 5hhello
      if (at == 0) then
        at = first
        do while (source_text%c(at) >= '0' .and. source_text%c(at) <= '9')
          at = at + 1
        end do
      end if
      at = at + 1
      byte = 32                                      ! blanks up to a multiple of 8, as in flang
      if (at <= last) byte = ichar(source_text%c(at))
      if (at <= last) return
      i = first
      do while (source_text%c(i) >= '0' .and. source_text%c(i) <= '9')
        i = i + 1
      end do
      if (at - i > 8*((last - i + 7)/8)) then
        at = 0
        byte = 0
      end if
      return
    end if
    if (at == 0) at = first
    at = at + 1
    byte = 0
    if (source_text%c(at) == '&') then               ! perhaps the end of the line
      i = at + 1
      do while (source_text%c(i) == ' ' .or. source_text%c(i) == achar(13))
        i = i + 1
      end do
      if (source_text%c(i) == achar(10)) call skip_continuation(source_text, at)
    end if
    if (at >= last) then
      at = 0
      return
    end if
    byte = ichar(source_text%c(at))
    if (source_text%c(at) == source_text%c(first)) then                    ! 'it''s'
      at = at + 1
      if (source_text%c(at) == '&') call skip_continuation(source_text, at)
    end if
    if (has_escapes .and. byte == 92) call read_escape(at, byte)
  end subroutine get_character

  ! at: the backslash, then the last character of the sequence. One that is unknown stays as it is
  subroutine read_escape(at, code)
    integer, intent(inout) :: at, code
    character(len=9), parameter :: letters = 'abtnvfr0\'
    character(len=16), parameter :: digits = '0123456789abcdef'
    integer, parameter :: codes(9) = [7, 8, 9, 10, 11, 12, 13, 0, 92]
    character(len=1) :: letter
    integer :: i, k, count, value
    do i = 1, 9
      if (source_text%c(at + 1) == letters(i:i)) then
        code = codes(i)
        at = at + 1
        was_escape = .true.
        return
      end if
    end do
    count = 0
    if (source_text%c(at + 1) == 'x') count = 2
    if (source_text%c(at + 1) == 'u') count = 4
    if (source_text%c(at + 1) == 'U') count = 8
    if (count == 0) return
    value = 0
    do i = 2, count + 1
      letter = source_text%c(at + i)
      if (letter >= 'A' .and. letter <= 'F') letter = achar(ichar(letter) + 32)
      k = 1
      do while (k <= 16)
        if (digits(k:k) == letter) exit
        k = k + 1
      end do
      if (k > 16) return
      value = ior(ishft(value, 4), k - 1)
    end do
    was_escape = .true.
    code = value
    at = at + count + 1
  end subroutine read_escape

  ! The same for a text of this kind. The source is UTF-8, so one of kind 4 can take several bytes there
  subroutine next_character(t, kind, at, code)
    integer, intent(in) :: t, kind
    integer, intent(inout) :: at
    integer, intent(out) :: code
    integer :: ahead, byte, rest
    call get_character(t, at, code)
    if (kind /= 4 .and. code > 255) call reject(t, 'a text of kind 1 cannot have this character')
    if (kind /= 4 .or. code < 192 .or. was_escape) return
    rest = 1
    if (code >= 224) rest = 2
    if (code >= 240) rest = 3
    code = iand(code, ishft(63, -rest))
    do while (rest > 0)
      ahead = at
      call get_character(t, ahead, byte)
      if (byte < 128 .or. byte > 191) call reject(t, 'a text of kind 4 has to be UTF-8')
      code = ior(ishft(code, 6), iand(byte, 63))
      at = ahead
      rest = rest - 1
    end do
  end subroutine next_character

  function text_length(t, kind) result(length)
    integer, intent(in) :: t, kind
    integer :: length, at, code
    length = 0
    at = 0
    do
      call next_character(t, kind, at, code)
      if (at == 0) exit
      length = length + 1
    end do
  end function text_length

  ! ------ Values

  function is_constant(n) result(answer)             ! a name that stands for a value
    integer, intent(in) :: n
    logical :: answer
    answer = node(n)%kind == e_name
    if (answer) answer = symbol(node(n)%symbol)%kind == s_constant
  end function is_constant

  recursive subroutine count_components(type, s, number, is_found)         ! number: of the component s, those of the parent first
    integer, intent(in) :: type, s
    integer, intent(inout) :: number
    logical, intent(inout) :: is_found
    integer :: e
    if (symbol(type)%parent > 0) call count_components(symbol(type)%parent, s, number, is_found)
    e = scope(symbol(type)%inner)%first
    do while (e > 0 .and. .not. is_found)
      if (symbol(entry(e)%symbol)%kind == s_component .and. symbol(entry(e)%symbol)%parent == 0) then
        number = number + 1
        is_found = entry(e)%symbol == s
      end if
      e = entry(e)%next
    end do
  end subroutine count_components

  recursive subroutine find_start(n, value)
    integer, intent(in) :: n
    integer, intent(out) :: value
    value = 0
    if (node(n)%kind == e_member .and. node(n)%rank > 0) return
    call find_any_start(n, value)
  end subroutine find_start

  ! The expression behind the name of a constant or behind x%y with a constant x. 0: not known
  recursive subroutine find_any_start(n, value)
    integer, intent(in) :: n
    integer, intent(out) :: value
    integer :: structure, a, number, i, s
    logical :: is_found
    value = n
    s = node(n)%symbol
    if (node(n)%kind == e_name) then
      value = 0
      if (s == 0) return
      if (symbol(s)%kind /= s_constant .or. symbol(s)%start == 0) return
      call find_any_start(symbol(s)%start, value)
    else if (node(n)%kind == e_member) then
      value = 0
      if (s == 0) return
      if (symbol(s)%kind /= s_component) return
      call find_any_start(node(n)%child, structure)
      if (structure == 0) return
      if (node(structure)%kind /= e_structure) return
      number = 0
      is_found = .false.
      call count_components(node(structure)%symbol, s, number, is_found)
      a = node(node(structure)%child)%next
      i = 0
      do while (a > 0)
        i = i + 1
        if (node(a)%kind == e_named) then
          if (token(node(a)%token)%value == symbol(s)%name) then
            value = node(a)%child
          else if (symbol(node(structure)%symbol)%parent > 0 .and. types(node(node(a)%child)%type)%base == b_derived) then
            value = 0                                ! it can be the whole parent
            return
          end if
        else if (i == 1 .and. symbol(node(structure)%symbol)%parent > 0) then
          return                                     ! it can be the whole parent
        else if (i == number) then
          value = a
        end if
        a = node(a)%next
      end do
      if (value == 0) value = symbol(s)%start
      if (value > 0) call find_any_start((value), value)
    else if (node(n)%kind == e_element) then         ! a(1) with a = t(4) for all elements
      a = node(n)%child
      if (node(a)%kind /= e_name) return
      if (.not. is_constant(a) .or. symbol(node(a)%symbol)%start == 0) return
      if (node(symbol(node(a)%symbol)%start)%rank == 0) then
        call find_any_start(symbol(node(a)%symbol)%start, value)
      else if (node(a)%rank == 1) then
        call find_listed(a, node(a)%next, number)
        if (number > 0) call find_any_start(number, value)
      end if
    end if
  end subroutine find_any_start

  recursive subroutine find_listed(a, place, value)  ! a(2) with a = [t(1), t(2)]. 0: not known
    integer, intent(in) :: a, place
    integer, intent(out) :: value
    integer(int64) :: index
    logical :: is_known
    integer :: element
    value = 0
    element = symbol(node(a)%symbol)%start
    if (place == 0 .or. node(element)%kind /= e_constructor) return
    if (node(place)%kind == e_section) return
    call find_value(place, index, is_known)
    if (.not. is_known) return
    index = index - symbol(node(a)%symbol)%lower
    if (index < 0) return
    element = node(element)%child
    do while (element > 0)
      if (node(element)%kind == e_implied_do .or. node(element)%rank > 0) return
      if (node(element)%kind /= e_typed) then
        if (index == 0) then
          value = element
          return
        end if
        index = index - 1
      end if
      element = node(element)%next
    end do
  end subroutine find_listed

  subroutine forget_numbers()                        ! another program begins
    integer :: i
    do i = 1, kept_limit
      kept_symbol(i) = 0
    end do
  end subroutine forget_numbers

  ! The value of an integer or logical expression whose types are known
  recursive subroutine find_value(n, value, is_known)
    integer, intent(in) :: n
    integer(int64), intent(out) :: value
    logical, intent(out) :: is_known
    integer :: base, start
    value = 0
    is_known = .false.
    if (node(n)%type == 0) return                    ! a procedure, or what has no type yet
    base = types(node(n)%type)%base
    if (base == b_typeless .and. node(n)%kind == e_literal) then
      call get_bits(node(n)%token, value)
      is_known = .true.
      return
    end if
    if (base /= b_integer .and. base /= b_logical) return
    if (elements_before >= 0 .and. node(n)%rank > 0 .and. .not. is_calculated_by_element(n)) then
      call find_element(n, elements_before, value, is_known)
      return
    end if
    select case (node(n)%kind)
    case (e_literal)
      is_known = .true.
      if (token(node(n)%token)%kind == k_text .or. token(node(n)%token)%kind == k_hollerith .or. &
          token(node(n)%token)%kind == k_boz) then
        call get_bits(node(n)%token, value)
        if (base == b_logical) then
          if (value /= 0) value = 1
        else if (types(node(n)%type)%kind < 8) then
          call cut_to_bytes(types(node(n)%type)%kind, value)
        end if
        if (is_unsigned(node(n)%type)) call wrap(node(n)%type, value)
      else if (base == b_integer) then
        call get_integer(n, value, is_known)
      else if (token(node(n)%token)%value == w_true) then
        value = 1
      end if
    case (e_name)
      is_known = is_constant(n) .and. symbol(node(n)%symbol)%is_known
      if (is_known) value = symbol(node(n)%symbol)%value
    case (e_member)
      if (node(n)%symbol == 0 .and. is_part(n, 'kind') .and. node(node(n)%child)%type > 0) then
        value = types(node(node(n)%child)%type)%kind
        is_known = value > 0
        return
      end if
      call find_start(n, start)
      if (start > 0) then
        if (node(start)%kind /= e_member) call find_value(start, value, is_known)
      end if
    case (e_parentheses)
      call find_value(node(n)%child, value, is_known)
    case (e_unary)
      call find_value(node(n)%child, value, is_known)
      if (node(n)%symbol == op_subtract .and. is_unsigned(node(n)%type)) then
        value = sum_of_bits(ieor(value, -1_int64), 1_int64)
      else if (node(n)%symbol == op_subtract) then
        value = -value
        if (wraps_numbers) call cut(value, 8*min(types(node(n)%type)%kind, 8))
      end if
      if (node(n)%symbol == op_different) value = 1 - value
    case (e_binary)
      if (is_number(node(n)%child) .or. is_number(node(node(n)%child)%next)) then
        call compare_numbers(n, value, is_known)
      else
        call find_result(n, value, is_known)
      end if
    case (e_element)
      call find_element_value(n, value, is_known)
    case (e_intrinsic)
      if (is_whole_of_number(n)) then
        call find_whole(n, value, is_known)
        return
      end if
      if (base == b_logical) then
        call find_nan(n, value, is_known)
        if (is_known) return
      end if
      call find_intrinsic_value(intrinsic(node(n)%symbol)%rule, node(node(n)%child)%next, value, is_known)
      if (.not. is_known) call find_contiguity(n, value, is_known)
      if (is_known) call shorten(n, value, is_known)
      if (intrinsic(node(n)%symbol)%rule == i_iachar .and. base == b_integer) call cut(value, 8*min(types(node(n)%type)%kind, 8))
    end select
    if (is_known .and. base == b_integer) then
      if (is_unsigned(node(n)%type)) then
        call wrap(node(n)%type, value)
        if (types(node(n)%type)%kind == 16 .and. value < 0) is_known = .false.
      end if
    end if
  end subroutine find_value

  function is_part(n, name) result(answer)           ! x%kind, z%re
    integer, intent(in) :: n
    character(len=*), intent(in) :: name
    logical :: answer
    integer :: word
    call enter_text(spelling, name, word)
    answer = token(node(n)%token + 1)%value == word
  end function is_part

  function is_number(n) result(answer)               ! real or complex
    integer, intent(in) :: n
    logical :: answer
    answer = types(node(n)%type)%base == b_real .or. types(node(n)%type)%base == b_complex
  end function is_number

  function is_whole_of_number(n) result(answer)      ! int(x), nint(x) and so on
    integer, intent(in) :: n
    logical :: answer
    integer :: a, rule
    answer = .false.
    rule = intrinsic(node(n)%symbol)%rule
    if (rule /= i_int .and. rule /= i_nint .and. rule /= i_floor .and. rule /= i_ceiling) return
    a = node(node(n)%child)%next
    if (a == 0) return
    if (node(a)%kind /= e_named) answer = is_number(a)
  end function is_whole_of_number

  recursive subroutine find_nan(n, value, is_known)  ! isnan(0.0/0.0)
    integer, intent(in) :: n
    integer(int64), intent(inout) :: value
    logical, intent(out) :: is_known
    type(exact_number) :: x, y
    character(len=12) :: name
    integer :: a
    is_known = .false.
    if (node(n)%kind /= e_intrinsic .or. node(n)%child == 0) return
    if (node(node(n)%child)%kind /= e_name) return   ! a conversion
    call find_function_name(n, name)
    a = node(node(n)%child)%next
    if (name /= 'isnan' .or. a == 0) return
    if (node(a)%kind == e_named .or. node(a)%rank > 0) return
    keeps_special = .true.
    call find_number(a, x, y, is_known)
    keeps_special = .false.
    if (is_known .and. x%class == c_nan) value = 1
  end subroutine find_nan

  subroutine wrap(type, value)                       ! of an integer without sign. Kind 8: the bits
    integer, intent(in) :: type
    integer(int64), intent(inout) :: value
    if (types(type)%kind < 8) value = iand(value, ishft(1_int64, 8*types(type)%kind) - 1)
  end subroutine wrap

  function is_below(a, b) result(answer)             ! for bits without sign
    integer(int64), intent(in) :: a, b
    logical :: answer
    answer = a < b
    if ((a < 0) .neqv. (b < 0)) answer = b < 0
  end function is_below

  subroutine divide_bits(a, b, quotient, rest)       ! without sign
    integer(int64), intent(in) :: a, b
    integer(int64), intent(out) :: quotient, rest
    integer :: i
    logical :: is_large
    quotient = 0
    rest = 0
    do i = 63, 0, -1
      is_large = rest < 0
      rest = ior(ishft(rest, 1), iand(ishft(a, -i), 1_int64))
      if (is_large .or. .not. is_below(rest, b)) then
        rest = sum_of_bits(rest, sum_of_bits(ieor(b, -1_int64), 1_int64))
        quotient = ior(quotient, ishft(1_int64, i))
      end if
    end do
  end subroutine divide_bits

  subroutine cut_to_bytes(bytes, value)              ! the low bytes as a number
    integer, intent(in) :: bytes
    integer(int64), intent(inout) :: value
    integer(int64) :: half
    half = ishft(1_int64, 8*bytes - 1)
    value = iand(value, 2*half - 1)
    if (value >= half) value = value - 2*half
  end subroutine cut_to_bytes

  subroutine shorten(n, value, is_known)             ! int(z'ff', int8) = -1
    integer, intent(in) :: n
    integer(int64), intent(inout) :: value
    logical, intent(inout) :: is_known
    integer(int64) :: high
    integer :: a, unused
    a = node(node(n)%child)%next
    if (a == 0) return
    if (types(node(a)%type)%base /= b_typeless) return
    unused = 64 - 8*types(node(n)%type)%kind
    if (unused < 0 .and. node(a)%kind == e_literal) then
      call get_long_bits(node(a)%token, high, value)
      is_known = high == 0 .and. value >= 0
    end if
    if (unused <= 0) return
    value = ishft(value, unused)
    if (value < 0) then
      value = -1 - ishft(-1 - value, -unused)
    else
      value = ishft(value, -unused)
    end if
  end subroutine shorten

  subroutine get_bits(t, value)                      ! the last 64
    integer, intent(in) :: t
    integer(int64), intent(out) :: value
    integer(int64) :: high
    call get_long_bits(t, high, value)
  end subroutine get_bits

  subroutine get_long_bits(t, high, value)           ! z'ff', b'101', '17'o
    integer, intent(in) :: t
    integer(int64), intent(out) :: high, value
    integer :: i, first, last, digit, bits
    character(len=1) :: letter
    if (token(t)%kind /= k_boz) then
      call get_text_bits(t, high, value)
      return
    end if
    first = token(t)%place
    last = first + token(t)%length - 1
    letter = achar(token(t)%value)
    bits = 4
    if (letter == 'b' .or. letter == 'B') bits = 1
    if (letter == 'o' .or. letter == 'O') bits = 3
    value = 0
    high = 0
    digit = 0
    i = first - 1
    do while (i < last)
      i = i + 1
      if (source_text%c(i) == '&') call skip_continuation(source_text, i)
      letter = source_text%c(i)
      if (letter == '''' .or. letter == '"') then
        digit = digit + 1
      else if (digit == 1) then
        high = ior(ishft(high, bits), ishft(value, bits - 64))
        value = ior(ishft(value, bits), int(mod(index('0123456789abcdef0123456789ABCDEF', letter) - 1, 16), int64))
      end if
    end do
  end subroutine get_long_bits

  subroutine get_text_bits(t, high, value)           ! 4habcd as a number: the first 16 characters, with spaces behind them
    integer, intent(in) :: t
    integer(int64), intent(out) :: high, value
    integer :: i, at, byte
    value = 0
    high = 0
    at = 0
    byte = 32
    do i = 0, 15
      if (i == 0 .or. at > 0) call get_character(t, at, byte)
      if (at == 0) byte = 32
      if (i < 8) value = ior(value, ishft(int(byte, int64), 8*i))
      if (i >= 8) high = ior(high, ishft(int(byte, int64), 8*i - 64))
    end do
  end subroutine get_text_bits

  recursive subroutine find_result(n, value, is_known)           ! of an operator
    integer, intent(in) :: n
    integer(int64), intent(inout) :: value
    logical, intent(out) :: is_known
    integer(int64) :: right
    integer :: a, b
    logical :: both
    a = node(n)%child
    b = node(a)%next
    call find_value(a, value, is_known)
    if (.not. is_known) return
    call find_value(b, right, both)
    is_known = both
    if (.not. both) return
    if (is_unsigned(node(a)%type)) then
      call calculate_bits(n, value, right, is_known)
    else
      call calculate(n, value, right, is_known)
    end if
  end subroutine find_result

  recursive subroutine find_element_value(n, value, is_known)    ! constant(i)
    integer, intent(in) :: n
    integer(int64), intent(inout) :: value
    logical, intent(out) :: is_known
    integer(int64) :: index
    integer :: a, s, first
    is_known = .false.
    a = node(n)%child
    if (node(a)%kind == e_member .and. node(a)%rank == 1) then
      s = node(a)%symbol                             ! x%c(2)
      if (s == 0 .or. node(node(a)%child)%rank /= 0) return
      if (symbol(s)%shape /= a_explicit) return
      call find_value(node(a)%next, index, is_known)
      first = 0
      if (is_known) call find_any_start(a, first)
      is_known = .false.
      if (first == 0) return
      a = first
      if (node(a)%kind == e_member) return
      if (node(a)%rank == 0) call find_value(a, value, is_known)
      if (node(a)%rank == 1) call find_element(a, index - symbol(s)%lower, value, is_known)
      return
    end if
    if (.not. is_constant(a) .or. node(a)%rank /= 1) return
    s = node(a)%symbol
    call find_value(node(a)%next, index, is_known)
    if (.not. is_known) return
    call find_element(a, index - symbol(s)%lower, value, is_known)
  end subroutine find_element_value

  recursive subroutine find_element(a, behind, value, is_known)  ! of a constant array expression
    integer, intent(in) :: a
    integer(int64), intent(in) :: behind
    integer(int64), intent(out) :: value
    logical, intent(out) :: is_known
    integer(int64) :: rest
    integer :: around
    around = wanted
    wanted = want_integer
    rest = behind
    value = 0
    is_known = .false.
    call find_in_array(a, rest, value, is_known)
    wanted = around
  end subroutine find_element

  ! The element n is the next one of an array
  recursive subroutine visit(n, behind, value, is_known)
    integer, intent(in) :: n
    integer(int64), intent(inout) :: behind, value
    logical, intent(inout) :: is_known
    logical :: is_there
    if (wanted == want_all) then
      call find_leaf(n, value, is_there)
      if (is_there) call add_to_fold(node(n)%type, value)
      if (.not. is_there) fold_failed = .true.
      if (fold_failed) behind = -1
      return
    end if
    if (behind == 0) call find_leaf(n, value, is_known)
    behind = behind - 1
  end subroutine visit

  recursive subroutine find_leaf(n, value, is_known)
    integer, intent(in) :: n
    integer(int64), intent(inout) :: value
    logical, intent(out) :: is_known
    integer :: base
    base = types(node(n)%type)%base
    if (wanted == want_number .or. wanted == want_all .and. base /= b_integer .and. base /= b_logical) then
      call find_number(n, found_x, found_y, is_known)
    else
      call find_value(n, value, is_known)
    end if
  end subroutine find_leaf

  function is_list(a) result(answer)                 ! its elements can be visited one after the other
    integer, intent(in) :: a
    logical :: answer
    integer :: start
    answer = node(a)%kind == e_constructor
    if (.not. is_constant(a)) return
    start = symbol(node(a)%symbol)%start
    if (start == 0) return
    if (node(start)%kind /= e_constructor) return
    answer = types(symbol(node(a)%symbol)%type)%base == types(node(start)%type)%base .and. &
             types(symbol(node(a)%symbol)%type)%kind == types(node(start)%type)%kind
  end function is_list

  ! sum, maxval and so on of a whole constant array: as an integer or as x + iy
  recursive subroutine fold(number, a, value, x, y, is_known)
    integer, intent(in) :: number, a
    integer(int64), intent(out) :: value
    type(exact_number), intent(inout) :: x, y
    logical, intent(out) :: is_known
    type(exact_number) :: kept_total_x, kept_total_y
    integer(int64) :: kept_value, rest
    integer :: kept_wanted, kept_rule, kept_count
    logical :: kept_failed
    kept_wanted = wanted
    kept_rule = fold_rule
    kept_count = fold_count
    kept_failed = fold_failed
    kept_value = fold_value
    kept_total_x = total_x
    kept_total_y = total_y
    wanted = want_all
    fold_rule = number
    fold_count = 0
    fold_failed = .false.
    fold_value = 0
    if (number == i_product .or. number == i_all) fold_value = 1
    call set_integer(total_x, fold_value)
    call set_special(total_y, c_zero, .false.)
    rest = 0
    is_known = .false.
    value = 0
    call find_in_array(a, rest, value, is_known)
    is_known = .not. fold_failed .and. rest == 0
    if (fold_count == 0 .and. (number == i_maxval .or. number == i_minval)) is_known = .false.
    value = fold_value
    x = total_x
    y = total_y
    wanted = kept_wanted
    fold_rule = kept_rule
    fold_count = kept_count
    fold_failed = kept_failed
    fold_value = kept_value
    total_x = kept_total_x
    total_y = kept_total_y
  end subroutine fold

  subroutine add_to_fold(type, element)
    integer, intent(in) :: type
    integer(int64), intent(in) :: element
    type(exact_number) :: x, y
    logical :: is_known
    integer :: order
    fold_count = fold_count + 1
    if (fold_count > fold_limit) fold_failed = .true.
    if (types(type)%base /= b_integer .and. types(type)%base /= b_logical) then
      is_known = .true.
      x = found_x
      y = found_y
      select case (fold_rule)
      case (i_sum)
        call add(total_x, found_x, x)
        call add(total_y, found_y, y)
      case (i_product)
        call multiply_complex(total_x, total_y, found_x, found_y, x, y)
      case (i_maxval, i_minval)
        order = compare(found_x, total_x)
        if (fold_count > 1 .and. (fold_rule == i_maxval .and. order < 0 .or. fold_rule == i_minval .and. order > 0)) x = total_x
      end select
      call settle(type, x, y, is_known)
      if (.not. is_known) fold_failed = .true.
      if (.not. is_known .and. found_x%class /= c_nan .and. found_y%class /= c_nan) is_too_large = .true.
      total_x = x
      total_y = y
      return
    end if
    select case (fold_rule)
    case (i_maxval)
      if (fold_count == 1 .or. element > fold_value) fold_value = element
    case (i_minval)
      if (fold_count == 1 .or. element < fold_value) fold_value = element
    case (i_sum)
      if (.not. fits_sum(fold_value, element)) fold_failed = .true.
      if (.not. fits_sum(fold_value, element)) is_too_large = .true.
      if (.not. fold_failed) fold_value = fold_value + element
    case (i_product)
      if (.not. fits_product(fold_value, element)) fold_failed = .true.
      if (.not. fits_product(fold_value, element)) is_too_large = .true.
      if (.not. fold_failed) fold_value = fold_value*element
    case (i_count)
      fold_value = fold_value + element
    case (i_any)
      fold_value = max(fold_value, element)
    case (i_all)
      fold_value = min(fold_value, element)
    end select
    if (types(type)%kind < 4) fold_failed = .true.   ! can be too large for the kind
    if (types(type)%kind == 4 .and. abs(fold_value) > 2147483647_int64) then
      fold_failed = .true.
      is_too_large = .true.
    end if
  end subroutine add_to_fold

  ! The element behind so many others of a constant array, whose number of elements is subtracted if it has fewer
  recursive subroutine find_in_array(a, behind, value, is_known)
    integer, intent(in) :: a
    integer(int64), intent(inout) :: behind, value
    logical, intent(inout) :: is_known
    integer(int64) :: i
    integer :: element, s
    logical :: is_there
    if (wanted == want_all .and. .not. is_list(a)) then          ! element by element
      do i = 0, fold_limit
        wanted = want_number
        if (types(node(a)%type)%base == b_integer .or. types(node(a)%type)%base == b_logical) wanted = want_integer
        behind = i
        value = 0
        is_there = .false.
        call find_in_array(a, behind, value, is_there)
        wanted = want_all
        if (.not. is_there) exit
        call add_to_fold(node(a)%type, value)
        if (fold_failed) return
      end do
      if (behind /= 0) fold_failed = .true.
      return
    end if
    element = 0
    if (is_constant(a)) then
      s = node(a)%symbol
      if (symbol(s)%token == 0) then                 ! integer_kinds: two digits for each element
        if (behind < symbol(s)%elements .and. wanted == want_integer) then
          value = symbol(s)%value
          do i = 1, behind
            value = value/100
          end do
          value = mod(value, 100_int64)
          is_known = .true.
        end if
        behind = behind - symbol(s)%elements
        return
      end if
      element = symbol(s)%start
      if (element == 0) return
      if (node(element)%rank == 0 .and. symbol(s)%elements >= 0) then      ! one value for all
        if (behind < symbol(s)%elements) call find_leaf(element, value, is_known)
        if (is_known .and. wanted == want_number) call settle(symbol(s)%type, found_x, found_y, is_known)
        behind = behind - symbol(s)%elements
        return
      end if
      call find_in_array(element, behind, value, is_known)
      if (is_known .and. wanted == want_number) call settle(symbol(s)%type, found_x, found_y, is_known)
      return
    end if
    if (node(a)%kind == e_parentheses) then
      call find_in_array(node(a)%child, behind, value, is_known)
      return
    end if
    if (node(a)%kind == e_intrinsic) then
      if (intrinsic(node(a)%symbol)%rule == i_reshape) then
        call find_reshaped(a, behind, value, is_known)
        return
      end if
      element = node(node(a)%child)%next
      if (intrinsic(node(a)%symbol)%rule == i_shape) then
        if (node(element)%kind == e_name .and. node(element)%rank > 0) then
          if (behind < node(element)%rank) call find_extent(element, behind + 1, value, is_known)
          behind = behind - node(element)%rank
          return
        end if
      end if
    end if
    if (is_calculated_by_element(a)) then
      call calculate_element(a, behind, value, is_known)
      if (types(node(a)%type)%base /= b_complex .and. wanted == want_number) call set_special(found_y, c_zero, .false.)  ! int(z)
      return
    end if
    if (node(a)%kind /= e_constructor) then
      behind = -1                                    ! not found
      return
    end if
    element = node(a)%child
    do while (element > 0 .and. .not. is_known .and. behind >= 0)
      if (node(element)%kind == e_implied_do) then
        call find_in_loop(element, behind, value, is_known)
      else if (node(element)%rank > 0) then
        call find_in_array(element, behind, value, is_known)
      else if (node(element)%kind /= e_typed) then
        call visit((element), behind, value, is_known)
      end if
      element = node(element)%next
    end do
    if (is_known .and. wanted == want_number) call settle(node(a)%type, found_x, found_y, is_known)
  end subroutine find_in_array

  recursive subroutine find_reshaped(a, behind, value, is_known)          ! as find_in_array, reshape(source, shape, pad, order)
    integer, intent(in) :: a
    integer(int64), intent(inout) :: behind, value
    logical, intent(inout) :: is_known
    integer(int64) :: extent(15), stride(15), dim(15), total, rest, place, before
    integer :: slot(4), child, i, k
    logical :: is_there
    do i = 1, 4
      slot(i) = 0
    end do
    i = 0
    child = node(node(a)%child)%next
    do while (child > 0)
      i = i + 1
      k = i
      if (node(child)%kind == e_named) then
        do k = 1, 3
          if (argument(intrinsic(node(a)%symbol)%first + k - 1)%name == token(node(child)%token)%value) exit
        end do
        slot(k) = node(child)%child
      else if (k <= 4) then
        slot(k) = child
      end if
      child = node(child)%next
    end do
    place = behind
    behind = -1                                      ! not found
    total = 1
    do i = 1, node(a)%rank
      call find_element(slot(2), i - 1_int64, extent(i), is_there)
      if (.not. is_there) return
      total = total*max(extent(i), 0_int64)
      dim(i) = i
      if (slot(4) > 0) call find_element(slot(4), i - 1_int64, dim(i), is_there)
      if (.not. is_there .or. dim(i) < 1 .or. dim(i) > node(a)%rank) return
    end do
    if (place >= total) then
      behind = place - total
      return
    end if
    rest = 1
    do i = 1, node(a)%rank
      stride(dim(i)) = rest
      rest = rest*extent(dim(i))
    end do
    rest = 0
    do i = 1, node(a)%rank
      rest = rest + mod(place, extent(i))*stride(i)
      place = place/extent(i)
    end do
    call find_in_array(slot(1), rest, value, is_known)
    do while (.not. is_known .and. rest >= 0 .and. slot(3) > 0)
      before = rest
      call find_in_array(slot(3), rest, value, is_known)
      if (rest == before) return
    end do
  end subroutine find_reshaped

  function is_calculated_by_element(n) result(answer)            ! a + b, mod(a, b) and the like, for arrays
    integer, intent(in) :: n
    logical :: answer
    answer = node(n)%kind == e_unary .or. node(n)%kind == e_binary
    if (node(n)%kind == e_intrinsic) answer = intrinsic(node(n)%symbol)%class == c_elemental
  end function is_calculated_by_element

  recursive subroutine calculate_element(n, behind, value, is_known)      ! as find_in_array
    integer, intent(in) :: n
    integer(int64), intent(inout) :: behind, value
    logical, intent(inout) :: is_known
    integer(int64) :: around
    integer :: a
    logical :: is_there
    around = elements_before
    elements_before = behind
    call find_leaf(n, value, is_known)
    elements_before = around
    if (is_known) return
    a = node(n)%child                                ! an operand that is an array has as many elements
    if (node(n)%kind == e_intrinsic) a = node(a)%next
    do while (a > 0)
      if (node(a)%rank > 0 .and. node(a)%kind /= e_named) exit
      a = node(a)%next
    end do
    is_there = .false.
    if (a > 0) call find_in_array(a, behind, value, is_there)
    if (a == 0 .or. is_there) behind = -1
  end subroutine calculate_element

  ! sum, maxval and so on of a whole constant array
  recursive subroutine reduce(number, a, value, is_known)
    integer, intent(in) :: number, a
    integer(int64), intent(inout) :: value
    logical, intent(out) :: is_known
    type(exact_number) :: x, y
    is_known = .false.
    if (types(node(a)%type)%base /= b_integer .and. types(node(a)%type)%base /= b_logical .or. is_unsigned(node(a)%type)) return
    if (number /= i_maxval .and. number /= i_minval .and. number /= i_sum .and. number /= i_product .and. number /= i_count .and. &
        number /= i_any .and. number /= i_all) return
    call fold(number, a, value, x, y, is_known)
  end subroutine reduce

  function is_control(n) result(answer)              ! the name in front of =
    integer, intent(in) :: n
    logical :: answer
    integer :: t
    t = node(n)%token + 1
    answer = node(n)%kind == e_name .and. token(t)%kind == k_symbol .and. token(t)%value == symbol_code('=', ' ')
  end function is_control

  recursive subroutine find_range(n, control, first, last, step, is_known)       ! of a loop: values, name = first, last, step
    integer, intent(in) :: n
    integer, intent(out) :: control
    integer(int64), intent(out) :: first, last, step
    logical, intent(out) :: is_known
    integer :: a, kind
    control = node(n)%child
    do while (.not. is_control(control))
      control = node(control)%next
    end do
    first = 0
    last = 0
    step = 1
    a = node(control)%next
    call find_value(a, first, is_known)
    if (.not. is_known) return
    a = node(a)%next
    call find_value(a, last, is_known)
    if (.not. is_known) return
    if (node(a)%next > 0) call find_value(node(a)%next, step, is_known)
    kind = 8
    if (node(control)%symbol > 0) kind = types(max(symbol(node(control)%symbol)%type, 1))%kind
    if (kind > 0 .and. kind < 8) then                ! they become values of the type of the index
      call cut_to_bytes(kind, first)
      call cut_to_bytes(kind, last)
      call cut_to_bytes(kind, step)
    end if
    if (step == 0) is_known = .false.
  end subroutine find_range

  recursive subroutine find_in_loop(n, behind, value, is_known)  ! as find_in_array, for (i*i, i = 1, 3)
    integer, intent(in) :: n
    integer(int64), intent(inout) :: behind, value
    logical, intent(inout) :: is_known
    integer :: control, index, kind, a
    integer(int64) :: i, first, last, step
    logical :: has_range
    call find_range(n, control, first, last, step, has_range)
    index = node(control)%symbol
    if (.not. has_range .or. index == 0) then
      behind = -1
      return
    end if
    kind = symbol(index)%kind
    symbol(index)%kind = s_constant
    symbol(index)%is_known = .true.
    i = first
    do while ((step > 0 .and. i <= last .or. step < 0 .and. i >= last) .and. .not. is_known .and. behind >= 0)
      symbol(index)%value = i
      a = node(n)%child
      do while (a /= control .and. .not. is_known .and. behind >= 0)
        if (node(a)%kind == e_implied_do) then
          call find_in_loop(a, behind, value, is_known)
        else if (node(a)%rank > 0) then
          call find_in_array(a, behind, value, is_known)
        else if (node(a)%kind /= e_typed) then
          call visit((a), behind, value, is_known)
        end if
        a = node(a)%next
      end do
      i = i + step
    end do
    symbol(index)%kind = kind
    symbol(index)%is_known = .false.
  end subroutine find_in_loop

  !> is_contiguous(a) for the name of an array whose elements always follow each other
  subroutine find_contiguity(n, value, is_known)
    integer, intent(in) :: n
    integer(int64), intent(inout) :: value
    logical, intent(inout) :: is_known
    character(len=12) :: name
    character(len=13), parameter :: contiguous = 'is_contiguous'
    integer :: a, i, first
    if (types(node(n)%type)%base /= b_logical) return
    call find_function_name(n, name)                 ! only 12 letters fit
    if (name /= ' ') return
    a = node(node(n)%child)%next
    if (a == 0) return
    if (node(a)%kind /= e_name) return
    first = spelling%first(token(node(node(n)%child)%token)%value)
    do i = 1, 13
      if (spelling%text%c(first + i - 1) /= contiguous(i:i)) return
    end do
    a = node(a)%symbol
    if (symbol(a)%kind /= s_variable) return
    if (symbol(a)%shape /= a_explicit .and. symbol(a)%shape /= a_assumed_size) return
    is_known = .true.
    value = 1
  end subroutine find_contiguity

  recursive subroutine find_intrinsic_value(number, a, value, is_known)    ! of the argument a and those behind it
    integer, intent(in) :: number, a
    integer(int64), intent(inout) :: value
    logical, intent(out) :: is_known
    integer(int64) :: b, c
    integer :: next
    logical :: has_b, has_c
    is_known = .false.
    if (number == i_selected_real) then
      call find_real_kind(a, value, is_known)
      return
    end if
    if (a == 0) return
    if (node(a)%kind == e_named) return
    if (intrinsic(number)%class == c_reduction) then
      if (node(a)%rank > 0 .and. node(a)%next == 0) call reduce(number, a, value, is_known)
      return
    end if
    call find_property(number, a, value, is_known)
    if (is_known) return
    if (intrinsic(number)%class == c_inquiry .and. number /= i_selected_int .and. &
        number /= i_selected_unsigned .and. number /= i_selected_logical) return
    call find_value(a, value, is_known)
    b = 0
    c = 0
    has_b = .false.
    has_c = .false.
    next = node(a)%next
    if (next > 0) then
      if (node(next)%kind /= e_named) call find_value(next, b, has_b)
      if (node(next)%kind == e_named) call find_value(node(next)%child, b, has_b)
      next = node(next)%next
      if (next > 0) then
        if (node(next)%kind /= e_named) call find_value(next, c, has_c)
      end if
    end if
    if (.not. is_known) return
    select case (number)
    case (i_int)
    case (i_is_end, i_is_eor)
      b = -1
      if (number == i_is_eor) b = -2
      value = 1 - min(abs(value - b), 1_int64)
    case (i_logical)
      if (value /= 0) value = 1
    case (i_abs)
      if (.not. is_unsigned(node(a)%type)) value = abs(value)
    case (i_transfer)                                ! of one integer or logical value to another type
      call transfer_bits(a, value, is_known)
    case (i_not)
      value = ieor(value, -1_int64)
    case (i_popcnt, i_leadz, i_trailz)
      is_known = types(node(a)%type)%kind <= 8
      if (is_known) call count_bits(number, types(node(a)%type)%kind, value)
    case (i_selected_int)
      call select_integer(value)
    case (i_selected_logical)
      call select_logical(value)
    case (i_selected_unsigned)
      if (value == 19) value = 18                    ! 2**64 > 10**19
      call select_integer(value)
    case (i_merge)
      is_known = has_b .and. has_c
      if (c == 0) value = b
    case (i_min, i_max)
      call find_extreme(number, node(a)%next, value, is_known)
    case default
      is_known = has_b
      if (has_b .and. is_unsigned(node(a)%type)) then
        call combine_bits(number, types(node(a)%type)%kind, value, b, is_known)
      else if (has_b) then
        call combine(number, types(node(a)%type)%kind, value, b, is_known)
      end if
    end select
  end subroutine find_intrinsic_value

  subroutine transfer_bits(a, value, is_known)
    integer, intent(in) :: a
    integer(int64), intent(inout) :: value
    logical, intent(out) :: is_known
    integer :: mold, from, to
    is_known = .false.
    mold = node(a)%next
    if (mold == 0 .or. node(a)%rank > 0) return
    if (node(mold)%next > 0 .or. node(mold)%rank > 0) return
    from = types(node(a)%type)%kind
    to = types(node(mold)%type)%kind
    if (types(node(mold)%type)%base > b_logical .or. types(node(mold)%type)%base == b_real .or. &
        types(node(a)%type)%base == b_typeless) return
    if (from > 8 .or. to > 8) return
    is_known = .true.
    if (to > from) then                              ! nobody has to say what the other bytes are. Here they are 0
      value = iand(value, ishft(1_int64, 8*from) - 1)
      return
    end if
    if (is_unsigned(node(mold)%type)) then
      call wrap(node(mold)%type, value)
    else if (to < 8) then
      call cut_to_bytes(to, value)
    end if
  end subroutine transfer_bits

  recursive subroutine find_real_kind(first, value, is_known)    ! selected_real_kind (p, r, radix)
    integer, intent(in) :: first
    integer(int64), intent(inout) :: value
    logical, intent(out) :: is_known
    integer(int64) :: digits, range, given
    integer :: a, place, name, n_range, n_radix
    logical :: is_binary
    call enter_text(spelling, 'r', n_range)
    call enter_text(spelling, 'radix', n_radix)
    digits = 0
    range = 0
    place = 0
    is_binary = .true.
    is_known = .true.
    a = first
    do while (a > 0 .and. is_known)
      place = place + 1
      if (node(a)%kind == e_named) then
        name = token(node(a)%token)%value
        place = 1
        if (name == n_range) place = 2
        if (name == n_radix) place = 3
        call find_value(node(a)%child, given, is_known)
      else
        call find_value(a, given, is_known)
      end if
      if (place == 1) digits = given
      if (place == 2) range = given
      if (place == 3) is_binary = given == 2
      a = node(a)%next
    end do
    value = digits
    call select_real(value, range)
    if (value == 10 .and. lacks_real_10) value = 16
    if (.not. is_binary) value = -5
  end subroutine find_real_kind

  function property_of_kind(number, base, kind) result(value)
    integer, intent(in) :: number, base, kind
    integer(int64) :: value
    integer :: column
    integer, parameter :: ranges(5) = [4, 37, 307, 4931, 4931], precisions(5) = [3, 6, 15, 18, 33]
    integer, parameter :: exponents(5) = [16, 128, 1024, 16384, 16384]
    integer, parameter :: digits(5) = [11, 24, 53, 64, 113], integer_ranges(5) = [2, 4, 9, 18, 38]
    if (base == b_integer) then
      value = 2
      if (number == i_radix) return
      column = 1
      if (kind == 2) column = 2
      if (kind == 4) column = 3
      if (kind == 8) column = 4
      if (kind == 16) column = 5
      value = 8*kind - 1
      if (number == i_range) value = integer_ranges(column)
      return
    end if
    value = 2
    if (number == i_radix) return
    column = 1
    if (kind == 4) column = 2
    if (kind == 8) column = 3
    if (kind == 10) column = 4
    if (kind == 16) column = 5
    value = digits(column)
    if (number == i_range) value = ranges(column)
    if (number == i_precision) value = precisions(column)
    if (number == i_maxexponent) value = exponents(column)
    if (number == i_minexponent) value = 3 - exponents(column)
  end function property_of_kind

  recursive subroutine count_listed(a, count, is_known)          ! the elements of [ ... ]
    integer, intent(in) :: a
    integer(int64), intent(out) :: count
    logical, intent(out) :: is_known
    integer(int64), parameter :: far = 1000000000000_int64
    integer(int64) :: behind, value
    integer :: kept
    kept = wanted
    wanted = want_integer
    behind = far
    value = 0
    is_known = .false.
    call find_in_array(a, behind, value, is_known)
    wanted = kept
    count = far - behind
    is_known = behind >= 0 .and. .not. is_known
  end subroutine count_listed

  recursive subroutine find_property(number, a, value, is_known)           ! of the argument, not of its value
    integer, intent(in) :: number, a
    integer(int64), intent(inout) :: value
    logical, intent(inout) :: is_known
    integer(int64) :: alignment
    integer :: at, byte, base, kind, text
    integer(int64) :: dim, lower, upper
    base = types(node(a)%type)%base
    kind = types(node(a)%type)%kind
    text = a
    do while (node(text)%kind == e_name .and. (number == i_ichar .or. number == i_iachar .or. number == i_selected_char))
      if (symbol(node(text)%symbol)%kind /= s_constant .or. symbol(node(text)%symbol)%start == 0) return
      text = symbol(node(text)%symbol)%start
    end do
    select case (number)
    case (i_ichar, i_iachar)
      is_known = node(text)%kind == e_literal
      if (.not. is_known) return
      at = 0
      call next_character(node(text)%token, kind, at, byte)
      value = byte
    case (i_len)
      value = types(node(a)%type)%length
      is_known = value >= 0
    case (i_len_trim)
      value = filled_length(a)
      is_known = value >= 0
    case (i_size)
      text = dimension_behind(a)
      if (text > 0) then
        call find_value(text, dim, is_known)
        if (.not. is_known) return
        is_known = .false.
        call find_extent(a, dim, value, is_known)
        return
      end if
      if (node(a)%kind == e_constructor) call count_listed(a, value, is_known)
      if (node(a)%kind /= e_name .and. node(a)%kind /= e_member) return
      if (node(a)%kind == e_member) then
        if (node(node(a)%child)%rank /= 0) return    ! a component of an array of objects
      end if
      value = symbol(node(a)%symbol)%elements
      is_known = value >= 0 .and. (symbol(node(a)%symbol)%shape == a_explicit .or. symbol(node(a)%symbol)%shape == a_implied)
    case (i_lbound, i_ubound)
      if (node(a)%next == 0 .or. node(a)%kind /= e_name) return
      if (node(a)%rank == 1 .and. symbol(node(a)%symbol)%elements > 0 .and. symbol(node(a)%symbol)%shape == a_explicit) then
        value = symbol(node(a)%symbol)%lower
        is_known = .true.
        if (number == i_ubound) value = value + symbol(node(a)%symbol)%elements - 1
        return
      end if
      text = dimension_behind(a)
      if (text == 0) return
      call find_value(text, dim, is_known)
      if (.not. is_known) return
      call find_bounds(a, dim, lower, upper, is_known)
      if (.not. is_known .and. number == i_lbound) call find_last_lower_bound(a, dim, lower, upper, is_known)
      if (.not. is_known) return
      value = lower
      if (number == i_ubound) value = upper
      if (upper < lower) value = i_ubound - number                      ! 1 and 0 for no elements
    case (i_kind)
      value = kind
      is_known = kind > 0
    case (i_rank)
      value = node(a)%rank
      is_known = value >= 0
    case (i_bit_size)
      value = 8*kind
      is_known = kind > 0
    case (i_storage, i_c_sizeof)
      is_known = kind > 0 .and. base <= b_logical
      value = kind
      if (kind == 10) value = 16                     ! as in memory
      if (base == b_complex) value = 2*value
      if (base == b_derived .or. base == b_character) then
        call find_storage((node(a)%type), value, alignment, is_known)
      end if
      if (number == i_storage) value = 8*value
      if (is_known .and. number == i_c_sizeof .and. node(a)%rank /= 0) then
        is_known = .false.
        upper = 0
        call find_property(i_size, a, upper, is_known)
        value = value*upper
      end if
    case (i_huge)
      is_known = base == b_integer .and. kind > 0 .and. kind <= 8
      if (.not. is_known) return
      value = 9223372036854775807_int64
      if (kind < 8) value = ishft(1_int64, 8*kind - 1) - 1
      if (is_unsigned(node(a)%type)) value = -1
    case (i_range, i_precision, i_digits, i_minexponent, i_maxexponent, i_radix)
      is_known = kind > 0
      value = property_of_kind(number, base, kind)
      if (is_unsigned(node(a)%type)) then
        if (number == i_digits) value = 8*kind
        if (number == i_range .and. kind == 8) value = 19
      end if
    case (i_selected_char)
      is_known = node(text)%kind == e_literal
      if (.not. is_known) return
      value = -1
      if (is_word(node(text)%token, 'ascii') .or. is_word(node(text)%token, 'default')) value = 1
      if (is_word(node(text)%token, 'iso_10646')) value = 4
    end select
  end subroutine find_property

  function dimension_behind(a) result(n)             ! dim of size(a, dim, kind) and the like, 0 if it is not there
    integer, intent(in) :: a
    integer :: n
    n = node(a)%next
    if (n == 0) return
    if (node(n)%kind /= e_named) return
    if (is_kind_name(node(n)%token)) n = node(n)%next
    if (n == 0) return
    n = node(n)%child
  end function dimension_behind

  !> The bytes of a value and its alignment, unless a part is somewhere else or the size is not constant
  recursive subroutine find_storage(type, bytes, alignment, is_known)
    integer, intent(in) :: type
    integer(int64), intent(out) :: bytes, alignment
    logical, intent(out) :: is_known
    integer(int64) :: part, step
    integer :: e, s, base, kind
    base = types(type)%base
    kind = types(type)%kind
    bytes = 0
    alignment = 1
    is_known = .false.
    if (types(type)%is_class) return
    if (base == b_character) then
      is_known = types(type)%length >= 0
      alignment = kind
      bytes = max(types(type)%length, 0)*alignment
      return
    end if
    if (base <= b_logical .and. kind > 0) then
      is_known = .true.
      bytes = kind
      if (kind == 10) bytes = 16                     ! as in memory
      alignment = bytes
      if (base == b_complex) then
        if (kind <= 8) alignment = kind
        bytes = 2*bytes
      end if
      return
    end if
    if (base /= b_derived .or. reads_structures) return              ! a union has the size of its largest map
    s = types(type)%symbol
    if (symbol(s)%inner == 0 .or. symbol(s)%token == 0 .or. symbol(s)%is_fixed .or. symbol(s)%is_incomplete) return
    e = scope(symbol(s)%inner)%first
    do while (e > 0)
      s = entry(e)%symbol
      e = entry(e)%next
      if (symbol(s)%kind == s_parameter .or. symbol(s)%is_fixed) return
      if (symbol(s)%kind /= s_component) cycle
      if (symbol(s)%is_allocatable .or. symbol(s)%is_pointer .or. symbol(s)%is_procedure .or. symbol(s)%elements < 0) return
      if (symbol(s)%rank /= 0 .and. symbol(s)%shape /= a_explicit) return
      if (symbol(s)%type <= 0) return
      call find_storage((symbol(s)%type), part, step, is_known)
      if (.not. is_known) return
      is_known = .false.
      alignment = max(alignment, step)
      bytes = step*((bytes + step - 1)/step) + symbol(s)%elements*part
    end do
    bytes = alignment*((bytes + alignment - 1)/alignment)
    is_known = .true.
  end subroutine find_storage

  recursive subroutine find_extent(a, k, value, is_known)        ! of dimension k of an array with constant bounds
    integer, intent(in) :: a
    integer(int64), intent(in) :: k
    integer(int64), intent(inout) :: value
    logical, intent(inout) :: is_known
    integer(int64) :: lower, upper
    call find_bounds(a, k, lower, upper, is_known)
    if (is_known) value = max(upper - lower + 1, 0_int64)
  end subroutine find_extent

  recursive subroutine find_bounds(a, k, lower, upper, is_known)
    integer, intent(in) :: a
    integer(int64), intent(in) :: k
    integer(int64), intent(out) :: lower, upper
    logical, intent(out) :: is_known
    integer :: n, i
    is_known = .false.
    lower = 1
    upper = 0
    if (node(a)%kind /= e_name) return
    i = node(a)%symbol
    if (symbol(i)%bounds == 0) return
    if (symbol(i)%shape /= a_explicit .and. .not. (symbol(i)%shape == a_assumed_size .and. k < symbol(i)%rank)) return
    n = node(symbol(node(a)%symbol)%bounds)%child
    i = 0
    do while (n > 0)
      if (node(n)%kind /= 0) i = i + 1
      if (i == k .and. node(n)%kind /= 0) exit
      n = node(n)%next
    end do
    if (n == 0) return
    n = node(n)%child
    if (n == 0) return
    is_known = .true.
    if (node(n)%next > 0) then
      call find_value(node(n)%child, lower, is_known)
      n = node(n)%next
    end if
    if (.not. is_known) return
    call find_value(node(n)%child, upper, is_known)
  end subroutine find_bounds

  recursive subroutine find_last_lower_bound(a, k, lower, upper, is_known)         ! a(8:*): the array goes on behind it
    integer, intent(in) :: a
    integer(int64), intent(in) :: k
    integer(int64), intent(inout) :: lower, upper
    logical, intent(inout) :: is_known
    integer :: n, s
    s = node(a)%symbol
    if (symbol(s)%shape /= a_assumed_size .or. k /= symbol(s)%rank) return
    lower = 1
    upper = 1
    is_known = symbol(s)%bounds == 0
    if (is_known) return
    n = symbol(s)%bounds
    if (node(n)%kind /= r_assumed_implied_spec) then
      n = node(n)%child
      if (n == 0) return
      do while (node(n)%next > 0)
        n = node(n)%next
      end do
    end if
    n = node(n)%child
    is_known = .true.
    if (n > 0) then
      if (node(n)%kind == r_lower_bound) call find_value(node(n)%child, lower, is_known)
    end if
    upper = lower
  end subroutine find_last_lower_bound

  recursive function filled_length(n) result(length) ! of a constant text without the blanks at its end, -1: not known
    integer, intent(in) :: n
    integer :: length, at, code, count, right
    length = -1
    if (node(n)%rank /= 0) return
    if (node(n)%kind == e_parentheses) then
      length = filled_length(node(n)%child)
    else if (node(n)%kind == e_name) then
      if (symbol(node(n)%symbol)%kind /= s_constant) return
      if (symbol(node(n)%symbol)%start > 0) length = filled_length(symbol(node(n)%symbol)%start)
      length = min(length, types(node(n)%type)%length)
    else if (node(n)%kind == e_literal) then
      length = 0
      count = 0
      at = 0
      do
        call next_character(node(n)%token, types(node(n)%type)%kind, at, code)
        if (at == 0) exit
        count = count + 1
        if (code /= 32) length = count
      end do
    else if (node(n)%kind == e_binary) then
      right = filled_length(node(node(n)%child)%next)
      if (right > 0 .and. types(node(node(n)%child)%type)%length >= 0) length = types(node(node(n)%child)%type)%length + right
      if (right == 0) length = filled_length(node(n)%child)
    else if (node(n)%kind == e_intrinsic) then
      if (intrinsic(node(n)%symbol)%rule == i_trim) length = filled_length(node(node(n)%child)%next)
      if (intrinsic(node(n)%symbol)%rule == i_merge) then
        call find_chosen(n, right)
        if (right > 0) length = filled_length(right)
      end if
    else if (node(n)%kind == e_substring .and. types(node(n)%type)%length >= 0) then
      count = types(node(n)%type)%length
      right = 0
      if (count > 0) call find_lower(n, right)
      if (count > 0 .and. right == 0) return
      code = 32
      do while (count > 0 .and. code == 32)
        call find_character(node(n)%child, right + count - 1, code)
        if (code == 32) count = count - 1
      end do
      if (code >= 0) length = count
    end if
  end function filled_length

  recursive subroutine find_lower(n, lower)          ! the first character of a substring, 0: not known
    integer, intent(in) :: n
    integer, intent(out) :: lower
    integer :: first
    integer(int64) :: value
    logical :: is_known
    lower = 0
    first = node(node(node(n)%child)%next)%child
    if (first == 0) return
    if (node(first)%kind == e_empty) lower = 1
    if (lower == 1) return
    call find_value(first, value, is_known)
    if (is_known .and. value >= 1 .and. value <= 100000) lower = int(value)
  end subroutine find_lower

  recursive subroutine find_chosen(n, chosen)        ! the one of the first two arguments that merge gives, 0: not known
    integer, intent(in) :: n
    integer, intent(out) :: chosen
    integer :: first, second, mask
    integer(int64) :: value
    logical :: is_known
    chosen = 0
    first = node(node(n)%child)%next
    second = node(first)%next
    mask = node(second)%next
    if (node(first)%kind == e_named .or. node(second)%kind == e_named .or. node(mask)%kind == e_named) return
    call find_value(mask, value, is_known)
    if (.not. is_known) return
    chosen = second
    if (value /= 0) chosen = first
  end subroutine find_chosen

  recursive subroutine find_character(n, place, code)            ! of a constant text, -1: not known
    integer, intent(in) :: n, place
    integer, intent(out) :: code
    integer :: at, i, left, next
    integer(int64) :: value
    logical :: is_known
    code = -1
    if (node(n)%rank /= 0) return
    if (node(n)%kind == e_parentheses) then
      call find_character(node(n)%child, place, code)
    else if (node(n)%kind == e_name) then
      if (symbol(node(n)%symbol)%kind /= s_constant .or. symbol(node(n)%symbol)%start == 0) return
      call find_character(symbol(node(n)%symbol)%start, place, code)
    else if (node(n)%kind == e_literal) then
      at = 0
      do i = 1, place
        call next_character(node(n)%token, types(node(n)%type)%kind, at, next)
        if (at == 0) next = 32                       ! a longer constant has spaces behind the text
        if (at == 0) exit
      end do
      code = next
    else if (node(n)%kind == e_binary) then
      left = types(node(node(n)%child)%type)%length
      if (left < 0) return
      if (place <= left) call find_character(node(n)%child, place, code)
      if (place > left) call find_character(node(node(n)%child)%next, place - left, code)
    else if (node(n)%kind == e_substring) then
      call find_lower(n, left)
      if (left > 0) call find_character(node(n)%child, left + place - 1, code)
    else if (node(n)%kind == e_intrinsic) then
      if (intrinsic(node(n)%symbol)%rule == i_trim) call find_character(node(node(n)%child)%next, place, code)
      if (intrinsic(node(n)%symbol)%rule == i_merge) then
        call find_chosen(n, left)
        if (left > 0) call find_character(left, place, code)
      end if
      left = intrinsic(node(n)%symbol)%rule
      if (left == i_new_line) code = 10
      if ((left == i_achar .or. left == i_char) .and. place == 1) then
        if (node(node(node(n)%child)%next)%kind == e_named) return
        call find_value(node(node(n)%child)%next, value, is_known)
        if (is_known .and. value >= 0) code = int(value)
      end if
    end if
  end subroutine find_character

  function is_word(t, word) result(answer)           ! a text in any case, with spaces behind
    integer, intent(in) :: t
    character(len=*), intent(in) :: word
    logical :: answer
    integer :: at, byte, i, expected
    answer = .true.
    at = 0
    i = 0
    do
      call get_character(t, at, byte)
      if (at == 0) exit
      i = i + 1
      if (byte >= ichar('A') .and. byte <= ichar('Z')) byte = byte + 32
      expected = 32
      if (i <= len(word)) expected = ichar(word(i:i))
      if (byte /= expected) answer = .false.
    end do
    if (i < len(word)) answer = .false.
  end function is_word

  subroutine select_integer(value)
    integer(int64), intent(inout) :: value
    integer(int64) :: digits
    digits = value
    value = -1
    if (digits <= 38) value = 16
    if (digits <= 18) value = 8
    if (digits <= 9) value = 4
    if (digits <= 4) value = 2
    if (digits <= 2) value = 1
  end subroutine select_integer

  subroutine select_logical(value)                   ! value: bits
    integer(int64), intent(inout) :: value
    integer(int64) :: bits
    bits = value
    value = -1
    if (bits <= 128) value = 16
    if (bits <= 64) value = 8
    if (bits <= 32) value = 4
    if (bits <= 16) value = 2
    if (bits <= 8) value = 1
  end subroutine select_logical

  subroutine select_real(value, range)               ! value: decimal digits
    integer(int64), intent(inout) :: value
    integer(int64), intent(in) :: range
    integer(int64) :: digits
    digits = value
    value = -1                                       ! too many digits
    if (digits <= 33) value = -2                     ! too large a range
    if (digits > 33 .and. range > 4931) value = -3
    if (digits <= 33 .and. range <= 4931) value = 16
    if (digits <= 18 .and. range <= 4931) value = 10
    if (digits <= 15 .and. range <= 307) value = 8
    if (digits <= 6 .and. range <= 37) value = 4
  end subroutine select_real

  subroutine count_bits(number, kind, value)
    integer, intent(in) :: number, kind
    integer(int64), intent(inout) :: value
    integer :: i, bits, ones, first, last
    bits = 8*kind
    ones = 0
    first = bits
    last = -1
    do i = 0, bits - 1
      if (iand(ishft(value, -i), 1_int64) == 1) then
        ones = ones + 1
        first = min(first, i)
        last = i
      end if
    end do
    value = ones
    if (number == i_trailz) value = first
    if (number == i_leadz) value = bits - 1 - last
  end subroutine count_bits

  recursive subroutine find_extreme(number, b, value, is_known)  ! of value and the arguments from b on
    integer, intent(in) :: number, b
    integer(int64), intent(inout) :: value
    logical, intent(inout) :: is_known
    integer :: next
    integer(int64) :: other, shift
    shift = 0
    if (next_is_signed(b)) shift = ishft(1_int64, 63)          ! puts the numbers with sign in the order of the bits
    next = b
    do while (next > 0 .and. is_known)
      call find_value(next, other, is_known)
      if (number == i_min .and. is_below(ieor(other, shift), ieor(value, shift))) value = other
      if (number == i_max .and. is_below(ieor(value, shift), ieor(other, shift))) value = other
      next = node(next)%next
    end do
  end subroutine find_extreme

  function next_is_signed(b) result(answer)
    integer, intent(in) :: b
    logical :: answer
    answer = .true.
    if (b > 0) answer = .not. is_unsigned(node(b)%type)
  end function next_is_signed

  subroutine combine_bits(number, kind, value, b, is_known)    ! for integers without sign
    integer, intent(in) :: number, kind
    integer(int64), intent(inout) :: value
    integer(int64), intent(in) :: b
    logical, intent(inout) :: is_known
    integer(int64) :: quotient, rest
    if (number == i_mod .or. number == i_modulo) then
      is_known = b /= 0 .and. kind <= 8
      if (.not. is_known) return
      call divide_bits(value, b, quotient, rest)
      value = rest
      return
    end if
    if (number == i_shifta .and. kind < 8) call cut_to_bytes(kind, value)
    if (number == i_sign .or. number == i_dim) then
      is_known = .false.
      return
    end if
    call combine(number, kind, value, b, is_known)
  end subroutine combine_bits

  subroutine combine(number, kind, value, b, is_known)
    integer, intent(in) :: number, kind
    integer(int64), intent(inout) :: value
    integer(int64), intent(in) :: b
    logical, intent(inout) :: is_known
    integer :: bits
    integer(int64) :: mask, rest
    bits = 8*kind
    mask = -1
    if (kind < 8) mask = ishft(1_int64, bits) - 1
    if (kind > 8 .and. is_shift(number)) then        ! perhaps more than 64 bits
      is_known = .false.
      return
    end if
    select case (number)
    case (i_iand)
      value = iand(value, b)
    case (i_ior)
      value = ior(value, b)
    case (i_ieor)
      value = ieor(value, b)
    case (i_mod, i_modulo)
      is_known = b /= 0
      if (.not. is_known) return
      rest = 0
      if (b /= -1) rest = mod(value, b)              ! of the smallest number the processor stops
      if (number == i_modulo .and. rest /= 0 .and. ((rest < 0) .neqv. (b < 0))) rest = rest + b
      value = rest
    case (i_ishft, i_shiftl, i_shiftr)
      if (number == i_shiftr) value = ishft(iand(value, mask), -int(b))
      if (number /= i_shiftr) value = ishft(iand(value, mask), int(b))
      call cut(value, bits)
    case (i_shifta)
      if (value >= 0) value = ishft(value, -int(b))
      if (value < 0) value = -ishft(-value - 1, -int(b)) - 1
    case (i_ibset)
      value = ior(value, ishft(1_int64, int(b)))
      call cut(value, bits)
    case (i_ibclr)
      value = iand(value, -ishft(1_int64, int(b)) - 1)
    case (i_btest)
      value = iand(ishft(value, -int(b)), 1_int64)
    case (i_sign)
      value = abs(value)
      if (b < 0) value = -value
    case (i_dim)
      value = max(value - b, 0_int64)
    case default
      is_known = .false.
    end select
  end subroutine combine

  function is_shift(number) result(answer)
    integer, intent(in) :: number
    logical :: answer
    answer = number == i_ishft .or. number == i_shiftl .or. number == i_shiftr .or. number == i_ibset .or. number == i_ibclr &
             .or. number == i_btest .or. number == i_shifta
  end function is_shift

  subroutine cut(value, bits)                        ! to a number with a sign of so many bits
    integer(int64), intent(inout) :: value
    integer, intent(in) :: bits
    integer(int64) :: half
    if (bits >= 64) return
    half = ishft(1_int64, bits - 1)
    value = iand(value, 2*half - 1)
    if (value >= half) value = value - 2*half
  end subroutine cut

  subroutine calculate(n, value, right, is_known)
    integer, intent(in) :: n
    integer(int64), intent(inout) :: value
    integer(int64), intent(in) :: right
    logical, intent(inout) :: is_known
    integer(int64) :: i, base
    logical :: is_true, is_wrapped
    is_true = .false.
    if (wraps_numbers .and. types(node(n)%type)%base == b_integer .and. types(node(n)%type)%kind <= 8 .and. (right >= 0 .or. &
        node(n)%symbol /= op_power) .and. node(n)%symbol /= op_divide) then
      call calculate_bits(n, value, right, is_known)
      call cut(value, 8*types(node(n)%type)%kind)
      return
    end if
    if (is_extended .and. types(node(n)%type)%kind == 8) then    ! as at run time, too
      is_wrapped = .false.
      if (node(n)%symbol == op_add) is_wrapped = .not. fits_sum(value, right)
      if (node(n)%symbol == op_subtract) is_wrapped = .not. fits_sum(value, -right)
      if (node(n)%symbol == op_multiply) is_wrapped = .not. fits_product(value, right)
      if (is_wrapped) has_wrapped = .true.
      if (is_wrapped) call calculate_bits(n, value, right, is_known)
      if (is_wrapped) return
    end if
    select case (node(n)%symbol)
    case (op_add)
      if (.not. fits_sum(value, right)) call give_up(n, is_known)
      if (.not. is_known) return
      value = value + right
    case (op_subtract)
      if (.not. fits_sum(value, -right)) call give_up(n, is_known)
      if (.not. is_known) return
      value = value - right
    case (op_multiply)
      if (.not. fits_product(value, right)) call give_up(n, is_known)
      if (.not. is_known) return
      value = value*right
    case (op_divide)
      if (right == 0) call reject(node(n)%token, 'division by zero')
      if (right == -1 .and. value < -9223372036854775807_int64) then ! it has no positive one
        if (.not. is_extended) call give_up(n, is_known)
        has_wrapped = .true.
        return
      end if
      value = value/right
    case (op_power)
      base = value
      value = 1
      if (right < 0 .and. abs(base) /= 1) value = 0
      do i = 1, min(abs(right), 64_int64)
        if (abs(base) > 1 .and. right < 0) exit
        if (.not. fits_product(value, base)) call give_up(n, is_known)
        if (.not. is_known) return
        value = value*base
      end do
      if (base == -1 .and. mod(right, 2_int64) == 0) value = 1
      if (base == -1 .and. mod(right, 2_int64) /= 0) value = -1
    case (op_equal)
      is_true = value == right
    case (op_not_equal)
      is_true = value /= right
    case (op_less)
      is_true = value < right
    case (op_less_equal)
      is_true = value <= right
    case (op_greater)
      is_true = value > right
    case (op_greater_equal)
      is_true = value >= right
    case (op_and)
      is_true = value + right == 2
    case (op_or)
      is_true = value + right > 0
    case (op_equivalent)
      is_true = value == right
    case (op_different)
      is_true = value /= right
    end select
    if (types(node(n)%type)%base == b_logical) then
      value = 0
      if (is_true) value = 1
      return
    end if
    if (is_extended .and. types(node(n)%type)%kind < 8) then   ! as at run time: 48000*65536 is negative
      call cut(value, 8*types(node(n)%type)%kind)
    else if (types(node(n)%type)%kind == 4 .and. abs(value) > 2147483648_int64) then
      call reject(node(n)%token, 'result too large')
    end if
  end subroutine calculate

  subroutine calculate_bits(n, value, right, is_known)         ! for integers without sign
    integer, intent(in) :: n
    integer(int64), intent(inout) :: value
    integer(int64), intent(in) :: right
    logical, intent(inout) :: is_known
    integer(int64) :: a, rest
    integer :: i
    logical :: is_true, is_less
    is_known = types(node(node(n)%child)%type)%kind <= 8 .and. types(node(node(node(n)%child)%next)%type)%kind <= 8
    if (.not. is_known) return
    is_less = is_below(value, right)
    is_true = .false.
    a = value
    select case (node(n)%symbol)
    case (op_add)
      value = sum_of_bits(a, right)
    case (op_subtract)
      value = sum_of_bits(a, sum_of_bits(ieor(right, -1_int64), 1_int64))
    case (op_multiply)
      value = product_of_bits(a, right)
    case (op_divide)
      if (right == 0) call reject(node(n)%token, 'division by zero')
      call divide_bits(a, right, value, rest)
    case (op_power)
      value = 1
      do i = 0, 63
        if (iand(ishft(right, -i), 1_int64) == 1) value = product_of_bits(value, a)
        a = product_of_bits(a, a)
      end do
    case (op_equal)
      is_true = a == right
    case (op_not_equal)
      is_true = a /= right
    case (op_less)
      is_true = is_less
    case (op_less_equal)
      is_true = is_less .or. a == right
    case (op_greater)
      is_true = .not. is_less .and. a /= right
    case (op_greater_equal)
      is_true = .not. is_less
    end select
    if (types(node(n)%type)%base /= b_logical) return
    value = 0
    if (is_true) value = 1
  end subroutine calculate_bits

  subroutine give_up(n, is_known)                    ! more than 64 bits
    integer, intent(in) :: n
    logical, intent(inout) :: is_known
    if (types(node(n)%type)%kind <= 8) call reject(node(n)%token, 'result too large')
    is_known = .false.
  end subroutine give_up

  function fits_sum(a, b) result(answer)             ! in 64 bits
    integer(int64), intent(in) :: a, b
    logical :: answer
    answer = .true.
    if (a > 0 .and. b > 0) answer = a <= 9223372036854775807_int64 - b
    if (a < 0 .and. b < 0) answer = a + 1 >= -9223372036854775807_int64 - b       ! -huge - 1 exists
  end function fits_sum

  function fits_product(a, b) result(answer)
    integer(int64), intent(in) :: a, b
    logical :: answer
    answer = .true.
    if (a < -9223372036854775807_int64) then
      answer = b == 0 .or. b == 1
    else if (b < -9223372036854775807_int64) then
      answer = a == 0 .or. a == 1
    else if (a /= 0) then
      answer = abs(b) <= 9223372036854775807_int64/abs(a)
    end if
  end function fits_product

  ! ------ What is constant, also where the value is not needed here

  recursive function is_constant_expression(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    character(len=12) :: name
    integer :: number
    select case (node(n)%kind)
    case (e_literal, e_empty, e_typed)
      answer = .true.
    case (e_name)
      number = symbol(node(n)%symbol)%kind
      answer = number == s_unknown .or. number == s_constant .or. number == s_parameter .or. number == s_function .or. &
        number == s_subroutine .or. &
        ((number == s_variable .or. number == s_component) .and. symbol(node(n)%symbol)%is_fixed)
      if (number == s_variable .and. .not. answer) answer = symbol(node(n)%symbol)%is_procedure .and. &
        .not. symbol(node(n)%symbol)%is_pointer .and. symbol(node(n)%symbol)%argument == 0       ! procedure(integer) :: f
    case (e_unary, e_binary, e_parentheses, e_complex, e_constructor, e_choice, e_section, e_named, e_implied_do, e_element, &
          e_part, e_substring)
      answer = are_constant(node(n)%child)
    case (e_member)                                  ! x%kind and components of constants
      answer = node(n)%symbol == 0
      if (.not. answer) answer = symbol(node(n)%symbol)%kind == s_parameter
      if (.not. answer) answer = is_constant_expression(node(n)%child)
    case (e_structure)
      answer = are_constant(node(node(n)%child)%next)
      if (.not. answer) answer = are_constant_parts(n)
      if (answer) answer = .not. fills_allocatable(n)
    case (e_intrinsic)
      number = intrinsic(node(n)%symbol)%rule
      if (intrinsic(number)%class == c_inquiry .or. number == i_shape .or. number == i_lbound .or. number == i_ubound) then
        answer = number /= i_allocated .and. number /= i_associated .and. number /= i_present .and. .not. takes_size(n)
        call find_function_name(n, name)
        if (name == 'c_loc' .or. name == 'c_funloc') answer = .false.
      else if (types(node(n)%type)%base == b_nothing) then       ! null(p)
        answer = .true.
      else
        answer = intrinsic(node(n)%symbol)%class /= c_impure
        if (answer) answer = are_constant(node(node(n)%child)%next)
      end if
    case default
      answer = types(node(n)%type)%base == b_unknown
    end select
  end function is_constant_expression

  !> t(x) with a pointer component is a constant if x can be the first target of a pointer (F2023 10.1.12, item 4)
  recursive function are_constant_parts(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    integer :: a, value, number, c, k
    answer = .false.
    if (symbol(node(n)%symbol)%inner == 0) return
    a = node(node(n)%child)%next
    number = 0
    do while (a > 0)
      number = number + 1
      value = a
      c = 0
      if (node(a)%kind == e_named) then
        value = node(a)%child
        call find_part((node(n)%symbol), token(node(a)%token)%value, c)
      else
        if (number == 1 .and. symbol(node(n)%symbol)%parent > 0 .and. node(value)%type > 0) then
          k = types(node(value)%type)%symbol         ! perhaps the value of a whole parent
          if (is_ancestor(k, (node(n)%symbol))) then
            number = 1000000
            call count_parts(k, number, c)
            number = 1000000 - number
          end if
        end if
        k = number
        call count_parts((node(n)%symbol), k, c)
      end if
      if (.not. is_constant_expression(value)) then
        if (c == 0) return
        if (.not. symbol(c)%is_pointer .or. symbol(c)%is_procedure) return
        if (.not. is_first_target(value)) return
      end if
      a = node(a)%next
    end do
    answer = .true.
  end function are_constant_parts

  recursive subroutine find_part(type, name, c)      ! the component with this name, 0: none
    integer, intent(in) :: type, name
    integer, intent(out) :: c
    integer :: e
    c = 0
    e = scope(symbol(type)%inner)%first
    do while (e > 0)
      if (symbol(entry(e)%symbol)%kind == s_component .and. symbol(entry(e)%symbol)%name == name) then
        c = entry(e)%symbol
        return
      end if
      e = entry(e)%next
    end do
    if (symbol(type)%parent > 0) call find_part((symbol(type)%parent), name, c)
  end subroutine find_part

  recursive subroutine count_parts(type, number, c)  ! number: of the component, less those of this type if it is none of them
    integer, intent(in) :: type
    integer, intent(inout) :: number
    integer, intent(out) :: c
    integer :: e
    c = 0
    if (symbol(type)%parent > 0) call count_parts((symbol(type)%parent), number, c)
    if (c > 0) return
    e = scope(symbol(type)%inner)%first
    do while (e > 0)
      c = entry(e)%symbol
      if (symbol(c)%kind == s_component .and. .not. is_whole_parent(type, c)) then
        number = number - 1
        if (number == 0) then
          c = entry(e)%symbol
          return
        end if
      end if
      e = entry(e)%next
    end do
    c = 0
  end subroutine count_parts

  function is_ancestor(parent, type) result(answer)
    integer, intent(in) :: parent, type
    logical :: answer
    integer :: t
    answer = .false.
    if (parent == 0) return
    t = symbol(type)%parent
    do while (t > 0 .and. .not. answer)
      answer = t == parent
      t = symbol(t)%parent
    end do
  end function is_ancestor

  function is_whole_parent(type, c) result(answer)   ! the component with the name of the parent has all of its components
    integer, intent(in) :: type, c
    logical :: answer
    answer = symbol(type)%parent > 0
    if (answer) answer = symbol(c)%name == symbol(symbol(type)%parent)%name
  end function is_whole_parent

  function is_first_target(n) result(answer)         ! data that exist all the time at a known place
    integer, intent(in) :: n
    logical :: answer
    integer :: a, i, s
    answer = .false.
    a = n
    do while (node(a)%kind /= e_name)
      if (node(a)%kind == e_member .and. node(a)%symbol > 0) then
        if (symbol(node(a)%symbol)%is_pointer .or. symbol(node(a)%symbol)%is_allocatable) return
      else if (node(a)%kind == e_element .or. node(a)%kind == e_part .or. node(a)%kind == e_substring) then
        i = node(node(a)%child)%next
        if (.not. are_constant(i)) return
      else
        return
      end if
      a = node(a)%child
    end do
    s = node(a)%symbol
    if (symbol(s)%kind /= s_variable .or. .not. symbol(s)%is_target) return
    if (symbol(s)%is_pointer .or. symbol(s)%is_allocatable) return
    answer = symbol(s)%is_saved .or. symbol(s)%common /= 0 .or. scope(symbol(s)%scope)%saves_all
  end function is_first_target

  !> t([1, 2]) with an allocatable component has to allocate it, so it is no constant. null() is one
  function fills_allocatable(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    integer :: a, value, e, c
    answer = .false.
    if (symbol(node(n)%symbol)%inner == 0 .or. symbol(node(n)%symbol)%parent > 0) return
    a = node(node(n)%child)%next
    e = scope(symbol(node(n)%symbol)%inner)%first
    do while (a > 0 .and. e > 0)
      if (node(a)%kind == e_named) return            ! the names are not looked up here
      c = entry(e)%symbol
      e = entry(e)%next
      if (symbol(c)%kind /= s_component) cycle
      value = a
      if (symbol(c)%is_allocatable .and. node(value)%type > 0) answer = answer .or. types(node(value)%type)%base /= b_nothing
      a = node(a)%next
    end do
  end function fills_allocatable

  function takes_size(n) result(answer)              ! size(a) or len(a) of an argument that gets them from the caller
    integer, intent(in) :: n
    logical :: answer
    integer :: a, s, number
    answer = .false.
    a = node(node(n)%child)%next
    if (a == 0) return
    if (node(a)%kind /= e_name) return
    s = node(a)%symbol
    if (s == 0) return
    if (symbol(s)%kind /= s_variable .or. symbol(s)%argument == 0) return
    number = intrinsic(node(n)%symbol)%rule
    if (number == i_len .or. number == i_storage) answer = types(symbol(s)%type)%length == l_assumed .and. &
      types(symbol(s)%type)%base == b_character
    if (number == i_size .or. number == i_shape .or. number == i_ubound) &
      answer = symbol(s)%rank /= 0 .and. symbol(s)%shape == a_assumed
  end function takes_size

  recursive function are_constant(first) result(answer)
    integer, intent(in) :: first
    logical :: answer
    integer :: n
    answer = .true.
    n = first
    do while (n > 0 .and. answer)
      answer = is_constant_expression(n)
      n = node(n)%next
    end do
  end function are_constant

  ! ------ Real and complex values

  !> Without calculation: does a real or complex expression consist of constants only?
  recursive function can_be_number(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    integer :: a
    select case (node(n)%kind)
    case (e_literal, e_empty)
      answer = .true.
    case (e_name)
      answer = is_constant(n)
      if (.not. answer) answer = symbol(node(n)%symbol)%is_known             ! control variable of a loop
    case (e_member)
      answer = can_be_number(node(n)%child)
    case (e_parentheses, e_unary, e_binary, e_complex, e_constructor, e_implied_do, e_structure, e_element)
      answer = .true.
      a = node(n)%child
      if (node(n)%kind == e_implied_do .or. node(n)%kind == e_structure) return
      do while (a > 0 .and. answer)
        answer = can_be_number(a)
        a = node(a)%next
      end do
    case (e_intrinsic)
      a = node(node(n)%child)%next
      answer = .false.
      if (a == 0) return
      answer = intrinsic(node(n)%symbol)%class == c_inquiry
      if (answer) return
      answer = intrinsic(node(n)%symbol)%class == c_elemental .or. intrinsic(node(n)%symbol)%class == c_reduction .or. &
               intrinsic(node(n)%symbol)%rule == i_reshape
      do while (a > 0 .and. answer)
        if (node(a)%kind /= e_named) answer = can_be_number(a)
        a = node(a)%next
      end do
    case default
      answer = .false.
    end select
  end function can_be_number

  recursive subroutine find_known_number(n, x, y, is_known)      ! the same as find_number, and quick if something is no constant
    integer, intent(in) :: n
    type(exact_number), intent(out) :: x, y
    logical, intent(out) :: is_known
    call set_special(x, c_zero, .false.)
    y = x
    is_known = .false.
    if (node(n)%rank /= 0) return
    if (can_be_number(n)) call find_number(n, x, y, is_known)
  end subroutine find_known_number

  ! x + iy of an expression whose types are known, rounded to the kind of each operation. With elements_before of an array, too
  recursive subroutine find_number(n, x, y, is_known)
    integer, intent(in) :: n
    type(exact_number), intent(out) :: x, y
    logical, intent(out) :: is_known
    type(exact_number) :: unused
    integer(int64) :: value
    integer :: base, start
    call set_special(x, c_zero, .false.)
    y = x
    is_known = .false.
    base = types(node(n)%type)%base
    if (base == b_integer) then
      if (node(n)%rank > 0 .and. elements_before < 0) return
      call find_value(n, value, is_known)
      if (value < 0 .and. (is_unsigned(node(n)%type) .or. value == -value)) is_known = .false.
      if (is_known) call set_integer(x, value)
      return
    end if
    if (base /= b_real .and. base /= b_complex .or. types(node(n)%type)%kind < 2) return
    if (node(n)%rank > 0) then
      if (elements_before < 0) return
      if (.not. is_calculated_by_element(n)) then
        call find_number_behind(n, elements_before, x, y, is_known)
        return
      end if
    end if
    select case (node(n)%kind)
    case (e_literal)
      if (token(node(n)%token)%kind == k_text .or. token(node(n)%token)%kind == k_hollerith .or. &
          token(node(n)%token)%kind == k_boz) return
      start = token(node(n)%token)%place
      call read_number(source_text, start, start + token(node(n)%token)%length - 1, x)
      is_known = .true.
    case (e_complex)
      call find_number(node(n)%child, x, unused, is_known)
      if (is_known) call find_number(node(node(n)%child)%next, y, unused, is_known)
    case (e_name)
      if (.not. is_constant(n)) return
      call find_number_of_name(node(n)%symbol, x, y, is_known)
    case (e_member)
      if (node(n)%symbol == 0 .and. types(node(node(n)%child)%type)%base == b_complex) then
        call find_number(node(n)%child, x, unused, is_known)
        if (is_part(n, 'im')) x = unused
        return
      end if
      call find_start(n, start)
      if (start == 0) return
      if (node(start)%kind /= e_member .and. node(start)%rank == 0) call find_number(start, x, y, is_known)
    case (e_parentheses)
      call find_number(node(n)%child, x, y, is_known)
    case (e_unary)
      call find_number(node(n)%child, x, y, is_known)
      if (node(n)%symbol == op_subtract) then
        call negate(x)
        call negate(y)
      else if (node(n)%symbol /= op_add) then
        is_known = .false.
      end if
    case (e_binary)
      call calculate_number(n, x, y, is_known)
    case (e_element)
      start = node(n)%child
      if (.not. is_constant(start) .or. node(start)%rank /= 1) return
      call find_value(node(start)%next, value, is_known)
      if (is_known) call find_number_behind(start, value - symbol(node(start)%symbol)%lower, x, y, is_known)
    case (e_intrinsic)
      call find_number_of_intrinsic(n, x, y, is_known)
      if (keeps_special .and. x%class == c_nan) is_known = .false.       ! not calculated here
    end select
    if (is_known) call settle(node(n)%type, x, y, is_known)
  end subroutine find_number

  subroutine settle(type, x, y, is_known)            ! x + iy as a value of this type
    integer, intent(in) :: type
    type(exact_number), intent(inout) :: x, y
    logical, intent(inout) :: is_known
    logical :: was_nan
    if (types(type)%base == b_integer) then          ! [integer :: 2.5]
      call cut_fraction(x)
      call set_special(y, c_zero, .false.)
      return
    end if
    if (.not. keeps_special .or. x%class /= c_infinite) then
      was_nan = x%class == c_nan
      call round_to_kind(x, types(type)%kind)
      if (keeps_special .and. x%class == c_nan .and. .not. was_nan) x%class = c_infinite     ! too large
    end if
    if (types(type)%base == b_complex) call round_to_kind(y, types(type)%kind)
    if (types(type)%base /= b_complex) call set_special(y, c_zero, .false.)
    if ((x%class == c_nan .or. y%class == c_nan) .and. .not. keeps_special) is_known = .false.
  end subroutine settle

  ! Each constant can be used many times, also by other constants, so the last ones are kept
  recursive subroutine find_number_of_name(s, x, y, is_known)
    integer, intent(in) :: s
    type(exact_number), intent(out) :: x, y
    logical, intent(out) :: is_known
    integer :: place
    is_known = .false.
    call set_special(x, c_zero, .false.)
    y = x
    if (symbol(s)%start == 0) return
    if (node(symbol(s)%start)%rank /= 0) return
    place = mod(s, kept_limit) + 1
    if (kept_symbol(place) == s .and. kept_start(place) == symbol(s)%start) then
      x = kept_x(place)
      y = kept_y(place)
      is_known = .true.
      return
    end if
    call find_number(symbol(s)%start, x, y, is_known)
    if (is_known) call settle(symbol(s)%type, x, y, is_known)
    if (.not. is_known .or. keeps_special) return
    kept_symbol(place) = s
    kept_start(place) = symbol(s)%start
    kept_x(place) = x
    kept_y(place) = y
  end subroutine find_number_of_name

  recursive subroutine find_number_behind(a, before, x, y, is_known)      ! an element of a constant array
    integer, intent(in) :: a
    integer(int64), intent(in) :: before
    type(exact_number), intent(out) :: x, y
    logical, intent(out) :: is_known
    integer(int64) :: rest, value
    integer :: around
    around = wanted
    wanted = want_number
    rest = before
    value = 0
    is_known = .false.
    if (rest >= 0) call find_in_array(a, rest, value, is_known)
    wanted = around
    x = found_x
    y = found_y
  end subroutine find_number_behind

  recursive subroutine calculate_number(n, x, y, is_known)       ! of an operator
    integer, intent(in) :: n
    type(exact_number), intent(inout) :: x, y
    logical, intent(out) :: is_known
    type(exact_number) :: a, b, c, d
    integer :: left, right
    logical :: is_whole
    left = node(n)%child
    right = node(left)%next
    call find_number(left, a, b, is_known)
    if (is_known) call find_number(right, c, d, is_known)
    if (.not. is_known) return
    is_whole = types(node(right)%type)%base == b_integer .and. node(n)%symbol == op_power
    if (types(node(left)%type)%base == b_integer) call round_to_kind(a, types(node(n)%type)%kind)
    if (types(node(right)%type)%base == b_integer .and. .not. is_whole) call round_to_kind(c, types(node(n)%type)%kind)
    if (types(node(n)%type)%base == b_complex) then
      select case (node(n)%symbol)
      case (op_add)
        call add(a, c, x)
        call add(b, d, y)
      case (op_subtract)
        call subtract(a, c, x)
        call subtract(b, d, y)
      case (op_multiply)
        call multiply_complex(a, b, c, d, x, y)
      case (op_divide)
        call divide_complex(a, b, c, d, x, y)
      case (op_power)
        call raise_complex(a, b, c, d, is_whole, x, y)
      case default
        is_known = .false.
      end select
      return
    end if
    select case (node(n)%symbol)
    case (op_add)
      call add(a, c, x)
    case (op_subtract)
      call subtract(a, c, x)
    case (op_multiply)
      call multiply(a, c, x)
    case (op_divide)
      is_known = c%class /= c_zero .or. keeps_special
      if (is_known) call divide(a, c, x)
    case (op_power)
      is_known = a%class /= c_zero .or. c%class /= c_zero .and. .not. c%is_negative
      if (is_known) call find_power(a, c, x)
    case default
      is_known = .false.
    end select
  end subroutine calculate_number

  recursive subroutine compare_numbers(n, value, is_known)       ! 0.5 < pi
    integer, intent(in) :: n
    integer(int64), intent(inout) :: value
    logical, intent(out) :: is_known
    type(exact_number) :: a, b, c, d
    integer :: order, left, right
    logical :: is_true
    left = node(n)%child
    right = node(left)%next
    is_known = .false.
    if (types(node(n)%type)%base /= b_logical) return
    call find_number(left, a, b, is_known)
    if (is_known) call find_number(right, c, d, is_known)
    if (.not. is_known) return
    if (types(node(left)%type)%base == b_integer) call round_to_kind(a, types(node(right)%type)%kind)
    if (types(node(right)%type)%base == b_integer) call round_to_kind(c, types(node(left)%type)%kind)
    order = compare(a, c)
    is_true = .false.
    select case (node(n)%symbol)
    case (op_equal)
      is_true = order == 0 .and. compare(b, d) == 0
    case (op_not_equal)
      is_true = order /= 0 .or. compare(b, d) /= 0
    case (op_less)
      is_true = order < 0
    case (op_less_equal)
      is_true = order <= 0
    case (op_greater)
      is_true = order > 0
    case (op_greater_equal)
      is_true = order >= 0
    case default
      is_known = .false.
    end select
    value = 0
    if (is_true) value = 1
  end subroutine compare_numbers

  subroutine find_function_name(n, name)             ! of an intrinsic procedure, the common one: exp for dexp
    integer, intent(in) :: n
    character(len=12), intent(out) :: name
    integer :: s, number, first, i, length
    s = node(node(n)%child)%symbol
    name = ' '
    number = 0
    if (token(node(node(n)%child)%token)%kind == k_name) number = token(node(node(n)%child)%token)%value
    if (s > 0) then
      if (symbol(s)%kind == s_intrinsic) number = symbol(s)%name
    end if
    if (number == 0) return                          ! a conversion of a literal
    first = spelling%first(number)
    length = spelling%first(number + 1) - first
    if (length > 12) return
    do i = 1, length
      name(i:i) = spelling%text%c(first + i - 1)
    end do
    select case (name)
    case ('alog', 'dlog', 'clog')
      name = 'log'
    case ('alog10', 'dlog10')
      name = 'log10'
    case ('dexp', 'cexp', 'dsin', 'csin', 'dcos', 'ccos', 'dtan', 'dasin', 'dacos', 'datan', 'datan2', 'dsinh', 'dcosh', 'dtanh', &
          'dsqrt', 'csqrt', 'amod', 'dmod', 'cabs', 'dabs', 'dsign', 'ddim')
      do i = 1, 11
        name(i:i) = name(i + 1:i + 1)
      end do
    case ('dint')
      name = 'aint'
    case ('dnint')
      name = 'anint'
    case ('amax1', 'dmax1')
      name = 'max'
    case ('amin1', 'dmin1')
      name = 'min'
    case ('float', 'sngl')
      name = 'dble'
    end select
  end subroutine find_function_name

  recursive subroutine find_number_of_intrinsic(n, x, y, is_known)
    integer, intent(in) :: n
    type(exact_number), intent(inout) :: x, y
    logical, intent(out) :: is_known
    type(exact_number) :: a(3), im(3), unused
    character(len=12) :: name
    integer(int64) :: value
    integer :: argument, count, kind, length, base
    is_known = .false.
    argument = node(node(n)%child)%next
    if (argument == 0) return
    if (node(argument)%kind == e_named) return
    call find_function_name(n, name)
    length = 12
    do while (length > 1 .and. name(length:length) == ' ')
      length = length - 1
    end do
    base = types(node(argument)%type)%base
    kind = types(node(argument)%type)%kind
    if (intrinsic(node(n)%symbol)%class == c_reduction) then
      if (node(argument)%rank > 0 .and. node(argument)%next == 0) call reduce_numbers(name, argument, x, y, is_known)
      return
    end if
    if (name == 'epsilon' .or. name == 'tiny' .or. name == 'huge') then
      is_known = base == b_real .and. (kind == 2 .or. kind == 4 .or. kind == 8 .or. kind == 16 .or. kind == 10 .and. name /= 'tiny')
      if (is_known) call set_property(name(1:1), kind, x)
      return
    end if
    if (intrinsic(node(n)%symbol)%class /= c_elemental .and. name /= 'bessel_jn') return
    call find_number(argument, x, y, is_known)
    if (.not. is_known) return
    if (name == 'merge') then
      argument = node(argument)%next
      if (node(argument)%kind == e_named .or. node(node(argument)%next)%kind == e_named) is_known = .false.
      if (is_known) call find_value(node(argument)%next, value, is_known)
      if (is_known .and. value == 0) call find_number(argument, x, y, is_known)
      return
    end if
    a(1) = x
    im(1) = y
    count = 1
    argument = node(argument)%next
    do while (argument > 0 .and. is_known)
      if (node(argument)%kind == e_named) then       ! the kind of the result, which its type has
        is_known = name == 'real' .or. name == 'cmplx' .or. name == 'aint' .or. name == 'anint'
        if (is_known) is_known = is_kind_name(node(argument)%token)
      else if (name == 'real' .or. name == 'aint' .or. name == 'anint' .or. name == 'cmplx' .and. &
               (count == 2 .or. base == b_complex)) then
        argument = node(argument)%next               ! the same without its name
        cycle
      else if (name == 'min' .or. name == 'max') then
        call find_number(argument, unused, y, is_known)
        a(2) = unused
        if (is_known) call apply_function(name(1:length), a, 2, kind, x)
        a(1) = x
      else if (count < 3) then
        count = count + 1
        call find_number(argument, x, y, is_known)
        a(count) = x
        im(count) = y
      else
        is_known = .false.
      end if
      argument = node(argument)%next
    end do
    if (.not. is_known) return
    x = a(1)
    y = im(1)
    if (name == 'real' .or. name == 'dble' .or. name == 'dreal' .or. name == 'realpart') return
    if (name == 'min' .or. name == 'max') return
    if (name == 'aimag' .or. name == 'dimag' .or. name == 'imag' .or. name == 'imagpart') then
      x = im(1)
    else if (name == 'conjg' .or. name == 'dconjg') then
      call negate(y)
    else if (name == 'cmplx') then
      if (count == 2) y = a(2)
    else if (base == b_complex) then
      call apply_to_complex(name(1:length), a(1), im(1), x, y)
    else
      call set_special(y, c_zero, .false.)
      call apply_function(name(1:length), a, count, kind, x)
    end if
  end subroutine find_number_of_intrinsic

  function is_kind_name(t) result(answer)
    integer, intent(in) :: t
    logical :: answer
    integer :: name
    call enter_text(spelling, 'kind', name)
    answer = token(t)%value == name
  end function is_kind_name

  recursive subroutine reduce_numbers(name, a, x, y, is_known)   ! sum and so on, rounded after each step
    character(len=*), intent(in) :: name
    integer, intent(in) :: a
    type(exact_number), intent(inout) :: x, y
    logical, intent(out) :: is_known
    integer :: number
    integer(int64) :: value
    number = 0
    if (name == 'sum') number = i_sum
    if (name == 'product') number = i_product
    if (name == 'maxval') number = i_maxval
    if (name == 'minval') number = i_minval
    is_known = number > 0
    if (is_known) call fold(number, a, value, x, y, is_known)
    if (name == 'norm2') call find_norm(a, x, y, is_known)
  end subroutine reduce_numbers

  recursive subroutine find_norm(a, x, y, is_known)  ! the root of the exact sum of squares
    integer, intent(in) :: a
    type(exact_number), intent(inout) :: x, y
    logical, intent(out) :: is_known
    type(exact_number) :: total(1), square, sum
    integer(int64) :: count, i
    is_known = .false.
    if (node(a)%kind == e_constructor) call count_listed(a, count, is_known)
    if (is_constant(a)) then
      count = symbol(node(a)%symbol)%elements
      is_known = count >= 0
    end if
    if (.not. is_known .or. count > fold_limit) then
      is_known = .false.
      return
    end if
    call set_special(sum, c_zero, .false.)
    do i = 0, count - 1
      call find_number_behind(a, i, x, y, is_known)
      if (.not. is_known) return
      call multiply(x, x, square)
      call add(sum, square, total(1))
      sum = total(1)
    end do
    total(1) = sum
    call set_special(y, c_zero, .false.)
    call apply_function('sqrt', total, 1, types(node(a)%type)%kind, x)
  end subroutine find_norm

  ! int, nint, floor and ceiling of a real number
  recursive subroutine find_whole(n, value, is_known)
    integer, intent(in) :: n
    integer(int64), intent(inout) :: value
    logical, intent(out) :: is_known
    type(exact_number) :: x, y, whole, one
    integer :: number, order, kind
    number = intrinsic(node(n)%symbol)%rule
    is_known = .false.
    call find_number(node(node(n)%child)%next, x, y, is_known)
    if (.not. is_known) return
    whole = x
    if (number == i_nint) call round_to_integer(whole)
    if (number /= i_nint) call cut_fraction(whole)
    order = compare(whole, x)
    call set_integer(one, 1_int64)
    y = whole
    if (number == i_floor .and. order > 0) call subtract(y, one, whole)
    if (number == i_ceiling .and. order < 0) call add(y, one, whole)
    kind = min(types(node(n)%type)%kind, 8)
    if (whole%class == c_finite) then
      if (first_bit(whole) > 8*kind - 2) then        ! too large
        is_known = .false.
        return
      end if
    end if
    call get_int64(whole, value)
  end subroutine find_whole

end module constant_values
