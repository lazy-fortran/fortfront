! The meaning of expressions: what each name is, type and rank of every part, and the values of constant expressions.
!
! node%symbol is the symbol for a name, a member and a call, the operator for e_unary and e_binary, and the number of an intrinsic
! procedure. After find_types every expression is correct, so the compiler need not check it again.
module expression_types
  use, intrinsic :: iso_fortran_env, only: int64
  use fortran_tokens, only: source_text, spelling, token, k_integer, k_text, k_dotted
  use messages, only: reject
  use tree, only: node, e_name, e_literal, e_unary, e_binary, e_member, e_arguments, e_section, e_empty, e_constructor, &
                  e_parentheses, e_element, e_part, e_substring, e_call, e_intrinsic
  use expressions, only: operator_at, w_not, w_true, op_multiply, op_divide, op_add, op_subtract, op_equal, op_greater_equal, &
                         op_and, op_or, op_equivalent, op_different
  use symbols, only: symbol, types, get_type, find, find_in, entry, t_integer, t_logical, t_character, b_integer, &
                     b_logical, b_character, b_derived, l_unknown, l_assumed, s_variable, s_constant, s_component, s_subroutine, &
                     s_function, s_intrinsic, intent_in, intent_none, scope
  use intrinsics, only: intrinsic, x_first, x_integer, x_kind, x_character, x_logical, x_nothing, &
                        i_size, i_allocated, i_move_alloc, i_ichar, i_len
  implicit none
  private
  public :: find_types, find_call, find_object, find_value, get_constant, get_integer, get_character, text_length, need_type, &
            same_types, part, is_variable, is_constant

contains

  function part(n, number) result(child)             ! 0: none
    integer, intent(in) :: n, number
    integer :: child, i
    child = node(n)%child
    do i = 2, number
      if (child > 0) child = node(child)%next
    end do
  end function part

  subroutine set_type(n, type, rank)
    integer, intent(in) :: n, type, rank
    node(n)%type = type
    node(n)%rank = rank
  end subroutine set_type

  recursive subroutine find_types(n)
    integer, intent(in) :: n
    integer :: a
    a = node(n)%child
    select case (node(n)%kind)
    case (e_name)
      call find_name(n)
      a = symbol(node(n)%symbol)%kind
      if (a /= s_variable .and. a /= s_constant) call reject(node(n)%token, 'no value')
    case (e_literal)
      call find_literal(n)
    case (e_unary)
      call find_types(a)
      call find_unary(n, a)
    case (e_binary)
      call find_types(a)
      call find_types(node(a)%next)
      call find_binary(n, a, node(a)%next)
    case (e_member)
      call find_types(a)
      call find_member(n, a)
    case (e_arguments)
      call find_arguments(n)
    case (e_parentheses)
      call find_types(a)
      call set_type(n, node(a)%type, node(a)%rank)
    case (e_constructor)
      call find_constructor(n)
    case (e_element, e_part, e_substring, e_call, e_intrinsic)   ! already done
    case default
      call reject(node(n)%token, 'not supported here')
    end select
  end subroutine find_types

  subroutine find_name(n)
    integer, intent(in) :: n
    integer :: s
    s = find(token(node(n)%token)%value)
    if (s == 0) call reject(node(n)%token, 'not declared')
    node(n)%symbol = s
    call set_type(n, symbol(s)%type, symbol(s)%rank)
  end subroutine find_name

  ! ------ Literals

  subroutine find_literal(n)
    integer, intent(in) :: n
    integer :: t, type, kind
    integer(int64) :: value
    t = node(n)%token
    select case (token(t)%kind)
    case (k_integer)
      call find_suffix(t, 4, kind)
      call get_type(b_integer, kind, 0, 0, type)
    case (k_text)
      if (token(t)%suffix > 0) call reject(t, 'kind of a text not supported')
      call get_type(b_character, 1, text_length(t), 0, type)
    case (k_dotted)
      call find_suffix(t, 4, kind)
      call get_type(b_logical, kind, 0, 0, type)
    case default
      call reject(t, 'constant not supported')
    end select
    call set_type(n, type, 0)
    if (token(t)%kind == k_integer) call get_integer(n, value)   ! checks its size
  end subroutine find_literal

  subroutine find_suffix(t, usual, kind)             ! 1_int64, 1_8
    integer, intent(in) :: t, usual
    integer, intent(out) :: kind
    integer :: s, i, name
    kind = usual
    name = token(t)%suffix
    if (name == 0) return
    kind = 0
    s = find(name)
    if (s > 0) then
      if (symbol(s)%kind == s_constant .and. symbol(s)%rank == 0) kind = int(symbol(s)%value)
    else
      do i = spelling%first(name), spelling%first(name + 1) - 1
        kind = 10*kind + ichar(spelling%text%c(i)) - ichar('0')
      end do
    end if
    if (kind /= 1 .and. kind /= 2 .and. kind /= 4 .and. kind /= 8) call reject(t, 'unknown kind')
  end subroutine find_suffix

  subroutine get_integer(n, value)                   ! of a literal
    integer, intent(in) :: n
    integer(int64), intent(out) :: value
    integer(int64), parameter :: largest = 9223372036854775807_int64
    integer(int64) :: digit
    integer :: i, t
    t = node(n)%token
    value = 0
    do i = token(t)%place, token(t)%place + token(t)%length - 1
      digit = ichar(source_text%c(i)) - ichar('0')
      if (value > (largest - digit)/10) call reject(t, 'number too large')
      value = 10*value + digit
    end do
    if (types(node(n)%type)%kind == 4 .and. value > 2147483647) call reject(t, 'number too large')
  end subroutine get_integer

  ! The next character of a text in the source. at = 0 before the first call and after the last character
  subroutine get_character(t, at, byte)
    integer, intent(in) :: t
    integer, intent(inout) :: at
    integer, intent(out) :: byte
    integer :: first, last, i
    first = token(t)%place
    last = first + token(t)%length - 1
    if (at == 0) at = first
    at = at + 1
    byte = 0
    if (source_text%c(at) == '&') then               ! perhaps the end of the line
      i = at + 1
      do while (source_text%c(i) == ' ' .or. source_text%c(i) == achar(13))
        i = i + 1
      end do
      if (source_text%c(i) == achar(10)) then
        do while (source_text%c(i) /= '&')
          i = i + 1
        end do
        at = i + 1
      end if
    end if
    if (at >= last) then
      at = 0
      return
    end if
    byte = ichar(source_text%c(at))
    if (source_text%c(at) == source_text%c(first)) at = at + 1             ! 'it''s'
  end subroutine get_character

  function text_length(t) result(length)
    integer, intent(in) :: t
    integer :: length, at, byte
    length = 0
    at = 0
    do
      call get_character(t, at, byte)
      if (at == 0) exit
      length = length + 1
    end do
  end function text_length

  ! ------ Operators

  subroutine find_unary(n, a)
    integer, intent(in) :: n, a
    integer :: base
    base = types(node(a)%type)%base
    if (token(node(n)%token)%value == w_not) then
      node(n)%symbol = op_different                  ! from .true.
      if (base /= b_logical) call reject(node(n)%token, 'needs a logical value')
    else
      node(n)%symbol = operator_at(node(n)%token)
      if (node(n)%symbol /= op_add .and. node(n)%symbol /= op_subtract) call reject(node(n)%token, 'operator not supported')
      if (base /= b_integer) call reject(node(n)%token, 'needs a number')
    end if
    call set_type(n, node(a)%type, node(a)%rank)
    if (node(a)%rank > 0) call reject(node(n)%token, 'operations with arrays not supported')
  end subroutine find_unary

  subroutine find_binary(n, a, b)
    integer, intent(in) :: n, a, b
    integer :: op, base, type
    op = operator_at(node(n)%token)
    node(n)%symbol = op
    if (node(a)%rank > 0 .or. node(b)%rank > 0) call reject(node(n)%token, 'operations with arrays not supported')
    base = types(node(a)%type)%base
    if (base /= types(node(b)%type)%base) call reject(node(n)%token, 'the types do not fit together')
    type = node(a)%type
    if (types(node(b)%type)%kind > types(type)%kind) type = node(b)%type
    if (op == op_multiply .or. op == op_divide .or. op == op_add .or. op == op_subtract) then
      if (base /= b_integer) call reject(node(n)%token, 'needs numbers')
    else if (op >= op_equal .and. op <= op_greater_equal) then
      if (base /= b_integer .and. base /= b_character) call reject(node(n)%token, 'cannot compare these')
      type = t_logical
    else if (op == op_and .or. op == op_or .or. op == op_equivalent .or. op == op_different) then
      if (base /= b_logical) call reject(node(n)%token, 'needs logical values')
    else
      call reject(node(n)%token, 'operator not supported')
    end if
    call set_type(n, type, 0)
  end subroutine find_binary

  subroutine find_constructor(n)                     ! all values have the type of the first
    integer, intent(in) :: n
    integer :: a
    a = node(n)%child
    if (a == 0) call reject(node(n)%token, 'needs a type')
    do while (a > 0)
      call find_types(a)
      if (node(a)%rank > 0) call reject(node(a)%token, 'arrays in an array not supported')
      if (.not. same_types(node(a)%type, node(node(n)%child)%type)) call reject(node(a)%token, 'other type than the first value')
      a = node(a)%next
    end do
    call set_type(n, node(node(n)%child)%type, 1)
  end subroutine find_constructor

  ! ------ Members and arguments

  subroutine find_member(n, a)
    integer, intent(in) :: n, a
    integer :: e, s
    if (types(node(a)%type)%base /= b_derived) call reject(node(n)%token, 'no derived type')
    if (symbol(types(node(a)%type)%symbol)%inner == 0) call reject(node(n)%token, 'the type is not known here')
    e = find_in(symbol(types(node(a)%type)%symbol)%inner, token(node(node(a)%next)%token)%value)
    if (e == 0) call reject(node(node(a)%next)%token, 'no component of this type')
    s = entry(e)%symbol
    if (node(a)%rank > 0) call reject(node(n)%token, 'component of a whole array not supported')
    node(n)%symbol = s
    call set_type(n, symbol(s)%type, symbol(s)%rank)
  end subroutine find_member

  recursive subroutine find_arguments(n)
    integer, intent(in) :: n
    integer :: a, s
    a = node(n)%child
    if (node(a)%kind == e_name) then
      call find_name(a)
      s = node(a)%symbol
      if (symbol(s)%kind == s_function .or. symbol(s)%kind == s_intrinsic) then
        call find_call(n)
        if (node(n)%type == 0) call reject(node(n)%token, 'has no value')
        return
      end if
    end if
    call find_types(a)
    if (node(a)%rank > 0) then
      call find_index(n, a)
    else if (types(node(a)%type)%base == b_character) then
      call find_substring(n, a)
    else
      call reject(node(a)%token, 'no array or function')
    end if
  end subroutine find_arguments

  recursive subroutine find_index(n, a)
    integer, intent(in) :: n, a
    integer :: i, count
    count = 0
    node(n)%kind = e_element
    i = node(a)%next
    do while (i > 0)
      count = count + 1
      if (node(i)%kind == e_section) then
        node(n)%kind = e_part
        call find_bounds(i)
      else
        call find_types(i)
        call need_type(i, b_integer)
      end if
      i = node(i)%next
    end do
    if (count /= node(a)%rank) call reject(node(n)%token, 'wrong number of indices')
    call set_type(n, node(a)%type, 0)
    if (node(n)%kind == e_part) node(n)%rank = 1
  end subroutine find_index

  recursive subroutine find_bounds(n)
    integer, intent(in) :: n
    integer :: i
    if (part(n, 3) > 0) call reject(node(n)%token, 'step not supported')
    i = node(n)%child
    do while (i > 0)
      if (node(i)%kind /= e_empty) then
        call find_types(i)
        call need_type(i, b_integer)
      end if
      i = node(i)%next
    end do
  end subroutine find_bounds

  recursive subroutine find_substring(n, a)
    integer, intent(in) :: n, a
    integer :: i, type, first, last
    integer(int64) :: low, high
    logical :: is_known, both
    if (node(a)%kind == e_substring) call reject(node(n)%token, 'part of a part of a text')
    i = node(a)%next
    if (i == 0) call reject(node(n)%token, 'needs a range')
    if (node(i)%kind /= e_section .or. node(i)%next > 0) call reject(node(n)%token, 'needs a range')
    call find_bounds(i)
    node(n)%kind = e_substring
    first = part(i, 1)
    last = part(i, 2)
    type = 0
    if (node(first)%kind /= e_empty .and. node(last)%kind /= e_empty) then
      if (same_values(first, last)) type = t_character
    end if
    if (type == 0) then                              ! constant bounds give a constant length
      low = 1
      high = types(node(a)%type)%length
      is_known = .true.
      both = high >= 0
      if (node(first)%kind /= e_empty) call find_value(first, low, is_known)
      if (node(last)%kind /= e_empty) call find_value(last, high, both)
      if (is_known .and. both) then
        call get_type(b_character, 1, int(max(high - low + 1, 0_int64)), 0, type)
      else
        call get_type(b_character, 1, l_unknown, 0, type)
      end if
    end if
    call set_type(n, type, 0)
  end subroutine find_substring

  recursive function same_values(a, b) result(answer)            ! written in the same way, without calls
    integer, intent(in) :: a, b
    logical :: answer
    integer :: i, k
    answer = .false.
    if (node(a)%kind /= node(b)%kind .or. node(a)%symbol /= node(b)%symbol .or. node(a)%type /= node(b)%type) return
    if (node(a)%kind == e_call .or. node(a)%kind == e_intrinsic) return
    if (node(a)%kind == e_literal .or. node(a)%child == 0) then
      if (token(node(a)%token)%length /= token(node(b)%token)%length) return
      do i = 0, token(node(a)%token)%length - 1
        if (source_text%c(token(node(a)%token)%place + i) /= source_text%c(token(node(b)%token)%place + i)) return
      end do
    end if
    i = node(a)%child
    k = node(b)%child
    do while (i > 0 .and. k > 0)
      if (.not. same_values(i, k)) return
      i = node(i)%next
      k = node(k)%next
    end do
    answer = i == 0 .and. k == 0
  end function same_values

  ! ------ Calls

  recursive subroutine find_call(n)                  ! of a function, or of a subroutine in call: then the type is 0
    integer, intent(in) :: n
    integer :: a, s
    a = node(n)%child
    if (node(a)%symbol == 0) call find_name(a)
    s = node(a)%symbol
    if (symbol(s)%kind == s_intrinsic) then
      call find_intrinsic(n, int(symbol(s)%value))
      return
    end if
    if (symbol(s)%kind /= s_function .and. symbol(s)%kind /= s_subroutine) call reject(node(a)%token, 'no procedure')
    node(n)%kind = e_call
    node(n)%symbol = s
    call set_type(n, symbol(s)%type, symbol(s)%rank)
    call find_actual_arguments(n, s)
  end subroutine find_call

  recursive subroutine find_actual_arguments(n, s)
    integer, intent(in) :: n, s
    integer :: actual, e, count
    actual = node(node(n)%child)%next
    count = 0
    e = 0
    if (symbol(s)%inner > 0) e = scope(symbol(s)%inner)%first    ! the dummy arguments are its first entries
    do while (actual > 0)
      count = count + 1
      call find_types(actual)
      if (symbol(s)%arguments >= 0) then
        if (count > symbol(s)%arguments) call reject(node(actual)%token, 'too many arguments')
        call check_argument(actual, entry(e)%symbol)
        e = entry(e)%next
      else if (types(node(actual)%type)%base /= b_integer .or. node(actual)%rank > 0) then
        call reject(node(actual)%token, 'needs a procedure with a known interface')
      end if
      actual = node(actual)%next
    end do
    if (count < symbol(s)%arguments) call reject(node(n)%token, 'argument missing')
  end subroutine find_actual_arguments

  subroutine check_argument(actual, dummy)
    integer, intent(in) :: actual, dummy
    if (.not. same_types(node(actual)%type, symbol(dummy)%type)) call reject(node(actual)%token, 'argument has the wrong type')
    if (node(actual)%rank /= symbol(dummy)%rank) call reject(node(actual)%token, 'argument has the wrong rank')
    if (symbol(dummy)%is_allocatable) then
      if (node(actual)%kind /= e_name .and. node(actual)%kind /= e_member) call reject(node(actual)%token, 'not allocatable')
      if (.not. symbol(node(actual)%symbol)%is_allocatable) call reject(node(actual)%token, 'not allocatable')
    end if
    if (symbol(dummy)%intent /= intent_in .and. symbol(dummy)%intent /= intent_none) then
      if (.not. is_variable(actual)) call reject(node(actual)%token, 'the procedure changes this argument, it has to be a variable')
    end if
  end subroutine check_argument

  recursive subroutine find_intrinsic(n, number)
    integer, intent(in) :: n, number
    integer :: a, first, count, type, kind
    integer(int64) :: value
    logical :: is_known
    node(n)%kind = e_intrinsic
    node(n)%symbol = number
    first = node(node(n)%child)%next
    count = 0
    a = first
    type = 0
    do while (a > 0)
      count = count + 1
      call find_types(a)
      if (intrinsic(number)%base /= 0) then
        call need_type(a, intrinsic(number)%base)
        if (count == 1) type = node(a)%type
      else if (number /= i_size .and. number /= i_allocated .and. number /= i_move_alloc) then
        call reject(node(a)%token, 'not supported here')
      end if
      a = node(a)%next
    end do
    if (count < intrinsic(number)%fewest .or. count > intrinsic(number)%most) &
      call reject(node(n)%token, 'wrong number of arguments')
    if (number == i_allocated .or. number == i_move_alloc) call find_object(first)
    if (number == i_move_alloc) call find_object(node(first)%next)
    if (number == i_ichar) then
      if (types(type)%length /= 1 .and. types(type)%length /= l_unknown) call reject(node(first)%token, 'needs one character')
    end if
    if (number == i_size .and. node(first)%rank == 0) call reject(node(first)%token, 'no array')
    select case (intrinsic(number)%result)
    case (x_first)
      a = first
      do while (a > 0)
        if (intrinsic(number)%most > 2 .and. node(a)%type /= type) call reject(node(a)%token, 'other type than the first argument')
        a = node(a)%next
      end do
    case (x_integer)
      type = t_integer
    case (x_kind)
      kind = 4
      if (count == 2) then
        call find_value(node(first)%next, value, is_known)
        if (.not. is_known) call reject(node(first)%token, 'the kind has to be constant')
        kind = int(value)
      end if
      call get_type(b_integer, kind, 0, 0, type)
    case (x_character)
      type = t_character
    case (x_logical)
      type = t_logical
    case (x_nothing)
      type = 0
    end select
    call set_type(n, type, 0)
  end subroutine find_intrinsic

  recursive subroutine find_object(n)                ! an allocatable variable
    integer, intent(in) :: n
    call find_types(n)
    if (node(n)%kind == e_name .or. node(n)%kind == e_member) then
      if (symbol(node(n)%symbol)%is_allocatable) return
    end if
    call reject(node(n)%token, 'not allocatable')
  end subroutine find_object

  ! ------ Checks

  subroutine need_type(n, base)                      ! one value, for texts also arrays
    integer, intent(in) :: n, base
    if (types(node(n)%type)%base /= base .or. node(n)%rank > 0) then
      if (base == b_integer) call reject(node(n)%token, 'needs an integer')
      if (base == b_logical) call reject(node(n)%token, 'needs a logical value')
      if (base == b_character .and. types(node(n)%type)%base /= base) call reject(node(n)%token, 'needs a text')
    end if
  end subroutine need_type

  function same_types(a, b) result(answer)           ! texts of any length
    integer, intent(in) :: a, b
    logical :: answer
    answer = types(a)%base == types(b)%base .and. types(a)%kind == types(b)%kind .and. types(a)%symbol == types(b)%symbol
  end function same_types

  recursive function is_variable(n) result(answer)   ! something that may be changed
    integer, intent(in) :: n
    logical :: answer
    answer = .false.
    select case (node(n)%kind)
    case (e_name)
      answer = symbol(node(n)%symbol)%kind == s_variable .and. symbol(node(n)%symbol)%intent /= intent_in
    case (e_member, e_element, e_part, e_substring)
      answer = is_variable(node(n)%child)
    end select
  end function is_variable

  ! ------ Constant expressions

  function is_constant(n) result(answer)             ! a name that stands for a value
    integer, intent(in) :: n
    logical :: answer
    answer = node(n)%kind == e_name
    if (answer) answer = symbol(node(n)%symbol)%kind == s_constant
  end function is_constant

  ! The value of an integer or logical expression whose types are known
  recursive subroutine find_value(n, value, is_known)
    integer, intent(in) :: n
    integer(int64), intent(out) :: value
    logical, intent(out) :: is_known
    integer(int64) :: right
    integer :: base
    logical :: both
    value = 0
    is_known = .false.
    base = types(node(n)%type)%base
    select case (node(n)%kind)
    case (e_literal)
      is_known = base == b_integer .or. base == b_logical
      if (base == b_integer) call get_integer(n, value)
      if (base == b_logical .and. token(node(n)%token)%value == w_true) value = 1
    case (e_name)
      is_known = is_constant(n) .and. node(n)%rank == 0 .and. base /= b_character
      if (is_known) value = symbol(node(n)%symbol)%value
    case (e_parentheses)
      call find_value(node(n)%child, value, is_known)
    case (e_unary)
      call find_value(node(n)%child, value, is_known)
      if (node(n)%symbol == op_subtract) value = -value
      if (node(n)%symbol == op_different) value = 1 - value
    case (e_binary)
      if (base /= b_integer) return
      call find_value(node(n)%child, value, is_known)
      if (.not. is_known) return
      call find_value(node(node(n)%child)%next, right, both)
      is_known = both
      if (.not. both) return
      call calculate(n, value, right)
    case (e_intrinsic)
      call find_intrinsic_value(node(n)%symbol, node(node(n)%child)%next, value, is_known)
    end select
  end subroutine find_value

  subroutine find_intrinsic_value(number, a, value, is_known)    ! of the argument a
    integer, intent(in) :: number, a
    integer(int64), intent(inout) :: value
    logical, intent(out) :: is_known
    integer :: at, byte
    is_known = .false.
    select case (number)
    case (i_ichar)
      is_known = node(a)%kind == e_literal
      if (.not. is_known) return
      at = 0
      call get_character(node(a)%token, at, byte)
      value = byte
    case (i_len)
      value = types(node(a)%type)%length
      is_known = value >= 0
    case (i_size)
      if (node(a)%kind /= e_name .and. node(a)%kind /= e_member) return
      value = symbol(node(a)%symbol)%elements
      is_known = value >= 0
    end select
  end subroutine find_intrinsic_value

  subroutine calculate(n, value, right)
    integer, intent(in) :: n
    integer(int64), intent(inout) :: value
    integer(int64), intent(in) :: right
    select case (node(n)%symbol)
    case (op_add)
      value = value + right
    case (op_subtract)
      value = value - right
    case (op_multiply)
      value = value*right
    case (op_divide)
      if (right == 0) call reject(node(n)%token, 'division by zero')
      value = value/right
    end select
    if (types(node(n)%type)%kind == 4 .and. abs(value) > 2147483648_int64) call reject(node(n)%token, 'result too large')
  end subroutine calculate

  subroutine get_constant(n, value)                  ! of an integer expression that has to be constant
    integer, intent(in) :: n
    integer(int64), intent(out) :: value
    logical :: is_known
    call find_types(n)
    call need_type(n, b_integer)
    call find_value(n, value, is_known)
    if (.not. is_known) call reject(node(n)%token, 'has to be constant')
  end subroutine get_constant

end module expression_types
