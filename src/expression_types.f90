! The meaning of expressions: what each name is, type and rank of every part.
!
! node%symbol is the symbol for a name, a member and a call, the operator for e_unary and e_binary, and the number of an intrinsic
! procedure. A defined operator becomes a call. After find_types every expression is correct, so the compiler need not check it again.
module expression_types
  use, intrinsic :: iso_fortran_env, only: int64
  use names, only: enter_text
  use fortran_tokens, only: source_text, spelling, token, symbol_code, k_integer, k_real, k_text, k_dotted, k_boz, gap_name, &
                            gap_values, is_gap, gaps, statement, statement_of, is_lost, lose_name
  use messages, only: reject, limit, is_limited, is_extended, reject_name
  use tree, only: node, nodes, new_node, e_name, e_literal, e_unary, e_binary, e_member, e_arguments, e_section, e_empty, &
                  e_named, e_constructor, e_typed, e_implied_do, e_complex, e_choice, e_images, e_alternate, e_parentheses, &
                  e_element, e_part, e_substring, e_call, e_intrinsic, e_structure
  use expressions, only: read_expression, operator_at, w_not, op_power, op_add, op_subtract, op_join, op_equal, op_not_equal, &
                         op_greater_equal, op_and, op_or, op_equivalent, op_different, op_divide
  use rule_numbers, only: r_type_spec, r_integer_type_spec, r_kind_selector, r_intrinsic_type_spec, r_char_length, &
                          r_declaration_type_spec, r_derived_type_spec, r_enum_type_spec, r_enumeration_type_spec, &
                          r_type_param_spec, r_type_param_value, r_length_selector, r_char_selector
  use syntax, only: read_rule
  use symbols, only: usual_type, symbol, types, get_type, get_class, change_length, make_real, make_class, find_behind, find, &
                     entry, scope, enter, enter_at, open_block, leave_scope, resume_scope, current_scope, unit_scope, &
                     is_procedure_kind, t_integer, t_logical, t_character, t_real, t_typeless, t_nothing, t_procedure, &
                     b_integer, b_real, b_complex, b_logical, b_character, b_derived, b_any, b_typeless, b_nothing, b_procedure, &
                     l_unknown, l_assumed, l_deferred, s_variable, s_constant, s_component, s_subroutine, s_function, &
                     s_intrinsic, s_type, s_generic, s_binding, s_parameter, any_rank, b_unknown, enter_unknown, s_unknown, &
                     sees_unknown, can_be_unknown, t_unknown
  use intrinsics, only: t_team, intrinsic, argument, x_first, x_integer, x_kind, x_character, x_logical, x_nothing, x_real, &
                        x_double, x_complex, x_part, x_absolute, x_special, x_derived, x_round, x_text, x_real_first, &
                        c_elemental, c_reduction, c_special, c_impure, want_scalar, want_array, want_vector, i_index, i_achar, &
                        i_ichar, i_size, i_allocated, i_move_alloc, i_shape, i_lbound, i_ubound, i_matmul, i_reshape, i_spread, &
                        i_pack, i_unpack, i_transpose, i_maxloc, i_minloc, i_findloc, i_transfer, i_dot_product, i_null, &
                        i_bessel, i_c_sizeof, i_new_line, i_int, x_double_complex
  use constant_values, only: get_integer, text_length, find_value, is_constant_expression
  use array_sizes, only: count_elements, part, is_control
  use references, only: operator_name, find_component, interface_of, choose_specific, check_arguments, types_fit, same_types, &
                        intrinsic_named, is_procedure_value, can_be_allocated, n_kind, n_len, n_re, n_im, is_extension, &
                        concurrent_loops, is_hidden, is_in_pure, need_pure, is_unknown, procedure_named
  implicit none
  private
  public :: open_expression_types, find_types, find_actual, find_call, find_object, get_constant, need_type, need_scalar, &
            check_counts, find_type, find_length, find_operator, find_items, list_components, &
            is_component_of, names_are_known, pend, find_pending, can_convert, set_index, &
            set_usual_type, is_declaring, found_length

  integer :: n_dim, n_scalar, n_array
  integer :: w_logical, w_character, w_real, w_complex, w_double, w_integer, w_class, w_type, w_typeof, w_classof

  integer, allocatable :: pending(:), pending_scope(:)           ! expressions in declarations whose names were not known yet
  integer :: pendings
  logical :: is_declaring = .false.                  ! names can follow that are not known yet
  integer :: found_length = 0                        ! node of the length of the last type, if it is not constant

contains

  subroutine open_expression_types()                 ! before the tokens are read
    call enter_words()
    pendings = 0
    allocate (pending(100), pending_scope(100))
  end subroutine open_expression_types

  subroutine enter_words()
    call enter_text(spelling, 'dim', n_dim)
    call enter_text(spelling, 'scalar', n_scalar)
    call enter_text(spelling, 'array', n_array)
    call enter_text(spelling, 'logical', w_logical)
    call enter_text(spelling, 'character', w_character)
    call enter_text(spelling, 'real', w_real)
    call enter_text(spelling, 'complex', w_complex)
    call enter_text(spelling, 'double', w_double)
    call enter_text(spelling, 'integer', w_integer)
    call enter_text(spelling, 'class', w_class)
    call enter_text(spelling, 'type', w_type)
    call enter_text(spelling, 'typeof', w_typeof)
    call enter_text(spelling, 'classof', w_classof)
  end subroutine enter_words

  subroutine set_type(n, type, rank)
    integer, intent(in) :: n, type, rank
    node(n)%type = type
    node(n)%rank = rank
  end subroutine set_type

  recursive subroutine find_types(n)
    integer, intent(in) :: n
    integer :: a, type
    if (gaps > 0) then
      if (is_gap(gap_values, token(statement(statement_of(node(n)%token))%first)%place)) then
        call set_type(n, t_unknown, 0)
        return
      end if
    end if
    a = node(n)%child
    select case (node(n)%kind)
    case (e_name)
      call find_name(n)
      a = symbol(node(n)%symbol)%kind
      if ((a /= s_variable .and. a /= s_constant .and. a /= s_parameter .and. a /= s_unknown) .or. &
        symbol(node(n)%symbol)%is_procedure) &
        call reject(node(n)%token, 'no value')
    case (e_literal)
      call find_literal(n)
    case (e_unary)
      call find_types(a)
      call find_unary(n, a)
    case (e_binary)
      call find_types(a)
      call find_types((node(a)%next))
      call find_binary(n, a, (node(a)%next))
    case (e_member)
      call find_types(a)
      call find_member(n, a, .false.)
    case (e_arguments)
      call find_arguments(n)
    case (e_parentheses)
      call find_types(a)
      call set_type(n, node(a)%type, node(a)%rank)
    case (e_constructor)
      call find_constructor(n)
    case (e_complex)
      call find_complex(n, a)
    case (e_images)
      call find_images(n, a)
    case (e_choice)
      type = 0
      do while (a > 0)                               ! condition, value, condition, value, value
        if (node(a)%next > 0) then
          call find_types(a)
          call need_scalar(a, b_logical)
          a = node(a)%next
        end if
        call find_types(a)
        if (type > 0) then
          if (.not. same_types(type, node(a)%type)) call reject(node(a)%token, 'other type than the first value')
        end if
        type = node(a)%type
        call set_type(n, type, node(a)%rank)
        a = node(a)%next
      end do
    case (e_element, e_part, e_substring, e_call, e_intrinsic, e_structure)          ! already done
    case default
      call reject(node(n)%token, 'not supported here')
    end select
  end subroutine find_types

  ! ------ Names

  subroutine find_name(n)
    integer, intent(in) :: n
    integer :: s, name
    name = token(node(n)%token)%value
    s = find(name)
    if (s > 0) then                                  ! min = 1 without a declaration
      if (symbol(s)%kind == s_intrinsic .and. .not. is_limited .and. (sees_unknown() .or. &
          usual_type(unit_scope(current_scope), name) > 0)) s = 0
    end if
    if (s == 0) call use_undeclared(name, node(n)%token, s_variable, s)
    if (symbol(s)%kind == s_variable .and. symbol(s)%type == 0 .and. .not. symbol(s)%is_procedure) call set_usual_type(s, &
      node(n)%token)
    node(n)%symbol = s
    call set_type(n, symbol(s)%type, symbol(s)%rank)
  end subroutine find_name

  ! A name without a declaration: a variable or external procedure with the type that its first letter gives
  subroutine use_undeclared(name, t, kind, s)
    integer, intent(in) :: name, t, kind
    integer, intent(out) :: s
    integer :: place
    place = unit_scope(current_scope)
    if (is_limited) call reject(t, 'not declared')
    if (can_be_unknown(name)) then
      call enter_unknown(name, t, s)
      return
    end if
    if ((kind /= s_variable .and. scope(place)%needs_external) .or. (kind /= s_subroutine .and. usual_type(place, name) == 0)) then
      call reject_name(t, 'not declared')
      call enter_at(place, name, s_unknown, t, s)
      symbol(s)%type = t_unknown
      return
    end if
    call enter_at(place, name, kind, t, s)
    if (kind /= s_subroutine) symbol(s)%type = usual_type(place, name)
    if (kind /= s_variable) symbol(s)%is_external = .true.
  end subroutine use_undeclared

  subroutine set_usual_type(s, t)
    integer, intent(in) :: s, t
    symbol(s)%type = usual_type(unit_scope(symbol(s)%scope), symbol(s)%name)
    if (is_lost(symbol(s)%name)) symbol(s)%type = t_unknown
    if (symbol(s)%type > 0) return
    call reject_name(t, 'has no type')
    symbol(s)%type = t_unknown
  end subroutine set_usual_type

  ! ------ Expressions that wait until all names are known

  recursive function names_are_known(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    integer :: s, child
    answer = .true.
    if (is_limited .or. .not. is_declaring) return
    if (node(n)%kind == e_name) then
      s = find(token(node(n)%token)%value)
      answer = s > 0
      if (answer) answer = symbol(s)%type > 0 .or. symbol(s)%kind == s_intrinsic .or. symbol(s)%kind == s_type
      return
    end if
    child = node(n)%child
    if (node(n)%kind == e_arguments) answer = node(child)%kind /= e_member       ! the procedure can come later
    do while (child > 0 .and. answer)
      if (node(n)%kind /= e_member .or. child == node(n)%child) answer = names_are_known(child)
      child = node(child)%next
    end do
  end function names_are_known

  subroutine pend(n)
    integer, intent(in) :: n
    integer, allocatable :: larger(:), more(:)
    integer :: i
    if (pendings == size(pending)) then
      allocate (larger(2*pendings), more(2*pendings))
      do i = 1, pendings
        larger(i) = pending(i)
        more(i) = pending_scope(i)
      end do
      call move_alloc(larger, pending)
      call move_alloc(more, pending_scope)
    end if
    pendings = pendings + 1
    pending(pendings) = n
    pending_scope(pendings) = current_scope
  end subroutine pend

  subroutine find_pending()                          ! integers in scopes within the current one
    integer :: i, n, place
    is_declaring = .false.
    i = 1
    do while (i <= pendings)                         ! more can come meanwhile
      n = pending(i)
      place = current_scope
      call visit_scope(pending_scope(i), place)
      call find_types(n)
      call need_scalar(n, b_integer)
      do while (current_scope /= place)
        call leave_scope()
      end do
      i = i + 1
    end do
    pendings = 0
  end subroutine find_pending

  recursive subroutine visit_scope(s, from)
    integer, intent(in) :: s, from
    if (s == from .or. s == 0) return
    call visit_scope(scope(s)%outer, from)
    call resume_scope(s)
  end subroutine visit_scope

  ! ------ Literals

  subroutine find_literal(n)
    integer, intent(in) :: n
    integer :: t, type, kind, usual
    integer(int64) :: value
    t = node(n)%token
    type = t_typeless
    select case (token(t)%kind)
    case (k_integer)
      call find_suffix(t, b_integer, 4, kind)
      call get_type(b_integer, kind, 0, 0, type)
    case (k_text)
      call find_suffix(t, b_character, 1, kind)
      call get_type(b_character, kind, text_length(t), 0, type)
    case (k_dotted)
      call find_suffix(t, b_logical, 4, kind)
      call get_type(b_logical, kind, 0, 0, type)
    case (k_real)
      call limit(t, 'constant not supported')
      kind = 4
      if (has_letter_d(t)) kind = 8
      usual = kind
      call find_suffix(t, b_real, usual, kind)
      call get_type(b_real, kind, 0, 0, type)
    case (k_boz)
      call limit(t, 'constant not supported')
    case default
      call reject(t, 'constant not supported')
    end select
    call set_type(n, type, 0)
    if (token(t)%kind == k_integer) call get_integer(n, value)   ! checks its size
  end subroutine find_literal

  function has_letter_d(t) result(answer)            ! 1.0d0
    integer, intent(in) :: t
    logical :: answer
    integer :: i
    answer = .false.
    do i = token(t)%place, token(t)%place + token(t)%length - 1
      if (source_text%c(i) == 'd' .or. source_text%c(i) == 'D') answer = .true.
    end do
  end function has_letter_d

  subroutine find_suffix(t, base, usual, kind)       ! 1_int64, 1_8
    integer, intent(in) :: t, base, usual
    integer, intent(out) :: kind
    integer :: s, i, name
    kind = usual
    name = token(t)%suffix
    if (name == 0) return
    if (base == b_character) call limit(t, 'kind of a text not supported')
    kind = 0
    s = find(name)
    if (s > 0) then
      if (symbol(s)%kind == s_parameter .or. symbol(s)%kind == s_unknown) return
      if (symbol(s)%kind == s_constant .and. .not. symbol(s)%is_known .and. sees_unknown()) return
      if (symbol(s)%kind == s_constant .and. symbol(s)%is_known) kind = int(symbol(s)%value)
    else
      if (sees_unknown() .and. ichar(spelling%text%c(spelling%first(name))) > ichar('9')) return
      do i = spelling%first(name), spelling%first(name + 1) - 1
        kind = 10*kind + ichar(spelling%text%c(i)) - ichar('0')
        if (kind < 0 .or. kind > 1000) kind = 1000
      end do
    end if
    if (.not. is_kind(base, kind)) call reject(t, 'unknown kind')
  end subroutine find_suffix

  function is_kind(base, kind) result(answer)
    integer, intent(in) :: base, kind
    logical :: answer
    answer = kind == 1 .or. kind == 2 .or. kind == 4 .or. kind == 8
    if (is_limited) return
    answer = answer .or. kind == 16
    if (base == b_real .or. base == b_complex) answer = kind == 4 .or. kind == 8 .or. kind == 10 .or. kind == 16 .or. kind == 2 &
                                                        .or. kind == 3
    if (base == b_character) answer = kind == 1 .or. kind == 4
  end function is_kind

  subroutine find_complex(n, a)                      ! (1.0, 2.0)
    integer, intent(in) :: n, a
    integer :: i, part, kind, type
    call limit(node(n)%token, 'constant not supported')
    kind = 0
    part = a
    do i = 1, 2
      call find_types(part)
      if (types(node(part)%type)%base /= b_integer .and. types(node(part)%type)%base /= b_real) &
        call reject(node(part)%token, 'needs a number')
      if (types(node(part)%type)%base == b_real) kind = max(kind, types(node(part)%type)%kind)
      part = node(part)%next
    end do
    if (kind == 0) kind = 4
    call get_type(b_complex, kind, 0, 0, type)
    call set_type(n, type, 0)
  end subroutine find_complex

  ! ------ Operators

  subroutine find_unary(n, a)
    integer, intent(in) :: n, a
    integer :: base, s
    logical :: fits
    base = types(node(a)%type)%base
    if (base == b_unknown) then
      call set_type(n, t_unknown, 0)
      return
    end if
    if (token(node(n)%token)%value == w_not .and. token(node(n)%token)%kind == k_dotted) then
      fits = base == b_logical
      if (fits) node(n)%symbol = op_different        ! from .true.
    else
      node(n)%symbol = operator_at(node(n)%token)
      fits = (node(n)%symbol == op_add .or. node(n)%symbol == op_subtract) .and. base >= b_integer .and. base <= b_complex
    end if
    if (fits) then
      call set_type(n, node(a)%type, node(a)%rank)
      if (node(a)%rank > 0) call limit(node(n)%token, 'operations with arrays not supported')
      return
    end if
    call find_defined(n, a, s)
    if (s == 0) call reject(node(n)%token, 'no such operation for this type')
  end subroutine find_unary

  subroutine find_binary(n, a, b)
    integer, intent(in) :: n, a, b
    integer :: op, type, rank, s
    op = operator_at(node(n)%token)
    node(n)%symbol = op
    if (is_unknown(a) .or. is_unknown(b)) then
      call set_type(n, t_unknown, 0)
      return
    end if
    call find_operation(op, node(a)%type, node(b)%type, type)
    if (type > 0) then
      call check_operands(n, a, b)
      if (node(a)%rank > 0 .or. node(b)%rank > 0) call limit(node(n)%token, 'operations with arrays not supported')
      rank = max(node(a)%rank, node(b)%rank)
      if (node(a)%rank == node(b)%rank .or. min(node(a)%rank, node(b)%rank) == 0) then
        call set_type(n, type, rank)
        return
      end if
    end if
    call find_defined(n, a, s)
    if (s > 0) return
    if (type > 0) call reject(node(n)%token, 'the arrays do not fit together')
    call reject(node(n)%token, 'the types do not fit together')
  end subroutine find_binary

  subroutine check_operands(n, a, b)
    integer, intent(in) :: n, a, b
    integer(int64) :: second
    logical :: is_known
    if (is_limited) return
    if (node(n)%symbol == op_divide .and. types(node(a)%type)%base == b_integer .and. types(node(b)%type)%base == b_integer .and. &
        node(b)%rank == 0) then
      call find_value(b, second, is_known)
      if (is_known .and. second == 0) call reject(node(b)%token, 'division by zero')
    end if
    if (node(a)%rank == node(b)%rank) call check_counts(a, b, node(n)%token)
  end subroutine check_operands

  subroutine check_counts(a, b, t)                   ! arrays that have to have the same shape
    integer, intent(in) :: a, b, t
    integer(int64) :: first, second
    if (node(a)%rank <= 0 .or. node(b)%rank <= 0) return
    call count_elements(a, first)
    call count_elements(b, second)
    if (first >= 0 .and. second >= 0 .and. first /= second) call reject(t, 'the arrays have different sizes')
  end subroutine check_counts

  subroutine find_operation(op, a, b, type)          ! type of the result for two types, 0 if the language has none
    integer, intent(in) :: op, a, b
    integer, intent(out) :: type
    integer :: first, second, length
    first = types(a)%base
    second = types(b)%base
    type = 0
    if (op == op_join) then
      if (first /= b_character .or. second /= b_character .or. types(a)%kind /= types(b)%kind .or. is_limited) return
      length = l_unknown
      if (types(a)%length >= 0 .and. types(b)%length >= 0) length = types(a)%length + types(b)%length
      call get_type(b_character, types(a)%kind, length, 0, type)
    else if (op >= op_power .and. op <= op_subtract) then
      if (first > b_complex .or. second > b_complex) return
      if (is_limited .and. (op == op_power .or. first > b_integer .or. second > b_integer)) return
      call join_types(a, b, type)
    else if (op >= op_equal .and. op <= op_greater_equal) then
      if (first <= b_complex .and. second <= b_complex) then
        if (max(first, second) == b_complex .and. op /= op_equal .and. op /= op_not_equal) return
        type = t_logical
      else if (first == b_character .and. second == b_character) then
        if (types(a)%kind == types(b)%kind .or. min(types(a)%kind, types(b)%kind) == 0) type = t_logical
      else if (first == b_derived .and. a == b) then
        if (symbol(types(a)%symbol)%is_fixed) type = t_logical   ! an enumeration
      end if
    else if (op == op_and .or. op == op_or .or. op == op_equivalent .or. op == op_different) then
      if (first /= b_logical .or. second /= b_logical) return
      type = a
      if (types(b)%kind > types(a)%kind) type = b
    end if
  end subroutine find_operation

  subroutine join_types(a, b, type)                  ! the more general one of two types of numbers
    integer, intent(in) :: a, b
    integer, intent(out) :: type
    integer :: kind
    if (types(a)%base == types(b)%base) then
      type = a
      if (types(a)%kind == 0) return
      if (types(b)%kind == 0) type = b
      if (type == b) return
      if (types(b)%kind > types(a)%kind) type = b
      return
    end if
    kind = 0
    if (types(a)%base /= b_integer) kind = types(a)%kind
    if (types(b)%base /= b_integer) kind = max(kind, types(b)%kind)
    call get_type(max(types(a)%base, types(b)%base), kind, 0, 0, type)
  end subroutine join_types

  subroutine find_defined(n, a, s)                   ! an operator of the program or for its types becomes a call
    integer, intent(in) :: n, a
    integer, intent(out) :: s
    integer :: name, call_node
    s = 0
    if (is_limited) return
    call operator_name(node(n)%token, name)
    call find_operator(name, a, (node(n)%token), s, call_node)
    if (s == 0) then
      if (sees_unknown()) call enter_unknown(name, node(n)%token, s)
    end if
    if (s == 0) return
    if (symbol(s)%kind == s_unknown) then
      call set_type(n, t_unknown, 0)
      return
    end if
    node(n)%kind = e_call
    node(n)%child = node(call_node)%child
    node(n)%symbol = s
    call set_result(n, s)
    call need_pure(s, node(n)%token)
    if (node(n)%type == 0) call reject(node(n)%token, 'has no value')
  end subroutine find_defined

  ! The procedure for an operator or an assignment with the operands from a on, and a node of the call
  subroutine find_operator(name, a, t, s, call_node)
    integer, intent(in) :: name, a, t
    integer, intent(out) :: s, call_node
    integer :: head, generic, operand
    call new_node(e_arguments, t, call_node)
    call new_node(e_name, t, head)
    node(call_node)%child = head
    node(head)%next = a
    s = 0
    generic = find(name)
    if (generic > 0) then
      if (symbol(generic)%kind == s_unknown) then
        s = generic
      else
        call choose_visible(generic, call_node, 0, 0, s)
      end if
    end if
    operand = a
    do while (operand > 0 .and. s == 0)
      if (types(node(operand)%type)%base == b_derived) then
        generic = find_component(types(node(operand)%type)%symbol, name)
        if (generic > 0) call choose_specific(generic, call_node, 0, types(node(operand)%type)%symbol, s)
      end if
      operand = node(operand)%next
    end do
    node(head)%symbol = s
  end subroutine find_operator

  ! ------ Constructors

  recursive subroutine find_constructor(n)           ! all values have the type of the first
    integer, intent(in) :: n
    integer :: a, type
    logical :: has_type
    a = node(n)%child
    if (a == 0) call reject(node(n)%token, 'needs a type')
    type = 0
    has_type = node(a)%kind == e_typed
    if (has_type) then
      call limit(node(a)%token, 'type in an array not supported')
      call find_typed(a, type)
      a = node(a)%next
    end if
    call find_values(a, type, has_type)
    call set_type(n, type, 1)
  end subroutine find_constructor

  subroutine find_typed(n, type)                     ! the type in front of ::
    integer, intent(in) :: n
    integer, intent(out) :: type
    integer :: spec, behind
    spec = nodes + 1
    call read_rule(r_type_spec, (node(n)%token), behind)
    if (behind == 0) call reject(node(n)%token, 'type not known')
    call find_type(spec, type)
    node(n)%type = type
    node(n)%symbol = found_length
  end subroutine find_typed

  recursive subroutine find_values(first, type, has_type)        ! type = 0: that of the first value
    integer, intent(in) :: first
    integer, intent(inout) :: type
    logical, intent(in) :: has_type
    integer :: a, length
    a = first
    do while (a > 0)
      if (node(a)%kind == e_typed) then              ! of the index
        a = node(a)%next
        cycle
      end if
      if (node(a)%kind == e_implied_do) then
        call limit(node(a)%token, 'loop in an array not supported')
        call find_implied_do(a, type, has_type)
        node(a)%type = type
        node(a)%rank = 1
      else
        call find_types(a)
        if (node(a)%rank > 0) call limit(node(a)%token, 'arrays in an array not supported')
        if (type == 0) type = node(a)%type
        if (has_type) then
          if (.not. can_convert(node(a)%type, type)) call reject(node(a)%token, 'other type than the array')
        else
          if (.not. same_types(node(a)%type, type)) call reject(node(a)%token, 'other type than the first value')
          length = types(type)%length
          if (types(node(a)%type)%length /= length .and. types(type)%base == b_character .and. .not. is_limited) then
            if (length >= 0 .and. types(node(a)%type)%length >= 0) call reject(node(a)%token, 'other length than the first text')
            call change_length(type, l_unknown)
          end if
        end if
      end if
      a = node(a)%next
    end do
  end subroutine find_values

  ! (values, i = first, last, step). The index has the type of the variable with this name, but is another one
  recursive subroutine find_implied_do(n, type, has_type)
    integer, intent(in) :: n
    integer, intent(inout) :: type
    logical, intent(in) :: has_type
    integer :: a, name, bound, before, index_type
    a = node(n)%child
    name = a
    before = 0
    do while (.not. is_control(name))
      before = name
      name = node(name)%next
    end do
    bound = node(name)%next
    do while (bound > 0)
      call find_types(bound)
      call need_scalar(bound, b_integer)
      bound = node(bound)%next
    end do
    index_type = 0
    if (node(before)%kind == e_typed) call find_typed(before, index_type)
    call open_block()
    call set_index(name, index_type)
    node(before)%next = 0                            ! only the values
    if (type < 0) then                               ! of input or output, each with its own type
      call find_items(a)
    else
      call find_values(a, type, has_type)
    end if
    node(before)%next = name
    call leave_scope()
  end subroutine find_implied_do

  recursive subroutine find_items(first)             ! of input or output
    integer, intent(in) :: first
    integer :: a, type
    a = first
    do while (a > 0)
      if (node(a)%kind == e_implied_do) then
        type = -1
        call find_implied_do(a, type, .true.)
      else if (node(a)%kind /= e_typed) then
        call find_types(a)
      end if
      a = node(a)%next
    end do
  end subroutine find_items

  subroutine set_index(n, given)                     ! the index of a loop that is known only there. given: its type, 0: none
    integer, intent(in) :: n, given
    integer :: name, s, type, old
    name = token(node(n)%token)%value
    type = given
    if (type == 0) then
      old = find(name)
      if (old > 0) then
        if (symbol(old)%kind == s_variable) type = symbol(old)%type
        if (symbol(old)%kind == s_unknown) type = t_integer
      end if
      if (type == 0) type = usual_type(unit_scope(current_scope), name)
      if (type == 0) call reject(node(n)%token, 'not declared')
    end if
    if (types(type)%base == b_unknown) type = t_integer
    if (types(type)%base /= b_integer) call reject(node(n)%token, 'needs an integer')
    call enter(name, s_variable, node(n)%token, s)
    symbol(s)%type = type
    symbol(s)%is_fixed = .true.
    node(n)%symbol = s
    call set_type(n, type, 0)
  end subroutine set_index

  ! t(a, b = 1): the components in their order, those of the extended type first
  recursive subroutine find_structure(n, type)
    integer, intent(in) :: n, type                   ! symbol
    integer :: a, value, count, number, i, s, generic
    integer :: component(1000)
    logical :: is_given(1000)
    call limit(node(n)%token, 'values of derived types not supported')
    a = node(n)%child
    generic = symbol(type)%generic
    if (generic > 0) then
      call find_actuals(n)
      call choose_specific(generic, n, 0, 0, s)
      if (s > 0) then
        node(n)%kind = e_call
        node(n)%symbol = s
        call set_result(n, s)
        return
      end if
    end if
    if (symbol(type)%is_abstract) call reject(node(n)%token, 'an abstract type has no values')
    if (symbol(type)%is_incomplete) then
      if (generic == 0) call find_actuals(n)
      node(n)%kind = e_structure
      node(n)%symbol = type
      call set_type(n, symbol(type)%type, 0)
      return
    end if
    count = 0
    call list_components(type, component, count)
    do i = 1, count
      is_given(i) = .false.
    end do
    number = 0
    a = node(a)%next
    do while (a > 0)
      value = a
      if (node(a)%kind == e_named) then
        value = node(a)%child
        s = find_component(type, token(node(a)%token)%value)
        if (s == 0) call reject(node(a)%token, 'no component of this type')
        do i = 1, count
          if (component(i) == s .or. symbol(component(i))%scope == symbol(max(symbol(s)%parent, 1))%inner) is_given(i) = .true.
          if (component(i) == s) number = i
        end do
      else
        number = number + 1
        if (number > count) then
          if (symbol(type)%is_fixed) exit             ! a number of an enumeration
          call reject(node(a)%token, 'too many values')
        end if
        s = 0
        if (number == 1) call find_parent_value(value, symbol(type)%parent, s)
        if (s > 0) then                              ! t(parent(1, 2), 3)
          call find_types(value)
          do i = 1, count
            if (is_component_of(component(i), s)) then
              is_given(i) = .true.
              number = i
            end if
          end do
          a = node(a)%next
          cycle
        end if
        s = component(number)
        is_given(number) = .true.
      end if
      call find_component_value(value, s)
      a = node(a)%next
    end do
    if (symbol(type)%is_fixed .and. a > 0) call find_types(a)
    do i = 1, count
      if (.not. is_given(i) .and. .not. has_start(component(i))) call reject(node(n)%token, 'component missing')
    end do
    node(n)%kind = e_structure
    node(n)%symbol = type
    call set_type(n, symbol(type)%type, 0)
  end subroutine find_structure

  recursive function has_start(s) result(answer)     ! a component that needs no value
    integer, intent(in) :: s
    logical :: answer
    integer :: e, type
    answer = symbol(s)%start > 0 .or. symbol(s)%is_allocatable
    if (answer .or. symbol(s)%is_procedure .or. symbol(s)%is_pointer) return
    if (types(symbol(s)%type)%base == b_unknown) answer = .true.
    if (types(symbol(s)%type)%base /= b_derived) return
    type = types(symbol(s)%type)%symbol
    e = scope(symbol(type)%inner)%first
    answer = .true.
    do while (e > 0 .and. answer)
      if (symbol(entry(e)%symbol)%kind == s_component) answer = has_start(entry(e)%symbol)
      e = entry(e)%next
    end do
  end function has_start

  function is_component_of(s, type) result(answer)   ! or of one that it extends
    integer, intent(in) :: s, type
    logical :: answer
    integer :: t
    answer = .false.
    t = type
    do while (t > 0 .and. .not. answer)
      answer = symbol(s)%scope == symbol(t)%inner
      t = symbol(t)%parent
    end do
  end function is_component_of

  subroutine find_parent_value(n, parent, type)      ! the type of parent(...) or of a name, if a type extends it
    integer, intent(in) :: n, parent
    integer, intent(out) :: type
    integer :: name, s
    type = 0
    name = n
    if (node(n)%kind == e_arguments) name = node(n)%child
    if (node(name)%kind /= e_name) return
    s = find(token(node(name)%token)%value)
    if (s == 0) return
    if (node(n)%kind == e_arguments) type = s
    if (node(n)%kind == e_name .and. symbol(s)%type > 0) type = types(symbol(s)%type)%symbol
    if (type == 0) return
    if (.not. is_extension(parent, type)) type = 0
  end subroutine find_parent_value

  recursive subroutine list_components(type, list, count)
    integer, intent(in) :: type
    integer, intent(inout) :: list(:)
    integer, intent(inout) :: count
    integer :: e
    if (symbol(type)%parent > 0) call list_components(symbol(type)%parent, list, count)
    e = scope(symbol(type)%inner)%first
    do while (e > 0)
      if (symbol(entry(e)%symbol)%kind == s_component .and. symbol(entry(e)%symbol)%parent == 0) then
        if (count == size(list)) call reject(symbol(type)%token, 'too many components')
        count = count + 1
        list(count) = entry(e)%symbol
      end if
      e = entry(e)%next
    end do
  end subroutine list_components

  recursive subroutine find_component_value(n, s)
    integer, intent(in) :: n, s
    if (symbol(s)%is_procedure) then
      call find_actual(n)
      if (types(node(n)%type)%base /= b_procedure .and. types(node(n)%type)%base /= b_nothing) &
        call reject(node(n)%token, 'needs a procedure')
      return
    end if
    call find_types(n)
    if (types(node(n)%type)%base == b_nothing) then
      if (.not. (symbol(s)%is_pointer .or. symbol(s)%is_allocatable)) call reject(node(n)%token, 'no pointer')
      return
    end if
    if (.not. can_convert(node(n)%type, symbol(s)%type)) call reject(node(n)%token, 'the component has another type')
    if (node(n)%rank /= symbol(s)%rank .and. (node(n)%rank > 0 .or. symbol(s)%is_pointer .or. symbol(s)%is_allocatable)) &
      call reject(node(n)%token, 'the component has another rank')
  end subroutine find_component_value

  function can_convert(from, to) result(answer)      ! by an assignment that the language defines
    integer, intent(in) :: from, to
    logical :: answer
    integer :: a, b
    a = types(from)%base
    b = types(to)%base
    answer = .false.
    if (a <= b_complex .and. b <= b_complex) answer = .true.
    if (a == b .and. (a == b_logical .or. a == b_character)) answer = .true.
    if (b == b_any .or. a == b_unknown .or. b == b_unknown) answer = .true.
    if (a == b_derived .and. b == b_derived) answer = types_fit(from, to)
  end function can_convert

  ! ------ Members and arguments

  subroutine find_member(n, a, has_index)            ! has_index: a%b(...), whose node takes the rank of a
    integer, intent(in) :: n, a
    logical, intent(in) :: has_index
    integer :: s, base, name, type
    base = types(node(a)%type)%base
    name = token(node(node(a)%next)%token)%value
    node(n)%symbol = 0
    if (base == b_unknown) then
      call set_type(n, t_unknown, 0)
      return
    end if
    if (.not. is_limited .and. base /= b_derived) then
      type = 0
      if (name == n_kind) type = t_integer
      if (name == n_len .and. base == b_character) type = t_integer
      if ((name == n_re .or. name == n_im) .and. base == b_complex) call get_type(b_real, types(node(a)%type)%kind, 0, 0, type)
      if (type > 0) then
        call set_type(n, type, 0)
        if (name == n_re .or. name == n_im) node(n)%rank = node(a)%rank
        return
      end if
    end if
    if (base /= b_derived) call reject(node(n)%token, 'no derived type')
    if (symbol(types(node(a)%type)%symbol)%inner == 0) call reject(node(n)%token, 'the type is not known here')
    s = find_component(types(node(a)%type)%symbol, name)
    if (s == 0) then
      if (is_open_type(types(node(a)%type)%symbol) .or. is_lost(name)) then
        call set_type(n, t_unknown, 0)
        return
      end if
      call reject(node(node(a)%next)%token, 'no component of this type')
    end if
    if (is_hidden(types(node(a)%type)%symbol, name)) call reject(node(node(a)%next)%token, 'private in its module')
    node(n)%symbol = s
    if (symbol(s)%is_procedure .or. symbol(s)%kind == s_binding .or. symbol(s)%kind == s_generic) then
      call set_type(n, t_procedure, 0)
      return
    end if
    if (node(a)%rank /= 0) call limit(node(n)%token, 'component of a whole array not supported')
    if (node(a)%rank /= 0 .and. symbol(s)%rank /= 0 .and. .not. has_index) call reject(node(n)%token, 'an array of arrays')
    if (node(a)%rank /= 0 .and. (symbol(s)%is_allocatable .or. symbol(s)%is_pointer)) &
      call reject(node(node(a)%next)%token, 'an allocatable component or pointer of a whole array')
    call set_type(n, symbol(s)%type, symbol(s)%rank)
    if (symbol(s)%rank == 0) node(n)%rank = node(a)%rank
  end subroutine find_member

  function is_open_type(type) result(answer)         ! it extends something unknown
    integer, intent(in) :: type
    logical :: answer
    integer :: t
    t = type
    answer = .false.
    do while (t > 0 .and. .not. answer)
      answer = symbol(t)%is_incomplete
      t = symbol(t)%parent
    end do
  end function is_open_type

  recursive subroutine find_unknown_call(n)          ! or elements of an array
    integer, intent(in) :: n
    integer :: a
    a = node(node(n)%child)%next
    do while (a > 0)
      if (node(a)%kind == e_section) then
        call find_bounds(a)
      else if (node(a)%kind == e_named) then
        call find_actual((node(a)%child))
      else if (node(a)%kind /= e_empty .and. node(a)%kind /= e_alternate) then
        call find_actual(a)
      end if
      a = node(a)%next
    end do
    node(n)%kind = e_call
    node(n)%symbol = node(node(n)%child)%symbol
    call set_type(n, t_unknown, 0)
  end subroutine find_unknown_call

  recursive subroutine find_arguments(n)
    integer, intent(in) :: n
    integer :: a, s, inner
    a = node(n)%child
    if (node(a)%kind == e_arguments .and. .not. is_limited) then ! t(4)(1, 2): type with parameters
      inner = node(a)%child
      if (node(inner)%kind == e_name) then
        s = find(token(node(inner)%token)%value)
        if (s > 0) then
          if (symbol(s)%kind == s_type) then
            node(a)%kind = e_name
            node(a)%child = 0
            node(a)%token = node(inner)%token
          end if
        end if
      end if
    end if
    if (node(a)%kind == e_name) then
      s = find(token(node(a)%token)%value)
      if (s == 0) call use_undeclared(token(node(a)%token)%value, node(a)%token, s_function, s)
      if (symbol(s)%kind == s_type) then
        call find_structure(n, s)
        return
      end if
      if (symbol(s)%kind == s_variable .and. .not. is_limited) call make_function(n, s)
      node(a)%symbol = s
      if (symbol(s)%kind == s_unknown) then
        call find_unknown_call(n)
        return
      end if
      if (is_procedure_value(a)) then
        call find_call(n, .false.)
        return
      end if
    end if
    if (node(a)%kind == e_member) then
      call find_types((node(a)%child))
      call find_member(a, node(a)%child, .true.)
    else
      call find_types(a)
    end if
    if (is_unknown(a)) then
      call find_unknown_call(n)
    else if (types(node(a)%type)%base == b_procedure) then
      call find_call(n, .false.)
    else if (node(a)%rank /= 0 .and. .not. is_part(a) .and. .not. is_text_of_array(a)) then
      call find_index(n, a)
    else if (types(node(a)%type)%base == b_character) then
      call find_substring(n, a)
    else
      call reject(node(a)%token, 'no array or function')
    end if
  end subroutine find_arguments

  function is_text_of_array(a) result(answer)        ! array%text(1:2)
    integer, intent(in) :: a
    logical :: answer
    answer = .false.
    if (node(a)%kind /= e_member .or. types(node(a)%type)%base /= b_character) return
    if (node(a)%symbol > 0) answer = symbol(node(a)%symbol)%rank == 0
  end function is_text_of_array

  function is_part(a) result(answer)                 ! a(:)(1:2): the second one means the texts
    integer, intent(in) :: a
    logical :: answer
    integer :: n
    n = a
    if (node(n)%kind == e_images) n = node(n)%child
    answer = node(n)%kind == e_part .or. node(n)%kind == e_element
  end function is_part

  ! real :: f with f(x) and without dimension: f is a function. An intrinsic one, if it has this name
  subroutine make_function(n, s)
    integer, intent(in) :: n
    integer, intent(inout) :: s
    integer :: first
    if (symbol(s)%rank /= 0 .or. symbol(s)%is_procedure .or. symbol(s)%is_fixed .or. symbol(s)%is_allocatable .or. &
        symbol(s)%is_pointer .or. symbol(s)%is_saved .and. symbol(s)%start > 0) return
    first = node(node(n)%child)%next
    if (first > 0 .and. symbol(s)%type > 0) then
      if (node(first)%kind == e_section .and. types(symbol(s)%type)%base == b_character) return
    end if
    if (is_result(s)) return
    if (symbol(s)%type == 0) call set_usual_type(s, node(n)%token)
    if (types(symbol(s)%type)%base == b_unknown) return
    if (symbol(s)%argument == 0 .and. intrinsic_named(symbol(s)%name) > 0) then
      s = intrinsic_named(symbol(s)%name)
      return
    end if
    symbol(s)%kind = s_function
    symbol(s)%is_external = .true.
  end subroutine make_function

  function is_result(s) result(answer)               ! the variable of a function
    integer, intent(in) :: s
    logical :: answer
    integer :: owner
    answer = .false.
    owner = scope(symbol(s)%scope)%owner
    if (owner > 0) answer = symbol(owner)%result == s
  end function is_result

  recursive subroutine find_index(n, a)
    integer, intent(in) :: n, a
    integer :: i, count, rank
    logical :: has_unknown_index
    has_unknown_index = .false.
    count = 0
    rank = 0
    node(n)%kind = e_element
    i = node(a)%next
    do while (i > 0)
      count = count + 1
      if (node(i)%kind == e_section) then
        node(n)%kind = e_part
        rank = rank + 1
        call find_bounds(i)
      else if (node(i)%kind == e_empty .or. node(i)%kind == e_alternate .or. node(i)%kind == e_named) then
        call reject(node(i)%token, 'no index')
      else
        call find_types(i)
        if (is_unknown(i)) has_unknown_index = .true.
        if ((types(node(i)%type)%base /= b_integer .and. .not. is_unknown(i) .and. &
          .not. (is_extended .and. types(node(i)%type)%base == b_real)) .or. node(i)%rank > 1 .or. &
          (is_limited .and. node(i)%rank > 0)) &
          call reject(node(i)%token, 'needs an integer')
        if (node(i)%rank == 1) then
          node(n)%kind = e_part
          rank = rank + 1
        end if
      end if
      i = node(i)%next
    end do
    if (node(a)%rank == any_rank) call reject(node(a)%token, 'the rank is not known')
    if (count /= node(a)%rank) call reject(node(n)%token, 'wrong number of indices')
    node(n)%symbol = node(a)%symbol
    if (node(a)%kind == e_member) then
      if (node(node(a)%child)%rank > 0 .and. rank > 0) call reject(node(n)%token, 'an array of arrays')
      rank = max(rank, node(node(a)%child)%rank)
    end if
    call set_type(n, node(a)%type, rank)
    if (has_unknown_index) call set_type(n, t_unknown, 0)      ! perhaps an array
  end subroutine find_index

  recursive subroutine find_bounds(n)
    integer, intent(in) :: n
    integer :: i
    if (part(n, 3) > 0) call limit(node(n)%token, 'step not supported')
    i = node(n)%child
    do while (i > 0)
      if (node(i)%kind /= e_empty) then
        call find_types(i)
        call need_scalar(i, b_integer)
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
    if (node(a)%kind == e_literal) call limit(node(n)%token, 'part of a constant not supported')
    i = node(a)%next
    if (i == 0) call reject(node(n)%token, 'needs a range')
    if (node(i)%kind /= e_section .or. node(i)%next > 0 .or. part(i, 3) > 0) call reject(node(n)%token, 'needs a range')
    call find_bounds(i)
    node(n)%kind = e_substring
    first = part(i, 1)
    last = part(i, 2)
    type = 0
    if (node(first)%kind /= e_empty .and. node(last)%kind /= e_empty) then
      if (same_values(first, last)) call get_type(b_character, types(node(a)%type)%kind, 1, 0, type)
    end if
    if (type == 0) then                              ! constant bounds give a constant length
      low = 1
      high = types(node(a)%type)%length
      is_known = .true.
      both = high >= 0
      if (node(first)%kind /= e_empty) call find_value(first, low, is_known)
      if (node(last)%kind /= e_empty) call find_value(last, high, both)
      if (is_known .and. both) then
        call get_type(b_character, types(node(a)%type)%kind, int(max(high - low + 1, 0_int64)), 0, type)
      else
        call get_type(b_character, types(node(a)%type)%kind, l_unknown, 0, type)
      end if
    end if
    call set_type(n, type, node(a)%rank)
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

  recursive subroutine find_images(n, a)             ! a[2], a[2, team = t]
    integer, intent(in) :: n, a
    integer :: i
    call limit(node(n)%token, 'images not supported')
    call find_types(a)
    i = node(a)%next
    do while (i > 0)
      if (node(i)%kind == e_named) then
        call find_types((node(i)%child))
      else if (node(i)%kind /= e_alternate) then
        call find_types(i)
        call need_scalar(i, b_integer)
      end if
      i = node(i)%next
    end do
    node(n)%symbol = node(a)%symbol
    call set_type(n, node(a)%type, node(a)%rank)
  end subroutine find_images

  ! ------ Calls

  ! The procedure is known from the first part, or its name is looked for. A subroutine has the type 0
  recursive subroutine find_call(n, is_statement)
    integer, intent(in) :: n
    logical, intent(in) :: is_statement
    integer :: a, s, object, type, name, generic
    logical :: is_misused
    a = node(n)%child
    object = 0
    type = 0
    if (node(a)%kind == e_member) then
      if (node(a)%symbol == 0 .and. .not. is_unknown(a)) call find_types(a)
      if (is_unknown(a)) then
        call find_unknown_call(n)
        if (is_statement) node(n)%type = 0
        return
      end if
      if (.not. is_procedure_value(a) .and. symbol(node(a)%symbol)%kind /= s_binding) call reject(node(a)%token, 'no procedure')
      object = node(a)%child
      type = types(node(object)%type)%symbol
    else if (node(a)%kind /= e_name) then
      call reject(node(a)%token, 'no procedure')
    else
      name = token(node(a)%token)%value
      if (node(a)%symbol == 0) node(a)%symbol = find(name)
      if (node(a)%symbol == 0) call use_undeclared(name, node(a)%token, s_subroutine, node(a)%symbol)
    end if
    s = node(a)%symbol
    if (symbol(s)%kind == s_unknown) then
      call find_unknown_call(n)
      if (is_statement) node(n)%type = 0
      return
    end if
    if (symbol(s)%kind == s_variable .and. is_statement .and. .not. symbol(s)%is_procedure .and. symbol(s)%argument > 0 .and. &
        symbol(s)%is_undeclared) call make_subroutine(s)
    if (symbol(s)%kind == s_intrinsic) then
      is_misused = is_statement
      if (intrinsic(int(symbol(s)%value))%result == x_nothing) is_misused = .not. is_statement
      if (is_misused .and. sees_unknown()) then      ! perhaps another procedure
        call find_unknown_call(n)
        if (is_statement) node(n)%type = 0
        return
      end if
      if (is_misused .and. .not. is_statement) call reject(node(n)%token, 'a subroutine has no value')
      call find_intrinsic(n, s)
      return
    end if
    if (symbol(s)%kind == s_generic) then
      call find_actuals(n)
      generic = s
      call choose_visible(generic, n, object, type, s)
      if (s == 0) then
        s = node(a)%symbol
        if (symbol(s)%is_incomplete .or. sees_unknown()) then
          call find_unknown_call(n)
          if (is_statement) node(n)%type = 0
          return
        end if
        if (object == 0 .and. intrinsic_named(symbol(s)%name) > 0) then
          node(a)%symbol = intrinsic_named(symbol(s)%name)
          call find_intrinsic(n, (node(a)%symbol))
          return
        end if
        call reject(node(a)%token, 'no procedure of this name fits')
      end if
      if (symbol(s)%kind == s_unknown) then
        call find_unknown_call(n)
        if (is_statement) node(n)%type = 0
        return
      end if
    else
      if (.not. is_procedure_kind(s) .and. .not. symbol(s)%is_procedure .and. symbol(s)%kind /= s_binding) &
        call reject(node(a)%token, 'no procedure')
      call find_actuals(n)
      call check_call(n, s, object)
    end if
    node(n)%kind = e_call
    node(n)%symbol = s
    call set_result(n, s)
    call need_pure(s, node(a)%token)
    if (is_unknown(n) .and. is_statement) node(n)%type = 0
    if (node(n)%type == 0 .and. .not. is_statement) call find_unknown_result(n, s)
  end subroutine find_call

  subroutine choose_visible(generic, n, object, type, s)         ! also among the procedures with this name around the scope
    integer, intent(in) :: generic, n, object, type
    integer, intent(out) :: s
    integer :: g
    g = generic
    s = 0
    do while (g > 0 .and. s == 0)
      call choose_specific(g, n, object, type, s)
      if (type > 0) return
      g = find_behind(symbol(generic)%name, g)
      if (g > 0) then
        if (symbol(g)%kind /= s_generic) g = 0
      end if
    end do
  end subroutine choose_visible

  subroutine make_subroutine(s)                      ! a dummy argument without a declaration that is called
    integer, intent(in) :: s
    symbol(s)%kind = s_subroutine
    symbol(s)%type = 0
    symbol(s)%is_external = .true.
  end subroutine make_subroutine

  function has_unknown_target(s) result(answer)      ! procedure(f), pointer :: p with f from an unknown module
    integer, intent(in) :: s
    logical :: answer
    integer :: place, target
    answer = .false.
    if (symbol(s)%target == 0) return
    place = symbol(s)%scope
    if (symbol(s)%kind == s_binding .or. symbol(s)%kind == s_component) place = scope(place)%outer
    target = procedure_named(place, symbol(s)%target)
    answer = target == 0 .and. sees_unknown()
    if (target > 0) answer = symbol(target)%kind == s_unknown
  end function has_unknown_target

  subroutine check_call(n, s, object)
    integer, intent(in) :: n, s, object
    integer :: procedure, actual
    logical :: fits
    procedure = interface_of(s)
    if (procedure == 0) then
      if (.not. has_unknown_target(s)) call reject(node(n)%token, 'the interface is not known')
      return
    end if
    if (symbol(procedure)%kind == s_intrinsic) return
    call check_arguments(n, s, object, .false., fits)
    if (symbol(procedure)%arguments >= 0) return
    actual = node(node(n)%child)%next
    if (.not. is_limited) then
      do while (actual > 0)
        if (node(actual)%kind == e_named) call reject(node(actual)%token, 'the interface has to be known for this')
        if (node(actual)%type > 0) then
          if (types(node(actual)%type)%is_class .or. types(node(actual)%type)%base == b_any) &
            call reject(node(actual)%token, 'class needs a procedure with a known interface')
        end if
        actual = node(actual)%next
      end do
      return
    end if
    do while (actual > 0)
      if (types(node(actual)%type)%base /= b_integer .or. node(actual)%rank > 0) &
        call reject(node(actual)%token, 'needs a procedure with a known interface')
      actual = node(actual)%next
    end do
  end subroutine check_call

  function has_unknown_element(n) result(answer)     ! of an array in brackets
    integer, intent(in) :: n
    logical :: answer
    integer :: a
    answer = .false.
    a = node(n)%child
    do while (a > 0 .and. .not. answer)
      answer = is_unknown(a)
      a = node(a)%next
    end do
  end function has_unknown_element

  function has_unknown_argument(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    integer :: a
    answer = .false.
    a = node(node(n)%child)%next
    do while (a > 0 .and. .not. answer)
      answer = is_unknown(a)
      a = node(a)%next
    end do
  end function has_unknown_argument

  subroutine set_result(n, s)                        ! elements of arrays give an array
    integer, intent(in) :: n, s
    integer :: procedure, rank, actual, a
    procedure = interface_of(s)
    if (procedure == 0) then
      if (has_unknown_target(s)) call set_type(n, t_unknown, 0)
      return
    end if
    rank = symbol(procedure)%rank
    if (symbol(procedure)%is_elemental) then
      if (has_unknown_argument(n) .and. symbol(procedure)%type > 0) then
        call set_type(n, t_unknown, 0)               ! perhaps an array
        return
      end if
      a = node(n)%child
      if (node(a)%kind == e_member) rank = node(node(a)%child)%rank
      actual = node(a)%next
      do while (actual > 0)
        a = actual
        if (node(a)%kind == e_named) a = node(a)%child
        if (node(a)%rank > 0 .and. rank > 0 .and. node(a)%rank /= rank) call reject(node(a)%token, 'the arrays do not fit together')
        rank = max(rank, node(a)%rank)
        actual = node(actual)%next
      end do
    end if
    call set_type(n, symbol(procedure)%type, rank)
  end subroutine set_result

  subroutine find_unknown_result(n, s)               ! external :: f, f(x)
    integer, intent(in) :: n, s
    integer :: procedure
    procedure = interface_of(s)
    if (procedure > 0) then
      if (symbol(procedure)%kind == s_intrinsic) then
        call set_type(n, t_real, 0)
        if (node(node(n)%child)%next > 0) node(n)%rank = node(node(node(n)%child)%next)%rank
        return
      end if
      if (symbol(procedure)%arguments < 0 .and. .not. is_limited) then
        symbol(procedure)%type = usual_type(unit_scope(symbol(procedure)%scope), symbol(procedure)%name)
        symbol(procedure)%kind = s_function
      end if
      node(n)%type = symbol(procedure)%type
    end if
    if (node(n)%type == 0) call reject(node(n)%token, 'has no value')
  end subroutine find_unknown_result

  recursive subroutine find_actuals(n)
    integer, intent(in) :: n
    integer :: actual
    actual = node(node(n)%child)%next
    do while (actual > 0)
      if (node(actual)%kind == e_named) then
        call limit(node(actual)%token, 'names of arguments not supported')
        call find_actual((node(actual)%child))
        call set_type(actual, node(node(actual)%child)%type, node(node(actual)%child)%rank)
      else if (node(actual)%kind == e_alternate) then
        call limit(node(actual)%token, 'not supported')
      else
        call find_actual(actual)
      end if
      actual = node(actual)%next
    end do
  end subroutine find_actuals

  recursive subroutine find_actual(n)                ! a value, a variable or the name of a procedure
    integer, intent(in) :: n
    integer :: s
    if (node(n)%kind == e_name .and. .not. is_limited) then
      s = find(token(node(n)%token)%value)
      if (s > 0) then
        node(n)%symbol = s
        if (is_procedure_value(n)) then
          call set_type(n, t_procedure, 0)
          return
        end if
      end if
    end if
    call find_types(n)
  end subroutine find_actual

  ! ------ Intrinsic procedures

  recursive subroutine find_intrinsic(n, s)
    integer, intent(in) :: n, s
    integer :: number, a, first, count, place, i
    integer :: slot(12)
    number = int(symbol(s)%value)
    node(n)%kind = e_intrinsic
    node(n)%symbol = number
    call find_actuals(n)
    if (has_unknown_argument(n)) then
      call set_type(n, t_unknown, 0)
      if (intrinsic(number)%result == x_nothing) node(n)%type = 0
      return
    end if
    first = node(node(n)%child)%next
    do i = 1, size(slot)
      slot(i) = 0
    end do
    count = 0
    a = first
    do while (a > 0)
      count = count + 1
      if (count > intrinsic(number)%most) call reject(node(n)%token, 'wrong number of arguments')
      place = count
      if (node(a)%kind == e_named) place = place_of_name(number, token(node(a)%token)%value)
      if (place == 0) call reject(node(a)%token, 'no argument with this name')
      if (place < intrinsic(number)%count .and. (types(node(a)%type)%base == b_logical .or. node(a)%type == t_team)) then      ! sum(a, mask)
        if (argument(intrinsic(number)%first + place - 1)%name == n_dim) place = place + 1
      end if
      if (place <= intrinsic(number)%count) then
        if (slot(place) > 0) call reject(node(a)%token, 'argument given twice')
        slot(place) = a
        if (node(a)%kind == e_named) slot(place) = node(a)%child
        call check_intrinsic_argument(number, slot(place), place, first)
      else
        call check_intrinsic_argument(number, a, intrinsic(number)%count, first)
      end if
      a = node(a)%next
    end do
    do i = 1, intrinsic(number)%count
      if (slot(i) == 0 .and. .not. argument(intrinsic(number)%first + i - 1)%is_optional) &
        call reject(node(n)%token, 'wrong number of arguments')
    end do
    if (is_limited) call check_core(n, number, count, slot(1))
    if (number == i_allocated .or. number == i_move_alloc) call find_object(slot(1))
    if (number == i_move_alloc) call find_object(slot(2))
    if (intrinsic(number)%class == c_impure) then
      if (is_in_pure(0) .or. concurrent_loops > 0) call reject(node(n)%token, 'the procedure has to be pure here')
    end if
    if (number == i_size) then
      if (node(slot(1))%rank == 0) call reject(node(slot(1))%token, 'no array')
    end if
    call set_intrinsic_result(n, s, number, slot)
  end subroutine find_intrinsic

  function place_of_name(number, name) result(place)
    integer, intent(in) :: number, name
    integer :: place, i
    place = 0
    do i = 1, intrinsic(number)%count
      if (argument(intrinsic(number)%first + i - 1)%name == name) place = i
    end do
    if (number == i_allocated .and. name == n_scalar) place = 1
  end function place_of_name

  subroutine check_intrinsic_argument(number, a, place, first)
    integer, intent(in) :: number, a, place, first
    integer :: row, base, wanted, start
    row = intrinsic(number)%first + place - 1
    base = types(node(a)%type)%base
    if (argument(row)%bases > 0) then
      if (iand(ishft(argument(row)%bases, -base), 1) == 0) then
        if (argument(row)%bases == 2) call reject(node(a)%token, 'needs an integer')
        if (argument(row)%bases == 32) call reject(node(a)%token, 'needs a text')
        call reject(node(a)%token, 'argument has the wrong type')
      end if
    else
      start = first
      if (node(first)%kind == e_named) start = node(first)%child
      if (is_extended .and. base <= b_real .and. base == types(node(start)%type)%base) then
        ! kinds can differ
      else if (.not. types_fit(node(a)%type, node(start)%type) .and. base /= b_nothing) then
        call reject(node(a)%token, 'other type than the first argument')
      end if
    end if
    wanted = argument(row)%want
    if (wanted == want_scalar .and. node(a)%rank > 0) call reject(node(a)%token, 'needs one value')
    if (wanted == want_array .and. node(a)%rank == 0) call reject(node(a)%token, 'needs an array')
    if (wanted == want_vector .and. node(a)%rank /= 1) call reject(node(a)%token, 'needs an array with one dimension')
  end subroutine check_intrinsic_argument

  subroutine check_core(n, number, count, first)     ! the forms that Core has
    integer, intent(in) :: n, number, count, first
    integer :: base, most
    base = types(node(first)%type)%base
    most = intrinsic(number)%most
    if (number == i_index .or. number == i_move_alloc .or. number == i_int) most = 2
    if (number >= i_ichar .and. number <= i_size .and. number /= i_index) most = 1
    if (count > most) call reject(node(n)%token, 'wrong number of arguments')
    if (number <= i_int .or. number == i_achar) then
      if (base /= b_integer .or. node(first)%rank > 0) call reject(node(first)%token, 'needs an integer')
    end if
    if (number == i_ichar) then
      if (types(node(first)%type)%length /= 1 .and. types(node(first)%type)%length /= l_unknown) &
        call reject(node(first)%token, 'needs one character')
    end if
  end subroutine check_core

  subroutine set_intrinsic_result(n, s, number, slot)
    integer, intent(in) :: n, s, number
    integer, intent(in) :: slot(:)
    integer :: type, rank, kind, first, i
    first = slot(1)
    kind = 0
    do i = 1, intrinsic(number)%count
      if (argument(intrinsic(number)%first + i - 1)%name == n_kind .and. slot(i) > 0) call find_kind(slot(i), kind)
    end do
    type = 0
    if (first > 0) type = node(first)%type
    select case (intrinsic(number)%result)
    case (x_first)
      if (first > 0 .and. types(max(type, 1))%base == b_typeless .and. slot(2) > 0) type = node(slot(2))%type
    case (x_integer, x_kind)
      call get_kind_of(b_integer, 4, kind, type)
      if (number == i_c_sizeof) call get_type(b_integer, 8, 0, 0, type)
    case (x_real)
      call get_kind_of(b_real, 4, kind, type)
    case (x_real_first)
      i = 4
      if (types(type)%base == b_complex) i = types(type)%kind
      call get_kind_of(b_real, i, kind, type)
    case (x_round)
      i = types(type)%kind
      call get_kind_of(b_real, i, kind, type)
    case (x_double)
      call get_type(b_real, 8, 0, 0, type)
    case (x_double_complex)
      call get_type(b_complex, 8, 0, 0, type)
    case (x_complex)
      call get_kind_of(b_complex, 4, kind, type)
    case (x_part)
      call make_real(type)
    case (x_absolute)
      if (types(type)%base == b_complex) call make_real(type)
    case (x_character)
      if (number == i_new_line) kind = types(type)%kind
      if (kind == 0) type = t_character
      if (kind > 0) call get_type(b_character, kind, 1, 0, type)
    case (x_logical)
      call get_kind_of(b_logical, 4, kind, type)
    case (x_text)
      kind = 1
      if (first > 0) kind = types(type)%kind
      call get_type(b_character, kind, l_unknown, 0, type)
    case (x_derived)
      type = symbol(s)%type
    case (x_nothing)
      type = 0
    case (x_special)
      call find_special_type(number, slot, type)
    end select
    rank = 0
    if (intrinsic(number)%class == c_elemental) call find_common_rank(n, rank)
    if (intrinsic(number)%class == c_reduction .or. intrinsic(number)%class == c_special) call find_rank(number, slot, type, rank)
    call set_type(n, type, rank)
  end subroutine set_intrinsic_result

  subroutine get_kind_of(base, usual, kind, type)
    integer, intent(in) :: base, usual, kind
    integer, intent(out) :: type
    if (kind == 0) call get_type(base, usual, 0, 0, type)
    if (kind > 0) call get_type(base, kind, 0, 0, type)
    if (kind < 0) call get_type(base, 0, 0, 0, type)
  end subroutine get_kind_of

  subroutine find_kind(n, kind)                      ! -1: a parameter of a type
    integer, intent(in) :: n
    integer, intent(out) :: kind
    integer(int64) :: value
    logical :: is_known
    call find_value(n, value, is_known)
    kind = -1
    if (is_known) kind = int(value)
    if (.not. is_known) then
      if (.not. is_constant_expression(n) .or. is_limited) call reject(node(n)%token, 'the kind has to be constant')
    end if
  end subroutine find_kind

  subroutine find_special_type(number, slot, type)
    integer, intent(in) :: number
    integer, intent(in) :: slot(:)
    integer, intent(inout) :: type
    integer :: a, b
    select case (intrinsic(number)%rule)
    case (i_matmul, i_dot_product)
      a = node(slot(1))%type
      b = node(slot(2))%type
      if ((types(a)%base == b_logical) .neqv. (types(b)%base == b_logical)) &
        call reject(node(slot(2))%token, 'the types do not fit together')
      if (types(a)%base /= b_logical) call join_types(a, b, type)
    case (i_transfer)
      type = node(slot(2))%type
      if (types(type)%length == l_assumed .or. types(type)%length == l_deferred) &
        call change_length(type, l_unknown)
    case (i_bessel)
      type = node(slot(2))%type
      if (slot(3) > 0) type = node(slot(3))%type
    case (i_null)
      type = t_nothing
      if (number /= i_null) type = t_team           ! get_team
    end select
  end subroutine find_special_type

  subroutine find_common_rank(n, rank)               ! of all arguments, for a procedure that works on elements
    integer, intent(in) :: n
    integer, intent(inout) :: rank
    integer :: a
    a = node(node(n)%child)%next
    do while (a > 0)
      if (node(a)%rank > 0) then
        call limit(node(a)%token, 'operations with arrays not supported')
        if (rank > 0 .and. node(a)%rank /= rank) call reject(node(a)%token, 'the arrays do not fit together')
        rank = node(a)%rank
      end if
      a = node(a)%next
    end do
  end subroutine find_common_rank

  subroutine find_rank(number, slot, type, rank)
    integer, intent(in) :: number
    integer, intent(inout) :: type
    integer, intent(in) :: slot(:)
    integer, intent(out) :: rank
    integer :: first, i, dim
    integer(int64) :: count
    first = 0
    if (slot(1) > 0) first = node(slot(1))%rank
    dim = 0
    do i = 1, intrinsic(number)%count
      if (argument(intrinsic(number)%first + i - 1)%name == n_dim) dim = slot(i)
    end do
    rank = first
    select case (intrinsic(number)%rule)
    case (i_shape)
      rank = 1
    case (i_lbound, i_ubound)
      if (first == 0 .and. slot(1) > 0) then
        rank = 1                                     ! cobounds, this_image
      else
        rank = 1
      end if
      if (dim > 0 .or. slot(1) == 0) rank = 0
      if (slot(1) > 0) then
        if (node(slot(1))%type == t_team) rank = 0
      end if
    case (i_matmul)
      rank = first + node(slot(2))%rank - 2
      if (rank < 1 .or. rank > 2) call reject(node(slot(1))%token, 'needs a matrix')
    case (i_dot_product)
      rank = 0
    case (i_reshape)
      call count_elements(slot(2), count)
      if (count < 0 .and. .not. sees_unknown() .and. .not. has_unknown_element(slot(2))) &
        call reject(node(slot(2))%token, 'the number of dimensions has to be constant')
      if (count < 0) type = t_unknown
      count = max(count, 0_int64)
      rank = int(count)
    case (i_spread)
      rank = first + 1
    case (i_pack)
      rank = 1
    case (i_unpack)
      rank = node(slot(2))%rank
    case (i_transpose)
      if (first /= 2) call reject(node(slot(1))%token, 'needs a matrix')
    case (i_maxloc, i_minloc, i_findloc)
      rank = 1
      if (dim > 0) rank = first - 1
    case (i_transfer)
      rank = 0
      if (slot(3) > 0 .or. node(slot(2))%rank > 0) rank = 1
    case (i_bessel)
      if (slot(3) > 0) then
        rank = 1
      else
        rank = max(first, node(slot(2))%rank)
      end if
    case (i_null)
    case default
      if (intrinsic(number)%class == c_reduction) then
        rank = 0
        if (dim > 0) rank = first - 1
      end if
    end select
  end subroutine find_rank

  recursive subroutine find_object(n)                ! an allocatable variable
    integer, intent(in) :: n
    call find_types(n)
    if (.not. can_be_allocated(n)) call reject(node(n)%token, 'not allocatable')
  end subroutine find_object

  ! ------ Checks

  subroutine need_type(n, base)                      ! one value, for texts also arrays
    integer, intent(in) :: n, base
    if (is_unknown(n)) return
    if (types(node(n)%type)%base /= base .or. node(n)%rank > 0) then
      if (base == b_integer) call reject(node(n)%token, 'needs an integer')
      if (base == b_logical) call reject(node(n)%token, 'needs a logical value')
      if (base == b_character .and. types(node(n)%type)%base /= base) call reject(node(n)%token, 'needs a text')
    end if
  end subroutine need_type

  subroutine need_scalar(n, base)
    integer, intent(in) :: n, base
    call need_type(n, base)
    if (node(n)%rank /= 0) call reject(node(n)%token, 'needs one value')
  end subroutine need_scalar

  subroutine get_constant(n, value)                  ! of an integer expression that has to be constant
    integer, intent(in) :: n
    integer(int64), intent(out) :: value
    logical :: is_known
    call find_types(n)
    call need_scalar(n, b_integer)
    call find_value(n, value, is_known)
    if (.not. is_known) call reject(node(n)%token, 'has to be constant')
  end subroutine get_constant

  ! ------ Types in the source

  subroutine get_kind(n, base, kind)                 ! 0: a parameter of a derived type
    integer, intent(in) :: n, base
    integer, intent(out) :: kind
    integer(int64) :: value
    logical :: is_known
    call find_types(n)
    call need_scalar(n, b_integer)
    call find_value(n, value, is_known)
    kind = 0
    if (.not. is_known) then
      if (is_limited .or. .not. is_constant_expression(n)) call reject(node(n)%token, 'has to be constant')
      return
    end if
    if (value > 0 .and. value < 1000) kind = int(value)
    if (.not. is_kind(base, kind)) call reject(node(n)%token, 'unknown kind')
  end subroutine get_kind

  recursive subroutine find_type(n, type)            ! in front of the names of a declaration
    integer, intent(in) :: n
    integer, intent(out) :: type
    integer :: child, kind, word, base, spec, behind
    child = node(n)%child
    word = token(node(n)%token)%value
    kind = 4
    found_length = 0
    select case (node(n)%kind)
    case (r_integer_type_spec)
      if (child > 0) then
        if (node(child)%kind == r_kind_selector) child = node(child)%child       ! integer*8 has the number alone
        call get_kind(child, b_integer, kind)
      end if
      call get_type(b_integer, kind, 0, 0, type)
    case (r_intrinsic_type_spec)
      if (word == w_character) then
        call find_text_type(child, type)
        return
      end if
      if (word /= w_logical .or. child > 0) call limit(node(n)%token, 'type not supported')
      base = b_logical
      if (word == w_real) base = b_real
      if (word == w_complex) base = b_complex
      if (word == w_integer) base = b_integer
      if (word == w_double) then
        base = b_real
        kind = 8
        if (token(node(n)%token + 1)%value == w_complex) base = b_complex
      end if
      if (child > 0) then
        if (node(child)%kind == r_kind_selector) child = node(child)%child
        call get_kind(child, base, kind)
        if (token(node(n)%token + 1)%value == symbol_code('*', ' ') .and. base == b_complex) kind = kind/2       ! complex*16
      end if
      call get_type(base, kind, 0, 0, type)
    case (r_char_length)                             ! character*8, a
      call find_text_type(n, type)
    case (r_declaration_type_spec)
      if (word /= w_type) call limit(node(n)%token, 'not supported')
      if (word == w_typeof .or. word == w_classof) then
        spec = nodes + 1
        call read_expression(node(n)%token + 2, behind)
        call find_types(spec)
        type = node(spec)%type
        if (types(type)%base == b_derived .and. word == w_typeof) type = symbol(types(type)%symbol)%type
        if (types(type)%base == b_derived .and. word == w_classof) call make_class(type)
        return
      end if
      if (child == 0) then                           ! class(*), type(*)
        if (word == w_class) call get_class(b_any, 0, type)
        if (word /= w_class) call get_type(b_any, 0, 0, 0, type)
        return
      end if
      call find_type(child, type)
      if (word == w_class .and. types(type)%base /= b_unknown) call make_class(type)
    case (r_derived_type_spec, r_enum_type_spec, r_enumeration_type_spec, 0)
      call find_derived_type(n, type)
    case default
      call reject(node(n)%token, 'type not supported')
    end select
  end subroutine find_type

  subroutine find_derived_type(n, type)
    integer, intent(in) :: n
    integer, intent(out) :: type
    integer :: s, child, value, place
    s = find(token(node(n)%token)%value)
    if (s == 0) then
      if (is_limited) call reject(node(n)%token, 'type not declared')
      if (is_gap(gap_name, token(node(n)%token)%place)) call lose_name(token(node(n)%token)%value)       ! one message is enough
      if (can_be_unknown(token(node(n)%token)%value)) then
        type = t_unknown
        return
      end if
      place = current_scope                          ! it can follow, for a pointer
      do while (symbol(max(scope(place)%owner, 1))%kind == s_type .and. scope(place)%owner > 0)
        place = scope(place)%outer
      end do
      call enter_at(place, token(node(n)%token)%value, s_type, node(n)%token, s)
      call get_type(b_derived, 0, 0, s, symbol(s)%type)
      symbol(s)%is_known = .true.                    ! used before its declaration
    end if
    if (symbol(s)%kind == s_generic) s = symbol(s)%generic
    if (s == 0) call reject(node(n)%token, 'no type')
    if (symbol(s)%kind == s_unknown) then
      type = t_unknown
      return
    end if
    if (symbol(s)%kind /= s_type) call reject(node(n)%token, 'no type')
    type = symbol(s)%type
    child = node(n)%child
    do while (child > 0)                             ! parameters
      if (node(child)%kind == r_type_param_spec) then
        value = node(child)%child
        do while (value > 0)
          if (node(value)%kind == r_type_param_value .and. node(value)%child > 0) call find_or_pend((node(value)%child))
          value = node(value)%next
        end do
      end if
      child = node(child)%next
    end do
  end subroutine find_derived_type

  subroutine find_or_pend(n)
    integer, intent(in) :: n
    if (names_are_known(n)) then
      call find_types(n)
      call need_scalar(n, b_integer)
    else
      call pend(n)
    end if
  end subroutine find_or_pend

  subroutine find_text_type(selector, type)          ! 0: no selector
    integer, intent(in) :: selector
    integer, intent(out) :: type
    integer :: child, length, kind
    length = 1
    kind = 1
    if (selector > 0) then
      if (node(selector)%kind == r_length_selector .or. node(selector)%kind == r_char_length) then
        call find_length(selector, length)
      else
        child = node(selector)%child
        if (node(selector)%kind /= r_char_selector) child = selector
        do while (child > 0)
          if (node(child)%kind == r_type_param_value .or. node(child)%kind == r_length_selector) then
            call find_length(child, length)
          else
            call limit(node(child)%token, 'kind of a text not supported')
            if (node(child)%kind == r_kind_selector) then
              call get_kind((node(child)%child), b_character, kind)
            else
              call get_kind(child, b_character, kind)
            end if
          end if
          child = node(child)%next
        end do
      end if
    end if
    call get_type(b_character, kind, length, 0, type)
  end subroutine find_text_type

  recursive subroutine find_length(n, length)        ! of a text
    integer, intent(in) :: n
    integer, intent(out) :: length
    integer(int64) :: value
    logical :: is_known
    select case (node(n)%kind)
    case (r_length_selector, r_char_length, r_char_selector)
      call find_length((node(n)%child), length)
    case (r_type_param_value)
      length = l_assumed
      found_length = 0
      if (node(n)%child > 0) then
        call find_length((node(n)%child), length)
      else if (token(node(n)%token)%value /= symbol_code('*', ' ')) then
        call limit(node(n)%token, 'length not supported')
        length = l_deferred
      end if
    case default
      if (is_limited) then
        call get_constant(n, value)
        length = int(max(value, 0_int64))
        return
      end if
      length = l_unknown
      found_length = n
      call find_or_pend(n)
      if (node(n)%type == 0) return
      call find_value(n, value, is_known)
      if (.not. is_known) return
      length = int(max(value, 0_int64))
      found_length = 0
    end select
  end subroutine find_length

end module expression_types
