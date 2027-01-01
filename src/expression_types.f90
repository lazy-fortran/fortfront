! The meaning of expressions: what each name is, type and rank of every part.
!
! node%symbol is the symbol for a name, a member and a call, the operator for e_unary and e_binary, and the number of an intrinsic
! procedure. A defined operator becomes a call. After find_types every expression is correct, so the compiler need not check it again.
module expression_types
  use, intrinsic :: iso_fortran_env, only: int64
  use references, only: is_hollerith
  use references, only: has_unknown_target
  use references, only: has_no_specific_name
  use array_sizes, only: count_dimension, find_bounds_of
  use constant_ranges, only: check_division, check_function_range
  use region_rules, only: check_thread_variable
  use references, only: is_on_other_image, convert_argument
  use symbols, only: intent_in
  use constraints, only: check_outer_call
  use outer_calls, only: note_call
  use names, only: enter_text
  use fortran_tokens, only: k_name, k_symbol, reads_structures, add_text, source_text, spelling, token, symbol_code, &
               k_integer, k_real, k_text, k_dotted, k_boz, &
               k_hollerith, gap_name, takes_any_boz, converts_texts, &
                            gap_values, is_gap, gaps, statement, statement_of, is_lost, lose_name
  use pointer_uses, only: note_use
  use messages, only: object_to
  use messages, only: need_standard, need_extension, reject, is_extended, reject_name, newest_standard, default_integer, &
    default_real, &
      default_double, real_of_4, real_of_8, &
    has_rule, rule_kinds, has_old_formats, complain, year_at, wraps_numbers, accepts_all
  use tree, only: node, nodes, new_node, e_name, e_literal, e_unary, e_binary, e_member, e_arguments, e_section, e_empty, &
                  e_named, e_passed_value, e_constructor, e_typed, e_implied_do, e_complex, e_choice, e_images, e_alternate, &
                      e_parentheses, &
                  e_element, e_part, e_substring, e_call, e_intrinsic, e_structure
  use expressions, only: read_expression, operator_at, w_not, op_power, op_add, op_subtract, op_join, op_equal, op_not_equal, &
                         op_greater_equal, op_and, op_or, op_equivalent, op_different, op_divide, &
                         op_defined
  use rule_numbers, only: r_type_spec, r_integer_type_spec, r_kind_selector, r_intrinsic_type_spec, r_char_length, &
                          r_declaration_type_spec, r_derived_type_spec, r_enum_type_spec, r_enumeration_type_spec, &
                          r_type_param_spec, r_type_param_value, r_length_selector, r_char_selector, r_component_part, &
                              r_component_decl, &
                          r_data_component_def_stmt, r_component_attr_spec, r_component_array_spec, r_component_initialization, &
                          r_explicit_shape_spec
  use syntax, only: read_rule
  use symbols, only: tell_types, global_scope, base_of
  use symbols, only: find_outward, is_unsigned, usual_type, usual_length, symbol, types, get_type, get_class, &
                     change_length, make_real, &
               make_class, &
               entry_behind, find, &
                     entry, scope, enter, enter_at, open_block, leave_scope, resume_scope, current_scope, unit_scope, s_module, &
                     s_program, is_procedure_kind, t_integer, t_logical, t_character, t_real, t_double, t_complex, &
                         t_typeless, t_nothing, &
                         t_procedure, &
                     b_integer, b_real, b_complex, b_logical, b_character, b_derived, b_any, b_typeless, b_nothing, b_procedure, &
                     l_unknown, l_assumed, l_deferred, s_variable, s_constant, s_component, s_subroutine, s_function, &
                     s_intrinsic, s_type, s_generic, s_operator, s_type_name, s_deferred, change_scope, s_binding, is_ambiguous, &
                         s_parameter, any_rank, b_unknown, enter_unknown, s_unknown, &
                     sees_unknown, can_be_unknown, t_unknown, open_scope, find_in, specific, add_specific, a_explicit
  use intrinsics, only: kinds_double, c_inquiry, i_iand, i_ior, i_ieor
  use value_checks, only: check_loops, check_values, check_shapes, is_function_statement
  use argument_rules, only: check_argument_rules
  use part_checks, only: check_part, check_value, check_range, check_whole, check_sizes
  use intrinsics, only: t_team, intrinsic, argument, x_first, x_integer, x_kind, x_character, x_logical, x_nothing, x_real, &
                        x_double, x_complex, x_part, x_absolute, x_special, x_derived, x_round, x_text, x_real_first, &
                        c_elemental, c_reduction, c_special, c_impure, c_subroutine, want_scalar, want_array, want_vector, &
                            i_index, i_achar, &
                        i_compiler_options, i_compiler_version, &
                        i_trim, i_repeat, i_ichar, i_size, i_allocated, i_move_alloc, i_lcobound, i_ucobound, i_coshape, &
                            i_this_image, &
                            i_no_images, i_shape, i_lbound, i_ubound, i_matmul, i_reshape, i_spread, &
                        i_char, i_pack, i_unpack, i_transpose, i_maxloc, i_minloc, i_findloc, i_transfer, i_dot_product, i_null, &
                        i_bessel, i_c_sizeof, i_new_line, i_int, x_double_complex, x_long, x_short, x_unsigned, i_bit_size, &
                            i_min, i_max, i_mod, i_modulo, i_dim, i_sign
  use constant_values, only: is_control, get_integer, text_length, find_value, filled_length, is_constant_expression
  use references, only: chosen_variant, needs_sure_fit
  use constant_values, only: find_number
  use exact_numbers, only: exact_number, c_infinite
  use array_sizes, only: count_elements, part, same_values, find_extent
  use generic_names, only: note_generic_call
  use specification_checks, only: check_entry_order
  use references, only: is_variable, operator_name, find_component, interface_of, result_of, choose_specific, check_arguments, &
               types_fit, takes_any, same_types, has_attribute, &
                        intrinsic_named, intrinsic_behind, is_procedure_value, can_be_allocated, n_kind, n_len, n_re, n_im, &
                        is_extension, &
                        concurrent_loops, is_hidden, is_hidden_parent, is_in_pure, need_pure, is_unknown, procedure_named
  use type_checks, only: note_host_type
  use references, only: is_internal, is_inside, fits_procedure, tell_difference, found_difference, found_dummy
  implicit none
  private
  logical, public :: is_in_statement_function = .false.
  integer, public :: prefix_type = 0, prefix_result = 0          ! integer function f(): the node and the variable that has it
  public :: check_pure_target
  public :: fit_logical, fit_value, is_in_data
  public :: fit_text, open_expression_types, find_types, find_actual, pend_target, find_call, find_object, get_constant, &
               need_type, check_range_of, &
               need_scalar, &
            find_type, find_length, find_operator, find_items, list_components, &
            is_component_of, names_are_known, pend, find_pending, pend_procedure, copy_tree, find_operation_of, &
            can_convert, set_index, &
            set_usual_type, is_declaring, sized, found_length, found_argument, keep_pattern, is_pattern, stands_in_pattern, &
              has_lengths, &
                list_parameters

  integer, parameter :: parameter_limit = 100
  integer(int64), parameter :: length_limit = 2147483647       ! of texts whose length the types know
  integer, parameter :: t_transfer = -2              ! instead of a type: values of input or output

  integer :: n_dim, n_scalar, n_array, n_tokens, w_xor, w_short, w_long, w_atan
  ! Names of arguments in a second form of an intrinsic procedure, such as atan(x) and atan(y, x)
  integer, parameter :: other_limit = 20
  integer :: others
  integer :: other_of(other_limit), other_name(other_limit)
  integer :: other_place(other_limit), other_given(other_limit)            ! number of arguments, 0: any
  integer :: w_logical, w_character, w_real, w_complex, w_double, w_byte, w_unsigned, w_integer, w_class, w_type, w_typeof, &
               w_classof

  integer, allocatable :: pending(:), pending_scope(:)           ! expressions in declarations whose names were not known yet
  integer :: pendings
  integer :: late_entry(1000), late_token(1000), late_scope(1000)          ! procedures given to templates
  integer :: procedures
  logical :: is_after_names = .false.                ! a name that is still not known belongs to the host
  integer :: sized = 0                               ! symbol whose bounds are read, 0: none
  logical :: is_declaring = .false.                  ! names can follow that are not known yet
  logical :: found_argument = .false.                ! the last type is a deferred argument of a template
  logical :: is_in_data = .false.                    ! the values are those of a data statement
  logical :: is_actual = .false.                     ! the next value is an argument
  integer :: found_length = 0                        ! node of the length of the last type, if it is not constant

  logical :: lacks_parameter                         ! found by find_instance

contains

  subroutine open_expression_types()                 ! before the tokens are read
    call enter_words()
    pendings = 0
    procedures = 0
    allocate (pending(100), pending_scope(100))
  end subroutine open_expression_types

  subroutine enter_words()
    others = 0
    call add_other_name('atan', 'x', 1, 1)
    call add_other_name('atand', 'x', 1, 1)
    call add_other_name('atanpi', 'x', 1, 1)
    call add_other_name('bessel_jn', 'n1', 1, 3)
    call add_other_name('bessel_jn', 'n2', 2, 3)
    call add_other_name('bessel_jn', 'x', 3, 3)
    call add_other_name('bessel_yn', 'n1', 1, 3)
    call add_other_name('bessel_yn', 'n2', 2, 3)
    call add_other_name('bessel_yn', 'x', 3, 3)
    call add_other_name('tokenize', 'first', 3, 0)
    call add_other_name('tokenize', 'last', 4, 0)
    call enter_text(spelling, '.xor.', w_xor)
    call enter_text(spelling, 'short', w_short)
    call enter_text(spelling, 'long', w_long)
    call enter_text(spelling, 'atan', w_atan)
    call enter_text(spelling, 'dim', n_dim)
    call enter_text(spelling, 'scalar', n_scalar)
    call enter_text(spelling, 'tokens', n_tokens)
    call enter_text(spelling, 'array', n_array)
    call enter_text(spelling, 'logical', w_logical)
    call enter_text(spelling, 'character', w_character)
    call enter_text(spelling, 'real', w_real)
    call enter_text(spelling, 'complex', w_complex)
    call enter_text(spelling, 'double', w_double)
    call enter_text(spelling, 'byte', w_byte)
    call enter_text(spelling, 'unsigned', w_unsigned)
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
    logical :: has_place
    has_place = is_actual
    is_actual = .false.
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
      if (is_in_data .and. (symbol(node(n)%symbol)%is_procedure .or. a == s_subroutine .or. a == s_function)) then
        call find_actual(n)                          ! of a pointer to a procedure
      else if ((a /= s_variable .and. a /= s_constant .and. a /= s_parameter .and. a /= s_unknown .and. &
        .not. (a == s_component .and. symbol(node(n)%symbol)%is_fixed)) .or. symbol(node(n)%symbol)%is_procedure) then
        call reject(node(n)%token, 'no value')
      end if
    case (e_literal)
      call find_literal(n)
    case (e_unary)
      call find_types(a)
      call find_unary(n, a)
      if (node(n)%kind == e_unary) call check_value(a)           ! no procedure that takes a(*)
    case (e_binary)
      call find_types(a)
      if (reads_structures) call find_dotted_member(n, a, (node(a)%next))
      if (node(n)%kind /= e_binary) return
      call find_types((node(a)%next))
      call find_binary(n, a, (node(a)%next))
      if (node(n)%kind == e_binary) then
        call check_value(a)
        call check_value((node(a)%next))
      end if
      call check_division(n)
    case (e_member)
      call find_types(a)
      call find_member(n, a, .false.)
    case (e_arguments)
      call find_arguments(n)
    case (e_parentheses, e_passed_value)
      if (node(n)%kind == e_passed_value) call find_actual(a)
      if (node(n)%kind == e_parentheses) then
        call find_types(a)
        call check_whole(a)
      end if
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
        if (node(a)%kind == e_empty) then            ! .nil.
          if (.not. has_place) call reject(node(a)%token, 'only for an argument')
          call set_type(a, t_nothing, 0)
          if (node(a)%next == 0 .and. type == 0) call reject(node(a)%token, 'there is no value')
          a = node(a)%next
          cycle
        end if
        call find_types(a)
        if (type > 0) then
          if (.not. same_types(type, node(a)%type)) call reject(node(a)%token, 'other type than the first value')
          if (types(type)%base == b_character .and. types(type)%length /= types(node(a)%type)%length) then
            call change_length(type, l_unknown)
          end if
        else
          type = node(a)%type
        end if
        call set_type(n, type, node(a)%rank)
        a = node(a)%next
      end do
    case (e_element, e_part, e_substring, e_call, e_intrinsic, e_structure)          ! already done
    case default
      call reject(node(n)%token, 'not supported here')
    end select
  end subroutine find_types

  ! ------ Names

  function parameter_of_parent(name) result(s)       ! type, extends(t) :: u(k) with integer(i), kind :: k and i from t. 0: none
    integer, intent(in) :: name
    integer :: s, type
    s = 0
    type = scope(current_scope)%owner
    if (type == 0) return
    if (symbol(type)%kind /= s_type .or. symbol(type)%parent == 0) return
    s = find_component(symbol(type)%parent, name)
    if (s == 0) return
    if (symbol(s)%kind /= s_parameter .and. symbol(s)%kind /= s_constant) s = 0
  end function parameter_of_parent

  subroutine find_name(n)
    integer, intent(in) :: n
    integer :: s, name, a
    name = token(node(n)%token)%value
    call check_ambiguity(name, node(n)%token)
    s = find(name)
    if (s > 0 .and. s == sized) then                 ! n(n): the size comes from outside
      a = find_outward(scope(current_scope)%outer, name)
      if (a > 0) s = a
    end if
    if (s > 0) then                                  ! min = 1 without a declaration
      if (symbol(s)%kind == s_intrinsic .and. (sees_unknown() .or. &
          usual_type(unit_scope(current_scope), name) > 0)) s = 0
    end if
    if (s > 0) then                                  ! a variable with the name of an external procedure, which nobody calls here
      if (is_procedure_kind(s) .and. symbol(s)%scope == global_scope) then
        if (scope(unit_scope(current_scope))%owner == s) call complain(node(n)%token, 'no variable but this procedure')
        s = 0
      end if
    end if
    if (s == 0) s = parameter_of_parent(name)
    if (s == 0) call use_undeclared(name, node(n)%token, s_variable, s)
    if (symbol(s)%kind == s_variable .and. symbol(s)%type == 0 .and. .not. symbol(s)%is_procedure) call set_usual_type(s, &
      node(n)%token)
    node(n)%symbol = s
    if (symbol(s)%is_threadprivate) call check_thread_variable(node(n)%token)
    if (scope(symbol(s)%scope)%entry > node(n)%token) call check_entry_order(s, node(n)%token)
    call set_type(n, symbol(s)%type, symbol(s)%rank)
  end subroutine find_name

  subroutine check_ambiguity(name, t)
    integer, intent(in) :: name, t
    if (is_ambiguous(name)) call reject_name(t, 'two modules have different things with this name')
  end subroutine check_ambiguity

  ! A function of the same file that the unit does not declare. The unit knows only its first letter
  subroutine check_outer_function(s, t)
    integer, intent(in) :: s, t
    integer :: place, type, result
    if (sees_unknown()) return
    result = result_of(s)
    place = current_scope
    do while (place > 0)                             ! in the function itself, which can be an entry
      if (scope(place)%owner == s .or. symbol(result)%scope == place) return
      place = scope(place)%outer
    end do
    type = usual_type(unit_scope(current_scope), symbol(s)%name)
    if (type == 0) call reject_name(t, 'not declared')
    if (type == 0 .or. symbol(result)%type == 0) return
    if (.not. same_types(type, symbol(result)%type)) call object_to(t, 'the function has another type')
  end subroutine check_outer_function

  ! A name without a declaration: a variable or external procedure with the type that its first letter gives
  subroutine use_undeclared(name, t, kind, s)
    integer, intent(in) :: name, t, kind
    integer, intent(out) :: s
    integer :: place, owner
    place = unit_scope(current_scope)
    if (scope(place)%owner > 0) then                 ! kind(a) in a component: a variable of the program around the type
      if (symbol(scope(place)%owner)%kind == s_type) then
        place = unit_scope((scope(place)%outer))
        s = find_in(place, name)
        if (s > 0) then
          s = entry(s)%symbol
          return
        end if
      end if
    end if
    if (kind == s_variable .and. belongs_to_host(place)) place = unit_scope((scope(place)%outer))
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
    symbol(s)%is_only_called = kind /= s_variable
    if (kind == s_variable) symbol(s)%is_saved = scope(place)%saves_all
    owner = scope(place)%owner
    if (kind /= s_variable .or. owner == 0) return
    if (symbol(owner)%kind == s_module) symbol(s)%is_saved = .true.              ! namelist /group/ i
  end subroutine use_undeclared

  ! real a(n) in an internal procedure and f(x) = x + n: n is a variable of the host that is not declared either
  function belongs_to_host(place) result(answer)
    integer, intent(in) :: place
    logical :: answer
    integer :: owner, host
    answer = .false.
    owner = scope(place)%owner
    if (owner == 0 .or. scope(place)%outer == 0 .or. scope(place)%body == place) return
    host = scope(unit_scope((scope(place)%outer)))%owner
    if (host == 0) return
    if (symbol(host)%kind /= s_program .and. .not. is_procedure_kind(host)) return
    if (is_after_names) answer = is_procedure_kind(owner)
    if (symbol(owner)%kind == s_function .and. symbol(owner)%result == 0) answer = .true.
  end function belongs_to_host

  recursive subroutine set_usual_type(s, t)
    integer, intent(in) :: s, t
    integer :: n, type
    if (prefix_type > 0 .and. s == prefix_result) then
      n = prefix_type
      prefix_type = 0
      call find_type(n, type)
      symbol(s)%type = type
      symbol(s)%length = found_length
      symbol(s)%is_of_argument = found_argument
      return
    end if
    symbol(s)%type = usual_type(unit_scope(symbol(s)%scope), symbol(s)%name)
    symbol(s)%length = usual_length(unit_scope(symbol(s)%scope), symbol(s)%name)
    if (is_lost(symbol(s)%name)) symbol(s)%type = t_unknown
    if (symbol(s)%type > 0) return
    call reject_name(t, 'has no type')
    symbol(s)%type = t_unknown
  end subroutine set_usual_type

  ! ------ Expressions that wait until all names are known

  recursive function names_are_known(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    integer :: child
    answer = .true.
    if (.not. is_declaring) return
    if (node(n)%kind == e_name) then
      answer = is_known_name(n, .false.)
      return
    end if
    child = node(n)%child
    if (node(n)%kind == e_arguments) then
      answer = node(child)%kind /= e_member          ! the procedure can come later
      if (node(child)%kind == e_name) then
        answer = is_known_name(child, .true.)
        child = node(child)%next
      end if
    end if
    do while (child > 0 .and. answer)
      if (node(n)%kind /= e_member .or. child == node(n)%child) answer = names_are_known(child)
      child = node(child)%next
    end do
  end function names_are_known

  function is_known_name(n, is_called) result(answer)
    integer, intent(in) :: n
    logical, intent(in) :: is_called                 ! otherwise a(idim) has a variable that is not declared
    logical :: answer
    integer :: s
    s = find(token(node(n)%token)%value)
    answer = s > 0
    if (.not. answer) return
    answer = symbol(s)%type > 0 .or. symbol(s)%kind == s_type
    if (symbol(s)%kind == s_intrinsic) answer = is_called
  end function is_known_name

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
    if (n > 0) call need_types_of(n)
    pendings = pendings + 1
    pending(pendings) = n
    pending_scope(pendings) = current_scope
  end subroutine pend

  !> A variable in the bound of an array has a declaration in front of it or an implicit type (F2018 10.1.11)
  recursive subroutine need_types_of(n)
    integer, intent(in) :: n
    integer :: child, s, name
    if (year_at((node(n)%token)) == 9999) return
    child = node(n)%child
    if (node(n)%kind == e_arguments) child = node(child)%next
    if (node(n)%kind == e_name .and. token(node(n)%token)%kind == k_name) then
      name = token(node(n)%token)%value
      s = find(name)
      if (s > 0) then
        if (symbol(s)%kind /= s_variable .or. symbol(s)%type /= 0) return
      end if
      if (usual_type(unit_scope(current_scope), name) == 0) call reject(node(n)%token, 'used before its declaration')
      return
    end if
    do while (child > 0)
      call need_types_of(child)
      if (node(n)%kind == e_member .or. node(n)%kind == e_named) return
      child = node(child)%next
    end do
  end subroutine need_types_of

  subroutine pend_target(n)                          ! of a pointer: a procedure or variable that is declared later
    integer, intent(in) :: n
    call pend(-n)
  end subroutine pend_target

  subroutine find_pending()                          ! integers and targets in scopes within the current one
    integer :: i, n, place
    is_declaring = .false.
    is_after_names = .true.
    place = current_scope
    call find_procedures()
    i = 1
    do while (i <= pendings)                         ! more can come meanwhile
      n = pending(i)
      call change_scope(pending_scope(i))
      if (n < 0) then
        call find_actual(-n)
      else
        call find_types(n)
        call need_scalar(n, b_integer)
        call settle_length(n)
        call settle_bounds(n)
      end if
      i = i + 1
    end do
    call change_scope(place)
    pendings = 0
    is_after_names = .false.
  end subroutine find_pending

  subroutine find_pending_bounds()                   ! of this scope: their values are needed now
    integer :: i, n, e, s
    integer(int64) :: value
    logical :: is_known
    do i = 1, pendings
      n = pending(i)
      if (n < 0 .or. pending_scope(i) /= current_scope) cycle
      call find_types(n)
      call settle_bounds(n)
    end do
    e = scope(current_scope)%first
    do while (e > 0)                                 ! integer, parameter :: k = size(a)
      s = entry(e)%symbol
      e = entry(e)%next
      if (symbol(s)%kind /= s_constant .or. symbol(s)%is_known .or. symbol(s)%start <= 0) cycle
      if (types(symbol(s)%type)%base /= b_integer .or. symbol(s)%rank /= 0) cycle
      call find_value(symbol(s)%start, value, is_known)
      symbol(s)%is_known = is_known
      symbol(s)%value = value
    end do
  end subroutine find_pending_bounds

  subroutine settle_length(n)                        ! character(len=kind(i)) f, where the type of i is only known now
    integer, intent(in) :: n
    integer(int64) :: value
    integer :: e, s
    logical :: is_known
    if (types(node(n)%type)%base /= b_integer .or. node(n)%rank /= 0) return
    call find_value(n, value, is_known)
    if (.not. is_known .or. value > 2147483647) return
    e = scope(current_scope)%first
    do while (e > 0)
      s = entry(e)%symbol
      if (symbol(s)%length == n .and. symbol(s)%type > 0) then
        if (types(symbol(s)%type)%base == b_character .and. types(symbol(s)%type)%length == l_unknown) then
          call change_length(symbol(s)%type, int(max(value, 0_int64)))
          symbol(s)%length = 0
        end if
      end if
      e = entry(e)%next
    end do
  end subroutine settle_length

  subroutine settle_bounds(n)                        ! integer :: a(len([(b, i = 1, 1)])), where i has no type before
    integer, intent(in) :: n
    integer :: e, s, bound, last
    integer(int64) :: elements, lower, upper
    logical :: is_known, both, is_there
    if (types(node(n)%type)%base /= b_integer .or. node(n)%rank /= 0) return
    e = scope(current_scope)%first
    do while (e > 0)
      s = entry(e)%symbol
      e = entry(e)%next
      if (symbol(s)%kind /= s_variable .and. symbol(s)%kind /= s_constant) cycle
      if (symbol(s)%bounds == 0 .or. symbol(s)%shape /= a_explicit .or. symbol(s)%elements >= 0) cycle
      bound = node(symbol(s)%bounds)%child
      elements = 1
      is_there = .false.
      do while (bound > 0 .and. elements >= 0)
        lower = 1
        is_known = node(bound)%kind == r_explicit_shape_spec
        both = is_known
        if (is_known) then
          last = node(bound)%child
          if (node(last)%next > 0) then
            if (node(last)%child == n) is_there = .true.
            call find_value(node(last)%child, lower, is_known)
            last = node(last)%next
          end if
          if (node(last)%child == n) is_there = .true.
          call find_value(node(last)%child, upper, both)
        end if
        if (is_known .and. both) then
          elements = elements*max(upper - lower + 1, 0_int64)
        else
          elements = -1
        end if
        bound = node(bound)%next
      end do
      if (elements < 0 .or. .not. is_there) cycle
      symbol(s)%elements = elements
      symbol(s)%lower = lower
    end do
  end subroutine settle_bounds

  subroutine pend_procedure(e, t, place)             ! given to a template: the entry e gets what token t means in a scope
    integer, intent(in) :: e, t, place
    if (procedures == size(late_entry)) call reject(t, 'too many procedures for templates')
    procedures = procedures + 1
    late_entry(procedures) = e
    late_token(procedures) = t
    late_scope(procedures) = place
  end subroutine pend_procedure

  function has_later_names(s, place) result(answer)  ! its internal procedures, which come with its statements
    integer, intent(in) :: s, place
    logical :: answer
    answer = .false.
    if (s == place .or. scope(s)%is_block .or. scope(s)%owner == 0) return
    answer = is_procedure_kind(scope(s)%owner)
  end function has_later_names

  subroutine find_procedures()
    integer :: i, kept, s, place
    kept = 0
    place = current_scope
    do i = 1, procedures
      s = 0
      if (.not. has_later_names(late_scope(i), place)) then
        call change_scope(late_scope(i))
        s = find(token(late_token(i))%value)
      end if
      if (s > 0) then
        if (symbol(s)%kind == s_deferred) s = 0
      end if
      if (s > 0) then
        entry(late_entry(i))%symbol = s
      else                                           ! of a unit that is not complete
        kept = kept + 1
        late_entry(kept) = late_entry(i)
        late_token(kept) = late_token(i)
        late_scope(kept) = late_scope(i)
      end if
    end do
    procedures = kept
  end subroutine find_procedures

  ! ------ Literals

  subroutine find_literal(n)
    integer, intent(in) :: n
    integer :: t, type, kind, usual
    logical :: is_known
    integer(int64) :: value
    t = node(n)%token
    type = t_typeless
    select case (token(t)%kind)
    case (k_integer)
      call find_suffix(t, b_integer, default_integer, kind)
      if (accepts_all .and. token(t)%suffix == 0) call find_large_kind(t, kind)
      call get_type(b_integer, kind, 0, 0, type)
      if (has_letter(t, 'u')) then
        if (.not. is_extended) call reject(t, 'constant not supported')
        call get_type(b_integer, kind, 1, 0, type)
      end if
    case (k_text)
      call find_suffix(t, b_character, 1, kind)
      call get_type(b_character, kind, text_length(t, kind), 0, type)
    case (k_dotted)
      call find_suffix(t, b_logical, default_integer, kind)
      call get_type(b_logical, kind, 0, 0, type)
    case (k_real)
      kind = default_real
      if (has_letter(t, 'd')) kind = default_double
      if (has_letter(t, 'q')) kind = 16
      usual = kind
      call find_suffix(t, b_real, usual, kind)
      call get_type(b_real, kind, 0, 0, type)
    case (k_boz)
      if (index('xX', achar(token(t)%value)) > 0 .and. .not. takes_any_boz) call reject(t, 'z is the letter for hexadecimal digits')
      if (.not. is_in_data) call need_standard(t, 2003, 'only in a data statement')
    case (k_hollerith)
      call get_type(b_character, 1, text_length(t, 1), 0, type)
    case default
      call reject(t, 'constant not supported')
    end select
    call set_type(n, type, 0)
    if (token(t)%kind == k_integer) call get_integer(n, value, is_known)   ! checks its size
    if (token(t)%kind == k_real) call check_literal(n)
  end subroutine find_literal

  subroutine find_large_kind(t, kind)                ! 3000000000 has kind 8 for other compilers
    integer, intent(in) :: t
    integer, intent(inout) :: kind
    integer(int64) :: value
    integer :: i, digit
    value = 0
    do i = token(t)%place, token(t)%place + token(t)%length - 1
      digit = ichar(source_text%c(i)) - ichar('0')
      if (digit < 0 .or. digit > 9) return
      if (value > (9223372036854775807_int64 - digit)/10) return
      value = 10*value + digit
    end do
    if (kind == 4 .and. value > 2147483647_int64) kind = 8
  end subroutine find_large_kind

  function has_letter(t, letter) result(answer)      ! 1.0d0, 1.0q0
    integer, intent(in) :: t
    character(len=1), intent(in) :: letter
    logical :: answer
    integer :: i
    answer = .false.
    do i = token(t)%place, token(t)%place + token(t)%length - 1
      if (ior(ichar(source_text%c(i)), 32) == ichar(letter)) answer = .true.
    end do
  end function has_letter

  subroutine find_suffix(t, base, usual, kind)       ! 1_int64, 1_8
    integer, intent(in) :: t, base, usual
    integer, intent(out) :: kind
    integer :: s, i, name
    kind = usual
    name = token(t)%suffix
    if (name == 0) return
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
    if (base == b_real) kind = meant_kind(t, kind)
  end subroutine find_suffix

  function meant_kind(t, kind) result(answer)        ! of a real number. An option can change it
    integer, intent(in) :: t, kind
    integer :: answer
    answer = kind
    if (real_of_4 == 4 .and. real_of_8 == 8) return
    if (.not. has_rule((token(t)%place), rule_kinds)) return
    if (kind == 4) answer = real_of_4
    if (kind == 8) answer = real_of_8
  end function meant_kind

  function is_kind(base, kind) result(answer)
    integer, intent(in) :: base, kind
    logical :: answer
    answer = kind == 1 .or. kind == 2 .or. kind == 4 .or. kind == 8
    answer = answer .or. kind == 16
    if (base == b_real .or. base == b_complex) answer = kind == 4 .or. kind == 8 .or. kind == 10 .or. kind == 16 .or. &
                                                            kind == 2 .and. accepts_all
    if (base == b_character) answer = kind == 1 .or. kind == 4
  end function is_kind

  subroutine find_complex(n, a)                      ! (1.0, 2.0)
    integer, intent(in) :: n, a
    integer :: i, part, kind, type
    kind = 0
    part = a
    do i = 1, 2
      call find_types(part)
      if (types(node(part)%type)%base /= b_integer .and. types(node(part)%type)%base /= b_real) &
        call reject(node(part)%token, 'needs a number')
      if (types(node(part)%type)%base == b_real) kind = max(kind, types(node(part)%type)%kind)
      part = node(part)%next
    end do
    if (kind == 0) kind = default_real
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
      if (has_old_formats .and. base == b_integer) then        ! -fdec: not(i)
        call find_defined(n, a, s)                   ! an operator of the program comes first
        if (s > 0) return
        call new_node(e_name, (node(n)%token), s)
        node(s)%next = a
        node(n)%child = s
        node(n)%kind = e_intrinsic
        call enter_text(spelling, 'not', s)
        node(n)%symbol = int(symbol(intrinsic_named(s))%value)
        call set_type(n, node(a)%type, node(a)%rank)
        return
      end if
    else
      node(n)%symbol = operator_at(node(n)%token)
      if (is_of_argument(a)) then
        call find_defined(n, a, s)
        if (s > 0) return
      end if
      fits = (node(n)%symbol == op_add .or. node(n)%symbol == op_subtract) .and. base >= b_integer .and. base <= b_complex
    end if
    if (fits) then
      call set_type(n, node(a)%type, node(a)%rank)
      return
    end if
    call find_defined(n, a, s)
    if (s == 0) call reject(node(n)%token, 'no such operation for this type')
  end subroutine find_unary

  !> a .and. b is a%and%b for DEC if and is a record in the structure a. Operators of the program come first
  recursive subroutine find_dotted_member(n, a, b)
    integer, intent(in) :: n, a, b
    integer :: s, inner, name
    if (operator_at(node(n)%token) == op_defined .or. token(node(n)%token)%kind /= k_dotted) return
    if (node(a)%kind /= e_name .and. node(a)%kind /= e_member .and. node(a)%kind /= e_element) return
    if (node(b)%kind /= e_name .or. node(a)%rank /= 0 .or. types(node(a)%type)%base /= b_derived) return
    s = find_component(types(node(a)%type)%symbol, token(node(n)%token)%value)
    if (s == 0) return
    if (types(symbol(s)%type)%base /= b_derived .or. symbol(s)%rank /= 0) return
    if (find_component(types(symbol(s)%type)%symbol, token(node(b)%token)%value) == 0) return
    call new_node(e_name, (node(n)%token), name)
    call new_node(e_member, (node(n)%token), inner)
    node(inner)%child = a
    node(a)%next = name
    node(inner)%next = b
    node(n)%child = inner
    node(n)%kind = e_member
    call find_member(inner, a, .false.)
    call find_member(n, inner, .false.)
  end subroutine find_dotted_member

  subroutine make_characters(n)                      ! 4habcd as an operand of a procedure
    integer, intent(in) :: n
    integer :: type
    if (.not. is_hollerith(n)) return
    call get_type(b_character, 1, text_length((node(n)%token), 1), 0, type)
    call set_type(n, type, 0)
  end subroutine make_characters

  subroutine find_binary(n, a, b)
    integer, intent(in) :: n, a, b
    integer :: op, type, rank, s
    op = operator_at(node(n)%token)
    node(n)%symbol = op
    if (is_unknown(a) .or. is_unknown(b)) then
      call set_type(n, t_unknown, 0)
      return
    end if
    if (is_of_argument(a) .or. is_of_argument(b)) then
      call find_defined(n, a, s)
      if (s > 0) return
    end if
    if (op >= op_equal .and. op <= op_greater_equal .and. .not. converts_texts) then
      if (is_hollerith(a) .or. is_hollerith(b)) then
        call make_characters(a)
        call make_characters(b)
        call find_defined(n, a, s)
        if (s > 0) return
        call reject(node(n)%token, 'a text such as 4habcd cannot be compared')
      end if
    end if
    if (op /= op_join) then
      if (is_text_or_bits(a) .or. is_text_or_bits(b)) then
        if (can_become_number(op, a) .and. can_become_number(op, b)) then
          call find_defined(n, a, s)                 ! an operator of the program comes first
          if (s > 0) return
        end if
      end if
      if (can_become_number(op, a)) call fit_text(a, (node(b)%type))
      if (can_become_number(op, b)) call fit_text(b, (node(a)%type))
      if (accepts_all) then                          ! i - z'ff'
        if (types(node(a)%type)%base == b_typeless .and. types(node(b)%type)%base <= b_real) node(a)%type = node(b)%type
        if (types(node(b)%type)%base == b_typeless .and. types(node(a)%type)%base <= b_real) node(b)%type = node(a)%type
        if (op /= op_defined .and. .not. (op >= op_and .and. op <= op_different)) then
          if (types(node(a)%type)%base == b_logical .and. is_plain_number(b) .or. &
              types(node(b)%type)%base == b_logical .and. is_plain_number(a)) then
            call find_defined(n, a, s)               ! an operator of the program comes first
            if (s > 0) return
          end if
          if (is_plain_number(b)) call make_number(a)               ! l /= 1
          if (is_plain_number(a)) call make_number(b)
        end if
      end if
    end if
    call find_operation(op, node(a)%type, node(b)%type, type)
    if (type > 0) then
      call check_operands(n, a, b)
      rank = max(node(a)%rank, node(b)%rank)
      if (node(a)%rank == node(b)%rank .or. min(node(a)%rank, node(b)%rank) == 0) then
        call set_type(n, type, rank)
        return
      end if
    end if
    call find_defined(n, a, s)
    if (s > 0) return
    if (type > 0) call reject(node(n)%token, 'the arrays do not fit together')
    call operator_name(node(n)%token, s)
    if (has_old_formats .and. (op == op_defined .and. s == w_xor .or. op >= op_and .and. op <= op_different)) then
      if (is_number_or_logical(a) .and. is_number_or_logical(b)) then
        call find_bitwise(n, op, a, b)
        return
      end if
    end if
    if (is_extended .and. op == op_defined) then     ! .xor. is .neqv.
      if (s == w_xor) call find_operation(op_different, node(a)%type, node(b)%type, type)
      if (type > 0) then
        node(n)%symbol = op_different
        call check_operands(n, a, b)
        rank = max(node(a)%rank, node(b)%rank)
        if (node(a)%rank /= node(b)%rank .and. min(node(a)%rank, node(b)%rank) > 0) &
          call reject(node(n)%token, 'the arrays do not fit together')
        call set_type(n, type, rank)
        return
      end if
    end if
    call tell_types((node(a)%type), ' and ', (node(b)%type))
    call reject(node(n)%token, 'the types do not fit together')
  end subroutine find_binary

  function is_plain_number(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    answer = types(node(n)%type)%base >= b_integer .and. types(node(n)%type)%base <= b_complex
  end function is_plain_number

  subroutine make_number(n)                          ! of a logical value, 1 or 0
    integer, intent(in) :: n
    integer :: type
    if (types(node(n)%type)%base /= b_logical) return
    call get_type(b_integer, (types(node(n)%type)%kind), 0, 0, type)
    call convert_argument(n, type)
  end subroutine make_number

  function is_number_or_logical(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    answer = types(node(n)%type)%base == b_integer .or. types(node(n)%type)%base == b_logical
  end function is_number_or_logical

  subroutine find_bitwise(n, op, a, b)               ! -fdec: i .and. j is iand(i, j). Not both of them are logical
    integer, intent(in) :: n, op, a, b
    integer :: name, inner, type, head
    if (types(node(a)%type)%base == b_logical) call fit_logical(a, (node(b)%type))
    if (types(node(b)%type)%base == b_logical) call fit_logical(b, (node(a)%type))
    call join_types((node(a)%type), (node(b)%type), type)
    call enter_text(spelling, 'ieor', name)
    if (op == op_and) call enter_text(spelling, 'iand', name)
    if (op == op_or) call enter_text(spelling, 'ior', name)
    call new_node(e_name, (node(n)%token), head)
    node(head)%next = a
    node(n)%kind = e_intrinsic
    node(n)%symbol = int(symbol(intrinsic_named(name))%value)
    node(n)%child = head
    call set_type(n, type, max(node(a)%rank, node(b)%rank))
    if (op /= op_equivalent) return
    call enter_text(spelling, 'not', name)
    call new_node(e_empty, (node(n)%token), inner)
    head = node(n)%next
    node(inner) = node(n)
    node(inner)%next = 0
    node(n)%next = head
    call new_node(e_name, (node(n)%token), head)
    node(head)%next = inner
    node(n)%child = head
    node(n)%last = inner
    node(n)%symbol = int(symbol(intrinsic_named(name))%value)
  end subroutine find_bitwise

  ! Within a template an operator for a deferred type comes before that of the language, also if the type is one of the language
  recursive function is_of_argument(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    integer :: a, s
    a = node(n)%child
    s = node(n)%symbol
    answer = .false.
    select case (node(n)%kind)
    case (e_name, e_member)
      if (s > 0) answer = symbol(s)%is_of_argument
    case (e_call)
      if (s > 0) then
        if (symbol(s)%result > 0) answer = symbol(symbol(s)%result)%is_of_argument
      end if
      a = node(a)%next                               ! the first argument, for a procedure given to the template
      if (.not. answer .and. a > 0) then
        if (node(a)%type == node(n)%type) answer = is_of_argument(a)
      end if
    case (e_element, e_part, e_parentheses, e_unary)
      answer = is_of_argument(a)
    case (e_binary)
      answer = is_of_argument(a)
      if (.not. answer) answer = is_of_argument((node(a)%next))
      if (s >= op_equal) answer = .false.
    end select
  end function is_of_argument

  subroutine check_operands(n, a, b)
    integer, intent(in) :: n, a, b
    integer(int64) :: first, second
    logical :: is_known, is_constant
    if (node(n)%symbol == op_divide .and. types(node(a)%type)%base == b_integer .and. types(node(b)%type)%base == b_integer .and. &
        node(b)%rank == 0) then
      call find_value(b, second, is_known)
      if (is_known .and. second == 0) then           ! i/0 can stand where the program never comes
        call find_value(a, first, is_constant)
        if (is_constant) call reject(node(b)%token, 'division by zero')
      end if
    end if
    if (node(a)%rank == node(b)%rank) call check_shapes(a, b, node(n)%token)
  end subroutine check_operands

  subroutine find_operation(op, a, b, type)          ! type of the result for two types, 0 if the language has none
    integer, intent(in) :: op, a, b
    integer, intent(out) :: type
    integer :: first, second, length
    first = types(a)%base
    second = types(b)%base
    type = 0
    if (is_unsigned(a) .neqv. is_unsigned(b)) return
    if (op == op_join) then
      if (first /= b_character .or. second /= b_character .or. types(a)%kind /= types(b)%kind) return
      length = l_unknown
      if (types(a)%length >= 0 .and. types(b)%length >= 0) length = types(a)%length + types(b)%length
      call get_type(b_character, types(a)%kind, length, 0, type)
    else if (op >= op_power .and. op <= op_subtract) then
      if (first > b_complex .or. second > b_complex) return
      call join_types(a, b, type)
      if (op == op_power .and. is_unsigned(a)) type = a        ! as gfortran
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
  subroutine find_operator(name, a, t, s, call_node)           ! those of the types come first, as with gfortran
    integer, intent(in) :: name, a, t
    integer, intent(out) :: s, call_node
    integer :: head, generic, operand
    call new_node(e_arguments, t, call_node)
    call new_node(e_name, t, head)
    node(call_node)%child = head
    node(head)%next = a
    s = 0
    operand = a
    do while (operand > 0 .and. s == 0)
      if (types(node(operand)%type)%base == b_derived) then
        generic = find_component(types(node(operand)%type)%symbol, name)
        if (generic > 0) call choose_specific(generic, call_node, 0, types(node(operand)%type)%symbol, s)
      end if
      operand = node(operand)%next
    end do
    generic = find(name)
    if (generic > 0 .and. s == 0) then
      if (symbol(generic)%kind == s_unknown) then
        s = generic
      else
        call choose_visible(generic, call_node, 0, 0, s)
      end if
    end if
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
      call need_standard(node(a)%token, 2003, 'the type of the values')
      call find_typed(a, type)
      a = node(a)%next
    end if
    call find_values(a, type, has_type)
    call set_type(n, type, 1)
    a = node(n)%child
    do while (a > 0)
      if (node(a)%kind == e_implied_do) call check_loops(a, .false.)
      a = node(a)%next
    end do
  end subroutine find_constructor

  subroutine find_typed(n, type)                     ! the type in front of ::
    integer, intent(in) :: n
    integer, intent(out) :: type
    integer :: spec, behind
    spec = nodes + 1
    call read_rule(r_type_spec, (node(n)%token), behind)
    if (behind == 0) call reject(node(n)%token, 'type not known')
    call find_type(spec, type)
    if (types(type)%base == b_character .and. types(type)%length == l_assumed) &
      call reject(node(n)%token, 'an array of values needs a length')
    node(n)%type = type
    node(n)%symbol = found_length
  end subroutine find_typed

  recursive subroutine find_values(first, type, has_type)        ! type = 0: that of the first value
    integer, intent(in) :: first
    integer, intent(inout) :: type
    logical, intent(in) :: has_type
    integer :: a, length
    logical :: needs_fit
    logical :: is_only_empty                         ! so far no value, which gfortran accepts with other types
    is_only_empty = is_extended
    needs_fit = .false.
    a = first
    do while (a > 0)
      if (node(a)%kind == e_typed) then              ! of the index
        a = node(a)%next
        cycle
      end if
      if (node(a)%kind == e_implied_do) then
        call find_implied_do(a, type, has_type)
        node(a)%type = type
        node(a)%rank = 1
      else
        call find_types(a)
        call check_value(a)
        if (accepts_all .and. .not. has_type .and. types(node(a)%type)%base == b_typeless) then
          call get_type(b_integer, default_integer, 0, 0, length)
          call convert_argument(a, length)           ! [z'ff', z'0a']
        end if
        if (type == 0) type = node(a)%type
        if (is_extended .and. .not. has_type .and. .not. same_types(node(a)%type, type)) then
          if (is_empty_list(a)) then
            a = node(a)%next
            cycle
          end if
          if (is_only_empty) type = node(a)%type
        end if
        if (.not. is_empty_list(a)) is_only_empty = .false.
        if (types(type)%is_class .and. types(type)%base == b_derived) &    ! the declared type (7.8)
          call get_type(b_derived, 0, 0, (types(type)%symbol), type)
        if (has_type) then
          call fit_value(a, type)
          if (.not. can_convert(node(a)%type, type)) call reject(node(a)%token, 'other type than the array')
        else
          if (.not. same_types(node(a)%type, type)) call reject(node(a)%token, 'other type than the first value')
          length = types(type)%length
          if (types(node(a)%type)%length /= length .and. types(type)%base == b_character) then
            if (length < 0 .or. types(node(a)%type)%length < 0) then
              call change_length(type, l_unknown)
            else if (is_extended .and. node(first)%kind /= e_literal) then             ! gfortran takes that of the first one
              call fit_value(a, type)
            else if (accepts_all) then
              if (types(node(a)%type)%length > length) type = node(a)%type
              needs_fit = .true.
            else
              call reject(node(a)%token, 'other length than the first text')
            end if
          end if
        end if
      end if
      a = node(a)%next
    end do
    if (needs_fit) call fit_values(first, type)
  end subroutine find_values

  recursive subroutine fit_values(first, type)       ! texts of several lengths get the longest one
    integer, intent(in) :: first, type
    integer :: a
    a = first
    do while (a > 0)
      if (node(a)%kind == e_implied_do) then
        call fit_values((node(a)%child), type)
        node(a)%type = type
      else if (node(a)%kind /= e_typed .and. types(node(a)%type)%base == b_character) then
        call fit_value(a, type)
      end if
      a = node(a)%next
    end do
  end subroutine fit_values

  function is_empty_list(n) result(answer)           ! [real ::]
    integer, intent(in) :: n
    logical :: answer
    answer = node(n)%kind == e_constructor
    if (.not. answer) return
    answer = node(n)%child > 0
    if (answer) answer = node(node(n)%child)%kind == e_typed .and. node(node(n)%child)%next == 0
  end function is_empty_list

  ! (values, i = first, last, step). The index has the type of the variable with this name, but is another one except in input
  ! and output
  recursive subroutine find_implied_do(n, type, has_type)
    integer, intent(in) :: n
    integer, intent(inout) :: type
    logical, intent(in) :: has_type
    integer :: a, name, bound, before, index_type, t
    a = node(n)%child
    name = a
    before = 0
    do while (.not. is_control(name))
      before = name
      name = node(name)%next
    end do
    bound = node(name)%next
    do while (bound > 0)
      if (type /= t_transfer) then
        do t = node(bound)%token, node(bound)%behind - 1
          if (token(t)%kind == k_name .and. token(t)%value == token(node(name)%token)%value) &
            call need_extension(t, 'the limits cannot have an index')
        end do
      end if
      call find_types(bound)
      if (is_extended .and. type == t_transfer .and. types(node(bound)%type)%base == b_real) then        ! (a(i), i = 1, 4.9)
        call need_scalar(bound, b_real)
        call round_down(bound)
      else
        call need_scalar(bound, b_integer)
      end if
      bound = node(bound)%next
    end do
    index_type = 0
    if (node(before)%kind == e_typed) call find_typed(before, index_type)
    call open_block()
    if (type == t_transfer .and. index_type == 0) then
      call find_types(name)
      call need_scalar(name, b_integer)
      if (.not. is_variable(name)) call reject(node(name)%token, 'cannot be changed')
    else
      call set_index(name, index_type)
    end if
    node(before)%next = 0                            ! only the values
    if (type < 0) then                               ! each with its own type
      call find_items(a, type == t_transfer)
    else
      call find_values(a, type, has_type)
    end if
    node(before)%next = name
    call leave_scope()
  end subroutine find_implied_do

  recursive subroutine find_items(first, is_transfer)            ! of input or output, or of a data statement
    integer, intent(in) :: first
    logical, intent(in) :: is_transfer
    integer :: a, type
    a = first
    do while (a > 0)
      if (node(a)%kind == e_implied_do) then
        type = -1
        if (is_transfer) type = t_transfer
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
        if (symbol(old)%kind == s_constant) call reject(node(n)%token, 'a constant is no index')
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
    logical :: is_given(1000), has_names, is_first
    a = node(n)%child
    generic = symbol(type)%generic                   ! an instance can be older than the interface
    if (generic == 0 .and. symbol(type)%result > 0) generic = symbol(symbol(type)%result)%generic
    if (node(a)%child > 0) generic = 0               ! t(4)(1, 2) is no call
    if (generic > 0) then
      call find_actuals(n)
      needs_sure_fit = .true.
      call choose_visible(generic, n, 0, 0, s)
      needs_sure_fit = .false.
      if (s > 0) then
        node(n)%kind = e_call
        node(n)%symbol = s
        call set_result(n, s)
        call need_pure(s, node(n)%token)
        if (node(n)%type == 0) call find_unknown_result(n, s)
        return
      end if
      s = int(symbol(generic)%value)
      if (s > 0) then                                ! intrinsic :: int comes before the type int unless there are too many values
        count = 0
        do while (node(a)%next > 0)
          count = count + 1
          a = node(a)%next
        end do
        a = node(n)%child
        if (count <= intrinsic(int(symbol(s)%value))%most) then
          node(a)%symbol = s
          call find_intrinsic(n, s)
          return
        end if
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
      is_given(i) = symbol(component(i))%is_fixed
    end do
    number = 0
    has_names = .false.
    a = node(a)%next
    do while (a > 0)
      value = a
      if (node(a)%kind == e_named) then
        has_names = .true.
        if (year_at(node(a)%token) < 2003) call complain(node(a)%token, 'Fortran 95 has no names of components here')
        value = node(a)%child
        s = find_component(type, token(node(a)%token)%value)
        if (s == 0) call reject(node(a)%token, 'no component of this type')
        do i = 1, count
          if (component(i) == s .and. is_given(i)) call complain(node(a)%token, 'this component has a value already')
          if (component(i) == s .or. symbol(component(i))%scope == symbol(max(symbol(s)%parent, 1))%inner) is_given(i) = .true.
          if (component(i) == s) number = i
        end do
      else
        if (has_names) call complain(node(a)%token, 'needs the name of the component as those in front of it')
        is_first = number == 0
        number = number + 1
        do while (number <= count)                   ! no parameter of the type
          if (.not. symbol(component(number))%is_fixed) exit
          number = number + 1
        end do
        if (is_first .and. number > count .and. symbol(type)%parent > 0) then       ! t(parent()) without components
          call find_parent_value(value, symbol(type)%parent, s)
          if (s > 0) then
            call find_types(value)
            number = 0
            a = node(a)%next
            cycle
          end if
        end if
        if (number > count) then
          if (symbol(type)%is_fixed) exit             ! a number of an enumeration
          call reject(node(a)%token, 'too many values')
        end if
        s = 0
        if (is_first) call find_parent_value(value, symbol(type)%parent, s)
        if (s > 0) then                              ! the first component can hold it
          if (types_fit(symbol(s)%type, max(symbol(component(number))%type, 1)) .and. values_of(n) <= count) s = 0
        end if
        if (s > 0) then                              ! t(parent(1, 2), 3)
          call find_types(value)
          number = 0
          do i = 1, count
            if (is_component_of(component(i), s)) then
              is_given(i) = .true.
              number = i
            end if
          end do
          if (number == 0 .and. a == node(node(n)%child)%next) node(node(n)%child)%next = node(a)%next    ! it has no values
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
      if (.not. is_given(i) .and. year_at(node(n)%token) < 2003) call complain(node(n)%token, 'Fortran 95 needs all components')
      if (.not. is_given(i) .and. .not. has_start(component(i))) call reject(node(n)%token, 'component missing')
    end do
    node(n)%kind = e_structure
    node(n)%symbol = type
    call set_type(n, symbol(type)%type, 0)
  end subroutine find_structure

  function values_of(n) result(count)                ! in t(a, b)
    integer, intent(in) :: n
    integer :: count, a
    count = 0
    a = node(node(n)%child)%next
    do while (a > 0)
      count = count + 1
      a = node(a)%next
    end do
  end function values_of

  recursive function has_start(s) result(answer)     ! a component that needs no value
    integer, intent(in) :: s
    logical :: answer
    integer :: e, type
    logical :: has_some                              ! enough for gfortran and ifx
    answer = symbol(s)%start > 0 .or. symbol(s)%is_allocatable
    if (symbol(s)%is_procedure) answer = is_extended ! gfortran does not ask for it
    if (answer .or. symbol(s)%is_procedure .or. symbol(s)%is_pointer) return
    if (types(symbol(s)%type)%base == b_unknown) answer = .true.
    if (types(symbol(s)%type)%base /= b_derived) return
    type = types(symbol(s)%type)%symbol
    e = scope(symbol(type)%inner)%first
    answer = .true.
    has_some = .false.
    do while (e > 0)
      if (symbol(entry(e)%symbol)%kind == s_component) then
        if (has_start(entry(e)%symbol)) then
          has_some = is_extended
        else
          answer = .false.
        end if
      end if
      e = entry(e)%next
    end do
    answer = answer .or. has_some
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
    if (node(n)%kind == e_structure .and. node(n)%type > 0) then           ! a generic procedure has been tried before
      type = types(node(n)%type)%symbol
      if (.not. is_extension(parent, type)) type = 0
      return
    end if
    if (node(n)%kind == e_arguments) name = node(n)%child
    if (node(name)%kind == e_arguments) name = node(name)%child              ! t(8)(x)
    if (node(name)%kind /= e_name) return
    s = find(token(node(name)%token)%value)
    if (s == 0) return
    if (is_pattern(s)) then
      type = parent
      do while (type > 0)
        if (symbol(type)%result == s) return
        type = symbol(type)%parent
      end do
      return
    end if
    if (symbol(s)%kind == s_type) then
      if (node(n)%kind == e_arguments) type = s
    else if (symbol(s)%kind /= s_generic) then
      s = result_of(s)
      if (symbol(s)%type > 0) type = types(symbol(s)%type)%symbol
    end if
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

  !> The interface of a component stands beside its type, so it is no internal procedure that comes later
  function knows_interface(s) result(answer)
    integer, intent(in) :: s
    logical :: answer
    integer :: r
    answer = .false.
    r = interface_of(s)
    if (r > 0) answer = symbol(r)%scope == scope(symbol(s)%scope)%outer
  end function knows_interface

  recursive subroutine find_component_value(n, s)
    integer, intent(in) :: n, s
    integer(int64) :: lower, wanted, given
    integer :: k
    if (symbol(s)%is_procedure) then
      call find_actual(n)
      if (types(node(n)%type)%base /= b_procedure .and. types(node(n)%type)%base /= b_nothing) &
        call reject(node(n)%token, 'needs a procedure')
      if (types(node(n)%type)%base == b_procedure .and. knows_interface(s)) then
        if (.not. fits_procedure(n, s)) then
          call tell_difference(found_difference, found_dummy)
          call object_to(node(n)%token, 'a procedure with other arguments or another result is expected')
        end if
      end if
      return
    end if
    call find_types(n)
    if (types(node(n)%type)%base == b_nothing) then
      if (.not. (symbol(s)%is_pointer .or. symbol(s)%is_allocatable)) call reject(node(n)%token, 'no pointer')
      return
    end if
    if (is_boz(n) .and. .not. takes_any_boz) call reject(node(n)%token, 'a constant without a type is not possible here')
    call fit_value(n, (symbol(s)%type))
    if (.not. can_convert(node(n)%type, symbol(s)%type) .and. &
        .not. (symbol(s)%is_pointer .and. takes_any(node(n)%type, symbol(s)%type))) then
      call tell_types((node(n)%type), ' instead of ', (symbol(s)%type))
      call reject(node(n)%token, 'the component has another type')
    end if
    if (node(n)%rank /= symbol(s)%rank .and. (node(n)%rank > 0 .or. symbol(s)%is_pointer .or. symbol(s)%is_allocatable)) &
      call reject(node(n)%token, 'the component has another rank')
    if (node(n)%rank > 0 .and. .not. symbol(s)%is_pointer .and. .not. symbol(s)%is_allocatable) then
      do k = 1, symbol(s)%rank
        call find_bounds_of(s, k, lower, wanted)
        call count_dimension(n, k, given)
        if (wanted >= 0 .and. given >= 0 .and. wanted /= given) call reject(node(n)%token, 'the component has another shape')
      end do
    end if
    if (symbol(s)%is_pointer .and. types(symbol(s)%type)%base == b_character .and. types(node(n)%type)%length >= 0 .and. &
        types(symbol(s)%type)%length >= 0 .and. types(node(n)%type)%length /= types(symbol(s)%type)%length) &
      call object_to(node(n)%token, 'the texts have different lengths')
    if (symbol(s)%is_pointer .and. is_in_pure(0)) call check_pure_target(n)
  end subroutine find_component_value

  subroutine check_pure_target(n)                    ! t(x) with a pointer to something that a pure procedure cannot change
    integer, intent(in) :: n
    integer :: a, s
    a = n
    do while (node(a)%kind == e_member .or. node(a)%kind == e_element .or. node(a)%kind == e_part .or. node(a)%kind == e_substring)
      if (node(a)%kind == e_member .and. node(a)%symbol > 0) then
        if (symbol(node(a)%symbol)%is_pointer) return
      end if
      a = node(a)%child
    end do
    if (node(a)%kind /= e_name) return
    s = node(a)%symbol
    if (symbol(s)%kind /= s_variable) return
    if (symbol(s)%intent == intent_in .or. is_in_pure(s)) call reject(node(n)%token, 'a pure procedure cannot give this away')
  end subroutine check_pure_target

  function is_boz(n) result(answer)                  ! z'ff'
    integer, intent(in) :: n
    logical :: answer
    answer = node(n)%kind == e_literal
    if (answer) answer = token(node(n)%token)%kind == k_boz
  end function is_boz

  function is_no_number(n) result(answer)            ! transfer(-1, 1.0): infinite or not a number
    integer, intent(in) :: n
    logical :: answer
    integer(int64) :: value
    integer :: a, kind
    answer = .false.
    if (node(n)%kind /= e_intrinsic) return
    if (intrinsic(node(n)%symbol)%rule /= i_transfer) return
    a = node(node(n)%child)%next
    kind = types(node(n)%type)%kind
    if (kind /= 4 .and. kind /= 8 .or. node(a)%rank /= 0) return
    if (types(node(a)%type)%base /= b_integer .or. types(node(a)%type)%kind /= kind) return
    call find_value(a, value, answer)
    if (.not. answer) return
    if (kind == 4) answer = iand(ishft(value, -23), 255_int64) == 255_int64
    if (kind == 8) answer = iand(ishft(value, -52), 2047_int64) == 2047_int64
  end function is_no_number

  subroutine fit_value(n, wanted)                    ! as fit_text, where z'ff' came with Fortran 2023
    integer, intent(in) :: n, wanted
    if (n == 0) return
    call check_range_of(n, wanted)
    if (node(n)%kind == e_literal .and. .not. takes_any_boz) then
      if (token(node(n)%token)%kind == k_boz) call need_standard(node(n)%token, 2023, 'a constant without a type')
    end if
    call fit_text(n, wanted)
  end subroutine fit_value

  function highest_power(kind) result(power)         ! a number with this power of ten is too large for the kind
    integer, intent(in) :: kind
    integer :: power
    power = 4933
    if (kind == 4) power = 39
    if (kind == 8) power = 309
  end function highest_power

  function power_of_ten(t) result(power)             ! of the first digit of a real number that is no 0
    integer, intent(in) :: t
    integer :: power, i, value, sign
    logical :: has_digit, has_point
    character(len=1) :: c
    power = -1
    has_digit = .false.
    has_point = .false.
    do i = token(t)%place, token(t)%place + token(t)%length - 1
      c = source_text%c(i)
      if (c == '.') then
        has_point = .true.
      else if (c < '0' .or. c > '9') then
        exit
      else if (c /= '0' .or. has_digit) then
        has_digit = .true.
        if (.not. has_point) power = power + 1
      else if (has_point) then
        power = power - 1
      end if
    end do
    if (.not. has_digit) power = -100000
    if (.not. has_digit .or. i > token(t)%place + token(t)%length - 1) return
    if (c == '_') return
    value = 0
    sign = 1
    if (source_text%c(i + 1) == '-') sign = -1
    if (source_text%c(i + 1) == '-' .or. source_text%c(i + 1) == '+') i = i + 1
    do i = i + 1, token(t)%place + token(t)%length - 1
      if (source_text%c(i) < '0' .or. source_text%c(i) > '9') exit
      value = min(100000, 10*value + index('123456789', source_text%c(i)))
    end do
    power = power + sign*value
  end function power_of_ten

  subroutine check_literal(n)                        ! 1d999
    integer, intent(in) :: n
    type(exact_number) :: x, y
    integer :: i, t, digits
    logical :: is_known
    if (wraps_numbers) return
    t = node(n)%token
    if (power_of_ten(t) >= highest_power(types(node(n)%type)%kind)) then
      call reject(t, 'number too large')
      return
    end if
    digits = 0
    do i = token(t)%place, token(t)%place + token(t)%length - 1
      if (digits > 0) digits = digits + 1
      if (source_text%c(i) == 'e' .or. source_text%c(i) == 'd' .or. source_text%c(i) == 'q') digits = 1
      if (source_text%c(i) == 'E' .or. source_text%c(i) == 'D' .or. source_text%c(i) == 'Q') digits = 1
      if (source_text%c(i) == '-') return
      if (source_text%c(i) == '_') exit
    end do
    if (digits < 3) return
    call find_number(n, x, y, is_known)
    if (is_known .and. x%class == c_infinite) call reject(t, 'number too large')
  end subroutine check_literal

  !> An integer constant that the kind of the variable cannot hold: i = 500 with one byte
  subroutine check_range_of(n, wanted)
    integer, intent(in) :: n, wanted
    type(exact_number) :: x, y
    integer(int64) :: value
    integer :: kind
    logical :: is_known
    if (wraps_numbers .or. wanted <= 0 .or. node(n)%type <= 0 .or. node(n)%rank /= 0) return
    if (types(wanted)%base == b_character .and. types(node(n)%type)%base == b_character) then
      if (types(wanted)%kind == 1 .and. types(node(n)%type)%kind == 4 .and. node(n)%kind == e_intrinsic) then
        if (intrinsic(node(n)%symbol)%rule == i_char) then         ! char(256, 4)
          call find_value(node(node(n)%child)%next, value, is_known)
          if (is_known .and. value > 255) call reject(node(n)%token, 'the kind of the variable has no such character')
        end if
      end if
      return
    end if
    if (types(wanted)%base /= b_integer) return
    if (types(node(n)%type)%base == b_real) then
      is_known = is_no_number(n)
      if (.not. is_known .and. is_constant_expression(n)) then
        call find_number(n, x, y, is_known)
        is_known = is_known .and. x%class == c_infinite
      end if
      if (is_known) call reject(node(n)%token, 'no integer has this value')
      return
    end if
    if (types(node(n)%type)%base /= b_integer) return
    kind = types(wanted)%kind
    if (kind == 0 .or. kind > 4 .or. types(node(n)%type)%kind <= kind) return
    if (is_unsigned(wanted) .or. is_unsigned(node(n)%type)) return
    if (.not. is_constant_expression(n)) return
    call find_value(n, value, is_known)
    if (.not. is_known) return
    value = ishft(value, -(8*kind - 1))              ! without the bits that fit
    if (value /= 0 .and. value /= ishft(-1_int64, -(8*kind - 1))) call reject(node(n)%token, 'too large for this kind')
  end subroutine check_range_of

  ! In the dialect gnu a constant text where a number or logical value is expected gives its bytes
  recursive subroutine fit_text(n, wanted)
    integer, intent(in) :: n, wanted
    integer :: base, a
    if (n == 0) return
    base = types(wanted)%base
    if (base > b_logical .or. base == b_unknown) return
    if (node(n)%kind == e_literal .and. base /= b_complex) then
      if (token(node(n)%token)%kind == k_boz) node(n)%type = wanted
    end if
    if (.not. is_extended) return
    if (types(node(n)%type)%base /= b_character .or. types(node(n)%type)%kind /= 1) return
    if (node(n)%kind == e_constructor .and. base /= b_character) then
      a = node(n)%child
      do while (a > 0)
        if (.not. is_hollerith(a)) return
        a = node(a)%next
      end do
      a = node(n)%child
      do while (a > 0)
        node(a)%type = wanted
        a = node(a)%next
      end do
      node(n)%type = wanted
      return
    end if
    if (base /= b_character .and. .not. converts_texts .and. is_quoted(n)) return
    if (node(n)%kind == e_name) then
      if (symbol(node(n)%symbol)%kind /= s_constant .or. symbol(node(n)%symbol)%start == 0 .or. node(n)%rank > 0) return
      a = symbol(node(n)%symbol)%start
      if (node(a)%kind /= e_literal) return
      node(n)%kind = e_literal
      node(n)%token = node(a)%token
    end if
    if (node(n)%kind == e_parentheses) call fit_text((node(n)%child), wanted)
    if (node(n)%kind == e_literal) node(n)%type = wanted
    if (node(n)%kind == e_parentheses) node(n)%type = node(node(n)%child)%type
  end subroutine fit_text

  function can_become_number(op, n) result(answer)   ! i == 4habcd and i == z'ff', with options only
    integer, intent(in) :: op, n
    logical :: answer
    answer = types(node(n)%type)%base /= b_character .and. .not. is_without_type(n)
    if (answer .or. op < op_equal .or. op > op_greater_equal) return
    answer = converts_texts
    if (is_without_type(n)) answer = takes_any_boz
  end function can_become_number

  function is_text_or_bits(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    answer = types(node(n)%type)%base == b_character .or. is_without_type(n)
  end function is_text_or_bits

  recursive function is_without_type(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    answer = .false.
    if (node(n)%kind == e_literal) answer = token(node(n)%token)%kind == k_boz
    if (node(n)%kind == e_parentheses) answer = is_without_type((node(n)%child))
  end function is_without_type

  recursive function is_quoted(n) result(answer)     ! a text such as 'abcd' and no 4habcd
    integer, intent(in) :: n
    logical :: answer
    answer = types(node(n)%type)%base == b_character
    if (node(n)%kind == e_parentheses) then
      answer = is_quoted((node(n)%child))
    else if (node(n)%kind == e_literal) then
      answer = token(node(n)%token)%kind /= k_hollerith .and. token(node(n)%token)%kind /= k_boz
    end if
  end function is_quoted

  ! i = .true. and l = 2 in the dialect gnu: the value n becomes int(n) or logical(n)
  subroutine fit_logical(n, wanted)
    integer, intent(in) :: n, wanted
    integer :: base, name, i, inner, head
    if (.not. is_extended) return
    base = types(wanted)%base
    i = types(node(n)%type)%base
    if (.not. (base == b_logical .and. i == b_integer .or. base == b_integer .and. i == b_logical)) return
    call enter_text(spelling, 'int', name)
    if (base == b_logical) call enter_text(spelling, 'logical', name)
    call new_node(e_empty, (node(n)%token), inner)
    i = node(n)%next
    node(inner) = node(n)
    node(inner)%next = 0
    call new_node(e_name, (node(n)%token), head)
    node(head)%next = inner
    node(n)%kind = e_intrinsic
    node(n)%child = head
    node(n)%last = inner
    node(n)%next = i
    node(n)%type = wanted
    node(n)%symbol = int(symbol(intrinsic_named(name))%value)
  end subroutine fit_logical

  subroutine round_down(n)                           ! the value n becomes int(n)
    integer, intent(in) :: n
    integer :: name, next, inner, head
    call enter_text(spelling, 'int', name)
    call new_node(e_empty, (node(n)%token), inner)
    next = node(n)%next
    node(inner) = node(n)
    node(inner)%next = 0
    call new_node(e_name, (node(n)%token), head)
    node(head)%next = inner
    node(n)%kind = e_intrinsic
    node(n)%child = head
    node(n)%last = inner
    node(n)%next = next
    node(n)%symbol = int(symbol(intrinsic_named(name))%value)
    call get_type(b_integer, default_integer, 0, 0, node(n)%type)
  end subroutine round_down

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
    if (node(a)%kind == e_call .and. base /= b_unknown) call reject(node(a)%token, 'the result of a function has no parts here')
    if (base == b_unknown) then
      call set_type(n, t_unknown, 0)
      return
    end if
    if (base /= b_derived) then
      type = 0
      if (name == n_kind) type = t_integer
      if (name == n_len .and. base == b_character) type = t_integer
      if (type > 0) call need_standard(node(node(a)%next)%token, 2003, 'the kind or the length of a value in this form')
      if (type > 0 .and. node(a)%symbol > 0 .and. (node(a)%kind == e_member .or. node(a)%kind == e_name .and. &
          token(node(a)%token)%kind == k_symbol)) then           ! x%k%kind
        if (symbol(node(a)%symbol)%is_fixed .or. node(a)%kind == e_name) &
          call reject(node(node(a)%next)%token, 'a parameter of a type is no variable')
      end if
      if ((name == n_re .or. name == n_im) .and. base == b_complex) call get_type(b_real, types(node(a)%type)%kind, 0, 0, type)
      if (type > 0) then
        if (name == n_re .or. name == n_im) &
          call need_standard(node(node(a)%next)%token, 2008, 'the parts of a complex number in this form')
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
    if (is_hidden(types(node(a)%type)%symbol, name) .or. is_hidden_parent(s)) call reject(node(node(a)%next)%token, &
        'private in its module')
    node(n)%symbol = s
    if (symbol(s)%kind == s_constant) then           ! x%k is a constant, whatever x is
      node(n)%kind = e_name
      node(n)%child = 0
      call set_type(n, symbol(s)%type, 0)
      return
    end if
    if (symbol(s)%is_procedure .or. symbol(s)%kind == s_binding .or. symbol(s)%kind == s_generic) then
      call set_type(n, t_procedure, 0)
      return
    end if
    if (node(a)%rank /= 0 .and. symbol(s)%rank /= 0 .and. .not. has_index) call reject(node(n)%token, 'an array of arrays')
    if (node(a)%rank /= 0 .and. (symbol(s)%is_allocatable .or. symbol(s)%is_pointer)) &
      call reject(node(node(a)%next)%token, 'an allocatable component or pointer of a whole array')
    call set_type(n, symbol(s)%type, symbol(s)%rank)
    if (symbol(s)%rank == 0 .and. .not. symbol(s)%is_fixed) node(n)%rank = node(a)%rank      ! a parameter is one for all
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
        call find_bounds(a, is_extended)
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

  function kind_behind(a) result(kind)               ! of the name a without a declaration: t(1:2) is a part of a text, f(1) a call
    integer, intent(in) :: a
    integer :: kind, first, type
    kind = s_function
    first = node(a)%next
    if (first == 0) return
    if (node(first)%kind /= e_section .or. node(first)%next > 0) return
    type = usual_type(unit_scope(current_scope), token(node(a)%token)%value)
    if (type <= 0) return
    if (types(type)%base == b_character) kind = s_variable
  end function kind_behind

  recursive subroutine find_arguments(n)
    integer, intent(in) :: n
    integer :: a, s, inner
    a = node(n)%child
    if (node(a)%kind == e_arguments) then ! t(4)(1, 2): type with parameters
      inner = node(a)%child
      if (node(inner)%kind == e_name) then
        s = find(token(node(inner)%token)%value)
        if (s > 0) then
          if (symbol(s)%kind == s_type) then
            call find_instance((node(inner)%next), s)
            node(a)%kind = e_name
            node(a)%child = node(inner)%next         ! for the len parameters
            node(a)%token = node(inner)%token
            call find_structure(n, s)
            return
          end if
        end if
      end if
    end if
    if (node(a)%kind == e_name) then
      s = find(token(node(a)%token)%value)
      if (s == 0) then
        if (is_extended .and. (token(node(a)%token)%value == w_short .or. token(node(a)%token)%value == w_long)) &
          call reject(node(a)%token, 'a procedure of former compilers, int is the one to use')
        call use_undeclared(token(node(a)%token)%value, node(a)%token, kind_behind(a), s)
      end if
      if (symbol(s)%kind == s_type) then
        call find_instance(0, s)
        call find_structure(n, s)
        return
      end if
      if (symbol(s)%kind == s_operator) then
        call find_operation_of(n, s)
        return
      end if
      if (symbol(s)%kind == s_variable) call make_function(n, s)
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

  recursive subroutine find_operation_of(n, s)       ! f(x, y), where f is an operator that was given to a template
    integer, intent(in) :: n, s
    integer :: a, b, place
    a = node(node(n)%child)%next
    if (a == 0) call reject(node(n)%token, 'needs an operand')
    b = node(a)%next
    if (node(a)%kind == e_named .or. node(max(b, 1))%kind == e_named) call reject(node(a)%token, 'an operator has no such names')
    call find_types(a)
    if (b > 0) call find_types(b)
    node(n)%child = a
    node(n)%token = symbol(s)%start
    place = current_scope
    call change_scope((symbol(s)%target))
    if (b == 0) then
      node(n)%kind = e_unary
      call find_unary(n, a)
    else
      node(n)%kind = e_binary
      call find_binary(n, a, b)
    end if
    call change_scope(place)
  end subroutine find_operation_of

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
    if (is_variable_of_host(s)) call reject(node(n)%token, 'a variable of the host is no function')
    symbol(s)%kind = s_function
    symbol(s)%is_external = .true.
  end subroutine make_function

  !> The statements of the host stand in front of its procedures. So f is a variable if they do not call it, and a module has none
  function is_variable_of_host(s) result(answer)
    integer, intent(in) :: s
    logical :: answer
    integer :: owner
    answer = .false.
    if (symbol(s)%argument > 0 .or. unit_scope(symbol(s)%scope) == unit_scope(current_scope)) return
    if (is_in_statement_function) return             ! only its arguments have a scope of their own
    owner = scope(unit_scope(symbol(s)%scope))%owner
    if (owner > 0) answer = symbol(owner)%kind == s_module .or. .not. (is_declaring .or. is_after_names)
  end function is_variable_of_host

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
        call find_bounds(i, is_extended)
      else if (node(i)%kind == e_empty .or. node(i)%kind == e_alternate .or. node(i)%kind == e_named) then
        call reject(node(i)%token, 'no index')
      else
        call find_types(i)
        if (is_unknown(i)) has_unknown_index = .true.
        if ((types(node(i)%type)%base /= b_integer .and. .not. is_unknown(i) .and. &
          .not. (is_extended .and. types(node(i)%type)%base == b_real)) .or. node(i)%rank > 1) &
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
    if (.not. has_unknown_index) call check_part(n)
  end subroutine find_index

  recursive subroutine find_bounds(n, takes_reals)   ! as gfortran for indices
    integer, intent(in) :: n
    logical, intent(in) :: takes_reals
    integer :: i
    i = node(n)%child
    do while (i > 0)
      if (node(i)%kind /= e_empty) then
        call find_types(i)
        if (.not. takes_reals .or. types(node(i)%type)%base /= b_real .or. node(i)%rank > 0) call need_scalar(i, b_integer)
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
    if (node(i)%kind /= e_section .or. node(i)%next > 0 .or. part(i, 3) > 0) call reject(node(n)%token, 'needs a range')
    call find_bounds(i, .false.)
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
      if (is_known .and. both .and. high - low < length_limit) then
        call get_type(b_character, types(node(a)%type)%kind, int(max(high - low + 1, 0_int64)), 0, type)
      else
        call get_type(b_character, types(node(a)%type)%kind, l_unknown, 0, type)
      end if
    end if
    call set_type(n, type, node(a)%rank)
    call check_range(n, int(types(node(a)%type)%length, int64))
  end subroutine find_substring

  recursive subroutine find_images(n, a)             ! a[2], a[2, team = t]
    integer, intent(in) :: n, a
    integer :: i, count, corank
    call find_types(a)
    i = node(a)%next
    count = 0
    do while (i > 0)
      if (node(i)%kind == e_named) then
        call need_standard(node(i)%token, 2018, 'the image of another team')
        call find_types((node(i)%child))
      else if (node(i)%kind == e_alternate) then
        call reject(node(i)%token, 'needs the number of an image')
      else
        call find_types(i)
        call need_scalar(i, b_integer)
        count = count + 1
      end if
      i = node(i)%next
    end do
    node(n)%symbol = node(a)%symbol
    call set_type(n, node(a)%type, node(a)%rank)
    if (is_unknown(a) .or. node(a)%kind == e_call) return
    corank = 0
    i = a
    if (node(i)%kind == e_element .or. node(i)%kind == e_part) i = node(i)%child
    if (node(i)%symbol > 0) corank = symbol(node(i)%symbol)%corank
    if (corank == 0 .and. node(i)%symbol > 0) then   ! the name stands for a coarray, or for a component of one
      if (symbol(node(i)%symbol)%is_associated) return
    end if
    if (corank == 0) call reject(node(a)%token, 'no coarray')
    if (corank /= count) call reject(node(n)%token, 'wrong number of codimensions')
  end subroutine find_images

  ! ------ Calls

  ! The procedure is known from the first part, or its name is looked for. A subroutine has the type 0
  ! A statement function is evaluated in the place of the call where a directive gives a construct copies of its variables
  function has_own_variables(definition, s) result(answer)
    integer, intent(in) :: definition, s
    logical :: answer
    logical :: is_hidden
    integer :: value, i, dummies
    answer = .false.
    i = current_scope
    do while (i > 0 .and. i /= symbol(s)%scope)
      if (scope(i)%region > 0) answer = .true.
      i = scope(i)%outer
    end do
    if (.not. answer) return
    answer = .false.
    is_hidden = .false.
    dummies = node(node(definition)%child)%next
    value = dummies
    do while (node(value)%next > 0)
      value = node(value)%next
    end do
    call look_for_own(value, s, dummies, value, answer, is_hidden)
    if (is_hidden) answer = .false.
  end function has_own_variables

  recursive subroutine look_for_own(n, s, dummies, value, answer, is_hidden)
    integer, intent(in) :: n, s, dummies, value
    logical, intent(inout) :: answer, is_hidden      ! is_hidden: a name means something else here
    integer :: child, seen
    if (node(n)%kind == e_name) then
      if (dummy_place(n, dummies, value) > 0) return
      seen = find(token(node(n)%token)%value)
      if (seen == 0) return
      if (scope(symbol(seen)%scope)%region > 0) answer = .true.
      if (scope(symbol(seen)%scope)%region == 0 .and. scope(symbol(seen)%scope)%is_block) is_hidden = .true.
      return
    end if
    child = node(n)%child
    do while (child > 0)
      call look_for_own(child, s, dummies, value, answer, is_hidden)
      child = node(child)%next
    end do
  end subroutine look_for_own

  function dummy_place(n, dummies, value) result(place)          ! which argument this name is, 0: none
    integer, intent(in) :: n, dummies, value
    integer :: place, i, d
    place = 0
    i = 0
    d = dummies
    do while (d /= value)
      i = i + 1
      if (token(node(d)%token)%value == token(node(n)%token)%value) place = i
      d = node(d)%next
    end do
  end function dummy_place

  recursive subroutine put_in_place(n, s)
    integer, intent(in) :: n, s
    integer :: dummies, value, copy, arguments
    dummies = node(node(symbol(s)%start)%child)%next
    value = dummies
    do while (node(value)%next > 0)
      value = node(value)%next
    end do
    arguments = node(node(n)%child)%next
    call copy_tree(value, copy)
    call put_arguments(copy, dummies, value, arguments)
    node(n)%kind = e_parentheses
    node(n)%symbol = 0
    node(n)%child = copy
    node(n)%last = copy
    call find_types(copy)
    node(n)%type = node(copy)%type
    node(n)%rank = node(copy)%rank
  end subroutine put_in_place

  recursive subroutine put_arguments(n, dummies, value, arguments)
    integer, intent(in) :: n, dummies, value, arguments
    integer :: child, a, i, place, copy
    if (node(n)%kind == e_name) then
      place = dummy_place(n, dummies, value)
      if (place == 0) return
      a = arguments
      do i = 2, place
        if (a > 0) a = node(a)%next
      end do
      if (a == 0) call reject(node(n)%token, 'an argument is missing')
      call copy_tree(a, copy)
      node(n)%kind = e_parentheses
      node(n)%child = copy
      node(n)%last = copy
      return
    end if
    child = node(n)%child
    do while (child > 0)
      call put_arguments(child, dummies, value, arguments)
      child = node(child)%next
    end do
  end subroutine put_arguments

  recursive subroutine find_call(n, is_statement)
    integer, intent(in) :: n
    logical, intent(in) :: is_statement
    integer :: a, e, s, object, type, name, generic, chosen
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
      if (types(node(object)%type)%is_class .and. is_on_other_image(object)) &
        call reject(node(object)%token, 'a polymorphic value of another image')
    else if (node(a)%kind /= e_name) then
      call reject(node(a)%token, 'no procedure')
    else
      name = token(node(a)%token)%value
      call check_ambiguity(name, node(a)%token)
      if (node(a)%symbol == 0) node(a)%symbol = find(name)
      if (node(a)%symbol == 0) call use_undeclared(name, node(a)%token, s_subroutine, node(a)%symbol)
    end if
    s = node(a)%symbol
    if (symbol(s)%kind == s_function .and. symbol(s)%start > 0 .and. .not. is_statement) then
      if (has_own_variables(symbol(s)%start, s)) then
        call put_in_place(n, s)
        return
      end if
    end if
    if (.not. is_statement .and. symbol(s)%kind == s_function .and. symbol(s)%scope == global_scope) &
      call check_outer_function(s, (node(a)%token))
    if (symbol(s)%kind == s_unknown) then
      call find_unknown_call(n)
      if (is_statement) node(n)%type = 0
      return
    end if
    if (symbol(s)%kind == s_variable .and. is_statement .and. .not. symbol(s)%is_procedure .and. symbol(s)%argument > 0 .and. &
        symbol(s)%is_undeclared) call make_subroutine(s, (node(a)%token))
    if (symbol(s)%kind == s_intrinsic) then
      if (is_statement .and. symbol(s)%result > 0) s = symbol(s)%result
      node(a)%symbol = s
      is_misused = is_statement
      if (intrinsic(int(symbol(s)%value))%result == x_nothing) is_misused = .not. is_statement
      if (is_misused .and. sees_unknown()) then      ! perhaps another procedure
        call find_unknown_call(n)
        if (is_statement) node(n)%type = 0
        return
      end if
      if (is_misused .and. .not. is_statement) call reject(node(n)%token, 'a subroutine has no value')
      if ((.not. is_misused .or. intrinsic(int(symbol(s)%value))%result == x_nothing) .and. &
          .not. (accepts_all .and. is_statement .and. has_number_for_text(n, int(symbol(s)%value)))) then
        call find_intrinsic(n, s)
        return
      end if
      name = token(node(a)%token)%value              ! call real(): a subroutine of the program
      e = find_in(global_scope, name)
      if (e == 0) e = find_in(unit_scope(current_scope), name)
      s = 0
      if (e > 0) s = entry(e)%symbol
      if (symbol(max(s, 1))%kind == s_intrinsic) s = 0
      if (s == 0) call use_undeclared(name, node(a)%token, s_subroutine, s)
      node(a)%symbol = s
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
        if (object == 0 .and. intrinsic_behind(s) > 0) then
          node(a)%symbol = intrinsic_behind(s)
          call find_intrinsic(n, (node(a)%symbol))
          return
        end if
        if (accepts_all .and. object == 0 .and. .not. is_statement) then
          s = type_behind(generic)                   ! of the host, for t(1, 2)
          if (s > 0) then
            call find_structure(n, s)
            return
          end if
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
      if (symbol(s)%is_abstract .and. is_procedure_kind(s)) call reject(node(a)%token, 'only an interface')
      if (symbol(s)%is_procedure) call note_use(s, .not. is_statement)
      call find_actuals(n)
      call check_call(n, s, object)
      if (object == 0) then
        call check_outer_call(s, (node(a)%token), current_scope)
        if (symbol(s)%called == 0) symbol(s)%called = node(a)%token
      end if
    end if
    if (object == 0) then
      if (.not. (is_in_statement_function .and. is_extended)) call note_call(n, s)
      chosen = chosen_variant(s)                     ! of declare variant
      if (chosen /= s) node(a)%symbol = chosen
      s = chosen
    end if
    node(n)%kind = e_call
    node(n)%symbol = s
    call set_result(n, s)
    call need_pure(s, node(a)%token)
    if (is_unknown(n) .and. is_statement) node(n)%type = 0
    if (node(n)%type == 0 .and. .not. is_statement) call find_unknown_result(n, s)
  end subroutine find_call

  function has_number_for_text(n, number) result(answer)         ! call fput(160): a subroutine of the program
    integer, intent(in) :: n, number
    logical :: answer
    integer :: a
    answer = .false.
    a = node(node(n)%child)%next
    if (a == 0 .or. intrinsic(number)%most == 0) return
    if (node(a)%kind /= e_literal) return
    answer = token(node(a)%token)%kind == k_integer .and. argument(intrinsic(number)%first)%bases == ishft(1, b_character)
  end function has_number_for_text

  subroutine choose_visible(generic, n, object, type, s)         ! also among the procedures with this name around the scope
    integer, intent(in) :: generic, n, object, type
    integer, intent(out) :: s
    integer :: g, before, e, name
    g = generic
    before = generic
    name = symbol(generic)%name
    if (find(name) > 0) then                         ! a type can stand in front of its generic name
      if (symbol(find(name))%generic == generic) before = find(name)
    end if
    e = entry_behind(name, 0)
    do while (e > 0)
      if (entry(e)%symbol == before) exit
      e = entry_behind(name, e)
    end do
    s = 0
    do while (g > 0 .and. s == 0)
      call choose_specific(g, n, object, type, s)
      call note_generic_call(g, (node(n)%token))
      if (type > 0) return
      g = 0
      if (e > 0) e = entry_behind(name, e)
      if (e > 0) then
        g = entry(e)%symbol
        if (symbol(g)%kind == s_type) then
          g = symbol(g)%generic
        else if (symbol(g)%kind /= s_generic) then
          g = 0
        end if
      end if
    end do
  end subroutine choose_visible

  subroutine make_subroutine(s, t)                   ! a dummy argument without a declaration that is called
    integer, intent(in) :: s, t
    if (scope(unit_scope(symbol(s)%scope))%needs_external) call reject_name(t, 'not declared')
    symbol(s)%kind = s_subroutine
    symbol(s)%type = 0
    symbol(s)%is_external = .true.
  end subroutine make_subroutine

  subroutine order_arguments(n, number)              ! by the names in the intrinsic function that is the interface
    integer, intent(in) :: n, number
    integer :: slot(12), a, next, last, count, place, i
    do i = 1, size(slot)
      slot(i) = 0
    end do
    count = 0
    a = node(node(n)%child)%next
    do while (a > 0)
      next = node(a)%next
      count = count + 1
      place = count
      if (node(a)%kind == e_named) place = place_of_name(number, token(node(a)%token)%value)
      if (place == 0) call reject(node(a)%token, 'no argument with this name')
      if (place > size(slot)) call reject(node(a)%token, 'too many arguments')
      if (slot(place) > 0) call reject(node(a)%token, 'argument given twice')
      slot(place) = a
      if (node(a)%kind == e_named) slot(place) = node(a)%child
      a = next
    end do
    last = node(n)%child
    do i = 1, size(slot)
      if (slot(i) == 0) cycle
      node(last)%next = slot(i)
      last = slot(i)
      node(last)%next = 0
    end do
  end subroutine order_arguments

  subroutine check_call(n, s, object)
    integer, intent(in) :: n, s, object
    integer :: procedure, actual
    logical :: fits, is_beyond
    procedure = interface_of(s)
    if (procedure == 0) then
      if (.not. has_unknown_target(s)) call reject(node(n)%token, 'the interface is not known')
      return
    end if
    if (symbol(procedure)%kind == s_intrinsic) then
      call order_arguments(n, int(symbol(procedure)%value))
      return
    end if
    call check_arguments(n, s, object, .false., fits)
    if (symbol(procedure)%arguments >= 0) return
    actual = node(node(n)%child)%next
    do while (actual > 0)
      if (node(actual)%kind == e_named) call reject(node(actual)%token, 'the interface has to be known for this')
      if (node(actual)%type > 0) then
        is_beyond = types(node(actual)%type)%base == b_any .or. node(actual)%rank < 0
        if (types(node(actual)%type)%is_class) is_beyond = .not. is_extended .or. node(actual)%rank < 0
        if (is_beyond) call reject(node(actual)%token, 'class needs a procedure with a known interface')
      end if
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

  subroutine find_specific_type(name, type)          ! of the result of a specific intrinsic function (16.8), whose name tells it
    integer, intent(in) :: name
    integer, intent(out) :: type
    integer :: first
    first = spelling%first(name)
    type = t_real
    select case (spelling%text%c(first))
    case ('i', 'l', 'm', 'n')
      type = t_integer
    case ('d')                                       ! all but dim
      if (spelling%text%c(first + 2) /= 'm') type = t_double
    case ('c')                                       ! all but cabs, cos and cosh
      if (spelling%text%c(first + 1) /= 'a' .and. spelling%text%c(first + 2) /= 's') type = t_complex
      if (spelling%text%c(first + 1) == 's') type = t_complex
    end select
  end subroutine find_specific_type

  subroutine find_unknown_result(n, s)               ! external :: f, f(x)
    integer, intent(in) :: n, s
    integer :: procedure, type
    procedure = interface_of(s)
    if (procedure > 0) then
      if (symbol(procedure)%kind == s_intrinsic) then
        call find_specific_type((symbol(procedure)%name), type)
        call set_type(n, type, 0)
        if (node(node(n)%child)%next > 0) node(n)%rank = node(node(node(n)%child)%next)%rank
        return
      end if
      if (symbol(procedure)%arguments < 0) then
        symbol(procedure)%type = usual_type(unit_scope(symbol(procedure)%scope), symbol(procedure)%name)
        if (symbol(procedure)%kind /= s_variable) symbol(procedure)%kind = s_function
      end if
      node(n)%type = symbol(procedure)%type
    end if
    if (node(n)%type == 0) call reject(node(n)%token, 'has no value')
  end subroutine find_unknown_result

  subroutine place_bits_last(n)                      ! iand(z'ff', k) has the type of k
    integer, intent(in) :: n
    integer :: head, a, b
    head = node(n)%child
    a = node(head)%next
    if (a == 0) return
    b = node(a)%next
    if (b == 0) return
    if (node(b)%next > 0 .or. node(a)%kind == e_named .or. node(b)%kind == e_named) return
    if (types(node(a)%type)%base /= b_typeless .or. types(node(b)%type)%base == b_typeless) return
    node(head)%next = b
    node(b)%next = a
    node(a)%next = 0
    node(n)%last = a
  end subroutine place_bits_last

  recursive subroutine find_actuals(n)
    integer, intent(in) :: n
    integer :: actual
    actual = node(node(n)%child)%next
    do while (actual > 0)
      if (node(actual)%kind == e_named) then
        call find_actual((node(actual)%child))
        call set_type(actual, node(node(actual)%child)%type, node(node(actual)%child)%rank)
      else if (node(actual)%kind /= e_alternate) then
        call find_actual(actual)
        if (node(actual)%kind == e_name .and. types(node(actual)%type)%base == b_procedure) call check_external(actual)
      end if
      actual = node(actual)%next
    end do
  end subroutine find_actuals

  subroutine check_external(n)                       ! the procedure as an argument. A pointer can also get one that is only called
    integer, intent(in) :: n
    integer :: s, w_entry
    s = node(n)%symbol
    if (s == 0) return
    if (symbol(s)%is_only_called .and. .not. accepts_all) call reject(node(n)%token, 'needs external')
    if (symbol(s)%scope /= global_scope .or. .not. is_procedure_kind(s) .or. symbol(s)%token <= node(n)%token) return
    call enter_text(spelling, 'entry', w_entry)      ! an entry of this procedure follows
    if (.not. is_inside(symbol(s)%inner) .and. token(symbol(s)%token - 1)%value /= w_entry) &
      call reject(node(n)%token, 'needs external')
  end subroutine check_external

  recursive subroutine find_actual(n)                ! a value, a variable or the name of a procedure
    integer, intent(in) :: n
    integer :: s
    if (node(n)%kind == e_name) then
      s = find(token(node(n)%token)%value)
      if (s > 0) then
        if (symbol(s)%is_doubled) call reject(node(n)%token, 'two modules have different procedures with this name')
        if (symbol(s)%kind == s_generic .and. symbol(s)%result > 0) then       ! a pointer that also is one of several procedures
          if (symbol(symbol(s)%result)%is_pointer) s = symbol(s)%result
        end if
        node(n)%symbol = s
        if (is_procedure_value(n) .and. .not. is_only_generic(s)) then
          if (symbol(s)%is_elemental .and. symbol(s)%kind /= s_intrinsic) &
            call reject(node(n)%token, 'an elemental procedure is not possible here')
          if (is_function_statement(s)) call reject(node(n)%token, 'a statement function can only be called')
          if (is_internal(s)) call need_standard(node(n)%token, 2008, 'an internal procedure was no argument')
          call set_type(n, t_procedure, 0)
          return
        end if
      end if
    end if
    is_actual = .true.
    call find_types(n)
    is_actual = .false.
  end subroutine find_actual

  ! call f(scale): an intrinsic function without a specific name is no argument (F2018 16.8), so this is a variable without
  ! a declaration
  function is_only_generic(s) result(answer)
    integer, intent(in) :: s
    logical :: answer
    integer :: name, place
    answer = .false.
    if (symbol(s)%kind /= s_intrinsic) return
    name = symbol(s)%name
    if (usual_type(unit_scope(current_scope), name) <= 0) return
    if (accepts_all) then                            ! intrinsic log
      place = current_scope
      do while (place > 1)
        if (find_in(place, name) > 0) return
        place = scope(place)%outer
      end do
    end if
    answer = has_no_specific_name(name)
  end function is_only_generic

  ! ------ Intrinsic procedures

  recursive subroutine find_intrinsic(n, s)
    integer, intent(in) :: n, s
    logical :: is_mask
    integer :: number, a, first, count, given, place, i
    integer :: skipped                               ! 1: behind the mask in the place of dim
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
    if (intrinsic(number)%rule == i_iand .or. intrinsic(number)%rule == i_ior .or. &
        intrinsic(number)%rule == i_ieor) call place_bits_last(n)
    if (accepts_all) call make_arguments_real(n, number)
    if (accepts_all) call make_arguments_whole(n, number)
    first = node(node(n)%child)%next
    do i = 1, size(slot)
      slot(i) = 0
    end do
    given = 0
    a = first
    do while (a > 0)
      given = given + 1
      a = node(a)%next
    end do
    count = 0
    skipped = 0
    a = first
    do while (a > 0)
      count = count + 1
      if (count > intrinsic(number)%most) call reject(node(n)%token, 'wrong number of arguments')
      place = count + skipped
      if (node(a)%kind == e_named) place = place_of_name(number, token(node(a)%token)%value)
      if (node(a)%kind == e_named) call use_other_name(symbol(s)%name, token(node(a)%token)%value, given, place)
      if (place == 0) call reject(node(a)%token, 'no argument with this name')
      is_mask = node(a)%type == t_team .or. base_of((node(a)%type)) == b_logical
      if (place < intrinsic(number)%count .and. is_mask) then  ! sum(a, mask)
        if (argument(intrinsic(number)%first + place - 1)%name == n_dim) place = place + 1
      end if
      if (place <= intrinsic(number)%count) then
        if (node(a)%kind /= e_named .and. place > 1 .and. slot(place) > 0) then           ! minloc(a, mask, kind)
          if (argument(intrinsic(number)%first + place - 2)%name == n_dim) skipped = 1
          place = place + skipped
        end if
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
    if (count <= intrinsic(number)%count) call leave_out_names(n, count, slot)
    if (count > intrinsic(number)%count) call leave_out_numbers(n)
    if (number == i_allocated .or. number == i_move_alloc) call find_object(slot(1))
    if (number == i_move_alloc) call find_object(slot(2))
    if (intrinsic(number)%class == c_impure) then
      if (is_in_pure(0) .or. concurrent_loops > 0) call reject(node(n)%token, 'the procedure has to be pure here')
    end if
    if (number == i_size) then
      if (node(slot(1))%rank == 0) call reject(node(slot(1))%token, 'no array')
    end if
    if (intrinsic(number)%count == 4) then
      if (argument(intrinsic(number)%first + 2)%name == n_tokens) call check_tokens(slot(3), slot(4))
    end if
    call check_values(n, number, symbol(s)%name, slot)
    call check_argument_rules(number, slot)
    call check_sizes(n, number, slot)
    call set_intrinsic_result(n, s, number, slot)
    call check_function_range(n)
  end subroutine find_intrinsic

  subroutine check_tokens(first, last)               ! texts of any length and their separators, or two positions
    integer, intent(in) :: first, last               ! last can be 0
    integer :: base
    base = types(node(first)%type)%base
    if (.not. has_attribute(first, .false.)) call reject(node(first)%token, 'is not allocatable')
    if (base == b_character .and. types(node(first)%type)%length /= l_deferred) &
      call reject(node(first)%token, 'needs a length with a colon')
    if (last == 0) then
      if (base == b_integer) call reject(node(first)%token, 'the last positions are missing')
      return
    end if
    if (.not. has_attribute(last, .false.)) call reject(node(last)%token, 'is not allocatable')
    if (types(node(last)%type)%base /= base) call reject(node(last)%token, 'other type than the tokens')
    if (base == b_character .and. types(node(last)%type)%length /= l_deferred) &
      call reject(node(last)%token, 'needs a length with a colon')
  end subroutine check_tokens

  ! f(x=a, y=b) becomes f(a, b), unless an argument between them is missing
  subroutine leave_out_numbers(n)                    ! max(a3 = x, a1 = y, a2 = z): the order does not matter
    integer, intent(in) :: n
    integer :: before, a, value
    before = node(n)%child
    do while (node(before)%next > 0)
      a = node(before)%next
      if (node(a)%kind == e_named) then
        value = node(a)%child
        node(value)%next = node(a)%next
        node(before)%next = value
        a = value
      end if
      before = a
    end do
    node(n)%last = before
  end subroutine leave_out_numbers

  subroutine sort_names(n, slot)                     ! reshape(shape = s, source = a, order = o): the names stay behind a gap
    integer, intent(in) :: n
    integer, intent(in) :: slot(:)
    integer :: a, i, last, next, given(12)
    logical :: has_gap
    do i = 1, size(slot)
      given(i) = 0
    end do
    a = node(node(n)%child)%next
    do while (a > 0)
      next = node(a)%next
      do i = 1, size(slot)
        if (slot(i) == a) given(i) = a
        if (node(a)%kind == e_named .and. slot(i) == node(a)%child) given(i) = a
      end do
      a = next
    end do
    last = node(n)%child
    has_gap = .false.
    do i = 1, size(slot)
      if (slot(i) == 0) has_gap = .true.
      if (slot(i) == 0) cycle
      a = given(i)
      if (a == 0) return
      if (.not. has_gap) a = slot(i)
      node(last)%next = a
      last = a
    end do
    node(last)%next = 0
    node(n)%last = last
  end subroutine sort_names

  subroutine leave_out_names(n, count, slot)
    integer, intent(in) :: n, count
    integer, intent(in) :: slot(:)
    integer :: i, last
    do i = 1, count
      if (slot(i) == 0) then
        call sort_names(n, slot)
        return
      end if
    end do
    last = node(n)%child
    do i = 1, count
      node(last)%next = slot(i)
      last = slot(i)
    end do
    node(last)%next = 0
    node(n)%last = last
  end subroutine leave_out_names

  subroutine add_other_name(procedure, name, place, given)
    character(len=*), intent(in) :: procedure, name
    integer, intent(in) :: place, given
    others = others + 1
    call enter_text(spelling, procedure, other_of(others))
    call enter_text(spelling, name, other_name(others))
    other_place(others) = place
    other_given(others) = given
  end subroutine add_other_name

  subroutine use_other_name(procedure, name, given, place)
    integer, intent(in) :: procedure, name, given    ! given: the number of arguments
    integer, intent(inout) :: place
    integer :: i
    do i = 1, others
      if (name /= other_name(i) .or. procedure /= other_of(i)) cycle
      if (given == other_given(i) .or. other_given(i) == 0) place = other_place(i)
    end do
  end subroutine use_other_name

  function place_of_name(number, name) result(place)
    integer, intent(in) :: number, name
    integer :: place, i
    place = 0
    do i = 1, intrinsic(number)%count
      if (argument(intrinsic(number)%first + i - 1)%name == name) place = i
    end do
    if (number == i_allocated .and. name == n_scalar) place = 1
    if (intrinsic(number)%most > 9) call find_numbered(name, place)
  end function place_of_name

  subroutine find_numbered(name, place)              ! max(a1 = 1, a2 = 2, a3 = 3)
    integer, intent(in) :: name
    integer, intent(inout) :: place
    integer :: i, first, digit
    first = spelling%first(name)
    if (spelling%text%c(first) /= 'a' .or. spelling%first(name + 1) - first < 2) return
    place = 0
    do i = first + 1, spelling%first(name + 1) - 1
      digit = index('0123456789', spelling%text%c(i)) - 1
      if (digit < 0) then
        place = 0
        return
      end if
      place = min(10*place + digit, 1000000)
    end do
  end subroutine find_numbered

  subroutine check_text_kind(number, a, first, is_text)
    integer, intent(in) :: number, a, first
    logical, intent(in) :: is_text                   ! nothing else can be the argument
    integer :: start, kind
    logical :: has_effect
    kind = types(node(a)%type)%kind
    start = first
    if (node(first)%kind == e_named) start = node(first)%child
    has_effect = intrinsic(number)%class == c_impure .or. intrinsic(number)%class == c_subroutine
    if (argument(intrinsic(number)%first + 1)%bases == 32) has_effect = .false.      ! but split
    if (types(node(start)%type)%base == b_character .and. types(node(start)%type)%kind /= kind .and. number /= i_transfer &
        .and. .not. has_effect) call reject(node(a)%token, 'other kind than the first text')
    if (kind > 1 .and. has_effect .and. is_text) call reject(node(a)%token, 'needs a text of the usual kind')
  end subroutine check_text_kind

  subroutine set_type_of_boz(a)                      ! complex(z'44', 1.0): a real, if there is another one, otherwise an integer
    integer, intent(in) :: a
    integer :: other
    other = node(a)%next
    call get_type(b_integer, 8, 0, 0, node(a)%type)
    if (other == 0) return
    if (types(node(other)%type)%base == b_real) node(a)%type = node(other)%type
  end subroutine set_type_of_boz

  subroutine check_intrinsic_argument(number, a, place, first)
    integer, intent(in) :: number, a, place, first
    integer :: row, base, wanted, start
    row = intrinsic(number)%first + place - 1
    base = base_of((node(a)%type))
    if (takes_any_boz .and. base == b_typeless .and. iand(argument(row)%bases, 256) == 0) then
      call set_type_of_boz(a)
      base = types(node(a)%type)%base
    end if
    if (argument(row)%bases == 2047 .and. base == b_typeless) call reject(node(a)%token, &
        'a constant without a type is not possible here')
    if (argument(row)%bases > 0) then
      if (iand(ishft(argument(row)%bases, -base), 1) == 0) then
        if (argument(row)%bases == 2) call reject(node(a)%token, 'needs an integer')
        if (argument(row)%bases == 32) call reject(node(a)%token, 'needs a text')
        call reject(node(a)%token, 'argument has the wrong type')
      end if
    else
      start = first
      if (node(first)%kind == e_named) start = node(first)%child
      if (is_extended .and. base <= b_real .and. base == types(node(start)%type)%base .and. &
          (is_unsigned(node(a)%type) .eqv. is_unsigned(node(start)%type))) then
        ! kinds can differ
      else if (is_extended .and. base == b_logical .and. intrinsic(number)%class == c_subroutine .and. &
               types(node(start)%type)%base == b_logical) then
        ! atomic_ref
      else if (base == b_typeless .and. (intrinsic(number)%rule == i_iand .or. intrinsic(number)%rule == i_ior .or. &
               intrinsic(number)%rule == i_ieor)) then
        ! and(k, z'ff')
      else if (.not. types_fit(node(a)%type, node(start)%type) .and. base /= b_nothing) then
        call reject(node(a)%token, 'other type than the first argument')
      end if
    end if
    if (base == b_character) call check_text_kind(number, a, first, argument(row)%bases == 32)
    wanted = argument(row)%want
    if (wanted == want_scalar .and. node(a)%rank > 0) call reject(node(a)%token, 'needs one value')
    if (wanted == want_array .and. node(a)%rank == 0) call reject(node(a)%token, 'needs an array')
    if (wanted == want_vector .and. node(a)%rank /= 1) call reject(node(a)%token, 'needs an array with one dimension')
  end subroutine check_intrinsic_argument

  subroutine widen_to_rest(n, count, type)           ! max(a, b, c, d): the arguments that have no slot
    integer, intent(in) :: n, count
    integer, intent(inout) :: type
    integer :: a, i, other
    a = node(node(n)%child)%next
    i = 0
    do while (a > 0)
      i = i + 1
      other = node(a)%type
      if (i > count .and. other > 0 .and. type > 0) then
        if ((types(type)%base == b_integer .or. types(type)%base == b_real) .and. types(other)%base == types(type)%base .and. &
            types(other)%kind > types(type)%kind) type = other
      end if
      a = node(a)%next
    end do
  end subroutine widen_to_rest

  subroutine widen_type(slot, type)                  ! the largest kind of all arguments, as gfortran
    integer, intent(in) :: slot(:)
    integer, intent(inout) :: type
    integer :: i, other
    if (type == 0) return
    if (types(type)%base == b_character) then
      call find_longest(slot, type)
      return
    end if
    if (types(type)%base /= b_integer .and. types(type)%base /= b_real) return
    do i = 2, size(slot)
      if (slot(i) == 0) cycle
      other = node(slot(i))%type
      if (other == 0) cycle
      if (types(other)%base == types(type)%base .and. types(other)%kind > types(type)%kind) type = other
    end do
  end subroutine widen_type

  subroutine find_longest(slot, type)                ! a text gets the length of the longest argument
    integer, intent(in) :: slot(:)
    integer, intent(inout) :: type
    integer :: i, length, other
    length = types(type)%length
    do i = 2, size(slot)
      if (slot(i) == 0) cycle
      if (node(slot(i))%type == 0) cycle
      other = types(node(slot(i))%type)%length
      if (length >= 0 .and. other >= 0) length = max(length, other)
      if (length < 0 .or. other < 0) length = l_unknown
    end do
    if (length /= types(type)%length) call change_length(type, length)
  end subroutine find_longest

  !> The type with the name of this generic procedure in a scope around it, 0: none
  function type_behind(generic) result(s)
    integer, intent(in) :: generic
    integer :: s, place, e
    s = 0
    place = scope(symbol(generic)%scope)%outer
    do while (place > 0 .and. s == 0)
      e = find_in(place, symbol(generic)%name)
      if (e > 0) s = entry(e)%symbol
      if (s > 0) then
        if (symbol(s)%kind == s_generic) s = symbol(s)%generic
      end if
      if (s > 0) then
        if (symbol(s)%kind /= s_type) return
      end if
      place = scope(place)%outer
    end do
  end function type_behind

  subroutine check_code(n)                           ! of a character of kind 1
    integer, intent(in) :: n
    integer(int64) :: code
    logical :: is_known
    if (types(node(n)%type)%base /= b_integer) return
    call find_value(n, code, is_known)
    if (.not. is_known) return
    if (code < 0 .or. code > 255) call object_to(node(n)%token, 'no character has this number')
  end subroutine check_code

  !> max(x, 1) is max(x, real(1, kind(x))) as an extension
  subroutine make_arguments_real(n, number)
    integer, intent(in) :: n, number
    integer :: a, value, first, kind, type, base
    logical :: is_real                               ! amax1 and so on: no integer in any argument
    is_real = intrinsic(number)%class == c_elemental .and. intrinsic(number)%most > 3
    if (is_real) is_real = argument(intrinsic(number)%first)%bases == ishft(1, b_real)
    select case (intrinsic(number)%rule)
    case (i_min, i_max, i_mod, i_modulo, i_dim, i_sign)
    case default
      if (.not. is_real) return
    end select
    first = node(node(n)%child)%next
    kind = 0
    if (is_real) kind = default_real
    if (is_real .and. intrinsic(number)%kinds == kinds_double) kind = default_double
    a = first
    do while (a > 0)
      value = a
      if (node(a)%kind == e_named) value = node(a)%child
      base = types(node(value)%type)%base
      if (base /= b_integer .and. base /= b_real) return
      if (base == b_real) kind = max(kind, types(node(value)%type)%kind)
      a = node(a)%next
    end do
    if (kind == 0) return
    if (intrinsic(number)%rule == i_sign .and. types(node(first)%type)%base == b_integer) return
    call get_type(b_real, kind, 0, 0, type)
    a = first
    do while (a > 0)
      value = a
      if (node(a)%kind == e_named) value = node(a)%child
      if (types(node(value)%type)%base == b_integer) then
        call convert_argument(value, type)
        node(a)%type = type
      end if
      a = node(a)%next
    end do
  end subroutine make_arguments_real

  subroutine make_arguments_whole(n, number)         ! amax0(x, y) is amax0(int(x), int(y))
    integer, intent(in) :: n, number
    integer :: a, value
    if (intrinsic(number)%class /= c_elemental .or. intrinsic(number)%most <= 3) return
    if (argument(intrinsic(number)%first)%bases /= ishft(1, b_integer)) return
    a = node(node(n)%child)%next
    do while (a > 0)
      value = a
      if (node(a)%kind == e_named) value = node(a)%child
      if (types(node(value)%type)%base == b_real) then
        call convert_argument(value, t_integer)
        node(a)%type = t_integer
      end if
      a = node(a)%next
    end do
  end subroutine make_arguments_whole

  subroutine set_intrinsic_result(n, s, number, slot)
    integer, intent(in) :: n, s, number
    integer, intent(in) :: slot(:)
    integer :: type, rank, kind, first, i, length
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
      select case (intrinsic(number)%rule)
      case (i_iand, i_ior, i_ieor)
        call widen_type(slot, type)
      case (i_min, i_max, i_mod, i_modulo, i_dim)
        call widen_type(slot, type)
        call widen_to_rest(n, intrinsic(number)%count, type)
      end select
      if (intrinsic(number)%count == 2 .and. symbol(s)%name == w_atan) call widen_type(slot, type)
      if (number == i_bit_size) then
        i = types(type)%kind
        call get_type(b_integer, i, 0, 0, type)
      end if
    case (x_integer, x_kind)
      call get_kind_of(node(n)%token, b_integer, default_integer, kind, type)
      if (number == i_c_sizeof) call get_type(b_integer, 8, 0, 0, type)
    case (x_unsigned)
      if (kind == 0) kind = default_integer
      call get_type(b_integer, max(kind, 0), 1, 0, type)
    case (x_long)
      if (first > 0 .and. intrinsic(number)%class == c_inquiry .and. intrinsic(number)%rule /= i_c_sizeof) then        ! loc(a)
        if (node(first)%kind == e_name) then
          i = node(first)%symbol
          if (.not. symbol(i)%is_target) symbol(i)%is_located = .true.
          symbol(i)%is_target = .true.
        end if
      end if
      call get_type(b_integer, 8, 0, 0, type)
    case (x_short)
      call get_type(b_integer, 2, 0, 0, type)
    case (x_real)
      call get_kind_of(node(n)%token, b_real, default_real, kind, type)
    case (x_real_first)
      i = default_real
      if (types(type)%base == b_complex) i = types(type)%kind
      call get_kind_of(node(n)%token, b_real, i, kind, type)
    case (x_round)
      i = types(type)%kind
      call get_kind_of(node(n)%token, b_real, i, kind, type)
    case (x_double)
      call get_type(b_real, default_double, 0, 0, type)
    case (x_double_complex)
      call get_type(b_complex, default_double, 0, 0, type)
    case (x_complex)
      call get_kind_of(node(n)%token, b_complex, default_real, kind, type)
    case (x_part)
      call make_real(type)
    case (x_absolute)
      if (types(type)%base == b_complex) call make_real(type)
    case (x_character)
      if (number == i_new_line) kind = types(type)%kind
      if (kind == 0) type = t_character
      if (kind > 0) call get_type(b_character, kind, 1, 0, type)
      if (kind <= 1 .and. first > 0) call check_code(first)
    case (x_logical)
      call get_kind_of(node(n)%token, b_logical, default_integer, kind, type)
    case (x_text)
      kind = 1
      if (first > 0 .and. types(max(type, 1))%base == b_character) kind = types(type)%kind
      length = l_unknown
      if (first > 0) call find_text_length(number, first, slot, length)
      call get_type(b_character, kind, length, 0, type)
    case (x_derived)
      type = symbol(s)%type
    case (x_nothing)
      type = 0
    case (x_special)
      call find_special_type(number, slot, type)
    end select
    call set_pattern_types(number, slot, type)
    rank = 0
    if (intrinsic(number)%class == c_elemental) call find_common_rank(n, rank)
    if (intrinsic(number)%class == c_reduction .or. intrinsic(number)%class == c_special) call find_rank(number, slot, type, rank)
    call set_type(n, type, rank)
    if (intrinsic(number)%rule == i_compiler_version) call become_text(n, "'GCC version 16.1.0 (ffc)'")   ! as __GNUC__
    if (intrinsic(number)%rule == i_compiler_options) call become_option(n)
  end subroutine set_intrinsic_result

  subroutine become_option(n)                        ! what compiler_options tells
    integer, intent(in) :: n
    if (newest_standard > 3000) call become_text(n, "'-std=gnu'")
    if (newest_standard == 1995) call become_text(n, "'-std=f1995'")
    if (newest_standard == 2003) call become_text(n, "'-std=f2003'")
    if (newest_standard == 2008) call become_text(n, "'-std=f2008'")
    if (newest_standard == 2018) call become_text(n, "'-std=f2018'")
    if (newest_standard == 2023) call become_text(n, "'-std=f2023'")
  end subroutine become_option

  subroutine become_text(n, text)                    ! a literal, so that it can stand where constants are needed
    integer, intent(in) :: n
    character(len=*), intent(in) :: text
    call add_text(text, node(n)%token)
    node(n)%kind = e_literal
    node(n)%child = 0
    call find_literal(n)
  end subroutine become_text

  subroutine find_text_length(number, first, slot, length)       ! of repeat and trim with constants
    integer, intent(in) :: number, first, slot(:)
    integer, intent(inout) :: length
    integer(int64) :: count
    integer :: text
    logical :: is_known
    if (number == i_trim) then
      text = first
      if (node(text)%kind == e_named) text = node(text)%child
      if (filled_length(text) >= 0) length = filled_length(text)
    end if
    if (number /= i_repeat .or. types(node(first)%type)%length < 0) return
    if (slot(2) == 0) return
    call find_value(slot(2), count, is_known)
    if (is_known .and. count >= 0 .and. count*types(node(first)%type)%length < 100000000) &
      length = int(count)*types(node(first)%type)%length
  end subroutine find_text_length

  subroutine set_pattern_types(number, slot, result)           ! real(z'3f800000'), ior(i, z'ff')
    integer, intent(in) :: number, slot(:), result
    integer :: i, a, type
    type = 0
    select case (intrinsic(number)%result)
    case (x_real, x_real_first, x_double, x_complex, x_double_complex)
      type = result
      if (types(type)%base == b_complex) call make_real(type)
    case default
      if (number == i_int) return
      do i = intrinsic(number)%count, 1, -1
        a = slot(i)
        if (a > 0) then
          if (types(max(node(a)%type, 1))%base == b_integer) type = node(a)%type
        end if
      end do
      if (type == 0) call get_type(b_integer, 8, 0, 0, type)
    end select
    do i = 1, intrinsic(number)%count
      a = slot(i)
      if (a > 0) then
        if (node(a)%kind == e_literal .and. types(max(node(a)%type, 1))%base == b_typeless) node(a)%type = type
      end if
    end do
  end subroutine set_pattern_types

  subroutine get_kind_of(t, base, usual, kind, type)
    integer, intent(in) :: t, base, usual, kind
    integer, intent(out) :: type
    if (kind == 0) call get_type(base, usual, 0, 0, type)
    if (kind > 0 .and. (base == b_real .or. base == b_complex)) call get_type(base, meant_kind(t, kind), 0, 0, type)
    if (kind > 0 .and. base /= b_real .and. base /= b_complex) call get_type(base, kind, 0, 0, type)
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
      if (.not. is_constant_expression(n)) call reject(node(n)%token, 'the kind has to be constant')
    end if
  end subroutine find_kind

  subroutine find_special_type(number, slot, type)
    integer, intent(in) :: number
    integer, intent(in) :: slot(:)
    integer, intent(inout) :: type
    integer :: a, b, i
    select case (intrinsic(number)%rule)
    case (i_matmul, i_dot_product)
      a = node(slot(1))%type
      b = node(slot(2))%type
      if ((types(a)%base == b_logical) .neqv. (types(b)%base == b_logical)) &
        call reject(node(slot(2))%token, 'the types do not fit together')
      if (types(a)%base /= b_logical) then
        call join_types(a, b, type)
      else if (types(b)%kind > types(a)%kind) then
        type = b
      end if
    case (i_transfer)
      type = node(slot(2))%type
      if (types(type)%length == l_assumed .or. types(type)%length == l_deferred) &
        call change_length(type, l_unknown)
    case (i_bessel)
      type = node(slot(2))%type
      if (slot(3) > 0) then
        type = node(slot(3))%type
        do i = 1, 3
          if (node(slot(i))%rank > 0) call reject(node(slot(i))%token, 'one value is needed here')
        end do
      end if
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
    case (i_shape, i_coshape, i_no_images)
      rank = 1
    case (i_lbound, i_ubound, i_lcobound, i_ucobound, i_this_image)
      rank = 1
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

  recursive function has_parameter(n) result(answer)           ! of a type or template, whose value comes later
    integer, intent(in) :: n
    logical :: answer
    integer :: child
    answer = is_unknown(n)
    if (node(n)%kind == e_name .and. node(n)%symbol > 0) then
      answer = symbol(node(n)%symbol)%start == 0 .and. symbol(node(n)%symbol)%kind /= s_intrinsic
      if (scope(symbol(node(n)%symbol)%scope)%owner > 0) then      ! kind parameters can start with a value
        if (symbol(scope(symbol(node(n)%symbol)%scope)%owner)%kind == s_type) answer = .true.
      end if
    end if
    child = node(n)%child
    do while (child > 0)
      if (.not. answer) answer = has_parameter(child)
      child = node(child)%next
    end do
  end function has_parameter

  recursive subroutine get_kind(n, base, kind)                 ! 0: a parameter of a derived type
    integer, intent(in) :: n, base
    integer, intent(out) :: kind
    integer(int64) :: value
    logical :: is_known
    call find_types(n)
    call need_scalar(n, b_integer)
    call find_value(n, value, is_known)
    kind = 0
    if (.not. is_known .and. pendings > 0) then      ! integer :: a(int(1_4)), where int also is a generic procedure
      call find_pending_bounds()
      call find_value(n, value, is_known)
    end if
    if (.not. is_known) then
      if (.not. is_constant_expression(n)) call reject(node(n)%token, 'has to be constant')
      if (.not. sees_unknown() .and. .not. has_parameter(n)) call reject(node(n)%token, 'the value of this kind is not known')
      return
    end if
    if (value > 0 .and. value < 1000) kind = int(value)
    if (.not. is_kind(base, kind) .and. has_parameter(n)) then     ! character(k, k + 1): only the values of an object count
      kind = 0
      return
    end if
    if (.not. is_kind(base, kind)) call reject(node(n)%token, 'unknown kind')
  end subroutine get_kind

  recursive subroutine find_type(n, type)            ! in front of the names of a declaration
    integer, intent(in) :: n
    integer, intent(out) :: type
    integer :: child, kind, word, base, spec, behind
    integer(int64) :: value
    child = node(n)%child
    word = token(node(n)%token)%value
    kind = default_integer
    if (word == w_real .or. word == w_complex) kind = default_real
    found_length = 0
    found_argument = .false.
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
      base = b_logical
      if (word == w_real) base = b_real
      if (word == w_complex) base = b_complex
      if (word == w_integer) base = b_integer
      if (word == w_unsigned) base = b_integer
      if (word == w_byte) then                       ! language gnu
        base = b_integer
        kind = 1
      end if
      if (word == w_double) then
        base = b_real
        kind = default_double
        if (token(node(n)%token + 1)%value == w_complex) base = b_complex
      end if
      if (child > 0) then
        if (node(child)%kind == r_kind_selector) child = node(child)%child
        if (token(node(n)%token + 1)%value == symbol_code('*', ' ') .and. base == b_complex) then
          call get_constant(child, value)            ! complex*16 has two parts of 8 bytes
          kind = 0
          if (value > 0 .and. value < 1000 .and. mod(value, 2_int64) == 0) kind = int(value/2)
          if (.not. is_kind(base, kind)) call reject(node(child)%token, 'unknown kind')
        else
          call get_kind(child, base, kind)
        end if
        if (base == b_real .or. base == b_complex) kind = meant_kind(node(n)%token, kind)
      end if
      call get_type(base, kind, 0, 0, type)
      if (word == w_unsigned) call get_type(b_integer, kind, 1, 0, type)
    case (r_char_length)                             ! character*8, a
      call find_text_type(n, type)
    case (r_declaration_type_spec)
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

  recursive subroutine find_derived_type(n, type)
    integer, intent(in) :: n
    integer, intent(out) :: type
    integer :: s, place, first
    call check_ambiguity(token(node(n)%token)%value, node(n)%token)
    s = find(token(node(n)%token)%value)
    if (s == 0) then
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
    if (symbol(s)%kind == s_type_name) then          ! an argument of a template
      type = symbol(s)%type
      found_argument = .true.
      return
    end if
    if (symbol(s)%kind == s_generic) then
      if (symbol(s)%generic == 0) symbol(s)%generic = type_behind(s)
      s = symbol(s)%generic
    end if
    if (s == 0) call reject(node(n)%token, 'no type')
    if (symbol(s)%kind == s_unknown) then
      type = t_unknown
      return
    end if
    if (symbol(s)%kind /= s_type) call reject(node(n)%token, 'no type')
    call note_host_type(s, node(n)%token)
    type = symbol(s)%type
    first = 0                                        ! behind the name
    if (node(n)%child > 0) first = node(node(n)%child)%next
    lacks_parameter = .false.
    call find_instance(first, s)
    if (lacks_parameter) call complain(node(n)%token, 'a parameter of the type is missing')
    type = symbol(s)%type
    if (has_lengths(s)) found_length = n
  end subroutine find_derived_type

  ! ------ Types with parameters
  !
  ! The declaration of a type with parameters is a pattern: its tree is kept as it was read. Each combination of its kind parameters
  ! gives a type of its own, whose kind parameters are constants. The len parameters are the first components of such a type, and
  ! bounds and lengths can refer to them.

  subroutine keep_pattern(n, type)                   ! n: the declaration, before its names are looked for
    integer, intent(in) :: n, type
    call copy_tree(n, symbol(type)%bounds)
  end subroutine keep_pattern

  recursive subroutine copy_tree(n, copy)
    integer, intent(in) :: n
    integer, intent(out) :: copy
    integer :: child, part, before
    call new_node((node(n)%kind), (node(n)%token), copy)
    node(copy)%behind = node(n)%behind
    before = 0
    child = node(n)%child
    do while (child > 0)
      call copy_tree(child, part)
      if (before == 0) node(copy)%child = part
      if (before > 0) node(before)%next = part
      node(copy)%last = part
      before = part
      child = node(child)%next
    end do
  end subroutine copy_tree

  function is_pattern(type) result(answer)           ! symbol of a type with parameters of its own or inherited
    integer, intent(in) :: type
    logical :: answer
    answer = symbol(type)%is_optional
  end function is_pattern

  function stands_in_pattern() result(answer)        ! only an instance shows whether the values fit
    logical :: answer
    integer :: s
    answer = .false.
    s = scope(current_scope)%owner
    if (s > 0) then
      if (symbol(s)%kind == s_type) answer = is_pattern(s)
    end if
  end function stands_in_pattern

  function has_lengths(type) result(answer)          ! an instance of a type with len parameters
    integer, intent(in) :: type
    logical :: answer
    integer :: t, e
    answer = .false.
    t = type
    do while (t > 0 .and. .not. answer)
      if (symbol(t)%inner == 0) return
      e = scope(symbol(t)%inner)%first
      do while (e > 0)
        if (symbol(entry(e)%symbol)%kind == s_component .and. symbol(entry(e)%symbol)%is_fixed) answer = .true.
        e = entry(e)%next
      end do
      t = symbol(t)%parent
    end do
  end function has_lengths

  recursive subroutine list_parameters(type, list, count)        ! those of the type that is extended come first
    integer, intent(in) :: type
    integer, intent(inout) :: list(:)
    integer, intent(inout) :: count
    integer :: e, s, first, t, i, place
    if (symbol(type)%parent > 0) call list_parameters(symbol(type)%parent, list, count)
    first = count + 1
    e = scope(symbol(type)%inner)%first
    do while (e > 0)
      s = entry(e)%symbol
      if (symbol(s)%kind == s_parameter .or. symbol(s)%kind == s_component .and. symbol(s)%is_fixed) then
        if (count == size(list)) call reject(symbol(type)%token, 'too many parameters')
        count = count + 1
        list(count) = s
      end if
      e = entry(e)%next
    end do
    ! type t(a, b) gives the order, not the declarations of a and b (F2023, 7.5.3.2)
    t = symbol(type)%token
    if (count <= first .or. t == 0) return
    if (.not. is_symbol_at(t + 1, '(')) return
    place = first
    t = t + 2
    do while (place < count .and. token(t)%kind == k_name)
      do i = place + 1, count
        if (symbol(list(i))%name /= token(t)%value) cycle
        s = list(place)
        list(place) = list(i)
        list(i) = s
        exit
      end do
      place = place + 1
      t = t + 2
    end do
  end subroutine list_parameters

  function is_symbol_at(t, c) result(answer)
    integer, intent(in) :: t
    character(len=1), intent(in) :: c
    logical :: answer
    answer = token(t)%kind == k_symbol
    if (answer) answer = token(t)%value == symbol_code(c, ' ')
  end function is_symbol_at

  ! The type with these parameters. It stays the pattern while a kind is not known, as in the declaration of the pattern itself
  recursive subroutine find_instance(first, type)
    integer, intent(in) :: first                     ! type-param-spec, or expressions as in t(4)(1, 2). 0: only usual values
    integer, intent(inout) :: type                   ! symbol
    integer :: list(parameter_limit)
    integer(int64) :: value(parameter_limit)
    logical :: is_given(parameter_limit), is_open(parameter_limit)       ! is_open: it has a value that is not known yet
    integer :: child, i, count, number
    if (.not. is_pattern(type)) then
      if (first > 0 .and. symbol(type)%inner > 0 .and. .not. symbol(type)%is_incomplete .and. .not. symbol(type)%is_known) &
        call complain(node(first)%token, 'the type has no parameters')
      call find_parameter_values(first)
      return
    end if
    count = 0
    call list_parameters(type, list, count)
    do i = 1, count
      is_given(i) = .false.
      is_open(i) = .false.
      value(i) = 0
    end do
    number = 0
    child = first
    do while (child > 0)
      if (node(child)%kind == r_type_param_spec) then
        call find_parameter_spec(child, list, count, number, value, is_given)
        is_open(number) = .true.
      else if (node(child)%kind == e_named) then
        call name_parameter(token(node(child)%token)%value, node(child)%token, list, count, number)
        call find_parameter((node(child)%child), list(number), value(number), is_given(number))
        is_open(number) = .true.
      else
        number = number + 1
        if (number > count) call reject(node(child)%token, 'too many parameters')
        call find_parameter(child, list(number), value(number), is_given(number))
        is_open(number) = .true.
      end if
      child = node(child)%next
    end do
    if (symbol(type)%bounds == 0) return             ! its declaration has not ended
    do i = 1, count
      if (is_given(i) .or. symbol(list(i))%is_value) cycle
      if (is_open(i)) return
      if (symbol(list(i))%start == 0) then
        if (first == 0) then
          lacks_parameter = .true.
          return
        end if
        if (stands_in_pattern()) return
        call reject(node(first)%token, 'a parameter of the type is missing')
      end if
      call find_usual_value(i, list, count, value, is_given)
      if (.not. is_given(i)) return
    end do
    do i = 1, count
      if (.not. is_given(i) .and. .not. symbol(list(i))%is_value) return
    end do
    call make_instance(type, list, value, count, i)
    type = i
  end subroutine find_instance

  subroutine find_usual_value(i, list, count, value, is_given)   ! integer, kind :: r = p + q with other parameters p and q
    integer, intent(in) :: i, list(:), count
    integer(int64), intent(inout) :: value(:)
    logical, intent(inout) :: is_given(:)
    integer :: k
    do k = 1, count
      if (.not. is_given(k) .or. symbol(list(k))%is_value) cycle
      symbol(list(k))%kind = s_constant
      symbol(list(k))%is_known = .true.
      symbol(list(k))%value = value(k)
    end do
    call find_value(symbol(list(i))%start, value(i), is_given(i))
    do k = 1, count
      if (k == i .or. .not. is_given(k) .or. symbol(list(k))%is_value) cycle
      symbol(list(k))%kind = s_parameter
      symbol(list(k))%is_known = .false.
    end do
  end subroutine find_usual_value

  recursive subroutine find_parameter_values(first)  ! for a type that is not known well enough
    integer, intent(in) :: first
    integer :: child, value
    child = first
    do while (child > 0)
      if (node(child)%kind == r_type_param_spec) then
        value = node(child)%child
        do while (value > 0)
          if (node(value)%kind == r_type_param_value .and. node(value)%child > 0) call find_or_pend((node(value)%child))
          value = node(value)%next
        end do
      end if
      child = node(child)%next
    end do
  end subroutine find_parameter_values

  recursive subroutine find_parameter_spec(n, list, count, number, value, is_given)      ! [ k = ] value
    integer, intent(in) :: n, list(:), count
    integer, intent(inout) :: number
    integer(int64), intent(inout) :: value(:)
    logical, intent(inout) :: is_given(:)
    integer :: part
    part = node(n)%child
    if (node(part)%kind /= r_type_param_value) then
      call name_parameter(token(node(part)%token)%value, node(part)%token, list, count, number)
      part = node(part)%next
    else
      number = number + 1
      if (number > count) call reject(node(n)%token, 'too many parameters')
    end if
    if (node(part)%child > 0) call find_parameter((node(part)%child), list(number), value(number), is_given(number))
    if (node(part)%child == 0 .and. .not. symbol(list(number))%is_value .and. .not. stands_in_pattern()) &
      call reject(node(part)%token, 'has to be constant')
  end subroutine find_parameter_spec

  subroutine name_parameter(name, t, list, count, number)
    integer, intent(in) :: name, t, list(:), count
    integer, intent(out) :: number
    integer :: i
    number = 0
    do i = 1, count
      if (symbol(list(i))%name == name) number = i
    end do
    if (number == 0) call reject(t, 'no parameter of this type')
  end subroutine name_parameter

  recursive subroutine find_parameter(n, s, value, is_known)
    integer, intent(in) :: n, s
    integer(int64), intent(out) :: value
    logical, intent(out) :: is_known
    value = 0
    is_known = .false.
    if (symbol(s)%is_value) then
      if (node(n)%kind /= e_empty .and. node(n)%kind /= e_section) call find_or_pend(n)
      return
    end if
    call find_types(n)
    call need_scalar(n, b_integer)
    call find_value(n, value, is_known)
    if (.not. is_known .and. .not. is_constant_expression(n)) call reject(node(n)%token, 'has to be constant')
  end subroutine find_parameter

  recursive subroutine make_instance(pattern, list, value, count, type)
    integer, intent(in) :: pattern, list(:), count
    integer(int64), intent(in) :: value(:)
    integer, intent(out) :: type
    integer :: parent, place, kept
    logical :: was_declaring
    parent = symbol(pattern)%parent
    if (parent > 0) then
      if (is_pattern(parent)) call make_instance((symbol(pattern)%parent), list, value, count, parent)
    end if
    type = symbol(pattern)%target
    do while (type > 0)
      if (symbol(type)%parent == parent .and. has_values(type, list, value, count)) return
      type = symbol(type)%target
    end do
    call enter_at(symbol(pattern)%scope, 0, s_type, symbol(pattern)%token, type)
    symbol(type)%name = symbol(pattern)%name
    symbol(type)%parent = parent
    symbol(type)%result = pattern
    symbol(type)%generic = symbol(pattern)%generic
    symbol(type)%is_sequence = symbol(pattern)%is_sequence
    symbol(type)%is_abstract = symbol(pattern)%is_abstract
    symbol(type)%target = symbol(pattern)%target
    symbol(pattern)%target = type
    call get_type(b_derived, 0, 0, type, symbol(type)%type)
    ! the names in it are those that were known where the pattern stands
    place = current_scope
    call change_scope((symbol(pattern)%scope))
    kept = found_length
    was_declaring = is_declaring
    is_declaring = .false.
    call open_scope(type)
    call fill_instance(pattern, type, list, value, count)
    call change_scope(place)
    found_length = kept
    is_declaring = was_declaring
  end subroutine make_instance

  function has_values(type, list, value, count) result(answer)   ! an instance has these kinds
    integer, intent(in) :: type, list(:), count
    integer(int64), intent(in) :: value(:)
    logical :: answer
    integer :: i, e
    answer = .true.
    do i = 1, count
      if (symbol(list(i))%is_value) cycle
      e = find_in(symbol(type)%inner, symbol(list(i))%name)
      if (e == 0) cycle
      if (symbol(entry(e)%symbol)%value /= value(i)) answer = .false.
    end do
  end function has_values

  recursive subroutine fill_instance(pattern, type, list, value, count)
    integer, intent(in) :: pattern, type, list(:), count
    integer(int64), intent(in) :: value(:)
    integer :: e, i, s, old, tree, part, child
    call copy_tree((symbol(pattern)%bounds), tree)
    e = scope(symbol(pattern)%inner)%first
    do while (e > 0)                                 ! the parent and the parameters
      old = entry(e)%symbol
      if (symbol(old)%kind == s_component .and. symbol(old)%parent > 0) then
        call copy_symbol(old, s)
        symbol(s)%parent = symbol(type)%parent
        symbol(s)%type = symbol(symbol(type)%parent)%type
      else if (symbol(old)%kind == s_parameter) then
        call copy_symbol(old, s)
        if (symbol(old)%is_value) then
          symbol(s)%kind = s_component
          symbol(s)%is_fixed = .true.
        else
          symbol(s)%kind = s_constant
          symbol(s)%is_known = .true.
          do i = 1, count
            if (symbol(list(i))%name == symbol(old)%name) symbol(s)%value = value(i)
          end do
        end if
      end if
      e = entry(e)%next
    end do
    part = node(tree)%child
    do while (part > 0)
      if (node(part)%kind == r_component_part) then
        child = node(part)%child
        do while (child > 0)
          if (node(child)%kind == r_data_component_def_stmt) call declare_again(child, pattern)
          child = node(child)%next
        end do
      end if
      part = node(part)%next
    end do
    e = scope(symbol(pattern)%inner)%first
    do while (e > 0)                                 ! procedures
      if (find_in(current_scope, entry(e)%name) == 0) call copy_symbol(entry(e)%symbol, s)
      e = entry(e)%next
    end do
    symbol(type)%first_specific = symbol(pattern)%first_specific
    symbol(type)%last_specific = symbol(pattern)%last_specific
  end subroutine fill_instance

  subroutine copy_symbol(old, s)                     ! into the current scope
    integer, intent(in) :: old
    integer, intent(out) :: s
    integer :: e, i, access
    e = find_in(symbol(old)%scope, symbol(old)%name)
    access = entry(e)%access
    call enter(symbol(old)%name, symbol(old)%kind, symbol(old)%token, s)
    symbol(s) = symbol(old)
    symbol(s)%scope = current_scope
    e = find_in(current_scope, symbol(old)%name)
    entry(e)%access = access
    if (symbol(s)%kind /= s_generic) return
    symbol(s)%first_specific = 0                     ! its procedures are those of this type
    symbol(s)%last_specific = 0
    i = symbol(old)%first_specific
    do while (i > 0)
      call add_specific(s, specific(i)%name, current_scope, 0)
      i = specific(i)%next
    end do
  end subroutine copy_symbol

  recursive subroutine declare_again(n, pattern)     ! components, as in the pattern but with other kinds
    integer, intent(in) :: n, pattern
    integer :: child, type, s, own, part, length, shape, usual_shape, usual_length, e
    child = node(n)%child
    call find_type(child, type)
    usual_length = found_length
    usual_shape = 0
    child = node(child)%next
    do while (child > 0)
      if (node(child)%kind == r_component_attr_spec .and. node(child)%child > 0) then
        if (node(node(child)%child)%kind == r_component_array_spec) usual_shape = node(child)%child
      else if (node(child)%kind == r_component_decl) then
        part = node(child)%child
        e = find_in(symbol(pattern)%inner, token(node(part)%token)%value)
        call copy_symbol(entry(e)%symbol, s)
        own = type
        shape = usual_shape
        found_length = usual_length
        part = node(part)%next
        do while (part > 0)
          if (node(part)%kind == r_component_array_spec) shape = part
          if (node(part)%kind == r_char_length) then
            call find_length(part, length)
            call change_length(own, length)
          end if
          if (node(part)%kind == r_component_initialization) then
            symbol(s)%start = node(part)%child
            call find_actual((node(part)%child))
          end if
          part = node(part)%next
        end do
        symbol(s)%type = own
        symbol(s)%length = found_length
        symbol(s)%bounds = shape
        if (shape > 0 .and. symbol(s)%shape == a_explicit) call find_bounds_again(shape, s)
      end if
      child = node(child)%next
    end do
  end subroutine declare_again

  recursive subroutine find_bounds_again(shape, s)
    integer, intent(in) :: shape, s
    integer :: n, bound
    integer(int64) :: lower, upper
    logical :: is_known, both
    symbol(s)%elements = 1
    symbol(s)%lower = 1
    n = node(shape)%child
    do while (n > 0)
      if (node(n)%kind == r_explicit_shape_spec) then
        bound = node(n)%child
        lower = 1
        is_known = .true.
        if (node(bound)%next > 0) then
          call find_types((node(bound)%child))
          call find_value((node(bound)%child), lower, is_known)
          bound = node(bound)%next
        end if
        call find_types((node(bound)%child))
        call find_value((node(bound)%child), upper, both)
        if (is_known) symbol(s)%lower = lower
        if (is_known .and. both .and. symbol(s)%elements >= 0) then
          symbol(s)%elements = symbol(s)%elements*max(upper - lower + 1, 0_int64)
        else
          symbol(s)%elements = -1
        end if
      end if
      n = node(n)%next
    end do
  end subroutine find_bounds_again

  recursive subroutine find_or_pend(n)
    integer, intent(in) :: n
    if (names_are_known(n)) then
      call find_types(n)
      call need_scalar(n, b_integer)
    else
      call pend(n)
    end if
  end subroutine find_or_pend

  recursive subroutine find_text_type(selector, type)          ! 0: no selector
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
        length = l_deferred
      end if
    case default
      length = l_unknown
      call find_or_pend(n)
      found_length = n                               ! behind the types in it
      if (node(n)%type == 0) return
      call find_value(n, value, is_known)
      if (.not. is_known) return
      if (value > 2147483647) return                 ! for allocate, which then finds no memory
      length = int(max(value, 0_int64))
      found_length = 0
    end select
  end subroutine find_length

end module expression_types
