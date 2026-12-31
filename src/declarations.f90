! Specification parts: every declared name becomes a symbol.
!
! Attributes, types and shapes of a name can come from several statements. A symbol without a type is one that waits for it. The end of
! a specification part completes them, and expressions with names that come later are found when all procedures of the unit are known.
module declarations
  use, intrinsic :: iso_fortran_env, only: int64
  use symbols, only: find_outward, replace_type
  use tree, only: e_unary, e_call, e_member, e_element, e_part, e_substring
  use references, only: is_target
  use tree, only: e_parentheses
  use tree, only: e_binary
  use tree, only: e_named
  use tree, only: e_intrinsic
  use intrinsics, only: intrinsic
  use intrinsics, only: c_elemental, c_reduction
  use messages, only: object_to, year_at, is_extended, accepts_all
  use fortran_tokens, only: hints, k_symbol, k_name, k_boz, k_end, takes_any_boz, add_name, spelling, token, symbol_code, is_lost, &
                            statement, statements, statement_of
  use names, only: enter_text, enter_name
  use messages, only: complain, reject, reject_name, need_standard, need_extension
  use tree, only: node, new_node, child_of_kind, e_constructor, e_name, e_arguments
  use rule_numbers, only: r_directive_declaration_stmt
  use value_checks, only: check_loops
  use part_checks, only: check_rank, check_constant_size, check_constant_part
  use shared_names, only: are_same_text, label_behind, has_other_label, is_omp_include, read_text_statement
  use rule_numbers, only: r_bind_entity
  use rule_numbers, only: r_derived_type_spec
  use rule_numbers, only: r_use_stmt, r_implicit_part, r_implicit_stmt, r_import_stmt, r_access_stmt, r_type_declaration_stmt, &
                          r_derived_type_def, r_interface_block, r_external_stmt, r_stmt_function_stmt, &
                          r_procedure_declaration_stmt, r_parameter_stmt, r_dimension_stmt, r_allocatable_stmt, r_pointer_stmt, &
                          r_target_stmt, r_optional_stmt, r_value_stmt, r_protected_stmt, r_contiguous_stmt, r_codimension_stmt, &
                          r_intent_stmt, r_save_stmt, r_volatile_stmt, r_asynchronous_stmt, r_bind_stmt, r_intrinsic_stmt, &
                          r_common_stmt, r_enum_def, r_enumeration_type_def, r_namelist_stmt, r_generic_stmt, r_entry_stmt, &
                              r_final_procedure_stmt, &
                          r_include_stmt, r_data_stmt, r_data_stmt_set, r_data_stmt_object, r_static_stmt, r_automatic_stmt, &
                              r_cray_pointer_stmt, &
                              r_old_initialization, r_equivalence_stmt, r_equivalence_set, r_equivalence_object, &
                              r_format_stmt, r_execution_part, r_assignment_stmt, &
                          r_implicit_none_spec, r_letter_spec, r_intrinsic_type_spec, r_coarray_spec, r_upper_cobound, &
                              r_array_spec, &
                          r_assumed_size_spec, r_implied_shape_spec, r_assumed_implied_spec, r_assumed_rank_spec, &
                          r_deferred_shape_spec, r_common_block_object, r_namelist_group_object, r_attr_spec, &
                          r_component_attr_spec, r_access_spec, r_language_binding_spec, r_rank_clause, r_entity_decl, &
                          r_component_decl, r_component_array_spec, r_char_length, r_initialization, r_component_initialization, &
                          r_explicit_coshape_spec, r_deferred_coshape_spec, r_explicit_shape_spec, r_assumed_shape_spec, &
                          r_implied_shape_or_assumed_size_spec, r_lower_bound, r_type_attr_spec, r_end_type_stmt, &
                          r_component_part, r_type_bound_procedure_part, r_type_param_def_stmt, r_private_components_stmt, &
                          r_sequence_stmt, r_proc_component_def_stmt, r_data_component_def_stmt, r_type_param_decl, &
                          r_type_param_attr_spec, &
                          r_type_bound_procedure_stmt, r_type_bound_generic_stmt, r_binding_attr, r_enumerator_def_stmt, &
                          r_enumeration_enumerator_stmt, r_proc_attr_spec, r_proc_component_attr_spec, r_proc_interface, &
                          r_proc_decl, r_end_interface_stmt, r_procedure_stmt, r_interface_body, r_prefix, r_function_stmt, &
                          r_specification_part, r_dummy_arg, r_suffix, r_integer_type_spec, r_declaration_type_spec, &
                          r_template_construct, r_requirement_construct, r_template_instantiate_stmt, &
                          r_templated_subp_instantiate_stmt, r_instantiation_arg_spec, r_template_specification_part, &
                          r_template_subprogram_part, r_module_subprogram_part, r_internal_subprogram_part, &
                              r_templated_func_subprogram, &
                          r_templated_subp_specification_part, r_function_subprogram, r_subroutine_subprogram, &
                          r_subroutine_stmt, r_separate_module_subprogram, r_deferred_type_declaration_stmt, &
                          r_deferred_const_decl_stmt, r_deferred_proc_decl_stmt, r_deferred_const_attr_spec, &
                          r_deferred_const_entity_decl, r_require_stmt, r_call_stmt
  use constant_values, only: find_value, is_constant_expression, filled_length, has_wrapped
  use tree, only: e_literal
  use symbols, only: global_scope, &
                     l_unknown
  use expressions, only: is_symbol
  use references, only: note_variant, find_component, intrinsic_named, types_fit, is_protected, is_unknown, compare_interfaces, &
      compare_values, same_types, &
                        tell_difference, dummy_at
  use array_sizes, only: count_elements
  use shared_names, only: use_module, set_entry_access, generic_name, enter_procedure, enter_generic, word_of, &
                          use_instance, set_access, has_body, need_module
  use templates, only: is_argument_name, operator_argument, find_body_of, find_requirement_of, enter_template, &
               enter_templates, is_templated, read_actuals, find_same_instance, add_instance, &
                       enter_actuals, name_of_template, instance, closing
  use expression_types, only: find_types, find_actual, get_constant, need_scalar, find_type, find_length, names_are_known, pend, &
                              pend_target, can_convert, fit_value, fit_logical, set_usual_type, is_declaring, sized, found_length, &
                                  found_argument, &
                                  keep_pattern, &
                                  copy_tree, find_pending, prefix_type, prefix_result, &
                                  is_pattern, stands_in_pattern
  use symbols, only: tell_types, b_logical, b_real, b_complex, b_unknown, t_real, t_double
  use argument_hints, only: follow_hints
  use symbols, only: usual_type, a_assumed, a_assumed_size, a_deferred, a_explicit, a_implied, access_usual, access_private, &
                     access_public, add_specific, any_rank, b_character, b_derived, b_integer, b_nothing, b_procedure, &
                     place_of_result, specific, specifics, change_length, current_scope, enter, &
                     enter_alias, enter_at, entry, find, find_in, get_type, intent_in, &
                     intent_inout, intent_none, intent_out, is_procedure_kind, l_assumed, l_deferred, leave_scope, open_scope, &
                     s_binding, s_component, s_constant, s_function, s_generic, s_group, s_intrinsic, s_module, s_parameter, &
                     s_program, s_subroutine, s_type, s_variable, scope, set_usual_types, symbol, t_integer, t_procedure, types, &
                     unit_scope, s_unknown, sees_unknown, s_template, change_scope, open_block, resume_scope, &
                     forget_entry, forget_procedure, last_entry
  use declared_directives, only: check_described
  implicit none
  private
  public :: open_declarations, find_coshape, declare_all, declare_procedure, declare_entries, complete_names, declare_contained, &
            move_declarations, make_instance_of

  integer :: w_only, w_end, w_contains
  integer :: w_integer, w_real, w_complex, w_logical, w_character, w_double, w_byte, w_private, w_public, w_protected, &
    w_parameter, w_allocatable, w_intent, w_dimension, w_save, w_external, w_in, w_out, &
             w_inout, w_pointer, w_target, w_optional, w_value, w_contiguous, w_codimension, w_intrinsic, w_recursive, w_pure, &
             w_elemental, w_impure, w_module, w_none, w_type, w_nopass, w_deferred, w_pass, w_len, w_entry, w_abstract, w_extends, &
             w_non_recursive, w_volatile, w_non_overridable, w_asynchronous, w_bind, w_simple, w_static, w_automatic

  integer :: whole_part = 0                          ! the specification that is being read
  integer :: this_statement                          ! with the variables that are declared

  type :: attribute_record                           ! of all names in a statement
    logical :: is_parameter, is_allocatable, is_external, is_saved, is_pointer, is_target, is_optional, is_value, is_contiguous
    logical :: is_protected, is_intrinsic, has_no_pass, is_deferred, is_automatic, is_volatile, is_asynchronous
    logical :: is_bound
    integer :: intent, access, pass
    integer :: shape, coshape                        ! nodes, 0: none
  end type attribute_record

contains

  subroutine open_declarations()
    call enter_text(spelling, 'only', w_only)
    call enter_text(spelling, 'integer', w_integer)
    call enter_text(spelling, 'real', w_real)
    call enter_text(spelling, 'complex', w_complex)
    call enter_text(spelling, 'logical', w_logical)
    call enter_text(spelling, 'character', w_character)
    call enter_text(spelling, 'double', w_double)
    call enter_text(spelling, 'byte', w_byte)
    call enter_text(spelling, 'private', w_private)
    call enter_text(spelling, 'public', w_public)
    call enter_text(spelling, 'protected', w_protected)
    call enter_text(spelling, 'parameter', w_parameter)
    call enter_text(spelling, 'allocatable', w_allocatable)
    call enter_text(spelling, 'intent', w_intent)
    call enter_text(spelling, 'dimension', w_dimension)
    call enter_text(spelling, 'save', w_save)
    call enter_text(spelling, 'external', w_external)
    call enter_text(spelling, 'in', w_in)
    call enter_text(spelling, 'out', w_out)
    call enter_text(spelling, 'inout', w_inout)
    call enter_text(spelling, 'pointer', w_pointer)
    call enter_text(spelling, 'end', w_end)
    call enter_text(spelling, 'contains', w_contains)
    call enter_text(spelling, 'target', w_target)
    call enter_text(spelling, 'optional', w_optional)
    call enter_text(spelling, 'value', w_value)
    call enter_text(spelling, 'contiguous', w_contiguous)
    call enter_text(spelling, 'codimension', w_codimension)
    call enter_text(spelling, 'intrinsic', w_intrinsic)
    call enter_text(spelling, 'recursive', w_recursive)
    call enter_text(spelling, 'non_recursive', w_non_recursive)
    call enter_text(spelling, 'pure', w_pure)
    call enter_text(spelling, 'static', w_static)
    call enter_text(spelling, 'automatic', w_automatic)
    call enter_text(spelling, 'simple', w_simple)
    call enter_text(spelling, 'elemental', w_elemental)
    call enter_text(spelling, 'impure', w_impure)
    call enter_text(spelling, 'module', w_module)
    call enter_text(spelling, 'none', w_none)
    call enter_text(spelling, 'type', w_type)
    call enter_text(spelling, 'nopass', w_nopass)
    call enter_text(spelling, 'pass', w_pass)
    call enter_text(spelling, 'len', w_len)
    call enter_text(spelling, 'entry', w_entry)
    call enter_text(spelling, 'deferred', w_deferred)
    call enter_text(spelling, 'abstract', w_abstract)
    call enter_text(spelling, 'extends', w_extends)
    call enter_text(spelling, 'volatile', w_volatile)
    call enter_text(spelling, 'asynchronous', w_asynchronous)
    call enter_text(spelling, 'bind', w_bind)
    call enter_text(spelling, 'non_overridable', w_non_overridable)
  end subroutine open_declarations

  recursive subroutine declare_all(specification)    ! 0: no specification part
    integer, intent(in) :: specification
    integer :: n, before
    if (specification == 0) return
    is_declaring = .true.
    if (node(specification)%kind /= r_implicit_part) whole_part = specification
    n = node(specification)%child
    before = 0
    do while (n > 0)
      select case (node(n)%kind)
      case (r_use_stmt)
        call use_module(n, node(specification)%child)
      case (r_implicit_part)
        call declare_all(n)
      case (r_implicit_stmt)
        call set_implicit(n)
      case (r_import_stmt)                           ! see scope%import and check_imported
      case (r_access_stmt)                           ! set_access comes last
        call need_module(node(n)%token)
      case (r_type_declaration_stmt)
        call declare_variables(n)
      case (r_derived_type_def)
        call declare_type(n)
        call set_implicit_again(node(specification)%child)
      case (r_interface_block)
        call declare_interfaces(n)
      case (r_external_stmt)
        call declare_external(n)
      case (r_stmt_function_stmt)
        if (is_statement_function(n)) then
          call declare_statement_function(n)
        else
          call move_assignments(specification, before, n)
          return
        end if
      case default
        call declare_other(n)
      end select
      before = n
      n = node(n)%next
    end do
    n = node(specification)%child
    do while (n > 0)
      if (node(n)%kind == r_import_stmt) call check_imported(n)
      n = node(n)%next
    end do
  end subroutine declare_all

  subroutine check_imported(n)                       ! import a, b: none of them can mean something else here
    integer, intent(in) :: n
    integer :: child, e, t
    child = node(n)%child
    do while (child > 0)
      if (node(child)%kind == 0 .and. token(node(child)%token)%kind == k_name) then
        e = find_in(current_scope, word_of(child))
        t = node(child)%token
        if (e > 0) t = max(t, symbol(entry(e)%symbol)%token)
        if (e > 0) call complain(t, 'this scope has the name already')
      end if
      child = node(child)%next
    end do
  end subroutine check_imported

  recursive subroutine declare_parts(n)              ! names of an equivalence statement never mean variables of the host
    integer, intent(in) :: n
    integer :: child, name, s, e
    child = node(n)%child
    do while (child > 0)
      if (node(child)%kind == r_equivalence_set .or. node(child)%kind == r_equivalence_object) then
        call declare_parts(child)
      else
        name = child
        do while (node(name)%child > 0)
          name = node(name)%child
        end do
        if (token(node(name)%token)%kind /= k_name) return
        e = find_in(current_scope, word_of(name))
        if (e > 0) then
          s = entry(e)%symbol
        else
          call get_name(name, s)
        end if
        if (s > 0) symbol(s)%is_shared = .true.
        return
      end if
      child = node(child)%next
    end do
  end subroutine declare_parts

  recursive subroutine declare_other(n)
    integer, intent(in) :: n
    integer :: use_stmt, name
    select case (node(n)%kind)
    case (r_procedure_declaration_stmt)
      call declare_procedures(n)
    case (r_parameter_stmt)
      call set_parameters(n)
    case (r_dimension_stmt, r_allocatable_stmt, r_pointer_stmt, r_target_stmt, r_optional_stmt, r_value_stmt, r_protected_stmt, &
          r_contiguous_stmt, r_codimension_stmt, r_intent_stmt, r_save_stmt, r_volatile_stmt, r_asynchronous_stmt, r_bind_stmt, &
          r_static_stmt, r_automatic_stmt)
      if (node(n)%kind == r_save_stmt .and. node(n)%child == 0) then
        if (scope(current_scope)%saves_all) call need_extension(node(n)%token, 'save is given already')
        scope(current_scope)%saves_all = .true.
      end if
      call set_attributes(n)
    case (r_cray_pointer_stmt)
      call declare_cray_pointers(n)
    case (r_intrinsic_stmt)
      call declare_intrinsic(n)
    case (r_common_stmt)
      call declare_common(n)
    case (r_enum_def)
      call declare_enum(n)
    case (r_enumeration_type_def)
      call declare_enumeration(n)
    case (r_namelist_stmt)
      call declare_group(n)
    case (r_generic_stmt)
      call declare_generic(n)
    case (r_entry_stmt)
      call declare_entry_names(n)
    case (r_include_stmt)                            ! nobody has replaced it by the file
      if (is_omp_include(n)) then
        call read_text_statement('use omp_lib', r_use_stmt, use_stmt)
        call use_module(use_stmt, use_stmt)
      else
        scope(current_scope)%has_unknown = .true.
      end if
    case (r_equivalence_stmt)
      call declare_parts(n)
    case (r_template_construct, r_requirement_construct)
      call enter_template(n)
    case (r_template_instantiate_stmt, r_templated_subp_instantiate_stmt)
      call declare_instance(n)
    case (r_deferred_const_decl_stmt)
      call declare_deferred_constant(n)
    case (r_deferred_type_declaration_stmt, r_deferred_proc_decl_stmt, r_require_stmt)     ! read with the instantiation
    case (r_directive_declaration_stmt)              ! the others when all types are known
      call enter_text(spelling, 'variant', name)
      if (token(node(n)%token + 2)%value == name) call note_variant(node(n)%token + 2)
    case (r_data_stmt, r_format_stmt)                ! when all types are known
    case default
      call reject(node(n)%token, 'declaration not supported')
    end select
  end subroutine declare_other

  ! a(i) = b has the syntax of a statement function. If a is an array, it is the first executable statement, and so is what follows it
  subroutine move_assignments(specification, before, first)
    integer, intent(in) :: specification, before, first
    integer :: n, last, part
    n = first
    last = first
    do while (n > 0)
      if (node(n)%kind == r_stmt_function_stmt) then
        call make_assignment(n)
      else if (node(n)%kind /= r_data_stmt .and. node(n)%kind /= r_format_stmt .and. node(n)%kind /= r_entry_stmt) then
        call reject(node(n)%token, 'a declaration behind the first statement')
      end if
      last = n
      n = node(n)%next
    end do
    part = node(specification)%next
    if (part > 0) then
      if (node(part)%kind /= r_execution_part) part = 0
    end if
    if (part == 0) then
      call new_node(r_execution_part, (node(first)%token), part)
      node(part)%next = node(specification)%next
      node(specification)%next = part
    end if
    node(last)%next = node(part)%child
    node(part)%child = first
    if (before == 0) node(specification)%child = 0
    if (before > 0) node(before)%next = 0
  end subroutine move_assignments

  subroutine make_assignment(n)                      ! from the parts a, i, b to a(i), b
    integer, intent(in) :: n
    integer :: argument, element
    call new_node(e_arguments, (node(n)%token), element)
    node(element)%child = node(n)%child
    argument = node(n)%child
    do while (node(node(argument)%next)%next > 0)
      node(argument)%kind = e_name
      argument = node(argument)%next
    end do
    node(argument)%kind = e_name
    node(element)%next = node(argument)%next
    node(argument)%next = 0
    node(n)%child = element
    node(n)%kind = r_assignment_stmt
  end subroutine make_assignment

  function is_statement_function(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    integer :: e, s, name
    answer = .false.
    name = word_of(node(n)%child)
    e = find_in(current_scope, name)
    if (e == 0) then
      if (usual_type(current_scope, name) == 0) return
      s = find(name)
      answer = s == 0
      if (s > 0) answer = symbol(s)%kind == s_intrinsic .or. symbol(s)%scope == global_scope
      return
    end if
    s = entry(e)%symbol
    answer = symbol(s)%kind == s_variable .and. symbol(s)%rank == 0 .and. symbol(s)%argument == 0 .and. &
             .not. symbol(s)%is_allocatable .and. &
             .not. symbol(s)%is_pointer .and. .not. symbol(s)%is_procedure .and. .not. entry(e)%is_used
  end function is_statement_function

  subroutine declare_statement_function(n)           ! f(x) = x + 1
    integer, intent(in) :: n
    integer :: child, s, count, outside, dummy, dummy_type
    child = node(n)%child
    call get_name(child, s)
    outside = scope(current_scope)%owner
    if (outside > 0) then
      if (symbol(outside)%result == s) call complain(node(child)%token, 'the function that this stands in has this name')
      if (symbol(outside)%kind == s_module) call reject(node(child)%token, 'no statement function in a module')
    end if
    if (symbol(s)%type == 0) call set_usual_type(s, node(child)%token)
    symbol(s)%kind = s_function
    symbol(s)%is_pure = .true.
    call copy_tree(n, symbol(s)%start)               ! as it was read
    node(n)%symbol = s
    call open_scope(s)
    count = 0
    child = node(child)%next
    do while (node(child)%next > 0)
      count = count + 1
      if (word_of(child) == symbol(s)%name) call complain(node(child)%token, 'an argument with the name of the function')
      outside = find(word_of(child))
      dummy_type = 0
      if (outside > 0) then
        if (symbol(outside)%kind == s_variable) dummy_type = symbol(outside)%type
        if (symbol(outside)%rank /= 0 .and. symbol(outside)%scope == symbol(s)%scope) &
          call object_to(node(child)%token, 'an array has this name (F2023, 19.4)')
      end if
      call enter(word_of(child), s_variable, node(child)%token, dummy)
      symbol(dummy)%argument = count
      symbol(dummy)%intent = intent_in
      symbol(dummy)%type = dummy_type
      if (dummy_type == 0) call set_usual_type(dummy, node(child)%token)
      child = node(child)%next
    end do
    symbol(s)%arguments = count
    call leave_scope()
  end subroutine declare_statement_function

  ! implicit type(t(4)) (o): the kinds of t are only known behind its definition
  subroutine set_implicit_again(first)
    integer, intent(in) :: first
    integer :: n, statement, letter, type
    logical :: is_open
    is_open = .false.
    do letter = 1, 26
      type = scope(current_scope)%usual_type(letter)
      if (type <= 0) cycle
      if (types(type)%base /= b_derived) cycle
      if (is_pattern(types(type)%symbol)) is_open = .true.
    end do
    if (.not. is_open) return
    n = first
    do while (n > 0)
      if (node(n)%kind == r_implicit_stmt) call set_implicit(n)
      if (node(n)%kind == r_implicit_part) then
        statement = node(n)%child
        do while (statement > 0)
          if (node(statement)%kind == r_implicit_stmt) call set_implicit(statement)
          statement = node(statement)%next
        end do
      end if
      n = node(n)%next
    end do
  end subroutine set_implicit_again

  ! implicit type(t) (a), and t follows here, so it is not the t of the host
  subroutine enter_later_type(n)
    integer, intent(in) :: n
    integer :: part, name, word, s
    if (n == 0 .or. whole_part == 0) return
    if (node(n)%kind /= r_derived_type_spec) return
    word = token(node(n)%token)%value
    if (find_in(current_scope, word) > 0 .or. find(word) == 0) return
    part = node(whole_part)%child
    do while (part > 0)
      if (node(part)%kind == r_derived_type_def) then
        name = node(node(part)%child)%child
        do while (node(name)%kind /= 0 .and. node(name)%next > 0)
          name = node(name)%next
        end do
        if (word_of(name) == word) then
          call enter_at(current_scope, word, s_type, node(n)%token, s)
          call get_type(b_derived, 0, 0, s, symbol(s)%type)
          symbol(s)%is_known = .true.
          return
        end if
      end if
      part = node(part)%next
    end do
  end subroutine enter_later_type

  subroutine set_implicit(n)                         ! implicit none, implicit real (a-h, o-z)
    integer, intent(in) :: n
    integer :: spec, range, letter, first, last, type
    logical :: clears_types
    spec = node(n)%child
    clears_types = spec == 0
    do while (spec > 0)
      if (node(spec)%kind == r_implicit_none_spec) then
        if (word_of(spec) == w_external) scope(current_scope)%needs_external = .true.
        if (word_of(spec) == w_type) clears_types = .true.
      else
        range = node(spec)%child
        if (node(range)%kind == r_letter_spec) then  ! integer (a-h): no node for a type without a kind
          call new_node(r_intrinsic_type_spec, (node(spec)%token), range)
          node(range)%next = node(spec)%child
        end if
        call enter_later_type((node(range)%child))
        call find_type(range, type)
        range = node(range)%next
        do while (range > 0)
          call find_letter(node(range)%child, first)
          last = first
          if (node(node(range)%child)%next > 0) call find_letter(node(node(range)%child)%next, last)
          if (last < first) call reject(node(range)%token, 'letters in the wrong order')
          do letter = max(first, 1), last            ! 0: $
            scope(current_scope)%usual_type(letter) = type
            scope(current_scope)%usual_length(letter) = found_length
          end do
          range = node(range)%next
        end do
      end if
      spec = node(spec)%next
    end do
    if (.not. clears_types) return
    if (scope(current_scope)%has_no_types) call complain(node(n)%token, 'implicit none is given already')
    scope(current_scope)%has_no_types = .true.
    do letter = 1, 26
      scope(current_scope)%usual_type(letter) = 0
    end do
  end subroutine set_implicit

  subroutine find_letter(n, letter)                  ! 1 for a
    integer, intent(in) :: n
    integer, intent(out) :: letter
    letter = ichar(spelling%text%c(spelling%first(word_of(n)))) - ichar('a') + 1
    if (accepts_all .and. letter == ichar('$') - ichar('a') + 1) then
      letter = 0
      return
    end if
    if (letter < 1 .or. letter > 26) call reject(node(n)%token, 'no letter')
  end subroutine find_letter

  ! ------ Names and their attributes

  subroutine get_name(n, s)                          ! of the unit, as a variable if it is new
    integer, intent(in) :: n
    integer, intent(out) :: s
    integer :: e
    e = find_in(current_scope, word_of(n))
    if (e == 0) then
      call enter(word_of(n), s_variable, node(n)%token, s)
      return
    end if
    s = entry(e)%symbol
    if (entry(e)%is_used) call reject(node(n)%token, 'comes from a module')
  end subroutine get_name

  subroutine clear_attributes(attributes)
    type(attribute_record), intent(out) :: attributes
    attributes%is_parameter = .false.
    attributes%is_allocatable = .false.
    attributes%is_external = .false.
    attributes%is_saved = .false.
    attributes%is_automatic = .false.
    attributes%is_pointer = .false.
    attributes%is_target = .false.
    attributes%is_optional = .false.
    attributes%is_value = .false.
    attributes%is_contiguous = .false.
    attributes%is_protected = .false.
    attributes%is_intrinsic = .false.
    attributes%has_no_pass = .false.
    attributes%is_deferred = .false.
    attributes%intent = intent_none
    attributes%is_volatile = .false.
    attributes%is_bound = .false.
    attributes%is_asynchronous = .false.
    attributes%access = 0
    attributes%pass = 0
    attributes%shape = 0
    attributes%coshape = 0
  end subroutine clear_attributes

  subroutine read_attribute(n, attributes)
    integer, intent(in) :: n
    type(attribute_record), intent(inout) :: attributes
    integer :: word
    word = word_of(n)
    call check_attribute(n, word, attributes)
    if (word == w_parameter) then
      attributes%is_parameter = .true.
    else if (word == w_allocatable) then
      attributes%is_allocatable = .true.
    else if (word == w_external) then
      attributes%is_external = .true.
    else if (word == w_save .or. word == w_static) then
      attributes%is_saved = .true.
    else if (word == w_automatic) then
      attributes%is_automatic = .true.
    else if (word == w_dimension) then
      attributes%shape = node(n)%child
    else if (word == w_intent) then
      call read_intent(node(n)%child, attributes%intent)
    else
      call read_more(n, word, attributes)
    end if
  end subroutine read_attribute

  subroutine check_attribute(n, word, attributes)    ! against those in front of it
    integer, intent(in) :: n, word
    type(attribute_record), intent(in) :: attributes
    logical :: is_twice, is_excluded
    is_twice = (word == w_parameter .and. attributes%is_parameter) .or. (word == w_allocatable .and. attributes%is_allocatable) &
               .or. (word == w_external .and. attributes%is_external) .or. (word == w_save .and. attributes%is_saved) &
               .or. (word == w_automatic .and. attributes%is_automatic) .or. (word == w_pointer .and. attributes%is_pointer) &
               .or. (word == w_target .and. attributes%is_target) .or. (word == w_optional .and. attributes%is_optional) &
               .or. (word == w_value .and. attributes%is_value) .or. (word == w_contiguous .and. attributes%is_contiguous) &
               .or. (word == w_protected .and. attributes%is_protected) .or. (word == w_volatile .and. attributes%is_volatile) &
               .or. (word == w_intent .and. attributes%intent /= intent_none) .or. (word == w_dimension .and. attributes%shape > 0)
    if (is_twice) call object_to(node(n)%token, 'attribute given twice')
    is_excluded = (word == w_save .and. (attributes%is_automatic .or. attributes%is_parameter)) .or. &
                  ((word == w_automatic .or. word == w_parameter) .and. attributes%is_saved)
    if (is_excluded) call reject(node(n)%token, 'excluded by another attribute')
  end subroutine check_attribute

  subroutine read_intent(n, intent)
    integer, intent(in) :: n
    integer, intent(inout) :: intent
    if (word_of(n) == w_in) intent = intent_in
    if (word_of(n) == w_out) intent = intent_out
    if (word_of(n) == w_inout .or. node(n)%behind > node(n)%token + 1) intent = intent_inout
  end subroutine read_intent

  subroutine read_more(n, word, attributes)
    integer, intent(in) :: n, word
    type(attribute_record), intent(inout) :: attributes
    if (word == w_pointer) then
      attributes%is_pointer = .true.
    else if (word == w_target) then
      attributes%is_target = .true.
    else if (word == w_optional) then
      attributes%is_optional = .true.
    else if (word == w_value) then
      attributes%is_value = .true.
    else if (word == w_contiguous) then
      attributes%is_contiguous = .true.
    else if (word == w_protected) then
      attributes%is_protected = .true.
    else if (word == w_intrinsic) then
      attributes%is_intrinsic = .true.
    else if (word == w_codimension) then
      attributes%coshape = n
    else if (word == w_nopass) then
      attributes%has_no_pass = .true.
    else if (word == w_deferred) then
      attributes%is_deferred = .true.
    else if (word == w_pass) then
      if (node(n)%child > 0) attributes%pass = word_of(node(n)%child)
    else if (word == w_volatile) then
      attributes%is_volatile = .true.
    else if (word == w_asynchronous) then
      attributes%is_asynchronous = .true.
    else if (word /= w_bind .and. word /= w_non_overridable) then
      call reject(node(n)%token, 'attribute not supported')
    end if
  end subroutine read_more

  subroutine find_procedure_pointer(s)               ! external and pointer: as with procedure()
    integer, intent(in) :: s
    if (.not. symbol(s)%is_external .or. .not. symbol(s)%is_pointer .or. symbol(s)%inner > 0) return
    if (this_statement > 0) call need_standard(max(node(this_statement)%token, symbol(s)%token), 2003, 'a procedure was no pointer')
    symbol(s)%kind = s_variable
    symbol(s)%is_external = .false.
    symbol(s)%is_procedure = .true.
    symbol(s)%target = 0
  end subroutine find_procedure_pointer

  subroutine add_attributes(s, attributes)           ! to those from other statements
    integer, intent(in) :: s
    type(attribute_record), intent(in) :: attributes
    call refuse_twice(s, attributes)
    if (attributes%is_bound) symbol(s)%is_bound = .true.
    if (attributes%is_allocatable) symbol(s)%is_allocatable = .true.
    if (attributes%is_saved .and. symbol(s)%argument > 0) then
      if (this_statement > 0) call complain(node(this_statement)%token, 'a dummy argument cannot be saved')
    end if
    if (attributes%is_saved .and. symbol(s)%common /= 0 .and. this_statement > 0) &
      call complain(node(this_statement)%token, 'a variable of a common block cannot have save')
    if (attributes%is_pointer .and. is_procedure_kind(s) .and. symbol(s)%is_abstract .and. this_statement > 0) &
      call complain(node(this_statement)%token, 'an abstract interface is no pointer')
    if (attributes%is_saved) then
      symbol(s)%is_saved = .true.
      symbol(s)%is_kept = .false.
    end if
    if (attributes%is_automatic) symbol(s)%is_automatic = .true.
    if (attributes%is_pointer) symbol(s)%is_pointer = .true.
    if (attributes%is_target) symbol(s)%is_target = .true.
    if (attributes%is_volatile) symbol(s)%is_volatile = .true.
    if (attributes%is_asynchronous) symbol(s)%is_asynchronous = .true.
    if (attributes%is_optional) symbol(s)%is_optional = .true.
    if (attributes%is_value) symbol(s)%is_value = .true.
    if (attributes%is_contiguous) symbol(s)%is_contiguous = .true.
    if (attributes%is_protected) symbol(s)%is_protected = .true.
    if (attributes%has_no_pass) symbol(s)%has_no_pass = .true.
    if (attributes%is_deferred) symbol(s)%is_deferred = .true.
    if (attributes%intent /= intent_none) symbol(s)%intent = attributes%intent
    if (attributes%is_volatile .and. attributes%intent == intent_in) &
      call reject(node(this_statement)%token, 'intent (in) cannot be volatile')
    if (attributes%pass > 0) symbol(s)%pass = attributes%pass
    if (attributes%coshape > 0 .and. symbol(s)%corank == 0) call find_coshape(s, attributes%coshape)
    if (symbol(s)%argument == 0) then
      if (attributes%intent /= intent_none .or. attributes%is_optional .or. attributes%is_value) then
        if (.not. can_become_dummy()) call reject(symbol(s)%token, 'no dummy argument')
      end if
    end if
    if (this_statement > 0) symbol(s)%declared = node(this_statement)%token
    call find_procedure_pointer(s)
  end subroutine add_attributes

  subroutine refuse_twice(s, attributes)             ! an attribute that s has from another statement
    integer, intent(in) :: s
    type(attribute_record), intent(in) :: attributes
    logical :: is_twice
    is_twice = attributes%is_allocatable .and. symbol(s)%is_allocatable .or. attributes%is_pointer .and. symbol(s)%is_pointer .or. &
               attributes%is_target .and. symbol(s)%is_target .or. attributes%is_optional .and. symbol(s)%is_optional .or. &
               attributes%is_contiguous .and. symbol(s)%is_contiguous .or. attributes%is_bound .and. symbol(s)%is_bound .or. &
               attributes%is_value .and. symbol(s)%is_value .or. attributes%is_protected .and. symbol(s)%is_protected
    if (is_twice) call reject(node(this_statement)%token, 'attribute given twice')
  end subroutine refuse_twice

  function can_become_dummy() result(answer)         ! of an entry statement that follows
    logical :: answer
    integer :: owner
    owner = scope(current_scope)%owner
    answer = .false.
    if (owner > 0) answer = is_procedure_kind(owner)
  end function can_become_dummy

  subroutine find_coshape(s, n)                      ! n: the declaration or attribute with [2:4, 0:*] or [:, :]
    integer, intent(in) :: s, n
    symbol(s)%corank = 0
    symbol(s)%cobounds = 0
    call read_coshape(s, n)
    if (symbol(s)%corank == 0) symbol(s)%corank = 1
    call check_rank(s, node(n)%token)
  end subroutine find_coshape

  recursive subroutine read_coshape(s, n)
    integer, intent(in) :: s, n
    integer :: child, bound
    child = node(n)%child
    do while (child > 0)
      if (node(child)%kind == r_coarray_spec) call read_coshape(s, child)
      if (node(child)%kind == r_deferred_coshape_spec) symbol(s)%corank = symbol(s)%corank + 1
      if (node(child)%kind == r_explicit_coshape_spec) then
        symbol(s)%cobounds = child
        symbol(s)%corank = 1
        bound = node(child)%child
        do while (bound > 0)
          if (node(bound)%kind == r_upper_cobound) symbol(s)%corank = symbol(s)%corank + 1
          if (names_are_known(node(bound)%child)) then
            call find_types((node(bound)%child))
            call need_scalar((node(bound)%child), b_integer)
          else
            call pend((node(bound)%child))
          end if
          bound = node(bound)%next
        end do
      end if
      child = node(child)%next
    end do
  end subroutine read_coshape

  subroutine set_attributes(n)                       ! target :: a, b(3)
    integer, intent(in) :: n
    type(attribute_record) :: attributes
    integer :: child, name, s, shape, before
    this_statement = n
    call clear_attributes(attributes)
    child = node(n)%child
    if (node(n)%kind == r_intent_stmt) then
      call read_intent(child, attributes%intent)
      child = node(child)%next
    else if (node(n)%kind == r_bind_stmt) then
      call find_binding_names(child)
      attributes%is_bound = .true.
      child = node(child)%next
    else if (node(n)%kind /= r_dimension_stmt .and. node(n)%kind /= r_codimension_stmt) then
      call read_attribute(n, attributes)
    end if
    before = 0
    do while (child > 0)
      if (is_shape(node(child)%kind)) then           ! behind the name in a dimension statement
        call find_shape(child, before)
      else
        name = child
        if (node(child)%child > 0) name = node(child)%child
        if (token(node(child)%token)%value == symbol_code('/', ' ')) then
          shape = 0
          node(child)%symbol = current_scope         ! for the check of names for C
          if (attributes%is_saved .and. scope(current_scope)%is_block) &
            call complain(node(child)%token, 'a common block cannot be saved in a block')
        else if ((node(n)%kind == r_volatile_stmt .or. node(n)%kind == r_asynchronous_stmt) .and. find(word_of(name)) > 0) then
          shape = 0                                  ! also for a variable of a module or the host
          s = symbol(find(word_of(name)))%kind
          if (s == s_subroutine .or. s == s_program .or. s == s_module .or. s == s_type) &
            call reject(node(name)%token, 'no variable')
          if (node(n)%kind == r_volatile_stmt) symbol(find(word_of(name)))%is_volatile = .true.
          if (node(n)%kind == r_asynchronous_stmt) symbol(find(word_of(name)))%is_asynchronous = .true.
        else
          call get_name(name, s)
          if (symbol(s)%kind == s_function .and. symbol(s)%inner > 0 .and. .not. symbol(s)%is_external .and. &
              .not. symbol(s)%is_module_procedure) call reject(node(child)%token, 'a statement function has no attributes')
          call add_attributes(s, attributes)
          if (node(child)%kind == r_bind_entity) node(child)%symbol = s
          before = s
          shape = 0
          if (name /= child) shape = node(name)%next
          if (shape > 0) then
            if (is_shape(node(shape)%kind)) then
              call find_shape(shape, s)
            else if (node(shape)%kind == r_deferred_shape_spec) then
              call find_shape(child, s)
            else
              call find_coshape(s, child)
            end if
          end if
        end if
      end if
      child = node(child)%next
    end do
  end subroutine set_attributes

  function is_shape(kind) result(answer)             ! in parentheses behind a name, with all dimensions in one node
    integer, intent(in) :: kind
    logical :: answer
    answer = kind == r_array_spec .or. kind == r_assumed_size_spec .or. kind == r_implied_shape_spec .or. &
             kind == r_assumed_implied_spec .or. kind == r_assumed_rank_spec
  end function is_shape

  subroutine set_parameters(n)                       ! parameter (a = 1)
    integer, intent(in) :: n
    integer :: child, name, s
    child = node(n)%child
    do while (child > 0)
      name = node(child)%child
      call get_name(name, s)
      if (symbol(s)%kind /= s_variable .or. symbol(s)%argument > 0) call reject(node(name)%token, 'cannot be a constant')
      if (symbol(s)%start > 0) call reject(node(name)%token, 'the variable has a value already')
      if (symbol(s)%type == 0) then
        call set_usual_type(s, node(name)%token)
        symbol(s)%is_undeclared = .true.             ! until integer :: a follows
      end if
      symbol(s)%kind = s_constant
      node(name)%symbol = s
      call find_start(s, (node(name)%next), .false.)
      child = node(child)%next
    end do
  end subroutine set_parameters

  subroutine declare_cray_pointers(n)                ! pointer (p, a(10)): p is a number with the address of a
    integer, intent(in) :: n
    integer :: child, name, p, s
    child = node(n)%child
    do while (child > 0)
      name = node(child)%child
      s = find_in(current_scope, word_of(name))
      p = 0
      if (s > 0 .and. accepts_all) then
        if (entry(s)%is_used) p = entry(s)%symbol    ! of a module
      end if
      if (p == 0) call get_name(name, p)
      symbol(p)%is_address = .true.
      name = node(name)%next
      call get_name(name, s)
      if (symbol(s)%common /= 0) call complain(node(name)%token, 'a variable of a common block has its place')
      symbol(s)%address = p
      if (node(name)%next > 0) call find_shape((node(name)%next), s)
      child = node(child)%next
    end do
  end subroutine declare_cray_pointers

  subroutine declare_common(n)                       ! common /block/ a, b(3)
    integer, intent(in) :: n
    integer :: child, s, name, block, last, blank
    last = 0
    child = node(n)%child
    block = -1
    do while (child > 0)
      if (last > 0) then                             ! common /a/ x // y: the rules leave no trace of //
        if (node(last)%kind == r_common_block_object .and. node(child)%kind == r_common_block_object .and. &
            is_behind_two_slashes(node(child)%token)) then
          call new_node(0, 0, blank)
          node(blank)%next = child
          node(last)%next = blank
          child = blank
        end if
      end if
      last = child
      if (node(child)%kind /= r_common_block_object) then
        block = -1
        if (node(child)%token > 0) block = token(node(child)%token)%value
        s = scope(current_scope)%owner
        if (s > 0 .and. block > 0) then
          if (symbol(s)%result > 0) then
            if (symbol(symbol(s)%result)%name == block) &
              call need_standard(node(child)%token, 2003, 'a common block did not have the name of the result')
          end if
        end if
      else
        name = node(child)%child
        call get_name(name, s)
        if (symbol(s)%is_saved .and. symbol(s)%common == 0 .and. .not. symbol(s)%is_kept .and. symbol(s)%start == 0 .and. &
            .not. symbol(s)%is_procedure) &
          call complain(node(name)%token, 'a variable of a common block cannot have save')
        symbol(s)%common = block
        symbol(s)%common_token = node(name)%token
        node(name)%symbol = s
        if (symbol(s)%argument > 0) call reject(node(name)%token, 'a dummy argument')
        if (symbol(s)%address > 0) call complain(node(name)%token, 'its place comes from a pointer')
        symbol(s)%is_saved = .true.
        if (node(name)%next > 0) call find_shape((node(name)%next), s)
      end if
      child = node(child)%next
    end do
  end subroutine declare_common

  function is_behind_two_slashes(t) result(answer)
    integer, intent(in) :: t
    logical :: answer
    answer = .false.
    if (token(t - 1)%kind /= k_symbol) return
    answer = token(t - 1)%value == symbol_code('/', '/')
    if (token(t - 1)%value /= symbol_code('/', ' ') .or. token(t - 2)%kind /= k_symbol) return
    answer = token(t - 2)%value == symbol_code('/', ' ')
  end function is_behind_two_slashes

  subroutine declare_group(n)                        ! namelist /group/ a, b
    integer, intent(in) :: n
    integer :: child, s, e
    child = node(n)%child
    do while (child > 0)
      if (node(child)%kind /= r_namelist_group_object) then
        e = find_in(current_scope, word_of(child))
        if (e == 0) then
          call enter(word_of(child), s_group, node(child)%token, s)
        else if (symbol(entry(e)%symbol)%kind /= s_group) then
          call reject(node(child)%token, 'declared twice')
        else if (entry(e)%is_used) then
          call need_extension(node(child)%token, 'a namelist of this name comes from a module')
        end if
      end if
      child = node(child)%next
    end do
  end subroutine declare_group

  subroutine declare_intrinsic(n)
    integer, intent(in) :: n
    integer :: child
    child = node(n)%child
    do while (child > 0)
      call set_intrinsic(child)
      child = node(child)%next
    end do
  end subroutine declare_intrinsic

  subroutine set_intrinsic(n)
    integer, intent(in) :: n
    integer :: s, e
    s = intrinsic_named(word_of(n))
    if (s == 0) call reject(node(n)%token, 'no intrinsic procedure')
    e = find_in(current_scope, word_of(n))
    if (e == 0) then
      call enter_alias(word_of(n), s, node(n)%token)
    else if (symbol(entry(e)%symbol)%kind == s_variable) then
      entry(e)%symbol = s
    end if
  end subroutine set_intrinsic

  ! ------ Variables, constants and components

  subroutine declare_variables(n)
    integer, intent(in) :: n
    type(attribute_record) :: attributes
    integer :: child, type, length_node, s
    logical :: is_of_argument
    this_statement = n
    call clear_attributes(attributes)
    child = node(n)%child
    call find_type(child, type)
    length_node = found_length
    is_of_argument = found_argument
    child = node(child)%next
    do while (child > 0)
      select case (node(child)%kind)
      case (r_attr_spec, r_component_attr_spec)
        call read_attribute(child, attributes)
      case (r_access_spec)
        if (attributes%access > 0) call complain(node(child)%token, 'public or private is given already')
        attributes%access = child
      case (r_language_binding_spec)
        call find_binding_name(child)
        attributes%is_bound = .true.
      case (r_rank_clause)
        attributes%shape = child
      case (r_entity_decl, r_component_decl)
        found_length = length_node
        call declare_variable(child, type, attributes)
        if (is_of_argument) then
          s = entry(find_in(current_scope, word_of(node(child)%child)))%symbol
          symbol(s)%is_of_argument = .true.
        end if
      case default
        call reject(node(child)%token, 'not supported in a declaration')
      end select
      child = node(child)%next
    end do
  end subroutine declare_variables

  subroutine declare_variable(n, usual_type, attributes)
    integer, intent(in) :: n, usual_type
    type(attribute_record), intent(in) :: attributes
    integer :: child, s, type, length, shape, start
    child = node(n)%child
    type = usual_type
    shape = attributes%shape
    start = 0
    call find_declared(child, s)
    if (s == 0) return                               ! real sin, for an intrinsic procedure
    if (attributes%access > 0) call set_entry_access(symbol(s)%name, attributes%access)
    child = node(child)%next
    do while (child > 0)
      select case (node(child)%kind)
      case (r_array_spec, r_component_array_spec, r_assumed_size_spec, r_implied_shape_spec, r_assumed_implied_spec, &
        r_assumed_rank_spec)
        shape = child
      case (r_char_length)
        call find_length(child, length)
        call change_length(type, length)
      case (r_initialization, r_component_initialization)
        start = child
      case (r_old_initialization)
        call check_old_values(n, child)
        call move_values(n, child)
        symbol(s)%is_saved = .true.
        symbol(s)%is_kept = .true.
      case (r_coarray_spec, r_explicit_coshape_spec, r_deferred_coshape_spec)
        call find_coshape(s, n)
      case default
        call reject(node(child)%token, 'not supported in a declaration')
      end select
      child = node(child)%next
    end do
    symbol(s)%type = type
    symbol(s)%length = found_length
    call add_attributes(s, attributes)
    symbol(s)%declared = node(node(n)%child)%token
    if (start > 0 .and. .not. attributes%is_parameter .and. symbol(s)%kind == s_variable) symbol(s)%is_saved = .true.
    if (symbol(s)%kind == s_variable .and. is_saved_unit() .and. .not. symbol(s)%is_saved) then
      symbol(s)%is_saved = .true.
      symbol(s)%is_kept = .true.
    end if
    if (attributes%is_external) then
      if (start > 0 .and. .not. attributes%is_pointer .and. .not. symbol(s)%is_pointer) &
        call complain(node(node(n)%child)%token, 'a function has no first value')
      symbol(s)%kind = s_function
      symbol(s)%is_external = .true.
      call find_procedure_pointer(s)
    end if
    if (attributes%is_intrinsic) then
      call set_intrinsic(node(n)%child)
      return
    end if
    if (attributes%is_parameter) symbol(s)%kind = s_constant
    if (shape > 0) call find_shape(shape, s)
    if (start > 0) call find_start(s, (node(start)%child), token(node(start)%token)%value == symbol_code('=', '>'))
    if (attributes%is_parameter .and. start == 0) call reject(node(n)%token, 'needs a value')
    if (symbol(s)%kind == s_component) call check_component(s, this_statement)
  end subroutine declare_variable

  subroutine check_component(s, n)                   ! a type cannot be a part of itself
    integer, intent(in) :: s, n
    integer :: type
    if (symbol(s)%is_allocatable .or. symbol(s)%is_pointer .or. symbol(s)%type <= 0) return
    if (types(symbol(s)%type)%base /= b_derived) return
    type = types(symbol(s)%type)%symbol
    if (type == 0) return
    if (symbol(type)%is_known .or. type == scope(current_scope)%owner) call reject(node(n)%token, 'the type is not defined yet')
  end subroutine check_component

  subroutine check_old_values(n, values)             ! integer a /1/, which :: excludes
    integer, intent(in) :: n, values
    integer :: t, value
    t = node(n)%token
    do while (t > node(this_statement)%token)
      if (is_symbol(t, ':', ':') .and. .not. accepts_all) call reject(node(values)%token, 'not behind ::, write = and the value')
      t = t - 1
      if (is_symbol(t, ')', ' ')) return             ! the brackets of a former name or of the type
    end do
    value = node(node(values)%child)%child
    if (value == 0 .or. takes_any_boz) return
    if (token(node(value)%token)%kind == k_boz) call reject(node(value)%token, 'has no type')
  end subroutine check_old_values

  subroutine move_values(n, values)                  ! integer :: a(2) /1, 2/ becomes a data statement behind this one
    integer, intent(in) :: n, values
    integer :: data, set, item, name
    call new_node(r_data_stmt, (node(n)%token), data)
    call new_node(r_data_stmt_set, (node(n)%token), set)
    call new_node(r_data_stmt_object, (node(n)%token), item)
    call new_node(e_name, (node(n)%token), name)
    node(data)%child = set
    node(set)%child = item
    node(item)%child = name
    node(item)%next = node(values)%child
    node(data)%next = node(this_statement)%next
    node(this_statement)%next = data
  end subroutine move_values

  function is_saved_unit() result(answer)
    logical :: answer
    integer :: owner
    owner = scope(current_scope)%owner
    answer = .false.
    if (owner == 0 .or. scope(current_scope)%is_block) return
    answer = symbol(owner)%kind == s_module .or. symbol(owner)%kind == s_program
  end function is_saved_unit

  subroutine find_declared(n, s)                     ! the symbol for a declaration with a type
    integer, intent(in) :: n
    integer, intent(out) :: s
    integer :: e
    logical :: is_component
    is_component = .false.
    if (scope(current_scope)%owner > 0) is_component = symbol(scope(current_scope)%owner)%kind == s_type
    e = find_in(current_scope, word_of(n))
    if (e == 0) then
      call enter(word_of(n), s_variable, node(n)%token, s)
      if (is_component) symbol(s)%kind = s_component
      return
    end if
    s = entry(e)%symbol
    if (symbol(s)%kind == s_intrinsic) then
      s = 0
      return
    end if
    if (symbol(s)%kind == s_generic .and. symbol(s)%result > 0) s = symbol(s)%result
    if (symbol(s)%is_undeclared .and. symbol(s)%kind == s_constant) then
      symbol(s)%is_undeclared = .false.
      return
    end if
    if (symbol(s)%type /= 0 .or. symbol(s)%is_known .or. entry(e)%is_used .or. is_component) then
      if (.not. (is_procedure_kind(s) .or. is_own_result(s)) .or. is_component) call reject(node(n)%token, 'declared twice')
      call object_to(node(n)%token, 'declared twice')
      s = 0                                          ! the first declaration counts
      return
    end if
    if (symbol(s)%kind == s_subroutine .and. symbol(s)%is_external .and. symbol(s)%inner == 0) then
      symbol(s)%kind = s_function
    else if (symbol(s)%kind /= s_variable) then
      call reject(node(n)%token, 'declared twice')
    end if
  end subroutine find_declared

  function is_own_result(s) result(answer)           ! of the procedure here: module procedure f gets it from the interface
    integer, intent(in) :: s
    logical :: answer
    integer :: owner
    owner = scope(current_scope)%owner
    answer = .false.
    if (owner > 0) answer = is_procedure_kind(owner) .and. symbol(owner)%result == s
  end function is_own_result

  ! ------ Arrays

  subroutine find_shape(n, s)                        ! n: node with a dimension per child, or rank(n)
    integer, intent(in) :: n, s
    integer :: dimension, rank
    integer(int64) :: value
    if (s == 0) return
    if (symbol(s)%rank /= 0) call reject(node(n)%token, 'has a size already')
    symbol(s)%bounds = n
    dimension = node(n)%child
    if (node(n)%kind == r_assumed_implied_spec .or. node(n)%kind == r_assumed_rank_spec) then            ! a(*), a(..)
      symbol(s)%rank = 1
      call find_dimension(n, n, s)
      return
    end if
    if (node(n)%kind == r_rank_clause) then
      call get_constant(dimension, value)
      symbol(s)%rank = int(value)
      symbol(s)%shape = a_deferred
      if (value > 0) symbol(s)%elements = -1
      return
    end if
    symbol(s)%shape = a_explicit
    rank = 0
    sized = s
    has_wrapped = .false.
    do while (dimension > 0)
      if (node(dimension)%kind /= 0) then            ! 0: the name in pointer :: p(:)
        rank = rank + 1
        call find_dimension(dimension, n, s)
      end if
      dimension = node(dimension)%next
    end do
    sized = 0
    if (symbol(s)%rank == 0) symbol(s)%rank = rank   ! not from an array with the bounds
    if (has_wrapped) call reject(node(n)%token, 'a bound is too large')
    call check_rank(s, node(n)%token)
    call check_stars(n, s, .false.)
  end subroutine find_shape

  subroutine check_stars(n, s, is_complete)                       ! a(2, *): only the last dimension of an argument. (*, *): only a constant
    integer, intent(in) :: n, s
    logical, intent(in) :: is_complete               ! otherwise a statement parameter can follow
    integer :: dimension, stars, others
    if (symbol(s)%shape /= a_assumed_size .or. node(n)%kind == r_rank_clause) return
    stars = 0
    others = 0
    dimension = node(n)%child
    do while (dimension > 0)
      if (node(dimension)%kind == r_explicit_shape_spec) then
        others = others + 1
      else if (node(dimension)%kind /= 0) then
        stars = stars + 1
      end if
      dimension = node(dimension)%next
    end do
    if (stars > 1 .and. symbol(s)%kind /= s_constant .and. is_complete) &
      call reject(node(n)%token, 'only a constant has several dimensions with *')
    if (others > 0 .and. symbol(s)%kind == s_constant) call reject(node(n)%token, 'a constant needs * in all dimensions or in none')
  end subroutine check_stars

  subroutine find_dimension(n, all, s)
    integer, intent(in) :: n, all, s
    integer :: bound
    integer(int64) :: lower, upper
    logical :: is_known, both
    bound = node(n)%child
    lower = 1
    is_known = .true.
    select case (node(n)%kind)
    case (r_explicit_shape_spec)
      if (symbol(s)%is_allocatable) call reject(node(all)%token, 'the size of an allocatable array comes with allocate')
      if (node(bound)%next > 0) then
        call find_bound((node(bound)%child), lower, is_known)
        bound = node(bound)%next
      end if
      call find_bound((node(bound)%child), upper, both)
      if (is_known) symbol(s)%lower = lower
      if (is_known .and. both .and. symbol(s)%elements >= 0) then
        symbol(s)%elements = symbol(s)%elements*max(upper - lower + 1, 0_int64)
      else
        symbol(s)%elements = -1
      end if
    case (r_assumed_shape_spec, r_deferred_shape_spec)
      if (bound > 0) then
        call find_bound((node(bound)%child), lower, is_known)
      end if
      symbol(s)%elements = -1
      symbol(s)%shape = a_assumed                    ! or deferred
    case (r_assumed_implied_spec, r_assumed_size_spec, r_implied_shape_spec, r_implied_shape_or_assumed_size_spec)
      if (bound > 0) then
        if (node(bound)%kind == r_lower_bound) call find_bound((node(bound)%child), lower, is_known)
      end if
      symbol(s)%elements = -1
      symbol(s)%lower = lower
      symbol(s)%shape = a_assumed_size               ! or implied
    case (r_assumed_rank_spec)
      symbol(s)%rank = any_rank
      symbol(s)%elements = -1
      symbol(s)%shape = a_assumed
    case default
      call reject(node(n)%token, 'size not supported')
    end select
  end subroutine find_dimension

  function needs_constants() result(answer)          ! outside of a procedure, where no variable has a value yet
    logical :: answer
    integer :: owner
    owner = scope(current_scope)%owner
    answer = .false.
    if (owner > 0 .and. .not. scope(current_scope)%is_block) answer = symbol(owner)%kind == s_module .or. &
      symbol(owner)%kind == s_program .or. symbol(owner)%kind == s_type
  end function needs_constants

  subroutine find_bound(n, value, is_known)
    integer, intent(in) :: n
    integer(int64), intent(out) :: value
    logical, intent(out) :: is_known
    value = 0
    is_known = .false.
    if (names_are_known(n)) then
      call find_types(n)
      call need_scalar(n, b_integer)
      call find_value(n, value, is_known)
      if (.not. is_known .and. needs_constants()) then
        if (.not. is_constant_expression(n)) call reject(node(n)%token, 'has to be constant')
      end if
    else
      call pend(n)
    end if
  end subroutine find_bound

  ! ------ Values

  ! The value behind = or =>. The length of character(len=*) and the size of an array with * come from it
  subroutine find_start(s, n, is_target)
    integer, intent(in) :: s, n
    logical, intent(in) :: is_target
    integer(int64) :: value
    integer :: type
    logical :: is_known
    if (is_target .or. symbol(s)%is_pointer) then
      call find_start_target(s, n)
      return
    end if
    if (types(symbol(s)%type)%base == b_derived .and. .not. names_are_known(n)) then           ! t(f) with a procedure f that follows
      symbol(s)%start = n
      call pend_target(n)
      return
    end if
    call find_types(n)
    if (symbol(s)%kind == s_constant) call check_own_use(n, s)
    if (year_at(node(n)%token) < 2003) call check_old_value(n)
    call fit_value(n, (symbol(s)%type))
    call fit_logical(n, (symbol(s)%type))
    call check_loops(n, .false.)
    call check_constant_part(n)
    call check_constant_size(n, .true.)
    symbol(s)%start = n
    type = symbol(s)%type
    if (types(type)%length == l_assumed .and. symbol(s)%kind == s_constant) symbol(s)%type = node(n)%type
    if (.not. can_convert(node(n)%type, symbol(s)%type)) then
      if (types(node(n)%type)%base == b_derived .and. types(symbol(s)%type)%base == b_derived .and. stands_in_pattern()) return
      call tell_types((node(n)%type), ' instead of ', (symbol(s)%type))
      call reject(node(n)%token, 'the value has another type')
    end if
    if (node(n)%rank > 0) then
      call find_start_array(s, n)
      return
    end if
    call find_value(n, value, is_known)
    if (.not. is_known) then
      if (.not. is_constant_expression(n)) call reject(node(n)%token, 'has to be constant')
      return
    end if
    symbol(s)%value = value
    symbol(s)%is_known = symbol(s)%kind == s_constant .and. symbol(s)%rank == 0 .and. &
      (types(symbol(s)%type)%base == b_integer .or. types(symbol(s)%type)%base == b_logical)
  end subroutine find_start

  recursive subroutine check_own_use(n, s)           ! integer, parameter :: a = a + 1, but kind(a) is possible
    integer, intent(in) :: n, s
    integer :: child
    if (node(n)%kind == e_name .and. node(n)%symbol == s) call complain(node(n)%token, 'the constant has no value yet')
    if (node(n)%kind /= e_unary .and. node(n)%kind /= e_binary .and. node(n)%kind /= e_parentheses) return
    child = node(n)%child
    do while (child > 0)
      call check_own_use(child, s)
      child = node(child)%next
    end do
  end subroutine check_own_use

  !> In first values and constants Fortran 95 calculated elemental functions only with integers and texts, and of the others only
  !> repeat, reshape, selected_int_kind, selected_real_kind, transfer and trim
  recursive subroutine check_old_value(n)
    integer, intent(in) :: n
    integer :: child, class, name, base
    if (node(n)%kind == e_intrinsic) then
      class = intrinsic(node(n)%symbol)%class
      name = token(node(node(n)%child)%token)%value
      child = node(node(n)%child)%next
      if (class == c_elemental) then
        do while (child > 0)
          base = types(node(child)%type)%base
          if (base /= b_integer .and. base /= b_character .and. base /= b_unknown .and. node(child)%kind /= e_named) &
            call need_standard(node(n)%token, 2003, 'a constant had no function of a real, complex or logical value')
          child = node(child)%next
        end do
        base = types(node(n)%type)%base
        if (base == b_real .or. base == b_complex) &
          call need_standard(node(n)%token, 2003, 'a constant had no function with a real value')
      else if (class == c_reduction .or. &
               is_among(name, ' matmul spread pack unpack cshift eoshift transpose merge dot_product ')) then
        call need_standard(node(n)%token, 2003, 'this function was not possible in a constant')
      end if
    end if
    child = node(n)%child
    if (node(n)%kind == e_intrinsic) child = node(child)%next
    do while (child > 0)
      call check_old_value(child)
      child = node(child)%next
    end do
  end subroutine check_old_value

  function is_among(name, list) result(answer)       ! blanks around each
    integer, intent(in) :: name
    character(len=*), intent(in) :: list
    logical :: answer
    integer :: i, first, number
    answer = .false.
    first = 2
    do i = 2, len(list)
      if (list(i:i) /= ' ') cycle
      call enter_text(spelling, list(first:i - 1), number)
      if (number == name) answer = .true.
      first = i + 1
    end do
  end function is_among

  subroutine find_start_array(s, n)
    integer, intent(in) :: s, n
    integer(int64) :: count
    if (symbol(s)%rank /= node(n)%rank) call reject(node(n)%token, 'the value has another rank')
    call count_elements(n, count)
    if (symbol(s)%shape == a_assumed_size) then
      symbol(s)%shape = a_implied
      call need_standard(symbol(s)%token, 2008, 'the size comes from the value')
      symbol(s)%elements = count
    else if (symbol(s)%elements >= 0 .and. count >= 0 .and. symbol(s)%elements /= count) then
      call reject(node(n)%token, 'the number of values is not the size of the array')
    end if
    if (.not. is_constant_expression(n)) call reject(node(n)%token, 'has to be constant')
  end subroutine find_start_array

  subroutine find_start_target(s, n)                 ! => null(), => t
    integer, intent(in) :: s, n
    logical :: is_early                              ! the attribute follows in a statement of its own
    is_early = .false.
    if (.not. symbol(s)%is_pointer) is_early = has_pointer_statement(s, statement_of(node(n)%token))
    if (is_early) symbol(s)%is_pointer = .true.
    call find_target_at_start(s, n)
    if (is_early) symbol(s)%is_pointer = .false.
  end subroutine find_start_target

  subroutine find_target_at_start(s, n)
    integer, intent(in) :: s, n
    symbol(s)%start = n
    if (.not. symbol(s)%is_pointer) call reject(node(n)%token, 'no pointer')
    if (.not. names_are_known(n)) then
      call pend_target(n)
      return
    end if
    call find_actual(n)
    if (is_unknown(n)) return
    if (types(node(n)%type)%base == b_nothing) then
      if (node(n)%kind == e_intrinsic) then
        if (node(node(n)%child)%next > 0) call reject(node(n)%token, 'null has no argument here')
      end if
      return
    end if
    if (symbol(s)%is_procedure .neqv. types(node(n)%type)%base == b_procedure) call reject(node(n)%token, 'the target does not fit')
    if (symbol(s)%is_procedure) return
    if (.not. types_fit(node(n)%type, symbol(s)%type)) then
      call tell_types((node(n)%type), ' instead of ', (symbol(s)%type))
      call reject(node(n)%token, 'the value has another type')
    end if
    call check_start_target(n)
  end subroutine find_target_at_start

  function has_pointer_statement(s, k) result(answer)              ! behind statement k: integer :: p => null() with pointer p
    integer, intent(in) :: s, k
    logical :: answer
    integer :: i, t, word
    answer = .false.
    i = k + 1
    do while (i <= statements)
      t = statement(i)%first
      word = 0
      if (token(t)%kind == k_name) word = token(t)%value
      if (word == w_end .or. word == w_contains) return
      if (word == w_pointer) then
        do while (token(t)%kind /= k_end)
          t = t + 1
          if (token(t)%kind == k_name .and. token(t)%value == symbol(s)%name) answer = .true.
        end do
        if (answer) return
      end if
      i = i + 1
    end do
  end function has_pointer_statement

  !> The target of a pointer that starts with it exists all the time, and its place is known (F2023 8.5.4)
  subroutine check_start_target(n)
    integer, intent(in) :: n
    integer :: a, i, s
    if (.not. is_target(n)) call reject(node(n)%token, 'neither a target nor a pointer')
    a = n
    do while (node(a)%kind /= e_name)
      if (node(a)%kind == e_call .or. node(a)%child == 0) return
      if (node(a)%kind == e_member .and. node(a)%symbol > 0) then
        if (symbol(node(a)%symbol)%is_pointer) call reject(node(n)%token, 'the target is not known before the program runs')
      end if
      i = 0
      if (node(a)%kind == e_element .or. node(a)%kind == e_part .or. node(a)%kind == e_substring) i = node(node(a)%child)%next
      do while (i > 0)
        if (.not. is_constant_expression(i)) call reject(node(i)%token, 'has to be constant')
        i = node(i)%next
      end do
      a = node(a)%child
    end do
    s = node(a)%symbol
    if (symbol(s)%kind /= s_variable) return
    if (symbol(s)%is_pointer) call reject(node(n)%token, 'the target is not known before the program runs')
    if (.not. symbol(s)%is_saved .and. symbol(s)%common == 0 .and. .not. scope(symbol(s)%scope)%saves_all) &
      call object_to(node(n)%token, 'the target needs save')
  end subroutine check_start_target

  ! ------ Types

  subroutine declare_type(n)
    integer, intent(in) :: n
    logical :: is_private
    integer :: child, name, s, pattern
    is_private = .false.
    child = node(n)%child
    name = node(child)%child
    do while (node(name)%kind == r_type_attr_spec .or. node(name)%kind == r_access_spec .or. &
      node(name)%kind == r_language_binding_spec)
      name = node(name)%next
    end do
    if (node(name)%kind /= 0) call reject(node(name)%token, 'not supported')
    call enter_type(word_of(name), node(name)%token, s)
    call open_scope(s)
    call read_type_attributes(node(child)%child, s)
    pattern = 0
    do while (child > 0)
      if (node(child)%kind == r_type_param_def_stmt) pattern = s
      child = node(child)%next
    end do
    child = node(n)%child
    if (symbol(s)%parent > 0) then
      if (is_pattern(symbol(s)%parent)) pattern = s
    end if
    if (pattern > 0) then
      symbol(s)%is_optional = .true.
      call keep_pattern(n, s)
      pattern = symbol(s)%bounds
      symbol(s)%bounds = 0                           ! until it is complete
    end if
    child = node(child)%next
    do while (node(child)%kind /= r_end_type_stmt)
      select case (node(child)%kind)
      case (r_component_part)
        call declare_components(child)
      case (r_type_bound_procedure_part)
        if (symbol(s)%is_sequence) call reject(node(child)%token, 'a type with sequence or bind(c) has no procedures')
        call declare_bindings(child, s)
      case (r_type_param_def_stmt)
        call declare_type_parameters(child)
      case (r_private_components_stmt, r_sequence_stmt)
        if (node(child)%kind == r_sequence_stmt .and. symbol(s)%is_bound) &
          call complain(symbol(s)%token, 'a type with bind(c) has no sequence')
        if (node(child)%kind == r_sequence_stmt) symbol(s)%is_sequence = .true.
        if (node(child)%kind == r_private_components_stmt) is_private = .true.
        if (node(child)%kind == r_private_components_stmt) call need_module(node(child)%token)
      case default
        call reject(node(child)%token, 'not supported in a type')
      end select
      child = node(child)%next
    end do
    if (is_private) call hide_components()
    call leave_scope()
    symbol(s)%bounds = pattern
  end subroutine declare_type

  subroutine hide_components()                       ! those without an access of their own, in the scope of a type
    integer :: e
    e = scope(current_scope)%first
    do while (e > 0)
      if (symbol(entry(e)%symbol)%kind == s_component .and. symbol(entry(e)%symbol)%parent == 0 .and. &
          entry(e)%access == access_usual) entry(e)%access = access_private
      e = entry(e)%next
    end do
  end subroutine hide_components

  subroutine enter_type(name, t, s)                  ! the name can stand for procedures too, or have been used already
    integer, intent(in) :: name, t
    integer, intent(out) :: s
    integer :: e, generic
    e = find_in(current_scope, name)
    if (e == 0) then
      call enter(name, s_type, t, s)
    else
      s = entry(e)%symbol
      if (entry(e)%is_used .and. symbol(s)%kind /= s_generic) call reject(t, 'declared twice')
      if (symbol(s)%kind == s_generic) then
        generic = s
        call enter_at(current_scope, 0, s_type, t, s)
        symbol(s)%name = name
        symbol(s)%generic = generic
        entry(e)%symbol = s
      else if (symbol(s)%kind == s_type .and. symbol(s)%is_known) then
        symbol(s)%is_known = .false.
        symbol(s)%token = t
      else
        call reject(t, 'declared twice')
      end if
    end if
    call get_type(b_derived, 0, 0, s, symbol(s)%type)
  end subroutine enter_type

  subroutine read_type_attributes(first, s)
    integer, intent(in) :: first, s
    integer :: n, parent, component, e
    n = first
    do while (n > 0)
      if (node(n)%kind == r_access_spec) then
        e = scope(current_scope)%outer
        call set_type_access(e, symbol(s)%name, n)
        call need_module(node(n)%token)
      else if (node(n)%kind == r_type_attr_spec) then
        if (word_of(n) == w_abstract) symbol(s)%is_abstract = .true.
        if (word_of(n) == w_bind) symbol(s)%is_sequence = .true.
        if (word_of(n) == w_bind) symbol(s)%is_bound = .true.
        if (word_of(n) == w_extends) then
          parent = find(word_of(node(n)%child))
          if (is_unknown_name(parent)) then
            symbol(s)%is_incomplete = .true.
            n = node(n)%next
            cycle
          end if
          if (parent > 0) then
            if (symbol(parent)%kind /= s_type .or. symbol(parent)%is_known .or. parent == s) parent = 0
          end if
          if (parent == 0) call reject(node(node(n)%child)%token, 'no type')
          if (symbol(parent)%is_sequence) call reject(symbol(s)%token, 'a type with sequence or bind(c) cannot be extended')
          symbol(s)%parent = parent
          call enter(word_of(node(n)%child), s_component, node(n)%token, component)
          symbol(component)%type = symbol(parent)%type
          symbol(component)%parent = parent
        end if
      end if
      n = node(n)%next
    end do
  end subroutine read_type_attributes

  function is_unknown_name(s) result(answer)         ! s: what find gives
    integer, intent(in) :: s
    logical :: answer
    answer = s == 0 .and. sees_unknown()
    if (s > 0) answer = symbol(s)%kind == s_unknown
  end function is_unknown_name

  subroutine set_type_access(place, name, n)
    integer, intent(in) :: place, name, n
    integer :: e
    e = find_in(place, name)
    entry(e)%access = access_public
    if (word_of(n) == w_private) entry(e)%access = access_public + 1
  end subroutine set_type_access

  subroutine declare_components(part)
    integer, intent(in) :: part
    integer :: n
    n = node(part)%child
    do while (n > 0)
      if (node(n)%kind == r_proc_component_def_stmt) then
        call declare_procedures(n)
      else if (node(n)%kind == r_data_component_def_stmt) then
        call declare_variables(n)
      else
        call reject(node(n)%token, 'not supported in a type')
      end if
      n = node(n)%next
    end do
  end subroutine declare_components

  subroutine declare_type_parameters(n)              ! integer, kind :: k = 4
    integer, intent(in) :: n
    integer :: child, type, s, name
    logical :: is_length
    call find_type((node(n)%child), type)
    child = node(node(n)%child)%next
    is_length = .false.
    do while (child > 0)
      if (node(child)%kind == r_type_param_attr_spec) is_length = word_of(child) == w_len
      if (node(child)%kind == r_type_param_decl) then
        name = node(child)%child
        call enter(word_of(name), s_parameter, node(name)%token, s)
        symbol(s)%is_value = is_length
        symbol(s)%type = type
        if (node(name)%next > 0) then
          call find_types((node(name)%next))
          call need_scalar(node(name)%next, b_integer)
          symbol(s)%start = node(name)%next
        end if
      end if
      child = node(child)%next
    end do
  end subroutine declare_type_parameters

  subroutine declare_bindings(part, type)
    integer, intent(in) :: part, type
    integer :: n
    n = node(part)%child
    do while (n > 0)
      if (node(n)%kind == r_type_bound_procedure_stmt) call declare_binding(n)
      if (node(n)%kind == r_type_bound_generic_stmt) call declare_bound_generic(n, type)
      if (node(n)%kind == r_final_procedure_stmt) call declare_finals(n, type)
      n = node(n)%next
    end do
  end subroutine declare_bindings

  subroutine declare_finals(n, type)                 ! the specific procedures of a type are those that end its objects
    integer, intent(in) :: n, type
    integer :: child
    child = node(n)%child
    do while (child > 0)
      call add_specific(type, word_of(child), symbol(type)%scope, 0)     ! not a binding of the type
      specific(specifics)%token = node(child)%token
      child = node(child)%next
    end do
  end subroutine declare_finals

  subroutine declare_binding(n)                      ! procedure, nopass :: a => b, c
    integer, intent(in) :: n
    type(attribute_record) :: attributes
    integer :: child, name, s, interface_name
    call clear_attributes(attributes)
    interface_name = 0
    child = node(n)%child
    if (token(node(n)%token + 1)%value == symbol_code('(', ' ')) then
      interface_name = word_of(child)
      child = node(child)%next
    end if
    do while (child > 0)
      if (node(child)%kind == r_access_spec) then
        attributes%access = child
      else if (node(child)%kind == r_binding_attr) then
        call read_attribute(child, attributes)
      else
        name = child
        if (node(child)%child > 0) name = node(child)%child
        call enter(word_of(name), s_binding, node(name)%token, s)
        symbol(s)%target = word_of(name)
        if (name /= child .and. node(name)%next > 0) symbol(s)%target = word_of(node(name)%next)
        if (interface_name > 0) symbol(s)%target = interface_name
        call add_attributes(s, attributes)
        if (attributes%access > 0) call set_entry_access(symbol(s)%name, attributes%access)
      end if
      child = node(child)%next
    end do
  end subroutine declare_binding

  subroutine declare_bound_generic(n, type)          ! generic :: g => a, b
    integer, intent(in) :: n, type
    integer :: child, name, s, e, inherited, access
    child = node(n)%child
    access = 0
    if (node(child)%kind == r_access_spec) then
      access = child
      child = node(child)%next
    end if
    call generic_name(child, name)
    e = find_in(current_scope, name)
    if (e > 0) then
      s = entry(e)%symbol
      if (symbol(s)%kind /= s_generic) call reject(node(child)%token, 'declared twice')
    else
      call enter(name, s_generic, node(child)%token, s)
      inherited = 0
      if (symbol(type)%parent > 0) inherited = find_component(symbol(type)%parent, name)
      if (inherited > 0) call add_specific(s, name, 0, inherited)
    end if
    if (access > 0) call set_entry_access(name, access)
    child = node(child)%next
    do while (child > 0)
      call add_specific(s, word_of(child), current_scope, 0)
      specific(specifics)%token = node(child)%token
      child = node(child)%next
    end do
  end subroutine declare_bound_generic

  subroutine declare_enum(n)
    integer, intent(in) :: n
    integer :: stmt, child, name, s
    integer(int64) :: next
    next = 0
    stmt = node(n)%child
    if (node(stmt)%child > 0) then
      if (node(node(stmt)%child)%kind == 0) then     ! enum, bind(c) :: name
        call enter(word_of(node(stmt)%child), s_type, node(node(stmt)%child)%token, s)
        symbol(s)%type = t_integer
      end if
    end if
    stmt = node(stmt)%next
    do while (stmt > 0)
      if (node(stmt)%kind == r_enumerator_def_stmt) then
        child = node(stmt)%child
        do while (child > 0)
          name = child
          if (node(child)%child > 0) name = node(child)%child
          if (name /= child .and. node(name)%next > 0) call get_constant((node(name)%next), next)
          call enter(word_of(name), s_constant, node(name)%token, s)
          symbol(s)%type = t_integer
          symbol(s)%value = next
          symbol(s)%is_known = .true.
          node(name)%symbol = s
          next = next + 1
          child = node(child)%next
        end do
      end if
      stmt = node(stmt)%next
    end do
  end subroutine declare_enum

  subroutine declare_enumeration(n)                  ! enumeration type :: colour
    integer, intent(in) :: n
    integer :: stmt, child, name, type, s
    stmt = node(n)%child
    name = node(stmt)%child
    do while (node(name)%kind /= 0)
      name = node(name)%next
    end do
    call enter_type(word_of(name), node(name)%token, type)
    symbol(type)%is_fixed = .true.
    call open_scope(type)
    call leave_scope()
    stmt = node(stmt)%next
    do while (stmt > 0)
      if (node(stmt)%kind == r_enumeration_enumerator_stmt) then
        child = node(stmt)%child
        do while (child > 0)
          call enter(word_of(child), s_constant, node(child)%token, s)
          symbol(s)%type = symbol(type)%type
          child = node(child)%next
        end do
      end if
      stmt = node(stmt)%next
    end do
  end subroutine declare_enumeration

  subroutine check_operator(s)                       ! the caller has no declaration with the length
    integer, intent(in) :: s
    if (symbol(s)%kind /= s_function .or. symbol(s)%type <= 0) return
    if (types(symbol(s)%type)%base /= b_character) return
    if (types(symbol(s)%type)%length == l_assumed) call reject(symbol(s)%token, 'an operator needs a known length')
  end subroutine check_operator

  ! ------ Procedures without their text

  subroutine declare_external(n)
    integer, intent(in) :: n
    integer :: child, s
    child = node(n)%child
    do while (child > 0)
      call get_name(child, s)
      if (is_procedure_kind(s) .and. symbol(s)%argument > 0 .and. symbol(s)%arguments >= 0) then     ! its interface is there
        child = node(child)%next
        cycle
      end if
      if (is_procedure_kind(s) .and. accepts_all) then
        child = node(child)%next
        cycle
      end if
      if (symbol(s)%kind /= s_variable .or. symbol(s)%rank /= 0) call reject(node(child)%token, 'declared twice')
      symbol(s)%kind = s_subroutine
      if (symbol(s)%type > 0) symbol(s)%kind = s_function
      symbol(s)%is_external = .true.
      call find_procedure_pointer(s)
      child = node(child)%next
    end do
  end subroutine declare_external

  subroutine declare_procedures(n)                   ! procedure(f), pointer :: p => null(). Also as a component
    integer, intent(in) :: n
    type(attribute_record) :: attributes
    integer :: child, s, type, interface_name, name, e
    call clear_attributes(attributes)
    type = 0
    interface_name = 0
    child = node(n)%child
    do while (child > 0)
      select case (node(child)%kind)
      case (r_proc_attr_spec, r_proc_component_attr_spec, r_attr_spec)
        call read_attribute(child, attributes)
      case (r_access_spec)
        attributes%access = child
      case (r_proc_interface)
        if (is_type_word(child)) then
          call new_node(r_intrinsic_type_spec, (node(child)%token), name)
          call find_type(name, type)
        else if (node(child)%child > 0) then
          if (node(node(child)%child)%kind == 0) interface_name = word_of(child)
          if (node(node(child)%child)%kind /= 0) call find_type((node(child)%child), type)
        else
          interface_name = word_of(child)
        end if
      case (r_proc_decl)
        name = node(child)%child
        if (name == 0) name = child
        s = 0
        if (type == 0 .and. interface_name == 0) call find_typed_name(name, s)
        e = 0
        if (accepts_all .and. s == 0) e = find_in(current_scope, word_of(name))
        if (e > 0) then
          if (symbol(entry(e)%symbol)%kind /= s_generic .or. .not. entry(e)%is_used) e = 0
        end if
        if (e > 0) then                              ! beside the procedures that a module has under this name
          call enter_procedure(word_of(name), s_variable, node(name)%token, s)
          symbol(s)%type = type
        else if (s == 0) then
          call find_declared(name, s)
          if (s == 0) call reject(node(name)%token, 'declared twice')
          if (is_procedure_kind(s) .and. symbol(s)%is_external .or. symbol(s)%is_procedure .and. symbol(s)%target > 0) &
            call reject(node(name)%token, 'declared twice')
          symbol(s)%type = type
        end if
        symbol(s)%target = interface_name
        symbol(s)%is_procedure = .true.
        call add_attributes(s, attributes)
        if (attributes%is_saved .and. .not. attributes%is_pointer .and. .not. symbol(s)%is_pointer .and. .not. is_extended) &
          call complain(node(name)%token, 'only a pointer to a procedure can be saved')
        if (attributes%access > 0) call set_entry_access(symbol(s)%name, attributes%access)
        if (symbol(s)%kind == s_variable .and. (is_saved_unit() .or. name /= child .and. node(name)%next > 0)) &
          symbol(s)%is_saved = .true.
        if (name /= child .and. node(name)%next > 0) call find_start(s, (node(node(name)%next)%child), .true.)
      case (r_language_binding_spec)
        call find_binding_name(child)
        attributes%is_bound = .true.
        if (node(child)%child > 0) then
          s = find_in(current_scope, word_of(node(child)%next))
          if (s > 0) then
            if (symbol(entry(s)%symbol)%argument > 0) call complain(node(child)%token, 'a dummy procedure has no name for C')
          end if
        end if
      case (0)
        if (is_type_word(child)) then
          call new_node(r_intrinsic_type_spec, (node(child)%token), name)
          call find_type(name, type)
        else
          interface_name = word_of(child)
        end if
      case default
        if (type > 0) call reject(node(child)%token, 'not supported in a declaration')
        call find_type(child, type)
      end select
      child = node(child)%next
    end do
  end subroutine declare_procedures

  function is_type_word(n) result(answer)            ! procedure (integer) looks like an interface with this name
    integer, intent(in) :: n
    logical :: answer
    integer :: word
    word = word_of(n)
    answer = word == w_integer .or. word == w_real .or. word == w_complex .or. word == w_logical .or. word == w_character .or. &
              word == w_double .or. word == w_byte
    if (.not. answer .or. find(word) == 0) return
    if (word == w_byte) answer = .false.
    if (word == w_byte) return
    answer = symbol(find(word))%kind == s_intrinsic
  end function is_type_word

  subroutine find_typed_name(n, s)                   ! integer :: f, then procedure() :: f. 0: not known as a variable
    integer, intent(in) :: n
    integer, intent(out) :: s
    integer :: e
    s = 0
    e = find_in(current_scope, word_of(n))
    if (e == 0) return
    if (entry(e)%is_used .or. symbol(entry(e)%symbol)%kind /= s_variable .or. symbol(entry(e)%symbol)%is_procedure) return
    s = entry(e)%symbol
  end subroutine find_typed_name

  recursive subroutine declare_interfaces(n)
    integer, intent(in) :: n
    integer :: child, spec, generic, s, name, procedure
    logical :: is_abstract
    child = node(n)%child
    if (word_of(child) == w_deferred) return         ! these procedures are arguments of a template
    is_abstract = word_of(child) == w_abstract
    generic = 0
    spec = node(child)%child
    if (spec > 0) then
      call generic_name(spec, name)
      call enter_generic(name, node(spec)%token, generic)
    end if
    child = node(child)%next
    do while (node(child)%kind /= r_end_interface_stmt)
      if (node(child)%kind == r_procedure_stmt) then
        if (generic == 0) call reject(node(child)%token, 'needs a generic name')
        procedure = node(child)%child
        do while (procedure > 0)
          call add_specific(generic, word_of(procedure), current_scope, 0)
          specific(specifics)%token = node(procedure)%token
          procedure = node(procedure)%next
        end do
      else if (node(child)%kind == r_interface_body .and. is_argument_name(child)) then
        if (generic > 0) call add_specific(generic, word_of(name_of_template(child)), current_scope, 0)
      else if (node(child)%kind == r_interface_body) then
        s = find_in(current_scope, word_of(name_of_template(child)))
        if (s > 0) then
          if (symbol(entry(s)%symbol)%is_module_procedure) call complain(node(child)%token, 'this scope has the name already')
        end if
        call declare_procedure(child, .true.)
        s = node(child)%symbol
        if (.not. symbol(s)%is_module_procedure) symbol(s)%is_external = .true.
        if (is_abstract) symbol(s)%is_abstract = .true.
        if (symbol(s)%is_pointer .and. symbol(s)%scope == current_scope) symbol(s)%is_procedure = .true.
        if (spec > 0) then
          if (is_symbol(node(spec)%token + 1, '(', ' ')) call check_operator(s)
        end if
        if (generic > 0) call add_specific(generic, symbol(s)%name, current_scope, s)
        if (generic > 0 .and. symbol(s)%is_module_procedure) then            ! gfortran sees both under the same generic name
          s = find_outward(scope(current_scope)%outer, symbol(s)%name)
          if (s > 0) then
            if (symbol(s)%is_module_procedure) &
              call complain(node(child)%behind - 1, 'the module has an interface for this procedure')
          end if
        end if
      else
        call reject(node(child)%token, 'not supported')
      end if
      child = node(child)%next
    end do
    child = node(child)%child
    if (child == 0) return
    if (spec == 0) then
      call complain(node(child)%token, 'a name without one at the beginning')
    else
      call generic_name(child, s)
      if (s /= name) call complain(node(child)%token, 'another name than at the beginning')
    end if
  end subroutine declare_interfaces

  subroutine declare_generic(n)                      ! generic, public :: g => a, b
    integer, intent(in) :: n
    integer :: child, name, generic, access
    child = node(n)%child
    access = 0
    if (node(child)%kind == r_access_spec) then
      access = child
      child = node(child)%next
    end if
    call generic_name(child, name)
    call enter_generic(name, node(child)%token, generic)
    if (access > 0) call set_entry_access(name, access)
    child = node(child)%next
    do while (child > 0)
      call add_specific(generic, word_of(child), current_scope, 0)
      specific(specifics)%token = node(child)%token
      child = node(child)%next
    end do
  end subroutine declare_generic

  ! ------ Procedures

  ! The name, the arguments and all declarations of a procedure. The statements follow when all names of its host are known
  recursive subroutine declare_procedure(n, is_interface)
    integer, intent(in) :: n
    logical, intent(in) :: is_interface
    integer :: child, prefix, s, type_node, last, result, variable, kind, pattern, kept_node, kept_result
    logical :: has_unknown
    is_declaring = .true.
    child = node(node(n)%child)%child
    prefix = 0
    if (node(child)%kind == r_prefix) then
      prefix = child
      child = node(child)%next
    end if
    kind = s_subroutine
    if (node(node(n)%child)%kind == r_function_stmt) kind = s_function
    pattern = 0
    if (.not. is_interface) call find_pattern(token(node(child)%token)%value, pattern)
    call enter_procedure(word_of(child), kind, node(child)%token, s)
    node(n)%symbol = s
    type_node = 0
    call find_binding_names(node(child)%next)
    symbol(s)%is_bound = has_binding(node(child)%next)
    if (prefix > 0) call read_prefix(prefix, s, type_node, is_interface)
    call open_scope(s)
    if (is_interface .and. .not. symbol(s)%is_module_procedure) then
      call set_usual_types(current_scope)
      scope(current_scope)%body = current_scope
      scope(current_scope)%import = import_of(child_of_kind(n, r_specification_part))
    else if (is_interface) then
      has_unknown = scope(current_scope)%has_unknown
      call set_usual_types(current_scope)
      scope(current_scope)%has_unknown = has_unknown
    end if
    call declare_dummies(node(child)%next, s, last)
    if (kind == s_function) then
      call find_result_name(last, child, result)
      call enter(word_of(result), s_variable, node(result)%token, variable)
      symbol(s)%result = variable
    end if
    call enter_templates(child_of_kind(n, r_internal_subprogram_part))
    if (is_interface) call check_body(child_of_kind(n, r_specification_part))
    call move_declarations(n)
    kept_node = prefix_type
    kept_result = prefix_result
    prefix_type = type_node
    prefix_result = symbol(s)%result
    call declare_all(child_of_kind(n, r_specification_part))
    if (type_node > 0) type_node = prefix_type       ! 0: it was needed before, as in integer function f(); real(kind(f)) :: a
    prefix_type = kept_node
    prefix_result = kept_result
    call declare_late_entries(n)
    if (type_node > 0) call set_result_type(type_node, s, (symbol(s)%result))
    call complete_names()
    if (hints > 0) call follow_hints(s, (node(n)%token), (node(n)%behind))
    call check_interface(s)
    if (is_interface) call forget_values()
    if (is_interface) call check_described(child_of_kind(n, r_specification_part))
    if (kind == s_function) call check_result(s, is_interface, has_binding(node(child)%next))
    call leave_scope()
    if (pattern == 0) return
    if (.not. has_word(prefix, w_module)) then
      if (symbol(pattern)%scope == current_scope) call complain(symbol(s)%token, 'module is missing, as an interface has this name')
    else
      call compare_with_pattern(s, pattern)
    end if
  end subroutine declare_procedure

  recursive subroutine check_body(part)              ! of an interface (F2023 C1503)
    integer, intent(in) :: part
    integer :: n
    if (part == 0) return
    n = node(part)%child
    do while (n > 0)
      if (node(n)%kind == r_implicit_part) call check_body(n)
      if (node(n)%kind == r_stmt_function_stmt .or. node(n)%kind == r_entry_stmt .or. node(n)%kind == r_data_stmt .or. &
          node(n)%kind == r_format_stmt .and. .not. accepts_all) &
        call reject(node(n)%token, 'this statement is not possible in an interface')
      n = node(n)%next
    end do
  end subroutine check_body

  subroutine forget_values()                         ! the variables of the procedure itself stay with it
    integer :: e, s
    e = scope(current_scope)%first
    do while (e > 0)
      s = entry(e)%symbol
      if (symbol(s)%kind == s_variable .and. symbol(s)%scope == current_scope) then
        symbol(s)%start = 0
        symbol(s)%is_saved = .false.
      end if
      e = entry(e)%next
    end do
  end subroutine forget_values

  function has_word(prefix, word) result(answer)
    integer, intent(in) :: prefix, word
    logical :: answer
    integer :: child
    answer = .false.
    if (prefix == 0) return
    child = node(prefix)%child
    do while (child > 0)
      if (word_of(child) == word) answer = .true.
      child = node(child)%next
    end do
  end function has_word

  !> The interface with MODULE of a procedure whose text comes now. In the same scope the text takes the place of its symbol, so a
  !> copy of it stays
  subroutine find_pattern(name, pattern)             ! 0: none
    integer, intent(in) :: name
    integer, intent(out) :: pattern
    integer :: s
    pattern = 0
    s = find(name)
    if (s == 0) return
    if (symbol(s)%kind == s_generic) s = symbol(s)%result
    if (s == 0) return
    if (.not. symbol(s)%is_module_procedure .or. .not. is_procedure_kind(s)) return
    pattern = s
    if (symbol(s)%scope /= current_scope) return
    call enter_at(current_scope, 0, (symbol(s)%kind), (symbol(s)%token), pattern)
    symbol(pattern) = symbol(s)
    symbol(s)%result = 0                             ! comes with the text
    symbol(s)%is_pure = .false.
    symbol(s)%is_elemental = .false.
    symbol(s)%is_recursive = .false.
  end subroutine find_pattern

  subroutine compare_with_pattern(s, pattern)        ! F2023 15.6.2.5
    integer, intent(in) :: s, pattern
    integer :: difference, dummy, t, i, x, y
    t = symbol(s)%token
    dummy = 0
    difference = 0
    if ((symbol(s)%is_pure .neqv. symbol(pattern)%is_pure) .or. (symbol(s)%is_elemental .neqv. symbol(pattern)%is_elemental) .or. &
        (symbol(s)%is_recursive .neqv. symbol(pattern)%is_recursive)) then
      call complain(t, 'pure, elemental and recursive have to be as in the interface')
      return
    end if
    if (symbol(s)%is_bound .and. symbol(pattern)%is_bound) then
      if (.not. are_same_text(label_behind(t), label_behind(symbol(pattern)%token))) &
        call complain(t, 'the interface has another name for C')
    end if
    call compare_interfaces(s, pattern, difference, dummy)
    if (dummy == 0 .and. symbol(s)%result > 0 .and. symbol(pattern)%result > 0) then
      if (symbol(symbol(s)%result)%rank == symbol(symbol(pattern)%result)%rank .and. symbol(symbol(s)%result)%rank > 0 .and. &
          same_types(symbol(symbol(s)%result)%type, symbol(symbol(pattern)%result)%type)) difference = 0   ! gfortran takes other bounds
    end if
    call tell_difference(difference, dummy)
    if (difference > 0) call complain(t, 'the interface of this procedure is another one')
    if (difference > 0) return
    do i = 1, symbol(s)%arguments
      x = dummy_at(s, i)
      y = dummy_at(pattern, i)
      if (symbol(x)%name /= symbol(y)%name) call complain(symbol(x)%token, 'the interface has another name for this argument')
    end do
  end subroutine compare_with_pattern

  function import_of(specification) result(t)        ! token of the first import statement, 0: none
    integer, intent(in) :: specification
    integer :: t, n
    t = 0
    if (specification == 0) return
    n = node(specification)%child
    do while (n > 0 .and. t == 0)
      if (node(n)%kind == r_import_stmt) t = node(n)%token
      n = node(n)%next
    end do
  end function import_of

  subroutine check_result(s, is_interface, is_for_c)            ! of the type character
    integer, intent(in) :: s
    logical, intent(in) :: is_interface, is_for_c
    integer :: r, length
    r = symbol(s)%result
    if (is_procedure_kind(r)) call complain(symbol(r)%token, 'a result that is a procedure needs pointer')
    if (symbol(r)%is_procedure .or. symbol(r)%type <= 0) return
    if (types(symbol(r)%type)%base /= b_character) return
    length = types(symbol(r)%type)%length
    if (is_for_c .and. length /= 1 .and. length /= l_unknown) call reject(symbol(s)%token, 'needs length 1 for C')
    if (length /= l_assumed) return
    if (symbol(r)%rank /= 0) call reject(symbol(s)%token, 'character(*) gives no array')
    if (symbol(r)%is_pointer) call reject(symbol(s)%token, 'character(*) gives no pointer')
    if (symbol(s)%is_pure) call reject(symbol(s)%token, 'character(*) cannot be pure')
    if (symbol(s)%is_recursive) call reject(symbol(s)%token, 'character(*) cannot be recursive')
    if (.not. is_interface .and. scope(symbol(s)%scope)%owner > 0) call reject(symbol(s)%token, 'length unknown')
  end subroutine check_result

  recursive function has_binding(first) result(answer)          ! bind(c) among these nodes and in a suffix
    integer, intent(in) :: first
    logical :: answer
    integer :: n
    answer = .false.
    n = first
    do while (n > 0 .and. .not. answer)
      answer = node(n)%kind == r_language_binding_spec
      if (node(n)%kind == r_suffix) answer = has_binding((node(n)%child))
      n = node(n)%next
    end do
  end function has_binding

  recursive subroutine find_binding_names(first)     ! bind(c, name = 'a'//b) among these nodes and in a suffix
    integer, intent(in) :: first
    integer :: n
    n = first
    do while (n > 0)
      if (node(n)%kind == r_suffix) call find_binding_names((node(n)%child))
      if (node(n)%kind == r_language_binding_spec) call find_binding_name(n)
      n = node(n)%next
    end do
  end subroutine find_binding_names

  subroutine find_binding_name(n)
    integer, intent(in) :: n
    integer :: name
    name = node(n)%child
    if (name == 0) return
    call find_types(name)
    if (node(name)%rank /= 0 .or. types(node(name)%type)%base /= b_character .or. types(node(name)%type)%kind /= 1) &
      call reject(node(name)%token, 'needs a text of the default kind')
    if (node(name)%kind /= e_literal .and. filled_length(name) < 0) call reject(node(name)%token, 'has to be constant')
  end subroutine find_binding_name

  subroutine declare_dummies(first, s, behind)       ! behind: the node after the last one
    integer, intent(in) :: first, s
    integer, intent(out) :: behind
    integer :: argument, count, dummy
    count = 0
    argument = first
    do while (argument > 0)
      if (node(argument)%kind /= 0 .and. node(argument)%kind /= r_dummy_arg) exit
      count = count + 1
      if (node(argument)%kind == r_dummy_arg .and. node(argument)%child == 0) then     ! *
        call enter_star(count, node(argument)%token, dummy)
      else
        call enter(word_of(argument), s_variable, node(argument)%token, dummy)
      end if
      symbol(dummy)%argument = count
      argument = node(argument)%next
    end do
    symbol(s)%arguments = count
    behind = argument
  end subroutine declare_dummies

  subroutine enter_star(count, t, dummy)             ! a dummy argument *, which has no name
    integer, intent(in) :: count, t
    integer, intent(out) :: dummy
    character(len=1) :: word(1000)
    integer :: i, name
    if (count > size(word)) call reject(t, 'too many arguments')
    do i = 1, count
      word(i) = '*'
    end do
    call enter_name(spelling, word(1:count), name)
    call enter(name, s_variable, t, dummy)
    symbol(dummy)%is_procedure = .true.              ! nothing that has a value
    symbol(dummy)%is_star = .true.
  end subroutine enter_star

  subroutine find_result_name(suffix, name, n)
    integer, intent(in) :: suffix, name
    integer, intent(out) :: n
    n = name
    if (suffix == 0) return
    if (node(suffix)%kind /= r_suffix) return
    n = node(suffix)%child
    do while (n > 0)
      if (node(n)%kind == 0) return
      n = node(n)%next
    end do
    n = name
  end subroutine find_result_name

  subroutine set_result_type(n, f, result)
    integer, intent(in) :: n, f, result
    integer :: type
    if (symbol(result)%type /= 0 .or. (symbol(result)%is_procedure .and. (symbol(result)%target > 0 .or. &
        .not. symbol(result)%is_pointer))) &
      call reject(max(place_of_result(f, result), symbol(result)%declared), 'its type is declared twice')
    call find_type(n, type)
    symbol(result)%type = type
    symbol(result)%length = found_length
    symbol(result)%is_of_argument = found_argument
  end subroutine set_result_type

  subroutine read_prefix(n, s, type_node, is_interface)
    integer, intent(in) :: n, s
    integer, intent(inout) :: type_node
    logical, intent(in) :: is_interface
    integer :: child
    logical :: is_impure
    is_impure = .false.
    child = node(n)%child
    do while (child > 0)
      if (word_of(child) == w_recursive .and. symbol(s)%is_recursive .or. word_of(child) == w_pure .and. symbol(s)%is_pure .or. &
          word_of(child) == w_elemental .and. symbol(s)%is_elemental .or. word_of(child) == w_impure .and. is_impure) &
        call complain(node(child)%token, 'given twice')
      if (word_of(child) == w_recursive) then
        symbol(s)%is_recursive = .true.
      else if (node(child)%kind == r_integer_type_spec .or. node(child)%kind == r_intrinsic_type_spec .or. &
               node(child)%kind == r_declaration_type_spec) then
        type_node = child
      else if (word_of(child) == w_pure) then
        symbol(s)%is_pure = .true.
      else
        if (word_of(child) == w_simple) symbol(s)%is_pure = .true.
        if (word_of(child) == w_elemental) symbol(s)%is_elemental = .true.
        if (word_of(child) == w_impure) is_impure = .true.
        if (word_of(child) == w_module .and. is_interface) symbol(s)%is_module_procedure = .true.
      end if
      child = node(child)%next
    end do
    if (symbol(s)%is_elemental .and. .not. is_impure) symbol(s)%is_pure = .true.
  end subroutine read_prefix

  subroutine check_interface(s)
    integer, intent(in) :: s
    integer :: result
    if (symbol(s)%kind /= s_function) return
    result = symbol(s)%result
    symbol(s)%type = symbol(result)%type
    symbol(s)%rank = symbol(result)%rank
    symbol(s)%elements = symbol(result)%elements
    if (symbol(result)%is_procedure .or. is_procedure_kind(result)) symbol(s)%type = t_procedure
  end subroutine check_interface

  ! ------ Entries: entry b(x) in a procedure

  subroutine declare_late_entries(n)                 ! those between the statements
    integer, intent(in) :: n
    integer :: part, child
    part = node(n)%child
    do while (part > 0)
      if (node(part)%kind == r_execution_part) then
        child = node(part)%child
        do while (child > 0)
          if (node(child)%kind == r_entry_stmt) call declare_entry_names(child)
          child = node(child)%next
        end do
      end if
      part = node(part)%next
    end do
  end subroutine declare_late_entries

  subroutine declare_entry_names(n)                  ! the dummy arguments and the result are names of the procedure
    integer, intent(in) :: n
    integer :: child, s, count, result, name, owner
    name = node(n)%child
    scope(current_scope)%entry = node(n)%token
    child = node(name)%next
    count = 0
    do while (child > 0)
      if (node(child)%kind /= 0 .and. node(child)%kind /= r_dummy_arg) exit
      count = count + 1
      if (node(child)%kind == 0 .or. node(child)%child > 0) then
        call get_name(child, s)
        if (symbol(s)%argument == 0) symbol(s)%argument = count
      end if
      child = node(child)%next
    end do
    owner = scope(unit_scope(current_scope))%owner
    if (owner == 0) call reject(node(n)%token, 'not in a procedure')
    if (.not. is_procedure_kind(owner)) call reject(node(n)%token, 'not in a procedure')
    if (symbol(owner)%kind /= s_function) return
    call find_result_name(child, name, result)
    call get_name(result, s)
    node(n)%symbol = s
  end subroutine declare_entry_names

  recursive subroutine declare_entries(n, procedure) ! all in the node n of a procedure, in the scope around it
    integer, intent(in) :: n, procedure
    integer :: child
    child = node(n)%child
    do while (child > 0)
      if (node(child)%kind == r_entry_stmt) call declare_entry(child, procedure)
      if (node(child)%kind == r_specification_part .or. node(child)%kind == r_implicit_part .or. &
          node(child)%kind == r_execution_part) call declare_entries(child, procedure)
      child = node(child)%next
    end do
  end subroutine declare_entries

  subroutine declare_entry(n, procedure)
    integer, intent(in) :: n, procedure
    integer :: s, child, count, e, result, dummy
    child = node(n)%child
    result = node(n)%symbol
    if (symbol(procedure)%is_external) then
      if (has_other_label(word_of(child), node(child)%token)) call forget_procedure(word_of(child), last_entry())
    end if
    call enter_procedure(word_of(child), (symbol(procedure)%kind), node(child)%token, s)
    if (symbol(procedure)%inner > 0) then
      e = find_in(symbol(procedure)%inner, word_of(child))
      if (e > 0) then
        if (symbol(entry(e)%symbol)%kind == s_intrinsic) call complain(node(child)%token, 'the name of an intrinsic procedure here')
      end if
    end if
    node(n)%symbol = s
    symbol(s)%host = procedure
    symbol(s)%is_external = symbol(procedure)%is_external
    symbol(s)%is_pure = symbol(procedure)%is_pure
    symbol(s)%is_elemental = symbol(procedure)%is_elemental
    symbol(s)%is_recursive = symbol(procedure)%is_recursive
    symbol(s)%is_bound = has_binding(child)
    call find_binding_names(child)
    call open_scope(s)
    count = 0
    child = node(child)%next
    do while (child > 0)
      if (node(child)%kind /= 0 .and. node(child)%kind /= r_dummy_arg) exit
      count = count + 1
      if (node(child)%kind == r_dummy_arg .and. node(child)%child == 0) then
        call enter_star(count, node(child)%token, dummy)
      else
        e = find_in(symbol(procedure)%inner, word_of(child))
        call enter_alias(word_of(child), (entry(e)%symbol), node(child)%token)
      end if
      child = node(child)%next
    end do
    symbol(s)%arguments = count
    if (result > 0) then
      symbol(s)%result = result
      call check_interface(s)
      if (symbol(procedure)%result > 0) call check_entry_result(procedure, result)
    end if
    call leave_scope()
  end subroutine declare_entry

  !> The results of a function and its entry statements are the same or can share their storage (F2023 15.6.2.6)
  subroutine check_entry_result(procedure, result)
    integer, intent(in) :: procedure, result
    integer :: own, difference
    own = symbol(procedure)%result
    if (symbol(own)%type == 0 .or. symbol(result)%type == 0) return
    if (symbol(own)%is_procedure .or. symbol(result)%is_procedure) return
    difference = 0
    call compare_values(own, result, difference)
    if (difference == 0 .and. (symbol(own)%is_pointer .eqv. symbol(result)%is_pointer) .and. &
        (symbol(own)%is_allocatable .eqv. symbol(result)%is_allocatable)) return
    if (types(symbol(own)%type)%base == b_character .and. types(symbol(result)%type)%base == b_character) then
      if (symbol(own)%is_allocatable .neqv. symbol(result)%is_allocatable) &
        call complain(symbol(procedure)%token, 'an entry statement needs a function with the same or a simple result')
      return
    end if
    if (.not. can_share_storage(own)) then
      call complain(symbol(procedure)%token, 'an entry statement needs a function with the same or a simple result')
    else if (.not. can_share_storage(result)) then
      call complain(symbol(result)%token, 'an entry statement needs the same result as the function or a simple one')
    end if
  end subroutine check_entry_result

  function can_share_storage(s) result(answer)       ! one number of a default kind or double precision, or a logical value
    integer, intent(in) :: s
    logical :: answer
    integer :: base, kind
    answer = .false.
    if (symbol(s)%rank /= 0 .or. symbol(s)%is_pointer .or. symbol(s)%is_allocatable) return
    base = types(symbol(s)%type)%base
    kind = types(symbol(s)%type)%kind
    if (base == b_integer .or. base == b_logical) answer = kind == types(t_integer)%kind
    if (base == b_real) answer = kind == types(t_real)%kind .or. kind == types(t_double)%kind
    if (base == b_complex) answer = kind == types(t_real)%kind
    if (base == b_unknown) answer = .true.
  end function can_share_storage

  subroutine copy_interface(from, s)                 ! module procedure s: arguments and result come from the interface
    integer, intent(in) :: from, s
    integer :: e, copy
    call open_scope(s)
    e = scope(symbol(from)%inner)%first
    do while (e /= 0)
      call enter_alias((entry(e)%name), (entry(e)%symbol), symbol(s)%token)
      copy = find_in(current_scope, (entry(e)%name))
      if (copy > 0) entry(copy)%is_used = entry(e)%is_used
      e = entry(e)%next
    end do
    call leave_scope()
    symbol(s)%arguments = symbol(from)%arguments
    symbol(s)%result = symbol(from)%result
    symbol(s)%type = symbol(from)%type
    symbol(s)%rank = symbol(from)%rank
    symbol(s)%elements = symbol(from)%elements
    symbol(s)%is_pure = symbol(from)%is_pure
    symbol(s)%is_elemental = symbol(from)%is_elemental
    symbol(s)%is_recursive = symbol(from)%is_recursive
  end subroutine copy_interface

  recursive subroutine declare_contained(part)       ! the procedures behind contains, 0: none
    integer, intent(in) :: part
    integer :: n
    if (part == 0) return
    n = node(node(part)%child)%next
    do while (n > 0)
      if (node(n)%kind == r_function_subprogram .or. node(n)%kind == r_subroutine_subprogram) call check_host_names(n)
      if (node(n)%kind == r_separate_module_subprogram) then
        call declare_separate_procedure(n)
      else if (node(n)%kind == r_function_subprogram .or. node(n)%kind == r_subroutine_subprogram) then
        call declare_procedure(n, .false.)
        call declare_entries(n, node(n)%symbol)
      else if (.not. is_templated(node(n)%kind)) then
        call reject(node(n)%token, 'not supported')
      end if
      n = node(n)%next
    end do
  end subroutine declare_contained

  subroutine check_host_names(n)                     ! the host and its entry statements use these names already
    integer, intent(in) :: n
    integer :: owner, name, e, s, t
    owner = scope(current_scope)%owner
    if (owner == 0) return
    t = node(name_of_template(n))%token
    name = token(t)%value
    if (symbol(owner)%name == name .and. symbol(owner)%parent == 0 .and. symbol(owner)%token > 0) &
      call reject(t, 'the host has this name')
    e = find_in(current_scope, name)
    if (e > 0) then
      if (symbol(entry(e)%symbol)%argument > 0) call reject(t, 'an argument of the host has this name')
      if (symbol(entry(e)%symbol)%kind == s_generic) then
        if (has_body(entry(e)%symbol)) call reject(t, 'a generic name for other procedures')
      end if
    end if
    if (.not. is_procedure_kind(owner)) return
    e = find_in(symbol(owner)%scope, name)
    if (e == 0) return
    s = entry(e)%symbol
    if (is_procedure_kind(s) .and. symbol(s)%token > symbol(owner)%token .and. symbol(s)%token < t) &
      call reject(t, 'the host has an entry with this name')
  end subroutine check_host_names

  recursive subroutine declare_separate_procedure(n)           ! module procedure s, whose arguments are in an interface
    integer, intent(in) :: n
    integer :: name, from, s, specification
    name = node(node(node(n)%child)%child)%token
    from = find(token(name)%value)
    if (from > 0) then
      if (symbol(from)%result > 0 .and. symbol(from)%arguments < 0) from = symbol(from)%result     ! of a generic name
      if (.not. symbol(from)%is_module_procedure) from = 0
    end if
    if (from == 0) then
      if (sees_unknown()) return
      call reject(name, 'needs an interface with module')
    end if
    if (symbol(from)%scope == current_scope) then
      s = from
      symbol(s)%is_module_procedure = .false.
    else
      call enter_procedure(token(name)%value, (symbol(from)%kind), name, s)
      call copy_interface(from, s)
    end if
    node(n)%symbol = s
    specification = child_of_kind(n, r_specification_part)
    call resume_scope(symbol(s)%inner)
    call forget_locals(symbol(s)%result)
    call forget_interface(specification, symbol(s)%result)
    call declare_all(specification)
    call complete_names()
    call leave_scope()
  end subroutine declare_separate_procedure

  subroutine forget_locals(result)                   ! what is no argument in the interface. With extensions it stays if its name is new
    integer, intent(in) :: result
    integer :: e, next, hidden
    logical :: is_local
    e = scope(current_scope)%first
    do while (e > 0)
      next = entry(e)%next
      hidden = entry(e)%hidden
      is_local = entry(e)%is_used
      if (symbol(entry(e)%symbol)%kind == s_variable .and. symbol(entry(e)%symbol)%argument == 0 .and. &
          entry(e)%symbol /= result) is_local = .true.
      if (symbol(entry(e)%symbol)%kind == s_constant) is_local = .true.
      if (entry(e)%name > 0 .and. is_local .and. hidden == 0) then         ! 15.6.2.5 gives only the interface to the body
        if (find_in(current_scope, entry(e)%name) == e .and. .not. accepts_all) call forget_entry(e)
      else if (entry(e)%name > 0 .and. is_local) then
        if (find_in(current_scope, entry(e)%name) == e .and. symbol(entry(hidden)%symbol)%kind /= s_intrinsic .and. &
            entry(hidden)%scope /= current_scope) call forget_entry(e)
      end if
      e = next
    end do
  end subroutine forget_locals

  subroutine forget_interface(specification, result) ! what its body declares again, except arguments and the result
    integer, intent(in) :: specification, result
    integer :: n, a, e
    if (specification == 0) return
    n = node(specification)%child
    do while (n > 0)
      a = 0
      if (node(n)%kind == r_type_declaration_stmt) a = node(n)%child
      do while (a > 0)
        if (node(a)%kind == r_entity_decl) then
          e = find_in(current_scope, word_of(node(a)%child))
          if (e > 0) then
            if (symbol(entry(e)%symbol)%argument == 0 .and. entry(e)%symbol /= result) call forget_entry(e)
          end if
        end if
        a = node(a)%next
      end do
      if (node(n)%kind == r_interface_block) call forget_bodies(n, result)
      n = node(n)%next
    end do
  end subroutine forget_interface

  subroutine forget_bodies(block, result)
    integer, intent(in) :: block, result
    integer :: n, name, e
    n = node(block)%child
    do while (n > 0)
      if (node(n)%kind == r_interface_body) then
        name = node(node(n)%child)%child
        if (node(name)%kind == r_prefix) name = node(name)%next
        e = find_in(current_scope, word_of(name))
        if (e > 0) then
          if (symbol(entry(e)%symbol)%argument == 0 .and. entry(e)%symbol /= result) call forget_entry(e)
        end if
      end if
      n = node(n)%next
    end do
  end subroutine forget_bodies

  ! ------ Templates

  ! instantiate t{integer}, only: a => b and instantiate :: a => b{integer}
  recursive subroutine declare_instance(n)
    integer, intent(in) :: n
    integer :: child, place, name, last
    logical :: is_only
    child = node(n)%child
    if (node(n)%kind == r_templated_subp_instantiate_stmt) then
      call make_instance_of(node(node(child)%next)%token, place, name)
      last = find_in(place, name)
      call enter_alias(word_of(child), (entry(last)%symbol), node(child)%token)
      return
    end if
    call make_instance_of(node(child)%token, place, name)
    last = closing(node(child)%token + 1)
    is_only = token(last + 1)%value == symbol_code(',', ' ') .and. token(last + 2)%value == w_only .and. &
              token(last + 3)%value == symbol_code(':', ' ')
    child = node(child)%next
    do while (child > 0)
      if (node(child)%kind /= r_instantiation_arg_spec) exit
      child = node(child)%next
    end do
    call use_instance(place, child, is_only, node(n)%token)
  end subroutine declare_instance

  ! The scope of an instance: token t is the name of the template, and its arguments follow
  recursive subroutine make_instance_of(t, place, name)
    integer, intent(in) :: t
    integer, intent(out) :: place, name              ! name: of the template, and of the procedure if it is one
    integer :: template, first, count, i, home, tree
    logical :: was_declaring
    name = token(t)%value
    template = find(name)
    if (template == 0) call reject(t, 'no such template')
    if (symbol(template)%kind /= s_template) call reject(t, 'no template')
    name = symbol(template)%name
    call read_actuals(template, t + 1, first, count)
    call find_same_instance(template, first, count, i)
    if (i > 0) then
      place = instance(i)%scope
      return
    end if
    home = current_scope
    was_declaring = is_declaring
    call copy_tree((symbol(template)%start), tree)
    call change_scope((symbol(template)%scope))
    call open_block()
    place = current_scope
    scope(place)%is_instance = .true.
    call add_instance(template, first, count, tree)
    call enter_actuals(first, count)
    call make_wrappers(tree, first, count)
    if (is_templated(node(tree)%kind)) then
      call make_procedure(tree)
      call declare_procedure(tree, .false.)
      call declare_entries(tree, (node(tree)%symbol))
    else
      call declare_template(tree)
    end if
    call change_scope(home)
    is_declaring = was_declaring
    if (.not. was_declaring) call find_pending()
  end subroutine make_instance_of

  ! ------ Operators as procedures
  !
  ! f(x, y) becomes x + y if the template got operator(+) for f. Where f stands for something else than such a call, it has to be a
  ! procedure. This one is made from the interface of f, with the single statement z = f(x, y)

  recursive subroutine make_wrappers(tree, first, count)
    integer, intent(in) :: tree, first, count
    integer :: i, e, s, name
    do i = first, first + count - 1
      call operator_argument(i, name)
      if (name == 0) cycle
      if (.not. needs_procedure(tree, name)) cycle
      e = find_in(current_scope, name)
      call make_wrapper(name, tree, (entry(e)%symbol), s)
      if (s > 0) entry(e)%symbol = s
    end do
  end subroutine make_wrappers

  recursive function needs_procedure(n, name) result(answer)
    integer, intent(in) :: n, name
    logical :: answer
    integer :: child
    answer = .false.
    if (node(n)%kind == r_require_stmt .or. node(n)%kind == r_requirement_construct) return
    child = node(n)%child
    if (is_templated(node(n)%kind) .or. node(n)%kind == r_template_construct) child = node(child)%next
    if (node(n)%kind == r_interface_body) child = node(child)%next
    do while (child > 0 .and. .not. answer)
      if (node(child)%child == 0 .and. .not. (node(n)%kind == e_arguments .and. child == node(n)%child)) then
        answer = (node(child)%kind == 0 .or. node(child)%kind == e_name) .and. token(node(child)%token)%kind == k_name .and. &
                 token(node(child)%token)%value == name
      else if (node(child)%child > 0) then
        answer = needs_procedure(child, name)
      end if
      child = node(child)%next
    end do
  end function needs_procedure

  ! With the interface of the name in n, a template or requirement whose arguments stand in the current scope
  recursive subroutine make_wrapper(name, n, operation, s)       ! s = 0: no interface
    integer, intent(in) :: name, n, operation
    integer, intent(out) :: s
    integer :: body, tree, requirement, t, first, count, home, other
    s = 0
    call find_body_of(name, n, body)
    if (body > 0) then
      call copy_tree(body, tree)
      call add_operation(tree, operation)
      home = current_scope
      call open_block()                              ! the name belongs to the operator in the scope around it
      scope(current_scope)%is_instance = .true.
      call declare_procedure(tree, .false.)
      s = node(tree)%symbol
      call add_instance(0, 0, 0, tree)
      call change_scope(home)
      return
    end if
    call find_requirement_of(name, n, requirement, t, other)
    if (requirement == 0) return
    home = current_scope
    call read_actuals(requirement, t, first, count)
    call open_block()
    call enter_actuals(first, count)
    call make_wrapper(other, (symbol(requirement)%start), operation, s)
    call change_scope(home)
  end subroutine make_wrapper

  subroutine add_operation(tree, operation)          ! the interface becomes a procedure with this statement
    integer, intent(in) :: tree, operation
    character(len=1) :: digit(12)
    integer :: name, own, e, number, i, call_node, head, part, n, argument, last, result, statement
    number = operation
    do i = size(digit), 2, -1
      digit(i) = achar(ichar('0') + mod(number, 10))
      number = number/10
    end do
    digit(1) = '{'
    call enter_name(spelling, digit, own)
    e = find_in(current_scope, own)
    if (e == 0) call enter_alias(own, operation, (symbol(operation)%token))
    call add_name(own, (node(tree)%token), i)
    call new_node(e_arguments, i, call_node)
    call new_node(e_name, i, head)
    node(call_node)%child = head
    name = name_of_template(tree)
    argument = node(name)%next
    last = head
    do while (argument > 0)
      if (node(argument)%kind /= 0 .and. node(argument)%kind /= r_dummy_arg) exit
      call new_node(e_name, (node(argument)%token), n)
      node(last)%next = n
      last = n
      argument = node(argument)%next
    end do
    node(call_node)%last = last
    if (node(node(tree)%child)%kind == r_function_stmt) then
      node(tree)%kind = r_function_subprogram
      call find_result_name(argument, name, result)
      call new_node(r_assignment_stmt, (node(tree)%token), statement)
      call new_node(e_name, (node(result)%token), n)
      node(statement)%child = n
      node(n)%next = call_node
    else
      node(tree)%kind = r_subroutine_subprogram
      call new_node(r_call_stmt, (node(tree)%token), statement)
      node(statement)%child = call_node
    end if
    node(statement)%last = call_node
    call new_node(r_execution_part, (node(tree)%token), part)
    node(part)%child = statement
    node(part)%last = statement
    n = node(tree)%child
    do while (node(node(n)%next)%next > 0)
      n = node(n)%next
    end do
    node(part)%next = node(n)%next
    node(n)%next = part
  end subroutine add_operation

  recursive subroutine declare_template(tree)        ! what stands in it
    integer, intent(in) :: tree
    integer :: specification, part
    if (node(tree)%kind /= r_template_construct) call reject(node(tree)%token, 'only templates have instances')
    specification = child_of_kind(tree, r_template_specification_part)
    part = child_of_kind(tree, r_template_subprogram_part)
    if (specification > 0) node(specification)%kind = r_specification_part
    if (part > 0) node(part)%kind = r_module_subprogram_part
    call enter_templates(part)
    call declare_all(specification)
    call complete_names()
    call declare_contained(part)
    call set_access(specification)
  end subroutine declare_template

  subroutine make_procedure(tree)                    ! from one with deferred arguments, which no longer stand behind its name
    integer, intent(in) :: tree
    integer :: name, n, last, specification
    name = name_of_template(tree)
    last = closing(node(name)%token + 1)
    n = node(name)%next
    do while (n > 0)
      if (node(n)%token > last) exit
      n = node(n)%next
    end do
    node(name)%next = n
    if (n == 0) node(node(tree)%child)%last = name
    if (node(tree)%kind == r_templated_func_subprogram) then
      node(tree)%kind = r_function_subprogram
      node(node(tree)%child)%kind = r_function_stmt
    else
      node(tree)%kind = r_subroutine_subprogram
      node(node(tree)%child)%kind = r_subroutine_stmt
    end if
    specification = child_of_kind(tree, r_templated_subp_specification_part)
    if (specification > 0) node(specification)%kind = r_specification_part
  end subroutine make_procedure

  subroutine declare_deferred_constant(n)            ! deferred integer, parameter :: a(3). Type and value are those of the argument
    integer, intent(in) :: n
    integer :: child, usual_shape, shape, e, s
    usual_shape = 0
    child = node(n)%child
    do while (child > 0)
      if (node(child)%kind == r_deferred_const_attr_spec .and. node(child)%child > 0) usual_shape = node(child)%child
      if (node(child)%kind == r_deferred_const_entity_decl) then
        e = find_in(current_scope, word_of(node(child)%child))
        shape = node(node(child)%child)%next
        if (shape == 0) shape = usual_shape
        if (e > 0 .and. shape > 0) then
          s = entry(e)%symbol
          symbol(s)%rank = 0
          call find_shape(shape, s)
          call find_start(s, (symbol(s)%start), .false.)
        end if
      end if
      child = node(child)%next
    end do
  end subroutine declare_deferred_constant

  ! Declarations and instantiations between statements belong to the whole unit, as if they stood in front of the statements
  subroutine move_declarations(unit)
    integer, intent(in) :: unit
    integer :: part, specification, n, next, before
    part = child_of_kind(unit, r_execution_part)
    if (part == 0) return
    n = node(part)%child
    before = 0
    do while (n > 0)
      next = node(n)%next
      select case (node(n)%kind)
      case (r_type_declaration_stmt, r_template_instantiate_stmt, r_templated_subp_instantiate_stmt, r_namelist_stmt)
        specification = child_of_kind(unit, r_specification_part)
        if (specification == 0) then
          call new_node(r_specification_part, (node(n)%token), specification)
          if (node(unit)%child == part) then
            node(unit)%child = specification
          else
            node(node(unit)%child)%next = specification
          end if
          node(specification)%next = part
        end if
        node(n)%next = 0
        if (node(specification)%child == 0) then
          node(specification)%child = n
        else
          node(node(specification)%last)%next = n
        end if
        node(specification)%last = n
        if (before == 0) then
          node(part)%child = next
        else
          node(before)%next = next
        end if
      case default
        before = n
      end select
      n = next
    end do
  end subroutine move_declarations

  ! ------ The end of a specification part

  subroutine complete_names()                        ! of the current scope
    integer :: e, s, owner, result, outside
    owner = scope(current_scope)%owner
    result = 0
    if (owner > 0) result = symbol(owner)%result
    e = scope(current_scope)%first
    do while (e /= 0)
      s = entry(e)%symbol
      if (.not. entry(e)%is_used .and. symbol(s)%scope == current_scope) then
        if (has_interface_body(s)) call part_from_interface(e, s)
        if (symbol(s)%kind == s_type .and. symbol(s)%is_known) then
          outside = 0                                ! an interface without import
          if (accepts_all) outside = find_outward(scope(current_scope)%outer, (entry(e)%name))
          if (outside > 0) then
            if (symbol(outside)%kind /= s_type) outside = 0
          end if
          if (outside == 0) call reject_name(symbol(s)%token, 'type not declared')
          if (outside > 0) call replace_type(s, outside)
          if (outside > 0) entry(e)%symbol = outside
        end if
        if (symbol(s)%kind == s_variable .or. symbol(s)%kind == s_constant) call complete_variable(s, s == result)
        if (symbol(s)%kind == s_function .and. symbol(s)%start > 0) call check_statement_function(s)
      end if
      e = entry(e)%next
    end do
  end subroutine complete_names

  subroutine check_statement_function(s)
    integer, intent(in) :: s
    integer :: e, dummy, outside, definition
    definition = node(symbol(s)%start)%token
    e = scope(symbol(s)%inner)%first
    do while (e /= 0)                                ! a later declaration confirms the implicit type
      dummy = entry(e)%symbol
      outside = find_in(current_scope, (entry(e)%name))
      if (outside > 0 .and. symbol(dummy)%argument > 0) then
        outside = entry(outside)%symbol
        if (symbol(outside)%kind == s_variable .and. symbol(outside)%declared > definition .and. &
            symbol(outside)%type > 0 .and. symbol(outside)%type /= symbol(dummy)%type) &
          call complain((symbol(outside)%declared), 'a statement function has used this name with another type')
      end if
      e = entry(e)%next
    end do
    if (uses_function(s, s)) call complain(definition, 'a statement function that needs its own value')
  end subroutine check_statement_function

  !> The statement function s or one in front of target needs the function target
  recursive function uses_function(s, target) result(answer)
    integer, intent(in) :: s, target
    logical :: answer
    integer :: t, other
    answer = .false.
    symbol(s)%collected = -target                    ! has been looked at for this one
    t = closing(node(symbol(s)%start)%token + 1) + 2
    do while (token(t)%kind /= k_end .and. .not. answer)
      if (token(t)%kind == k_name) then
        other = 0
        if (find_in(symbol(s)%inner, token(t)%value) == 0) other = find_in(current_scope, token(t)%value)
        if (is_symbol(t - 1, '%', ' ')) other = 0    ! x%im
        if (other > 0) then
          other = entry(other)%symbol
          answer = other == target
          if (.not. answer .and. symbol(other)%kind == s_function .and. symbol(other)%start > 0 .and. &
              symbol(other)%start < symbol(target)%start .and. symbol(other)%collected /= -target) &
            answer = uses_function(other, target)
        end if
      end if
      t = t + 1
    end do
  end function uses_function

  function has_interface_body(s) result(answer)      ! interface; subroutine p(); end subroutine; end interface; pointer p
    integer, intent(in) :: s
    logical :: answer
    answer = is_procedure_kind(s) .and. symbol(s)%is_external .and. symbol(s)%argument == 0
    if (answer) answer = symbol(s)%is_pointer .and. symbol(s)%inner > 0 .or. symbol(s)%address > 0
  end function has_interface_body

  subroutine part_from_interface(e, s)               ! the name becomes a variable, no program can use that of the interface
    integer, intent(in) :: e
    integer, intent(inout) :: s
    character(len=1) :: word(20)
    integer :: old, name, count, number, owner
    old = s
    count = 1
    word(1) = '.'
    number = old
    do while (number > 0)
      count = count + 1
      word(count) = achar(48 + mod(number, 10))
      number = number/10
    end do
    call enter_name(spelling, word(1:count), name)
    call enter(name, s_variable, symbol(old)%token, s)
    entry(scope(current_scope)%last)%symbol = old
    entry(e)%symbol = s
    symbol(s)%name = symbol(old)%name
    symbol(old)%name = name
    symbol(s)%type = symbol(old)%type
    symbol(s)%target = name
    symbol(s)%is_procedure = .true.
    symbol(s)%is_pointer = symbol(old)%is_pointer
    symbol(s)%is_saved = symbol(old)%is_saved .or. is_saved_unit() .and. symbol(old)%address == 0
    symbol(s)%address = symbol(old)%address
    symbol(old)%is_pointer = .false.
    symbol(old)%is_procedure = .false.
    symbol(old)%address = 0
    owner = scope(current_scope)%owner
    if (owner == 0) return
    if (is_procedure_kind(owner) .and. symbol(owner)%result == old) symbol(owner)%result = s
  end subroutine part_from_interface

  subroutine set_address_type(s)
    integer, intent(in) :: s
    integer :: type
    call get_type(b_integer, 8, 0, 0, type)
    symbol(s)%type = type
  end subroutine set_address_type

  function is_result_of_entry(s) result(answer)      ! an ENTRY statement with this name follows
    integer, intent(in) :: s
    logical :: answer
    integer :: k, t
    answer = .false.
    do k = statement_of(symbol(s)%token), statements
      t = statement(k)%first
      if (token(t)%kind /= k_name .or. token(t + 1)%kind /= k_name) cycle
      if (token(t)%value == w_entry .and. token(t + 1)%value == symbol(s)%name) answer = .true.
      if (answer) return
    end do
  end function is_result_of_entry

  subroutine complete_variable(s, is_result)
    integer, intent(in) :: s
    logical, intent(in) :: is_result
    integer :: length
    if (symbol(s)%address > 0) symbol(s)%is_saved = .false.
    if (symbol(s)%kind == s_variable .and. .not. symbol(s)%is_saved .and. symbol(s)%argument == 0 .and. &
        symbol(s)%address == 0 .and. .not. is_result .and. symbol(s)%name > 0 .and. &
        (symbol(s)%is_pointer .or. .not. symbol(s)%is_procedure)) then
      if (is_saved_unit()) then                      ! no declaration has said it, only a statement such as pointer :: a
        symbol(s)%is_saved = .true.
        symbol(s)%is_kept = .true.
      end if
    end if
    if (symbol(s)%name <= 0 .or. symbol(s)%is_procedure) return
    if (symbol(s)%is_address .and. symbol(s)%type == 0) call set_address_type(s)
    if (symbol(s)%is_address .and. symbol(s)%argument == 0 .and. is_saved_unit()) symbol(s)%is_saved = .true.
    if (symbol(s)%type == 0) then
      symbol(s)%is_undeclared = symbol(s)%argument > 0 .and. symbol(s)%rank == 0
      if (symbol(s)%is_undeclared .and. usual_type(current_scope, symbol(s)%name) == 0 .and. .not. is_lost(symbol(s)%name)) &
        return                                       ! perhaps it is called
      call set_usual_type(s, symbol(s)%token)
    end if
    if (symbol(s)%kind == s_constant) return
    length = types(symbol(s)%type)%length
    if (symbol(s)%argument == 0 .and. (symbol(s)%intent /= intent_none .or. symbol(s)%is_optional)) &
      call reject(symbol(s)%token, 'no dummy argument')
    if (length == l_assumed .and. symbol(s)%argument == 0 .and. .not. is_result) then
      if (.not. is_result_of_entry(s)) call reject(symbol(s)%token, 'length unknown')
    end if
    if (length == l_deferred .and. .not. symbol(s)%is_allocatable .and. .not. symbol(s)%is_pointer) &
      call reject(symbol(s)%token, 'needs allocatable or pointer')
    if (symbol(s)%rank == 0) return
    if (symbol(s)%shape == a_assumed_size .and. symbol(s)%bounds > 0) call check_stars(symbol(s)%bounds, s, .true.)
    if (symbol(s)%shape == a_assumed) then
      if (symbol(s)%is_allocatable .or. symbol(s)%is_pointer) then
        symbol(s)%shape = a_deferred
      else if (symbol(s)%argument == 0) then
        call reject(symbol(s)%token, 'needs a size')
      end if
    else if (symbol(s)%shape == a_assumed_size .and. symbol(s)%argument == 0 .and. symbol(s)%address == 0) then
      call reject(symbol(s)%token, 'needs a size')
    else if (symbol(s)%shape == a_explicit .and. (symbol(s)%is_allocatable .or. symbol(s)%is_pointer)) then
      call reject(symbol(s)%token, 'the size of an allocatable array comes with allocate')
    end if
  end subroutine complete_variable

end module declarations
