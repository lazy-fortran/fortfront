! The meaning of the statements: the types of all their expressions, and the names that are only known in a construct.
module statements_meaning
  use, intrinsic :: iso_fortran_env, only: int64
  use pointer_uses, only: note_target
  use loop_calls, only: open_counter, close_counter, note_change
  use symbols, only: scope
  use rule_numbers, only: r_save_stmt
  use symbols, only: entry, find_in
  use constant_values, only: find_number
  use exact_numbers, only: exact_number, c_zero, cut_fraction
  use expression_types, only: check_pure_target
  use references, only: same_types
  use symbols, only: s_function
  use references, only: result_of
  use rule_numbers, only: r_event_wait_stmt
  use rule_numbers, only: r_event_post_stmt
  use rule_numbers, only: r_unlock_stmt
  use rule_numbers, only: r_lock_stmt
  use references, only: has_lock
  use fortran_tokens, only: tokens, k_name, k_end, statement, statement_of
  use fortran_tokens, only: spelling, token, symbol_code
  use names, only: enter_text
  use messages, only: object_to, year_at, complain, need_standard
  use messages, only: reject, reject_end, is_extended, last_action
  use tree, only: e_intrinsic
  use messages, only: accepts_all
  use tree, only: node, nodes, new_node, child_of_kind, e_name, e_arguments, e_call, e_empty, e_member, e_section, e_images, &
               e_alternate, &
               e_unary, &
                  e_element, e_part, e_substring, e_implied_do
  use expressions, only: read_expression, is_symbol
  use rule_numbers, only: r_select_type_stmt, r_select_rank_stmt, r_label_do_stmt, r_block, r_execution_part, &
                          r_specification_part, r_block_specification_part, r_goto_stmt, r_computed_goto_stmt, r_assign_stmt, &
                              r_assigned_goto_stmt, &
                          r_forall_construct, r_where_construct, r_forall_stmt, r_if_construct, r_case_construct, &
                          r_do_construct, r_if_stmt, r_if_then_stmt, r_else_if_stmt, r_assignment_stmt, r_call_stmt, &
                          r_nonlabel_do_stmt, r_loop_control, r_select_case_stmt, r_allocate_stmt, r_deallocate_stmt, &
                          r_allocate_object, r_stop_stmt, r_return_stmt, r_case_stmt, r_else_stmt, r_end_if_stmt, r_end_do_stmt, &
                          r_end_select_stmt, r_cycle_stmt, r_exit_stmt, r_continue_stmt, r_pointer_assignment_stmt, &
                          r_nullify_stmt, r_where_stmt, r_where_construct_stmt, r_masked_elsewhere_stmt, r_associate_construct, &
                          r_block_construct, r_select_type_construct, r_select_rank_construct, r_critical_construct, &
                          r_change_team_construct, r_change_team_stmt, r_coarray_association, r_team_value, r_data_stmt, &
                          r_equivalence_stmt, &
                          r_namelist_stmt, r_include_stmt, r_arithmetic_if_stmt, r_format_stmt, r_entry_stmt, r_elsewhere_stmt, &
                          r_end_where_stmt, r_end_forall_stmt, r_end_critical_stmt, r_sync_stat, r_read_stmt, &
                          r_write_stmt, r_print_stmt, r_open_stmt, r_close_stmt, r_inquire_stmt, r_backspace_stmt, &
                          r_endfile_stmt, r_rewind_stmt, r_flush_stmt, r_wait_stmt, r_error_stop_stmt, r_stop_code, r_pause_stmt, &
                          r_concurrent_header, r_concurrent_control, r_integer_type_spec, r_concurrent_locality, r_case_value, &
                          r_association, r_bounds_remapping, r_selector, &
                          r_type_guard_stmt, r_select_rank_case_stmt, r_alloc_opt, r_allocation, &
                          r_implicit_part, r_namelist_group_object, r_stmt_function_stmt, r_data_stmt_object
  use constant_values, only: find_value, is_constant_expression
  use references, only: fits_procedure, tell_difference, found_difference, found_dummy, is_variable, is_index_name, has_attribute, &
      is_procedure_value, types_fit, takes_any, n_assignment, &
                        need_pure, &
                        is_in_pure, is_protected, concurrent_loops, is_unknown, dispatching, is_on_other_image, &
                        has_list_of_indices
  use references, only: is_target, is_coarray, is_within
  use expression_types, only: check_range_of
  use value_checks, only: check_shapes, check_lengths, has_gaps
  use part_checks, only: check_whole
  use storage_checks, only: check_allocate, check_equivalence
  use expression_types, only: find_types, find_actual, find_call, find_object, need_type, need_scalar, find_type, find_operator, &
                              find_items, find_pending, can_convert, fit_logical, set_index, found_length, &
                              is_in_statement_function
  use expression_types, only: is_in_data, fit_value
  use data_checks, only: open_data_checks, check_data, check_first_values
  use symbols, only: is_block_data, l_assumed
  use array_sizes, only: count_elements
  use labels, only: use_label, assign_label, wait_for_labels
  use transfers, only: find_transfer
  use branch_rules, only: check_return
  use body_rules, only: check_atomic, check_workshare, check_teams
  use declarations, only: declare_all, complete_names, find_coshape
  use symbols, only: is_procedure_kind, tell_types, s_intrinsic
  use references, only: interface_of
  use symbols, only: intent_in, a_assumed_size, a_deferred, any_rank, b_character, b_derived, b_integer, b_logical, b_nothing, &
                     b_procedure, enter, find, leave_scope, make_class, open_block, resume_scope, s_variable, symbol, types, &
                     b_any, b_unknown, s_unknown, sees_unknown, b_real, current_scope, s_operator, change_scope
  use constraints, only: check_symbols, check_explicit
  use rule_numbers, only: r_directive_construct, r_directive_private, r_directive_declaration_stmt
  use directive_constructs, only: d_barrier, d_error, d_other, d_atomic, d_workshare, d_target
  use directive_meaning, only: open_region, close_region, find_clauses, find_placements, next_private, &
                               open_statement_of, set_statement_of, add_local, f_private, f_first, f_reduction, &
                               find_directive_declaration
  use region_rules, only: check_critical, loops, region_clauses, regions
  use declared_directives, only: check_late_directive
  use type_checks, only: check_host_types
  use group_checks, only: check_group_object
  implicit none
  private
  public :: open_statements, find_statements, find_late, check_names

  integer :: dispatched = 0, dispatched_way = 0      ! the statement behind the directive dispatch
  integer, allocatable :: label_of(:), scope_of(:)   ! the names of constructs: their tokens, and where they stand
  integer :: names_used = 0
  integer :: w_stat, w_mold
  integer :: w_out                                   ! of a combination, omp_out
  integer :: w_outside                               ! the variable outside in the text of a clause
  integer :: w_concurrent, w_source, w_errmsg, w_class, w_local, w_local_init, w_reduce, w_default, w_none, w_rank, w_do

contains

  subroutine open_statements()                       ! before the tokens are read
    dispatched = 0
    names_used = 0
    call enter_text(spelling, 'concurrent', w_concurrent)
    call enter_text(spelling, 'omp_orig', w_outside)
    call enter_text(spelling, 'omp_out', w_out)
    call enter_text(spelling, 'class', w_class)
    call enter_text(spelling, 'source', w_source)
    call enter_text(spelling, 'errmsg', w_errmsg)
    call enter_text(spelling, 'stat', w_stat)
    call enter_text(spelling, 'mold', w_mold)
    call enter_text(spelling, 'local', w_local)
    call enter_text(spelling, 'local_init', w_local_init)
    call enter_text(spelling, 'reduce', w_reduce)
    call enter_text(spelling, 'default', w_default)
    call enter_text(spelling, 'none', w_none)
    call enter_text(spelling, 'rank', w_rank)
    call enter_text(spelling, 'do', w_do)
  end subroutine open_statements

  ! The name in front of a construct or in the first statement of a unit is the only one that its other statements can have
  subroutine check_names(n, is_construct)
    integer, intent(in) :: n
    logical, intent(in) :: is_construct              ! the last statement repeats the name
    integer :: name, other, child
    other = 0
    child = node(n)%child
    name = child_of_kind(child, 0)
    if (node(child)%kind == r_select_type_stmt .or. node(child)%kind == r_select_rank_stmt) call find_construct_name(child, name)
    if (is_construct .and. name > 0) call check_host_types(token(node(name)%token)%value)
    if (name > 0 .and. (is_construct .or. node(n)%kind == r_where_construct .or. node(n)%kind == r_forall_construct .or. &
                        node(n)%kind == r_select_type_construct .or. node(n)%kind == r_select_rank_construct)) &
      call note_name(node(name)%token)
    if (node(child)%kind == r_label_do_stmt) return
    do while (node(child)%next > 0)
      child = node(child)%next
      other = 0
      if (is_construct_part(child)) other = child_of_kind(child, 0)
      if (other > 0) then
        if (name == 0) call reject(node(other)%token, 'a name without one at the beginning')
        if (token(node(other)%token)%value /= token(node(name)%token)%value) &
          call reject_end(node(other)%token, 'another name than at the beginning')
      end if
    end do
    if (is_construct .and. name > 0 .and. other == 0) call reject(node(child)%token, 'needs the name of the construct')
  end subroutine check_names

  function first_use(t) result(at)                  ! name: block hides a variable, so its uses in the construct are wrong
    integer, intent(in) :: t
    integer :: at, k, w_block
    at = t
    call enter_text(spelling, 'block', w_block)
    if (token(t + 2)%kind /= k_name .or. token(t + 2)%value /= w_block) return
    do k = t + 3, tokens
      if (token(k)%kind /= k_name .or. token(k)%value /= token(t)%value) cycle
      if (token(k - 1)%kind == k_name .and. token(k - 1)%value == w_block) return
      if (token(k - 1)%kind == k_name) cycle         ! exit i
      at = k
      return
    end do
  end function first_use

  subroutine note_name(t)                            ! no two constructs of a scope have the same one (F2023 19.3.1)
    integer, intent(in) :: t
    integer, allocatable :: more(:)
    integer :: i
    if (token(t)%kind /= k_name) return              ! do 10 i = 1, n
    do i = 1, names_used
      if (scope_of(i) /= current_scope .or. label_of(i) == t) cycle
      if (token(label_of(i))%value == token(t)%value) call complain(t, 'another construct has this name')
    end do
    i = find_in(current_scope, token(t)%value)
    if (i > 0) then
      if (symbol(entry(i)%symbol)%kind == s_variable .and. symbol(entry(i)%symbol)%scope == current_scope) &
        call complain(first_use(t), 'a variable has the name of a construct')
    end if
    if (.not. allocated(label_of)) allocate (label_of(100), scope_of(100))
    if (names_used == size(label_of)) then
      allocate (more(2*names_used))
      do i = 1, names_used
        more(i) = label_of(i)
      end do
      call move_alloc(more, label_of)
      allocate (more(2*names_used))
      do i = 1, names_used
        more(i) = scope_of(i)
      end do
      call move_alloc(more, scope_of)
    end if
    names_used = names_used + 1
    label_of(names_used) = t
    scope_of(names_used) = current_scope
  end subroutine note_name

  function is_construct_part(n) result(answer)       ! and no statement in it, which can have other names
    integer, intent(in) :: n
    logical :: answer
    select case (node(n)%kind)
    case (r_block, r_execution_part, r_specification_part, r_block_specification_part, r_goto_stmt, r_computed_goto_stmt, &
          r_forall_construct, r_where_construct, r_forall_stmt)
      answer = .false.
    case default
      answer = .true.
    end select
  end function is_construct_part

  subroutine find_construct_name(n, name)            ! nn: select type (x => a): nn stands at the beginning, x behind (
    integer, intent(in) :: n
    integer, intent(inout) :: name
    if (name == 0) return
    if (node(name)%token /= node(n)%token) name = 0
  end subroutine find_construct_name

  ! ------ Statements

  recursive subroutine find_statements(n)            ! n and everything in it
    integer, intent(in) :: n
    integer :: child
    if (n == 0) return
    if (n == dispatched) dispatching = dispatched_way
    child = node(n)%child
    select case (node(n)%kind)
    case (r_execution_part, r_block, r_if_construct, r_case_construct)
      if (node(n)%kind /= r_execution_part .and. node(n)%kind /= r_block) call check_names(n, .true.)
      call find_children(n)
    case (r_do_construct)
      call check_names(n, .true.)
      call find_do_construct(n)
    case (r_if_stmt)
      call find_condition(child)
      call find_statements((node(child)%next))
    case (r_if_then_stmt, r_else_if_stmt)
      if (node(child)%kind == 0) child = node(child)%next        ! the name of the construct
      call find_condition(child)
    case (r_assignment_stmt)
      call find_assignment(n)
    case (r_call_stmt)
      call find_call_statement(n)
    case (r_nonlabel_do_stmt, r_label_do_stmt)
      do while (child > 0)
        if (node(child)%kind == r_loop_control) call find_loop(child)
        child = node(child)%next
      end do
    case (r_select_case_stmt)
      call find_selection(n)
    case (r_allocate_stmt)
      call find_allocate(n)
    case (r_deallocate_stmt)
      do while (child > 0)
        if (node(child)%kind == r_allocate_object) then
          call find_allocated((node(child)%child))
        else
          call find_parts(child)
        end if
        child = node(child)%next
      end do
      call check_allocate(n, 0)
    case (r_stop_stmt)
      if (child > 0) call find_stop(child)
    case (r_return_stmt)
      call check_return(node(n)%token)
      call find_parts(n)
      if (child > 0) call need_scalar(child, b_integer)
    case (r_case_stmt)                               ! read with select case
    case (r_exit_stmt)
      if (child > 0 .and. year_at(node(n)%token) < 2008) call check_exit(node(n)%token, token(node(child)%token)%value)
    case (r_else_stmt, r_end_if_stmt, r_end_do_stmt, r_end_select_stmt, r_cycle_stmt, r_continue_stmt)
    case default
      call find_other(n)
    end select
    if (n == dispatched) dispatching = 0
  end subroutine find_statements

  subroutine check_exit(t, name)                     ! before Fortran 2008 only a loop could be left
    integer, intent(in) :: t, name
    integer :: i, first
    do i = statement_of(t) - 1, 1, -1
      first = statement(i)%first
      if (token(first)%kind /= k_name .or. token(first)%value /= name .or. .not. is_symbol(first + 1, ':', ' ')) cycle
      if (token(first + 2)%value /= w_do) call need_standard(t, 2008, 'exit from something that is no loop')
      return
    end do
  end subroutine check_exit

  recursive subroutine find_children(n)
    integer, intent(in) :: n
    integer :: child
    child = node(n)%child
    do while (child > 0)
      call find_statements(child)
      child = node(child)%next
    end do
  end subroutine find_children

  recursive subroutine find_other(n)
    integer, intent(in) :: n
    integer :: child
    logical :: is_right
    child = node(n)%child
    select case (node(n)%kind)
    case (r_pointer_assignment_stmt)
      call find_pointer_assignment(n)
    case (r_nullify_stmt)
      do while (child > 0)
        call find_nullified(child)
        child = node(child)%next
      end do
    case (r_where_construct)
      call check_names(n, .false.)
      call find_children(n)
    case (r_where_stmt)
      call find_mask(child)
      call find_statements((node(child)%next))
    case (r_where_construct_stmt, r_masked_elsewhere_stmt)
      if (node(child)%kind == 0) child = node(child)%next
      call find_mask(child)
    case (r_forall_construct)
      call check_names(n, .false.)
      call find_forall(child_of_kind(child, r_concurrent_header), (node(child)%next))
    case (r_forall_stmt)
      call find_forall(child, (node(child)%next))
    case (r_associate_construct)
      call check_names(n, .true.)
      call find_associate(n)
    case (r_block_construct)
      call check_names(n, .true.)
      call find_block(n)
    case (r_select_type_construct, r_select_rank_construct)
      call check_names(n, .false.)
      call find_select_type(n)
    case (r_critical_construct)
      call check_critical(node(n)%token)
      call find_children(n)
    case (r_change_team_construct)
      call find_change_team(n)
    case (r_directive_construct)
      call find_directive(n)
    case (r_directive_declaration_stmt)
      call check_late_directive(n)
      call find_directive_declaration(n)
    case (r_change_team_stmt)
      call find_parts(child_of_kind(n, r_team_value))
      do while (child > 0)
        if (node(child)%kind == r_sync_stat) call find_parts(child)
        child = node(child)%next
      end do
    case (r_data_stmt, r_equivalence_stmt, r_namelist_stmt, r_save_stmt)
      call find_late_statement(n)
    case (r_include_stmt)
    case (r_arithmetic_if_stmt)
      call find_types(child)
      child = node(child)%next
      do while (child > 0)
        call use_label(node(child)%token)
        child = node(child)%next
      end do
    case (r_goto_stmt)
      call use_label(node(child)%token)
    case (r_assign_stmt)
      call use_label(node(child)%token)
      call assign_label(node(child)%token)
      call find_types((node(child)%next))
      call need_scalar((node(child)%next), b_integer)
      if (.not. is_variable(node(child)%next)) then  ! gfortran also takes the variable of a loop and a protected one
        is_right = .false.
        if (node(node(child)%next)%kind == e_name) is_right = symbol(node(node(child)%next)%symbol)%kind == s_variable
        if (.not. is_extended .or. .not. is_right) call reject(node(node(child)%next)%token, 'cannot be changed')
      end if
    case (r_assigned_goto_stmt)
      if (node(child)%kind == e_arguments) then      ! go to label (10, 20) looks like an array element
        child = node(child)%child
        node(n)%child = child
      end if
      call find_types(child)
      call need_scalar(child, b_integer)
      if (node(child)%next == 0) call wait_for_labels(n)
      child = node(child)%next
      do while (child > 0)
        call use_label(node(child)%token)
        child = node(child)%next
      end do
    case (r_computed_goto_stmt)
      do while (node(child)%kind == 0)
        call use_label(node(child)%token)
        child = node(child)%next
      end do
      call find_condition_number(child)
    case (r_format_stmt, r_entry_stmt, r_elsewhere_stmt, r_end_where_stmt, r_end_forall_stmt, r_end_critical_stmt)
    case (r_read_stmt, r_write_stmt, r_print_stmt, r_open_stmt, r_close_stmt, r_inquire_stmt, r_backspace_stmt, r_endfile_stmt, &
          r_rewind_stmt, r_flush_stmt, r_wait_stmt)
      call find_transfer(n)
    case (r_error_stop_stmt, r_pause_stmt)
      if (node(n)%kind == r_error_stop_stmt .and. year_at(node(n)%token) < 2018) then
        if (is_in_pure(0)) call need_standard(node(n)%token, 2018, 'a pure procedure had no error stop')
      end if
      if (child > 0) call find_stop(child)
    case (r_lock_stmt, r_unlock_stmt, r_event_post_stmt, r_event_wait_stmt)
      call find_parts(n)
      if (node(child)%kind < e_name) child = node(child)%child
      if (child == 0) return
      if (node(child)%kind < e_name .or. is_unknown(child)) return
      if (.not. has_lock(node(child)%type)) call reject(node(child)%token, 'needs a lock or event')
    case default
      call find_parts(n)
    end select
  end subroutine find_other

  recursive subroutine find_parts(n)                 ! the expressions in a node, whatever they are for
    integer, intent(in) :: n
    integer :: child
    if (n == 0) return
    child = node(n)%child
    do while (child > 0)
      if (node(child)%kind == e_implied_do) then
        call find_items(child, .false.)
        return
      else if (node(child)%kind == e_alternate .or. node(child)%kind == e_empty) then
      else if (node(child)%kind >= e_name) then
        call find_types(child)
      else if (node(child)%kind > 0) then
        call find_parts(child)
        if (node(child)%kind == r_sync_stat) call check_sync_stat(child, node(n)%child)
      end if
      child = node(child)%next
    end do
  end subroutine find_parts

  subroutine check_sync_stat(n, first)               ! stat=i or errmsg=t of an image control statement. first: node of its parts
    integer, intent(in) :: n, first
    integer :: other, value, word
    word = token(node(n)%token)%value
    other = first
    do while (other /= n)
      if (node(other)%kind == r_sync_stat .and. token(node(other)%token)%value == word) call reject(node(n)%token, 'given twice')
      other = node(other)%next
    end do
    value = node(n)%child
    if (value == 0) return
    if (is_unknown(value)) return
    if (.not. is_variable(value)) call reject(node(value)%token, 'cannot be changed')
    if (word == w_stat) call need_scalar(value, b_integer)
    if (word == w_errmsg) call need_scalar(value, b_character)
  end subroutine check_sync_stat

  subroutine find_condition(n)
    integer, intent(in) :: n
    call find_types(n)
    call need_type(n, b_logical)
  end subroutine find_condition

  subroutine find_condition_number(n)                ! go to (10, 20), n
    integer, intent(in) :: n
    call find_types(n)
    call need_type(n, b_integer)
  end subroutine find_condition_number

  subroutine find_mask(n)
    integer, intent(in) :: n
    call find_types(n)
    if (is_unknown(n)) return
    if (types(node(n)%type)%base /= b_logical .or. node(n)%rank == 0) call reject(node(n)%token, 'needs an array of logical values')
  end subroutine find_mask

  subroutine find_stop(n)
    integer, intent(in) :: n
    integer(int64) :: value
    logical :: is_known
    if (node(n)%kind == r_stop_code) then
      call find_types((node(n)%child))
      if (year_at(node(n)%token) < 2018 .and. types(node(node(n)%child)%type)%base == b_integer) then
        call find_value((node(n)%child), value, is_known)
        if (.not. is_known) call complain(node(n)%token, 'until Fortran 2018 the stop code is constant')
        if (year_at(node(n)%token) < 2008 .and. (value < 0 .or. value > 99999)) &
          call complain(node(n)%token, 'until Fortran 2008 the stop code has up to five digits')
      end if
      if (types(node(node(n)%child)%type)%base /= b_character) call need_type(node(n)%child, b_integer)
    end if
    if (node(n)%kind /= r_stop_code) call find_condition(n)
    if (node(n)%next > 0) call find_condition((node(n)%next))
  end subroutine find_stop

  ! ------ Assignments

  subroutine find_assignment(n)
    integer, intent(in) :: n
    call find_assignment_in(n, current_scope)
  end subroutine find_assignment

  subroutine find_assignment_in(n, place)            ! place: where a defined assignment is looked for
    integer, intent(in) :: n, place
    integer :: a, b, s, call_node, here
    a = node(n)%child
    b = node(a)%next
    call find_types(a)
    call find_types(b)
    if (.not. is_variable(a) .and. .not. (is_index_name(a) .and. (token(node(a)%token)%value == w_outside .or. &
        token(node(a)%token)%value == w_out))) call reject(node(a)%token, 'cannot be changed')
    if (node(a)%kind == e_name) call note_change(node(a)%symbol)
    if (is_unknown(a) .or. is_unknown(b)) return
    if (has_lock(node(a)%type)) call reject(node(a)%token, 'only lock, unlock, event and notify change this')
    if (node(a)%kind == e_call) call need_standard(node(a)%token, 2008, 'the result of a function as a variable')
    call check_whole(a)
    call check_whole(b)
    if (types(node(b)%type)%base /= b_character) call fit_value(b, (node(a)%type))
    if (types(node(a)%type)%base == b_derived .or. types(node(a)%type)%base == b_any .or. &
        .not. can_convert(node(b)%type, node(a)%type) .or. (node(b)%rank /= 0 .and. node(b)%rank /= node(a)%rank) .or. &
        (types(node(b)%type)%base == b_character .and. types(node(a)%type)%base /= b_character)) then
      here = current_scope
      call change_scope(place)
      call find_operator(n_assignment, a, (node(n)%token), s, call_node)
      call change_scope(here)
      node(a)%next = b
      node(n)%symbol = s
      if (s > 0) then
        call need_pure(s, node(n)%token)
        return
      end if
    end if
    call fit_value(b, (node(a)%type))
    call fit_logical(b, (node(a)%type))
    if (sees_unknown() .and. (types(node(a)%type)%base == b_derived .or. types(node(b)%type)%base == b_derived)) return
    if (.not. can_convert(node(b)%type, node(a)%type)) then
      call tell_types((node(b)%type), ' to ', (node(a)%type))
      call reject(node(n)%token, 'the types do not fit together')
    end if
    if (node(b)%rank /= 0 .and. node(b)%rank /= node(a)%rank) call reject(node(n)%token, 'the arrays do not fit together')
    if (types(node(a)%type)%is_class .and. .not. has_attribute(a, .false.) .and. .not. names_allocatable(a)) &
      call reject(node(a)%token, 'class needs allocatable for an assignment')
    if (types(node(a)%type)%is_class) then
      call need_standard(node(a)%token, 2008, 'a polymorphic variable had no assignment')
      if (is_coarray(a)) call reject(node(a)%token, 'a polymorphic coarray has no assignment')
    end if
    if (.not. has_attribute(a, .false.)) call check_shapes(a, b, node(n)%token)
  end subroutine find_assignment_in

  function is_abstract_interface(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    answer = .false.
    if (node(n)%kind /= e_name .or. node(n)%symbol == 0) return
    answer = symbol(node(n)%symbol)%is_abstract .and. is_procedure_kind(node(n)%symbol)
  end function is_abstract_interface

  subroutine find_pointer_assignment(n)
    integer, intent(in) :: n
    integer :: a, b, rank
    logical :: has_bounds
    a = node(n)%child
    b = node(a)%next
    has_bounds = .false.
    if (node(a)%kind == e_arguments) has_bounds = node(node(node(a)%child)%next)%kind == e_section
    if (has_bounds .and. accepts_all) then           ! p(1:1) => null() is p => null()
      call find_types(b)
      if (types(node(b)%type)%base == b_nothing .and. node(b)%kind == e_intrinsic) then
        a = node(a)%child
        node(n)%child = a
        node(a)%next = b
        has_bounds = .false.
      end if
    end if
    if (has_bounds) then
      call find_pointer_bounds(a, rank)
      a = node(a)%child
    else
      call find_actual(a)
      rank = node(a)%rank
    end if
    call find_actual(b)
    if (is_unknown(a) .or. is_unknown(b)) return
    if (has_bounds) call check_bounds((node(n)%token), (node(b)%rank), has_upper((node(n)%child)))
    if (is_procedure_value(a)) then
      if (.not. symbol(node(a)%symbol)%is_pointer) call reject(node(a)%token, 'no pointer')
      if (types(node(b)%type)%base /= b_procedure .and. types(node(b)%type)%base /= b_nothing) &
        call reject(node(b)%token, 'needs a procedure')
      if (node(a)%kind == e_member) then
        if (node(node(a)%child)%rank /= 0) call reject(node(a)%token, 'the pointer of one object only')
      end if
      if (types(node(b)%type)%base == b_procedure) then
        if (is_abstract_interface(b)) call reject(node(b)%token, 'only an interface')
        if (node(b)%kind == e_name .and. node(b)%symbol > 0) call note_target((node(a)%symbol), (node(b)%symbol), (node(b)%token))
        if (node(b)%symbol > 0) then
          if (symbol(node(b)%symbol)%convention /= symbol(node(a)%symbol)%convention) &
            call reject(node(b)%token, 'called in another way, as !gcc$ attributes says')
        end if
        if (.not. fits_procedure(b, node(a)%symbol)) then
          call tell_difference(found_difference, found_dummy)
          call object_to(node(b)%token, 'a procedure with other arguments or another result is expected')
        end if
        call check_known(a, b)
        call check_result(node(a)%symbol, b)
      end if
      return
    end if
    if (.not. has_attribute(a, .true.) .or. .not. is_changeable_pointer(a)) call reject(node(a)%token, 'no pointer')
    if (types(node(b)%type)%base == b_nothing) then
      if (node(b)%kind == e_intrinsic) call check_mold(node(node(b)%child)%next, a)
      return
    end if
    if (.not. types_fit(node(b)%type, node(a)%type) .and. .not. takes_any(node(b)%type, node(a)%type)) &
      call reject(node(n)%token, 'the types do not fit together')
    if (.not. is_target(b)) call reject(node(b)%token, 'no target')
    if (is_on_other_image(b)) call reject(node(b)%token, 'on another image')
    if (is_in_pure(0)) call check_pure_target(b)
    if (node(b)%kind == e_part) then
      if (has_list_of_indices(b)) call reject(node(b)%token, 'a list of indices gives no target')
    end if
    if (node(b)%rank /= rank .and. .not. has_bounds) call reject(node(n)%token, 'the arrays do not fit together')
    call check_lengths(a, b)
    if (node(a)%symbol == 0) return
    if (symbol(node(a)%symbol)%is_contiguous .and. has_gaps(b)) &
      call object_to(node(b)%token, 'the elements do not follow each other')
  end subroutine find_pointer_assignment

  subroutine check_result(p, b)                      ! procedure(real), pointer :: p
    integer, intent(in) :: p, b
    integer :: u, type
    if (node(b)%kind /= e_name .or. symbol(p)%type <= 0) return
    if (types(symbol(p)%type)%base == b_procedure) return
    u = interface_of(p)
    if (u > 0) then
      if (symbol(u)%arguments >= 0) return
    end if
    if (symbol(node(b)%symbol)%kind /= s_function) return
    u = result_of(node(b)%symbol)
    type = symbol(u)%type
    if (type <= 0) return
    if (.not. same_types(type, symbol(p)%type)) call reject(node(b)%token, 'a function with another type is expected')
  end subroutine check_result

  !> One of two procedures has no interface. The other one cannot have what needs one
  subroutine check_known(a, b)
    integer, intent(in) :: a, b
    integer :: s, u
    if (node(b)%kind /= e_name .and. node(b)%kind /= e_member) return
    if (symbol(node(b)%symbol)%kind == s_intrinsic) return
    s = interface_of(node(a)%symbol)
    u = interface_of(node(b)%symbol)
    if (s > 0 .and. symbol(node(b)%symbol)%is_procedure .and. symbol(node(b)%symbol)%target == 0) then
      if (is_procedure_kind(s) .and. symbol(s)%arguments >= 0) call check_explicit(s, node(b)%token)
    else if (u > 0 .and. symbol(node(a)%symbol)%is_procedure .and. symbol(node(a)%symbol)%target == 0) then
      if (is_procedure_kind(u) .and. symbol(u)%arguments >= 0) call check_explicit(u, node(b)%token)
    end if
    if (s == 0 .or. u == 0) return
    if (.not. is_procedure_kind(s) .or. .not. is_procedure_kind(u)) return
    if (symbol(s)%arguments < 0 .and. symbol(u)%arguments >= 0) call check_explicit(u, node(b)%token)
    if (symbol(u)%arguments < 0 .and. symbol(s)%arguments >= 0) call check_explicit(s, node(b)%token)
  end subroutine check_known

  subroutine check_mold(mold, a)                     ! a => null(mold)
    integer, intent(in) :: mold, a                   ! mold = 0: none
    if (mold == 0) return
    if (is_unknown(mold)) return
    if (.not. types_fit(node(mold)%type, node(a)%type)) call reject(node(mold)%token, 'other type than the pointer')
    if (node(mold)%rank /= node(a)%rank) call reject(node(mold)%token, 'other rank than the pointer')
  end subroutine check_mold

  function has_upper(n) result(answer)               ! p(1:2) => q
    integer, intent(in) :: n
    logical :: answer
    integer :: lower
    lower = node(node(node(n)%child)%next)%child
    answer = .false.
    if (lower > 0) answer = node(lower)%next > 0
    if (answer) answer = node(node(lower)%next)%kind /= e_empty
  end function has_upper

  subroutine check_bounds(t, target_rank, is_remapped)
    integer, intent(in) :: t, target_rank
    logical, intent(in) :: is_remapped
    call need_standard(t, 2003, 'a pointer took the bounds of its target')
    if (is_remapped .and. target_rank /= 1) call need_standard(t, 2008, 'the target had one dimension')
  end subroutine check_bounds

  subroutine find_pointer_bounds(n, rank)            ! p(1:) => q
    integer, intent(in) :: n
    integer, intent(out) :: rank
    integer :: dimension, bound
    call find_types((node(n)%child))
    rank = 0
    dimension = node(node(n)%child)%next
    do while (dimension > 0)
      if (node(dimension)%kind /= e_section) call reject(node(dimension)%token, 'needs a range')
      bound = node(dimension)%child
      do while (bound > 0)
        if (node(bound)%kind /= e_empty) then
          call find_types(bound)
          call need_type(bound, b_integer)
        end if
        bound = node(bound)%next
      end do
      rank = rank + 1
      dimension = node(dimension)%next
    end do
    if (rank /= node(node(n)%child)%rank .and. .not. is_unknown(node(n)%child)) call reject(node(n)%token, &
      'wrong number of indices')
  end subroutine find_pointer_bounds

  function is_changeable_pointer(n) result(answer)   ! intent(in) of a pointer means the pointer
    integer, intent(in) :: n
    logical :: answer
    answer = node(n)%kind /= e_call
    if (node(n)%kind == e_member) answer = is_variable(node(n)%child)
    if (node(n)%kind == e_name) answer = .not. is_protected(node(n)%symbol) .and. .not. is_in_pure(node(n)%symbol) .and. &
                                         symbol(node(n)%symbol)%intent /= intent_in
  end function is_changeable_pointer

  subroutine find_nullified(n)
    integer, intent(in) :: n
    integer :: expression, behind
    expression = nodes + 1
    call read_expression((node(n)%token), behind)
    call find_actual(expression)
    if (.not. has_attribute(expression, .true.) .or. .not. is_changeable_pointer(expression)) &
      call reject(node(n)%token, 'no pointer')
    node(n)%child = expression                       ! instead of its name alone
    node(n)%last = expression
  end subroutine find_nullified

  subroutine find_call_statement(n)
    integer, intent(in) :: n
    integer :: child, name, s
    child = node(n)%child
    if (node(child)%kind == e_name .or. node(child)%kind == e_member) then      ! without parentheses
      call new_node((node(child)%kind), (node(child)%token), name)
      node(name)%child = node(child)%child
      node(name)%last = node(child)%last
      node(child)%kind = e_arguments
      node(child)%child = name
      node(child)%last = name
    end if
    if (node(child)%kind /= e_arguments) call reject(node(n)%token, 'not supported')
    s = 0
    if (node(node(child)%child)%kind == e_name) s = find(token(node(node(child)%child)%token)%value)
    if (s > 0) then
      if (symbol(s)%kind == s_operator) then         ! assignment(=), given to a template
        node(n)%kind = r_assignment_stmt
        node(n)%child = node(node(child)%child)%next
        call find_assignment_in(n, (symbol(s)%target))
        return
      end if
    end if
    call find_call(child, .true.)
    if (node(child)%type /= 0) call reject(node(n)%token, 'no subroutine')
  end subroutine find_call_statement

  ! ------ Loops

  recursive subroutine find_do_construct(n)
    integer, intent(in) :: n
    integer :: control, header
    control = child_of_kind(node(n)%child, r_loop_control)
    header = 0
    loops = loops + 1
    if (control > 0) header = child_of_kind(control, r_concurrent_header)
    if (header == 0) then
      call find_counted(n)
      loops = loops - 1
      return
    end if
    call find_header(header)
    call check_header_locals(header, control)
    call find_localities(control)
    concurrent_loops = concurrent_loops + 1
    call find_statement_list((node(node(n)%child)%next))
    concurrent_loops = concurrent_loops - 1
    if (says_none(control)) call check_listed((node(node(n)%child)%next), current_scope)
    call leave_scope()
    loops = loops - 1
  end subroutine find_do_construct

  function says_none(control) result(answer)         ! default (none)
    integer, intent(in) :: control
    logical :: answer
    integer :: t
    answer = .false.
    t = node(control)%token
    do while (token(t)%kind /= k_end .and. .not. answer)
      if (token(t)%value == w_default) answer = token(t + 2)%value == w_none
      t = t + 1
    end do
  end function says_none

  !> The variables from outside of a loop with default (none) that no list has. Those with a list have a symbol in the loop
  recursive subroutine check_listed(first, place)
    integer, intent(in) :: first, place
    integer :: n, k
    n = first
    do while (n > 0)
      if (node(n)%kind == e_name .and. node(n)%symbol > 0) then
        k = node(n)%symbol
        if (symbol(k)%kind == s_variable .and. .not. symbol(k)%is_procedure) then
          if (.not. is_within(symbol(k)%scope, place)) call complain(node(n)%token, 'needs local or shared in the loop')
        end if
      end if
      call check_listed((node(n)%child), place)
      n = node(n)%next
    end do
  end subroutine check_listed

  recursive subroutine find_counted(n)               ! the variable of the loop cannot be changed in it
    integer, intent(in) :: n
    integer :: s, control
    call find_statements((node(n)%child))
    s = 0
    control = child_of_kind(node(n)%child, r_loop_control)
    if (control > 0) then
      if (node(node(control)%child)%next > 0) s = node(node(control)%child)%symbol
    end if
    if (s > 0) symbol(s)%is_fixed = .true.
    if (s > 0) symbol(s)%is_counted = .true.
    if (s > 0) call open_counter(s)
    call find_statement_list((node(node(n)%child)%next))
    if (s > 0) symbol(s)%is_fixed = .false.
    if (s > 0) symbol(s)%is_counted = .false.
    if (s > 0) call close_counter()
  end subroutine find_counted

  recursive subroutine find_statement_list(first)
    integer, intent(in) :: first
    integer :: n
    n = first
    do while (n > 0)
      call find_statements(n)
      n = node(n)%next
    end do
  end subroutine find_statement_list

  recursive subroutine find_forall(header, first)
    integer, intent(in) :: header, first
    call check_triplets(header)
    call find_header(header)
    call find_statement_list(first)
    call leave_scope()
  end subroutine find_forall

  subroutine check_triplets(header)                  ! no limit can have an index of the same statement
    integer, intent(in) :: header
    integer :: child, other, t, name
    child = node(header)%child
    do while (child > 0)
      if (node(child)%kind == r_concurrent_control) then
        name = token(node(child)%token)%value
        other = node(header)%child
        do while (other > 0)
          if (node(other)%kind == r_concurrent_control) then
            do t = node(other)%token + 1, node(other)%behind - 1
              if (token(t)%kind == k_name .and. token(t)%value == name) call complain(t, 'the limits cannot have an index')
            end do
          end if
          other = node(other)%next
        end do
      end if
      child = node(child)%next
    end do
  end subroutine check_triplets

  subroutine find_header(n)                          ! (integer :: i = 1:3, j = 1:2, mask). Leaves a scope open
    integer, intent(in) :: n
    integer :: child, limit_node, type
    integer(int64) :: value
    logical :: is_known
    type = 0
    child = node(n)%child
    do while (child > 0)                             ! the limits do not know the indices
      if (node(child)%kind == r_concurrent_control) then
        limit_node = node(node(child)%child)%next
        do while (limit_node > 0)
          call find_types((node(limit_node)%child))
          call need_scalar(node(limit_node)%child, b_integer)
          if (node(limit_node)%next == 0 .and. node(node(node(child)%child)%next)%next /= limit_node) then
            call find_value((node(limit_node)%child), value, is_known)
            if (is_known .and. value == 0) call complain(node(limit_node)%token, 'the step is zero')
          end if
          limit_node = node(limit_node)%next
        end do
      else if (node(child)%kind == r_integer_type_spec) then
        call find_type(child, type)
      end if
      child = node(child)%next
    end do
    call open_block()
    child = node(n)%child
    do while (child > 0)
      if (node(child)%kind == r_concurrent_control) then
        call set_index(node(child)%child, type)
      else if (node(child)%kind >= e_name) then
        concurrent_loops = concurrent_loops + 1      ! its procedures have to be pure
        call find_condition(child)
        concurrent_loops = concurrent_loops - 1
      end if
      child = node(child)%next
    end do
  end subroutine find_header

  subroutine check_header_locals(header, control)    ! do concurrent (i = 1:j) local (j)
    integer, intent(in) :: header, control
    integer :: locality, child
    if (child_of_kind(control, r_concurrent_locality) == 0) return
    locality = node(child_of_kind(control, r_concurrent_locality))%child
    do while (locality > 0)
      child = 0
      if (token(node(locality)%token)%value == w_local) child = node(locality)%child
      do while (child > 0)
        if (node(child)%kind == 0) call refuse_name(node(header)%child, token(node(child)%token)%value)
        child = node(child)%next
      end do
      locality = node(locality)%next
    end do
  end subroutine check_header_locals

  recursive subroutine refuse_name(first, name)
    integer, intent(in) :: first, name
    integer :: n
    n = first
    do while (n > 0)
      if (node(n)%kind == e_name) then
        if (token(node(n)%token)%value == name) call complain(node(n)%token, 'the variable is local in the loop')
      end if
      call refuse_name((node(n)%child), name)
      n = node(n)%next
    end do
  end subroutine refuse_name

  recursive subroutine find_localities(control)      ! local (a) reduce (+: b)
    integer, intent(in) :: control
    integer :: locality, child, s, outside, place, word
    if (child_of_kind(control, r_concurrent_locality) == 0) return
    locality = node(child_of_kind(control, r_concurrent_locality))%child
    do while (locality > 0)
      child = node(locality)%child
      do while (child > 0)
        if (node(child)%kind == 0) then
          outside = find(token(node(child)%token)%value)
          if (outside == 0) call find_named(child)
          outside = find(token(node(child)%token)%value)
          if (symbol(outside)%kind /= s_variable .and. symbol(outside)%kind /= s_unknown) call reject(node(child)%token, &
            'no variable')
          if (token(node(locality)%token)%value == w_local .and. (symbol(outside)%is_allocatable .or. &
              symbol(outside)%is_optional .or. symbol(outside)%intent == intent_in)) &
            call reject(node(child)%token, 'cannot be local')
          word = token(node(locality)%token)%value
          if (word == w_local) call add_local(locality, (node(child)%token), outside, f_private)
          if (word == w_local_init) call add_local(locality, (node(child)%token), outside, f_first)
          if (word == w_reduce) call add_local(locality, (node(child)%token), outside, f_reduction)
          if (word /= w_local .and. word /= w_local_init .and. word /= w_reduce) then
            call enter(token(node(child)%token)%value, s_variable, node(child)%token, s)
            node(child)%symbol = s
            place = symbol(s)%scope
            symbol(s) = symbol(outside)              ! for the check that a name is given once
            symbol(s)%scope = place
          end if
        end if
        child = node(child)%next
      end do
      call find_private_statements(locality)
      locality = node(locality)%next
    end do
  end subroutine find_localities

  subroutine find_loop(n)                            ! while (a), i = first, last, step
    integer, intent(in) :: n
    integer :: child, type, count
    child = node(n)%child
    if (node(n)%kind /= r_loop_control .or. child == 0) call reject(node(n)%token, 'not supported')
    if (node(child)%next == 0) then
      call find_condition(child)
      return
    end if
    call find_types(child)
    if (node(child)%kind /= e_name) call reject(node(child)%token, 'no variable')
    if (.not. is_variable(child)) call reject(node(child)%token, 'cannot be changed')
    call note_change(node(child)%symbol)
    if (.not. is_extended .or. types(node(child)%type)%base /= b_real) call need_type(child, b_integer)
    type = node(child)%type
    count = 0
    child = node(child)%next
    do while (child > 0)
      call find_types(child)
      call check_range_of(child, type)
      if (.not. is_extended .or. types(node(child)%type)%base /= b_real) call need_type(child, b_integer)
      count = count + 1
      if (count == 3 .and. types(type)%base == b_integer) call check_step(child)
      child = node(child)%next
    end do
  end subroutine find_loop

  subroutine check_step(n)                           ! do i = 1, 3, 0.5: the step becomes 0
    integer, intent(in) :: n
    type(exact_number) :: x, y
    integer(int64) :: value
    logical :: is_known
    if (is_unknown(n)) return
    if (types(node(n)%type)%base == b_integer) then
      call find_value(n, value, is_known)
      if (is_known .and. value == 0) call object_to(node(n)%token, 'the step is 0')
    else if (types(node(n)%type)%base == b_real .and. is_constant_expression(n)) then
      call find_number(n, x, y, is_known)
      if (is_known) call cut_fraction(x)
      if (is_known .and. x%class == c_zero) call object_to(node(n)%token, 'the step is 0')
    end if
  end subroutine check_step

  ! ------ Selections

  subroutine find_selection(n)                       ! select case and all its case statements
    integer, intent(in) :: n
    integer :: value, choice, range, bound, defaults
    value = node(n)%child
    if (node(value)%kind == 0) value = node(value)%next
    call find_types(value)
    if (node(value)%rank > 0) call reject(node(value)%token, 'needs one value')
    if (types(node(value)%type)%base /= b_integer .and. types(node(value)%type)%base /= b_character .and. &
        types(node(value)%type)%base /= b_logical .and. .not. is_unknown(value)) then
      if (.not. is_enumeration(node(value)%type)) call reject(node(value)%token, 'type not possible here')
    end if
    defaults = 0
    choice = node(n)%next
    do while (choice > 0)
      if (node(choice)%kind == r_case_stmt) then
        range = node(node(choice)%child)%child
        if (range == 0) defaults = defaults + 1
        if (defaults > 1) call reject(node(choice)%token, 'a second default')
        do while (range > 0)
          bound = node(range)%child
          if (node(range)%kind == r_case_value) then
            call find_case_value(bound, (node(value)%type))
            bound = 0
          end if
          do while (bound > 0)                       ! of a range
            call find_case_value((node(bound)%child), (node(value)%type))
            bound = node(bound)%next
          end do
          range = node(range)%next
        end do
      end if
      choice = node(choice)%next
    end do
  end subroutine find_selection

  function is_enumeration(type) result(answer)
    integer, intent(in) :: type
    logical :: answer
    answer = .false.
    if (types(type)%base == b_derived) answer = symbol(types(type)%symbol)%is_fixed
  end function is_enumeration

  subroutine find_case_value(n, type)
    integer, intent(in) :: n, type
    integer(int64) :: value
    logical :: is_known
    call find_types(n)
    if (is_unknown(n) .or. types(type)%base == b_unknown) return
    if (types(node(n)%type)%base /= types(type)%base) call reject(node(n)%token, 'other type than the value behind select case')
    if (types(type)%base == b_character .and. types(node(n)%type)%kind /= types(type)%kind) &
      call reject(node(n)%token, 'other kind than the text behind select case')
    call find_value(n, value, is_known)
    if (is_known) return
    if (.not. is_constant_expression(n)) call reject(node(n)%token, 'has to be constant')
  end subroutine find_case_value

  ! A name for an expression, in the current scope. s: its symbol
  function names_allocatable(n) result(answer)       ! associate (a => b) with an allocatable b, as gfortran takes it
    integer, intent(in) :: n
    logical :: answer
    answer = .false.
    if (node(n)%kind /= e_name .or. .not. is_extended) return
    answer = symbol(node(n)%symbol)%is_associated .and. symbol(node(n)%symbol)%is_located .or. &
             token(node(n)%token)%value == w_outside
  end function names_allocatable

  subroutine enter_associate(name, selector, s)      ! name: token
    integer, intent(in) :: name, selector
    integer, intent(out) :: s
    call enter(token(name)%value, s_variable, name, s)
    symbol(s)%type = node(selector)%type
    symbol(s)%rank = node(selector)%rank
    symbol(s)%shape = a_deferred
    symbol(s)%elements = -1
    if (symbol(s)%rank > 0) call count_elements(selector, symbol(s)%elements)
    symbol(s)%is_fixed = .not. is_variable(selector)
    if (node(selector)%kind == e_part) then
      if (has_list_of_indices(selector)) symbol(s)%is_fixed = .true.
    end if
    if (node(selector)%kind == e_call .and. year_at(name) < 2018) symbol(s)%is_fixed = .true.
    symbol(s)%is_associated = .true.
    symbol(s)%is_target = is_target(selector)
    symbol(s)%is_located = has_attribute(selector, .false.)      ! an assignment can change its type
  end subroutine enter_associate

  recursive subroutine find_associate(n)
    integer, intent(in) :: n
    integer :: association, selector, s
    association = node(node(n)%child)%child
    do while (association > 0)                       ! the expressions do not know the names
      if (node(association)%kind == r_association) then
        selector = node(child_of_kind(association, r_selector))%child
        call find_types(selector)
        call find_bounds((node(node(association)%child)%next))
        if (is_on_other_image(selector)) call reject(node(selector)%token, 'on another image')
      end if
      association = node(association)%next
    end do
    call open_block()
    association = node(node(n)%child)%child
    do while (association > 0)
      if (node(association)%kind == r_association) then
        selector = node(child_of_kind(association, r_selector))%child
        call enter_associate(node(node(association)%child)%token, selector, s)
        call set_remapped(s, (node(node(association)%child)%next))
        node(association)%symbol = s
      end if
      association = node(association)%next
    end do
    call find_statement_list((node(node(n)%child)%next))
    call leave_scope()
  end subroutine find_associate

  recursive subroutine find_bounds(first)            ! associate (a(0:n) => b)
    integer, intent(in) :: first
    integer :: pair, bound
    pair = first
    do while (pair > 0)
      if (node(pair)%kind == r_bounds_remapping) then
        bound = node(pair)%child
        do while (bound > 0)
          call find_types(bound)
          call need_scalar(bound, b_integer)
          bound = node(bound)%next
        end do
      end if
      pair = node(pair)%next
    end do
  end subroutine find_bounds

  subroutine set_remapped(s, first)                  ! as many dimensions as there are pairs of bounds
    integer, intent(in) :: s, first
    integer :: pair, rank
    pair = first
    rank = 0
    do while (pair > 0)
      if (node(pair)%kind == r_bounds_remapping) rank = rank + 1
      pair = node(pair)%next
    end do
    if (rank == 0) return
    if (symbol(s)%rank == 0) call reject(symbol(s)%token, 'the selector is no array')
    if (symbol(s)%is_fixed) call reject(symbol(s)%token, 'the selector is no variable')
    symbol(s)%rank = rank
    symbol(s)%elements = -1
  end subroutine set_remapped

  recursive subroutine find_change_team(n)           ! change team (t, a[*] => b)
    integer, intent(in) :: n
    integer :: association, selector, coarray, s
    call find_statements(node(n)%child)
    association = node(node(n)%child)%child
    do while (association > 0)                       ! the coarrays do not know the names
      if (node(association)%kind == r_coarray_association) then
        selector = node(node(node(association)%child)%next)%child
        call find_types(selector)
        coarray = selector
        if (is_extended .and. node(selector)%kind == e_element) coarray = node(selector)%child               ! as gfortran
        if (node(coarray)%kind /= e_name) then
          call reject(node(selector)%token, 'has to be the name of a coarray')
        else if (symbol(node(coarray)%symbol)%corank == 0) then
          call reject(node(selector)%token, 'no coarray')
        end if
        call check_team_names(association, (node(coarray)%token))
      end if
      association = node(association)%next
    end do
    call open_block()
    association = node(node(n)%child)%child
    do while (association > 0)
      if (node(association)%kind == r_coarray_association) then
        selector = node(node(node(association)%child)%next)%child
        call enter_associate(node(node(association)%child)%token, selector, s)
        call find_coshape(s, node(association)%child)
        node(association)%symbol = s
      end if
      association = node(association)%next
    end do
    call find_statement_list((node(node(n)%child)%next))
    call leave_scope()
  end subroutine find_change_team

  subroutine check_team_names(association, selector) ! the names in front of it are other ones
    integer, intent(in) :: association, selector     ! selector: the token
    integer :: other, name, token_there
    name = token(node(node(association)%child)%token)%value
    if (name == token(selector)%value) call reject(selector, 'the coarray needs another name')
    other = association
    do while (node(other)%next > 0)
      other = node(other)%next
      if (node(other)%kind /= r_coarray_association) cycle
      token_there = node(node(other)%child)%token
      if (token(token_there)%value == name .or. token(token_there)%value == token(selector)%value) &
        call reject(token_there, 'the name is given already')
      token_there = node(node(child_of_kind(other, r_selector))%child)%token
      if (token(token_there)%value == name .or. token(token_there)%value == token(selector)%value) &
        call reject(token_there, 'the coarray is given already')
    end do
  end subroutine check_team_names

  recursive subroutine find_block(n)
    integer, intent(in) :: n
    integer :: specification, last
    call open_block()
    node(n)%symbol = current_scope
    specification = child_of_kind(n, r_block_specification_part)
    if (specification == 0) then                     ! its name in Fortran 2008
      specification = child_of_kind(n, r_specification_part)
      if (specification > 0) node(specification)%kind = r_block_specification_part
    end if
    if (specification > 0) then
      last = last_action
      last_action = 0                                ! these are no actions
      call declare_all(specification)
      call complete_names()
      call find_pending()
      call find_late(specification)
      call check_symbols()
      last_action = last
    end if
    call find_statements(child_of_kind(n, r_execution_part)) ! made from what looks like a statement function
    call find_statements(child_of_kind(n, r_block))
    call leave_scope()
  end subroutine find_block

  recursive subroutine find_select_type(n)           ! and select rank
    integer, intent(in) :: n
    integer :: stmt, selector, name, guard, s
    stmt = node(n)%child
    selector = child_of_kind(stmt, r_selector)
    selector = node(selector)%child
    call find_types(selector)
    if (is_on_other_image(selector)) call reject(node(selector)%token, 'on another image')
    name = 0
    guard = node(stmt)%child
    do while (guard > 0)                             ! the name in front of =>, not that of the construct
      if (node(guard)%kind == 0 .and. node(guard)%token /= node(stmt)%token) name = node(guard)%token
      guard = node(guard)%next
    end do
    if (name == 0) then
      if (node(selector)%kind /= e_name) call reject(node(selector)%token, 'needs a name')
      name = node(selector)%token
    end if
    if (node(n)%kind == r_select_type_construct .and. .not. types(node(selector)%type)%is_class .and. .not. is_unknown(selector)) &
      call reject(node(selector)%token, 'needs class')
    if (node(n)%kind == r_select_rank_construct) call check_star_rank(selector, (node(stmt)%next))
    if (node(n)%kind == r_select_rank_construct .and. node(selector)%rank /= any_rank .and. .not. is_unknown(selector)) &
      call reject(node(selector)%token, 'the rank is known')
    guard = node(stmt)%next
    do while (guard > 0)
      if (node(guard)%kind == r_type_guard_stmt .or. node(guard)%kind == r_select_rank_case_stmt) then
        call open_block()
        call enter_associate(name, selector, s)
        node(guard)%symbol = s
        if (is_extended .and. node(guard)%kind == r_type_guard_stmt) symbol(s)%is_target = .true.          ! as gfortran
        symbol(s)%is_allocatable = has_attribute(selector, .false.) .and. node(guard)%kind == r_select_rank_case_stmt
        symbol(s)%is_pointer = has_attribute(selector, .true.) .and. node(guard)%kind == r_select_rank_case_stmt
        if (node(guard)%kind == r_type_guard_stmt) then
          call set_guarded_type(guard, (node(selector)%type), s)
          call check_guards((node(stmt)%next), guard)
        end if
        if (node(guard)%kind == r_select_rank_case_stmt) call set_guarded_rank(guard, s)
        guard = node(guard)%next
        if (guard > 0) then
          if (node(guard)%kind == r_block) then
            call find_statements(guard)
            guard = node(guard)%next
          end if
        end if
        call leave_scope()
      else
        guard = node(guard)%next
      end if
    end do
  end subroutine find_select_type

  subroutine check_star_rank(selector, first)        ! rank (*): the selector has no size
    integer, intent(in) :: selector, first
    integer :: guard
    if (.not. has_attribute(selector, .true.) .and. .not. has_attribute(selector, .false.)) return
    guard = first
    do while (guard > 0)
      if (node(guard)%kind == r_select_rank_case_stmt) then
        if (token(node(guard)%token + 2)%value == symbol_code('*', ' ')) &
          call reject(node(guard)%token, 'a pointer or allocatable variable has a size')
      end if
      guard = node(guard)%next
    end do
  end subroutine check_star_rank

  subroutine set_guarded_type(n, declared, s)        ! type is (t), class is (t), class default

    integer, intent(in) :: n, declared, s
    integer :: child, type
    child = node(n)%child
    if (child == 0) return
    if (node(child)%kind == 0 .and. token(node(n)%token + 1)%value == w_default) return
    call find_type(child, type)
    if (types(declared)%base == b_derived) then
      if (types(type)%base /= b_derived .and. types(type)%base /= b_unknown) call reject(node(child)%token, &
        'no extension of the type')
      if (.not. types_fit(type, declared)) call reject(node(child)%token, 'no extension of the type')
    end if
    if (token(node(n)%token)%value == w_class .and. types(type)%base == b_derived) call make_class(type)
    symbol(s)%type = type
  end subroutine set_guarded_type

  function is_default(guard) result(answer)          ! class default, perhaps with the name of the construct
    integer, intent(in) :: guard
    logical :: answer
    answer = .false.
    if (node(guard)%child == 0) return
    if (node(node(guard)%child)%kind == 0) answer = token(node(guard)%token + 1)%value == w_default
  end function is_default

  subroutine check_guards(first, guard)              ! the same type is there twice
    integer, intent(in) :: first, guard
    integer :: other, a, b
    a = symbol(node(guard)%symbol)%type
    if (a == 0 .or. node(guard)%child == 0 .or. is_default(guard)) return
    other = first
    do while (other /= guard .and. other > 0)
      if (node(other)%kind == r_type_guard_stmt .and. node(other)%symbol > 0 .and. node(other)%child > 0 .and. &
          .not. is_default(other)) then
        b = symbol(node(other)%symbol)%type
        if (types(a)%base == b_derived .and. types(b)%base == b_derived .and. types(a)%symbol == types(b)%symbol .and. &
            (types(a)%is_class .eqv. types(b)%is_class)) &
          call reject(node(guard)%token, 'this type is there twice')
      end if
      other = node(other)%next
    end do
  end subroutine check_guards

  subroutine set_guarded_rank(n, s)                  ! rank (1), rank (*), rank default
    integer, intent(in) :: n, s
    integer :: child
    integer(int64) :: value
    logical :: is_known
    child = node(n)%child
    if (child > 0) then
      if (node(child)%kind >= e_name) then
        call find_types(child)
        call need_scalar(child, b_integer)
        call find_value(child, value, is_known)
        if (.not. is_known) call reject(node(child)%token, 'has to be constant')
        symbol(s)%rank = int(value)
        return
      end if
    end if
    if (token(node(n)%token + 1)%value /= symbol_code('(', ' ')) return
    symbol(s)%rank = 1
    symbol(s)%shape = a_assumed_size
  end subroutine set_guarded_rank

  ! ------ Memory

  subroutine find_allocate(n)
    integer, intent(in) :: n
    integer :: child, type, source
    logical :: has_shape                             ! from source= or mold=
    logical :: is_mold
    is_mold = .false.
    has_shape = child_of_kind(n, r_alloc_opt) > 0
    source = 0
    type = 0
    child = node(n)%child
    do while (child > 0)
      if (node(child)%kind == r_allocation) then
        call find_allocation(child, has_shape)
      else
        if (node(child)%kind == r_alloc_opt) then
          call find_parts(child)
          if (token(node(child)%token)%value == w_source) source = node(child)%child
          if (token(node(child)%token)%value == w_mold) then
            source = node(child)%child
            is_mold = .true.
          end if
          if (token(node(child)%token)%value == w_errmsg .and. types(node(node(child)%child)%type)%kind > 1) &
            call reject(node(child)%token, 'needs a text of the usual kind')
        else if (child == node(n)%child) then
          call find_type(child, type)
          node(child)%type = type
          node(child)%symbol = found_length
        end if
      end if
      child = node(child)%next
    end do
    call check_allocate(n, type)
    if (type > 0) call check_sizes_of_texts(n, type)
    call check_own_sizes(n)
    if (source == 0) return
    child = node(n)%child
    do while (child > 0)
      if (node(child)%kind == r_allocation) call check_source(node(child)%child, source, is_mold)
      child = node(child)%next
    end do
  end subroutine find_allocate

  subroutine check_source(n, source, is_mold)        ! allocate (n, source=...)
    integer, intent(in) :: n, source
    logical, intent(in) :: is_mold
    integer :: object
    logical :: has_sizes
    object = n
    if (node(object)%kind == e_images) object = node(object)%child
    has_sizes = node(object)%kind == e_arguments
    if (node(object)%kind == e_arguments) object = node(object)%child
    if (is_unknown(source) .or. is_unknown(object)) return
    if (.not. types_fit(node(source)%type, node(object)%type)) then
      call tell_types((node(source)%type), ' instead of ', (node(object)%type))
      call reject(node(source)%token, 'other type than the variable')
    end if
    if (is_mold .and. (has_sizes .or. node(object)%rank == 0)) return
    if (node(source)%rank > 0 .and. node(source)%rank /= node(object)%rank) &
      call reject(node(source)%token, 'the arrays do not fit together')
    if (types(node(object)%type)%base == b_character) call check_lengths(object, source)
  end subroutine check_source

  !> allocate (character(len=5) :: t), where t has another length already (F2023 9.7.1.1)
  subroutine check_sizes_of_texts(n, type)
    integer, intent(in) :: n, type
    integer :: child, object, own, wanted
    if (types(type)%base /= b_character) return
    wanted = types(type)%length
    child = node(n)%child
    do while (child > 0)
      if (node(child)%kind == r_allocation) then
        object = node(child)%child
        if (node(object)%kind == e_images) object = node(object)%child
        if (node(object)%kind == e_arguments) object = node(object)%child
        if (.not. is_unknown(object) .and. types(node(object)%type)%base == b_character) then
          own = types(node(object)%type)%length
          if ((own == l_assumed .neqv. wanted == l_assumed) .or. (own >= 0 .and. wanted >= 0 .and. own /= wanted)) &
            call reject(node(object)%token, 'the length of these texts is another one')
        end if
      end if
      child = node(child)%next
    end do
  end subroutine check_sizes_of_texts

  !> allocate (a(5), b(size(a))): the order is not known (F2023 9.7.1.2)
  subroutine check_own_sizes(n)
    integer, intent(in) :: n
    integer :: child, other, object, size
    child = node(n)%child
    do while (child > 0)
      object = 0
      if (node(child)%kind == r_allocation) object = node(child)%child
      if (object > 0) then
        if (node(object)%kind == e_images) object = node(object)%child
        if (node(object)%kind == e_arguments) object = node(object)%child
        if (node(object)%kind /= e_name) object = 0
      end if
      other = 0
      if (object > 0) other = node(n)%child
      do while (other > 0)
        size = 0
        if (node(other)%kind == r_allocation) size = node(other)%child
        if (size > 0) then
          if (node(size)%kind == e_images) size = node(size)%child
          if (node(size)%kind /= e_arguments) size = 0
        end if
        if (size > 0) size = node(node(size)%child)%next
        do while (size > 0)
          if (has_name(size, node(object)%symbol)) call reject(node(size)%token, 'the statement allocates what stands in this size')
          size = node(size)%next
        end do
        other = node(other)%next
      end do
      child = node(child)%next
    end do
  end subroutine check_own_sizes

  recursive function has_name(n, s) result(answer)   ! the variable s in an expression
    integer, intent(in) :: n, s
    logical :: answer
    integer :: child
    answer = .false.
    if (node(n)%kind == e_name) answer = node(n)%symbol == s
    child = node(n)%child
    do while (child > 0 .and. .not. answer)
      answer = has_name(child, s)
      child = node(child)%next
    end do
  end function has_name

  subroutine find_allocated(n)                       ! an allocatable variable or pointer
    integer, intent(in) :: n
    call find_types(n)
    if (.not. is_changeable_pointer(n)) call reject(node(n)%token, 'not allocatable')
    if (.not. has_attribute(n, .true.) .and. .not. has_attribute(n, .false.)) call reject(node(n)%token, 'not allocatable')
  end subroutine find_allocated

  subroutine find_allocation(n, has_shape)           ! allocate (a%b(n)): the node of a%b(n) stays as it is
    integer, intent(in) :: n
    logical, intent(in) :: has_shape
    integer :: object, size, count
    object = node(n)%child
    if (node(object)%kind == e_images) then
      call find_images_of((node(object)%child))
      call check_codimensions(object)
      object = node(object)%child
    end if
    if (node(object)%kind /= e_arguments) then
      call find_allocated(object)
      if (node(object)%rank /= 0 .and. .not. has_shape) call reject(node(n)%token, 'needs a size')
      return
    end if
    size = node(node(object)%child)%next
    call find_allocated((node(object)%child))
    if (size == 0) call reject(node(n)%token, 'needs a size')
    count = 0
    do while (size > 0)
      count = count + 1
      if (node(size)%kind == e_section) then
        call find_size((node(size)%child))
        call find_size((node(node(size)%child)%next))
      else
        call find_size(size)
      end if
      size = node(size)%next
    end do
    if (.not. is_unknown(node(object)%child) .and. count /= node(node(object)%child)%rank .and. &
        node(node(object)%child)%rank >= 0) &
      call reject(node(object)%token, 'wrong number of dimensions')
  end subroutine find_allocation

  subroutine check_codimensions(n)                   ! allocate (a[2, *])
    integer, intent(in) :: n
    integer :: i, count, a, bound
    count = 0
    i = node(node(n)%child)%next
    do while (i > 0)
      count = count + 1
      if (node(i)%kind == e_alternate .and. node(i)%next > 0) call reject(node(i)%token, 'only for the last codimension')
      if (node(i)%kind == e_section) then
        bound = node(i)%child
        if (node(bound)%kind == e_empty .or. node(node(bound)%next)%kind == e_empty) call reject(node(i)%token, 'needs a size')
      end if
      i = node(i)%next
    end do
    a = node(n)%child
    if (node(a)%kind == e_arguments) a = node(a)%child
    call find_types(a)
    if (is_unknown(a) .or. node(a)%symbol == 0) return
    if (symbol(node(a)%symbol)%corank /= count) call reject(node(n)%token, 'wrong number of codimensions')
  end subroutine check_codimensions

  subroutine find_size(n)
    integer, intent(in) :: n
    if (node(n)%kind == e_empty) call reject(node(n)%token, 'needs a size')
    call find_types(n)
    call need_type(n, b_integer)
  end subroutine find_size

  subroutine find_images_of(first)                   ! [2:*]
    integer, intent(in) :: first
    integer :: n
    n = node(first)%next
    do while (n > 0)
      if (node(n)%kind == e_section) then
        call find_parts(n)
      else if (node(n)%kind /= e_alternate) then
        call find_size(n)
      end if
      n = node(n)%next
    end do
  end subroutine find_images_of

  ! ------ Declarations that need the types of all names

  subroutine find_late(specification)                ! 0: none
    integer, intent(in) :: specification
    if (specification == 0) return
    call open_data_checks()
    call find_late_part(specification)
    call check_shared_values(specification)
  end subroutine find_late

  recursive subroutine find_late_part(specification)
    integer, intent(in) :: specification
    integer :: n
    n = node(specification)%child
    do while (n > 0)
      if (node(n)%kind == r_implicit_part) call find_late_part(n)
      call find_late_statement(n)
      n = node(n)%next
    end do
  end subroutine find_late_part

  subroutine check_shared_values(specification)      ! of all equivalence statements, when all values are known
    integer, intent(in) :: specification
    integer :: n, set
    n = node(specification)%child
    do while (n > 0)
      set = 0
      if (node(n)%kind == r_equivalence_stmt) set = node(n)%child
      do while (set > 0)
        call check_first_values(set)
        set = node(set)%next
      end do
      n = node(n)%next
    end do
  end subroutine check_shared_values

  subroutine check_saved_common(t)                   ! save /b/
    integer, intent(in) :: t
    integer :: e, s
    e = scope(current_scope)%first
    do while (e > 0)
      s = entry(e)%symbol
      if (symbol(s)%common == token(t)%value) return
      e = entry(e)%next
    end do
    call complain(t, 'no common block with this name')
  end subroutine check_saved_common

  subroutine find_late_statement(n)
    integer, intent(in) :: n
    integer :: child
    child = node(n)%child
    select case (node(n)%kind)
    case (r_data_stmt)
      do while (child > 0)
        call find_data(child)
        call check_data(child, node(n)%token)
        child = node(child)%next
      end do
    case (r_save_stmt)
      do while (child > 0)
        if (token(node(child)%token)%value == symbol_code('/', ' ')) call check_saved_common(node(child)%token + 1)
        child = node(child)%next
      end do
    case (r_equivalence_stmt)
      do while (child > 0)
        call find_parts(child)
        call check_equivalence(child)
        child = node(child)%next
      end do
    case (r_namelist_stmt)
      if (is_block_data) call reject(node(n)%token, 'not possible in block data')
      do while (child > 0)
        if (node(child)%kind == r_namelist_group_object) then
          call find_named((node(child)%child))
          call check_group_object((node(n)%symbol), (node(node(child)%child)%symbol), (node(child)%token))
        else
          node(child)%symbol = find((token(node(child)%token)%value))
          node(n)%symbol = node(child)%symbol        ! nodes of attempts that did not fit have none
        end if
        child = node(child)%next
      end do
    case (r_stmt_function_stmt)
      call find_statement_function(n)
    case (r_directive_declaration_stmt)
      call find_directive_declaration(n)
    end select
  end subroutine find_late_statement

  subroutine note_dispatch(n)                        ! dispatch, or dispatch novariants for the next statement
    integer, intent(in) :: n
    integer :: w_dispatch, w_novariants
    call enter_text(spelling, 'dispatch', w_dispatch)
    call enter_text(spelling, 'novariants', w_novariants)
    if (token(node(n)%token + 1)%value /= w_dispatch) return
    dispatched = node(n)%next
    dispatched_way = 1
    if (token(node(n)%token + 2)%value == w_novariants) dispatched_way = 2
  end subroutine note_dispatch

  ! A construct of OpenMP: first the statements that give values to its own variables, then those in it
  recursive subroutine find_directive(n)
    integer, intent(in) :: n
    if (node(n)%type >= d_barrier) then
      call find_clauses(n)
      if (node(n)%type == d_other) call find_placements(n)
      if (node(n)%type == d_other) call note_dispatch(n)
      return
    end if
    call open_region(n)
    call find_private_statements(n)
    call find_statements(child_of_kind(n, r_block))
    call leave_scope()
    if (node(n)%type == d_atomic) call check_atomic(n, region_clauses(regions))
    if (node(n)%type == d_target) call check_teams(n)
    if (node(n)%type == d_workshare) call check_workshare(child_of_kind(n, r_block))
    call close_region()
  end subroutine find_directive

  recursive subroutine find_private_statements(n)    ! the first and the last values of the variables that n has for itself
    integer, intent(in) :: n
    integer :: p, part, statement, here
    p = node(n)%child
    do while (p > 0)
      if (node(p)%kind == r_directive_private) then
        part = next_private(p)
        do while (part > 0)
          call open_statement_of(part, statement, here)
          call find_statements(statement)
          if (node(statement)%kind == r_assignment_stmt .and. node(part)%last == 0) node(statement)%symbol = 0
          call leave_scope()
          call change_scope(here)
          call set_statement_of(p, part, statement)
          part = next_private(p)
        end do
      end if
      p = node(p)%next
    end do
  end subroutine find_private_statements

  subroutine find_named(n)                           ! a name that has to be a variable
    integer, intent(in) :: n
    integer :: name
    call new_node(e_name, (node(n)%token), name)
    call find_types(name)
    node(n)%symbol = node(name)%symbol
    node(n)%child = name
  end subroutine find_named

  subroutine find_data(set)                          ! a, b / 1, 2*3 /
    integer, intent(in) :: set
    integer :: n, item
    n = node(set)%child
    do while (n > 0)
      item = node(n)%child
      if (node(n)%kind == r_data_stmt_object) then
        if (node(item)%kind == e_implied_do) then
          call find_items(item, .false.)
          call check_data_items(item)
        else
          is_in_data = .true.
          call find_types(item)
          is_in_data = .false.
          if (.not. is_variable(item)) call reject(node(item)%token, 'cannot have a value here')
          if (is_on_other_image(item)) call reject(node(item)%token, 'on another image')
          call check_data_object(item)
        end if
      else
        item = node(n)%child
        do while (item > 0)
          call find_sign(item)
          item = node(item)%next
        end do
        is_in_data = .true.
        call find_parts(n)
        is_in_data = .false.
      end if
      n = node(n)%next
    end do
  end subroutine find_data

  subroutine find_sign(n)                            ! -1: a value with a sign becomes an expression
    integer, intent(in) :: n
    integer :: at, value, unary
    at = node(n)%token
    value = node(n)%child
    if (value == 0) return
    if (.not. is_symbol(at, '-', ' ') .and. .not. is_symbol(at, '+', ' ')) return
    if (node(value)%token == at) return
    call new_node(e_unary, at, unary)
    node(unary)%child = value
    node(unary)%last = node(n)%last
    node(n)%child = unary
    node(n)%last = unary
  end subroutine find_sign

  recursive subroutine check_data_items(n)           ! of an implied do: its parts of variables, in front of the name of its index
    integer, intent(in) :: n
    integer :: a
    a = node(n)%child
    do while (a > 0)
      if (node(a)%kind == e_name) return
      if (node(a)%kind == e_implied_do) then
        call check_data_items(a)
      else if (is_variable(a)) then
        call check_data_object(a)
      end if
      a = node(a)%next
    end do
  end subroutine check_data_items

  subroutine check_data_object(n)                    ! a, a(1), a%b(2)
    integer, intent(in) :: n
    integer :: a
    a = n
    do while (node(a)%kind /= e_name)
      if (node(a)%kind == e_call) return
      a = node(a)%child
      if (is_unknown(a)) return
      if (has_attribute(a, .true.)) call reject(node(a)%token, 'the target of a pointer cannot have a value here')
      if (has_attribute(a, .false.)) call reject(node(a)%token, 'an allocatable variable cannot have a value here')
    end do
    if (has_attribute(a, .false.) .and. a == n) call reject(node(a)%token, 'an allocatable variable cannot have a value here')
    a = node(a)%symbol
    if (symbol(a)%start > 0) call reject(node(n)%token, 'has a value already')
    if (symbol(a)%argument > 0) call reject(node(n)%token, 'an argument cannot have a value here')
    if (symbol(a)%length > 0 .and. symbol(a)%type > 0) then
      if (types(symbol(a)%type)%length < 0) call reject(node(n)%token, 'the length has to be constant here')
    end if
    symbol(a)%is_saved = .true.
  end subroutine check_data_object

  subroutine find_statement_function(n)
    integer, intent(in) :: n
    integer :: s, value
    s = node(n)%symbol
    value = node(n)%child
    do while (node(value)%next > 0)
      value = node(value)%next
    end do
    call resume_scope(symbol(s)%inner)
    symbol(s)%is_pure = .false.                      ! what it calls need not be pure
    is_in_statement_function = .true.
    call find_types(value)
    is_in_statement_function = .false.
    symbol(s)%is_pure = .true.
    call check_dummies_of_statement(value, symbol(s)%inner)
    call leave_scope()
    if (.not. can_convert(node(value)%type, symbol(s)%type) .or. node(value)%rank > 0) &
      call reject(node(value)%token, 'other type than the function')
  end subroutine find_statement_function

  recursive subroutine check_dummies_of_statement(n, place)      ! f(n) = n(2.0): the arguments are simple variables
    integer, intent(in) :: n, place
    integer :: a
    a = node(n)%child
    if (node(n)%kind == e_call .and. a > 0) then
      if (node(a)%kind == e_name .and. node(a)%symbol > 0) then
        if (symbol(node(a)%symbol)%scope == place .and. symbol(node(a)%symbol)%argument > 0) &
          call reject(node(a)%token, 'this argument is no function')
      end if
    end if
    do while (a > 0)
      call check_dummies_of_statement(a, place)
      a = node(a)%next
    end do
  end subroutine check_dummies_of_statement

end module statements_meaning
