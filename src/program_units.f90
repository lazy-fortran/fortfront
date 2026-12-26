! Modules, programs and procedures, and the checks of their statements. After find_meaning every name in the tree has its symbol, every
! expression its type, and node%symbol of a module, program or procedure is its symbol.
module program_units
  use, intrinsic :: iso_fortran_env, only: int64
  use fortran_tokens, only: spelling, token
  use names, only: enter_text
  use messages, only: reject
  use tree, only: node, new_node, e_name, e_arguments, e_call, e_intrinsic, e_empty
  use rule_numbers, only: r_module, r_main_program, r_program_stmt, r_specification_part, r_execution_part, &
                          r_module_subprogram_part, r_internal_subprogram_part, r_function_subprogram, r_subroutine_subprogram, &
                          r_assignment_stmt, r_call_stmt, r_if_stmt, r_if_then_stmt, r_else_if_stmt, r_else_stmt, r_end_if_stmt, &
                          r_if_construct, r_do_construct, r_nonlabel_do_stmt, r_end_do_stmt, r_loop_control, r_block, &
                          r_case_construct, r_select_case_stmt, r_case_stmt, r_case_selector, r_case_value_range, r_case_value, &
                          r_end_select_stmt, r_cycle_stmt, r_exit_stmt, r_return_stmt, r_stop_stmt, r_stop_code, r_continue_stmt, &
                          r_allocate_stmt, r_allocation, r_deallocate_stmt, r_allocate_object
  use symbols, only: symbol, types, enter, open_scope, leave_scope, resume_scope, open_symbols, current_scope, scope, &
                     b_integer, b_logical, b_character, b_derived, s_module, s_program, s_function
  use intrinsics, only: enter_intrinsics
  use expression_types, only: find_types, find_call, find_object, find_value, need_type, same_types, is_variable
  use declarations, only: open_declarations, declare_all, declare_procedure, set_access
  implicit none
  private
  public :: open_meaning, find_meaning

  integer :: w_main                                  ! name of a program without one

contains

  subroutine open_meaning()                          ! behind open_syntax and before the tokens are read
    call open_declarations()
    call enter_text(spelling, 'main_program', w_main)
  end subroutine open_meaning

  subroutine find_meaning(program)
    integer, intent(in) :: program
    integer :: n
    call open_symbols()
    call open_scope(0)
    call enter_intrinsics()
    call open_scope(0)                               ! names of the program can be those of intrinsic procedures
    n = node(program)%child
    do while (n > 0)
      select case (node(n)%kind)
      case (r_module)
        call find_module(n)
      case (r_main_program)
        call find_main_program(n)
      case (r_function_subprogram, r_subroutine_subprogram)
        call declare_procedure(n)
        symbol(node(n)%symbol)%is_external = .true.
        call find_body(n)
      case default
        call reject(node(n)%token, 'not supported')
      end select
      n = node(n)%next
    end do
  end subroutine find_meaning

  function child_of_kind(n, kind) result(child)      ! 0: none
    integer, intent(in) :: n, kind
    integer :: child
    child = node(n)%child
    do while (child > 0)
      if (node(child)%kind == kind) return
      child = node(child)%next
    end do
  end function child_of_kind

  ! The name in front of a construct or in the first statement of a unit is the only one that its other statements can have
  subroutine check_names(n, is_construct)
    integer, intent(in) :: n
    logical, intent(in) :: is_construct              ! the last statement repeats the name
    integer :: name, other, child
    other = 0
    child = node(n)%child
    name = child_of_kind(child, 0)
    do while (node(child)%next > 0)
      child = node(child)%next
      other = child_of_kind(child, 0)
      if (other > 0) then
        if (name == 0) call reject(node(other)%token, 'a name without one at the beginning')
        if (token(node(other)%token)%value /= token(node(name)%token)%value) &
          call reject(node(other)%token, 'another name than at the beginning')
      end if
    end do
    if (is_construct .and. name > 0 .and. other == 0) call reject(node(child)%token, 'needs the name of the construct')
  end subroutine check_names

  subroutine find_module(n)
    integer, intent(in) :: n
    integer :: name, specification
    call check_names(n, .false.)
    name = node(node(node(n)%child)%child)%token
    call enter(token(name)%value, s_module, name, node(n)%symbol)
    call open_scope(node(n)%symbol)
    specification = child_of_kind(n, r_specification_part)
    call declare_all(specification)
    call declare_procedures(child_of_kind(n, r_module_subprogram_part))
    call set_access(specification)
    call find_bodies(child_of_kind(n, r_module_subprogram_part))
    call leave_scope()
  end subroutine find_module

  subroutine find_main_program(n)
    integer, intent(in) :: n
    integer :: name, stmt
    call check_names(n, .false.)
    stmt = child_of_kind(n, r_program_stmt)
    name = w_main
    if (stmt > 0) name = token(node(node(stmt)%child)%token)%value
    call enter(name, s_program, node(n)%token, node(n)%symbol)
    call open_scope(node(n)%symbol)
    call declare_all(child_of_kind(n, r_specification_part))
    call declare_procedures(child_of_kind(n, r_internal_subprogram_part))
    call find_statements(child_of_kind(n, r_execution_part))
    call find_bodies(child_of_kind(n, r_internal_subprogram_part))
    call leave_scope()
  end subroutine find_main_program

  subroutine declare_procedures(part)                ! behind contains, 0: none
    integer, intent(in) :: part
    integer :: n
    if (part == 0) return
    n = node(node(part)%child)%next
    do while (n > 0)
      if (node(n)%kind /= r_function_subprogram .and. node(n)%kind /= r_subroutine_subprogram) &
        call reject(node(n)%token, 'not supported')
      call declare_procedure(n)
      n = node(n)%next
    end do
  end subroutine declare_procedures

  recursive subroutine find_bodies(part)
    integer, intent(in) :: part
    integer :: n
    if (part == 0) return
    n = node(node(part)%child)%next
    do while (n > 0)
      call find_body(n)
      n = node(n)%next
    end do
  end subroutine find_bodies

  recursive subroutine find_body(n)
    integer, intent(in) :: n
    call check_names(n, .false.)
    if (child_of_kind(n, r_internal_subprogram_part) > 0) &
      call reject(node(child_of_kind(n, r_internal_subprogram_part))%token, 'procedures in a procedure not supported')
    call resume_scope(symbol(node(n)%symbol)%inner)
    call find_statements(child_of_kind(n, r_execution_part))
    call leave_scope()
  end subroutine find_body

  ! ------ Statements

  recursive subroutine find_statements(n)            ! n and everything in it
    integer, intent(in) :: n
    integer :: child
    if (n == 0) return
    child = node(n)%child
    select case (node(n)%kind)
    case (r_execution_part, r_block, r_if_construct, r_do_construct, r_case_construct)
      if (node(n)%kind /= r_execution_part .and. node(n)%kind /= r_block) call check_names(n, .true.)
      do while (child > 0)
        call find_statements(child)
        child = node(child)%next
      end do
    case (r_if_stmt)
      call find_condition(child)
      call find_statements(node(child)%next)
    case (r_if_then_stmt, r_else_if_stmt)
      if (node(child)%kind == 0) child = node(child)%next        ! the name of the construct
      call find_condition(child)
    case (r_assignment_stmt)
      call find_assignment(n)
    case (r_call_stmt)
      call find_call_statement(n)
    case (r_nonlabel_do_stmt)
      if (child > 0) then
        if (node(child)%kind == 0) child = node(child)%next
      end if
      if (child > 0) call find_loop(child)
    case (r_select_case_stmt)
      call find_selection(n)
    case (r_allocate_stmt)
      do while (child > 0)
        if (node(child)%kind /= r_allocation) call reject(node(child)%token, 'not supported')
        call find_allocation(child)
        child = node(child)%next
      end do
    case (r_deallocate_stmt)
      do while (child > 0)
        if (node(child)%kind /= r_allocate_object) call reject(node(child)%token, 'not supported')
        call find_object(node(child)%child)
        child = node(child)%next
      end do
    case (r_stop_stmt)
      if (child > 0) then
        if (node(child)%next > 0) call reject(node(child)%token, 'not supported')
        call find_types(node(child)%child)
        call need_type(node(child)%child, b_integer)
      end if
    case (r_return_stmt)
      if (child > 0) call reject(node(n)%token, 'not supported')
    case (r_case_stmt)                               ! read with select case
    case (r_else_stmt, r_end_if_stmt, r_end_do_stmt, r_end_select_stmt, r_cycle_stmt, r_exit_stmt, r_continue_stmt)
    case default
      call reject(node(n)%token, 'statement not supported')
    end select
  end subroutine find_statements

  subroutine find_condition(n)
    integer, intent(in) :: n
    call find_types(n)
    call need_type(n, b_logical)
  end subroutine find_condition

  subroutine find_assignment(n)
    integer, intent(in) :: n
    integer :: a, b
    a = node(n)%child
    b = node(a)%next
    call find_types(a)
    call find_types(b)
    if (.not. is_variable(a)) call reject(node(a)%token, 'cannot be changed')
    if (types(node(a)%type)%base /= types(node(b)%type)%base .or. types(node(a)%type)%symbol /= types(node(b)%type)%symbol) &
      call reject(node(n)%token, 'the types do not fit together')
    if (node(a)%rank > 0 .or. node(b)%rank > 0) call reject(node(n)%token, 'assignment of arrays not supported')
  end subroutine find_assignment

  subroutine find_call_statement(n)
    integer, intent(in) :: n
    integer :: child, name
    child = node(n)%child
    if (node(child)%kind == e_name) then             ! without arguments and parentheses
      call new_node(e_name, node(child)%token, name)
      node(child)%kind = e_arguments
      node(child)%child = name
      node(child)%last = name
    end if
    if (node(child)%kind /= e_arguments) call reject(node(n)%token, 'not supported')
    if (node(node(child)%child)%kind /= e_name) call reject(node(n)%token, 'not supported')
    call find_call(child)
    if (node(child)%type /= 0) call reject(node(n)%token, 'no subroutine')
  end subroutine find_call_statement

  subroutine find_loop(n)                            ! while (a), i = first, last, step
    integer, intent(in) :: n
    integer :: child
    child = node(n)%child
    if (node(n)%kind /= r_loop_control .or. child == 0) call reject(node(n)%token, 'not supported')
    if (node(child)%next == 0) then
      call find_condition(child)
      return
    end if
    call find_types(child)
    if (node(child)%kind /= e_name) call reject(node(child)%token, 'no variable')
    if (.not. is_variable(child)) call reject(node(child)%token, 'cannot be changed')
    call need_type(child, b_integer)
    child = node(child)%next
    do while (child > 0)
      call find_types(child)
      call need_type(child, b_integer)
      child = node(child)%next
    end do
  end subroutine find_loop

  subroutine find_selection(n)                       ! select case and all its case statements
    integer, intent(in) :: n
    integer :: value, choice, range, bound, defaults
    value = node(n)%child
    if (node(value)%kind == 0) value = node(value)%next
    call find_types(value)
    if (node(value)%rank > 0) call reject(node(value)%token, 'needs one value')
    if (types(node(value)%type)%base == b_derived) call reject(node(value)%token, 'type not possible here')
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
            call find_case_value(bound, node(value)%type)
            bound = 0
          end if
          do while (bound > 0)                       ! of a range
            call find_case_value(node(bound)%child, node(value)%type)
            bound = node(bound)%next
          end do
          range = node(range)%next
        end do
      end if
      choice = node(choice)%next
    end do
  end subroutine find_selection

  subroutine find_case_value(n, type)
    integer, intent(in) :: n, type
    integer(int64) :: value
    logical :: is_known
    call find_types(n)
    if (types(node(n)%type)%base /= types(type)%base) call reject(node(n)%token, 'other type than the value behind select case')
    if (types(type)%base == b_character) return
    call find_value(n, value, is_known)
    if (.not. is_known) call reject(node(n)%token, 'has to be constant')
  end subroutine find_case_value

  subroutine find_allocation(n)                      ! allocate (a%b(n)): the node of a%b(n) stays as it is
    integer, intent(in) :: n
    integer :: object, size
    object = node(n)%child
    if (node(object)%kind /= e_arguments) call reject(node(n)%token, 'needs a size')
    size = node(node(object)%child)%next
    call find_object(node(object)%child)
    if (size == 0) call reject(node(n)%token, 'needs a size')
    if (node(size)%next > 0) call reject(node(size)%token, 'only one dimension is supported')
    call find_types(size)
    call need_type(size, b_integer)
  end subroutine find_allocation

end module program_units
