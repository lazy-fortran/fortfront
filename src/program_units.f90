! Modules, programs and procedures. After find_meaning every name in the tree has its symbol, every expression its type, and node%symbol of
! a module, program or procedure is its symbol.
module program_units
  use fortran_tokens, only: spelling, token, tokens, k_name
  use names, only: enter_text
  use messages, only: find_file, is_same_file, reject, is_extended, first_action, last_action
  use tree, only: node
  use rule_numbers, only: r_module, r_main_program, r_function_subprogram, r_subroutine_subprogram, r_submodule, r_block_data, &
                          r_include_stmt, r_specification_part, r_module_subprogram_part, r_program_stmt, &
                          r_internal_subprogram_part, r_execution_part, r_separate_module_subprogram, r_prefix
  use symbols, only: forget_names, forget_procedure, last_entry
  use symbols, only: symbol, symbols_used, entry, find, find_in, enter, enter_at, open_scope, leave_scope, resume_scope, &
                     open_symbols, current_scope, global_scope, scope, s_module, s_program, sees_unknown
  use gnu_procedures, only: enter_gnu_procedures
  use intrinsics, only: enter_intrinsics
  use references, only: open_references
  use expression_types, only: open_expression_types, find_pending
  use constraints, only: check_symbols
  use labels, only: check_labels, open_labels
  use transfers, only: open_transfers
  use shared_names, only: open_shared_names, set_access, enter_procedure, enter_unknown_module, &
                          is_library_module, is_library_part
  use declarations, only: open_declarations, declare_all, declare_procedure, declare_entries, complete_names, copy_interface
  use statements_meaning, only: open_statements, find_statements, find_late, child_of_kind, check_names
  implicit none
  private
  public :: open_meaning, find_meaning

  integer :: w_main                                  ! name of a program without one

  integer :: file                                    ! place of the line that names the file of the current unit, 0: none
  integer :: file_searched                           ! up to here for such a line
  integer :: file_entries                            ! the last one in front of the file
  logical :: file_has_program

contains

  subroutine open_meaning()                          ! behind open_front_end and before the tokens are read
    call open_references()
    call open_expression_types()
    call open_shared_names()
    call open_labels()
    call open_transfers()
    call open_declarations()
    call open_statements()
    call enter_text(spelling, 'main_program', w_main)
  end subroutine open_meaning

  subroutine find_meaning(program)
    integer, intent(in) :: program
    integer :: n
    file = 0
    file_searched = 1
    file_has_program = .false.
    call open_symbols()
    first_action = 1
    last_action = 0
    call open_scope(0)
    call enter_intrinsics()
    if (is_extended) call enter_gnu_procedures()
    call open_scope(0)                               ! names of the program can be those of intrinsic procedures
    global_scope = current_scope
    call find_library_modules(program)
    file_entries = last_entry()
    n = node(program)%child
    do while (n > 0)
      call leave_file(token(node(n)%token)%place)
      select case (node(n)%kind)
      case (r_module)
        if (node(n)%symbol == 0) call find_module(n)
      case (r_main_program)
        file_has_program = .true.
        call find_main_program(n)
      case (r_function_subprogram, r_subroutine_subprogram)
        call forget_procedure(name_of_procedure(n), file_entries)
        call declare_procedure(n, .false.)
        symbol(node(n)%symbol)%is_external = .true.
        call declare_entries(n, node(n)%symbol)
        call find_body(n)
      case (r_submodule)
        call find_submodule(n)
      case (r_block_data)
        call find_block_data(n)
      case (r_include_stmt)                          ! nobody has replaced it by the file
        scope(global_scope)%has_unknown = .true.
      case default
        call reject(node(n)%token, 'not supported')
      end select
      n = node(n)%next
    end do
    call check_symbols()                             ! the procedures outside a module
  end subroutine find_meaning

  ! Several programs can be read at once, each from a file of its own. Its external procedures belong to it, so that
  ! another program can have others with the same names. Without a program they stay known, up to another file with the same name.
  subroutine leave_file(place)
    integer, intent(in) :: place                     ! of the next unit
    integer :: mark
    call find_file(file_searched, place, mark)
    file_searched = place
    if (mark == 0) return
    if (file > 0) then
      if (is_same_file(file, mark)) return
      if (file_has_program) call forget_names(file_entries)
    end if
    file = mark
    file_entries = last_entry()
    file_has_program = .false.
  end subroutine leave_file

  function name_of_procedure(n) result(name)
    integer, intent(in) :: n
    integer :: name, child
    child = node(node(n)%child)%child
    if (node(child)%kind == r_prefix) child = node(child)%next
    name = token(node(child)%token)%value
  end function name_of_procedure

  ! The runtime library stands behind the program, but the program can use modules of it
  subroutine find_library_modules(program)
    integer, intent(in) :: program
    integer :: n, name, i
    logical :: is_used
    is_used = .false.
    do i = 1, tokens
      if (is_library_module(token(i)%value) .and. token(i)%kind == k_name) is_used = .true.
    end do
    if (.not. is_used) return
    n = node(program)%child
    do while (n > 0)
      if (node(n)%kind == r_module) then
        name = token(node(node(node(n)%child)%child)%token)%value
        if (is_library_part(name)) call find_module(n)
      end if
      n = node(n)%next
    end do
  end subroutine find_library_modules

  subroutine find_module(n)
    integer, intent(in) :: n
    integer :: name
    call check_names(n, .false.)
    name = node(node(node(n)%child)%child)%token
    call enter(token(name)%value, s_module, name, node(n)%symbol)
    call open_scope(node(n)%symbol)
    call find_module_parts(n)
    call leave_scope()
  end subroutine find_module

  subroutine find_module_parts(n)
    integer, intent(in) :: n
    integer :: specification, procedures
    specification = child_of_kind(n, r_specification_part)
    procedures = child_of_kind(n, r_module_subprogram_part)
    call declare_all(specification)
    call complete_names()
    call declare_procedures(procedures)
    call find_pending()
    call check_symbols()
    call set_access(specification)
    call find_late(specification)
    call find_bodies(procedures)
  end subroutine find_module_parts

  subroutine find_submodule(n)                       ! submodule (m:n) s. It is known by its name and that of the module m
    integer, intent(in) :: n
    integer :: parent, module, e, s, name
    call check_names(n, .false.)
    parent = node(node(node(n)%child)%child)%child
    e = find_in(global_scope, token(node(parent)%token)%value)
    module = 0
    if (e > 0) module = entry(e)%symbol
    if (module > 0) then
      if (symbol(module)%kind /= s_module) module = 0
    end if
    if (module == 0) then
      call enter_unknown_module(token(node(parent)%token)%value, node(parent)%token, module)
    end if
    s = module
    if (node(parent)%next > 0) then
      call find_submodule_named(token(node(node(parent)%next)%token)%value, module, s)
      if (s == 0 .and. .not. scope(symbol(module)%inner)%has_unknown) call reject(node(node(parent)%next)%token, 'no submodule')
      if (s == 0) s = module
    end if
    call resume_all(symbol(s)%inner)
    name = node(node(node(node(n)%child)%child)%next)%token
    call enter_at(global_scope, 0, s_module, name, node(n)%symbol)
    s = node(n)%symbol
    symbol(s)%name = token(name)%value
    symbol(s)%parent = module
    call open_scope(s)
    call find_module_parts(n)
    do while (current_scope /= global_scope)
      call leave_scope()
    end do
  end subroutine find_submodule

  subroutine find_submodule_named(name, module, s)   ! 0: none
    integer, intent(in) :: name, module
    integer, intent(out) :: s
    integer :: i
    s = 0
    do i = 1, symbols_used
      if (symbol(i)%kind == s_module .and. symbol(i)%parent == module .and. symbol(i)%name == name) s = i
    end do
  end subroutine find_submodule_named

  recursive subroutine resume_all(place)             ! a scope and those around it

    integer, intent(in) :: place
    if (place == global_scope) return
    call resume_all(scope(place)%outer)
    call resume_scope(place)
  end subroutine resume_all

  subroutine find_main_program(n)
    integer, intent(in) :: n
    integer :: name, stmt, specification, procedures
    call check_names(n, .false.)
    stmt = child_of_kind(n, r_program_stmt)
    name = w_main
    if (stmt > 0) name = token(node(node(stmt)%child)%token)%value
    call enter(name, s_program, node(n)%token, node(n)%symbol)
    call open_scope(node(n)%symbol)
    specification = child_of_kind(n, r_specification_part)
    procedures = child_of_kind(n, r_internal_subprogram_part)
    call declare_all(specification)
    call complete_names()
    call declare_procedures(procedures)
    call find_pending()
    call check_symbols()
    call find_late(specification)
    first_action = node(n)%token
    last_action = 0
    call find_actions(child_of_kind(n, r_execution_part))
    call check_labels(n, procedures)
    call find_bodies(procedures)
    call leave_scope()
  end subroutine find_main_program

  subroutine find_block_data(n)
    integer, intent(in) :: n
    integer :: specification, s
    specification = child_of_kind(n, r_specification_part)
    call enter_at(global_scope, 0, s_program, node(n)%token, s)
    node(n)%symbol = s
    call open_scope(s)
    call declare_all(specification)
    call complete_names()
    call find_pending()
    call check_symbols()
    call find_late(specification)
    call leave_scope()
  end subroutine find_block_data

  subroutine declare_procedures(part)                ! behind contains, 0: none
    integer, intent(in) :: part
    integer :: n
    if (part == 0) return
    n = node(node(part)%child)%next
    do while (n > 0)
      if (node(n)%kind == r_separate_module_subprogram) then
        call declare_separate_procedure(n)
      else if (node(n)%kind == r_function_subprogram .or. node(n)%kind == r_subroutine_subprogram) then
        call declare_procedure(n, .false.)
        call declare_entries(n, node(n)%symbol)
      else
        call reject(node(n)%token, 'not supported')
      end if
      n = node(n)%next
    end do
  end subroutine declare_procedures

  subroutine declare_separate_procedure(n)           ! module procedure s, whose arguments are in an interface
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
    call declare_all(specification)
    call complete_names()
    call leave_scope()
  end subroutine declare_separate_procedure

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

  subroutine find_actions(n)
    integer, intent(in) :: n
    if (n == 0) return
    first_action = node(n)%token
    last_action = tokens
    if (node(n)%next > 0) last_action = node(node(n)%next)%token - 1
    call find_statements(n)
    last_action = 0
  end subroutine find_actions

  recursive subroutine find_body(n)
    integer, intent(in) :: n
    integer :: procedures
    if (node(n)%symbol == 0) return                  ! its interface is in an unknown module
    call check_names(n, .false.)
    procedures = child_of_kind(n, r_internal_subprogram_part)
    call resume_scope(symbol(node(n)%symbol)%inner)
    call declare_procedures(procedures)
    call find_pending()
    call check_symbols()
    call find_late(child_of_kind(n, r_specification_part))
    first_action = node(n)%token
    last_action = 0
    call find_actions(child_of_kind(n, r_execution_part))
    call check_labels(n, procedures)
    call find_bodies(procedures)
    call leave_scope()
  end subroutine find_body

end module program_units
