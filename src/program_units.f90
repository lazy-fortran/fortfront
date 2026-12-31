! Modules, programs and procedures. After find_meaning every name in the tree has its symbol, every expression its type, and node%symbol of
! a module, program or procedure is its symbol.
module program_units
  use fortran_tokens, only: spelling, source_text, token, tokens, k_name, k_text, k_end, add_name, reads_structures
  use names, only: enter_text, enter_name
  use messages, only: find_file, is_same_file, reject, complain, is_extended, newest_standard, first_action, last_action
  use tree, only: node, nodes, new_node, child_of_kind, e_name, e_instance
  use rule_numbers, only: r_module, r_main_program, r_function_subprogram, r_subroutine_subprogram, r_submodule, r_block_data, &
                          r_include_stmt, r_specification_part, r_module_subprogram_part, r_program_stmt, &
                          r_internal_subprogram_part, r_execution_part, r_separate_module_subprogram, r_prefix, r_contains_stmt
  use constant_values, only: forget_numbers
  use variant_rules, only: forget_variants
  use requires_rules, only: compare_units
  use symbols, only: forget_names, hides_procedures, forget_procedure, last_entry, find_module_in
  use symbols, only: is_block_data
  use symbols, only: symbol, symbols_used, entry, find, find_in, enter, enter_at, open_scope, leave_scope, resume_scope, &
               change_scope, enter_alias, is_procedure_kind, &
                     open_symbols, current_scope, global_scope, scope, s_module, s_program, sees_unknown
  use gnu_procedures, only: enter_gnu_procedures
  use intrinsics, only: enter_intrinsics, enter_dec_names
  use references, only: open_references
  use expression_types, only: open_expression_types, find_pending
  use constraints, only: check_symbols, check_following_calls
  use generic_names, only: open_generic_names, check_generic_calls
  use outer_calls, only: open_outer_calls, check_outer_calls
  use labels, only: check_labels, open_labels
  use transfers, only: open_transfers
  use transfer_checks, only: open_transfer_checks
  use value_checks, only: open_value_checks
  use array_sizes, only: open_array_sizes
  use argument_rules, only: enter_argument_rules
  use storage_checks, only: open_storage_checks
  use shared_names, only: open_shared_names, set_access, enter_procedure, enter_unknown_module, &
                          is_library_module, is_library_part, is_runtime_module, is_omp_include
  use declarations, only: open_declarations, declare_all, declare_procedure, declare_entries, complete_names, &
                          declare_contained, move_declarations, make_instance_of
  use statements_meaning, only: open_statements, find_statements, find_late, check_names
  use directive_meaning, only: open_directive_meaning
  use templates, only: open_templates, enter_templates, instance, instances, is_templated
  use global_names, only: check_global_names
  use type_checks, only: check_exposed_types, open_type_checks
  use finished_tree, only: check_tree
  implicit none
  private
  public :: open_meaning, find_meaning

  integer :: instances_found                         ! up to here, with their statements
  integer :: link_of(5000)                           ! scope of the procedure whose variables an instance needs, 0: none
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
    call open_value_checks()
    call open_array_sizes()
    call open_storage_checks()
    call open_labels()
    call open_transfers()
    call open_transfer_checks()
    call open_templates()
    call open_declarations()
    call open_statements()
    call open_directive_meaning()
    call enter_text(spelling, 'main_program', w_main)
  end subroutine open_meaning

  subroutine find_meaning(program)
    integer, intent(in) :: program
    integer :: n
    file = 0
    instances_found = 0
    file_searched = 1
    file_has_program = .false.
    call open_symbols()
    call forget_variants()
    call open_outer_calls()
    call open_generic_names()
    call forget_numbers()
    call open_type_checks()
    first_action = 1
    last_action = 0
    call open_scope(0)
    call enter_intrinsics()
    if (is_extended .or. newest_standard > 9999) call enter_gnu_procedures()
    call enter_argument_rules()
    if (reads_structures) call enter_dec_names()
    call open_scope(0)                               ! names of the program can be those of intrinsic procedures
    global_scope = current_scope
    call find_library_modules(program)
    file_entries = last_entry()
    n = node(program)%child
    do while (n > 0)
      call leave_file(token(node(n)%token)%place)
      select case (node(n)%kind)
      case (r_module)
        hides_procedures = is_runtime_module(token(node(node(node(n)%child)%child)%token)%value)
        if (node(n)%symbol == 0) call find_module(n)
        hides_procedures = .false.
      case (r_main_program)
        file_has_program = .true.
        call find_main_program(n)
      case (r_function_subprogram, r_subroutine_subprogram)
        call forget_procedure(name_of_procedure(n), file_entries)
        if (has_other_label(n)) call forget_procedure(name_of_procedure(n), last_entry())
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
      call find_instances(program)
      n = node(n)%next
    end do
    call check_symbols()                             ! the procedures outside a module
    call check_following_calls()
    call check_generic_calls()
    call check_outer_calls()
    call check_global_names(program)
    call compare_units()
    call check_tree()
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

  !> The procedure n and one in front of it have the same name and different binding labels. Then only the labels are global (F2023, 19.2)
  function has_other_label(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    integer :: e, s, here, there, i
    answer = .false.
    e = find_in(current_scope, name_of_procedure(n))
    if (e == 0 .or. newest_standard < 2008) return
    s = entry(e)%symbol
    if (.not. symbol(s)%is_external .or. .not. symbol(s)%is_bound) return
    here = label_behind(node(n)%token)
    there = label_behind(symbol(s)%token)
    if (here == 0 .or. there == 0) return
    if (token(here)%length /= token(there)%length) answer = .true.
    if (answer) return
    do i = 0, token(here)%length - 1
      if (source_text%c(token(here)%place + i) /= source_text%c(token(there)%place + i)) answer = .true.
    end do
  end function has_other_label

  function label_behind(first) result(t)             ! the text in the statement of this token, 0: none
    integer, intent(in) :: first
    integer :: t
    t = first
    do while (token(t)%kind /= k_end)
      if (token(t)%kind == k_text) return
      t = t + 1
    end do
    t = 0
  end function label_behind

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
    do i = 1, nodes
      if (node(i)%kind /= r_include_stmt) cycle
      if (is_omp_include(i)) is_used = .true.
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
    call enter_templates(procedures)
    call declare_all(specification)
    call complete_names()
    call declare_contained(procedures)
    call find_pending()
    call check_symbols()
    call set_access(specification)
    call check_exposed_types()
    call find_late(specification)
    call find_bodies(procedures)
  end subroutine find_module_parts

  subroutine find_submodule(n)                       ! submodule (m:n) s. It is known by its name and that of the module m
    integer, intent(in) :: n
    integer :: parent, module, e, s, name, same
    call check_names(n, .false.)
    parent = node(node(node(n)%child)%child)%child
    e = find_module_in(global_scope, token(node(parent)%token)%value)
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
    call find_submodule_named(token(name)%value, module, same)
    if (same > 0) call complain(name, 'the module has a submodule with this name')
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
    call move_declarations(n)
    specification = child_of_kind(n, r_specification_part)
    procedures = child_of_kind(n, r_internal_subprogram_part)
    call enter_templates(procedures)
    call declare_all(specification)
    call complete_names()
    call declare_contained(procedures)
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
    is_block_data = .true.
    call declare_all(specification)
    call complete_names()
    call find_pending()
    call check_symbols()
    call find_late(specification)
    is_block_data = .false.
    call leave_scope()
  end subroutine find_block_data

  recursive subroutine find_bodies(part)
    integer, intent(in) :: part
    integer :: n, nested
    if (part == 0) return
    n = node(node(part)%child)%next
    do while (n > 0)
      if (node(part)%kind == r_internal_subprogram_part) then
        nested = child_of_kind(n, r_internal_subprogram_part)
        if (nested > 0) call complain(node(nested)%token, 'internal procedure in an internal procedure')
      end if
      if (.not. is_templated(node(n)%kind)) call find_body(n)
      n = node(n)%next
    end do
  end subroutine find_bodies

  subroutine find_actions(n)
    integer, intent(in) :: n
    if (n == 0) return
    call find_inline(n)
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
    call declare_contained(procedures)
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

  ! ------ Instances of templates

  ! name{...} in statements: an instance, whose procedure gets a name of its own in the current scope
  recursive subroutine find_inline(n)
    integer, intent(in) :: n
    character(len=1) :: digit(12)
    integer :: child, name, place, number, k
    child = node(n)%child
    do while (child > 0)
      call find_inline(child)
      child = node(child)%next
    end do
    if (node(n)%kind /= e_instance) return
    call make_instance_of(node(n)%token, place, name)
    number = place
    do k = size(digit), 2, -1
      digit(k) = achar(ichar('0') + mod(number, 10))
      number = number/10
    end do
    digit(1) = '{'
    number = name
    call enter_name(spelling, digit, name)
    k = find_in(place, number)
    if (find_in(current_scope, name) == 0) call enter_alias(name, (entry(k)%symbol), node(n)%token)
    call add_name(name, (node(n)%token), node(n)%token)
    node(n)%kind = e_name
  end subroutine find_inline

  ! The statements in all instances that came with a unit. They can bring more. Then their procedures stand where the template stands
  subroutine find_instances(program)
    integer, intent(in) :: program
    integer :: place, tree, specification, first, i
    place = current_scope
    first = instances_found + 1
    do while (instances_found < instances)
      instances_found = instances_found + 1
      tree = instance(instances_found)%tree
      call change_scope(instance(instances_found)%scope)
      call find_pending()
      call check_symbols()
      if (is_templated_procedure(tree)) then
        call find_body(tree)
      else
        specification = child_of_kind(tree, r_specification_part)
        call find_late(specification)
        call find_bodies(child_of_kind(tree, r_module_subprogram_part))
      end if
      link_of(instances_found) = 0
      call find_link(instances_found)
      if (link_of(instances_found) == 0) call add_to_host(instances_found, program)
    end do
    call change_scope(place)
    do i = first, instances_found
      if (link_of(i) == 0) cycle
      scope(instance(i)%scope)%owner = scope(link_of(i))%owner
      scope(instance(i)%scope)%outer = link_of(i)
      call add_to_host(i, program)
    end do
  end subroutine find_instances

  ! With an internal procedure as an argument the instance belongs to the procedure around it, whose variables it needs. All names in
  ! the instance are found, so its scope can be put there
  subroutine find_link(i)
    integer, intent(in) :: i
    integer :: e, s, owner
    e = scope(current_scope)%first
    do while (e > 0)
      s = entry(e)%symbol
      if (is_procedure_kind(s) .and. symbol(s)%scope /= current_scope .and. .not. symbol(s)%is_external) then
        owner = scope(symbol(s)%scope)%owner
        if (owner > 0) then
          if (is_procedure_kind(owner)) link_of(i) = symbol(owner)%inner
        end if
      end if
      e = entry(e)%next
    end do
  end subroutine find_link

  function is_templated_procedure(tree) result(answer)
    integer, intent(in) :: tree
    logical :: answer
    answer = node(tree)%kind == r_function_subprogram .or. node(tree)%kind == r_subroutine_subprogram
  end function is_templated_procedure

  subroutine add_to_host(i, program)                 ! the procedures of an instance
    integer, intent(in) :: i, program
    integer :: tree, owner, host, part, kind, n, next
    tree = instance(i)%tree
    owner = scope(instance(i)%scope)%owner
    host = program
    do n = 1, nodes
      select case (node(n)%kind)
      case (r_module, r_main_program, r_function_subprogram, r_subroutine_subprogram, r_submodule, r_separate_module_subprogram)
        if (node(n)%symbol == owner) host = n
      end select
    end do
    kind = r_internal_subprogram_part
    if (node(host)%kind == r_module .or. node(host)%kind == r_submodule) kind = r_module_subprogram_part
    part = child_of_kind(host, kind)
    if (part == 0) then
      call new_node(kind, (node(host)%token), part)
      call new_node(r_contains_stmt, (node(host)%token), n)
      node(part)%child = n
      node(part)%last = n
      n = node(host)%child                           ! in front of the last statement
      do while (node(node(n)%next)%next > 0)
        n = node(n)%next
      end do
      node(part)%next = node(n)%next
      node(n)%next = part
    end if
    n = tree
    if (.not. is_templated_procedure(tree)) then
      n = child_of_kind(tree, r_module_subprogram_part)
      if (n == 0) return
      n = node(node(n)%child)%next
    end if
    do while (n > 0)
      next = node(n)%next
      node(n)%next = 0
      if (.not. is_templated(node(n)%kind)) then
        node(node(part)%last)%next = n
        node(part)%last = n
      end if
      n = next
    end do
  end subroutine add_to_host

end module program_units
