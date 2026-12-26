! Specification parts: every declared name becomes a symbol.
module declarations
  use, intrinsic :: iso_fortran_env, only: int64
  use fortran_tokens, only: spelling, token
  use names, only: enter_text
  use messages, only: reject
  use tree, only: node, new_node, e_constructor, e_name, e_arguments
  use rule_numbers, only: r_use_stmt, r_implicit_part, r_implicit_stmt, r_import_stmt, r_access_stmt, r_type_declaration_stmt, &
                          r_derived_type_def, r_interface_block, r_external_stmt, r_module_nature, r_generic_spec, r_rename, &
                          r_access_id, r_integer_type_spec, r_intrinsic_type_spec, r_declaration_type_spec, r_derived_type_spec, &
                          r_type_param_value, r_attr_spec, r_component_attr_spec, r_access_spec, r_intent_spec, r_array_spec, &
                          r_component_array_spec, r_char_length, r_initialization, r_component_initialization, r_entity_decl, &
                          r_component_decl, r_component_part, r_data_component_def_stmt, r_derived_type_stmt, r_end_type_stmt, &
                          r_explicit_shape_spec, r_assumed_shape_spec, r_deferred_shape_spec, r_interface_stmt, &
                          r_end_interface_stmt, r_interface_body, r_function_stmt, r_prefix, r_suffix, r_specification_part, &
                          r_dummy_arg, r_length_selector, r_char_selector, r_kind_selector, r_stmt_function_stmt, &
                          r_execution_part, r_assignment_stmt
  use symbols, only: symbol, types, entry, scope, scope_record, enter, enter_alias, find, find_in, get_type, open_scope, &
                     leave_scope, current_scope, b_integer, b_logical, b_character, b_derived, l_assumed, s_variable, &
                     s_constant, s_type, s_component, s_subroutine, s_function, s_module, s_program, access_usual, access_public, &
                     access_private, intent_none, intent_in, intent_out, intent_inout
  use expression_types, only: find_types, get_constant, find_value, same_types, need_type
  implicit none
  private
  public :: open_declarations, declare_all, declare_procedure, set_access

  integer :: w_private, w_public, w_parameter, w_allocatable, w_intent, w_dimension, w_save, w_external, w_in, w_out, w_inout
  integer :: w_logical, w_character, w_type, w_recursive, w_pure

  type :: attribute_record                           ! of all names in a statement
    logical :: is_parameter, is_allocatable, is_external, is_saved
    integer :: intent, access
    integer :: shape                                 ! node, 0: none
  end type attribute_record

contains

  subroutine open_declarations()
    call enter_text(spelling, 'private', w_private)
    call enter_text(spelling, 'public', w_public)
    call enter_text(spelling, 'parameter', w_parameter)
    call enter_text(spelling, 'allocatable', w_allocatable)
    call enter_text(spelling, 'intent', w_intent)
    call enter_text(spelling, 'dimension', w_dimension)
    call enter_text(spelling, 'save', w_save)
    call enter_text(spelling, 'external', w_external)
    call enter_text(spelling, 'in', w_in)
    call enter_text(spelling, 'out', w_out)
    call enter_text(spelling, 'inout', w_inout)
    call enter_text(spelling, 'logical', w_logical)
    call enter_text(spelling, 'character', w_character)
    call enter_text(spelling, 'type', w_type)
    call enter_text(spelling, 'recursive', w_recursive)
    call enter_text(spelling, 'pure', w_pure)
  end subroutine open_declarations

  function word_of(n) result(name)                   ! its first token
    integer, intent(in) :: n
    integer :: name
    name = token(node(n)%token)%value
  end function word_of

  recursive subroutine declare_all(specification)    ! 0: no specification part
    integer, intent(in) :: specification
    integer :: n, before
    if (specification == 0) return
    n = node(specification)%child
    before = 0
    do while (n > 0)
      select case (node(n)%kind)
      case (r_use_stmt)
        call use_module(n)
      case (r_implicit_part)
        call declare_all(n)
      case (r_implicit_stmt)
        if (node(n)%child > 0) call reject(node(n)%token, 'only implicit none is supported')
      case (r_import_stmt, r_access_stmt)            ! everything outside is visible anyway, and set_access comes last
      case (r_type_declaration_stmt)
        call declare_variables(n)
      case (r_derived_type_def)
        call declare_type(n)
      case (r_interface_block)
        call declare_interfaces(n)
      case (r_external_stmt)
        call declare_external(n)
      case (r_stmt_function_stmt)
        call move_assignments(specification, before, n)
        return
      case default
        call reject(node(n)%token, 'declaration not supported')
      end select
      before = n
      n = node(n)%next
    end do
  end subroutine declare_all

  ! a(i) = b has the syntax of a statement function. If a is an array, it is the first executable statement, and so is what follows it
  subroutine move_assignments(specification, before, first)
    integer, intent(in) :: specification, before, first
    integer :: n, last, part
    n = first
    last = first
    do while (n > 0)
      if (node(n)%kind /= r_stmt_function_stmt) call reject(node(n)%token, 'a declaration behind the first statement')
      call make_assignment(n)
      last = n
      n = node(n)%next
    end do
    part = node(specification)%next
    if (node(part)%kind /= r_execution_part) then
      call new_node(r_execution_part, node(first)%token, part)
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
    integer :: s, argument, element
    s = find(word_of(node(n)%child))
    if (s > 0) then
      if (symbol(s)%kind /= s_variable .or. symbol(s)%rank == 0) s = 0
    end if
    if (s == 0) call reject(node(n)%token, 'no array, and statement functions are not supported')
    call new_node(e_arguments, node(n)%token, element)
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

  ! ------ Modules

  subroutine use_module(n)
    integer, intent(in) :: n
    integer :: child, module, e, local
    child = node(n)%child
    if (node(child)%kind == r_module_nature) child = node(child)%next
    module = find(word_of(child))
    if (module > 0) then
      if (symbol(module)%kind /= s_module) module = 0
    end if
    if (module == 0) call reject(node(child)%token, 'module unknown here, it must stand before its use')
    module = symbol(module)%inner
    if (node(child)%behind + 1 == node(n)%behind) then           ! without only
      e = scope(module)%first
      do while (e /= 0)
        if (entry(e)%access /= access_private) call enter_alias(entry(e)%name, entry(e)%symbol, node(n)%token)
        e = entry(e)%next
      end do
      return
    end if
    child = node(child)%next
    do while (child > 0)
      if (node(child)%kind /= r_generic_spec .and. node(child)%kind /= r_rename) call reject(node(child)%token, 'not supported')
      local = node(child)%child
      if (local == 0) call reject(node(child)%token, 'operators of modules not supported')
      e = local
      if (node(child)%kind == r_rename) e = node(local)%next
      e = find_in(module, word_of(e))
      if (e == 0) call reject(node(child)%token, 'not in this module')
      if (entry(e)%access == access_private) call reject(node(child)%token, 'private in this module')
      call enter_alias(word_of(local), entry(e)%symbol, node(local)%token)
      child = node(child)%next
    end do
  end subroutine use_module

  subroutine set_access(specification)               ! of all names of a module, when they are known
    integer, intent(in) :: specification
    integer :: n, id, usual, access, e
    usual = access_public
    n = 0
    if (specification > 0) n = node(specification)%child
    do while (n > 0)
      if (node(n)%kind == r_access_stmt) then
        access = access_public
        if (word_of(n) == w_private) access = access_private
        id = node(node(n)%child)%next
        if (id == 0) usual = access
        do while (id > 0)
          if (node(id)%child == 0) call reject(node(id)%token, 'operators not supported')
          e = find_in(current_scope, word_of(id))
          if (e == 0) call reject(node(id)%token, 'not declared')
          entry(e)%access = access
          id = node(id)%next
        end do
      end if
      n = node(n)%next
    end do
    e = scope(current_scope)%first
    do while (e /= 0)
      if (entry(e)%access == access_usual) entry(e)%access = usual
      e = entry(e)%next
    end do
  end subroutine set_access

  ! ------ Types

  recursive subroutine find_type(n, type)            ! in front of the names of a declaration
    integer, intent(in) :: n
    integer, intent(out) :: type
    integer :: child, s, kind
    integer(int64) :: value
    child = node(n)%child
    kind = 4
    select case (node(n)%kind)
    case (r_integer_type_spec)
      if (child > 0) then
        call get_constant(node(child)%child, value)
        kind = int(value)
        if (kind /= 1 .and. kind /= 2 .and. kind /= 4 .and. kind /= 8) call reject(node(child)%token, 'unknown kind')
      end if
      call get_type(b_integer, kind, 0, 0, type)
    case (r_intrinsic_type_spec)
      if (word_of(n) == w_logical .and. child == 0) then
        call get_type(b_logical, 4, 0, 0, type)
      else if (word_of(n) == w_character) then
        kind = 1
        if (child > 0) call find_length(child, kind)
        call get_type(b_character, 1, kind, 0, type)
      else
        call reject(node(n)%token, 'type not supported')
      end if
    case (r_declaration_type_spec)
      if (word_of(n) /= w_type) call reject(node(n)%token, 'not supported')
      call find_type(child, type)
    case (r_derived_type_spec)
      s = find(word_of(n))
      if (s == 0) call reject(node(n)%token, 'type not declared')
      if (symbol(s)%kind /= s_type) call reject(node(n)%token, 'no type')
      type = symbol(s)%type
    case default
      call reject(node(n)%token, 'type not supported')
    end select
  end subroutine find_type

  recursive subroutine find_length(n, length)        ! of a text
    integer, intent(in) :: n
    integer, intent(out) :: length
    integer(int64) :: value
    select case (node(n)%kind)
    case (r_length_selector, r_char_length, r_char_selector)
      if (node(node(n)%child)%next > 0) call reject(node(n)%token, 'kind of a text not supported')
      call find_length(node(n)%child, length)
    case (r_kind_selector)
      call reject(node(n)%token, 'kind of a text not supported')
    case (r_type_param_value)
      length = l_assumed
      if (node(n)%child > 0) then
        call find_length(node(n)%child, length)
      else if (token(node(n)%token)%value /= ichar('*') + 256*ichar(' ')) then
        call reject(node(n)%token, 'length not supported')
      end if
    case default
      call get_constant(n, value)
      length = int(max(value, 0_int64))
    end select
  end subroutine find_length

  subroutine declare_type(n)
    integer, intent(in) :: n
    integer :: child, name, s, component
    child = node(n)%child
    name = node(child)%child
    if (node(name)%next > 0) name = node(name)%next  ! type, public :: name
    if (node(name)%kind /= 0) call reject(node(name)%token, 'not supported')
    call enter(word_of(name), s_type, node(name)%token, s)
    call get_type(b_derived, 0, 0, s, symbol(s)%type)
    if (name /= node(child)%child) call set_entry_access(s, node(child)%child)
    call open_scope(s)
    child = node(child)%next
    do while (node(child)%kind /= r_end_type_stmt)
      if (node(child)%kind /= r_component_part) call reject(node(child)%token, 'not supported in a type')
      component = node(child)%child
      do while (component > 0)
        if (node(component)%kind /= r_data_component_def_stmt) call reject(node(component)%token, 'not supported in a type')
        call declare_variables(component)
        component = node(component)%next
      end do
      child = node(child)%next
    end do
    call leave_scope()
  end subroutine declare_type

  subroutine set_entry_access(s, n)
    integer, intent(in) :: s, n
    integer :: e
    if (node(n)%kind /= r_access_spec) call reject(node(n)%token, 'not supported')
    e = find_in(current_scope, symbol(s)%name)
    entry(e)%access = access_public
    if (word_of(n) == w_private) entry(e)%access = access_private
  end subroutine set_entry_access

  ! ------ Variables, constants and components

  subroutine declare_variables(n)
    integer, intent(in) :: n
    type(attribute_record) :: attributes
    integer :: child, type
    attributes%is_parameter = .false.
    attributes%is_allocatable = .false.
    attributes%is_external = .false.
    attributes%is_saved = .false.
    attributes%intent = intent_none
    attributes%access = 0
    attributes%shape = 0
    child = node(n)%child
    call find_type(child, type)
    child = node(child)%next
    do while (child > 0)
      select case (node(child)%kind)
      case (r_attr_spec, r_component_attr_spec)
        call read_attribute(child, attributes)
      case (r_access_spec)
        attributes%access = child
      case (r_entity_decl, r_component_decl)
        call declare_variable(child, type, attributes)
      case default
        call reject(node(child)%token, 'not supported in a declaration')
      end select
      child = node(child)%next
    end do
  end subroutine declare_variables

  subroutine read_attribute(n, attributes)
    integer, intent(in) :: n
    type(attribute_record), intent(inout) :: attributes
    integer :: word
    word = word_of(n)
    if (word == w_parameter) then
      attributes%is_parameter = .true.
    else if (word == w_allocatable) then
      attributes%is_allocatable = .true.
    else if (word == w_external) then
      attributes%is_external = .true.
    else if (word == w_save) then
      attributes%is_saved = .true.
    else if (word == w_dimension) then
      attributes%shape = node(n)%child
    else if (word == w_intent) then
      word = word_of(node(n)%child)
      if (word == w_in) attributes%intent = intent_in
      if (word == w_out) attributes%intent = intent_out
      if (word == w_inout .or. node(node(n)%child)%behind > node(node(n)%child)%token + 1) attributes%intent = intent_inout
    else
      call reject(node(n)%token, 'attribute not supported')
    end if
  end subroutine read_attribute

  subroutine declare_variable(n, usual_type, attributes)
    integer, intent(in) :: n, usual_type
    type(attribute_record), intent(in) :: attributes
    integer :: child, s, e, type, length, shape, start
    child = node(n)%child
    type = usual_type
    shape = attributes%shape
    start = 0
    e = find_in(current_scope, word_of(child))
    if (e > 0) then
      s = entry(e)%symbol
      if (symbol(s)%kind /= s_variable .or. symbol(s)%type /= 0) call reject(node(child)%token, 'declared twice')
    else
      call enter(word_of(child), s_variable, node(child)%token, s)
      if (symbol(scope(current_scope)%owner)%kind == s_type) symbol(s)%kind = s_component
      if (attributes%access > 0) call set_entry_access(s, attributes%access)
    end if
    child = node(child)%next
    do while (child > 0)
      select case (node(child)%kind)
      case (r_array_spec, r_component_array_spec)
        shape = child
      case (r_char_length)
        call find_length(child, length)
        call get_type(b_character, 1, length, 0, type)
      case (r_initialization, r_component_initialization)
        start = node(child)%child
      case default
        call reject(node(child)%token, 'not supported in a declaration')
      end select
      child = node(child)%next
    end do
    symbol(s)%type = type
    symbol(s)%intent = attributes%intent
    symbol(s)%is_allocatable = attributes%is_allocatable
    symbol(s)%is_saved = attributes%is_saved .or. start > 0 .or. symbol(scope(current_scope)%owner)%kind == s_module .or. &
                         symbol(scope(current_scope)%owner)%kind == s_program
    if (attributes%is_external) call reject(node(n)%token, 'write external :: and the names')
    if (attributes%is_parameter) symbol(s)%kind = s_constant
    if (shape > 0) call find_shape(shape, s)
    if (start > 0) call find_start(s, start)
    if (attributes%is_parameter .and. start == 0) call reject(node(n)%token, 'needs a value')
    if (attributes%intent /= intent_none .and. symbol(s)%argument == 0) call reject(node(n)%token, 'no dummy argument')
    if (symbol(s)%argument > 0 .and. attributes%intent == intent_none) call reject(node(n)%token, 'needs an intent')
    if (types(symbol(s)%type)%length == l_assumed .and. symbol(s)%argument == 0) call reject(node(n)%token, 'length unknown')
  end subroutine declare_variable

  subroutine find_shape(n, s)
    integer, intent(in) :: n, s
    integer :: dimension, bound
    integer(int64) :: upper
    dimension = node(n)%child
    do while (dimension > 0)
      symbol(s)%rank = symbol(s)%rank + 1
      if (symbol(s)%rank > 1) call reject(node(n)%token, 'only one dimension is supported')
      if (node(dimension)%kind == r_explicit_shape_spec) then
        if (symbol(s)%is_allocatable) call reject(node(n)%token, 'the size of an allocatable array comes with allocate')
        bound = node(dimension)%child
        if (node(bound)%next > 0) then
          call get_constant(node(bound)%child, symbol(s)%lower)
          bound = node(bound)%next
        end if
        call get_constant(node(bound)%child, upper)
        symbol(s)%elements = max(upper - symbol(s)%lower + 1, 0_int64)
      else if (node(dimension)%kind == r_assumed_shape_spec .or. node(dimension)%kind == r_deferred_shape_spec) then
        if (node(dimension)%child > 0) call reject(node(dimension)%token, 'lower bound not supported')
        if (symbol(s)%argument == 0 .and. .not. symbol(s)%is_allocatable) call reject(node(n)%token, 'needs a size')
        symbol(s)%elements = -1
      else
        call reject(node(dimension)%token, 'size not supported')
      end if
      dimension = node(dimension)%next
    end do
  end subroutine find_shape

  ! The value behind =. The length of character(len=*) comes from it
  subroutine find_start(s, n)
    integer, intent(in) :: s, n
    integer(int64) :: value
    logical :: is_known
    call find_types(n)
    symbol(s)%start = n
    if (types(symbol(s)%type)%length == l_assumed .and. symbol(s)%kind == s_constant) symbol(s)%type = node(n)%type
    if (types(node(n)%type)%base /= types(symbol(s)%type)%base) call reject(node(n)%token, 'the value has another type')
    if (node(n)%rank > 0) then
      if (node(n)%kind /= e_constructor .or. symbol(s)%rank == 0) call reject(node(n)%token, 'value not supported')
      if (count_values(n) /= symbol(s)%elements) call reject(node(n)%token, 'the number of values is not the size of the array')
      return
    end if
    if (types(symbol(s)%type)%base == b_character) return
    call find_value(n, value, is_known)
    if (.not. is_known) call reject(node(n)%token, 'has to be constant')
    symbol(s)%value = value
  end subroutine find_start

  function count_values(n) result(count)
    integer, intent(in) :: n
    integer(int64) :: count
    integer :: child
    count = 0
    child = node(n)%child
    do while (child > 0)
      count = count + 1
      child = node(child)%next
    end do
  end function count_values

  ! ------ Procedures

  subroutine declare_external(n)
    integer, intent(in) :: n
    integer :: child, s
    child = node(n)%child
    do while (child > 0)
      call enter(word_of(child), s_subroutine, node(child)%token, s)
      symbol(s)%is_external = .true.
      child = node(child)%next
    end do
  end subroutine declare_external

  recursive subroutine declare_interfaces(n)
    integer, intent(in) :: n
    integer :: child
    child = node(n)%child
    if (node(child)%child > 0) call reject(node(child)%token, 'generic names not supported')
    child = node(child)%next
    do while (node(child)%kind /= r_end_interface_stmt)
      if (node(child)%kind /= r_interface_body) call reject(node(child)%token, 'not supported')
      call declare_procedure(child)
      symbol(node(child)%symbol)%is_external = .true.
      child = node(child)%next
    end do
  end subroutine declare_interfaces

  ! The name, the arguments and all declarations of a procedure. The statements follow when all names of its host are known
  recursive subroutine declare_procedure(n)
    integer, intent(in) :: n
    integer :: child, s, type, argument, count
    child = node(node(n)%child)%child
    type = 0
    count = 0
    if (node(child)%kind == r_prefix) then
      call read_prefix(child, type, count)
      child = node(child)%next
    end if
    if (node(node(n)%child)%kind == r_function_stmt) then
      call enter(word_of(child), s_function, node(child)%token, s)
    else
      call enter(word_of(child), s_subroutine, node(child)%token, s)
    end if
    symbol(s)%is_recursive = count > 0
    node(n)%symbol = s
    call open_scope(s)
    count = 0
    argument = node(child)%next
    do while (argument > 0)
      if (node(argument)%kind /= 0 .and. node(argument)%kind /= r_dummy_arg) exit
      count = count + 1
      call declare_dummy(argument, count)
      argument = node(argument)%next
    end do
    symbol(s)%arguments = count
    if (symbol(s)%kind == s_function) then
      if (argument > 0) child = node(argument)%child
      if (argument > 0 .and. node(max(argument, 1))%kind /= r_suffix) call reject(node(argument)%token, 'not supported')
      if (node(child)%kind /= 0) call reject(node(child)%token, 'not supported')
      call enter(word_of(child), s_variable, node(child)%token, symbol(s)%result)
      symbol(symbol(s)%result)%type = type
    else if (argument > 0) then
      call reject(node(argument)%token, 'not supported')
    end if
    child = node(node(n)%child)%next
    if (node(child)%kind == r_specification_part) call declare_all(child)
    call check_interface(s)
    call leave_scope()
  end subroutine declare_procedure

  subroutine read_prefix(n, type, recursive_words)
    integer, intent(in) :: n
    integer, intent(inout) :: type, recursive_words
    integer :: child
    child = node(n)%child
    do while (child > 0)
      if (word_of(child) == w_recursive) then
        recursive_words = recursive_words + 1
      else if (node(child)%kind == r_integer_type_spec .or. node(child)%kind == r_intrinsic_type_spec) then
        call find_type(child, type)
      else if (word_of(child) /= w_pure) then
        call reject(node(child)%token, 'not supported')
      end if
      child = node(child)%next
    end do
  end subroutine read_prefix

  subroutine declare_dummy(n, number)
    integer, intent(in) :: n, number
    integer :: s
    if (node(n)%kind == r_dummy_arg .and. node(n)%child == 0) call reject(node(n)%token, 'not supported')
    call enter(word_of(n), s_variable, node(n)%token, s)
    symbol(s)%argument = number
  end subroutine declare_dummy

  subroutine check_interface(s)
    integer, intent(in) :: s
    integer :: e, number
    e = scope(current_scope)%first
    do number = 1, symbol(s)%arguments
      if (symbol(entry(e)%symbol)%type == 0) call reject(symbol(entry(e)%symbol)%token, 'dummy argument not declared')
      e = entry(e)%next
    end do
    if (symbol(s)%kind /= s_function) return
    e = symbol(s)%result
    if (symbol(e)%type == 0) call reject(symbol(e)%token, 'result not declared')
    if (symbol(e)%rank > 0 .or. types(symbol(e)%type)%base == b_character .or. types(symbol(e)%type)%base == b_derived) &
      call reject(symbol(e)%token, 'result not supported')
    symbol(s)%type = symbol(e)%type
  end subroutine check_interface

end module declarations
