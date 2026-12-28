! Templates and requirements: their names, the arguments of an instantiation, and which instances there are already.
!
! The tree of a template stays as it was read. Each combination of arguments gives a copy of it with a scope of its own in the scope where
! the template stands, so that its names mean what they mean there. In this scope the deferred arguments are the types, constants and
! procedures of the instantiation. Two instantiations with the same arguments are the same instance.
module templates
  use, intrinsic :: iso_fortran_env, only: int64
  use fortran_tokens, only: spelling, token, symbol_code, k_name, k_symbol, k_end
  use names, only: enter_text
  use messages, only: reject
  use tree, only: node, nodes, e_name
  use expressions, only: read_expression
  use syntax, only: read_rule
  use rule_numbers, only: r_prefix, r_template_construct, r_templated_func_subprogram, r_templated_subr_subprogram, &
                          r_requirement_construct, r_template_specification_part, r_templated_subp_specification_part, &
                          r_deferred_type_declaration_stmt, r_deferred_const_decl_stmt, r_deferred_const_entity_decl, &
                          r_deferred_proc_decl_stmt, r_interface_block, r_interface_body, r_require_stmt, &
                          r_instantiation_arg_spec, r_keyword, r_type_spec
  use symbols, only: symbol, types, entry, enter, enter_alias, find, find_in, find_outward, current_scope, s_template, s_deferred, &
                     s_operator, s_type_name, s_constant, b_derived, access_private, scope
  use constant_values, only: find_value
  use expression_types, only: find_types, find_type, is_declaring, pend_procedure
  implicit none
  private
  public :: open_templates, enter_template, enter_templates, is_templated, read_actuals, find_same_instance, add_instance, &
            is_argument_name, operator_argument, find_body_of, find_requirement_of, &
            enter_actuals, name_of_template, instance, instances, instance_record, closing

  integer, parameter :: d_type = 1, d_value = 2, d_procedure = 3, d_operator = 4
  type :: actual_record                              ! of a deferred argument
    integer :: name                                  ! of the deferred argument
    integer :: kind                                  ! 0: not given
    integer :: token
    integer :: type                                  ! of a value, or the type itself
    integer :: node                                  ! of a value
    logical :: is_known
    integer(int64) :: value
    integer :: symbol                                ! of a procedure, 0: found later
    integer :: scope                                 ! where the name of a procedure or operator is looked for
  end type actual_record
  type(actual_record), allocatable :: actual(:)
  integer :: actuals

  type :: instance_record
    integer :: template                              ! symbol
    integer :: scope
    integer :: first, count                          ! of the actual arguments
    integer :: tree
  end type instance_record
  type(instance_record), allocatable :: instance(:)
  integer :: instances

  integer :: w_operator, w_assignment

contains

  subroutine open_templates()                        ! before the tokens are read
    call enter_text(spelling, 'operator', w_operator)
    call enter_text(spelling, 'assignment', w_assignment)
    allocate (actual(100), instance(100))
    actuals = 0
    instances = 0
  end subroutine open_templates

  function is_templated(kind) result(answer)         ! a procedure with deferred arguments
    integer, intent(in) :: kind
    logical :: answer
    answer = kind == r_templated_func_subprogram .or. kind == r_templated_subr_subprogram
  end function is_templated

  function name_of_template(n) result(name)          ! node of the name in the first statement of n
    integer, intent(in) :: n
    integer :: name
    name = node(node(n)%child)%child
    if (node(name)%kind == r_prefix) name = node(name)%next
  end function name_of_template

  subroutine enter_template(n)                       ! or requirement
    integer, intent(in) :: n
    integer :: name, s
    name = name_of_template(n)
    call enter(token(node(name)%token)%value, s_template, node(name)%token, s)
    symbol(s)%start = n
  end subroutine enter_template

  subroutine enter_templates(part)                   ! the procedures with deferred arguments behind contains, 0: none
    integer, intent(in) :: part
    integer :: n
    if (part == 0) return
    n = node(part)%child
    do while (n > 0)
      if (is_templated(node(n)%kind)) call enter_template(n)
      n = node(n)%next
    end do
  end subroutine enter_templates

  function closing(first) result(t)                  ! the bracket that belongs to the one at first
    integer, intent(in) :: first
    integer :: t, depth
    t = first
    depth = 1
    do while (depth > 0 .and. token(t)%kind /= k_end)
      t = t + 1
      if (is_opening(t)) depth = depth + 1
      if (is_closing(t)) depth = depth - 1
    end do
  end function closing

  function is_opening(t) result(answer)
    integer, intent(in) :: t
    logical :: answer
    answer = is_sign(t, '(', ' ') .or. is_sign(t, '{', ' ') .or. is_sign(t, '{', '{')
  end function is_opening

  function is_closing(t) result(answer)
    integer, intent(in) :: t
    logical :: answer
    answer = is_sign(t, ')', ' ') .or. is_sign(t, '}', ' ') .or. is_sign(t, '}', '}')
  end function is_closing

  function is_sign(t, a, b) result(answer)
    integer, intent(in) :: t
    character(len=1), intent(in) :: a, b
    logical :: answer
    answer = token(t)%kind == k_symbol .and. token(t)%value == symbol_code(a, b)
  end function is_sign

  ! ------ What a deferred argument is

  recursive subroutine find_kind(name, n, place, kind)         ! 0: nothing declares it
    integer, intent(in) :: name, n                   ! of the template or requirement
    integer, intent(in) :: place                     ! scope around it
    integer, intent(out) :: kind
    integer :: child
    kind = 0
    child = node(n)%child
    do while (child > 0 .and. kind == 0)
      if (node(child)%kind == r_template_specification_part .or. node(child)%kind == r_templated_subp_specification_part) then
        call find_kind_in(name, child, place, kind)
      end if
      child = node(child)%next
    end do
    if (node(n)%kind == r_requirement_construct) call find_kind_in(name, n, place, kind)
  end subroutine find_kind

  recursive subroutine find_kind_in(name, part, place, kind)   ! the statements of part
    integer, intent(in) :: name, part, place
    integer, intent(out) :: kind
    integer :: n, other
    kind = 0
    n = node(part)%child
    do while (n > 0 .and. kind == 0)
      select case (node(n)%kind)
      case (r_deferred_type_declaration_stmt)
        if (names_it(node(n)%child, name)) kind = d_type
      case (r_deferred_const_decl_stmt)
        if (names_it(node(n)%child, name)) kind = d_value
      case (r_deferred_proc_decl_stmt)
        if (names_it(node(node(n)%child)%next, name)) kind = d_procedure
      case (r_interface_block)
        if (names_it(node(n)%child, name)) kind = d_procedure  ! also without the word deferred
      case (r_require_stmt)
        call find_required(name, n, part, place, kind, other)
      end select
      n = node(n)%next
    end do
  end subroutine find_kind_in

  function names_it(first, name) result(answer)      ! one of these nodes, or the entity or interface that it declares
    integer, intent(in) :: first, name
    logical :: answer
    integer :: n, a
    answer = .false.
    n = first
    do while (n > 0 .and. .not. answer)
      a = 0
      if (node(n)%kind == 0) a = n
      if (node(n)%kind == r_deferred_const_entity_decl) a = node(n)%child
      if (node(n)%kind == r_interface_body) a = name_of_template(n)
      if (a > 0) answer = token(node(a)%token)%value == name
      n = node(n)%next
    end do
  end function names_it

  recursive subroutine find_required(name, n, part, place, kind, other)         ! require :: r{t, f = g}, where the name is t or g
    integer, intent(in) :: name, n, part, place
    integer, intent(out) :: kind, other              ! other: its name there
    integer :: child, value, number, dummy, requirement, home
    kind = 0
    other = 0
    call find_requirement(token(node(node(n)%child)%token)%value, part, place, requirement, home)
    if (requirement == 0) return
    dummy = node(name_of_template(requirement))%next
    child = node(node(n)%child)%next
    number = 0
    do while (child > 0 .and. kind == 0)
      if (node(child)%kind == r_instantiation_arg_spec) then
        value = node(child)%child
        number = token(node(max(dummy, 1))%token)%value
        if (node(value)%kind == r_keyword) then
          number = token(node(value)%token)%value
          value = node(value)%next
        end if
        if (token(node(value)%token)%value == name .and. node(value)%behind == node(value)%token + 1) then
          call find_kind(number, requirement, home, kind)
          other = number
        end if
        if (dummy > 0) dummy = node(dummy)%next
      end if
      child = node(child)%next
    end do
  end subroutine find_required

  subroutine find_requirement(name, part, place, r, home)      ! its node, 0: none, and the scope around it
    integer, intent(in) :: name, part, place
    integer, intent(out) :: r, home
    integer :: n, s
    r = 0
    home = place
    n = node(part)%child
    do while (n > 0)                                 ! also within the template itself
      if (node(n)%kind == r_requirement_construct) then
        if (token(node(name_of_template(n))%token)%value == name) r = n
      end if
      n = node(n)%next
    end do
    if (r > 0) return
    s = find_outward(place, name)
    if (s == 0) return
    if (symbol(s)%kind /= s_template) return
    r = symbol(s)%start
    home = symbol(s)%scope
  end subroutine find_requirement

  ! ------ The arguments of an instantiation

  ! The arguments behind the opening bracket at token t, in the order of the deferred ones and behind all others
  recursive subroutine read_actuals(template, t, first, count)
    integer, intent(in) :: template, t
    integer, intent(out) :: first, count
    type(actual_record) :: a
    integer :: at, behind, end_token, number, i, kind
    call make_room(template, first, count)
    end_token = closing(t)
    at = t + 1
    number = 0
    do while (at < end_token)
      behind = at
      do while (behind < end_token .and. .not. is_sign(behind, ',', ' '))
        if (is_opening(behind)) behind = closing(behind)
        behind = behind + 1
      end do
      number = number + 1
      if (token(at)%kind == k_name .and. is_sign(at + 1, '=', ' ')) then
        number = 0
        do i = 1, count
          if (actual(first + i - 1)%name == token(at)%value) number = i
        end do
        if (number == 0) call reject(at, 'no argument of this template')
        at = at + 2
      end if
      if (number > count) call reject(at, 'too many arguments')
      a = actual(first + number - 1)
      call find_kind(a%name, (symbol(template)%start), (symbol(template)%scope), kind)
      if (kind == 0) call reject(at, 'the template does not say what this argument is')
      call read_actual(at, behind, kind, a)
      actual(first + number - 1) = a
      at = behind + 1
    end do
    do i = first, first + count - 1
      if (actual(i)%kind == 0) call reject(t, 'an argument is missing')
    end do
  end subroutine read_actuals

  subroutine make_room(template, first, count)       ! for the arguments, with their names
    integer, intent(in) :: template
    integer, intent(out) :: first, count
    type(actual_record), allocatable :: larger(:)
    integer :: name, i, last
    first = actuals + 1
    count = 0
    name = name_of_template(symbol(template)%start)
    last = closing(node(name)%token + 1)
    name = node(name)%next
    do while (name > 0)
      if (node(name)%token > last) return
      if (actuals == size(actual)) then
        allocate (larger(2*actuals))
        do i = 1, actuals
          larger(i) = actual(i)
        end do
        call move_alloc(larger, actual)
      end if
      actuals = actuals + 1
      count = count + 1
      actual(actuals)%name = token(node(name)%token)%value
      actual(actuals)%kind = 0
      actual(actuals)%token = 0
      actual(actuals)%type = 0
      actual(actuals)%node = 0
      actual(actuals)%is_known = .false.
      actual(actuals)%value = 0
      actual(actuals)%symbol = 0
      actual(actuals)%scope = 0
      name = node(name)%next
    end do
  end subroutine make_room

  recursive subroutine read_actual(at, behind, kind, a)
    integer, intent(in) :: at, behind, kind
    type(actual_record), intent(inout) :: a
    integer :: n, next, s
    if (a%kind > 0) call reject(at, 'given twice')
    a%kind = kind
    a%token = at
    n = nodes + 1
    next = at + 1
    select case (kind)
    case (d_type)
      call read_rule(r_type_spec, at, next)
      if (next == behind) call find_type(n, a%type)
    case (d_value)
      call read_expression(at, next)
      if (next == behind) then
        call find_types(n)
        a%node = n
        a%type = node(n)%type
        call find_value(n, a%value, a%is_known)
      end if
    case default
      a%scope = current_scope
      if (is_sign(at + 1, '(', ' ') .and. (token(at)%value == w_operator .or. token(at)%value == w_assignment)) then
        a%kind = d_operator
        a%token = at + 2
        next = at + 4
      else if (.not. is_declaring) then
        a%symbol = find(token(at)%value)
        if (a%symbol == 0) call reject(at, 'not declared')
      else
        s = find(token(at)%value)
        if (s > 0) then
          if (symbol(s)%kind == s_operator) a%symbol = s
        end if
      end if
    end select
    if (next /= behind) call reject(at, 'does not fit the argument of the template')
  end subroutine read_actual

  function is_argument_name(n) result(answer)        ! the procedure of an interface body: a deferred argument of the innermost template
    integer, intent(in) :: n
    logical :: answer
    integer :: place, i, k, name
    name = token(node(name_of_template(n))%token)%value
    answer = .false.
    place = current_scope
    do while (place > 0)
      do i = instances, 1, -1
        if (instance(i)%scope /= place) cycle
        do k = instance(i)%first, instance(i)%first + instance(i)%count - 1
          if (actual(k)%name == name) answer = .true.
        end do
      end do
      if (answer) return
      place = scope(place)%outer
    end do
  end function is_argument_name

  subroutine operator_argument(i, name)              ! the name of argument i if it got an operator, otherwise 0
    integer, intent(in) :: i
    integer, intent(out) :: name
    name = 0
    if (actual(i)%kind == d_operator) name = actual(i)%name
    if (actual(i)%symbol == 0) return
    if (symbol(actual(i)%symbol)%kind == s_operator) name = actual(i)%name
  end subroutine operator_argument

  subroutine find_body_of(name, n, body)             ! the interface of a deferred procedure in a template or requirement. 0: none
    integer, intent(in) :: name, n
    integer, intent(out) :: body
    integer :: part, child, b, own
    body = 0
    part = specification_of(n)
    child = 0
    if (part > 0) child = node(part)%child
    do while (child > 0)
      if (node(child)%kind == r_interface_block) then
        b = node(child)%child
        do while (b > 0)
          if (node(b)%kind == r_interface_body) then
            own = name_of_template(b)
            if (token(node(own)%token)%value == name) body = b
          end if
          b = node(b)%next
        end do
      end if
      child = node(child)%next
    end do
  end subroutine find_body_of

  function specification_of(n) result(part)          ! 0: none
    integer, intent(in) :: n
    integer :: part
    part = n
    if (node(n)%kind == r_requirement_construct) return
    part = node(n)%child
    do while (part > 0)
      if (node(part)%kind == r_template_specification_part .or. node(part)%kind == r_templated_subp_specification_part) return
      part = node(part)%next
    end do
  end function specification_of

  ! The requirement that says what the argument with this name is, the bracket of its arguments and the name that it has there
  subroutine find_requirement_of(name, n, requirement, t, other)
    integer, intent(in) :: name, n
    integer, intent(out) :: requirement, t, other
    integer :: part, child, s, kind
    requirement = 0
    t = 0
    other = 0
    part = specification_of(n)
    child = 0
    if (part > 0) child = node(part)%child
    do while (child > 0 .and. requirement == 0)
      if (node(child)%kind == r_require_stmt) then
        call find_required(name, child, part, current_scope, kind, other)
        if (kind == d_procedure) then
          s = find(token(node(node(child)%child)%token)%value)
          if (s > 0) then
            if (symbol(s)%kind == s_template) requirement = s
          end if
          t = node(node(child)%child)%token + 1
        end if
      end if
      child = node(child)%next
    end do
  end subroutine find_requirement_of

  subroutine find_same_instance(template, first, count, i)     ! i = 0: none. Otherwise the arguments are given back
    integer, intent(in) :: template, first, count
    integer, intent(out) :: i
    integer :: k, other
    logical :: is_same
    i = 0
    do other = 1, instances
      if (instance(other)%template /= template) cycle
      is_same = .true.
      do k = 0, count - 1
        if (.not. is_same_actual(instance(other)%first + k, first + k)) is_same = .false.
      end do
      if (is_same) i = other
    end do
    if (i > 0) actuals = first - 1
  end subroutine find_same_instance

  function is_same_actual(i, k) result(answer)
    integer, intent(in) :: i, k
    logical :: answer
    answer = actual(i)%kind == actual(k)%kind
    if (.not. answer) return
    select case (actual(i)%kind)
    case (d_type)
      answer = actual(i)%type == actual(k)%type
    case (d_value)
      answer = actual(i)%type == actual(k)%type .and. actual(i)%is_known .and. actual(k)%is_known .and. &
               actual(i)%value == actual(k)%value
      if (answer .or. node(actual(i)%node)%kind /= e_name .or. node(actual(k)%node)%kind /= e_name) return
      answer = node(actual(i)%node)%symbol == node(actual(k)%node)%symbol
    case (d_procedure)
      answer = actual(i)%symbol > 0 .and. actual(i)%symbol == actual(k)%symbol
      if (.not. answer) answer = actual(i)%scope == actual(k)%scope .and. &
                                 token(actual(i)%token)%value == token(actual(k)%token)%value
    case default
      answer = actual(i)%scope == actual(k)%scope .and. token(actual(i)%token)%value == token(actual(k)%token)%value .and. &
               token(actual(i)%token)%kind == token(actual(k)%token)%kind
    end select
  end function is_same_actual

  subroutine add_instance(template, first, count, tree)        ! with the current scope
    integer, intent(in) :: template, first, count, tree
    type(instance_record), allocatable :: larger(:)
    integer :: i
    if (instances == 5000) call reject(symbol(template)%token, 'too many instances of templates')
    if (instances == size(instance)) then
      allocate (larger(2*instances))
      do i = 1, instances
        larger(i) = instance(i)
      end do
      call move_alloc(larger, instance)
    end if
    instances = instances + 1
    instance(instances)%template = template
    instance(instances)%scope = current_scope
    instance(instances)%first = first
    instance(instances)%count = count
    instance(instances)%tree = tree
  end subroutine add_instance

  subroutine enter_actuals(first, count)             ! under the names of the deferred arguments, in the scope of the instance
    integer, intent(in) :: first, count
    integer :: i, s, t, e, name
    do i = first, first + count - 1
      t = actual(i)%token
      name = actual(i)%name
      select case (actual(i)%kind)
      case (d_type)
        if (types(actual(i)%type)%base == b_derived) then
          call enter_alias(name, (types(actual(i)%type)%symbol), t)
        else
          call enter(name, s_type_name, t, s)
          symbol(s)%type = actual(i)%type
        end if
      case (d_value)
        call enter(name, s_constant, t, s)
        symbol(s)%type = actual(i)%type
        symbol(s)%rank = node(actual(i)%node)%rank
        symbol(s)%start = actual(i)%node
        symbol(s)%value = actual(i)%value
        symbol(s)%is_known = actual(i)%is_known
      case (d_procedure)
        if (actual(i)%symbol > 0) then
          call enter_alias(name, (actual(i)%symbol), t)
        else
          call enter(name, s_deferred, t, s)
          call pend_procedure(find_in(current_scope, name), t, (actual(i)%scope))
        end if
      case default
        call enter(name, s_operator, t, s)
        symbol(s)%start = t
        symbol(s)%target = actual(i)%scope
      end select
      e = find_in(current_scope, name)
      entry(e)%access = access_private
    end do
  end subroutine enter_actuals

end module templates
