! The statements that can stand in the constructs atomic and workshare.
module body_rules
  use fortran_tokens, only: token
  use messages, only: object_to, complain, accepts_all
  use tree, only: node, child_of_kind, e_name, e_literal, e_binary, e_parentheses, e_element, e_call, e_intrinsic, e_empty
  use storage_checks, only: is_same_token
  use rule_numbers, only: r_block, r_block_construct, r_assignment_stmt, r_if_stmt, r_if_construct, r_if_then_stmt, r_else_stmt, &
                          r_end_if_stmt, r_where_construct, r_forall_construct, r_block_stmt, r_end_block_stmt, r_end_where_stmt, &
                          r_end_forall_stmt, r_elsewhere_stmt, r_specification_part, r_block_specification_part, r_where_stmt, &
                          r_forall_stmt, r_where_construct_stmt, r_masked_elsewhere_stmt, r_forall_construct_stmt, &
                          r_directive_construct
  use directive_constructs, only: d_atomic, d_critical
  use symbols, only: symbol, types, b_integer, b_real, b_complex, b_logical
  use references, only: is_variable, is_index_name, has_attribute, is_unknown
  use expressions, only: operator_at, op_add, op_subtract, op_multiply, op_divide, op_and, op_or, op_equal, op_equivalent, &
                         op_different
  use clause_rules, only: is_name_in, is_word, find_clause_from
  use chosen_directives, only: is_choice_with_teams
  implicit none
  private
  public :: check_atomic, check_workshare, check_teams

contains

  ! ------ atomic

  subroutine check_atomic(n, first)                  ! n: directive, first: token of its first clause
    integer, intent(in) :: n, first
    integer :: s, t, second
    logical :: compares
    t = node(n)%token
    compares = find_clause_from(first, 'compare') > 0
    if (compares .and. (find_clause_from(first, 'read') > 0 .or. find_clause_from(first, 'write') > 0)) &
      call complain(t, 'compare does not fit to read or write')
    if (.not. compares .and. find_clause_from(first, 'weak') > 0) call complain(t, 'weak needs the clause compare')
    s = child_of_kind(n, r_block)
    if (s == 0) return
    s = node(s)%child
    if (s == 0) return
    if (node(s)%kind == r_block_construct) then
      s = child_of_kind(s, r_block)
      if (s == 0) return
      s = node(s)%child
      if (s == 0) return
    end if
    second = node(s)%next
    if (find_clause_from(first, 'capture') > 0) then
      call check_capture(s, second, compares)
      return
    end if
    if (second > 0) call complain(node(second)%token, 'only possible with the clause capture')
    if (compares) then
      call check_comparison(s, 0)
    else if (.not. is_assignment(s)) then
      return
    else if (find_clause_from(first, 'read') > 0) then
      if (.not. is_scalar(value_of(s))) call complain(node(s)%token, 'has to read one variable of an intrinsic type')
    else if (find_clause_from(first, 'write') > 0) then
      call check_target(s)
      if (contains_variable(value_of(s), node(s)%child)) call object_to(node(s)%token, 'the value depends on the variable')
    else
      call check_update(s)
      if (find_clause_from(first, 'fail') > 0 .and. .not. is_call_of(value_of(s), 'max min ')) &
        call complain(t, 'fail needs the clause compare, max or min')
    end if
  end subroutine check_atomic

  function value_of(s) result(e)                     ! of an assignment
    integer, intent(in) :: s
    integer :: e, a
    e = node(node(s)%child)%next
    if (node(e)%kind /= e_intrinsic) return
    a = node(e)%child                                ! an integer for a logical variable: the call is not in the program
    if (node(a)%next == 0) return
    if (node(a)%token == node(node(a)%next)%token) e = node(a)%next
  end function value_of

  function is_assignment(s) result(answer)           ! to one variable of an intrinsic type
    integer, intent(in) :: s
    logical :: answer
    answer = node(s)%kind == r_assignment_stmt
    if (.not. answer) then
      call complain(node(s)%token, 'atomic needs an assignment here')
      return
    end if
    answer = is_scalar(node(s)%child)
    if (.not. answer .and. .not. is_unknown(node(s)%child)) &
      call complain(node(s)%token, 'has to set one variable of an intrinsic type')
  end function is_assignment

  function is_scalar(e) result(answer)
    integer, intent(in) :: e
    logical :: answer
    integer :: base
    answer = is_unknown(e)
    if (answer) return
    if (node(e)%kind == e_parentheses .or. node(e)%rank /= 0) return
    if (node(e)%kind == e_name) then                 ! associate (a => 1)
      if (.not. symbol(node(e)%symbol)%is_associated .and. .not. is_variable(e) .and. .not. is_index_name(e)) return
    else if (.not. is_variable(e)) then
      return
    end if
    base = types(node(e)%type)%base
    answer = base == b_integer .or. base == b_real .or. base == b_complex .or. base == b_logical
  end function is_scalar

  subroutine check_target(s)
    integer, intent(in) :: s
    if (has_attribute(node(s)%child, .false.)) call complain(node(s)%token, 'the variable cannot be allocatable')
  end subroutine check_target

  !> x = x + e, x = e + x or x = max (x, e, f). x + e - f is the same as x + (e - f), but x - e + f is not x - (e + f)
  subroutine check_update(s)
    integer, intent(in) :: s
    integer :: x, e, left, right, t, lower
    call check_target(s)
    x = node(s)%child
    e = value_of(s)
    t = node(s)%token
    if (is_unknown(e)) return
    if (node(x)%kind == e_element .and. .not. contains_variable(e, x)) then
      if (contains_variable(e, node(x)%child)) return            ! a(i) = a(j) + 1, where i can be j
    end if
    if (node(e)%kind == e_intrinsic) then
      call check_intrinsic(s, x, e)
      return
    end if
    if (node(e)%kind /= e_binary) then
      call complain(t, 'the new value needs an operator')
      return
    end if
    if (level_of(e) == 0) then
      call complain(t, 'the operator has to be +, -, *, /, .and., .or., .eqv. or .neqv.')
      return
    end if
    left = node(e)%child
    right = node(left)%next
    if (is_same(right, x)) then
      if (contains_variable(left, x)) call complain(t, 'the variable can stand only once in its new value')
      return
    end if
    lower = e
    do
      right = node(node(lower)%child)%next
      if (contains_variable(right, x)) then
        call complain(t, 'the variable has to stand at the beginning or at the end of its new value, and only once')
        return
      end if
      left = node(lower)%child
      if (is_same(left, x)) exit
      if (level_of(left) /= level_of(e)) then
        call complain(t, 'the variable has to stand at the beginning or at the end of its new value')
        return
      end if
      lower = left
    end do
    if (lower /= e .and. (operator_at((node(lower)%token)) == op_subtract .or. operator_at((node(lower)%token)) == op_divide)) &
      call complain(t, 'the operators behind the first one have to belong to one value')
  end subroutine check_update

  function level_of(e) result(level)                 ! of an operator that atomic can have. 0: none
    integer, intent(in) :: e
    integer :: level
    level = 0
    if (node(e)%kind /= e_binary) return
    level = operator_at((node(e)%token))
    if (level == op_subtract) level = op_add
    if (level == op_divide) level = op_multiply
    if (level == op_different) level = op_equivalent
    if (level /= op_add .and. level /= op_multiply .and. level /= op_and .and. level /= op_or .and. &
        level /= op_equivalent) level = 0
  end function level_of

  function is_call_of(e, list) result(answer)        ! of one of these intrinsic functions
    integer, intent(in) :: e
    character(len=*), intent(in) :: list
    logical :: answer
    answer = node(e)%kind == e_intrinsic
    if (answer) answer = is_name_in((token(node(node(e)%child)%token)%value), list)
  end function is_call_of

  subroutine check_intrinsic(s, x, e)
    integer, intent(in) :: s, x, e
    integer :: a, value, others, literals, position, count
    logical :: is_found
    is_found = is_call_of(e, 'max min iand ior ieor ')
    if (accepts_all .and. .not. is_found) is_found = is_call_of(e, 'and or xor ')
    if (.not. is_found) then
      call complain(node(s)%token, 'the function has to be max, min, iand, ior or ieor')
      return
    end if
    is_found = .false.
    others = 0
    literals = 0
    count = 0
    position = 0
    a = node(node(e)%child)%next
    do while (a > 0)
      count = count + 1
      if (node(a)%kind == e_literal) literals = literals + 1
      value = a
      if (node(a)%kind == e_intrinsic) then          ! converted, as in max(1, 2.0)
        if (node(node(node(a)%child)%next)%token == node(a)%token) value = node(node(a)%child)%next
      end if
      if (is_same(value, x) .and. .not. is_found) then
        is_found = .true.
        position = count
      else if (contains_variable(a, x)) then
        others = others + 1
      end if
      a = node(a)%next
    end do
    if (.not. is_found .or. others > 0) call complain(node(s)%token, 'the variable has to be exactly one of the arguments')
    if (position > 1 .and. position < count .and. literals < count - 1) &
      call object_to(node(s)%token, 'the variable has to be the first or the last argument')
  end subroutine check_intrinsic

  recursive function is_same(a, b) result(answer)    ! two expressions
    integer, intent(in) :: a, b
    logical :: answer
    integer :: i, k
    answer = node(a)%kind == node(b)%kind .and. node(a)%symbol == node(b)%symbol .and. &
             token(node(a)%token)%value == token(node(b)%token)%value
    if (answer .and. node(a)%kind == e_literal) answer = is_same_token(node(a)%token, node(b)%token)
    i = node(a)%child
    k = node(b)%child
    do while (i > 0 .and. k > 0 .and. answer)
      answer = is_same(i, k)
      i = node(i)%next
      k = node(k)%next
    end do
    if (i > 0 .or. k > 0) answer = .false.
  end function is_same

  recursive function contains_variable(e, x) result(answer)      ! not as an index of an array
    integer, intent(in) :: e, x
    logical :: answer
    integer :: child
    answer = is_same(e, x)
    if (node(e)%kind == e_element .and. .not. answer) answer = is_same(node(e)%child, x)
    if (answer .or. node(e)%kind == e_element .or. node(e)%kind == e_empty .or. node(e)%kind == e_name) return
    child = node(e)%child
    if (node(e)%kind == e_call .or. node(e)%kind == e_intrinsic) child = node(child)%next
    do while (child > 0 .and. .not. answer)
      answer = contains_variable(child, x)
      child = node(child)%next
    end do
  end function contains_variable

  !> if (x == e) x = d, also as a construct, whose else gives the present value to a variable. x: the variable of a capture, 0: none
  subroutine check_comparison(s, x)
    integer, intent(in) :: s, x
    integer :: condition, body, left, t, operator
    t = node(s)%token
    if (node(s)%kind == r_if_stmt) then
      condition = node(s)%child
      body = node(condition)%next
    else if (node(s)%kind == r_if_construct) then
      condition = node(child_of_kind(s, r_if_then_stmt))%last
      body = child_of_kind(s, r_block)
      if (body > 0) body = node(body)%child
      if (body == 0) then
        call complain(t, 'compare needs an assignment in the construct if')
        return
      end if
      if (node(body)%next > 0) call complain(node(node(body)%next)%token, 'compare needs one assignment here')
    else
      call complain(t, 'compare needs an if')
      return
    end if
    if (.not. is_assignment(body)) return
    call check_target(body)
    if (is_unknown(condition)) return
    operator = 0
    if (node(condition)%kind == e_binary) operator = operator_at((node(condition)%token))
    if (operator /= op_equal .and. operator /= op_equivalent) then
      call complain(t, 'compare needs a condition with == or .eqv.')
      return
    end if
    left = node(condition)%child
    if (.not. is_same(left, node(body)%child)) then
      call complain(t, 'the variable has to stand at the left in the condition')
    else if (contains_variable(value_of(body), left)) then
      call object_to(node(body)%token, 'the value depends on the variable')
    else if (x > 0) then
      if (.not. is_same(left, x)) call complain(t, 'the other assignment has to read this variable')
    end if
  end subroutine check_comparison

  subroutine check_capture(s, second, compares)      ! v = x and what changes x, one behind the other
    integer, intent(in) :: s, second
    logical, intent(in) :: compares
    integer :: other
    if (second == 0) then
      call check_only_one(s)
      return
    end if
    if (node(second)%next > 0) call complain(node(node(second)%next)%token, 'capture has two assignments')
    if (compares) then
      other = s
      if (node(s)%kind == r_assignment_stmt) other = second
      if (other == s) then
        if (.not. is_assignment(second)) return
        call check_comparison(s, value_of(second))
      else
        if (.not. is_assignment(s)) return
        call check_comparison(second, value_of(s))
      end if
      return
    end if
    if (.not. is_assignment(s)) return
    if (.not. is_assignment(second)) return
    if (is_scalar(value_of(s)) .and. is_same(value_of(s), node(second)%child)) then
      call check_change(second)
    else if (is_scalar(value_of(second)) .and. is_same(value_of(second), node(s)%child)) then
      call check_change(s)
    else if (is_scalar(value_of(s))) then
      call complain(node(s)%token, 'one assignment has to read the variable that the other one changes')
    else
      call complain(node(second)%token, 'one assignment has to read the variable that the other one changes')
    end if
  end subroutine check_capture

  subroutine check_change(s)                         ! a new value from the old one or from something else
    integer, intent(in) :: s
    if (contains_variable(value_of(s), node(s)%child)) then
      call check_update(s)
    else
      call check_target(s)
    end if
  end subroutine check_change

  subroutine check_only_one(s)                       ! if (x == e) then; x = d; else; v = x; end if
    integer, intent(in) :: s
    integer :: other
    call check_comparison(s, 0)
    if (node(s)%kind /= r_if_construct) return
    other = child_of_kind(s, r_else_stmt)
    if (other > 0) other = node(other)%next
    if (other == 0) return
    if (node(other)%kind == r_end_if_stmt) return
    other = node(other)%child
    if (.not. is_assignment(other)) return
    if (.not. is_same(value_of(other), node(node(child_of_kind(s, r_block))%child)%child)) &
      call complain(node(other)%token, 'has to read the variable that the other assignment changes')
  end subroutine check_only_one

  ! ------ target

  subroutine check_teams(n)                          ! teams in the construct target n is the only statement there
    integer, intent(in) :: n
    integer :: s, part, teams, depth
    s = child_of_kind(n, r_block)
    if (s > 0) s = node(s)%child
    teams = 0
    depth = 0
    call find_teams(s, teams, depth)
    if (teams == 0) return
    s = only_statement(s)
    if (s > 0) then
      if (node(s)%kind == r_block_construct) then
        part = child_of_kind(s, r_block_specification_part)
        if (part > 0) part = node(part)%child
        s = child_of_kind(s, r_block)
        if (s > 0) s = only_statement((node(s)%child))
        if (part > 0) s = 0
      end if
    end if
    if (s > 0) then
      if (is_teams(s)) return
    end if
    if (depth > 1 .or. is_choice_with_teams(node(teams)%token)) teams = n
    call complain(node(teams)%token, 'teams has to be the only statement in target')
  end subroutine check_teams

  function only_statement(first) result(s)           ! 0: none or several
    integer, intent(in) :: first
    integer :: s, n
    s = 0
    n = first
    do while (n > 0)
      if (.not. is_silent(n)) then
        if (s > 0) then
          s = 0
          return
        end if
        s = n
      end if
      n = node(n)%next
    end do
  end function only_statement

  function is_silent(s) result(answer)               ! nothing and error
    integer, intent(in) :: s
    logical :: answer
    answer = node(s)%kind == r_directive_construct
    if (answer) answer = is_word(node(s)%token + 1, 'nothing') .or. is_word(node(s)%token + 1, 'error')
  end function is_silent

  function is_teams(s) result(answer)
    integer, intent(in) :: s
    logical :: answer
    answer = node(s)%kind == r_directive_construct
    if (answer) answer = is_word(node(s)%token + 1, 'teams') .or. is_choice_with_teams(node(s)%token)       ! for another device
  end function is_teams

  recursive subroutine find_teams(first, teams, depth)           ! the first one, 0: none. depth: of the constructs around it
    integer, intent(in) :: first
    integer, intent(inout) :: teams, depth
    integer :: s
    s = first
    do while (s > 0 .and. teams == 0)
      if (is_teams(s)) then
        teams = s
      else if (node(s)%kind < e_name .and. node(s)%kind > 0) then
        call find_teams((node(s)%child), teams, depth)
        if (teams > 0 .and. node(s)%kind /= r_block) depth = depth + 1
      end if
      s = node(s)%next
    end do
  end subroutine find_teams

  ! ------ workshare

  recursive subroutine check_workshare(first)        ! these statements
    integer, intent(in) :: first
    integer :: s
    s = first
    do while (s > 0)
      select case (node(s)%kind)
      case (r_block, r_block_construct, r_where_construct, r_forall_construct)
        call check_workshare((node(s)%child))
      case (r_block_stmt, r_end_block_stmt, r_end_where_stmt, r_end_forall_stmt, r_elsewhere_stmt, r_specification_part, &
            r_block_specification_part)
      case (r_assignment_stmt)
        if (node(s)%symbol > 0) call complain(node(s)%token, 'workshare needs an assignment of the language')
        call check_functions(s)
      case (r_where_stmt, r_forall_stmt)
        call check_functions((node(s)%child))
        call check_workshare((node(node(s)%child)%next))
      case (r_where_construct_stmt, r_masked_elsewhere_stmt, r_forall_construct_stmt)
        call check_functions(s)
      case (r_directive_construct)
        if (node(s)%type == d_atomic .or. node(s)%type == d_critical) call check_workshare(child_of_kind(s, r_block))
      case default
        if (node(s)%kind > 0 .and. node(s)%kind < e_name) call complain(node(s)%token, 'not possible in workshare')
      end select
      s = node(s)%next
    end do
  end subroutine check_workshare

  recursive subroutine check_functions(n)            ! in all expressions of a statement
    integer, intent(in) :: n
    integer :: child, s
    if (node(n)%kind == e_call) then
      s = node(n)%symbol
      if (s > 0) then
        if (.not. symbol(s)%is_elemental) &
          call complain(node(node(n)%child)%token, 'workshare needs functions of the language or elemental ones')
      end if
    end if
    child = node(n)%child
    do while (child > 0)
      call check_functions(child)
      child = node(child)%next
    end do
  end subroutine check_functions

end module body_rules
