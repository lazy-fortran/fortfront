! Expressions and variables (J3/24-007, clauses 9.4 and 10.1). a(i) may be an array element, a substring, a function call or a value of a
! derived type. The names decide this later.
module expressions
  use languages, only: all_languages, with_alternate, with_array_section, with_boz, with_bracket, &
                       with_choice, with_complex, with_defined_operator, with_dotted_relation, with_equivalence, &
                       with_hollerith, with_image, with_instance, with_join, with_keyword, with_kind, with_logic, with_member, &
                       with_old_bracket, with_passing, with_power, with_quote, with_real, with_relation, with_substring, with_text
  use fortran_tokens, only: source_text, token, spelling, symbol_code, k_name, k_integer, k_real, k_text, k_boz, k_symbol, &
                            k_dotted, k_hollerith, k_end
  use names, only: enter_text
  use tree, only: syntax_node, node, nodes, new_node, e_name, e_literal, e_unary, e_binary, e_member, e_arguments, e_section, &
                  e_empty, e_named, e_constructor, e_typed, e_implied_do, e_complex, e_choice, e_images, e_alternate, &
                      e_parentheses, &
                  e_passed_value, e_instance
  implicit none
  private
  public :: open_expressions, read_expression, read_primary, is_symbol, operator_at, w_not, w_true
  public :: op_power, op_multiply, op_divide, op_add, op_subtract, op_join, op_equal, op_not_equal, op_less, op_less_equal, &
            op_greater, op_greater_equal, op_and, op_or, op_equivalent, op_different, op_defined

  integer, parameter :: op_power = 1, op_multiply = 2, op_divide = 3, op_add = 4, op_subtract = 5, op_join = 6
  integer, parameter :: op_equal = 7, op_not_equal = 8, op_less = 9, op_less_equal = 10, op_greater = 11, op_greater_equal = 12
  integer, parameter :: op_and = 13, op_or = 14, op_equivalent = 15, op_different = 16, op_defined = 17
  integer, parameter :: operator_strength(op_defined) = [11, 10, 10, 9, 9, 8, 7, 7, 7, 7, 7, 7, 5, 4, 3, 3, 1]     ! table 10.1

  ! What a language needs for the operator
  integer, parameter :: operator_languages(op_defined) = [with_power, all_languages, all_languages, all_languages, all_languages, &
    with_join, with_dotted_relation, with_dotted_relation, with_dotted_relation, with_dotted_relation, with_dotted_relation, &
    with_dotted_relation, with_logic, with_logic, with_equivalence, with_equivalence, with_defined_operator]
  integer :: chosen                                  ! language

  integer :: w_val, w_ref, w_loc, w_nil
  integer :: w_not, w_and, w_or, w_eqv, w_neqv, w_eq, w_ne, w_lt, w_le, w_gt, w_ge, w_true, w_false

contains

  subroutine open_expressions(language)
    integer, intent(in) :: language
    chosen = language
    call enter_text(spelling, 'val', w_val)
    call enter_text(spelling, 'ref', w_ref)
    call enter_text(spelling, 'loc', w_loc)
    call enter_text(spelling, 'nil', w_nil)
    call enter_text(spelling, 'not', w_not)
    call enter_text(spelling, 'and', w_and)
    call enter_text(spelling, 'or', w_or)
    call enter_text(spelling, 'eqv', w_eqv)
    call enter_text(spelling, 'neqv', w_neqv)
    call enter_text(spelling, 'eq', w_eq)
    call enter_text(spelling, 'ne', w_ne)
    call enter_text(spelling, 'lt', w_lt)
    call enter_text(spelling, 'le', w_le)
    call enter_text(spelling, 'gt', w_gt)
    call enter_text(spelling, 'ge', w_ge)
    call enter_text(spelling, 'true', w_true)
    call enter_text(spelling, 'false', w_false)
  end subroutine open_expressions

  function has(feature) result(r)                    ! one of with_... in languages.f90
    integer, intent(in) :: feature
    logical :: r
    r = iand(feature, chosen) /= 0
  end function has

  function is_symbol(at, a, b) result(r)
    integer, intent(in) :: at
    character(len=1), intent(in) :: a, b
    logical :: r
    r = token(at)%kind == k_symbol .and. token(at)%value == symbol_code(a, b)
  end function is_symbol

  function operator_at(at) result(r)                 ! between two values, 0 if the token is none
    integer, intent(in) :: at
    integer :: r, v
    r = 0
    v = token(at)%value
    if (token(at)%kind == k_symbol) then
      if (v == symbol_code('*', '*')) r = op_power
      if (v == symbol_code('*', ' ')) r = op_multiply
      if (v == symbol_code('/', ' ')) r = op_divide
      if (v == symbol_code('+', ' ')) r = op_add
      if (v == symbol_code('-', ' ')) r = op_subtract
      if (v == symbol_code('/', '/')) r = op_join
      if (v == symbol_code('=', '=')) r = op_equal
      if (v == symbol_code('/', '=')) r = op_not_equal
      if (v == symbol_code('<', ' ')) r = op_less
      if (v == symbol_code('<', '=')) r = op_less_equal
      if (v == symbol_code('>', ' ')) r = op_greater
      if (v == symbol_code('>', '=')) r = op_greater_equal
    else if (token(at)%kind == k_dotted) then
      r = op_defined
      if (v == w_eq) r = op_equal
      if (v == w_ne) r = op_not_equal
      if (v == w_lt) r = op_less
      if (v == w_le) r = op_less_equal
      if (v == w_gt) r = op_greater
      if (v == w_ge) r = op_greater_equal
      if (v == w_and) r = op_and
      if (v == w_or) r = op_or
      if (v == w_eqv) r = op_equivalent
      if (v == w_neqv) r = op_different
      if (v == w_not .or. v == w_true .or. v == w_false) r = 0
    end if
  end function operator_at

  function strength(at) result(r)                    ! of the operator, 0 if there is none
    integer, intent(in) :: at
    integer :: r, op
    r = 0
    op = operator_at(at)
    if (op == 0) return
    if (.not. has(operator_languages(op))) return
    if (op >= op_equal .and. op <= op_greater_equal .and. token(at)%kind == k_symbol .and. .not. has(with_relation)) return
    r = operator_strength(op)
  end function strength

  subroutine add_child(parent, child)
    integer, intent(in) :: parent, child
    if (node(parent)%last == 0) then
      node(parent)%child = child
    else
      node(node(parent)%last)%next = child
    end if
    node(parent)%last = child
  end subroutine add_child

  ! The first node belongs to the caller, who takes nodes + 1 as the result. A node that gets a new parent is therefore moved behind it.
  subroutine put_above(n, kind, at)
    integer, intent(in) :: n, kind, at
    integer :: copy
    call new_node(0, at, copy)
    node(copy) = node(n)
    node(copy)%next = 0
    node(n)%kind = kind
    node(n)%token = at
    node(n)%child = copy
    node(n)%last = copy
  end subroutine put_above

  recursive subroutine read_expression(at, behind)
    integer, intent(in) :: at
    integer, intent(out) :: behind
    call read_level(at, 1, behind)
  end subroutine read_expression

  recursive subroutine read_level(at, lowest, behind)            ! operators that bind at least as strongly as lowest
    integer, intent(in) :: at, lowest
    integer, intent(out) :: behind
    integer :: n, right, s, here, next
    n = nodes + 1
    if (is_symbol(at, '+', ' ') .or. is_symbol(at, '-', ' ')) then
      call read_unary(at, 10, behind)
    else if (token(at)%kind == k_dotted) then
      behind = 0
      if (.not. has(with_logic)) return
      if (token(at)%value == w_not) then
        call read_unary(at, 6, behind)
      else if (token(at)%value == w_true .or. token(at)%value == w_false) then
        call read_primary(at, behind)
      else if (has(with_defined_operator)) then
        call read_unary(at, 12, behind)
      end if
    else
      call read_primary(at, behind)
    end if
    do while (behind > 0)
      s = strength(behind)
      if (s < lowest .or. s == 0) return
      here = behind
      right = nodes + 1
      if (s == 11) then                              ! a**b**c = a**(b**c)
        call read_level(here + 1, s, next)
      else
        call read_level(here + 1, s + 1, next)
      end if
      if (next == 0) return                          ! data a / 1 /: the value ends in front of the operator
      call put_above(n, e_binary, here)
      call add_child(n, right)
      node(n)%behind = next
      behind = next
      if (s == 7) then                               ! a == b == c is not allowed
        if (strength(behind) == 7) behind = 0
      end if
    end do
  end subroutine read_level

  recursive subroutine read_unary(at, lowest, behind)
    integer, intent(in) :: at, lowest
    integer, intent(out) :: behind
    integer :: n, child
    call new_node(e_unary, at, n)
    child = nodes + 1
    call read_level(at + 1, lowest, behind)
    if (behind == 0) return
    call add_child(n, child)
    node(n)%behind = behind
  end subroutine read_unary

  recursive subroutine read_primary(at, behind)
    integer, intent(in) :: at
    integer, intent(out) :: behind
    integer :: n
    behind = 0
    n = nodes + 1
    select case (token(at)%kind)
    case (k_name)
      call new_node(e_name, at, n)
      behind = at + 1
      if (is_symbol(behind, '{', '{') .and. has(with_instance)) then
        node(n)%kind = e_instance
        behind = closing_brace(behind) + 1
        node(n)%behind = behind
      end if
      call read_parts(n, behind)
    case (k_integer, k_real, k_boz, k_text, k_hollerith)
      if (.not. has_literal(at)) return
      call new_node(e_literal, at, n)
      behind = at + 1
      if (token(at)%kind == k_text) call read_parts(n, behind)
    case (k_dotted)
      if (token(at)%value /= w_true .and. token(at)%value /= w_false) return
      if (token(at)%suffix > 0 .and. .not. has(with_kind)) return
      call new_node(e_literal, at, n)
      behind = at + 1
    case (k_symbol)
      if (is_symbol(at, '(', ' ')) then
        call read_parentheses(at, behind)
      else if (is_symbol(at, '{', ' ')) then
        call read_constructor(at, behind)
        if (behind > 0) call read_parts(n, behind)
      else if (is_symbol(at, '%', ' ') .and. has(with_passing)) then
        call read_passing(at, behind)
      end if
    end select
  end subroutine read_primary

  function closing_brace(first) result(t)            ! name{...}: what stands in the braces is read with the meaning
    integer, intent(in) :: first
    integer :: t, depth
    depth = 1
    t = first
    do while (depth > 0 .and. token(t)%kind /= k_end)
      t = t + 1
      if (is_symbol(t, '{', '{')) depth = depth + 1
      if (is_symbol(t, '}', '}')) depth = depth - 1
    end do
  end function closing_brace

  recursive subroutine read_passing(at, behind)      ! %val(a), %ref(a), %loc(a)
    integer, intent(in) :: at
    integer, intent(out) :: behind
    integer :: n, child
    behind = 0
    if (token(at + 1)%kind /= k_name) return
    if (token(at + 1)%value == w_loc) then           ! the function loc
      call read_primary(at + 1, behind)
    else if (token(at + 1)%value == w_ref) then      ! as every argument
      call read_primary(at + 2, behind)
    else if (token(at + 1)%value == w_val) then
      call new_node(e_passed_value, at, n)
      child = nodes + 1
      call read_primary(at + 2, behind)
      if (behind == 0) return
      call add_child(n, child)
      node(n)%behind = behind
    end if
  end subroutine read_passing

  function has_literal(at) result(r)                 ! whether the language has this form of a constant
    integer, intent(in) :: at
    logical :: r
    r = token(at)%suffix == 0 .or. has(with_kind)
    select case (token(at)%kind)
    case (k_real)
      r = r .and. has(with_real)
    case (k_boz)
      r = r .and. has(with_boz)
    case (k_hollerith)
      r = has(with_hollerith)
    case (k_text)
      r = r .and. has(with_text)
      if (source_text%c(token(at)%place) == '"') r = r .and. has(with_quote)
    end select
  end function has_literal

  recursive subroutine read_parts(n, behind)         ! %name (...) [...]
    integer, intent(in) :: n
    integer, intent(inout) :: behind
    integer :: child, next
    do
      if (is_symbol(behind, '%', ' ')) then
        if (token(behind + 1)%kind /= k_name .or. .not. has(with_member)) return
        call put_above(n, e_member, behind)
        call new_node(e_name, behind + 1, child)
        call add_child(n, child)
        behind = behind + 2
      else if (is_symbol(behind, '(', ' ')) then
        call read_list(n, e_arguments, behind, symbol_code(')', ' '), next)
        if (next == 0) return
        behind = next
      else if (is_symbol(behind, '{', ' ') .and. node(n)%kind /= e_literal .and. has(with_image)) then
        call read_list(n, e_images, behind, symbol_code('}', ' '), next)
        if (next == 0) return
        behind = next
      else
        exit
      end if
      node(n)%behind = behind
    end do
  end subroutine read_parts

  recursive subroutine read_list(n, kind, at, closing, behind)   ! arguments and indices
    integer, intent(in) :: n, kind, at, closing
    integer, intent(out) :: behind
    integer :: here, child, next, saved
    type(syntax_node) :: old
    saved = nodes
    old = node(n)
    call put_above(n, kind, at)
    here = at + 1
    behind = 0
    if (token(here)%kind == k_symbol .and. token(here)%value == closing) then
      behind = here + 1
      return
    end if
    do
      child = nodes + 1
      call read_argument(here, next)
      if (next == 0) exit
      call add_child(n, child)
      if (token(next)%kind /= k_symbol) exit
      if (token(next)%value == closing) then
        behind = next + 1
        return
      end if
      if (token(next)%value /= symbol_code(',', ' ')) exit
      here = next + 1
    end do
    nodes = saved
    node(n) = old
  end subroutine read_list

  recursive subroutine read_argument(at, behind)
    integer, intent(in) :: at
    integer, intent(out) :: behind
    integer :: n, child
    behind = 0
    if (token(at)%kind == k_name .and. is_symbol(at + 1, '=', ' ')) then
      if (.not. has(with_keyword)) return
      call new_node(e_named, at, n)
      child = nodes + 1
      call read_argument(at + 2, behind)
      if (behind == 0) return
      call add_child(n, child)
      node(n)%behind = behind
      return
    else if (is_symbol(at, '*', ' ') .or. is_symbol(at, '@', ' ')) then
      if (is_symbol(at, '*', ' ') .and. .not. has(with_alternate)) return
      call new_node(e_alternate, at, n)
      if (token(at + 1)%kind == k_integer .or. token(at + 1)%kind == k_name .or. is_symbol(at + 1, '{', ' ')) then
        child = nodes + 1
        call read_primary(at + 1, behind)
        if (behind > 0) call add_child(n, child)
      else
        behind = at + 1
      end if
      return
    end if
    n = nodes + 1
    if (is_symbol(at, ':', ' ') .or. is_symbol(at, ':', ':')) then
      call new_node(e_empty, at, n)
      behind = at
    else
      call read_expression(at, behind)
      if (behind == 0) return
      if (.not. (is_symbol(behind, ':', ' ') .or. is_symbol(behind, ':', ':'))) return
    end if
    if (.not. (has(with_array_section) .or. (has(with_substring) .and. is_symbol(behind, ':', ' ')))) behind = 0
    if (behind == 0) return
    call put_above(n, e_section, at)
    if (is_symbol(behind, ':', ':')) then            ! a(::2)
      call new_node(e_empty, behind, child)
      call add_child(n, child)
      call read_bound(n, behind)
    else
      call read_bound(n, behind)
      if (behind == 0) return
      if (is_symbol(behind, ':', ' ') .and. has(with_array_section)) call read_bound(n, behind)
    end if
    if (behind > 0) node(n)%behind = behind
  end subroutine read_argument

  recursive subroutine read_bound(n, behind)         ! behind = place of the colon in front of it
    integer, intent(in) :: n
    integer, intent(inout) :: behind
    integer :: child, at
    at = behind + 1
    child = nodes + 1
    if (is_symbol(at, ',', ' ') .or. is_symbol(at, ')', ' ') .or. is_symbol(at, ':', ' ') .or. is_symbol(at, '}', ' ')) then
      call new_node(e_empty, at, child)
      behind = at
    else if (is_symbol(at, '*', ' ')) then           ! upper bound of an array of assumed size
      call new_node(e_alternate, at, child)
      behind = at + 1
    else
      call read_expression(at, behind)
      if (behind == 0) return
    end if
    call add_child(n, child)
  end subroutine read_bound

  recursive subroutine read_parentheses(at, behind)  ! (a), (1.0, 2.0), (a, b, i = 1, 3), (a ? b : c)
    integer, intent(in) :: at
    integer, intent(out) :: behind
    integer :: n, child, here, next, count
    behind = 0
    call new_node(e_parentheses, at, n)
    here = at + 1
    count = 0
    do
      if (token(here)%kind == k_name .and. is_symbol(here + 1, '=', ' ') .and. count > 0) then
        call read_control(n, here, next)
        if (next == 0) return
        node(n)%kind = e_implied_do
        exit
      end if
      if (count > 0 .and. has(with_bracket)) then    ! integer :: i = 1, 3
        call find_type_end(here, next)
        if (next > 0) then
          call new_node(e_typed, here, child)
          node(child)%behind = next
          call add_child(n, child)
          here = next + 1
          if (token(here)%kind /= k_name .or. .not. is_symbol(here + 1, '=', ' ')) return
          cycle
        end if
      end if
      child = nodes + 1
      call read_expression(here, next)
      if (next == 0) return
      call add_child(n, child)
      count = count + 1
      if (is_symbol(next, '?', ' ') .and. has(with_choice)) then
        node(n)%kind = e_choice
        call read_choice(n, next)
        if (next == 0) return
        exit
      end if
      if (.not. is_symbol(next, ',', ' ')) exit
      here = next + 1
    end do
    if (.not. is_symbol(next, ')', ' ')) return
    if (node(n)%kind == e_parentheses .and. count > 1) then
      if (count > 2 .or. .not. has(with_complex)) return
      node(n)%kind = e_complex
    end if
    behind = next + 1
    node(n)%behind = behind
  end subroutine read_parentheses

  recursive subroutine read_choice(n, behind)        ! behind = place of the ?
    integer, intent(in) :: n
    integer, intent(inout) :: behind
    integer :: child, count
    count = 0
    do
      child = nodes + 1
      if (token(behind + 1)%kind == k_dotted .and. token(behind + 1)%value == w_nil) then
        call new_node(e_empty, behind + 1, child)    ! the argument is absent
        behind = behind + 2
      else
        call read_expression(behind + 1, behind)
      end if
      if (behind == 0) return
      call add_child(n, child)
      count = count + 1
      if (is_symbol(behind, ')', ' ')) exit
      if (.not. (is_symbol(behind, ':', ' ') .or. is_symbol(behind, '?', ' '))) behind = 0
      if (behind == 0) return
    end do
    if (count < 2) behind = 0
  end subroutine read_choice

  recursive subroutine read_control(n, at, behind)   ! i = first, last, step
    integer, intent(in) :: n, at
    integer, intent(out) :: behind
    integer :: child, count
    call new_node(e_name, at, child)
    call add_child(n, child)
    behind = at + 1
    count = 0
    do
      child = nodes + 1
      call read_expression(behind + 1, behind)
      if (behind == 0) return
      call add_child(n, child)
      count = count + 1
      if (.not. is_symbol(behind, ',', ' ')) exit
    end do
    if (count < 2 .or. count > 3) behind = 0
  end subroutine read_control

  recursive subroutine read_constructor(at, behind)
    integer, intent(in) :: at
    integer, intent(out) :: behind
    integer :: n, child, here, next
    behind = 0
    if (token(at)%length == 1 .and. .not. has(with_bracket)) return
    if (token(at)%length == 2 .and. .not. has(with_old_bracket)) return
    call new_node(e_constructor, at, n)
    here = at + 1
    call find_type_end(here, next)
    if (next > 0 .and. has(with_bracket)) then       ! the type is read by the rules, later
      call new_node(e_typed, here, child)
      node(child)%behind = next
      call add_child(n, child)
      here = next + 1
    end if
    if (is_symbol(here, '}', ' ')) then
      behind = here + 1
      node(n)%behind = behind
      return
    end if
    do
      child = nodes + 1
      call read_argument(here, next)
      if (next == 0) return
      call add_child(n, child)
      if (.not. is_symbol(next, ',', ' ')) exit
      here = next + 1
    end do
    if (.not. is_symbol(next, '}', ' ') .or. token(next)%length /= token(at)%length) return
    behind = next + 1
    node(n)%behind = behind
  end subroutine read_constructor

  subroutine find_type_end(at, place)                ! the :: behind a type, 0 if there is none
    integer, intent(in) :: at
    integer, intent(out) :: place
    integer :: depth, t
    place = 0
    if (token(at)%kind /= k_name) return
    depth = 0
    t = at
    do while (token(t)%kind /= 9)
      if (is_symbol(t, '(', ' ')) depth = depth + 1
      if (is_symbol(t, ')', ' ')) depth = depth - 1
      if (depth == 0) then
        if (is_symbol(t, ':', ':')) then
          place = t
          return
        end if
        if (is_symbol(t, ',', ' ') .or. is_symbol(t, '}', ' ')) return
      end if
      t = t + 1
    end do
  end subroutine find_type_end

end module expressions
