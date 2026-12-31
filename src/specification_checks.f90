!> Bounds and lengths in declarations take their values when the procedure starts (F2023 10.1.11). So they cannot depend on local
!> variables, which have none yet, and the functions in them have to be pure.
module specification_checks
  use fortran_tokens, only: token, spelling, statement, statements, statement_of, k_name
  use names, only: enter_text
  use messages, only: accepts_all, complain, first_action, last_action, need_standard
  use tree, only: node, e_name, e_call, e_intrinsic, e_arguments, e_member
  use intrinsics, only: intrinsic, c_inquiry, i_present, i_len, i_shape, i_lbound, i_ubound, i_coshape, i_lcobound, i_ucobound
  use symbols, only: symbol, types, b_character, b_derived, entry, scope, is_procedure_kind, s_variable, s_module, &
      s_program, intent_out, &
                     a_explicit, unit_scope, global_scope
  use references, only: interface_of, is_for_procedure, is_unknown, n_len, n_kind
  use constant_values, only: is_constant_expression
  use generic_names, only: number_of_dummy
  implicit none
  private
  public :: check_specification, check_body_specifications, check_entry_order

contains

  subroutine check_specification(s)                  ! the bounds and the length of the variable s
    integer, intent(in) :: s
    integer :: owner
    if (symbol(s)%type == 0) return
    if (symbol(s)%length > 0 .and. types(symbol(s)%type)%base == b_character) then
      if (needs(symbol(s)%length, s, 0)) call complain(node(symbol(s)%length)%token, 'this length needs itself')
      call check_expression(symbol(s)%length, symbol(s)%scope)
      owner = scope(symbol(s)%scope)%owner
      if (owner > 0 .and. .not. scope(symbol(s)%scope)%is_block) then
        if ((symbol(owner)%kind == s_module .or. symbol(owner)%kind == s_program) .and. .not. is_unknown(symbol(s)%length)) then
          if (.not. is_constant_expression(symbol(s)%length)) &
            call complain(node(symbol(s)%length)%token, 'the length has to be constant outside of a procedure')
        end if
      end if
    end if
    if (symbol(s)%rank > 0 .and. symbol(s)%bounds > 0 .and. symbol(s)%shape == a_explicit) &
      call check_parts(symbol(s)%bounds, symbol(s)%scope)
  end subroutine check_specification

  !> implicit character(len(f)) (x) in a function f with the length len(x)
  recursive function needs(n, s, depth) result(answer)
    integer, intent(in) :: n, s, depth
    logical :: answer
    integer :: child, other
    answer = .false.
    if (n == 0 .or. depth > 20) return
    if (node(n)%kind == e_name .and. node(n)%symbol > 0) then
      other = node(n)%symbol
      if (is_procedure_kind(other) .and. symbol(other)%result > 0) other = symbol(other)%result
      if (symbol(other)%kind /= s_variable .or. symbol(other)%type <= 0) return
      answer = other == s
      if (.not. answer .and. types(symbol(other)%type)%base == b_character) answer = needs(symbol(other)%length, s, depth + 1)
      return
    end if
    child = node(n)%child
    do while (child > 0 .and. .not. answer)
      answer = needs(child, s, depth + 1)
      child = node(child)%next
    end do
  end function needs

  subroutine check_body_specifications(s)            ! of an interface body
    integer, intent(in) :: s
    integer :: e, d
    if (symbol(s)%inner == 0) return
    e = scope(symbol(s)%inner)%first
    do while (e > 0)
      d = entry(e)%symbol
      if (symbol(d)%scope == symbol(s)%inner .and. symbol(d)%kind == s_variable) call check_specification(d)
      e = entry(e)%next
    end do
  end subroutine check_body_specifications

  recursive subroutine check_parts(n, place)
    integer, intent(in) :: n, place
    integer :: child
    child = node(n)%child
    do while (child > 0)
      call check_expression(child, place)
      child = node(child)%next
    end do
  end subroutine check_parts

  recursive subroutine check_expression(n, place)    ! place: the scope of the declaration
    integer, intent(in) :: n, place
    integer :: s, child
    s = node(n)%symbol
    select case (node(n)%kind)
    case (e_name)
      if (s > 0) call check_name(n, s, place)
    case (e_intrinsic)
      if (asks_only(s)) then
        if (intrinsic(s)%rule == i_len) call refuse_optional(node(n)%child)
        child = node(node(n)%child)%next
        do while (child > 0)                         ! a variable is only asked for its shape. Expressions need values
          if (node(child)%kind == e_intrinsic .and. .not. accepts_all) call check_expression(child, place)
          if (node(child)%kind == e_call) call check_arguments_of(child, place)
          child = node(child)%next
        end do
        return
      end if
      call check_arguments_of(n, place)
    case (e_call)
      if (s > 0) call check_function(n, s)
      call check_arguments_of(n, place)
    case (e_arguments)                               ! not known
      return
    case (e_member)
      child = node(n)%child
      if (node(child)%type > 0 .and. node(child)%next > 0) then            ! text%len
        s = token(node(node(child)%next)%token)%value
        if (types(node(child)%type)%base /= b_derived .and. (s == n_len .or. s == n_kind)) return
      end if
      call check_expression(child, place)
    case default
      call check_parts(n, place)
    end select
  end subroutine check_expression

  subroutine refuse_optional(name)                   ! len(a), where only the caller knows the length
    integer, intent(in) :: name
    integer :: a, s
    a = node(name)%next
    if (a == 0) return
    if (node(a)%kind /= e_name) return
    s = node(a)%symbol
    if (s == 0) return
    if (symbol(s)%argument == 0 .or. .not. symbol(s)%is_optional .or. symbol(s)%type == 0) return
    if (types(symbol(s)%type)%length < 0) call complain(node(a)%token, 'an optional argument has not always a value')
  end subroutine refuse_optional

  function asks_only(i) result(answer)               ! an intrinsic function whose arguments need no value
    integer, intent(in) :: i
    logical :: answer
    integer :: number
    number = intrinsic(i)%rule
    answer = intrinsic(i)%class == c_inquiry .and. number /= i_present
    if (number == i_shape .or. number == i_lbound .or. number == i_ubound .or. number == i_coshape .or. number == i_lcobound .or. &
        number == i_ucobound) answer = .true.
  end function asks_only

  recursive subroutine check_arguments_of(n, place)            ! the first child is the name of the function or a%f
    integer, intent(in) :: n, place
    integer :: child
    child = node(n)%child
    if (child == 0) return
    child = node(child)%next
    do while (child > 0)
      call check_expression(child, place)
      child = node(child)%next
    end do
  end subroutine check_arguments_of

  subroutine check_name(n, s, place)
    integer, intent(in) :: n, s, place
    if (symbol(s)%kind /= s_variable .or. is_for_procedure(s)) return
    if (symbol(s)%argument > 0) then
      if (symbol(s)%is_optional) call complain(node(n)%token, 'an optional argument has not always a value')
      if (symbol(s)%intent == intent_out) call complain(node(n)%token, 'an argument with intent(out) has no value yet')
      if (scope(place)%owner > 0) then
        if (symbol(scope(place)%owner)%is_elemental) call need_standard(node(n)%token, 2008, 'no size in an elemental procedure')
      end if
      return
    end if
    if (symbol(s)%scope /= place .or. symbol(s)%common /= 0 .or. symbol(s)%is_fixed) return
    if (scope(place)%owner > 0) then
      if (symbol(scope(place)%owner)%kind == s_module) return    ! has its own message
    end if
    if (is_in_equivalence(s)) return
    call complain(node(n)%token, 'a local variable has no value yet')
  end subroutine check_name

  function is_in_equivalence(s) result(answer)       ! perhaps with a variable of a common block
    integer, intent(in) :: s
    logical :: answer
    integer :: k, t, first, w_equivalence, w_end
    answer = .false.
    call enter_text(spelling, 'equivalence', w_equivalence)
    call enter_text(spelling, 'end', w_end)
    first = symbol(scope(symbol(s)%scope)%owner)%token
    if (first == 0) return
    do k = statement_of(first) + 1, statements - 1
      t = statement(k)%first
      if (token(t)%kind /= k_name) cycle
      if (token(t)%value == w_end) return
      if (token(t)%value /= w_equivalence) cycle
      do t = t + 1, statement(k + 1)%first - 1
        if (token(t)%kind == k_name .and. token(t)%value == symbol(s)%name) answer = .true.
      end do
    end do
  end function is_in_equivalence

  subroutine check_function(n, s)
    integer, intent(in) :: n, s
    integer :: p, owner, t
    t = node(node(n)%child)%token
    p = interface_of(s)
    if (p == 0) return
    if (.not. is_procedure_kind(p)) return
    if (symbol(p)%argument == 0 .and. .not. symbol(p)%is_external .and. symbol(p)%scope /= global_scope) then
      owner = scope(symbol(p)%scope)%owner
      if (owner > 0) then
        if (symbol(owner)%kind /= s_module) call complain(t, 'no internal or statement function can stand in a declaration')
        if (symbol(owner)%kind /= s_module) return
      end if
    end if
    if (symbol(p)%arguments < 0 .and. symbol(p)%argument == 0) return        ! nobody knows whether it is pure
    if (.not. symbol(p)%is_pure) call complain(t, 'a function in a declaration has to be pure')
  end subroutine check_function

  !> The name s at t in the statements of a procedure. A dummy argument that only an entry statement has is not there in front of it,
  !> nor a variable whose size needs it (F2023 15.6.2.6)
  subroutine check_entry_order(s, t)
    integer, intent(in) :: s, t
    if (last_action == 0 .or. t < first_action .or. t > last_action) return
    if (symbol(s)%argument > 0) then
      call need_entry(s, t)
    else
      if (symbol(s)%bounds > 0) call check_entry_names(symbol(s)%bounds, symbol(s)%scope, t)
      if (symbol(s)%length > 0) call check_entry_names(symbol(s)%length, symbol(s)%scope, t)
    end if
  end subroutine check_entry_order

  recursive subroutine check_entry_names(n, place, t)
    integer, intent(in) :: n, place, t
    integer :: s, child
    s = node(n)%symbol
    if (node(n)%kind == e_name .and. s > 0) then
      if (symbol(s)%argument > 0 .and. symbol(s)%scope == place) call need_entry(s, t)
    end if
    child = node(n)%child
    do while (child > 0)
      call check_entry_names(child, place, t)
      child = node(child)%next
    end do
  end subroutine check_entry_names

  subroutine need_entry(s, t)
    integer, intent(in) :: s, t
    integer :: owner, k, i, w_entry
    owner = scope(symbol(s)%scope)%owner
    if (number_of_dummy(owner, symbol(s)%name) > 0) return
    call enter_text(spelling, 'entry', w_entry)
    do k = statement_of(symbol(owner)%token), statement_of(t)
      i = statement(k)%first
      if (token(i)%value /= w_entry .or. token(i)%kind /= k_name) cycle
      do i = i + 1, statement(k + 1)%first - 1
        if (token(i)%kind == k_name .and. token(i)%value == symbol(s)%name) return
      end do
    end do
    call complain(t, 'needs an argument that only comes with an entry statement below')
  end subroutine need_entry

end module specification_checks
