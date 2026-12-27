! What comments say about a procedure, for programs that check it: !$fo require(n > 0). Safe Fortran of the standard defines the directives.
! The expressions are read behind the program, with the names of the procedure around them. The compiler does not need them.
module contracts
  use fortran_tokens, only: source_text, spelling, token, tokens, read_more_tokens, k_name
  use names, only: enter_text
  use messages, only: reject, reject_name
  use tree, only: node, nodes, e_name
  use expressions, only: read_expression, is_symbol
  use rule_numbers, only: r_main_program, r_function_subprogram, r_subroutine_subprogram, r_separate_module_subprogram, &
                          r_interface_body
  use expression_types, only: find_types, need_scalar
  use symbols, only: symbol, scope, global_scope, resume_scope, leave_scope, b_logical, symbols_used, s_variable
  implicit none
  private
  public :: contract_record, contract, contract_count, find_contracts, c_require, c_ensure, c_invariant, c_assume, c_must_use

  integer, parameter :: c_require = 1                ! true at every call
  integer, parameter :: c_ensure = 2                 ! true at every return
  integer, parameter :: c_invariant = 3              ! true here in every round of a loop
  integer, parameter :: c_assume = 4                 ! true here, without proof
  integer, parameter :: c_must_use = 5               ! the caller has to look at this argument

  type :: contract_record
    integer :: kind
    integer :: expression                            ! node
    integer :: procedure                             ! symbol of the procedure or program around it
    integer :: behind                                ! token of the program behind the comment
  end type contract_record
  type(contract_record), allocatable :: contract(:)
  integer :: contract_count
  integer :: w_kind(5)                               ! their words

contains

  subroutine find_contracts()                        ! after find_meaning
    integer :: i, last, own_tokens, t
    call enter_text(spelling, 'require', w_kind(c_require))
    call enter_text(spelling, 'ensure', w_kind(c_ensure))
    call enter_text(spelling, 'invariant', w_kind(c_invariant))
    call enter_text(spelling, 'assume', w_kind(c_assume))
    call enter_text(spelling, 'must_use', w_kind(c_must_use))
    allocate (contract(100))
    contract_count = 0
    own_tokens = tokens
    t = 1
    i = 1
    do while (i <= source_text%length)
      last = i
      do while (source_text%c(last) /= achar(10))
        last = last + 1
      end do
      do while (source_text%c(i) == ' ')
        i = i + 1
      end do
      if (is_directive(i)) then
        do while (t < own_tokens .and. token(t)%place < i)
          t = t + 1
        end do
        call read_contract(i + 5, last, t)
      end if
      i = last + 1
    end do
  end subroutine find_contracts

  function is_directive(i) result(answer)            ! !$fo and a blank
    integer, intent(in) :: i
    logical :: answer
    answer = .false.
    if (i + 5 > source_text%length) return
    if (source_text%c(i) /= '!' .or. source_text%c(i + 1) /= '$') return
    if (source_text%c(i + 2) /= 'f' .and. source_text%c(i + 2) /= 'F') return
    answer = (source_text%c(i + 3) == 'o' .or. source_text%c(i + 3) == 'O') .and. source_text%c(i + 4) == ' '
  end function is_directive

  subroutine read_contract(first, last, behind)
    integer, intent(in) :: first, last               ! places
    integer, intent(in) :: behind                    ! token
    integer :: t, next, kind, i, expression, unit
    t = tokens + 1
    call read_more_tokens(source_text, first, last)
    if (tokens < t) return                           ! left out after an earlier mistake
    kind = 0
    do i = 1, 5
      if (token(t)%kind == k_name .and. token(t)%value == w_kind(i)) kind = i
    end do
    if (kind == 0) return                            ! another directive
    if (.not. is_symbol(t + 1, '(', ' ')) call reject(t + 1, 'needs an expression in brackets')
    unit = unit_around(behind)
    if (unit == 0) call reject(t, 'stands in no procedure')
    t = t + 1                                        ! the bracket or comma in front of the next expression
    do while (.not. is_symbol(t, ')', ' '))
      expression = nodes + 1
      call read_expression(t + 1, next)
      if (next == 0) call reject(t + 1, 'needs an expression in brackets')
      if (.not. is_symbol(next, ')', ' ') .and. (kind /= c_must_use .or. .not. is_symbol(next, ',', ' '))) &
        call reject(next, 'does not fit from here')
      t = next
      call find_meaning_of(expression, kind, unit)
      if (contract_count == size(contract)) call add_room()
      contract_count = contract_count + 1
      contract(contract_count)%kind = kind
      contract(contract_count)%expression = expression
      contract(contract_count)%procedure = node(unit)%symbol
      contract(contract_count)%behind = behind
    end do
  end subroutine read_contract

  subroutine add_room()
    type(contract_record), allocatable :: larger(:)
    integer :: i
    allocate (larger(2*contract_count))
    do i = 1, contract_count
      larger(i) = contract(i)
    end do
    call move_alloc(larger, contract)
  end subroutine add_room

  function unit_around(t) result(unit)               ! the innermost one with this token, 0: none
    integer, intent(in) :: t
    integer :: unit, n
    unit = 0
    do n = 1, nodes
      select case (node(n)%kind)
      case (r_main_program, r_function_subprogram, r_subroutine_subprogram, r_separate_module_subprogram, r_interface_body)
        if (node(n)%symbol == 0 .or. node(n)%token > t .or. node(n)%behind <= t) cycle       ! 0: the parser has gone back
        if (unit == 0) then
          unit = n
        else if (node(n)%token > node(unit)%token) then
          unit = n
        end if
      end select
    end do
  end function unit_around

  subroutine find_meaning_of(expression, kind, unit)
    integer, intent(in) :: expression, kind, unit
    integer :: scopes, inner, known, s
    inner = symbol(node(unit)%symbol)%inner
    call enter_scopes(inner, scopes)
    known = symbols_used
    call find_types(expression)
    do s = known + 1, symbols_used                   ! implicit typing would make a variable of a wrong name
      if (symbol(s)%kind == s_variable) call reject_name(symbol(s)%token, 'is no name of the program')
    end do
    if (kind == c_must_use) then
      if (node(expression)%kind /= e_name) call reject(node(expression)%token, 'needs the name of an argument')
      if (symbol(node(expression)%symbol)%argument == 0) call reject(node(expression)%token, 'needs the name of an argument')
    else
      call need_scalar(expression, b_logical)
    end if
    do while (scopes > 0)
      call leave_scope()
      scopes = scopes - 1
    end do
  end subroutine find_meaning_of

  recursive subroutine enter_scopes(s, scopes)       ! s and those around it
    integer, intent(in) :: s
    integer, intent(out) :: scopes
    scopes = 0
    if (s == global_scope) return
    call enter_scopes(scope(s)%outer, scopes)
    call resume_scope(s)
    scopes = scopes + 1
  end subroutine enter_scopes

end module contracts
