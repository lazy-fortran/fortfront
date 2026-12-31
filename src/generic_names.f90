!> Generic names, operators and the assignment: no call may fit two of their procedures (F2023 15.4.3.4.5), none stands there twice, and
!> the procedures of types for an operator count with those of the interface blocks. The names of modules that are used together
!> are joined. As with gfortran these may fit the same calls until somebody calls them, while operators never may.
module generic_names
  use fortran_tokens, only: spelling, token, statement, statement_of
  use names, only: put_name, enter_text
  use buffers, only: open_buffer
  use messages, only: object_to, detail, add_detail, complain, newest_standard
  use expressions, only: op_add, op_subtract, op_join, op_equal, op_not_equal, op_greater_equal, op_and, op_defined
  use symbols, only: symbol, types, entry, scope, specific, current_scope, is_procedure_kind, b_derived, b_any, b_character, &
                     any_rank, s_type, s_generic, s_binding, s_parameter, b_unknown, s_unknown, sees_unknown, s_function, &
                     s_subroutine, s_module, s_intrinsic, intent_in, intent_out, b_integer, b_real, b_complex, b_logical, &
                         find_in, access_private, usual_type, unit_scope
  use references, only: find_bound_specific, note_functions, is_for_procedure, dummy_at, interface_of, result_of, same_types, &
                        is_extension, procedure_named, kind_by_use, is_language_operator, operator_number, n_assignment
  implicit none
  private
  public :: open_generic_names, check_generic, check_bound_operators, note_generic_call, check_generic_calls, number_of_dummy

  !> The procedures of the generic name that is checked, also of the generic names joined with it
  type :: candidate_record
    integer :: procedure                             ! with the arguments
    integer :: object                                ! number of the argument for the object, 0: none
    integer :: source                                ! the joined generic name, 0: the name itself
    integer :: token                                 ! in a procedure statement, 0: an interface body
  end type candidate_record
  type(candidate_record), allocatable :: candidate(:)
  integer :: candidates
  integer :: collections                             ! searches for procedures of a generic name so far

  !> Two procedures of joined generic names that fit the same call
  type :: pair_record
    integer :: generic, first, second
  end type pair_record
  type(pair_record), allocatable :: pair(:)
  integer :: pairs

contains

  subroutine open_generic_names()
    pairs = 0
    collections = 0
    candidates = 0
    if (.not. allocated(pair)) allocate (pair(100), candidate(100))
  end subroutine open_generic_names

  subroutine check_generic(g, type)                  ! type = 0: not of a type
    integer, intent(in) :: g, type
    integer :: i, k, function_place, subroutine_place
    candidates = 0
    collections = collections + 1
    call collect(g, type, 0)
    function_place = 0
    subroutine_place = 0
    do i = 1, candidates
      if (candidate(i)%source == 0 .and. is_operator(g)) call check_operator(g, type, i)
      if (candidate(i)%source == 0 .and. is_procedure_kind(candidate(i)%procedure)) then
        if (symbol(candidate(i)%procedure)%result > 0) then
          if (function_place == 0) function_place = i
        else
          if (subroutine_place == 0) subroutine_place = i
        end if
      end if
      do k = i + 1, candidates
        if (candidate(i)%source /= candidate(k)%source .or. candidate(i)%source == 0) call check_pair(g, type, i, k)
      end do
    end do
    if (function_place > 0 .and. subroutine_place > 0 .and. .not. has_type_name(g)) &
      call object_to(place_in(g, type, min(function_place, subroutine_place)), 'functions and subroutines under one name')
  end subroutine check_generic

  recursive subroutine collect(g, type, source)
    integer, intent(in) :: g, type, source
    integer :: i, s, from
    i = symbol(g)%first_specific
    do while (i > 0)
      s = specific_symbol(i, type)
      if (s == 0) then
        from = specific(i)%token
        if (from == 0) from = symbol(g)%token
        if (source == 0 .and. .not. sees_unknown()) call complain(from, 'a procedure of this name is not known')
      else if (symbol(s)%kind == s_generic) then
        from = source
        if (source == 0) from = s
        if ((type > 0 .or. specific(i)%scope > 0) .and. symbol(s)%collected /= collections) then      ! not of the host
          symbol(s)%collected = collections          ! modules that use each other's names lead here many times
          call collect(s, type, from)
        end if
      else if (symbol(s)%kind /= s_unknown) then
        if (type == 0 .and. source == 0 .and. specific(i)%token > 0) call check_named(s, specific(i)%token)
        call add_candidate(s, type, source, (specific(i)%token))
      end if
      i = specific(i)%next
    end do
  end subroutine collect

  subroutine check_named(s, t)                       ! in procedure s or module procedure s (F2023 C1510, C1511)
    integer, intent(in) :: s, t
    integer :: owner, p, w_module
    logical :: is_of_module
    call enter_text(spelling, 'module', w_module)
    if (scope(current_scope)%is_instance) return
    owner = 0
    if (symbol(s)%scope > 0) owner = scope(symbol(s)%scope)%owner
    is_of_module = .false.
    if (owner > 0) is_of_module = symbol(owner)%kind == s_module .and. is_procedure_kind(s) .and. .not. symbol(s)%is_external
    if (token(statement(statement_of(t))%first)%value == w_module) then
      if (.not. is_of_module) call complain(t, 'no procedure of a module')
      return
    end if
    if (is_of_module .or. symbol(s)%kind == s_intrinsic) return
    if (.not. is_procedure_kind(s) .and. .not. symbol(s)%is_procedure) then
      call complain(t, 'no procedure')
      return
    end if
    p = interface_of(s)
    if (p == 0) return
    if (symbol(p)%kind /= s_intrinsic .and. symbol(p)%arguments < 0) call complain(t, 'needs an explicit interface')
  end subroutine check_named

  subroutine add_candidate(s, type, source, t)
    integer, intent(in) :: s, type, source, t
    type(candidate_record), allocatable :: larger(:)
    integer :: procedure, i
    procedure = interface_of(s)
    if (procedure == 0) return
    if (candidates == size(candidate)) then
      allocate (larger(2*candidates))
      do i = 1, candidates
        larger(i) = candidate(i)
      end do
      call move_alloc(larger, candidate)
    end if
    candidates = candidates + 1
    candidate(candidates)%procedure = procedure
    candidate(candidates)%object = object_place(s, type)
    candidate(candidates)%source = source
    candidate(candidates)%token = t
  end subroutine add_candidate

  subroutine check_pair(g, type, i, k)
    integer, intent(in) :: g, type, i, k
    integer :: a, b
    a = candidate(i)%procedure
    b = candidate(k)%procedure
    if (a == b) then
      if (type > 0 .and. (candidate(i)%source > 0 .or. candidate(k)%source > 0)) return          ! inherited
      if (candidate(i)%object /= candidate(k)%object) return         ! one passes the object
      if (candidate(i)%source > 0 .and. candidate(k)%source > 0) return
      if (candidate(i)%source > 0 .and. candidate(k)%token == 0) return
      if (candidate(k)%source > 0 .and. candidate(i)%token == 0) return
      call tell_procedure(a)
      if (candidate(k)%source == 0) call complain(place_in(g, type, k), 'the generic name has this procedure already')
      if (candidate(k)%source > 0) call complain(place_in(g, type, i), 'the generic name has this procedure already')
      return
    end if
    if (.not. is_same_for_calls(a, b, candidate(i)%object, candidate(k)%object, .not. is_operator(g))) return
    if (type > 0 .or. is_operator(g) .or. (candidate(i)%source == 0 .and. candidate(k)%source == 0)) then
      if (candidate(i)%source > 0) call complain_about_two(place_in(g, type, k), a, b)
      if (candidate(i)%source == 0) call complain_about_two(place_in(g, type, i), a, b)
    else
      call note_pair(g, a, b)
    end if
  end subroutine check_pair

  function place_in(g, type, i) result(t)            ! token of a message about a candidate of the generic name g
    integer, intent(in) :: g, type, i
    integer :: t, s
    t = symbol(g)%token
    if (type > 0 .or. candidate(i)%source > 0) return
    if (candidate(i)%token > 0) t = candidate(i)%token
    s = candidate(i)%procedure
    if (symbol(s)%scope == symbol(g)%scope .and. symbol(s)%token > 0) t = symbol(s)%token
  end function place_in

  subroutine tell_procedure(s)
    integer, intent(in) :: s
    call open_buffer(detail, 100)
    call put_name(detail, spelling, symbol(s)%name)
  end subroutine tell_procedure

  subroutine complain_about_two(t, a, b)
    integer, intent(in) :: t, a, b
    call tell_procedure(a)
    call add_detail(', ')
    call put_name(detail, spelling, symbol(b)%name)
    call object_to(t, 'two procedures fit the same arguments')
  end subroutine complain_about_two

  subroutine note_pair(g, a, b)
    integer, intent(in) :: g, a, b
    type(pair_record), allocatable :: larger(:)
    integer :: i
    if (pairs == size(pair)) then
      allocate (larger(2*pairs))
      do i = 1, pairs
        larger(i) = pair(i)
      end do
      call move_alloc(larger, pair)
    end if
    pairs = pairs + 1
    pair(pairs)%generic = g
    pair(pairs)%first = a
    pair(pairs)%second = b
  end subroutine note_pair

  subroutine note_generic_call(g, t)
    integer, intent(in) :: g, t
    if (symbol(g)%called == 0) symbol(g)%called = t
  end subroutine note_generic_call

  subroutine check_generic_calls()                   ! behind the last one
    integer :: i, g, t
    do i = 1, pairs
      g = pair(i)%generic
      if (symbol(g)%called == 0) cycle
      t = symbol(g)%token
      if (symbol(pair(i)%first)%scope == symbol(g)%scope) t = symbol(pair(i)%first)%token
      if (symbol(pair(i)%second)%scope == symbol(g)%scope) t = symbol(pair(i)%second)%token
      call complain_about_two(t, (pair(i)%first), (pair(i)%second))
    end do
    pairs = 0
  end subroutine check_generic_calls

  !> generic :: operator(+) => a of the types in the current scope, with the procedures of interface operator(+) there. gfortran
  !> does not compare operators with own names
  subroutine check_bound_operators()
    integer :: e, s, first
    if (.not. has_operator()) return
    candidates = 0
    e = scope(current_scope)%first
    do while (e > 0)
      s = entry(e)%symbol
      if (symbol(s)%kind == s_type .and. symbol(s)%inner > 0) then
        first = candidates + 1
        call add_bound_operators(s)
        call compare_types(first)
      end if
      e = entry(e)%next
    end do
    e = scope(current_scope)%first
    do while (e > 0)
      s = entry(e)%symbol
      if (symbol(s)%kind == s_generic .and. symbol(s)%scope == current_scope) call compare_with_types(s)
      e = entry(e)%next
    end do
  end subroutine check_bound_operators

  function has_operator() result(answer)             ! of a type or an interface block, declared in this scope
    logical :: answer
    integer :: e, s, i
    answer = .false.
    e = scope(current_scope)%first
    do while (e > 0)
      s = entry(e)%symbol
      e = entry(e)%next
      if (symbol(s)%scope /= current_scope) cycle
      if (symbol(s)%kind == s_generic) answer = is_language_operator(symbol(s)%name)
      if (symbol(s)%kind == s_type .and. symbol(s)%inner > 0) then
        i = scope(symbol(s)%inner)%first
        do while (i > 0 .and. .not. answer)
          if (symbol(entry(i)%symbol)%kind == s_generic) answer = is_language_operator(symbol(entry(i)%symbol)%name)
          i = entry(i)%next
        end do
      end if
      if (answer) return
    end do
  end function has_operator

  !> source is the type, token the generic name
  subroutine add_bound_operators(type)
    integer, intent(in) :: type
    integer :: e, g, i, s, before
    e = scope(symbol(type)%inner)%first
    do while (e > 0)
      g = entry(e)%symbol
      if (symbol(g)%kind == s_generic .and. entry(e)%access /= access_private) then
        if (is_language_operator(symbol(g)%name)) then
          i = symbol(g)%first_specific
          do while (i > 0)
            s = specific_symbol(i, type)
            before = candidates
            if (s > 0) then
              if (symbol(s)%kind == s_binding .and. .not. symbol(s)%is_deferred) call add_candidate(s, type, type, g)
            end if
            if (candidates > before) candidate(candidates)%object = 0
            i = specific(i)%next
          end do
        end if
      end if
      e = entry(e)%next
    end do
  end subroutine add_bound_operators

  subroutine compare_types(first)                    ! from the candidate first on with those in front of it
    integer, intent(in) :: first
    integer :: i, k, g, type, other
    do k = first, candidates
      g = candidate(k)%token
      type = candidate(k)%source
      if (symbol(type)%scope /= current_scope) return
      do i = 1, first - 1
        other = candidate(i)%source
        if (symbol(candidate(i)%token)%name /= symbol(g)%name .or. candidate(i)%procedure /= candidate(k)%procedure) cycle
        if (is_extension(type, other) .or. is_extension(other, type)) cycle
        call tell_procedure((candidate(k)%procedure))
        call complain(symbol(g)%token, 'the operator has this procedure already from another type')
      end do
    end do
  end subroutine compare_types

  subroutine compare_with_types(g)                   ! the procedures that this scope gives to an operator
    integer, intent(in) :: g
    integer :: i, k, s, b, t
    if (.not. is_language_operator(symbol(g)%name)) return
    i = symbol(g)%first_specific
    do while (i > 0)
      s = specific_symbol(i, 0)
      t = specific(i)%token
      i = specific(i)%next
      if (s > 0) then
        if (symbol(s)%kind == s_generic .or. symbol(s)%kind == s_unknown) s = 0
      end if
      if (s > 0) s = interface_of(s)
      if (s == 0) cycle
      do k = 1, candidates
        b = candidate(k)%token
        if (symbol(b)%name /= symbol(g)%name) cycle
        if (candidate(k)%procedure == s) then
          if (symbol(b)%scope /= symbol(candidate(k)%source)%inner) cycle
          if (symbol(candidate(k)%source)%scope == current_scope) t = symbol(b)%token
          call tell_procedure(s)
          if (t > 0) call complain(t, 'the operator has this procedure already')
        else if (is_same_for_calls(s, (candidate(k)%procedure), 0, 0, .false.)) then
          if (symbol(s)%scope == current_scope .and. symbol(s)%token > 0) t = symbol(s)%token
          if (t > 0) call complain_about_two(t, s, (candidate(k)%procedure))
        end if
      end do
    end do
  end subroutine compare_with_types

  function number_of_dummy(procedure, name) result(number)       ! 0: none
    integer, intent(in) :: procedure, name
    integer :: number, i, e
    number = 0
    if (symbol(procedure)%arguments < 1) return
    e = scope(symbol(procedure)%inner)%first
    do i = 1, symbol(procedure)%arguments
      if (entry(e)%name == name) number = i
      e = entry(e)%next
    end do
  end function number_of_dummy

  ! ------ Operators and the assignment (F2023 15.4.3.4.2, 15.4.3.4.3)

  subroutine check_operator(g, type, i)              ! the candidate i for the operator or assignment g
    integer, intent(in) :: g, type, i
    integer :: s, t, count, k, limit
    s = candidate(i)%procedure
    if (.not. is_procedure_kind(s)) return
    if (symbol(g)%name /= n_assignment .and. spelling%text%c(spelling%first(symbol(g)%name)) /= '.') return      ! read(formatted)
    t = place_in(g, type, i)
    count = symbol(s)%arguments
    if (count < 0) return
    do k = 1, count
      if (symbol(dummy_at(s, k))%is_star) call complain(t, 'an operator has no argument *')
      if (symbol(dummy_at(s, k))%is_star) return
    end do
    if (symbol(g)%name == n_assignment) then
      if (symbol(s)%result > 0) call complain(t, 'only a subroutine can be an assignment')
      if (count /= 2) then
        call complain(t, 'an assignment has two arguments')
        return
      end if
      if (symbol(dummy_at(s, 1))%intent < intent_out) call object_to(t, 'the first argument of an assignment needs intent(out)')
      call need_operand(dummy_at(s, 2), t)
    else
      if (symbol(s)%result == 0 .and. symbol(s)%kind == s_subroutine) call complain(t, 'only a function can be an operator')
      limit = operator_number(symbol(g)%name)
      if (count == 0 .or. count > 2) then
        call object_to(t, 'an operator has one or two arguments')
        return
      end if
      if ((count == 1 .and. limit > 0 .and. limit /= op_add .and. limit /= op_subtract .and. limit /= op_defined) .or. &
          (count == 2 .and. limit == op_defined)) call complain(t, 'this operator has another number of arguments')
      do k = 1, count
        if (symbol(dummy_at(s, k))%is_optional) call complain(t, 'an operator needs all its arguments')
        call need_operand(dummy_at(s, k), t)
      end do
    end if
    if (candidate(i)%token > 0 .and. symbol(g)%name /= n_assignment) t = candidate(i)%token
    if (type == 0 .and. .not. symbol(s)%is_module_procedure .and. .not. scope(current_scope)%is_instance) then
      if (is_known_operation(g, s, count)) call complain(t, 'the language has this operation already')
    end if
  end subroutine check_operator

  subroutine need_operand(dummy, t)
    integer, intent(in) :: dummy, t
    if (symbol(dummy)%intent /= intent_in .and. .not. symbol(dummy)%is_value) &
      call object_to(t, 'an operand of an operator or assignment needs intent(in)')
  end subroutine need_operand

  !> For the types and ranks of the dummy arguments of s (F2023 10.1.5, 10.2.1.2)
  function is_known_operation(g, s, count) result(answer)
    integer, intent(in) :: g, s, count
    logical :: answer
    integer :: x, y, a, b, op
    logical :: has_numbers
    answer = .false.
    op = operator_number(symbol(g)%name)
    x = dummy_at(s, 1)
    y = dummy_at(s, count)
    if (is_for_procedure(x) .or. is_for_procedure(y)) return
    if (symbol(x)%type == 0 .or. symbol(y)%type == 0) return
    a = types(symbol(x)%type)%base
    b = types(symbol(y)%type)%base
    has_numbers = (a == b_integer .or. a == b_real .or. a == b_complex) .and. (b == b_integer .or. b == b_real .or. b == b_complex)
    if (symbol(x)%rank /= symbol(y)%rank .and. symbol(y)%rank /= 0) then
      if (symbol(x)%rank /= 0 .or. symbol(g)%name == n_assignment) return
    end if
    if (a == b_character .and. b == b_character .and. types(symbol(x)%type)%kind == types(symbol(y)%type)%kind) then
      answer = op == op_join .or. (op >= op_equal .and. op <= op_greater_equal) .or. op == 0
    else if (a == b_logical .and. b == b_logical) then
      answer = op >= op_and .or. op == 0
    else if (has_numbers) then
      if (op <= op_subtract .or. op == op_equal .or. op == op_not_equal) answer = .true.
      if (op > op_not_equal .and. op < op_and) answer = a /= b_complex .and. b /= b_complex
    end if
    if (op == 0) answer = answer .and. symbol(g)%name == n_assignment
  end function is_known_operation

  function has_type_name(g) result(answer)           ! a type and its constructors
    integer, intent(in) :: g
    logical :: answer
    integer :: s
    s = procedure_named(symbol(g)%scope, symbol(g)%name)
    answer = .false.
    if (s > 0) answer = symbol(s)%kind == s_type
  end function has_type_name

  function specific_symbol(i, type) result(s)
    integer, intent(in) :: i, type
    integer :: s
    s = specific(i)%symbol
    if (s > 0) return
    if (type > 0) s = find_bound_specific(i, type)
    if (type == 0) s = procedure_named(specific(i)%scope, specific(i)%name)
  end function specific_symbol

  ! Some call fits both, by the rules for generic names in 15.4.3.4.5. The numbers of the arguments that get the object: 0 for none
  function is_same_for_calls(a, b, object_a, object_b, has_names) result(answer)
    integer, intent(in) :: a, b, object_a, object_b
    logical, intent(in) :: has_names                 ! a call can name its arguments
    logical :: answer
    integer :: i, x, y
    answer = .false.
    if (symbol(a)%kind /= symbol(b)%kind .or. symbol(a)%arguments < 0 .or. symbol(b)%arguments < 0) return
    if (a == b) then
      answer = .true.
      return
    end if
    do i = 1, min(symbol(a)%arguments, symbol(b)%arguments)      ! the usual case, which needs no further search
      x = dummy_at(a, i)
      y = dummy_at(b, i)
      if ((symbol(x)%name == symbol(y)%name .or. .not. has_names) .and. &
          .not. (symbol(x)%is_optional .and. symbol(y)%is_optional)) then
        if (is_different(x, y)) return
      end if
    end do
    call note_functions(a)
    call note_functions(b)
    if (.not. has_names .and. symbol(a)%arguments /= symbol(b)%arguments) return
    if (object_a > 0 .and. object_b > 0) then
      if (is_different(dummy_at(a, object_a), dummy_at(b, object_b))) return
    end if
    if (has_more(a, b, object_a, object_b) .or. has_more(b, a, object_b, object_a)) return
    if (is_told_by_place_and_name(a, b, object_a, object_b)) return
    if (is_told_by_place_and_name(b, a, object_b, object_a)) return
    answer = .true.
  end function is_same_for_calls

  function has_more(a, b, object_a, object_b) result(answer)   ! a needs more arguments of some type than b can get
    integer, intent(in) :: a, b, object_a, object_b
    logical :: answer
    integer :: i, x
    answer = .false.
    do i = 1, symbol(a)%arguments
      x = dummy_at(a, i)
      if (i == object_a .or. is_for_procedure(x)) cycle
      if (count_similar(a, x, object_a, .true.) > count_similar(b, x, object_b, .false.)) answer = .true.
      if (answer) return
    end do
  end function has_more

  function count_similar(procedure, x, object, is_needed) result(count)
    integer, intent(in) :: procedure, x, object
    logical, intent(in) :: is_needed                 ! only arguments that every call has
    integer :: count, i, y
    count = 0
    do i = 1, symbol(procedure)%arguments
      y = dummy_at(procedure, i)
      if (i == object .or. is_for_procedure(y) .or. (is_needed .and. symbol(y)%is_optional)) cycle
      if (.not. is_different(x, y)) count = count + 1
    end do
  end function count_similar

  ! An argument that every call of a has and b cannot get at this place, and the same one or a later one by its name
  function is_told_by_place_and_name(a, b, object_a, object_b) result(answer)
    integer, intent(in) :: a, b, object_a, object_b
    logical :: answer
    integer :: i, x, place, other
    logical :: is_told
    answer = .false.
    is_told = .false.
    do i = 1, symbol(a)%arguments
      x = dummy_at(a, i)
      if (i == object_a .or. symbol(x)%is_optional) cycle
      place = i
      if (object_a > 0 .and. i > object_a) place = place - 1
      if (object_b > 0 .and. place >= object_b) place = place + 1
      if (place > symbol(b)%arguments) then
        is_told = .true.
      else if (is_different(x, dummy_at(b, place))) then
        is_told = .true.
      end if
      other = number_of_dummy(b, symbol(x)%name)
      if (other == object_b) other = 0
      if (is_told .and. other == 0) answer = .true.
      if (is_told .and. other > 0) answer = is_different(x, dummy_at(b, other))
      if (answer) return
    end do
  end function is_told_by_place_and_name

  function sort_of_procedure(s) result(kind)         ! function or subroutine
    integer, intent(in) :: s
    integer :: kind, p
    kind = s_unknown
    p = interface_of(s)
    if (p == 0) return
    if (symbol(p)%result > 0 .or. (symbol(p)%kind == s_function .and. symbol(p)%type > 0)) kind = s_function
    if (symbol(p)%kind == s_subroutine .and. symbol(p)%arguments >= 0) kind = s_subroutine
    if (kind == s_unknown .and. symbol(p)%argument > 0) then
      p = scope(symbol(s)%scope)%owner
      if (kind_by_use(symbol(s)%name, symbol(p)%token) == s_function) kind = s_function
    end if
  end function sort_of_procedure

  function is_operator(g) result(answer)             ! operator(+), assignment(=), whose arguments have no names in a call
    integer, intent(in) :: g
    logical :: answer
    character(len=1) :: last
    last = spelling%text%c(spelling%first(symbol(g)%name + 1) - 1)
    answer = .not. ((last >= 'a' .and. last <= 'z') .or. (last >= '0' .and. last <= '9') .or. last == '_')
  end function is_operator

  function object_place(s, type) result(place)       ! number of the argument for a in a%s(), 0: none
    integer, intent(in) :: s, type
    integer :: place, procedure
    place = 0
    if (type == 0 .or. symbol(s)%kind /= s_binding) return
    if (symbol(s)%has_no_pass) return
    procedure = interface_of(s)
    if (procedure == 0) return
    place = 1
    if (symbol(s)%pass > 0) place = number_of_dummy(procedure, symbol(s)%pass)
    if (place > symbol(procedure)%arguments) place = 0
  end function object_place

  function has_parameters(type) result(answer)       ! t(4) and t(8) are different types
    integer, intent(in) :: type
    logical :: answer
    integer :: e
    answer = .false.
    if (symbol(type)%inner == 0) return
    e = scope(symbol(type)%inner)%first
    if (e > 0) answer = symbol(entry(e)%symbol)%kind == s_parameter
  end function has_parameters

  function has_other_result(x, y) result(answer)     ! two functions
    integer, intent(in) :: x, y
    logical :: answer
    integer :: a, b, first, second
    a = result_of(x)
    b = result_of(y)
    answer = .false.
    first = type_of_result(a)
    second = type_of_result(b)
    if (first == 0 .or. second == 0) return
    if (types(first)%base == b_derived .and. types(second)%base == b_derived) answer = types(first)%symbol /= types(second)%symbol
    if (types(first)%base > b_character .or. types(second)%base > b_character) return
    answer = .not. same_types(first, second) .or. symbol(a)%rank /= symbol(b)%rank
  end function has_other_result

  function type_of_result(s) result(type)            ! external :: f gives what the first letter tells
    integer, intent(in) :: s
    integer :: type
    type = symbol(s)%type
    if (type == 0 .and. symbol(s)%argument > 0) type = usual_type(unit_scope(symbol(s)%scope), symbol(s)%name)
  end function type_of_result

  function is_different(x, y) result(answer)         ! dummy arguments of which no value fits both
    integer, intent(in) :: x, y
    logical :: answer
    integer :: a, b
    answer = .true.
    if (is_for_procedure(x) .and. is_for_procedure(y)) then
      a = sort_of_procedure(x)
      b = sort_of_procedure(y)
      answer = (a == s_function) .neqv. (b == s_function)
      if (interface_of(x) == 0 .or. interface_of(y) == 0) return
      if (.not. answer .and. a == s_function) answer = has_other_result(x, y)
      return
    end if
    if (symbol(x)%is_star .and. symbol(y)%is_star) answer = .false.
    if (is_for_procedure(x) .or. is_for_procedure(y) .or. symbol(x)%is_star .or. symbol(y)%is_star) return
    a = symbol(x)%type
    b = symbol(y)%type
    if (a == 0 .or. b == 0) return
    if (types(a)%base == b_unknown .or. types(b)%base == b_unknown) return
    if (symbol(x)%rank /= symbol(y)%rank .and. symbol(x)%rank /= any_rank .and. symbol(y)%rank /= any_rank) return
    if (newest_standard >= 2008) then                ! with intent(in) a pointer takes a target, too
      if (symbol(x)%is_allocatable .and. symbol(y)%is_pointer .and. symbol(y)%intent /= intent_in) return
      if (symbol(y)%is_allocatable .and. symbol(x)%is_pointer .and. symbol(x)%intent /= intent_in) return
    end if
    if (types(a)%base == b_any .or. types(b)%base == b_any) then
      answer = .false.
    else if (types(a)%base == b_derived .and. types(b)%base == b_derived) then
      if (types(a)%kind == 0 .and. has_parameters(types(a)%symbol)) return
      answer = types(a)%symbol /= types(b)%symbol
      if (types(a)%is_class) answer = answer .and. .not. is_extension(types(b)%symbol, types(a)%symbol)
      if (types(b)%is_class) answer = answer .and. .not. is_extension(types(a)%symbol, types(b)%symbol)
    else
      answer = .not. same_types(a, b) .or. types(a)%kind /= types(b)%kind .or. types(a)%kind == 0      ! 0: not known
    end if
  end function is_different

end module generic_names
