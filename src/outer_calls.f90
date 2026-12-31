!> Calls of external procedures. The calling unit does not see their text, but a file with both is wrong if they do not fit together
!> (F2023 15.5.2.4, 15.4.2.1), and so are two calls of one procedure with other types. Old programs have such calls on purpose, so an
!> option allows them.
module outer_calls
  use fortran_tokens, only: token, spelling, source_text, k_text, k_end
  use messages, only: object_to, complain, is_extended, takes_mismatches
  use tree, only: node, e_named, e_intrinsic, e_alternate, e_passed_value
  use symbols, only: s_subroutine
  use symbols, only: symbol, types, entry, find_in, global_scope, current_scope, change_scope, is_procedure_kind, tell_types, &
                     b_unknown, b_nothing, b_typeless, b_procedure, b_any, b_character, l_unknown, symbols_used, s_function
  use references, only: checks_outer, check_arguments, compare_interfaces, compare_results, tell_difference, result_of, &
                        same_types, has_followers, is_hollerith, are_in_same_file
  implicit none
  private
  public :: open_outer_calls, note_call, check_outer_calls

  integer, allocatable :: call_node(:), call_symbol(:), call_scope(:)
  integer :: calls

contains

  subroutine open_outer_calls()
    calls = 0
    if (.not. allocated(call_node)) allocate (call_node(500), call_symbol(500), call_scope(500))
  end subroutine open_outer_calls

  subroutine note_call(n, s)                         ! n calls the procedure s
    integer, intent(in) :: n, s
    if (.not. is_procedure_kind(s)) return
    if (.not. symbol(s)%is_external .or. symbol(s)%argument > 0) return
    if (calls == size(call_node)) then
      call enlarge(call_node)
      call enlarge(call_symbol)
      call enlarge(call_scope)
    end if
    calls = calls + 1
    call_node(calls) = n
    call_symbol(calls) = s
    call_scope(calls) = current_scope
  end subroutine note_call

  subroutine enlarge(list)
    integer, allocatable, intent(inout) :: list(:)
    integer, allocatable :: larger(:)
    integer :: i
    allocate (larger(2*size(list)))
    do i = 1, size(list)
      larger(i) = list(i)
    end do
    call move_alloc(larger, list)
  end subroutine enlarge

  subroutine check_outer_calls()                     ! when all procedures of the file are known
    integer, allocatable :: first(:)                 ! call of a procedure whose text is not there, by its name
    integer :: i, s, f, name, place
    logical :: fits
    allocate (first(spelling%count))
    do i = 1, spelling%count
      first(i) = 0
    end do
    place = current_scope
    do i = 1, calls
      do while (node(call_node(i))%kind == e_intrinsic)            ! int(f(x)), which an assignment has made of the call
        call_node(i) = node(node(call_node(i))%child)%next
      end do
      s = call_symbol(i)
      f = text_of(s)
      name = symbol(s)%name
      if (f == 0) then
        if (symbol(s)%inner > 0 .or. takes_mismatches .or. name == 0) cycle
        if (first(name) == 0) then
          first(name) = i
        else if (are_in_same_file(node(call_node(first(name)))%token, node(call_node(i))%token)) then
          call compare_calls(call_node(first(name)), call_node(i))
        end if
      else if (symbol(s)%inner > 0 .and. s /= f) then
        call check_outer_interface(f, s)
      else
        call check_sort(call_node(i), f)
        if (takes_mismatches) cycle
        call change_scope(call_scope(i))
        checks_outer = .true.
        call check_arguments(call_node(i), f, 0, .false., fits)
        checks_outer = .false.
      end if
    end do
    call change_scope(place)
    call check_outer_types()
  end subroutine check_outer_calls

  function text_of(s) result(f)                      ! the procedure s with its text, 0: not in this file
    integer, intent(in) :: s
    integer :: f, e
    f = 0
    if (symbol(s)%scope == global_scope .and. symbol(s)%inner > 0) then
      f = s
      return
    end if
    e = find_in(global_scope, symbol(s)%name)
    if (e == 0) return
    f = entry(e)%symbol
    if (.not. is_procedure_kind(f) .or. symbol(f)%inner == 0) f = 0
    if (f == 0) return
    if (.not. are_in_same_file(symbol(s)%token, symbol(f)%token)) f = 0
    if (f == 0) return
    if (symbol(s)%is_bound .and. symbol(f)%is_bound) then
      if (have_other_labels(symbol(s)%token, symbol(f)%token)) f = 0
    end if
  end function text_of

  function have_other_labels(a, b) result(answer)    ! bind(c, name = 'x') and bind(c, name = 'y') are two procedures
    integer, intent(in) :: a, b
    logical :: answer
    integer :: first, second, i
    answer = .false.
    call find_label(a, first)
    call find_label(b, second)
    if (first == 0 .or. second == 0) return
    answer = token(first)%length /= token(second)%length
    if (answer) return
    do i = 0, token(first)%length - 1
      if (source_text%c(token(first)%place + i) /= source_text%c(token(second)%place + i)) answer = .true.
    end do
  end function have_other_labels

  subroutine find_label(t, label)                    ! the token of the text in the statement that names a procedure with token t. 0: none
    integer, intent(in) :: t
    integer, intent(out) :: label
    integer :: i
    label = 0
    i = t
    do while (token(i)%kind /= k_end)
      if (token(i)%kind == k_text) label = i
      i = i + 1
    end do
  end subroutine find_label

  subroutine check_sort(n, f)                        ! the call n of a function or subroutine f
    integer, intent(in) :: n, f
    integer :: t
    t = node(node(n)%child)%token
    if (node(n)%type == 0 .and. symbol(f)%result > 0) call object_to(t, 'a function is called like a subroutine')
    if (node(n)%type > 0 .and. symbol(f)%result == 0) call object_to(t, 'a subroutine is called like a function')
  end subroutine check_sort

  !> The interface body s of a caller. gfortran only warns about other arguments
  subroutine check_outer_interface(f, s)
    integer, intent(in) :: f, s
    integer :: difference, dummy
    dummy = 0
    call compare_results(f, s, difference)
    if (difference == 0 .and. .not. is_extended) call compare_interfaces(f, s, difference, dummy)
    if (difference == 0) return
    call tell_difference(difference, dummy)
    call object_to(symbol(s)%token, 'the interface is another one than that of the procedure')
  end subroutine check_outer_interface

  !> A function has one type in the whole file, also where it is only declared external and called
  subroutine check_outer_types()
    integer :: s, f, given, wanted
    do s = 1, symbols_used
      if (symbol(s)%kind /= s_function .or. .not. symbol(s)%is_external .or. symbol(s)%scope == global_scope) cycle
      if (symbol(s)%argument > 0 .or. symbol(s)%inner > 0 .or. symbol(s)%type == 0 .or. symbol(s)%token == 0) cycle
      if (symbol(s)%called == 0) cycle
      f = text_of(s)
      if (f == 0) cycle
      if (symbol(f)%kind /= s_function) cycle
      given = symbol(s)%type
      wanted = symbol(result_of(f))%type
      if (wanted == 0) cycle
      if (.not. same_types(given, wanted)) call object_to(symbol(s)%token, 'the function has another type')
      if (types(given)%base /= b_character .or. types(wanted)%base /= b_character) cycle
      given = types(given)%length
      wanted = types(wanted)%length
      if (given >= 0 .and. wanted >= 0 .and. given /= wanted .or. given >= 0 .and. wanted == l_unknown .or. &
          given == l_unknown .and. wanted >= 0) call object_to(symbol(s)%token, 'the function gives a text of another length')
    end do
  end subroutine check_outer_types

  subroutine compare_calls(first, second)            ! of a procedure that is not in the file
    integer, intent(in) :: first, second
    integer :: a, b, t, u
    a = node(node(first)%child)%next
    b = node(node(second)%child)%next
    do while (a > 0 .and. b > 0)
      if (node(a)%kind == e_named .or. node(b)%kind == e_named) return
      if (has_plain_value(a) .and. has_plain_value(b)) then
        t = node(a)%type
        u = node(b)%type
        if (.not. same_types(t, u)) then
          call tell_types(u, ' and ', t)
          call complain(node(b)%token, 'an earlier call has an argument of another type')
        end if
        if (types(t)%base == b_procedure .and. types(u)%base == b_procedure) then
          if (node(a)%symbol > 0 .and. node(b)%symbol > 0) then  ! not declared further, so f in call g(f) can be both
            if (symbol(node(a)%symbol)%kind == s_function .and. symbol(node(b)%symbol)%inner > 0 .and. &
                symbol(node(b)%symbol)%kind == s_subroutine .or. symbol(node(b)%symbol)%kind == s_function .and. &
                symbol(node(a)%symbol)%kind == s_subroutine .and. symbol(node(a)%symbol)%inner > 0) &
              call complain(node(b)%token, 'one of two calls has a function as this argument, the other a subroutine')
          end if
        else if (types(t)%base /= b_procedure) then
          if (node(a)%rank > 0 .and. node(b)%rank == 0 .and. .not. has_followers(b) .or. &
              node(b)%rank > 0 .and. node(a)%rank == 0 .and. .not. has_followers(a)) &
            call complain(node(b)%token, 'only one of two calls has an array as this argument')
        end if
      end if
      a = node(a)%next
      b = node(b)%next
    end do
    if (a > 0 .or. b > 0) call complain(node(second)%token, 'an earlier call has another number of arguments')
  end subroutine compare_calls

  function has_plain_value(n) result(answer)         ! whose type is that of the dummy argument, too
    integer, intent(in) :: n
    logical :: answer
    integer :: base
    answer = .false.
    if (node(n)%kind == e_alternate .or. node(n)%kind == e_passed_value) return
    if (node(n)%type <= 0 .or. is_hollerith(n)) return
    base = types(node(n)%type)%base
    answer = base /= b_unknown .and. base /= b_nothing .and. base /= b_typeless .and. base /= b_any .and. &
             .not. types(node(n)%type)%is_class
  end function has_plain_value

end module outer_calls
