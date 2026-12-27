! What a name in a program refers to: components, the procedure behind a generic name, a pointer or a binding, and whether the arguments
! of a call fit. The types of the arguments are known before.
module references
  use, intrinsic :: iso_fortran_env, only: int64
  use fortran_tokens, only: spelling, token
  use names, only: enter_name, enter_text
  use messages, only: reject, is_limited
  use tree, only: node, e_name, e_member, e_element, e_part, e_substring, e_call, e_named, e_alternate, e_images
  use expressions, only: operator_at, op_defined
  use symbols, only: symbol, types, find_in, find_outward, scope, entry, specific, is_procedure_kind, b_character, b_derived, &
                     b_any, b_nothing, b_procedure, any_rank, s_variable, s_component, s_intrinsic, s_generic, s_binding, &
                     intent_in, intent_none, a_explicit, a_assumed_size
  implicit none
  private
  public :: open_references, operator_name, n_assignment, find_component, is_extension, interface_of, procedure_named, &
            choose_specific, check_arguments, types_fit, same_types, is_variable, intrinsic_named, is_procedure_value, &
            can_be_allocated, has_attribute, n_kind, n_len, n_re, n_im

  integer :: operator_names(20), n_assignment
  integer :: n_kind, n_len, n_re, n_im

  integer, parameter :: slot_limit = 1000
  integer, parameter :: f_many = 1, f_name = 2, f_twice = 3, f_missing = 4, f_type = 5, f_rank = 6, f_allocatable = 7, &
                        f_changed = 8, f_procedure = 9, f_pointer = 10, f_kind = 11
  integer :: misfit, misfit_token                    ! reason and place, if the arguments do not fit

contains

  subroutine open_references()                       ! behind open_syntax and before the tokens are read
    integer :: i
    call enter_text(spelling, 'assignment(=)', n_assignment)
    call enter_text(spelling, 'kind', n_kind)
    call enter_text(spelling, 'len', n_len)
    call enter_text(spelling, 're', n_re)
    call enter_text(spelling, 'im', n_im)
    call enter_text(spelling, '.**.', operator_names(1))
    call enter_text(spelling, '.*.', operator_names(2))
    call enter_text(spelling, './.', operator_names(3))
    call enter_text(spelling, '.+.', operator_names(4))
    call enter_text(spelling, '.-.', operator_names(5))
    call enter_text(spelling, './/.', operator_names(6))
    call enter_text(spelling, '.==.', operator_names(7))
    call enter_text(spelling, './=.', operator_names(8))
    call enter_text(spelling, '.<.', operator_names(9))
    call enter_text(spelling, '.<=.', operator_names(10))
    call enter_text(spelling, '.>.', operator_names(11))
    call enter_text(spelling, '.>=.', operator_names(12))
    call enter_text(spelling, '.and.', operator_names(13))
    call enter_text(spelling, '.or.', operator_names(14))
    call enter_text(spelling, '.eqv.', operator_names(15))
    call enter_text(spelling, '.neqv.', operator_names(16))
    do i = 17, size(operator_names)
      operator_names(i) = 0
    end do
  end subroutine open_references

  subroutine operator_name(t, name)                  ! .eq. and == have the same one. Its points make it different from all other names
    integer, intent(in) :: t
    integer, intent(out) :: name
    character(len=1) :: word(300)
    integer :: op, first, length, i
    op = operator_at(t)
    if (op > 0 .and. op /= op_defined) then
      name = operator_names(op)
      return
    end if
    first = spelling%first(token(t)%value)
    length = min(spelling%first(token(t)%value + 1) - first, 290)
    word(1) = '.'
    do i = 1, length
      word(i + 1) = spelling%text%c(first + i - 1)
    end do
    word(length + 2) = '.'
    call enter_name(spelling, word(1:length + 2), name)
  end subroutine operator_name

  ! ------ Types

  function find_component(type, name) result(s)      ! also a procedure of the type, or one of a type that it extends. 0: none
    integer, intent(in) :: type, name
    integer :: s, t, e
    s = 0
    t = type
    do while (t > 0)
      e = 0
      if (symbol(t)%inner > 0) e = find_in(symbol(t)%inner, name)
      if (e > 0) then
        s = entry(e)%symbol
        return
      end if
      t = symbol(t)%parent
    end do
  end function find_component

  function is_extension(type, base) result(answer)   ! or the same type
    integer, intent(in) :: type, base
    logical :: answer
    integer :: t
    t = type
    answer = .false.
    do while (t > 0 .and. .not. answer)
      answer = t == base
      t = symbol(t)%parent
    end do
  end function is_extension

  function same_types(a, b) result(answer)           ! texts of any length
    integer, intent(in) :: a, b
    logical :: answer
    answer = types(a)%base == types(b)%base .and. types(a)%symbol == types(b)%symbol
    if (.not. answer .and. types(a)%base == b_derived .and. types(b)%base == b_derived) then
      answer = symbol(types(a)%symbol)%is_sequence .and. symbol(types(b)%symbol)%is_sequence .and. &
               symbol(types(a)%symbol)%name == symbol(types(b)%symbol)%name
    end if
    if (answer) answer = types(a)%kind == types(b)%kind .or. types(a)%kind == 0 .or. types(b)%kind == 0
  end function same_types

  function types_fit(actual, dummy) result(answer)   ! the first one where the second one is expected
    integer, intent(in) :: actual, dummy
    logical :: answer
    answer = same_types(actual, dummy)
    if (types(dummy)%base == b_any .or. types(actual)%base == b_nothing) answer = .true.
    if (types(dummy)%base /= b_derived .or. types(actual)%base /= b_derived) return
    if (types(dummy)%is_class) answer = is_extension(types(actual)%symbol, types(dummy)%symbol)
  end function types_fit

  ! ------ Procedures

  function intrinsic_named(name) result(s)           ! 0: none
    integer, intent(in) :: name
    integer :: s, e
    s = 0
    e = find_in(1, name)
    if (e == 0) return
    if (symbol(entry(e)%symbol)%kind == s_intrinsic) s = entry(e)%symbol
  end function intrinsic_named

  function procedure_named(place, name) result(s)    ! seen from a scope. 0: none
    integer, intent(in) :: place, name
    integer :: s
    s = find_outward(place, name)
    if (s == 0) return
    if (symbol(s)%kind == s_generic) s = symbol(s)%result
  end function procedure_named

  recursive function interface_of(s) result(r)       ! the procedure whose arguments and result a name has. 0: not known
    integer, intent(in) :: s
    integer :: r, place
    r = s
    if (symbol(s)%kind == s_generic) r = symbol(s)%result
    if (r == 0) return
    if (symbol(r)%target == 0) return
    place = symbol(r)%scope
    if (symbol(r)%kind == s_binding .or. symbol(r)%kind == s_component) place = scope(place)%outer
    r = procedure_named(place, symbol(r)%target)
    if (r == s) r = 0
    if (r > 0) r = interface_of(r)
  end function interface_of

  function is_procedure_value(n) result(answer)      ! a name or component that stands for a procedure
    integer, intent(in) :: n
    logical :: answer
    integer :: s
    answer = .false.
    if (node(n)%kind /= e_name .and. node(n)%kind /= e_member) return
    s = node(n)%symbol
    if (s == 0) return
    answer = is_procedure_kind(s) .or. symbol(s)%is_procedure .or. symbol(s)%kind == s_intrinsic .or. symbol(s)%kind == s_generic
  end function is_procedure_value

  ! ------ Arguments

  ! The first specific procedure that fits. Those that work on elements come last
  recursive subroutine choose_specific(generic, n, object, type, s)
    integer, intent(in) :: generic, n                ! call
    integer, intent(in) :: object                    ! of a%b(...), 0: none
    integer, intent(in) :: type                      ! of the object
    integer, intent(out) :: s                        ! 0: none fits
    integer :: i, candidate, procedure, round
    logical :: fits
    do round = 1, 2
      i = symbol(generic)%first_specific
      do while (i > 0)
        candidate = specific(i)%symbol
        if (candidate == 0 .and. type > 0) candidate = find_component(type, specific(i)%name)
        if (candidate == 0 .and. type == 0) candidate = procedure_named(specific(i)%scope, specific(i)%name)
        if (candidate > 0) then
          if (symbol(candidate)%kind == s_generic) then
            if (round == 2) then
              call choose_specific(candidate, n, object, type, s)
              if (s > 0) return
            end if
          else
            procedure = interface_of(candidate)
            fits = .false.
            if (procedure > 0) then
              if (symbol(procedure)%is_elemental .eqv. round == 2) call check_arguments(n, candidate, object, .true., fits)
            end if
            if (fits) then
              s = candidate
              return
            end if
          end if
        end if
        i = specific(i)%next
      end do
    end do
    s = 0
  end subroutine choose_specific

  ! The arguments behind the first part of n. Without is_silent a mistake ends the program
  subroutine check_arguments(n, s, object, is_silent, fits)
    integer, intent(in) :: n, s, object
    logical, intent(in) :: is_silent
    logical, intent(out) :: fits
    integer :: actual, number, procedure, count, place, i
    integer :: slot(slot_limit)
    fits = .true.
    procedure = interface_of(s)
    if (procedure == 0) return
    if (symbol(procedure)%arguments < 0) return
    count = symbol(procedure)%arguments
    do i = 1, count
      slot(i) = 0
    end do
    misfit = 0
    misfit_token = node(n)%token
    if (object > 0 .and. .not. symbol(s)%has_no_pass) then
      place = 1
      if (symbol(s)%pass > 0) place = dummy_number(procedure, symbol(s)%pass)
      if (place > 0 .and. place <= count) slot(place) = object
    end if
    actual = node(node(n)%child)%next
    number = 0
    do while (actual > 0 .and. misfit == 0)
      if (node(actual)%kind == e_named) then
        place = dummy_number(procedure, token(node(actual)%token)%value)
        if (place == 0) call miss(f_name, node(actual)%token)
      else
        number = number + 1
        if (number <= count) then
          if (slot(number) == object .and. object > 0) number = number + 1
        end if
        place = number
        if (place > count) call miss(f_many, node(actual)%token)
      end if
      if (misfit == 0) then
        if (slot(place) > 0) call miss(f_twice, node(actual)%token)
        slot(place) = actual
        if (node(actual)%kind == e_named) slot(place) = node(actual)%child
      end if
      actual = node(actual)%next
    end do
    if (misfit == 0) call check_slots(procedure, count, slot)
    fits = misfit == 0
    if (.not. fits .and. .not. is_silent) call reject_misfit()
  end subroutine check_arguments

  subroutine miss(reason, t)
    integer, intent(in) :: reason, t
    misfit = reason
    misfit_token = t
  end subroutine miss

  subroutine reject_misfit()
    select case (misfit)
    case (f_many)
      call reject(misfit_token, 'too many arguments')
    case (f_name)
      call reject(misfit_token, 'no argument with this name')
    case (f_twice)
      call reject(misfit_token, 'argument given twice')
    case (f_missing)
      call reject(misfit_token, 'argument missing')
    case (f_type)
      call reject(misfit_token, 'argument has the wrong type')
    case (f_kind)
      call reject(misfit_token, 'argument has the wrong kind')
    case (f_rank)
      call reject(misfit_token, 'argument has the wrong rank')
    case (f_allocatable)
      call reject(misfit_token, 'not allocatable')
    case (f_pointer)
      call reject(misfit_token, 'no pointer')
    case (f_changed)
      call reject(misfit_token, 'the procedure changes this argument, it has to be a variable')
    case default
      call reject(misfit_token, 'needs a procedure')
    end select
  end subroutine reject_misfit

  function dummy_number(procedure, name) result(number)          ! 0: none
    integer, intent(in) :: procedure, name
    integer :: number, e, i
    number = 0
    if (symbol(procedure)%inner == 0) return
    e = scope(symbol(procedure)%inner)%first
    do i = 1, symbol(procedure)%arguments
      if (entry(e)%name == name) number = i
      e = entry(e)%next
    end do
  end function dummy_number

  subroutine check_slots(procedure, count, slot)
    integer, intent(in) :: procedure, count
    integer, intent(in) :: slot(:)
    integer :: e, i, dummy
    e = 0
    if (count > 0) e = scope(symbol(procedure)%inner)%first
    do i = 1, count
      dummy = entry(e)%symbol
      if (slot(i) == 0) then
        if (.not. symbol(dummy)%is_optional) call miss(f_missing, misfit_token)
      else if (node(slot(i))%kind /= e_alternate) then
        call check_argument(slot(i), dummy, symbol(procedure)%is_elemental)
      end if
      if (misfit > 0) return
      e = entry(e)%next
    end do
  end subroutine check_slots

  subroutine check_argument(actual, dummy, is_elemental)
    integer, intent(in) :: actual, dummy
    logical, intent(in) :: is_elemental
    integer :: t, base, wanted
    t = node(actual)%token
    base = types(node(actual)%type)%base
    if (symbol(dummy)%is_procedure .or. is_procedure_kind(dummy)) then
      if (base /= b_procedure .and. base /= b_nothing) call miss(f_procedure, t)
      return
    end if
    wanted = symbol(dummy)%type
    if (wanted == 0) return
    if (base == b_nothing) then
      if (.not. (symbol(dummy)%is_pointer .or. symbol(dummy)%is_allocatable .or. symbol(dummy)%is_optional)) call miss(f_pointer, t)
      return
    end if
    if (base == b_procedure .and. symbol(dummy)%rank == 0 .and. symbol(dummy)%intent == intent_none .and. .not. is_limited) return
    if (.not. types_fit(node(actual)%type, wanted)) then
      call miss(f_type, t)
      if (types(wanted)%base == base .and. base /= b_derived) call miss(f_kind, t)
      return
    end if
    call check_rank(actual, dummy, is_elemental)
    if (misfit > 0) return
    if (symbol(dummy)%is_allocatable .and. .not. can_be_allocated(actual)) call miss(f_allocatable, t)
    if (symbol(dummy)%is_pointer .and. .not. fits_pointer(actual, dummy)) call miss(f_pointer, t)
    if (symbol(dummy)%intent == intent_in .or. symbol(dummy)%intent == intent_none .or. symbol(dummy)%is_pointer) return
    if (.not. is_variable(actual)) call miss(f_changed, t)
  end subroutine check_argument

  subroutine check_rank(actual, dummy, is_elemental)
    integer, intent(in) :: actual, dummy
    logical, intent(in) :: is_elemental
    integer :: n
    if (symbol(dummy)%rank == any_rank) return
    if (node(actual)%rank == symbol(dummy)%rank) return
    if (is_elemental .and. symbol(dummy)%rank == 0) return
    if (.not. is_limited .and. symbol(dummy)%rank > 0 .and. .not. symbol(dummy)%is_allocatable .and. &
        .not. symbol(dummy)%is_pointer) then
      if (symbol(dummy)%shape == a_explicit .or. symbol(dummy)%shape == a_assumed_size) then   ! elements in their order
        if (node(actual)%rank /= 0) return
        n = actual
        if (node(n)%kind == e_substring) n = node(n)%child
        if (node(n)%kind == e_images) n = node(n)%child
        if (node(n)%kind == e_element) return
        if (types(node(actual)%type)%base == b_character .or. types(symbol(dummy)%type)%base == b_any) return
      end if
    end if
    call miss(f_rank, node(actual)%token)
  end subroutine check_rank

  function has_attribute(n, wants_pointer) result(answer)        ! pointer or allocatable, of the last part of n
    integer, intent(in) :: n
    logical, intent(in) :: wants_pointer
    logical :: answer
    integer :: s, a
    answer = .false.
    a = n
    if (node(a)%kind == e_images) a = node(a)%child
    if (node(a)%kind /= e_name .and. node(a)%kind /= e_member .and. node(a)%kind /= e_call) return
    s = node(a)%symbol
    if (s == 0) return
    if (node(a)%kind == e_call) then
      s = interface_of(s)
      if (s > 0) s = symbol(s)%result
      if (s == 0) return
    end if
    if (wants_pointer) answer = symbol(s)%is_pointer
    if (.not. wants_pointer) answer = symbol(s)%is_allocatable
  end function has_attribute

  function can_be_allocated(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    answer = has_attribute(n, .false.) .and. node(n)%kind /= e_call
  end function can_be_allocated

  function fits_pointer(actual, dummy) result(answer)            ! a pointer, or a target for a pointer that stays as it is
    integer, intent(in) :: actual, dummy
    logical :: answer
    answer = has_attribute(actual, .true.) .or. symbol(dummy)%intent == intent_in
  end function fits_pointer

  recursive function is_variable(n) result(answer)   ! something that may be changed
    integer, intent(in) :: n
    logical :: answer
    integer :: s
    answer = .false.
    s = node(n)%symbol
    select case (node(n)%kind)
    case (e_name)
      if (symbol(s)%kind /= s_variable .or. symbol(s)%is_fixed) return
      answer = symbol(s)%intent /= intent_in .or. symbol(s)%is_pointer
    case (e_member)
      if (s == 0) then                               ! x%re
        answer = is_variable(node(n)%child)
      else
        answer = symbol(s)%is_pointer
        if (.not. answer) answer = is_variable(node(n)%child)
      end if
    case (e_element, e_part, e_substring, e_images)
      answer = is_variable(node(n)%child)
    case (e_call)
      answer = has_attribute(n, .true.)
    end select
  end function is_variable

end module references
