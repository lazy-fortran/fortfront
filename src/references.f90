! What a name in a program refers to: components, the procedure behind a generic name, a pointer or a binding, and whether the arguments
! of a call fit. The types of the arguments are known before.
module references
  use, intrinsic :: iso_fortran_env, only: int64
  use fortran_tokens, only: spelling, token, is_lost
  use buffers, only: open_buffer, put_decimal
  use names, only: enter_name, enter_text, put_name
  use messages, only: reject, is_linked, is_extended, add_detail, detail, default_integer, default_real, default_double
  use tree, only: e_intrinsic, node, e_name, e_member, e_element, e_part, e_substring, e_call, e_named, e_alternate, e_images, &
                  e_section, e_choice, e_empty
  use expressions, only: operator_at, op_defined
  use array_sizes, only: count_elements
  use intrinsics, only: intrinsic
  use symbols, only: tell_types
  use symbols, only: global_scope, is_unsigned, b_unknown, s_unknown, access_private, current_scope, symbol, types, find_in, &
               find_outward, &
               scope, entry, &
                     specific, is_procedure_kind, b_character, b_integer, b_real, b_complex, b_derived, b_any, &
                     b_nothing, b_procedure, any_rank, s_variable, &
                     s_component, s_intrinsic, s_generic, s_binding, intent_in, intent_none, a_explicit, &
                     a_assumed_size, a_assumed
  implicit none
  private
  public :: concurrent_loops, is_inside, is_in_pure, need_pure, is_hidden, is_protected
  public :: fits_procedure, dummy_number
  public :: is_unknown, result_of
  public :: open_references, operator_name, n_assignment, find_component, is_extension, interface_of, procedure_named, &
            first_binding, replaced_binding, find_replacement, find_bound_specific, &
            choose_specific, check_arguments, types_fit, takes_any, same_types, is_variable, intrinsic_named, intrinsic_behind, &
            is_procedure_value, can_be_allocated, has_attribute, next_choice, n_kind, n_len, n_re, n_im

  integer :: operator_names(20), n_assignment
  integer :: n_kind, n_len, n_re, n_im

  integer :: concurrent_loops = 0                    ! around the statement

  integer, parameter :: slot_limit = 1000
  integer, parameter :: f_many = 1, f_name = 2, f_twice = 3, f_missing = 4, f_type = 5, f_rank = 6, f_allocatable = 7, &
                        f_changed = 8, f_procedure = 9, f_pointer = 10, f_kind = 11, f_size = 12, f_length = 13, &
                        f_interface = 14, f_label = 15, f_no_label = 16
  integer :: misfit, misfit_token                    ! reason and place, if the arguments do not fit
  integer :: misfit_type, misfit_rank                ! of the argument
  integer :: misfit_dummy
  logical :: is_choice = .false.                     ! between the specific procedures of a generic name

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
    s = find_seen(type, name, current_scope)
    t = type
    do while (t > 0 .and. s == 0)                    ! a private one of another module, for the message
      e = 0
      if (symbol(t)%inner > 0) e = find_in(symbol(t)%inner, name)
      if (e > 0) s = entry(e)%symbol
      t = symbol(t)%parent
    end do
  end function find_component

  function find_seen(type, name, place) result(s)    ! the same, without private ones of modules that the scope place is not in
    integer, intent(in) :: type, name, place
    integer :: s, t, e
    s = 0
    t = type
    do while (t > 0)
      e = 0
      if (symbol(t)%inner > 0) e = find_in(symbol(t)%inner, name)
      if (e > 0) then
        s = entry(e)%symbol
        if (entry(e)%access == access_private) then
          if (.not. is_within(place, symbol(t)%scope)) s = 0
        end if
        if (s > 0) return
      end if
      t = symbol(t)%parent
    end do
  end function find_seen

  ! A procedure of a type replaces that of the same name in an extended type, if its module can see it. Otherwise it is a new
  ! one, and those who see only the private one still get that
  function first_binding(b) result(first)            ! the one that b replaces, directly or not, or b itself
    integer, intent(in) :: b
    integer :: first, above
    first = b
    above = b
    do while (above > 0)
      above = replaced_binding(first)
      if (above == 0) return
      if (symbol(above)%kind /= s_binding) return
      first = above
    end do
  end function first_binding

  function replaced_binding(b) result(s)             ! by the procedure b of a type. 0: none
    integer, intent(in) :: b
    integer :: s, type
    s = 0
    type = scope(symbol(b)%scope)%owner
    if (symbol(type)%parent == 0) return
    s = find_seen(symbol(type)%parent, symbol(b)%name, symbol(type)%scope)
    if (s > 0) return
    s = find_component(symbol(type)%parent, symbol(b)%name)            ! a private and deferred one: nobody else could complete the type
    if (s == 0) return
    if (.not. symbol(s)%is_deferred) s = 0
  end function replaced_binding

  function find_replacement(type, b) result(s)       ! what an object of the type has for the procedure b of an extended type
    integer, intent(in) :: type, b
    integer :: s, t, e, first
    s = b
    if (symbol(b)%kind /= s_binding) return
    first = first_binding(b)
    t = type
    do while (t > 0)
      e = 0
      if (symbol(t)%inner > 0) e = find_in(symbol(t)%inner, symbol(b)%name)
      if (e > 0) then
        s = entry(e)%symbol
        if (symbol(s)%kind == s_binding) then
          if (first_binding(s) == first) return
        end if
      end if
      t = symbol(t)%parent
    end do
    s = b
  end function find_replacement

  function find_bound_specific(i, type) result(s)    ! of a generic name of a type, for an object of this type. 0: not known
    integer, intent(in) :: i, type
    integer :: s
    s = find_seen(scope(specific(i)%scope)%owner, specific(i)%name, specific(i)%scope)
    if (s > 0) s = find_replacement(type, s)
  end function find_bound_specific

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
    answer = types(a)%base == b_unknown .or. types(b)%base == b_unknown
    if (answer) return
    answer = types(a)%base == types(b)%base .and. types(a)%symbol == types(b)%symbol
    if (.not. answer .and. types(a)%base == b_derived .and. types(b)%base == b_derived) then
      answer = symbol(types(a)%symbol)%is_sequence .and. symbol(types(b)%symbol)%is_sequence .and. &
               symbol(types(a)%symbol)%name == symbol(types(b)%symbol)%name
    end if
    if (answer) answer = is_unsigned(a) .eqv. is_unsigned(b)
    if (answer) answer = types(a)%kind == types(b)%kind .or. types(a)%kind == 0 .or. types(b)%kind == 0
  end function same_types

  function types_fit(actual, dummy) result(answer)   ! the first one where the second one is expected
    integer, intent(in) :: actual, dummy
    logical :: answer
    answer = same_types(actual, dummy)
    if (types(dummy)%base == b_any .or. types(actual)%base == b_nothing) answer = .true.
    if (types(dummy)%base == b_unknown .or. types(actual)%base == b_unknown) answer = .true.
    if (answer) return
    if (types(dummy)%base /= b_derived .or. types(actual)%base /= b_derived) return
    if (types(dummy)%is_class) answer = is_extension(types(actual)%symbol, types(dummy)%symbol) .or. &
                                        symbol(types(actual)%symbol)%is_incomplete
  end function types_fit

  function takes_any(actual, pointer) result(answer) ! class(*) as target of a pointer to a type with sequence (10.2.2.2)
    integer, intent(in) :: actual, pointer
    logical :: answer
    answer = types(actual)%base == b_any .and. types(pointer)%base == b_derived
    if (answer) answer = symbol(types(pointer)%symbol)%is_sequence
  end function takes_any

  ! ------ Procedures

  function intrinsic_named(name) result(s)           ! 0: none
    integer, intent(in) :: name
    integer :: s, e
    s = 0
    e = find_in(1, name)
    if (e == 0) return
    if (symbol(entry(e)%symbol)%kind == s_intrinsic) s = entry(e)%symbol
  end function intrinsic_named

  function intrinsic_behind(generic) result(s)       ! that a generic name extends. 0: none
    integer, intent(in) :: generic
    integer :: s
    s = 0
    if (symbol(generic)%kind == s_generic) s = int(symbol(generic)%value)      ! of an intrinsic module
    if (s == 0) s = intrinsic_named(symbol(generic)%name)
  end function intrinsic_behind

  function procedure_named(place, name) result(s)    ! seen from a scope. 0: none
    integer, intent(in) :: place, name
    integer :: s
    s = find_outward(place, name)
    if (s == 0) return
    if (symbol(s)%kind == s_generic) s = symbol(s)%result
  end function procedure_named

  function result_of(s) result(r)                    ! the symbol with the type of what the function s gives
    integer, intent(in) :: s
    integer :: r
    r = interface_of(s)
    if (r == 0) r = s
    if (symbol(r)%result > 0) r = symbol(r)%result
  end function result_of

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
    if (r > 0) then
      if (symbol(r)%kind == s_unknown) r = 0
    end if
    if (r > 0) r = interface_of(r)
  end function interface_of

  function is_procedure_value(n) result(answer)      ! a name or component that stands for a procedure
    integer, intent(in) :: n
    logical :: answer
    integer :: s
    answer = .false.
    if (node(n)%kind == e_call .and. node(n)%type > 0) answer = types(node(n)%type)%base == b_procedure       ! as result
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
    is_choice = .true.
    call try_specific(generic, n, object, type, s)
    is_choice = .false.
  end subroutine choose_specific

  recursive subroutine try_specific(generic, n, object, type, s)
    integer, intent(in) :: generic, n, object, type
    integer, intent(out) :: s
    integer :: i, candidate, procedure, round
    logical :: fits
    do round = 1, 2
      i = symbol(generic)%first_specific
      do while (i > 0)
        candidate = specific(i)%symbol
        if (candidate == 0 .and. type > 0) candidate = find_bound_specific(i, type)
        if (candidate == 0 .and. type == 0) candidate = procedure_named(specific(i)%scope, specific(i)%name)
        if (candidate > 0) then
          if (symbol(candidate)%kind == s_unknown) then
            if (round == 2) then
              s = candidate
              return
            end if
          else if (symbol(candidate)%kind == s_generic) then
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
    if (is_choice) then                              ! a dummy procedure can be known only by its use in the text to come
      is_choice = .false.
      call try_specific(generic, n, object, type, s)
    end if
  end subroutine try_specific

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
    if (is_choice .and. symbol(procedure)%kind == s_intrinsic) fits = fits_specific(n, procedure)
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
    if (is_linked .and. misfit > 0 .and. is_procedure_kind(procedure)) then
      if (symbol(procedure)%is_external .and. symbol(procedure)%scope == global_scope) misfit = 0          ! as old programs do
    end if
    fits = misfit == 0
    if (.not. fits .and. .not. is_silent) call reject_misfit()
  end subroutine check_arguments

  ! A specific intrinsic function in a generic interface takes one type only (16.8), which its name tells
  function fits_specific(n, s) result(answer)
    integer, intent(in) :: n, s
    logical :: answer
    integer :: a, first, base, kind
    character(len=1) :: c1, c2
    answer = .true.
    a = node(node(n)%child)%next
    if (a == 0) return
    if (node(a)%kind == e_named) a = node(a)%child
    if (node(a)%type <= 0) return
    if (types(node(a)%type)%base == b_unknown) return
    first = spelling%first(symbol(s)%name)
    if (spelling%first(symbol(s)%name + 1) - first < 3) return
    c1 = spelling%text%c(first)
    c2 = spelling%text%c(first + 1)
    base = b_real
    kind = default_real
    select case (c1)
    case ('i')                                       ! iabs, idim, isign, but idint, idnint, ifix, int
      base = b_integer
      kind = default_integer
      if (c2 == 'd' .and. spelling%text%c(first + 3) /= 'm') then
        base = b_real
        kind = default_double
      end if
      if (c2 == 'f' .or. c2 == 'n') then
        base = b_real
        kind = default_real
      end if
      if (c2 == 'c') return
    case ('m', 'f')                                  ! mod, max0, min1, float
      if (c1 == 'f' .or. c2 == 'o' .or. spelling%text%c(first + 3) == '0') then
        base = b_integer
        kind = default_integer
      end if
    case ('l')
      return
    case ('a')                                       ! amax0, amin0 and aimag, all others are real
      if (c2 == 'i' .and. spelling%text%c(first + 2) == 'm') base = b_complex
      if (c2 == 'm' .and. spelling%text%c(first + 4) == '0') then
        base = b_integer
        kind = default_integer
      end if
    case ('d')                                       ! all but dim, dprod
      if (c2 /= 'p' .and. spelling%text%c(first + 2) /= 'm') kind = default_double
      if (c2 == 'c' .and. spelling%text%c(first + 3) == 'n') base = b_complex
    case ('c')                                       ! cabs, ccos, conjg, cdabs, but cos and cosh
      if (c2 == 'h') return
      if (c2 /= 'o' .or. spelling%text%c(first + 2) == 'n') base = b_complex
      if (c2 == 'd') kind = default_double
    case ('s')
      if (c2 == 'n') kind = default_double           ! sngl
    case ('z')
      base = b_complex
      kind = default_double
    end select
    answer = types(node(a)%type)%base == base .and. types(node(a)%type)%kind == kind
  end function fits_specific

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
      call open_buffer(detail, 100)
      call put_name(detail, spelling, symbol(misfit_dummy)%name)
      call reject(misfit_token, 'argument missing')
    case (f_type)
      call tell_types(misfit_type, ' instead of ', (symbol(misfit_dummy)%type))
      call reject(misfit_token, 'argument has the wrong type')
    case (f_kind)
      call tell_types(misfit_type, ' instead of ', (symbol(misfit_dummy)%type))
      call reject(misfit_token, 'argument has the wrong kind')
    case (f_rank)
      if (misfit_rank >= 0 .and. symbol(misfit_dummy)%rank >= 0) then
        call open_buffer(detail, 100)
        call put_decimal(detail, int(misfit_rank, int64))
        call add_detail(' instead of ')
        call put_decimal(detail, int(symbol(misfit_dummy)%rank, int64))
      end if
      call reject(misfit_token, 'argument has the wrong rank')
    case (f_allocatable)
      call reject(misfit_token, 'not allocatable')
    case (f_pointer)
      call reject(misfit_token, 'no pointer')
    case (f_changed)
      call reject(misfit_token, 'the procedure changes this argument, it has to be a variable')
    case (f_size)
      call reject(misfit_token, 'the array has too few elements')
    case (f_length)
      call reject(misfit_token, 'the text is too short')
    case (f_label)
      call reject(misfit_token, 'the procedure expects a value, not a label')
    case (f_no_label)
      call reject(misfit_token, 'the procedure expects a label')
    case (f_interface)
      call reject(misfit_token, 'a procedure with other arguments or another result is expected')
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
        misfit_dummy = dummy
        if (.not. symbol(dummy)%is_optional) call miss(f_missing, misfit_token)
      else if (node(slot(i))%kind == e_alternate) then
        if (.not. symbol(dummy)%is_star) call miss(f_label, (node(slot(i))%token))
      else if (symbol(dummy)%is_star) then
        call miss(f_no_label, (node(slot(i))%token))
      else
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
    misfit_type = node(actual)%type
    misfit_rank = node(actual)%rank
    misfit_dummy = dummy
    if (base == b_unknown) return
    if (can_be_absent(actual) .and. .not. symbol(dummy)%is_optional) then
      call miss(f_missing, t)
      return
    end if
    if (symbol(dummy)%is_procedure .or. is_procedure_kind(dummy)) then
      if (base /= b_procedure .and. base /= b_nothing) call miss(f_procedure, t)
      if (base == b_procedure) then
        if (.not. fits_procedure(actual, dummy)) call miss(f_interface, t)
      end if
      return
    end if
    wanted = symbol(dummy)%type
    if (wanted == 0 .or. base == b_unknown) return
    if (types(wanted)%base == b_unknown) return
    if (base == b_nothing) then
      if (node(actual)%kind == e_intrinsic) then     ! null(x) has the type and the rank of x
        t = node(node(actual)%child)%next
        if (t > 0) then
          if (.not. types_fit(node(t)%type, wanted)) call miss(f_type, node(actual)%token)
          if (node(t)%rank /= symbol(dummy)%rank .and. symbol(dummy)%rank >= 0) call miss(f_rank, node(actual)%token)
          if (misfit > 0) return
        end if
        t = node(actual)%token
      end if
      if (.not. (symbol(dummy)%is_pointer .or. symbol(dummy)%is_allocatable .or. symbol(dummy)%is_optional)) call miss(f_pointer, t)
      return
    end if
    if (base == b_procedure .and. symbol(dummy)%rank == 0 .and. symbol(dummy)%intent == intent_none .and. .not. is_choice) return
    if (.not. types_fit(node(actual)%type, wanted)) then
      if (types(wanted)%base == base .and. base /= b_derived) then
        if (.not. symbol(dummy)%has_any_kind) call miss(f_kind, t)
      else if (.not. symbol(dummy)%has_any_type) then
        call miss(f_type, t)
      end if
      if (misfit > 0) return
    end if
    if (.not. symbol(dummy)%has_any_rank) call check_rank(actual, dummy, is_elemental)
    if (misfit == 0 .and. .not. symbol(dummy)%has_any_rank) call check_size(actual, dummy)
    if (misfit > 0) return
    if (symbol(dummy)%is_allocatable .and. .not. can_be_allocated(actual)) call miss(f_allocatable, t)
    if (symbol(dummy)%is_pointer .and. .not. fits_pointer(actual, dummy)) call miss(f_pointer, t)
    if (symbol(dummy)%intent == intent_in .or. symbol(dummy)%intent == intent_none .or. symbol(dummy)%is_pointer) return
    if (.not. is_variable(actual)) call miss(f_changed, t)
    if (node(actual)%kind == e_part .and. .not. is_elemental) then
      if (has_list_of_indices(actual)) call miss(f_changed, t)
    end if
  end subroutine check_argument

  function has_list_of_indices(n) result(answer)     ! a([3, 1, 1])
    integer, intent(in) :: n
    logical :: answer
    integer :: i
    answer = .false.
    i = node(node(n)%child)%next
    do while (i > 0)
      if (node(i)%kind /= e_section .and. node(i)%rank > 0) answer = .true.
      i = node(i)%next
    end do
  end function has_list_of_indices

  ! A procedure for an argument or pointer s that has a known interface
  function fits_procedure(n, s) result(answer)
    integer, intent(in) :: n, s
    logical :: answer
    integer :: a, b
    answer = .true.
    if (node(n)%kind /= e_name .and. node(n)%kind /= e_member) return
    if (node(n)%symbol == 0) return
    b = interface_of(s)
    if (symbol(node(n)%symbol)%kind == s_intrinsic) then
      if (b == 0) return
      if (symbol(b)%arguments < 0 .or. .not. is_procedure_kind(b)) return
      a = int(symbol(node(n)%symbol)%value)
      answer = symbol(b)%result > 0 .and. symbol(b)%arguments >= intrinsic(a)%fewest .and. symbol(b)%arguments <= intrinsic(a)%most
      return
    end if
    a = interface_of(node(n)%symbol)
    if (a == 0 .or. b == 0) return
    if (is_choice .and. symbol(b)%arguments < 0 .and. symbol(a)%arguments >= 0 .and. symbol(result_of(s))%type > 0) then
      answer = symbol(a)%result > 0                  ! real(8), external :: f
      if (answer) answer = same_types(symbol(symbol(a)%result)%type, symbol(result_of(s))%type)
    end if
    if (symbol(a)%arguments < 0 .or. symbol(b)%arguments < 0) return
    if (.not. is_procedure_kind(a) .or. .not. is_procedure_kind(b)) return
    if (symbol(node(n)%symbol)%kind == s_component .and. .not. symbol(node(n)%symbol)%is_procedure) return
    answer = same_interface(a, b)
    if (symbol(b)%is_pure .and. .not. symbol(a)%is_pure) answer = .false.
  end function fits_procedure

  function same_interface(a, b) result(answer)       ! arguments and result, whatever their names are
    integer, intent(in) :: a, b
    logical :: answer
    integer :: i, x, y
    answer = symbol(a)%arguments == symbol(b)%arguments .and. (symbol(a)%result > 0 .eqv. symbol(b)%result > 0)
    if (.not. answer) return
    if (symbol(a)%result > 0) answer = same_object(symbol(a)%result, symbol(b)%result)
    if (symbol(a)%arguments == 0) return
    x = scope(symbol(a)%inner)%first
    y = scope(symbol(b)%inner)%first
    do i = 1, symbol(a)%arguments
      if (.not. is_lost(symbol(entry(x)%symbol)%name) .and. .not. is_lost(symbol(entry(y)%symbol)%name)) then
        if (.not. same_object(entry(x)%symbol, entry(y)%symbol)) answer = .false.
        if (symbol(entry(x)%symbol)%intent /= symbol(entry(y)%symbol)%intent) answer = .false.
        if (symbol(entry(x)%symbol)%is_optional .neqv. symbol(entry(y)%symbol)%is_optional) answer = .false.
        if (symbol(entry(x)%symbol)%is_value .neqv. symbol(entry(y)%symbol)%is_value) answer = .false.
      end if
      x = entry(x)%next
      y = entry(y)%next
    end do
  end function same_interface

  function same_object(a, b) result(answer)          ! arguments or results that can stand for each other
    integer, intent(in) :: a, b
    logical :: answer
    integer :: t, u
    answer = symbol(a)%is_procedure .or. is_procedure_kind(a)
    if (answer .or. symbol(b)%is_procedure .or. is_procedure_kind(b)) return
    t = symbol(a)%type
    u = symbol(b)%type
    answer = t == 0 .or. u == 0
    if (answer) return
    answer = symbol(a)%rank == symbol(b)%rank .and. (symbol(a)%is_pointer .eqv. symbol(b)%is_pointer) .and. &
             (symbol(a)%is_allocatable .eqv. symbol(b)%is_allocatable) .and. (types(t)%is_class .eqv. types(u)%is_class)
    if (answer) answer = same_types(t, u) .or. types(t)%base == b_any .or. types(u)%base == b_any
  end function same_object

  subroutine check_rank(actual, dummy, is_elemental)
    integer, intent(in) :: actual, dummy
    logical, intent(in) :: is_elemental
    integer :: n
    if (symbol(dummy)%rank == any_rank) return
    if (node(actual)%rank == symbol(dummy)%rank) return
    if (is_elemental .and. symbol(dummy)%rank == 0) return
    if (symbol(dummy)%rank > 0 .and. .not. symbol(dummy)%is_allocatable .and. &
        .not. symbol(dummy)%is_pointer) then
      if (symbol(dummy)%shape == a_explicit .or. symbol(dummy)%shape == a_assumed_size) then   ! elements in their order
        if (node(actual)%rank /= 0) return
        n = actual
        if (node(n)%kind == e_substring) n = node(n)%child
        if (node(n)%kind == e_images) n = node(n)%child
        if (node(n)%kind == e_element) then
          if (has_order((node(n)%child)) .or. types(node(actual)%type)%base == b_character) return
        end if
        if (types(node(actual)%type)%base == b_character .or. types(symbol(dummy)%type)%base == b_any) return
      end if
    end if
    call miss(f_rank, node(actual)%token)
  end subroutine check_rank

  function has_order(a) result(answer)               ! the elements of the array stand behind each other
    integer, intent(in) :: a
    logical :: answer
    integer :: s
    answer = .true.
    if (node(a)%kind /= e_name .and. node(a)%kind /= e_member) return
    s = node(a)%symbol
    if (s == 0) return
    answer = .not. symbol(s)%is_pointer .and. (symbol(s)%argument == 0 .or. symbol(s)%shape /= a_assumed .or. &
                                               symbol(s)%is_allocatable)
  end function has_order

  subroutine check_size(actual, dummy)               ! an array or text that is larger than what is given for it
    integer, intent(in) :: actual, dummy
    integer(int64) :: count
    integer :: length, wanted
    length = types(node(actual)%type)%length
    wanted = types(symbol(dummy)%type)%length
    if (types(node(actual)%type)%base == b_character .and. types(symbol(dummy)%type)%base == b_character) then
      if (node(actual)%rank == 0 .and. symbol(dummy)%rank == 0 .and. length >= 0 .and. length < wanted .and. &
          .not. is_extended) call miss(f_length, node(actual)%token)         ! gfortran only warns
      if (length /= wanted) return
    end if
    if (symbol(dummy)%rank <= 0 .or. symbol(dummy)%shape /= a_explicit .or. node(actual)%rank <= 0) return
    call count_elements(actual, count)
    if (count >= 0 .and. count < symbol(dummy)%elements) call miss(f_size, node(actual)%token)
  end subroutine check_size

  function is_unknown(n) result(answer)              ! nothing is known about this value
    integer, intent(in) :: n
    logical :: answer
    answer = .false.
    if (node(n)%type > 0) answer = types(node(n)%type)%base == b_unknown
  end function is_unknown

  recursive function has_attribute(n, wants_pointer) result(answer)        ! pointer or allocatable, of the last part of n
    integer, intent(in) :: n
    logical, intent(in) :: wants_pointer
    logical :: answer
    integer :: s, a
    answer = is_unknown(n)
    if (answer) return
    a = n
    if (node(a)%kind == e_choice) then               ! an argument (c ? x : y): that of all values
      a = node(node(a)%child)%next
      answer = .true.
      do while (a > 0)
        if (node(a)%kind /= e_empty) then
          if (.not. has_attribute(a, wants_pointer)) answer = .false.
        end if
        a = next_choice(a)
      end do
      return
    end if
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

  function next_choice(value) result(next)           ! behind this value of (c ? x : d ? y : z). 0: none
    integer, intent(in) :: value
    integer :: next
    next = node(value)%next
    if (next == 0) return
    if (node(next)%next > 0) next = node(next)%next
  end function next_choice

  function can_be_absent(n) result(answer)           ! (c ? x : .nil.)
    integer, intent(in) :: n
    logical :: answer
    integer :: a
    answer = .false.
    if (node(n)%kind /= e_choice) return
    a = node(node(n)%child)%next
    do while (a > 0)
      if (node(a)%kind == e_empty) answer = .true.
      a = next_choice(a)
    end do
  end function can_be_absent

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

  function is_inside(place) result(answer)           ! whether the current scope is this one or in it
    integer, intent(in) :: place
    logical :: answer
    answer = is_within(current_scope, place)
  end function is_inside

  function is_within(inner, place) result(answer)
    integer, intent(in) :: inner, place
    logical :: answer
    integer :: p
    answer = .false.
    p = inner
    do while (p > 0 .and. .not. answer)
      answer = p == place
      p = scope(p)%outer
    end do
  end function is_within

  ! Whether the statement stands in a pure procedure, or in one within it. s > 0: and the variable s comes from outside of it
  function is_in_pure(s) result(answer)
    integer, intent(in) :: s
    logical :: answer
    integer :: p, e
    answer = .false.
    p = current_scope
    do while (p > 0 .and. .not. answer)
      if (s > 0) then
        if (symbol(s)%scope == p) return
        e = find_in(p, symbol(s)%name)               ! arguments of a procedure whose interface stands elsewhere
        if (e > 0) then
          if (entry(e)%symbol == s) return
        end if
      end if
      if (scope(p)%owner > 0 .and. .not. scope(p)%is_block) then
        if (is_procedure_kind(scope(p)%owner)) answer = symbol(scope(p)%owner)%is_pure
      end if
      p = scope(p)%outer
    end do
  end function is_in_pure

  subroutine need_pure(s, t)                         ! the procedure s is called at t
    integer, intent(in) :: s, t
    integer :: p
    if (s == 0) return
    if (concurrent_loops == 0 .and. .not. is_in_pure(0)) return
    p = interface_of(s)
    if (p == 0) return
    if (.not. symbol(p)%is_pure .and. symbol(p)%kind /= s_intrinsic) call reject(t, 'the procedure has to be pure here')
  end subroutine need_pure

  ! A private component or procedure of a type from another module
  function is_hidden(type, name) result(answer)
    integer, intent(in) :: type, name
    logical :: answer
    integer :: t, e
    answer = .false.
    t = type
    do while (t > 0)
      e = 0
      if (symbol(t)%inner > 0) e = find_in(symbol(t)%inner, name)
      if (e > 0) then
        answer = .false.
        if (entry(e)%access == access_private) answer = .not. is_inside(symbol(t)%scope)
        if (.not. answer) return
      end if
      t = symbol(t)%parent
    end do
  end function is_hidden

  function is_protected(s) result(answer)            ! from outside of its module
    integer, intent(in) :: s
    logical :: answer
    answer = symbol(s)%is_protected
    if (answer) answer = .not. is_inside(symbol(s)%scope)
  end function is_protected

  recursive function is_variable(n) result(answer)   ! something that may be changed
    integer, intent(in) :: n
    logical :: answer
    integer :: s
    answer = is_unknown(n)
    if (answer) return
    s = node(n)%symbol
    select case (node(n)%kind)
    case (e_name)
      if (symbol(s)%kind /= s_variable .or. symbol(s)%is_fixed) return
      if (is_protected(s) .and. .not. symbol(s)%is_pointer) return
      if (is_in_pure(s)) return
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
    case (e_choice)
      s = node(node(n)%child)%next
      answer = .true.
      do while (s > 0)
        if (node(s)%kind /= e_empty) then
          if (.not. is_variable(s)) answer = .false.
        end if
        s = next_choice(s)
      end do
    end select
  end function is_variable

end module references
