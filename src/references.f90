! What a name in a program refers to: components, the procedure behind a generic name, a pointer or a binding, and whether the arguments
! of a call fit. The types of the arguments are known before.
module references
  use, intrinsic :: iso_fortran_env, only: int64
  use loop_calls, only: note_loop_call, note_change
  use symbols, only: usual_type
  use symbols, only: unit_scope
  use symbols, only: sees_unknown
  use symbols, only: l_deferred
  use symbols, only: s_module, s_parameter, intent_out, l_assumed
  use messages, only: object_to, accepts_all, complain, year_at, allows_recursion, need_standard
  use fortran_tokens, only: spelling, source_text, token, is_lost, statement, statements, statement_of, symbol_code, &
      k_name, k_symbol, k_end, &
      k_hollerith, k_dotted, k_integer
  use directive_constructs, only: closing, d_parallel, d_do, d_simd, d_target, d_teams, d_loop, d_distribute
  use buffers, only: open_buffer, put_decimal
  use names, only: enter_name, enter_text, put_name
  use messages, only: find_file, is_same_file, reject, is_linked, is_extended, add_detail, detail, default_integer, &
      default_real, default_double
  use symbols, only: b_logical
  use tree, only: new_node
  use tree, only: e_literal, e_intrinsic, node, e_name, e_member, e_element, e_part, e_substring, e_call, e_named, e_alternate, &
      e_images, &
                  e_section, e_choice, e_empty
  use expressions, only: operator_at, op_defined, is_symbol
  use array_sizes, only: count_elements, find_bounds_of
  use intrinsics, only: intrinsic, i_int, i_real, i_logical
  use symbols, only: tell_types
  use symbols, only: global_scope, is_unsigned, b_unknown, s_unknown, access_private, current_scope, symbol, types, find_in, &
               find_outward, &
               scope, entry, &
                     specific, is_procedure_kind, b_character, b_integer, b_real, b_complex, b_derived, b_any, &
                     b_nothing, b_procedure, any_rank, s_variable, &
                     s_component, s_intrinsic, s_generic, s_binding, t_procedure, intent_in, intent_none, a_explicit, &
                     a_assumed_size, a_assumed, a_deferred, a_implied, l_unknown, s_function, s_subroutine
  use region_rules, only: check_call_in_region, has_regions
  implicit none
  private
  public :: concurrent_loops, is_inside, is_within, is_in_pure, need_pure, is_hidden, is_hidden_parent, is_protected
  public :: fits_procedure, dummy_number, has_lock, n_lock_type, n_event_type
  public :: note_variant, chosen_variant, dispatching
  public :: convert_argument, has_unknown_target, has_no_specific_name
  public :: is_index_name, is_unknown, result_of, is_target, is_coarray, is_on_other_image, has_list_of_indices
  public :: is_internal, checks_outer, compare_results, has_followers, is_hollerith, are_in_same_file
  public :: compare_values, compare_attributes, compare_dummies
  public :: compare_interfaces, tell_difference, found_difference, found_dummy, note_functions, is_for_procedure, dummy_at, &
      kind_by_use
  public :: open_references, operator_name, is_language_operator, operator_number, n_assignment, find_component, is_extension, &
      interface_of, &
      procedure_named, &
            first_binding, replaced_binding, find_replacement, find_bound_specific, &
            choose_specific, check_arguments, types_fit, takes_any, same_types, is_variable, intrinsic_named, intrinsic_behind, &
            is_procedure_value, can_be_allocated, has_attribute, next_choice, n_kind, n_len, n_re, n_im

  integer :: operator_names(20), n_assignment
  integer :: n_kind, n_len, n_re, n_im

  integer :: concurrent_loops = 0                    ! around the statement

  ! declare variant (v) match (...): a call of base in a fitting place calls v
  type :: variant_record
    integer :: base                                  ! symbol
    integer :: name                                  ! token
    integer :: first, last                           ! tokens of the selectors
  end type variant_record
  integer, parameter :: variant_limit = 500
  type(variant_record) :: variant(variant_limit)
  integer :: variants = 0
  integer :: dispatching = 0                         ! 1: dispatch stands in front of the statement, 2: and forbids variants

  integer, parameter :: slot_limit = 1000
  integer :: n_lock_type, n_event_type
  integer, parameter :: f_many = 1, f_name = 2, f_twice = 3, f_missing = 4, f_type = 5, f_rank = 6, f_allocatable = 7, &
                        f_changed = 8, f_procedure = 9, f_pointer = 10, f_kind = 11, f_size = 12, f_length = 13, &
                        f_interface = 14, f_label = 15, f_no_label = 16, f_order = 17, f_other_length = 18
  integer :: misfit, misfit_token                    ! reason and place, if the arguments do not fit
  integer :: misfit_type, misfit_rank                ! of the argument
  integer :: misfit_dummy
  integer :: found_difference = 0, found_dummy = 0   ! of the last procedure that did not fit
  integer, parameter :: d_sort = 1, d_count = 2, d_pure = 3, d_elemental = 4, d_type = 5, d_rank = 6, d_shape = 7, d_length = 8, &
                        d_intent = 9, d_optional = 10, d_value = 11, d_is_target = 12, d_pointer = 13, d_allocatable = 14, &
                        d_contiguous = 15, d_volatile = 16, d_asynchronous = 17, d_label = 18, d_interface = 19
  logical :: checks_outer = .false.                  ! the call of a procedure behind it in the same file
  logical, public :: needs_sure_fit = .false.        ! a type with this name exists, too
  logical :: is_choice = .false.                     ! between the specific procedures of a generic name
  logical :: has_generic_name = .false.              ! the call that is checked. Then the ranks have to be the same (15.5.5.2)

contains

  !> A variable of lock_type, event_type or with such a part, which has to be a coarray (F2023 C1603, C1608)
  recursive function has_lock(type) result(answer)
    integer, intent(in) :: type
    logical :: answer
    integer :: e, c, s
    answer = .false.
    if (type <= 0) return
    if (types(type)%base /= b_derived) return
    s = types(type)%symbol
    if (symbol(s)%token == 0) then
      answer = symbol(s)%name == n_lock_type .or. symbol(s)%name == n_event_type
      return
    end if
    if (symbol(s)%inner == 0) return
    e = scope(symbol(s)%inner)%first
    do while (e > 0 .and. .not. answer)
      c = entry(e)%symbol
      if (symbol(c)%kind == s_component .and. .not. symbol(c)%is_procedure .and. .not. symbol(c)%is_pointer .and. &
          .not. symbol(c)%is_allocatable .and. symbol(c)%corank == 0) answer = has_lock(symbol(c)%type)
      e = entry(e)%next
    end do
  end function has_lock

  subroutine open_references()                       ! behind open_syntax and before the tokens are read
    integer :: i
    variants = 0
    dispatching = 0
    call enter_text(spelling, 'assignment(=)', n_assignment)
    call enter_text(spelling, 'kind', n_kind)
    call enter_text(spelling, 'len', n_len)
    call enter_text(spelling, 're', n_re)
    call enter_text(spelling, 'im', n_im)
    call enter_text(spelling, 'lock_type', n_lock_type)
    call enter_text(spelling, 'event_type', n_event_type)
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
    call enter_text(spelling, '.not.', operator_names(op_defined))
    do i = op_defined + 1, size(operator_names)
      operator_names(i) = 0
    end do
  end subroutine open_references

  function operator_number(name) result(number)      ! as in expressions.f90, but op_defined for .not. and 0 for an own operator
    integer, intent(in) :: name
    integer :: number, i
    number = 0
    do i = 1, op_defined
      if (operator_names(i) == name) number = i
    end do
  end function operator_number

  function is_language_operator(name) result(answer) ! or the assignment
    integer, intent(in) :: name
    logical :: answer
    answer = name == n_assignment .or. operator_number(name) > 0
  end function is_language_operator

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
      if (answer) answer = .not. (has_private_part(types(a)%symbol) .or. has_private_part(types(b)%symbol))
    end if
    if (answer) answer = is_unsigned(a) .eqv. is_unsigned(b)
    if (answer) answer = types(a)%kind == types(b)%kind .or. types(a)%kind == 0 .or. types(b)%kind == 0
  end function same_types

  function has_private_part(type) result(answer)
    integer, intent(in) :: type
    logical :: answer
    integer :: e
    answer = .false.
    if (symbol(type)%inner == 0) return
    e = scope(symbol(type)%inner)%first
    do while (e > 0 .and. .not. answer)
      answer = entry(e)%access == access_private
      e = entry(e)%next
    end do
  end function has_private_part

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
    integer :: s, outer
    s = find_outward(place, name)
    if (s == 0) return
    if (symbol(s)%kind /= s_generic) return
    outer = scope(symbol(s)%scope)%outer
    s = symbol(s)%result
    if (s == 0 .and. outer > 0) s = find_outward(outer, name)            ! interface p; procedure p, with p of the host
  end function procedure_named

  function has_unknown_target(s) result(answer)      ! procedure(f), pointer :: p with f from an unknown module
    integer, intent(in) :: s
    logical :: answer
    integer :: place, target
    answer = .false.
    if (symbol(s)%target == 0) return
    place = symbol(s)%scope
    if (symbol(s)%kind == s_binding .or. symbol(s)%kind == s_component) place = scope(place)%outer
    target = procedure_named(place, symbol(s)%target)
    answer = target == 0 .and. sees_unknown()
    if (target > 0) answer = symbol(target)%kind == s_unknown
  end function has_unknown_target

  function has_no_specific_name(name) result(answer)
    integer, intent(in) :: name
    logical :: answer
    answer = .true.
    call look_among('abs acos aint alog alog10 anint asin atan cos cosh exp sin sinh sqrt tan tanh dabs dacos dint dlog ', &
                    name, answer)
    call look_among('dlog10 dnint dasin datan dcos dcosh dexp dsin dsinh dsqrt dtan dtanh aimag cabs ccos cexp clog ', &
                    name, answer)
    call look_among('conjg csin csqrt amod atan2 dim sign dmod datan2 ddim dsign dprod iabs mod idim isign nint idnint ', &
                    name, answer)
    call look_among('len index acosh dacosh asinh dasinh atanh datanh dimag dconjg zcos zexp zlog zsin zsqrt cdcos ', &
                    name, answer)
    call look_among('cdexp cdlog cdsin cdsqrt zabs cdabs ', &
                    name, answer)
  end function has_no_specific_name

  subroutine look_among(names, name, is_missing)     ! a blank behind each
    character(len=*), intent(in) :: names
    integer, intent(in) :: name
    logical, intent(inout) :: is_missing
    integer :: first, i, another
    first = 1
    do i = 1, len(names)
      if (names(i:i) /= ' ') cycle
      call enter_text(spelling, names(first:i - 1), another)
      if (another == name) is_missing = .false.
      first = i + 1
    end do
  end subroutine look_among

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
    if (is_choice .and. .not. needs_sure_fit) then   ! a dummy procedure can be known only by its use in the text to come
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
    has_generic_name = is_silent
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
    if (is_linked .and. misfit > 0 .and. is_procedure_kind(procedure) .and. .not. checks_outer) then
      if (symbol(procedure)%is_external .and. symbol(procedure)%scope == global_scope) misfit = 0          ! see outer_calls
    end if
    fits = misfit == 0
    if (is_silent) return
    if (.not. fits) call reject_misfit()
    do i = 1, count
      if (slot(i) > 0) call check_standard(slot(i), dummy_at(procedure, i))
    end do
  end subroutine check_arguments

  subroutine check_standard(actual, dummy)           ! what is right only since some year, and coarrays
    integer, intent(in) :: actual, dummy
    integer :: t
    logical :: is_first                              ! element of an array whose others follow
    t = node(actual)%token
    if (dummy == 0 .or. node(actual)%type <= 0) return
    if (is_unknown(actual)) return
    if (node(actual)%kind == e_name .and. node(actual)%symbol > 0) then
      if (is_internal(node(actual)%symbol) .and. types(node(actual)%type)%base == b_procedure) &
        call need_standard(t, 2008, 'an internal procedure as argument')
    end if
    if (types(node(actual)%type)%base == b_nothing .or. types(node(actual)%type)%base == b_procedure) return
    if (node(actual)%kind == e_call .and. symbol(dummy)%intent > intent_in .and. .not. symbol(dummy)%is_pointer) &
      call need_standard(t, 2008, 'the result of a function as a variable')
    if (symbol(dummy)%is_pointer .and. .not. symbol(dummy)%is_procedure .and. .not. has_attribute(actual, .true.)) &
      call need_standard(t, 2008, 'a target for an argument that is a pointer')
    if (types(node(actual)%type)%base == b_character .and. node(actual)%rank == 0 .and. symbol(dummy)%rank > 0) then
      is_first = node(actual)%kind == e_element
      if (is_first) is_first = has_order(node(actual)%child)
      if (.not. is_first) call need_standard(t, 2003, 'a text for an array')
    end if
    if (symbol(dummy)%corank == 0 .and. symbol(dummy)%is_allocatable .and. symbol(dummy)%intent == intent_out) then
      if (is_coarray(actual)) call reject(t, 'an allocatable coarray stays allocated')
    end if
    if (types(node(actual)%type)%is_class .and. is_on_other_image(actual)) then
      if (symbol(dummy)%type > 0) then
        if (types(symbol(dummy)%type)%is_class) call reject(t, 'a polymorphic value of another image')
      end if
    end if
    if (symbol(dummy)%corank > 0 .and. symbol(dummy)%kind /= s_intrinsic) then
      if (.not. is_coarray(actual) .or. is_on_other_image(actual)) call reject(t, 'needs a coarray')
    end if
  end subroutine check_standard

  ! A specific intrinsic function in a generic interface takes one type only (16.8), which its name tells, for all arguments
  function fits_specific(n, s) result(answer)
    integer, intent(in) :: n, s
    logical :: answer
    integer :: a, value, type, first, base, kind
    character(len=1) :: c1, c2
    a = node(node(n)%child)%next
    answer = a > 0                                   ! each has an argument
    if (a == 0) return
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
    do while (a > 0 .and. answer)
      value = a
      if (node(a)%kind == e_named) value = node(a)%child
      type = node(value)%type
      if (type > 0) then
        if (types(type)%base /= b_unknown) answer = types(type)%base == base .and. types(type)%kind == kind
      end if
      a = node(a)%next
    end do
  end function fits_specific

  !> The node keeps its place among the arguments
  subroutine convert_argument(a, type)
    integer, intent(in) :: a, type
    integer :: value, name, rule, number, word
    call new_node((node(a)%kind), (node(a)%token), value)
    node(value) = node(a)
    node(value)%next = 0
    call new_node(e_name, (node(a)%token), name)
    node(name)%next = value
    rule = i_int
    if (types(type)%base == b_real) rule = i_real
    if (types(type)%base == b_logical) rule = i_logical
    if (rule == i_int) call enter_text(spelling, 'int', word)
    if (rule == i_real) call enter_text(spelling, 'real', word)
    if (rule == i_logical) call enter_text(spelling, 'logical', word)
    node(name)%symbol = intrinsic_named(word)
    number = 1
    do while (intrinsic(number)%rule /= rule)
      number = number + 1
    end do
    node(a)%kind = e_intrinsic
    node(a)%symbol = number
    node(a)%child = name
    node(a)%type = type
  end subroutine convert_argument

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
    case (f_order)
      call object_to(misfit_token, 'an argument with volatile or asynchronous takes no part of an array without its shape')
    case (f_size)
      call reject(misfit_token, 'the array has too few elements')
    case (f_length)
      call reject(misfit_token, 'the text is too short')
    case (f_other_length)
      call reject(misfit_token, 'the texts have to be as long as those of the argument')
    case (f_label)
      call reject(misfit_token, 'the procedure expects a value, not a label')
    case (f_no_label)
      call reject(misfit_token, 'the procedure expects a label')
    case (f_interface)
      call tell_difference(found_difference, found_dummy)
      call object_to(misfit_token, 'a procedure with other arguments or another result is expected')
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
    if (symbol(procedure)%is_elemental .and. symbol(procedure)%result == 0) call check_changed_slots(procedure, count, slot)
  end subroutine check_slots

  subroutine check_changed_slots(procedure, count, slot)         ! call sub(i, [1, 2]) changes i for each element (F2023 15.9.3)
    integer, intent(in) :: procedure, count
    integer, intent(in) :: slot(:)
    integer :: i, k, dummy
    logical :: has_array
    has_array = .false.
    do i = 1, count
      if (slot(i) > 0) then
        if (node(slot(i))%rank > 0) has_array = .true.
      end if
    end do
    if (.not. has_array .or. symbol(procedure)%inner == 0) return
    do i = 1, count
      k = slot(i)
      dummy = dummy_at(procedure, i)
      if (k > 0 .and. symbol(dummy)%intent > intent_in .and. misfit == 0) then
        if (node(k)%rank == 0) then
          misfit_dummy = dummy
          misfit_rank = 0
          call miss(f_rank, node(k)%token)
        end if
      end if
    end do
  end subroutine check_changed_slots

  subroutine find_called_dummy(actual)               ! an argument without a declaration that has to be a subroutine
    integer, intent(in) :: actual
    integer :: s
    s = node(actual)%symbol
    if (node(actual)%kind /= e_name .or. s == 0) return
    if (symbol(s)%kind /= s_variable .or. symbol(s)%argument == 0 .or. .not. symbol(s)%is_undeclared) return
    symbol(s)%kind = s_subroutine
    symbol(s)%type = 0
    symbol(s)%is_external = .true.
    node(actual)%type = t_procedure
  end subroutine find_called_dummy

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
      if (base /= b_procedure .and. symbol(dummy)%kind == s_subroutine .and. .not. is_choice) then
        call find_called_dummy(actual)               ! s in subroutine a(s); call b(s); call s()
        base = types(node(actual)%type)%base
      end if
      if (base /= b_procedure .and. base /= b_nothing) call miss(f_procedure, t)
      if (base == b_procedure) then
        if (.not. fits_procedure(actual, dummy)) call miss(f_interface, t)
      end if
      return
    end if
    wanted = symbol(dummy)%type
    if (wanted == 0 .and. has_generic_name .and. is_extended) call miss(f_type, t)           ! its declaration follows
    if (wanted == 0 .or. base == b_unknown) return
    if (types(wanted)%base == b_unknown) return
    if (base == b_nothing) then
      if (node(actual)%kind == e_intrinsic) then     ! null(x) has the type and the rank of x
        t = node(node(actual)%child)%next
        if (t == 0 .and. symbol(dummy)%rank == any_rank .and. .not. (is_extended .and. symbol(dummy)%is_optional .and. &
            .not. symbol(dummy)%is_pointer .and. .not. symbol(dummy)%is_allocatable)) call miss(f_rank, node(actual)%token)
        if (t == 0 .and. types(wanted)%length == l_assumed) call miss(f_length, node(actual)%token)
        if (t > 0) then
          if (.not. types_fit(node(t)%type, wanted)) call miss(f_type, node(actual)%token)
          if (node(t)%rank /= symbol(dummy)%rank .and. symbol(dummy)%rank >= 0) then
            if (.not. is_extended .or. symbol(dummy)%is_pointer .or. symbol(dummy)%is_allocatable) &
              call miss(f_rank, node(actual)%token)
          end if
          if (misfit > 0) return
        end if
        t = node(actual)%token
      end if
      if (.not. (symbol(dummy)%is_pointer .or. symbol(dummy)%is_allocatable .or. symbol(dummy)%is_optional)) call miss(f_pointer, t)
      return
    end if
    if (base == b_procedure .and. symbol(dummy)%rank == 0 .and. symbol(dummy)%intent == intent_none .and. .not. is_choice) then
      if (is_known_pointer(actual)) call miss(f_type, t)
      return
    end if
    if (checks_outer .and. is_hollerith(actual)) return
    if (is_typeless(node(actual)%type) .and. .not. symbol(dummy)%has_any_type) then
      if (.not. is_typeless(wanted)) call miss(f_type, t)
      if (symbol(dummy)%rank == any_rank .and. .not. has_shape(actual)) call miss(f_rank, t)
      if (misfit > 0) return
    end if
    if (is_typeless(wanted) .and. base == b_derived) then
      if (has_procedures(types(node(actual)%type)%symbol)) call miss(f_type, t)
      if (misfit > 0) return
    end if
    if (symbol(dummy)%rank == any_rank .and. symbol(dummy)%intent == intent_out .and. base /= b_unknown) then
      if (needs_shape(node(actual)%type) .and. hides_shape(actual)) call miss(f_rank, t)
      if (misfit > 0) return
    end if
    if ((symbol(dummy)%is_volatile .or. symbol(dummy)%is_asynchronous) .and. .not. symbol(dummy)%is_value) then
      if (node(actual)%kind == e_part .and. .not. is_elemental) then
        if (has_list_of_indices(actual)) call miss(f_changed, t)
        if (symbol(dummy)%rank > 0 .and. symbol(dummy)%shape /= a_assumed .and. &
            (symbol(dummy)%is_volatile .or. .not. is_extended)) call miss(f_order, t)
        if (misfit > 0) return
      end if
    end if
    if (.not. types_fit(node(actual)%type, wanted)) then
      if (types(wanted)%base == base .and. base /= b_derived) then
        if (accepts_all .and. .not. has_generic_name .and. (base <= b_real .or. base == b_logical) .and. &
            .not. symbol(dummy)%has_any_kind .and. .not. is_variable(actual)) then
          call convert_argument(actual, wanted)
        end if
        if (types(node(actual)%type)%kind /= types(wanted)%kind .and. .not. symbol(dummy)%has_any_kind) call miss(f_kind, t)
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
    if (symbol(dummy)%is_pointer .and. symbol(dummy)%intent > intent_in) then
      if (keeps_pointer(actual)) call miss(f_changed, t)
    end if
    if (types(wanted)%base == b_character .and. base == b_character .and. .not. checks_outer .and. &
        (symbol(dummy)%is_pointer .or. symbol(dummy)%is_allocatable .and. can_be_allocated(actual))) then
      if (((types(wanted)%length == l_deferred) .neqv. (types(node(actual)%type)%length == l_deferred)) .and. &
          (has_attribute(actual, .true.) .or. has_attribute(actual, .false.))) call miss(f_length, t)       ! p(2:4) is a target
    end if
    if (symbol(dummy)%intent == intent_in .or. symbol(dummy)%intent == intent_none .or. symbol(dummy)%is_pointer) return
    if (.not. is_choice .and. node(actual)%kind == e_name) call note_change(node(actual)%symbol)
    if (.not. is_variable(actual)) then
      if (.not. is_index_name(actual)) call miss(f_changed, t)
    end if
    if (node(actual)%kind == e_part .and. .not. is_elemental) then
      if (has_list_of_indices(actual)) call miss(f_changed, t)
    end if
  end subroutine check_argument

  function is_known_pointer(n) result(answer)        ! to a procedure with these arguments
    integer, intent(in) :: n
    logical :: answer
    integer :: s
    answer = .false.
    if (node(n)%kind /= e_name .and. node(n)%kind /= e_member) return
    s = node(n)%symbol
    if (s == 0) return
    if (.not. symbol(s)%is_pointer) return
    s = interface_of(s)
    if (s > 0) answer = symbol(s)%arguments >= 0
  end function is_known_pointer

  function is_typeless(type) result(answer)          ! type(*)
    integer, intent(in) :: type
    logical :: answer
    answer = types(type)%base == b_any .and. .not. types(type)%is_class
  end function is_typeless

  function has_shape(n) result(answer)               ! an array that knows all of its dimensions
    integer, intent(in) :: n
    logical :: answer
    integer :: s
    answer = node(n)%rank /= 0
    if (node(n)%kind /= e_name) return
    s = node(n)%symbol
    if (symbol(s)%kind /= s_variable .or. symbol(s)%rank == 0) return
    answer = symbol(s)%shape /= a_assumed_size
  end function has_shape

  function has_procedures(type) result(answer)       ! or parameters
    integer, intent(in) :: type
    logical :: answer
    integer :: e, s
    s = symbol(type)%result
    answer = symbol(type)%first_specific > 0 .or. s > 0
    if (symbol(type)%inner == 0) return
    e = scope(symbol(type)%inner)%first
    do while (e > 0 .and. .not. answer)
      s = symbol(entry(e)%symbol)%kind
      answer = s == s_binding .or. s == s_generic .or. s == s_parameter
      e = entry(e)%next
    end do
  end function has_procedures

  function hides_shape(n) result(answer)             ! a(*), or a(..) that is no pointer and not allocatable
    integer, intent(in) :: n
    logical :: answer
    integer :: s
    answer = .false.
    if (node(n)%kind /= e_name) return
    s = node(n)%symbol
    if (symbol(s)%kind /= s_variable) return
    if (symbol(s)%is_pointer .or. symbol(s)%is_allocatable) return
    answer = symbol(s)%rank == any_rank .or. (symbol(s)%rank > 0 .and. symbol(s)%shape == a_assumed_size)
  end function hides_shape

  !> Something happens to each element when a procedure with intent(out) begins, so it has to know all of them (F2023 C839)
  function needs_shape(type) result(answer)
    integer, intent(in) :: type
    logical :: answer
    answer = types(type)%is_class
    if (.not. answer .and. types(type)%base == b_derived) answer = is_cleared(types(type)%symbol)
  end function needs_shape

  recursive function is_cleared(type) result(answer)
    integer, intent(in) :: type
    logical :: answer
    integer :: e, c
    answer = symbol(type)%first_specific > 0
    if (symbol(type)%inner == 0) return
    e = scope(symbol(type)%inner)%first
    do while (e > 0 .and. .not. answer)
      c = entry(e)%symbol
      if (symbol(c)%kind == s_component) then
        answer = symbol(c)%start > 0 .or. symbol(c)%is_allocatable
        if (.not. answer .and. symbol(c)%type > 0 .and. .not. symbol(c)%is_pointer) then
          if (types(symbol(c)%type)%base == b_derived) answer = is_cleared(types(symbol(c)%type)%symbol)
        end if
      end if
      e = entry(e)%next
    end do
  end function is_cleared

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
    integer :: a, b, kind
    answer = .true.
    if (node(n)%kind /= e_name .and. node(n)%kind /= e_member) return
    if (node(n)%symbol == 0) return
    b = interface_of(s)
    if (symbol(node(n)%symbol)%kind == s_intrinsic) then
      if (b == 0) return
      if (symbol(b)%arguments < 0 .and. symbol(result_of(s))%type > 0) answer = gives_type(node(n)%symbol, &
        symbol(result_of(s))%type)
      if (.not. answer) found_difference = d_type
      if (.not. answer) found_dummy = 0
      if (symbol(b)%arguments < 0 .or. .not. is_procedure_kind(b)) return
      a = int(symbol(node(n)%symbol)%value)
      answer = symbol(b)%result > 0 .and. symbol(b)%arguments >= intrinsic(a)%fewest .and. symbol(b)%arguments <= intrinsic(a)%most
      return
    end if
    a = interface_of(node(n)%symbol)
    if (a == 0 .or. b == 0) return
    if (is_choice .and. symbol(b)%kind == s_intrinsic .and. is_procedure_kind(a) .and. symbol(a)%arguments >= 0) then
      b = int(symbol(b)%value)                       ! procedure(sin) :: f
      answer = symbol(a)%result > 0 .and. symbol(a)%arguments >= intrinsic(b)%fewest .and. symbol(a)%arguments <= intrinsic(b)%most
      return
    end if
    if (.not. checks_outer .and. .not. is_choice .and. is_procedure_kind(a) .and. is_procedure_kind(b) .and. &
        symbol(a)%arguments < 0 .and. symbol(a)%inner == 0) then
      if (symbol(b)%arguments < 0 .and. symbol(a)%type > 0 .and. symbol(b)%type > 0 .and. &
          symbol(a)%is_external .and. symbol(b)%is_external) then
        answer = same_types(symbol(a)%type, symbol(b)%type)
        found_difference = d_type
      else if (symbol(b)%arguments >= 0 .and. symbol(b)%result > 0 .and. symbol(a)%is_external .and. symbol(a)%type == 0) then
        answer = usual_type(unit_scope(symbol(a)%scope), symbol(a)%name) > 0
        found_difference = d_sort
      end if
      if (symbol(b)%arguments >= 0 .and. symbol(a)%is_external .and. symbol(a)%type == 0) then
        kind = s_subroutine
        if (symbol(b)%result > 0) kind = s_function
        if (symbol(a)%passed_as > 0 .and. symbol(a)%passed_as /= kind) then
          answer = .false.
          found_difference = d_sort
        end if
        symbol(a)%passed_as = kind
      end if
      found_dummy = 0
      if (.not. answer) return
    end if
    if (checks_outer .and. symbol(a)%arguments < 0 .and. symbol(a)%argument == 0) then
      call compare_outer(a, b, answer)
      return
    end if
    if (is_choice .and. symbol(b)%arguments < 0 .and. symbol(a)%arguments >= 0 .and. symbol(result_of(s))%type > 0) then
      answer = symbol(a)%result > 0                  ! real(8), external :: f
      if (answer) answer = same_types(symbol(symbol(a)%result)%type, symbol(result_of(s))%type)
    end if
    if (is_choice .and. symbol(b)%arguments < 0 .and. symbol(a)%arguments < 0 .and. symbol(a)%type > 0 .and. &
        symbol(result_of(s))%type > 0) answer = same_types(symbol(a)%type, symbol(result_of(s))%type)
    if (symbol(a)%arguments < 0 .and. symbol(b)%arguments < 0 .and. symbol(a)%is_pointer .and. symbol(b)%is_pointer) then
      if (symbol(a)%type > 0 .and. symbol(b)%type > 0) answer = same_types(symbol(a)%type, symbol(b)%type)
      if (.not. answer) found_difference = d_type
      if (.not. answer) found_dummy = 0
    end if
    if (is_choice .and. symbol(a)%arguments < 0 .and. symbol(b)%arguments >= 0 .and. symbol(b)%result > 0) then
      if (symbol(a)%type > 0) answer = same_types(symbol(a)%type, symbol(symbol(b)%result)%type)          ! integer, external :: f
    end if
    if (symbol(a)%arguments < 0 .or. symbol(b)%arguments < 0) return
    if (.not. is_procedure_kind(a) .or. .not. is_procedure_kind(b)) return
    if (symbol(node(n)%symbol)%kind == s_component .and. .not. symbol(node(n)%symbol)%is_procedure) return
    call compare_interfaces(a, b, found_difference, found_dummy)
    answer = found_difference == 0
  end function fits_procedure

  !> Whether the name of an intrinsic function belongs to one that gives this type. .true. if that is not known
  function gives_type(s, type) result(answer)
    integer, intent(in) :: s, type
    logical :: answer
    integer :: first
    answer = .true.
    first = spelling%first(symbol(s)%name)
    if (spelling%first(symbol(s)%name + 1) - first /= 4) return
    if (spelling%text%c(first) == 'i' .and. spelling%text%c(first + 1) == 'a' .and. spelling%text%c(first + 2) == 'b') &
      answer = types(type)%base == b_integer .and. types(type)%kind == default_integer
  end function gives_type

  !> external :: a, where the text of a stands elsewhere in the file, for a dummy procedure b whose use shows what it is
  subroutine compare_outer(a, b, fits)
    integer, intent(in) :: a, b
    logical, intent(out) :: fits
    integer :: e, f, t
    logical :: is_function
    fits = .true.
    found_dummy = 0
    found_difference = 0
    if (.not. symbol(a)%is_external .or. .not. is_procedure_kind(b)) return
    e = find_in(global_scope, symbol(a)%name)
    if (e == 0) return
    f = entry(e)%symbol
    if (.not. is_procedure_kind(f) .or. symbol(f)%inner == 0) return
    if (.not. are_in_same_file(symbol(a)%token, symbol(f)%token)) return
    is_function = symbol(b)%result > 0 .or. (symbol(b)%kind == s_function .and. symbol(b)%type > 0)
    if (is_function .neqv. symbol(f)%result > 0) then
      fits = .not. is_function .and. symbol(b)%called == 0 .and. symbol(b)%arguments < 0
      found_difference = d_sort
    else if (is_function) then
      t = symbol(b)%type
      if (t == 0 .or. symbol(symbol(f)%result)%type == 0) return
      fits = same_types(t, symbol(symbol(f)%result)%type)
      found_difference = d_type
    end if
  end subroutine compare_outer

  function are_in_same_file(t, u) result(answer)     ! two tokens
    integer, intent(in) :: t, u
    logical :: answer
    integer :: first, last, one, other
    first = min(token(t)%place, token(u)%place)
    last = max(token(t)%place, token(u)%place)
    call find_file(first, last, other)
    answer = other == 0
    if (answer) return
    call find_file(1, first, one)
    call find_file(1, last, other)
    if (one > 0 .and. other > 0) answer = is_same_file(one, other)
  end function are_in_same_file

  !> What makes the interface of the procedure a another one than that of b (F2023 15.3.2, 15.5.2.10). 0: nothing. dummy: the
  !> argument of b, 0: the result or the whole procedure
  recursive subroutine compare_interfaces(a, b, difference, dummy)
    integer, intent(in) :: a, b
    integer, intent(out) :: difference, dummy
    integer :: i, x, y, s, t
    dummy = 0
    call compare_results(a, b, difference)
    if (difference == 0 .and. symbol(a)%arguments /= symbol(b)%arguments) difference = d_count
    if (difference == 0 .and. symbol(b)%is_pure .and. .not. symbol(a)%is_pure) difference = d_pure
    if (difference == 0 .and. symbol(b)%is_elemental .and. .not. symbol(a)%is_elemental) difference = d_elemental
    if (difference > 0 .or. symbol(a)%arguments <= 0) return
    x = scope(symbol(a)%inner)%first
    y = scope(symbol(b)%inner)%first
    do i = 1, symbol(a)%arguments
      s = entry(x)%symbol
      t = entry(y)%symbol
      if (.not. is_lost(symbol(s)%name) .and. .not. is_lost(symbol(t)%name)) then
        if (is_for_procedure(s) .neqv. is_for_procedure(t)) then
          call note_functions(a)
          call note_functions(b)
        end if
        call compare_dummies(s, t, difference)
        if (difference > 0) dummy = t
        if (difference > 0) return
      end if
      x = entry(x)%next
      y = entry(y)%next
    end do
  end subroutine compare_interfaces

  subroutine compare_results(a, b, difference)       ! of two procedures
    integer, intent(in) :: a, b
    integer, intent(out) :: difference
    integer :: x, y, t, u
    difference = 0
    if ((symbol(a)%result > 0) .neqv. (symbol(b)%result > 0)) difference = d_sort
    if (symbol(a)%result == 0 .or. symbol(b)%result == 0) return
    x = symbol(a)%result
    y = symbol(b)%result
    if ((symbol(x)%is_procedure .or. is_procedure_kind(x)) .neqv. (symbol(y)%is_procedure .or. is_procedure_kind(y))) &
      difference = d_interface
    if (symbol(x)%is_procedure .or. is_procedure_kind(x)) return
    call compare_values(x, y, difference)
    if (difference > 0) return
    if (symbol(x)%is_pointer .neqv. symbol(y)%is_pointer) difference = d_pointer
    if (symbol(x)%is_allocatable .neqv. symbol(y)%is_allocatable) difference = d_allocatable
    t = symbol(x)%type
    u = symbol(y)%type
    if (t == 0 .or. u == 0 .or. difference > 0) return
    if (types(t)%base /= b_character .or. types(u)%base /= b_character) return
    if (types(t)%length >= 0 .and. types(u)%length == l_unknown .or. types(u)%length >= 0 .and. types(t)%length == l_unknown) &
      difference = d_length
  end subroutine compare_results

  subroutine compare_values(x, y, difference)        ! type and shape of two variables
    integer, intent(in) :: x, y
    integer, intent(inout) :: difference
    integer :: t, u, k
    integer(int64) :: lower, one, other
    t = symbol(x)%type
    u = symbol(y)%type
    if (t == 0 .or. u == 0) return
    if (types(t)%base == b_unknown .or. types(u)%base == b_unknown) return
    if (.not. same_types(t, u) .or. (types(t)%is_class .neqv. types(u)%is_class)) then
      difference = d_type
    else if (symbol(x)%rank /= symbol(y)%rank) then
      difference = d_rank
    else if (types(t)%base == b_character .and. types(t)%length >= 0 .and. types(u)%length >= 0 .and. &
             types(t)%length /= types(u)%length) then
      difference = d_length
    else if (symbol(x)%rank > 0) then
      if (sort_of_shape(x) /= sort_of_shape(y)) difference = d_shape
      if (sort_of_shape(x) /= a_explicit .or. difference > 0) return
      do k = 1, symbol(x)%rank
        call find_bounds_of(x, k, lower, one)
        call find_bounds_of(y, k, lower, other)
        if (one >= 0 .and. other >= 0 .and. one /= other) difference = d_shape
      end do
    end if
  end subroutine compare_values

  function sort_of_shape(s) result(sort)             ! a(:) of a pointer is not complete until the end of its declarations
    integer, intent(in) :: s
    integer :: sort
    sort = symbol(s)%shape
    if (sort == a_deferred) sort = a_assumed
    if (sort == a_implied) sort = a_assumed_size
  end function sort_of_shape

  recursive subroutine compare_dummies(x, y, difference)
    integer, intent(in) :: x, y
    integer, intent(inout) :: difference
    integer :: a, b, dummy
    if (symbol(x)%is_star .neqv. symbol(y)%is_star) difference = d_label
    if (symbol(x)%is_star .or. symbol(y)%is_star) return
    if (symbol(x)%has_any_type .or. symbol(x)%has_any_kind .or. symbol(x)%has_any_rank) return     ! argument_hints.f90
    if (symbol(y)%has_any_type .or. symbol(y)%has_any_kind .or. symbol(y)%has_any_rank) return
    if (is_for_procedure(x) .and. is_for_procedure(y)) then
      a = interface_of(x)
      b = interface_of(y)
      if (a == 0 .or. b == 0) return
      if (symbol(a)%kind == s_intrinsic .or. symbol(b)%kind == s_intrinsic) return
      if (symbol(a)%type > 0 .neqv. symbol(b)%type > 0) difference = d_sort
      if (symbol(a)%kind == s_function .and. symbol(b)%kind == s_function .and. difference == 0) then
        if (.not. symbol(a)%is_undeclared .and. .not. symbol(b)%is_undeclared) call compare_values(result_of(a), result_of(b), &
          difference)
      end if
      if (symbol(a)%arguments >= 0 .and. symbol(b)%arguments >= 0 .and. difference == 0) &
        call compare_interfaces(a, b, difference, dummy)
      if (difference > 0) difference = d_interface
      if (difference == 0) call compare_attributes(x, y, difference)
      return
    else if (is_for_procedure(x) .or. is_for_procedure(y)) then
      if (.not. symbol(x)%is_undeclared .and. .not. symbol(y)%is_undeclared) difference = d_interface
      return
    end if
    call compare_values(x, y, difference)
    if (difference == 0) call compare_attributes(x, y, difference)
  end subroutine compare_dummies

  subroutine compare_attributes(x, y, difference)
    integer, intent(in) :: x, y
    integer, intent(inout) :: difference
    if (symbol(x)%intent /= symbol(y)%intent) difference = d_intent
    if (symbol(x)%is_optional .neqv. symbol(y)%is_optional) difference = d_optional
    if (symbol(x)%is_allocatable .neqv. symbol(y)%is_allocatable) difference = d_allocatable
    if (symbol(x)%is_pointer .neqv. symbol(y)%is_pointer) difference = d_pointer
    if ((symbol(x)%is_target .and. .not. symbol(x)%is_located) .neqv. (symbol(y)%is_target .and. .not. symbol(y)%is_located)) &
      difference = d_is_target
    if (symbol(x)%is_contiguous .neqv. symbol(y)%is_contiguous) difference = d_contiguous
    if (symbol(x)%is_value .neqv. symbol(y)%is_value) difference = d_value
    if (symbol(x)%is_volatile .neqv. symbol(y)%is_volatile) difference = d_volatile
    if (symbol(x)%is_asynchronous .neqv. symbol(y)%is_asynchronous) difference = d_asynchronous
  end subroutine compare_attributes

  !> In the next message: what compare_interfaces has found
  subroutine tell_difference(difference, dummy)
    integer, intent(in) :: difference, dummy
    if (difference == 0) return
    call open_buffer(detail, 100)
    select case (difference)
    case (d_sort)
      call add_detail('function and subroutine')
    case (d_count)
      call add_detail('number of arguments')
    case (d_pure)
      call add_detail('pure')
    case (d_elemental)
      call add_detail('elemental')
    case (d_type)
      call add_detail('type')
    case (d_rank)
      call add_detail('rank')
    case (d_shape)
      call add_detail('shape')
    case (d_length)
      call add_detail('length')
    case (d_intent)
      call add_detail('intent')
    case (d_optional)
      call add_detail('optional')
    case (d_value)
      call add_detail('value')
    case (d_is_target)
      call add_detail('target')
    case (d_pointer)
      call add_detail('pointer')
    case (d_allocatable)
      call add_detail('allocatable')
    case (d_contiguous)
      call add_detail('contiguous')
    case (d_volatile)
      call add_detail('volatile')
    case (d_asynchronous)
      call add_detail('asynchronous')
    case (d_label)
      call add_detail('a label')
    case default
      call add_detail('procedure')
    end select
    if (dummy > 0) then
      call add_detail(' of the argument ')
      call put_name(detail, spelling, symbol(dummy)%name)
    else if (difference /= d_sort .and. difference /= d_count .and. difference /= d_pure .and. difference /= d_elemental) then
      call add_detail(' of the result')
    end if
  end subroutine tell_difference

  function dummy_at(procedure, number) result(s)
    integer, intent(in) :: procedure, number
    integer :: s, e, i
    e = scope(symbol(procedure)%inner)%first
    do i = 2, number
      e = entry(e)%next
    end do
    s = entry(e)%symbol
  end function dummy_at

  function is_for_procedure(s) result(answer)
    integer, intent(in) :: s
    logical :: answer
    answer = symbol(s)%is_procedure .or. is_procedure_kind(s)
  end function is_for_procedure

  !> real :: f and further below f(x): f is a function. This changes what fits long before the text of the procedure is read
  subroutine note_functions(procedure)
    integer, intent(in) :: procedure
    integer :: i, s, kind
    do i = 1, symbol(procedure)%arguments
      s = dummy_at(procedure, i)
      if (symbol(s)%kind /= s_variable .or. symbol(s)%rank /= 0 .or. symbol(s)%type == 0 .or. symbol(s)%is_procedure) cycle
      if (symbol(s)%is_allocatable .or. symbol(s)%is_pointer .or. symbol(s)%intent /= intent_none) cycle
      if (types(symbol(s)%type)%base > b_character) cycle
      kind = kind_by_use(symbol(s)%name, symbol(procedure)%token)
      if (kind == 0 .or. (kind == s_subroutine .and. .not. symbol(s)%is_undeclared)) cycle
      symbol(s)%kind = kind
      symbol(s)%is_external = .true.
      if (kind == s_subroutine) symbol(s)%type = 0
    end do
  end subroutine note_functions

  !> A function or subroutine if the name stands in front of ( or behind CALL, outside BLOCK and INTERFACE. Otherwise 0
  function kind_by_use(name, first) result(kind)
    integer, intent(in) :: name, first               ! first: a token of the first statement of the procedure
    integer :: kind
    integer :: k, t, depth, w_call, w_end, w_block, w_interface, w_function, w_subroutine, w_procedure, w_contains
    kind = 0
    if (first == 0) return
    call enter_text(spelling, 'call', w_call)
    call enter_text(spelling, 'end', w_end)
    call enter_text(spelling, 'block', w_block)
    call enter_text(spelling, 'interface', w_interface)
    call enter_text(spelling, 'function', w_function)
    call enter_text(spelling, 'subroutine', w_subroutine)
    call enter_text(spelling, 'procedure', w_procedure)
    call enter_text(spelling, 'contains', w_contains)
    depth = 0
    do k = statement_of(first) + 1, statements - 1
      t = statement(k)%first
      if (token(t)%value == w_end .and. token(t)%kind == k_name) then
        t = t + 1
        if (token(t)%kind == k_end .and. depth == 0) return
        if (token(t)%value == w_block .or. token(t)%value == w_interface) depth = depth - 1
        if (depth > 0) cycle
        if (token(t)%value == w_function .or. token(t)%value == w_subroutine .or. token(t)%value == w_procedure) return
        cycle
      end if
      if (token(t)%value == w_interface .or. (token(t)%value == w_block .and. token(t + 1)%kind == k_end)) depth = depth + 1
      if (token(t)%value == w_contains .and. depth == 0) return
      if (depth > 0) cycle
      if (token(t)%value == w_call .and. token(t)%kind == k_name .and. token(t + 1)%value == name) then
        kind = s_subroutine
        return
      end if
      do t = t + 1, statement(k + 1)%first - 2
        if (token(t)%value /= name .or. token(t)%kind /= k_name) cycle
        if (token(t + 1)%value /= symbol_code('(', ' ') .or. token(t + 1)%kind /= k_symbol) cycle
        if (token(t - 1)%value == symbol_code('%', ' ') .and. token(t - 1)%kind == k_symbol) cycle
        kind = s_function
        return
      end do
    end do
  end function kind_by_use

  subroutine check_rank(actual, dummy, is_elemental)
    integer, intent(in) :: actual, dummy
    logical, intent(in) :: is_elemental
    if (symbol(dummy)%rank == any_rank) return
    if (symbol(dummy)%rank /= 0 .and. symbol(dummy)%shape == a_assumed .and. node(actual)%kind == e_name) then
      if (symbol(node(actual)%symbol)%kind == s_variable .and. symbol(node(actual)%symbol)%rank /= 0 .and. &
          symbol(node(actual)%symbol)%shape == a_assumed_size) call miss(f_rank, node(actual)%token)
    end if
    if (node(actual)%rank == symbol(dummy)%rank) return
    if (is_elemental .and. symbol(dummy)%rank == 0) return
    if (symbol(dummy)%rank > 0 .and. .not. has_generic_name .and. .not. symbol(dummy)%is_allocatable .and. &
        .not. symbol(dummy)%is_pointer) then
      if (symbol(dummy)%shape == a_explicit .or. symbol(dummy)%shape == a_assumed_size) then   ! elements in their order
        if (node(actual)%rank /= 0 .or. types(symbol(dummy)%type)%base == b_any) return
        if (has_followers(actual)) return
      end if
    end if
    call miss(f_rank, node(actual)%token)
  end subroutine check_rank

  function has_followers(actual) result(answer)      ! one value can stand for an array: more elements follow it (15.5.2.12)
    integer, intent(in) :: actual
    logical :: answer
    integer :: n
    answer = types(node(actual)%type)%base == b_character
    if (answer) return
    n = actual
    if (node(n)%kind == e_images) n = node(n)%child
    if (node(n)%kind == e_element) answer = has_order((node(n)%child))
  end function has_followers

  function is_hollerith(n) result(answer)            ! 4habcd
    integer, intent(in) :: n
    logical :: answer
    answer = node(n)%kind == e_literal
    if (answer) answer = token(node(n)%token)%kind == k_hollerith
  end function is_hollerith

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
      if (node(actual)%rank > 0 .and. symbol(dummy)%rank > 0 .and. symbol(dummy)%shape == a_assumed .and. length >= 0 .and. &
          wanted >= 0 .and. length /= wanted .and. .not. accepts_all) call miss(f_other_length, node(actual)%token) ! F2023 15.5.2.5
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
    answer = has_attribute(actual, .true.)
    if (.not. answer .and. symbol(dummy)%intent == intent_in) answer = is_target(actual)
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
          if (entry(e)%symbol == s .and. .not. entry(e)%is_used) return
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
    call check_recursion(s, t)
    call note_loop_call(s, t)
    if (has_regions()) call check_call_in_region(t, s, interface_of(s))
    if (concurrent_loops == 0 .and. .not. is_in_pure(0)) return
    p = interface_of(s)
    if (p == 0) return
    if (.not. symbol(p)%is_pure .and. symbol(p)%kind /= s_intrinsic) call reject(t, 'the procedure has to be pure here')
  end subroutine need_pure

  !> Without RECURSIVE a procedure can call itself since Fortran 2018. gfortran wants the word also in its own language
  subroutine check_recursion(s, t)
    integer, intent(in) :: s, t
    integer :: year, inner
    year = year_at(t)
    if (year >= 2018 .and. year < 9999 .or. allows_recursion) return
    if (.not. is_procedure_kind(s) .or. symbol(s)%inner == 0 .or. symbol(s)%is_recursive .or. symbol(s)%argument > 0) return
    if (symbol(s)%is_external .and. symbol(s)%scope /= global_scope) return
    inner = symbol(s)%inner
    if (symbol(s)%host > 0) inner = symbol(symbol(s)%host)%inner
    if (is_inside(inner)) call object_to(t, 'a procedure that calls itself needs recursive')
  end subroutine check_recursion

  recursive function is_coarray(n) result(answer)    ! or a part of one, on the way to which is no pointer and nothing allocatable
    integer, intent(in) :: n
    logical :: answer
    integer :: s
    answer = is_unknown(n)
    if (answer) return
    s = node(n)%symbol
    select case (node(n)%kind)
    case (e_name)
      answer = symbol(s)%corank > 0
    case (e_member)
      if (s == 0) return
      answer = symbol(s)%corank > 0
      if (answer .or. symbol(s)%is_pointer .or. symbol(s)%is_allocatable) return
      answer = is_coarray(node(n)%child)
    case (e_element, e_part, e_images)
      answer = is_coarray(node(n)%child)
    end select
  end function is_coarray

  function is_on_other_image(n) result(answer)       ! x[1]%a
    integer, intent(in) :: n
    logical :: answer
    integer :: a
    answer = .false.
    a = n
    do while (a > 0)
      if (node(a)%kind == e_images) answer = .true.
      if (node(a)%kind /= e_member .and. node(a)%kind /= e_element .and. node(a)%kind /= e_part .and. &
          node(a)%kind /= e_substring) return
      a = node(a)%child
    end do
  end function is_on_other_image

  function is_internal(s) result(answer)             ! in a program or another procedure
    integer, intent(in) :: s
    logical :: answer
    integer :: owner
    answer = .false.
    if (.not. is_procedure_kind(s) .or. symbol(s)%is_external .or. symbol(s)%scope == global_scope) return
    if (symbol(s)%argument > 0) return
    owner = scope(symbol(s)%scope)%owner
    if (owner > 0) answer = symbol(owner)%kind /= s_module
  end function is_internal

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

  function is_hidden_parent(s) result(answer)        ! the component s holds the extended type, which is private in another module
    integer, intent(in) :: s
    logical :: answer
    integer :: type, e
    answer = .false.
    if (symbol(s)%kind /= s_component .or. symbol(s)%parent == 0 .or. symbol(s)%type == 0) return
    type = types(symbol(s)%type)%symbol
    if (is_inside(symbol(type)%scope)) return
    e = find_in(symbol(type)%scope, symbol(type)%name)
    if (e > 0) answer = entry(e)%access == access_private
  end function is_hidden_parent

  function is_protected(s) result(answer)            ! from outside of its module
    integer, intent(in) :: s
    logical :: answer
    answer = symbol(s)%is_protected
    if (answer) answer = .not. is_inside(symbol(s)%scope)
  end function is_protected

  function keeps_pointer(n) result(answer)           ! which no procedure can let point to something else
    integer, intent(in) :: n
    logical :: answer
    integer :: s
    answer = .false.
    if (node(n)%kind /= e_name) return
    s = node(n)%symbol
    if (symbol(s)%kind /= s_variable) return
    answer = symbol(s)%intent == intent_in .or. is_protected(s) .or. is_in_pure(s)
  end function keeps_pointer

  function is_index_name(n) result(answer)           ! of do concurrent, which gfortran takes as an argument that is changed
    integer, intent(in) :: n
    logical :: answer
    answer = .false.
    if (node(n)%kind /= e_name .or. .not. is_extended) return
    if (symbol(node(n)%symbol)%kind /= s_variable) return
    answer = symbol(node(n)%symbol)%is_fixed .and. .not. symbol(node(n)%symbol)%is_associated .and. &
             .not. symbol(node(n)%symbol)%is_counted
  end function is_index_name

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
      if (s == 0) then                               ! x%re, but not x%len
        s = token(node(node(node(n)%child)%next)%token)%value
        if (s /= n_len .and. s /= n_kind) answer = is_variable(node(n)%child)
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

  ! ------ Variants of a procedure

  !> declare variant (v) match (...) or declare variant (base: v) match (...). t: the token variant
  subroutine note_variant(t)
    integer, intent(in) :: t
    integer :: last, i, base, w_match
    if (.not. is_symbol(t + 1, '(', ' ')) return
    last = closing(t + 1)
    base = scope(current_scope)%owner
    if (last == t + 5) base = find_outward(current_scope, token(t + 2)%value)
    if (base == 0 .or. variants == variant_limit) return
    call enter_text(spelling, 'match', w_match)
    i = last + 1
    do while (token(i)%kind /= k_end)
      if (token(i)%value == w_match .and. is_symbol(i + 1, '(', ' ')) then
        variants = variants + 1
        variant(variants)%base = base
        variant(variants)%name = last - 1
        variant(variants)%first = i + 2
        variant(variants)%last = closing(i + 1) - 1
        return
      end if
      i = i + 1
    end do
  end subroutine note_variant

  !> The procedure that a call of s calls here: the variant with the highest score, or s
  function chosen_variant(s) result(chosen)
    integer, intent(in) :: s
    integer :: chosen
    integer :: i, best, score, v
    logical :: fits
    chosen = s
    if (dispatching == 2) return
    best = -1
    do i = 1, variants
      if (variant(i)%base /= s) cycle
      call match_selectors(variant(i)%first, variant(i)%last, fits, score)
      if (.not. fits .or. score <= best) cycle
      v = find_outward(symbol(s)%scope, token(variant(i)%name)%value)
      if (v == 0) v = find_outward(symbol(s)%inner, token(variant(i)%name)%value)
      if (v == 0) cycle
      if (.not. is_procedure_kind(v)) cycle
      best = score
      chosen = v
    end do
  end function chosen_variant

  subroutine match_selectors(first, last, fits, score)           ! construct={dispatch}, implementation={vendor(gnu)}
    integer, intent(in) :: first, last
    logical, intent(out) :: fits
    integer, intent(out) :: score
    integer :: t, behind, w_construct, w_user
    call enter_text(spelling, 'construct', w_construct)
    call enter_text(spelling, 'user', w_user)
    fits = .true.
    score = 0
    t = first
    do while (t <= last .and. fits)
      if (is_symbol(t, ',', ' ')) t = t + 1
      if (.not. is_symbol(t + 1, '=', ' ')) then
        fits = .false.
        return
      end if
      behind = t + 3
      do while (.not. is_symbol(behind, '}', '}') .and. behind < last)
        behind = behind + 1
      end do
      if (token(t)%value == w_construct) then
        call match_places(t + 3, behind - 1, fits, score)
      else if (token(t)%value == w_user) then
        call match_condition(t + 3, behind - 1, fits, score)
      else
        call match_machine(t + 3, behind - 1, fits, score)
      end if
      t = behind + 1
    end do
  end subroutine match_selectors

  subroutine match_places(first, last, fits, score)  ! the constructs stand around the call in this order
    integer, intent(in) :: first, last
    logical, intent(inout) :: fits
    integer, intent(inout) :: score
    integer :: t, place, code, w_dispatch
    logical :: is_open
    call enter_text(spelling, 'dispatch', w_dispatch)
    is_open = dispatching == 1
    place = current_scope
    t = last
    do while (t >= first .and. fits)
      if (is_symbol(t, ')', ' ')) fits = .false.     ! simd (simdlen (4)): its arguments are vectors
      if (token(t)%kind == k_name .and. fits) then
        if (token(t)%value == w_dispatch) then
          fits = is_open
          is_open = .false.
          score = score + 4096
        else
          code = place_code(t)
          do while (place > 0)
            if (scope(place)%region == code) exit
            place = scope(place)%outer
          end do
          fits = place > 0
          if (fits) then
            score = score + depth_of(place)
            place = scope(place)%outer
          end if
        end if
      end if
      t = t - 1
    end do
  end subroutine match_places

  function place_code(t) result(code)                ! -1: no construct
    integer, intent(in) :: t
    integer :: code
    code = -1
    if (is_word(t, 'parallel')) code = d_parallel
    if (is_word(t, 'do') .or. is_word(t, 'for')) code = d_do
    if (is_word(t, 'simd')) code = d_simd
    if (is_word(t, 'target')) code = d_target
    if (is_word(t, 'teams')) code = d_teams
    if (is_word(t, 'loop')) code = d_loop
    if (is_word(t, 'distribute')) code = d_distribute
  end function place_code

  function is_word(t, text) result(answer)
    integer, intent(in) :: t
    character(len=*), intent(in) :: text
    logical :: answer
    integer :: name
    call enter_text(spelling, text, name)
    answer = token(t)%value == name
  end function is_word

  function depth_of(place) result(weight)            ! a power of two: inner constructs count more than all outer ones
    integer, intent(in) :: place
    integer :: weight, at
    weight = 1
    at = scope(place)%outer
    do while (at > 0)
      if (scope(at)%region > 0 .and. weight < 2048) weight = 2*weight
      at = scope(at)%outer
    end do
  end function depth_of

  subroutine match_condition(first, last, fits, score)           ! condition (score (3): .true.), of constants
    integer, intent(in) :: first, last
    logical, intent(inout) :: fits
    integer, intent(inout) :: score
    integer :: t, s
    t = first + 2
    call add_score(t, score)
    score = score + 1
    if (token(t)%kind == k_dotted) then
      if (is_word(t, 'true')) return
    else if (token(t)%kind == k_name .and. t == last - 1) then
      s = find_outward(current_scope, token(t)%value)
      if (s > 0) then
        if (symbol(s)%is_known .and. symbol(s)%value /= 0) return
      end if
    end if
    fits = .false.
  end subroutine match_condition

  subroutine add_score(t, score)                     ! t: behind score (3): afterwards
    integer, intent(inout) :: t
    integer, intent(inout) :: score
    if (.not. is_word(t, 'score') .or. .not. is_symbol(t + 1, '(', ' ')) return
    if (token(t + 2)%kind == k_integer) score = score + token(t + 2)%value
    t = closing(t + 1) + 2
  end subroutine add_score

  subroutine match_machine(first, last, fits, score) ! kind (host), arch (x86_64), isa (sse2), vendor (gnu): there is one device
    integer, intent(in) :: first, last
    logical, intent(inout) :: fits
    integer, intent(inout) :: score
    integer :: t, trait, behind, i
    t = first
    do while (t <= last)
      if (is_symbol(t, ',', ' ')) t = t + 1
      trait = t
      behind = t + 1
      i = t + 2
      if (is_symbol(t + 1, '(', ' ')) then
        behind = closing(t + 1) + 1
        call add_score(i, score)
      end if
      if (is_word(trait, 'extension')) fits = .false.
      if (is_word(trait, 'kind')) score = score + 8192
      if (is_word(trait, 'arch')) score = score + 16384
      if (is_word(trait, 'isa')) score = score + 32768
      do while (i < behind - 1)
        if (is_word(trait, 'kind') .and. .not. (says(i, 'host') .or. says(i, 'any') .or. says(i, 'cpu'))) fits = .false.
        if (is_word(trait, 'arch') .and. .not. (says(i, 'x86_64') .or. says(i, 'x86'))) fits = .false.
        if (is_word(trait, 'isa') .and. .not. (says(i, 'sse') .or. says(i, 'sse2'))) fits = .false.
        if (is_word(trait, 'vendor') .and. .not. says(i, 'gnu')) fits = .false.
        i = i + 2
      end do
      t = behind
    end do
  end subroutine match_machine

  function says(t, text) result(answer)              ! the name x86_64 or the text "x86_64"
    integer, intent(in) :: t
    character(len=*), intent(in) :: text
    logical :: answer
    integer :: i
    if (token(t)%kind == k_name) then
      answer = is_word(t, text)
      return
    end if
    answer = token(t)%length == len(text) + 2
    do i = 1, len(text)
      if (answer) answer = source_text%c(token(t)%place + i) == text(i:i)
    end do
  end function says

  recursive function is_target(n) result(answer)     ! something that a pointer can point to
    integer, intent(in) :: n
    logical :: answer
    integer :: s
    answer = is_unknown(n)
    if (answer) return
    s = node(n)%symbol
    select case (node(n)%kind)
    case (e_name)
      answer = symbol(s)%is_target .or. symbol(s)%is_pointer
    case (e_member)
      if (s > 0) answer = symbol(s)%is_pointer
      if (.not. answer) answer = is_target(node(n)%child)
    case (e_element, e_part, e_substring, e_images)
      answer = is_target(node(n)%child)
    case (e_call)
      answer = has_attribute(n, .true.)
    end select
  end function is_target

end module references
