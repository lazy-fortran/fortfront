! What the standard forbids although every single name and type is right: attributes that exclude each other, types whose procedures do not
! fit, generic names that mean two procedures at once.
module constraints
  use pointer_uses, only: check_pointer_uses
  use loop_calls, only: check_loop_calls
  use variant_rules, only: compare_variants
  use region_rules, only: check_later_levels
  use references, only: has_no_specific_name
  use symbols, only: find_outward
  use references, only: has_unknown_target
  use references, only: has_lock
  use fortran_tokens, only: is_lost, token, spelling, statement, statements, statement_of, symbol_code, k_name, k_symbol, &
                            k_end
  use names, only: put_name, enter_text
  use buffers, only: open_buffer
  use messages, only: object_to, is_extended, need_standard, need_extension, detail, add_detail, complain, keeps_locals, has_rule, &
    rule_locals, year_at
  use tree, only: node, e_name
  use symbols, only: is_block_data, b_logical
  use symbols, only: symbol, types, entry, scope, specific, current_scope, place_of, place_of_result, &
                     is_procedure_kind, b_derived, b_any, b_character, &
                     any_rank, l_assumed, l_deferred, symbols_used, global_scope, find_in, &
                     a_assumed, a_assumed_size, a_explicit, s_variable, s_constant, s_type, s_component, s_generic, s_binding, &
                     s_module, s_program, s_intrinsic, intent_none, intent_in, s_parameter, b_unknown, s_unknown, sees_unknown, &
                     s_function, s_subroutine, intent_out
  use references, only: replaced_binding, find_replacement, find_bound_specific, note_functions, is_for_procedure, dummy_at
  use references, only: is_internal, is_in_pure
  use references, only: is_unknown, interface_of, result_of, find_component, same_types, is_extension, procedure_named, &
      is_protected, &
      compare_attributes, &
                        compare_dummies, compare_results, tell_difference
  use specification_checks, only: check_specification, check_body_specifications
  use generic_names, only: check_generic, check_bound_operators, number_of_dummy
  use constant_values, only: is_constant_expression
  use type_checks, only: check_finals, check_host_types
  implicit none
  private
  public :: check_symbols, check_following_calls, check_outer_call, check_explicit, has_first_value

contains

  ! All names that the current scope declares, when the procedures of the unit are known
  subroutine check_symbols()
    integer :: e, s, owner, result, name
    owner = scope(current_scope)%owner
    result = 0
    name = 0
    if (owner > 0) then
      result = symbol(owner)%result
      if (.not. scope(current_scope)%is_block) name = symbol(owner)%name
      if (symbol(owner)%kind == s_type .or. symbol(owner)%kind == s_module .and. symbol(owner)%parent > 0) name = 0
    end if
    if (keeps_locals) call keep_locals()
    e = scope(current_scope)%first
    do while (e > 0)
      s = entry(e)%symbol
      if (name > 0 .and. entry(e)%name == name) call check_own_name(s, owner)
      if (symbol(s)%is_procedure .and. symbol(s)%target > 0 .and. symbol(s)%scope == current_scope) call check_target(s)
      if (entry(e)%is_used) then
        if (symbol(s)%kind == s_generic .and. symbol(s)%scope == current_scope) call check_generic(s, 0)     ! joined here
      else if (symbol(s)%scope == current_scope) then
        if (scope(current_scope)%saves_all .and. s /= result .and. .not. symbol(s)%is_automatic) call save_variable(s)
        select case (symbol(s)%kind)
        case (s_variable, s_constant)
          call check_variable(s, s == result)
          if (symbol(s)%kind == s_variable) call check_specification(s)
        case (s_type)
          call check_type(s)
          if (symbol(s)%generic > 0) then
            if (year_at(symbol(s)%token) < 2003) call complain(symbol(s)%token, 'a generic name has the name of this type')
            call check_generic(symbol(s)%generic, 0)
          end if
        case (s_generic)
          call check_generic(s, 0)
        end select
        if (is_procedure_kind(s)) call check_procedure(s)
        if (is_procedure_kind(s) .and. symbol(s)%is_external .and. current_scope /= global_scope) call check_body_specifications(s)
      end if
      e = entry(e)%next
    end do
    call check_bound_operators()
    call check_host_types(0)
  end subroutine check_symbols

  subroutine check_target(s)                         ! procedure(f) :: s
    integer, intent(in) :: s
    integer :: t
    if (has_unknown_target(s)) return
    if (find_outward(current_scope, symbol(s)%target) == 0) call complain(symbol(s)%token, 'the interface is not known')
    t = find_outward(current_scope, symbol(s)%target)
    if (t == 0) return
    if (symbol(t)%kind /= s_intrinsic .or. find_in(current_scope, symbol(s)%target) > 0) return
    if (has_no_specific_name(symbol(s)%target)) call complain(symbol(s)%token, 'this intrinsic procedure has no interface')
  end subroutine check_target

  !> In a program unit or procedure its name means nothing else (F2023 19.3.1)
  subroutine check_own_name(s, owner)
    integer, intent(in) :: s, owner
    integer :: t
    if (s == symbol(owner)%result .or. s == owner .or. symbol(s)%kind == s_generic) return
    if (symbol(owner)%result > 0 .and. symbol(s)%kind == s_type) return
    t = symbol(s)%token
    if (symbol(s)%scope == current_scope .and. t > symbol(owner)%token) &
      call object_to(t, 'the program unit or procedure has this name')
  end subroutine check_own_name

  !> Calls of procedures that follow in the file, see also outer_calls
  subroutine check_following_calls()
    integer :: s
    do s = 1, symbols_used
      if (symbol(s)%called > 0 .and. symbol(s)%scope /= global_scope .and. is_procedure_kind(s)) &
        call check_outer_call(s, symbol(s)%called, symbol(s)%scope)
    end do
    call compare_variants()
    call check_later_levels()
    call check_loop_calls()
    call check_pointer_uses()
  end subroutine check_following_calls

  subroutine keep_locals()                           ! of a procedure that is not recursive
    integer :: place, owner
    place = current_scope
    do while (scope(place)%is_block)
      place = scope(place)%outer
    end do
    owner = scope(place)%owner
    if (owner == 0) return
    if (.not. is_procedure_kind(owner) .or. symbol(owner)%is_recursive) return
    if (has_rule((token(symbol(owner)%token)%place), rule_locals)) scope(current_scope)%saves_all = .true.
  end subroutine keep_locals

  subroutine save_variable(s)                        ! unless its size changes with each call
    integer, intent(in) :: s
    if (symbol(s)%kind /= s_variable .or. symbol(s)%argument > 0 .or. symbol(s)%type == 0) return
    if (.not. symbol(s)%is_allocatable .and. .not. symbol(s)%is_pointer) then
      if (symbol(s)%rank /= 0 .and. symbol(s)%elements < 0) return
      if (types(symbol(s)%type)%base == b_character .and. types(symbol(s)%type)%length < 0) return
    end if
    symbol(s)%is_saved = .true.
  end subroutine save_variable

  ! ------ Attributes

  subroutine check_variable(s, is_result)
    integer, intent(in) :: s
    logical, intent(in) :: is_result
    integer :: owner, t
    logical :: is_dummy
    t = symbol(s)%token
    owner = scope(symbol(s)%scope)%owner
    is_dummy = symbol(s)%argument > 0
    if (symbol(s)%is_procedure) then
      call check_pointer(s)
      return
    end if
    call check_storage(s)
    if (symbol(s)%corank == 0 .and. symbol(s)%kind == s_variable .and. .not. symbol(s)%is_pointer) then
      if (has_lock(symbol(s)%type)) call complain(t, 'a lock or event is a coarray')
    end if
    if (symbol(s)%rank == any_rank .and. symbol(s)%corank > 0) &
      call complain(max(t, symbol(s)%declared), 'an array of any number of dimensions is no coarray')
    if (symbol(s)%is_allocatable .and. (symbol(s)%rank == 0 .or. is_dummy)) &
      call need_standard(t, 2003, 'only a local array was allocatable')
    if (symbol(s)%start > 0 .and. symbol(s)%kind == s_variable) call check_value_place(s, t)
    if (owner > 0) call check_module_variable(s, owner)
    if (is_dummy) call check_dummy(s, owner)
    if (symbol(s)%is_bound .and. .not. is_dummy .and. symbol(s)%kind == s_variable) call check_bound_variable(s, owner)
    if (symbol(s)%kind == s_constant) then
      if (symbol(s)%is_allocatable .or. symbol(s)%is_pointer .or. symbol(s)%is_target .or. is_dummy .or. symbol(s)%is_bound) &
        call complain(t, 'a constant cannot have this attribute')
      if (symbol(s)%rank /= 0 .and. symbol(s)%shape == a_assumed) call complain(t, 'a constant needs a size')
      return
    end if
    if (symbol(s)%is_protected .and. owner > 0) then
      if (symbol(owner)%kind /= s_module) call complain(place_of(s), 'protected is only possible in a module')
    end if
    if (symbol(s)%is_value .and. (symbol(s)%is_allocatable .or. symbol(s)%is_pointer .or. symbol(s)%intent > intent_in .or. &
                                  symbol(s)%shape == a_assumed_size)) &
      call complain(place_of(s), 'value excludes another attribute')
    if (is_dummy .and. (symbol(s)%start > 0 .or. symbol(s)%is_saved)) call complain(t, 'a dummy argument cannot be saved')
    if (is_result .and. symbol(s)%is_bound) call complain(max(t, symbol(s)%declared), 'the result has no name for C')
    if (is_result .and. (symbol(s)%start > 0 .or. symbol(s)%is_saved)) then
      if (symbol(s)%start == 0 .and. symbol(s)%name /= symbol(scope(symbol(s)%scope)%owner)%name) t = max(t, symbol(s)%declared)
      call complain(t, 'the result cannot be saved')
    end if
    if (is_in_pure(0)) then
      if (symbol(s)%start > 0) call complain(t, 'a variable of a pure procedure cannot start with a value')
      if (symbol(s)%is_volatile) call complain(t, 'a variable of a pure procedure cannot be volatile')
      if (symbol(s)%is_saved .and. .not. symbol(s)%is_kept .and. symbol(s)%common == 0) &
        call complain(t, 'a variable of a pure procedure cannot be saved')
    end if
    if (symbol(s)%common /= 0) call check_common(s, is_result)
    if (is_dummy .or. symbol(s)%is_allocatable .or. symbol(s)%is_pointer) return
    if (symbol(s)%type == 0) return
    if (types(symbol(s)%type)%is_class .or. types(symbol(s)%type)%base == b_any) &
      call complain(t, 'class needs a dummy argument, allocatable or pointer')
  end subroutine check_variable

  subroutine check_dummy(s, owner)
    integer, intent(in) :: s, owner
    integer :: t, type
    t = symbol(s)%token
    type = symbol(s)%type
    if (type == 0 .or. owner == 0) return
    if (symbol(s)%is_pointer .and. symbol(s)%intent /= intent_none) &
      call need_standard(t, 2003, 'a pointer had no intent')
    if (symbol(s)%is_value .and. types(type)%base == b_character .and. types(type)%length < 0) &
      call need_standard(t, 2008, 'a text with value needs a constant length')
    if (types(type)%base == b_derived .and. symbol(s)%shape == a_assumed_size .and. symbol(s)%intent == intent_out) then
      if (has_first_value(types(type)%symbol)) call complain(t, 'intent(out) and first values need a known size')
    end if
    if (.not. is_procedure_kind(owner)) return
    if (symbol(owner)%is_pure .and. types(type)%is_class .and. symbol(s)%intent == intent_out) &
      call complain(t, 'an argument of a pure procedure with intent(out) cannot be polymorphic')
    if (symbol(owner)%is_elemental .and. symbol(s)%corank > 0) call complain(t, 'an elemental procedure has no coarray argument')
    if (.not. symbol(owner)%is_bound) return
    if (symbol(s)%is_optional .and. symbol(s)%is_value) call complain(t, 'optional and value are not possible together for C')
    if (symbol(s)%is_pointer .and. symbol(s)%is_contiguous) call complain(t, 'a contiguous pointer is not possible for C')
    if (symbol(s)%corank > 0) call complain(t, 'a coarray is not possible for C')
    if (types(type)%base == b_derived .and. (symbol(s)%is_allocatable .or. symbol(s)%is_pointer)) then
      if (has_first_value(types(type)%symbol)) call complain(t, 'first values are not possible for C')
    end if
    if (types(type)%base == b_character .and. (symbol(s)%is_allocatable .or. symbol(s)%is_pointer) .and. &
        types(type)%length /= l_deferred) call complain(t, 'needs a deferred length for C')
  end subroutine check_dummy

  subroutine check_bound_variable(s, owner)
    integer, intent(in) :: s, owner
    integer :: t, type
    t = symbol(s)%token
    type = symbol(s)%type
    if (symbol(s)%common == 0) then
      if (owner == 0) then
        call complain(t, 'bind(c) needs a variable of a module')
      else if (symbol(owner)%kind /= s_module) then
        call complain(t, 'bind(c) needs a variable of a module')
      end if
    else
      call complain(t, 'a variable in a common block has no bind(c)')
    end if
    if (symbol(s)%is_pointer .or. symbol(s)%is_allocatable) call complain(t, 'bind(c) excludes pointer and allocatable')
    if (type == 0) return
    if (types(type)%base == b_character .and. types(type)%length /= 1) call complain(t, 'needs length 1 for C')
  end subroutine check_bound_variable

  !> A procedure of the same file that is called without an interface, although it needs one (Fortran 2023, 15.4.2.2)
  subroutine check_outer_call(s, t, caller)
    integer, intent(in) :: s, t, caller
    integer :: f, e, place, r
    if (.not. is_procedure_kind(s) .or. symbol(s)%argument > 0) return
    f = s
    if (symbol(s)%scope /= global_scope) then
      if (.not. symbol(s)%is_external .or. symbol(s)%inner > 0) return
      e = find_in(global_scope, symbol(s)%name)
      if (e == 0) return
      f = entry(e)%symbol
    end if
    if (.not. is_procedure_kind(f) .or. symbol(f)%inner == 0) return
    r = result_of(f)
    place = caller
    do while (place > 0)                             ! in the procedure itself, which can be an entry
      if (place == global_scope) exit
      if (scope(place)%owner == f .or. symbol(r)%scope == place .or. symbol(f)%scope == place) return
      if (is_entry(f) .and. scope(place)%owner > 0) then
        if (symbol(f)%token > symbol(scope(place)%owner)%token .and. .not. has_other_between(scope(place)%owner, f)) return
      end if
      place = scope(place)%outer
    end do
    call check_explicit(f, t)
  end subroutine check_outer_call

  function is_entry(f) result(answer)                ! entry f()
    integer, intent(in) :: f
    logical :: answer
    integer :: w_entry
    call enter_text(spelling, 'entry', w_entry)
    answer = token(symbol(f)%token - 1)%value == w_entry
  end function is_entry

  function has_other_between(p, f) result(answer)    ! does a procedure of the program begin between p and the entry f?
    integer, intent(in) :: p, f
    logical :: answer
    integer :: e, s
    answer = .false.
    e = scope(global_scope)%first
    do while (e > 0)
      s = entry(e)%symbol
      if (is_procedure_kind(s) .and. s /= f .and. symbol(s)%token > symbol(p)%token .and. symbol(s)%token < symbol(f)%token) then
        if (.not. is_entry(s)) answer = .true.
      end if
      e = entry(e)%next
    end do
  end function has_other_between

  subroutine check_explicit(f, t)                    ! what has to be known about the procedure f that is used at t
    integer, intent(in) :: f, t
    integer :: i, d, r
    r = result_of(f)
    do i = 1, symbol(f)%arguments
      d = dummy_at(f, i)
      if (symbol(d)%is_star) cycle
      if (symbol(d)%is_optional) call need_interface(t, 'an optional argument')
      if (symbol(d)%is_procedure .or. is_procedure_kind(d)) cycle
      if (symbol(d)%is_allocatable .or. symbol(d)%is_pointer) call need_interface(t, 'an allocatable or pointer argument')
      if (symbol(d)%is_target .and. .not. symbol(d)%is_located) call need_interface(t, 'an argument with target')
      if (symbol(d)%is_value .or. symbol(d)%is_volatile .or. symbol(d)%is_asynchronous) &
        call need_interface(t, 'an argument with value, volatile or asynchronous')
      if (symbol(d)%rank /= 0 .and. symbol(d)%shape == a_assumed .or. symbol(d)%rank == any_rank) &
        call need_interface(t, 'an argument that takes its shape')
      if (symbol(d)%corank > 0) call need_interface(t, 'a coarray argument')
      if (symbol(d)%type == 0) cycle
      if (types(symbol(d)%type)%is_class .or. types(symbol(d)%type)%base == b_any) call need_interface(t, 'a polymorphic argument')
    end do
    if (symbol(f)%kind == s_function) then
      if (symbol(r)%rank /= 0) call need_interface(t, 'an array as the result')
      if (symbol(r)%is_pointer .or. symbol(r)%is_allocatable) call need_interface(t, 'an allocatable or pointer result')
      if (symbol(r)%type > 0) then
        if (types(symbol(r)%type)%base == b_character .and. types(symbol(r)%type)%length < 0 .and. &
            types(symbol(r)%type)%length /= l_assumed) call need_interface(t, 'a result whose length changes')
      end if
    end if
    if (symbol(f)%is_elemental) call need_interface(t, 'an elemental procedure')
    if (symbol(f)%is_bound) call need_interface(t, 'a procedure with bind(c)')
  end subroutine check_explicit

  subroutine need_interface(t, reason)
    integer, intent(in) :: t
    character(len=*), intent(in) :: reason
    call open_buffer(detail, 100)
    call add_detail(reason)
    call object_to(t, 'an explicit interface is needed for this procedure')
  end subroutine need_interface

  subroutine check_module_variable(s, owner)         ! Fortran 2008 saves all of them
    integer, intent(in) :: s, owner
    if (symbol(owner)%kind /= s_module .or. symbol(s)%kind /= s_variable .or. symbol(s)%type == 0) return
    if (.not. symbol(s)%is_kept .or. scope(symbol(s)%scope)%saves_all) return
    if (symbol(s)%is_pointer .or. symbol(s)%is_allocatable) return
    if (types(symbol(s)%type)%base /= b_derived) return
    if (has_first_value(types(symbol(s)%type)%symbol)) &
      call need_standard(symbol(s)%token, 2008, 'a type with first values needs save here')
  end subroutine check_module_variable

  subroutine check_value_place(s, t)                 ! of a variable with a value in its declaration
    integer, intent(in) :: s, t
    if (symbol(s)%common == 0) then
      if (is_block_data .and. .not. symbol(s)%is_shared) call complain(t, 'has to be in a common block')
    else if (.not. is_block_data .or. symbol(s)%common < 0) then
      call need_extension(max(t, symbol(s)%common_token), 'a variable of a common block gets its value in block data')
    end if
  end subroutine check_value_place

  subroutine check_common(s, is_result)              ! all units have to find the same memory
    integer, intent(in) :: s
    logical, intent(in) :: is_result
    integer :: t, type
    t = symbol(s)%token
    type = symbol(s)%type
    if (is_result) call complain(t, 'the result cannot be in a common block')
    if (symbol(s)%common > 0) call check_block_name(s)
    if (symbol(s)%is_allocatable) call complain(t, 'an allocatable variable cannot be in a common block')
    if (type == 0) return
    if (types(type)%base == b_character .and. types(type)%length < 0 .and. .not. symbol(s)%is_pointer) call complain(t, &
      'a text in a common block needs a constant length')
    if (types(type)%base /= b_derived) return
    if (symbol(types(type)%symbol)%token == 0) return          ! c_ptr and c_funptr: 8 bytes, as all compilers take them
    if (.not. symbol(types(type)%symbol)%is_sequence) call complain(t, 'a type in a common block needs sequence')
    if (has_first_value(types(type)%symbol)) call complain(t, 'a type with first values cannot be in a common block')
  end subroutine check_common

  subroutine check_block_name(s)                     ! of the common block with the variable s
    integer, intent(in) :: s
    integer :: e, other
    e = find_in(current_scope, symbol(s)%common)
    if (e == 0) return
    other = entry(e)%symbol
    if (symbol(other)%kind == s_constant) call object_to(symbol(s)%common_token, 'the common block has the name of a constant')
    if (symbol(other)%kind == s_intrinsic .or. is_procedure_kind(other) .and. symbol(other)%is_external) &
      call object_to(symbol(s)%common_token, 'the common block has the name of a procedure')
  end subroutine check_block_name

  recursive function has_first_value(type) result(answer)
    integer, intent(in) :: type
    logical :: answer
    integer :: e, c
    answer = .false.
    if (symbol(type)%inner == 0) return
    e = scope(symbol(type)%inner)%first
    do while (e > 0 .and. .not. answer)
      c = entry(e)%symbol
      if (symbol(c)%kind == s_component) then
        answer = symbol(c)%start > 0
        if (.not. answer .and. symbol(c)%type > 0 .and. .not. symbol(c)%is_pointer .and. .not. symbol(c)%is_allocatable) then
          if (types(symbol(c)%type)%base == b_derived) answer = has_first_value(types(symbol(c)%type)%symbol)
        end if
      end if
      e = entry(e)%next
    end do
  end function has_first_value

  subroutine check_interface_name(s)                 ! procedure(x) :: s, where x can be generic if it is a procedure, too
    integer, intent(in) :: s
    integer :: e
    if (symbol(s)%target == 0) return
    if (procedure_named((symbol(s)%scope), (symbol(s)%target)) == 0 .and. is_name_of_generic(s)) &
      call complain(symbol(s)%token, 'a generic name is no interface')
    e = find_in((symbol(s)%scope), (symbol(s)%target))
    if (e == 0) return
    if (entry(e)%is_used .or. .not. symbol(entry(e)%symbol)%is_procedure) return
    if (symbol(entry(e)%symbol)%token > symbol(s)%token) &
      call complain(symbol(s)%token, 'the interface has its own declaration below')
  end subroutine check_interface_name

  function is_name_of_generic(s) result(answer)
    integer, intent(in) :: s
    logical :: answer
    integer :: place, e
    answer = .false.
    place = symbol(s)%scope
    do while (place > 0)
      e = find_in(place, symbol(s)%target)
      if (e > 0) then
        answer = symbol(entry(e)%symbol)%kind == s_generic
        return
      end if
      if (place == global_scope) return
      place = scope(place)%outer
    end do
  end function is_name_of_generic

  subroutine check_pointer(s)                        ! to a procedure
    integer, intent(in) :: s
    integer :: procedure
    call check_interface_name(s)
    procedure = interface_of(s)
    if (procedure == 0 .or. .not. symbol(s)%is_pointer) return
    if (symbol(procedure)%is_elemental .and. symbol(procedure)%kind /= s_intrinsic) &
      call complain(symbol(s)%token, 'an elemental procedure is not possible here')
  end subroutine check_pointer

  subroutine check_storage(s)                        ! also of components
    integer, intent(in) :: s
    integer :: t
    t = symbol(s)%token
    if (symbol(s)%is_allocatable .and. symbol(s)%is_pointer) call complain(t, 'allocatable or pointer, not both')
    if (symbol(s)%is_allocatable .and. symbol(s)%start > 0) call complain(t, 'an allocatable variable cannot start with a value')
    if (symbol(s)%is_target .and. symbol(s)%is_pointer) call complain(t, 'target or pointer, not both')
    if (symbol(s)%corank > 0 .and. symbol(s)%is_pointer) call complain(t, 'a coarray is no pointer')
    if (symbol(s)%is_contiguous) then
      if (symbol(s)%rank == 0 .or. .not. (symbol(s)%is_pointer .or. symbol(s)%shape == a_assumed .or. &
                                          symbol(s)%rank == any_rank)) call object_to(t, &
        'contiguous needs an array pointer or argument')
    end if
    if (symbol(s)%type == 0) return
    if (types(symbol(s)%type)%base == b_derived .and. .not. types(symbol(s)%type)%is_class) then
      if (symbol(types(symbol(s)%type)%symbol)%is_abstract) call complain(t, 'an abstract type needs class')
    end if
  end subroutine check_storage

  subroutine check_procedure(s)
    integer, intent(in) :: s
    integer :: e, i, dummy, result
    if (symbol(s)%inner == 0) return
    result = symbol(s)%result
    if (symbol(s)%is_elemental .and. symbol(s)%is_bound) &
      call complain(symbol(s)%token, 'an elemental procedure cannot have bind(c)')
    if (symbol(s)%is_bound .and. symbol(s)%argument == 0 .and. is_internal(s)) &
      call need_standard(symbol(s)%token, 2008, 'an internal procedure had no bind(c)')
    if (symbol(s)%is_elemental .and. result > 0) then
      if (symbol(result)%is_pointer .or. symbol(result)%is_allocatable) &
        call complain(place_of_result(s, result), 'the result of an elemental function is one value')
      if (symbol(result)%rank /= 0) call complain(symbol(result)%token, 'the result of an elemental function is one value')
    end if
    if (symbol(s)%is_pure .and. result > 0) then
      if (symbol(result)%is_allocatable .and. symbol(result)%type > 0) then
        if (types(symbol(result)%type)%is_class) &
      call complain(place_of_result(s, result), 'a pure function gives no polymorphic value')
      end if
    end if
    if (result > 0) then
      if (symbol(result)%corank > 0) then
        if (symbol(result)%name == symbol(s)%name) call complain(symbol(s)%token, 'the result cannot be a coarray')
        call complain(place_of(result), 'the result cannot be a coarray')
      end if
    end if
    if (symbol(s)%is_bound .and. result > 0) call check_bound_result(s, result)
    if (symbol(s)%is_elemental .and. symbol(s)%is_recursive) return
    e = scope(symbol(s)%inner)%first
    do i = 1, symbol(s)%arguments
      dummy = entry(e)%symbol
      if (symbol(s)%is_bound .and. symbol(dummy)%is_star) &
        call complain(symbol(s)%token, 'an alternate return is not possible with bind(c)')
      if (symbol(s)%is_elemental) then
        if (symbol(dummy)%rank /= 0 .or. symbol(dummy)%is_pointer .or. symbol(dummy)%is_allocatable .or. &
            symbol(dummy)%is_procedure .or. is_procedure_kind(dummy)) &
          call complain(symbol(dummy)%token, 'an elemental procedure needs arguments with one value')
      end if
      if (symbol(s)%is_pure .and. symbol(dummy)%kind == s_variable .and. &
          .not. symbol(dummy)%is_procedure .and. .not. is_lost(symbol(dummy)%name)) then
        if (symbol(dummy)%intent == intent_none .and. symbol(dummy)%is_value) &
          call need_standard(symbol(s)%token, 2008, 'an argument of a pure procedure needs an intent, also with value')
        if (symbol(dummy)%intent == intent_none .and. .not. symbol(dummy)%is_value .and. .not. symbol(dummy)%is_pointer) &
          call complain(symbol(dummy)%token, 'an argument of a pure procedure needs an intent')
        if (result > 0 .and. symbol(dummy)%intent > intent_in .and. .not. (is_extended .and. symbol(dummy)%is_pointer)) &
          call object_to(symbol(dummy)%token, 'a pure function cannot change its arguments')
      end if
      if (symbol(s)%is_bound .and. symbol(dummy)%kind == s_variable) call check_bound_dummy(s, dummy)
      if (symbol(s)%is_pure .and. is_procedure_kind(dummy) .and. .not. symbol(dummy)%is_pure .and. symbol(dummy)%inner > 0) &
        call complain(symbol(dummy)%token, 'a procedure as argument of a pure one has to be pure')
      e = entry(e)%next
    end do
  end subroutine check_procedure

  subroutine check_bound_result(s, result)           ! C gets one value of a type that it has, too
    integer, intent(in) :: s, result
    integer :: t, type
    t = symbol(s)%token
    type = symbol(result)%type
    if (symbol(result)%is_pointer .or. symbol(result)%is_allocatable) &
      call complain(t, 'a pointer or allocatable result is not possible for C')
    if (type == 0) return
    if (types(type)%is_class) call complain(t, 'a polymorphic result is not possible for C')
    if (types(type)%base == b_logical .and. types(type)%kind /= 1) &
      call need_extension(t, 'a logical result for C has the kind c_bool')
    if (types(type)%base /= b_derived) return
    if (.not. symbol(types(type)%symbol)%is_bound .and. symbol(types(type)%symbol)%token > 0) &
      call complain(t, 'a type without bind(c) is not possible for C')
  end subroutine check_bound_result

  !> An argument for C that comes with a description of its memory
  function is_described(s) result(answer)
    integer, intent(in) :: s
    logical :: answer
    answer = symbol(s)%is_pointer .or. symbol(s)%is_allocatable .or. symbol(s)%rank == any_rank .or. &
      (symbol(s)%rank > 0 .and. symbol(s)%shape == a_assumed)
  end function is_described

  subroutine check_bound_dummy(s, dummy)             ! what C can give to the procedure s
    integer, intent(in) :: s, dummy
    integer :: t, type
    t = symbol(s)%token
    type = symbol(dummy)%type
    if (symbol(dummy)%corank > 0) call complain(t, 'a coarray is not possible for C')
    if (symbol(dummy)%is_optional .and. symbol(dummy)%is_value) call complain(t, &
      'optional and value are not possible together for C')
    if (type > 0) then
      if (types(type)%is_class) call complain(t, 'a polymorphic argument is not possible for C')
      if (types(type)%base == b_derived .and. .not. is_described(dummy)) then
        if (.not. symbol(types(type)%symbol)%is_bound .and. symbol(types(type)%symbol)%token > 0) &
          call complain(t, 'a type without bind(c) is not possible for C')
      end if
    end if
    if (type > 0 .and. (symbol(dummy)%is_pointer .or. symbol(dummy)%is_allocatable)) then
      if (types(type)%base == b_derived) then
        if (has_first_value(types(type)%symbol)) call complain(t, 'first values are not possible for C')
      end if
      if (types(type)%base == b_character .and. types(type)%length /= l_deferred) call complain(t, &
        'needs a deferred length for C')
    end if
    if (symbol(dummy)%is_pointer .or. symbol(dummy)%is_allocatable) &
      call need_standard(t, 2018, 'an argument for C was no pointer and not allocatable')
    if (type == 0 .or. symbol(dummy)%is_pointer .or. symbol(dummy)%is_allocatable) return
    if (symbol(dummy)%rank /= 0 .and. symbol(dummy)%shape == a_assumed .or. symbol(dummy)%rank == any_rank) &
      call need_standard(t, 2018, 'an argument for C did not take its shape')
    if (types(type)%base /= b_character .or. symbol(dummy)%rank == any_rank) return
    if (types(type)%length == l_assumed) call need_standard(t, 2018, 'a text for C had length 1')
    if (types(type)%length /= 1 .and. types(type)%length /= l_assumed .and. &
        (symbol(dummy)%rank == 0 .or. symbol(dummy)%shape /= a_assumed)) call complain(t, 'needs length 1 or * for C')
  end subroutine check_bound_dummy

  ! ------ Types

  subroutine check_type(s)
    integer, intent(in) :: s
    integer :: e, c
    if (symbol(s)%is_bound) then
      if (symbol(s)%parent > 0) call complain(symbol(symbol(s)%parent)%token, &
        'a type with bind(c) extends this one')
      if (symbol(s)%is_abstract) call complain(symbol(s)%token, 'a type with bind(c) cannot be abstract')
      if (symbol(s)%inner > 0) then
        if (scope(symbol(s)%inner)%first == 0) call need_extension(symbol(s)%token, 'a type with bind(c) needs a component')
      end if
    end if
    if (symbol(s)%first_specific > 0) call check_finals(s)
    if (symbol(s)%inner == 0) return
    e = scope(symbol(s)%inner)%first
    do while (e > 0)
      c = entry(e)%symbol
      if (symbol(c)%scope == symbol(s)%inner) then
        if (symbol(c)%kind == s_component .and. symbol(c)%parent == 0) call check_component(c, s)
        if (symbol(c)%kind == s_binding) call check_binding(c, s)
        if (symbol(c)%kind == s_generic) call check_generic(c, s)
      end if
      e = entry(e)%next
    end do
    if (symbol(s)%parent > 0 .and. .not. symbol(s)%is_abstract) call check_deferred(s, symbol(s)%parent)
  end subroutine check_type

  subroutine check_component(c, type)
    integer, intent(in) :: c, type
    integer :: s, t
    t = symbol(c)%token
    if (symbol(c)%is_procedure) call check_interface_name(c)
    if (symbol(c)%is_procedure .and. symbol(c)%target > 0) call check_target(c)
    if (symbol(type)%is_bound .and. (symbol(c)%is_pointer .or. symbol(c)%is_allocatable .or. symbol(c)%is_procedure)) &
      call complain(t, 'bind(c) excludes pointer and allocatable')
    if (symbol(type)%is_bound .and. symbol(c)%type > 0 .and. .not. symbol(c)%is_procedure) then
      if (types(symbol(c)%type)%base == b_derived) then
        s = types(symbol(c)%type)%symbol             ! without a place it is c_ptr or c_funptr
        if (.not. symbol(s)%is_bound .and. symbol(s)%token > 0) &
          call object_to(symbol(s)%token, 'a type with bind(c) has this one as a part')
      end if
    end if
    if (symbol(type)%is_sequence .and. symbol(c)%type > 0 .and. .not. symbol(c)%is_procedure) then
      if (types(symbol(c)%type)%is_class) call complain(t, 'a type with sequence or bind(c) has no polymorphic component')
      if (symbol(type)%is_bound .and. types(symbol(c)%type)%base == b_character .and. types(symbol(c)%type)%length /= 1) &
        call complain(t, 'needs length 1 for C')
    end if
    if (symbol(c)%is_pointer .and. symbol(c)%corank == 0 .and. .not. symbol(c)%is_procedure) then
      if (has_lock(symbol(c)%type)) call complain(t, 'no pointer can lead to a lock or event')
    end if
    if (symbol(type)%parent > 0) then
      if (find_component(symbol(type)%parent, symbol(c)%name) > 0) call object_to(t, 'the extended type has this name already')
    end if
    if (symbol(c)%is_procedure) then
      if (.not. symbol(c)%is_pointer) call complain(t, 'needs pointer')
      s = 0
      if (.not. symbol(c)%has_no_pass .and. symbol(c)%target > 0) s = interface_of(c)
      if (s > 0) then
        if (symbol(s)%arguments == 0) call complain(t, 'needs an argument for the object')
      end if
      return
    end if
    call check_storage(c)
    if (symbol(c)%rank /= 0 .and. symbol(c)%shape == a_assumed .and. .not. symbol(c)%is_allocatable .and. &
        .not. symbol(c)%is_pointer) call complain(t, 'needs a size')
    if (symbol(c)%rank /= 0 .and. symbol(c)%shape == a_explicit .and. (symbol(c)%is_allocatable .or. symbol(c)%is_pointer)) &
      call complain(t, 'the size of an allocatable array comes with allocate')
    if (symbol(c)%length > 0 .and. types(symbol(c)%type)%base == b_character) then
      if (.not. is_unknown(symbol(c)%length)) then
        if (.not. has_type_parameter(symbol(c)%length) .and. .not. is_constant_expression(symbol(c)%length)) &
          call complain(node(symbol(c)%length)%token, 'the length of a component has to be constant')
      end if
    end if
    if (symbol(c)%is_allocatable .or. symbol(c)%is_pointer) return
    if (symbol(c)%start > 0) then
      if (symbol(c)%bounds > 0) call refuse_length_parameter(symbol(c)%bounds, t)
      if (symbol(c)%length > 0) call refuse_length_parameter(symbol(c)%length, t)
    end if
    if (types(symbol(c)%type)%is_class .or. types(symbol(c)%type)%base == b_any) call complain(t, &
      'class needs allocatable or pointer')
    if (types(symbol(c)%type)%symbol == type) call complain(t, 'a type in itself needs allocatable or pointer')
  end subroutine check_component

  recursive function has_type_parameter(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    integer :: child, s
    answer = .false.
    if (node(n)%kind == e_name) then
      s = node(n)%symbol
      if (s > 0) answer = symbol(s)%kind == s_parameter
    end if
    child = node(n)%child
    do while (child > 0 .and. .not. answer)
      answer = has_type_parameter(child)
      child = node(child)%next
    end do
  end function has_type_parameter

  recursive subroutine refuse_length_parameter(n, t)             ! in the size of a component with a first value
    integer, intent(in) :: n, t
    integer :: child, s
    if (node(n)%kind == e_name) then
      s = node(n)%symbol
      if (s > 0) then
        if (symbol(s)%kind == s_parameter .and. symbol(s)%is_value) call complain(t, 'a first value needs a constant size')
      end if
    end if
    child = node(n)%child
    do while (child > 0)
      call refuse_length_parameter(child, t)
      child = node(child)%next
    end do
  end subroutine refuse_length_parameter

  subroutine check_binding(b, type)
    integer, intent(in) :: b, type
    integer :: t, procedure, inherited
    t = symbol(b)%token
    if (symbol(b)%is_deferred .and. .not. symbol(type)%is_abstract) call complain(t, 'deferred needs an abstract type')
    procedure = interface_of(b)
    if (procedure == 0) then
      if (.not. sees_unknown()) call complain(t, 'the procedure is not known')
      return
    end if
    if (.not. is_procedure_kind(procedure)) call complain(t, 'no procedure')
    if (symbol(procedure)%arguments < 0) call complain(t, 'the interface is not known')
    if (symbol(procedure)%is_abstract .and. .not. symbol(b)%is_deferred) call complain(t, &
        'needs a procedure, not only an interface')
    if (.not. symbol(procedure)%is_external .and. scope(symbol(procedure)%scope)%owner > 0 .and. &
        symbol(procedure)%argument == 0 .and. .not. symbol(b)%is_deferred) then
      if (is_procedure_kind(scope(symbol(procedure)%scope)%owner) .or. &
          symbol(scope(symbol(procedure)%scope)%owner)%kind == s_program) &
        call complain(t, 'an internal procedure cannot belong to a type')
    end if
    if (.not. symbol(b)%has_no_pass) call check_object(b, procedure, type)
    if (symbol(type)%parent == 0) return
    inherited = replaced_binding(b)
    if (inherited == 0) return
    if (symbol(inherited)%kind /= s_binding) call object_to(t, 'the extended type has this name already')
    call check_override(b, procedure, inherited)
  end subroutine check_binding

  subroutine check_object(b, procedure, type)        ! the argument for a in a%b()
    integer, intent(in) :: b, procedure, type
    integer :: place, dummy, own
    place = 1
    if (symbol(b)%pass > 0) place = number_of_dummy(procedure, symbol(b)%pass)
    if (place == 0 .or. symbol(procedure)%arguments == 0) call complain(symbol(b)%token, 'no argument for the object')
    dummy = dummy_at(procedure, place)
    if (symbol(dummy)%type == 0 .or. symbol(dummy)%is_procedure) call complain(symbol(b)%token, 'no argument for the object')
    own = types(symbol(dummy)%type)%symbol
    if (symbol(type)%is_optional .and. own > 0) own = symbol(own)%result         ! the pattern of a type with parameters
    if (own /= type .and. types(symbol(dummy)%type)%symbol /= type) call complain(symbol(b)%token, &
        'the argument for the object has another type')
    if (.not. types(symbol(dummy)%type)%is_class .and. .not. symbol(type)%is_sequence) &
      call complain(symbol(b)%token, 'the argument for the object needs class')
    if (symbol(dummy)%rank /= 0 .or. symbol(dummy)%is_allocatable .or. symbol(dummy)%is_pointer) &
      call complain(symbol(b)%token, 'the argument for the object has to be one value without pointer and allocatable')
  end subroutine check_object

  subroutine check_override(b, procedure, inherited)
    integer, intent(in) :: b, procedure, inherited
    integer :: old, i, a, c, t, difference
    t = symbol(b)%token
    old = interface_of(inherited)
    if (old == 0) return
    if (symbol(old)%arguments < 0) return
    if (symbol(b)%has_no_pass .neqv. symbol(inherited)%has_no_pass) call complain(t, 'nopass is different from the extended type')
    if (symbol(b)%is_deferred .and. .not. symbol(inherited)%is_deferred) call complain(t, 'replaces a procedure by a deferred one')
    if (symbol(procedure)%kind /= symbol(old)%kind .or. symbol(procedure)%arguments /= symbol(old)%arguments .or. &
        symbol(procedure)%rank /= symbol(old)%rank) call complain(t, 'does not fit to the procedure of the extended type')
    if (symbol(old)%is_pure .and. .not. symbol(procedure)%is_pure) call complain(t, 'has to be pure as in the extended type')
    if (symbol(old)%is_elemental .neqv. symbol(procedure)%is_elemental) &
      call complain(t, 'has to be elemental if and only if that of the extended type is')
    if (symbol(old)%type > 0 .and. symbol(procedure)%type > 0) then
      if (.not. same_types(symbol(old)%type, symbol(procedure)%type)) call complain(t, 'other result than in the extended type')
    end if
    do i = 1, symbol(old)%arguments
      a = dummy_at(old, i)
      c = dummy_at(procedure, i)
      if (symbol(a)%name /= symbol(c)%name) call complain(t, 'other names of arguments than in the extended type')
      if (.not. is_object(b, procedure, i) .and. symbol(a)%type > 0 .and. symbol(c)%type > 0) then
        if (.not. same_types(symbol(a)%type, symbol(c)%type) .or. symbol(a)%rank /= symbol(c)%rank) &
          call complain(t, 'other arguments than in the extended type')
      end if
      difference = 0
      if (is_object(b, procedure, i)) call compare_attributes(a, c, difference)
      if (.not. is_object(b, procedure, i)) call compare_dummies(a, c, difference)
      call tell_difference(difference, c)
      if (difference > 0) call complain(t, 'other arguments than in the extended type')
    end do
    if (symbol(old)%result == 0 .or. symbol(procedure)%result == 0) return
    call compare_results(procedure, old, difference)
    call tell_difference(difference, 0)
    if (difference > 0) call complain(t, 'other result than in the extended type')
  end subroutine check_override

  function is_object(b, procedure, number) result(answer)
    integer, intent(in) :: b, procedure, number
    logical :: answer
    integer :: place
    answer = .false.
    if (symbol(b)%has_no_pass) return
    place = 1
    if (symbol(b)%pass > 0) place = number_of_dummy(procedure, symbol(b)%pass)
    answer = place == number
  end function is_object

  subroutine check_deferred(s, ancestor)             ! a type that is not abstract has all procedures
    integer, intent(in) :: s, ancestor
    integer :: e, b, t
    t = ancestor
    do while (t > 0)
      e = 0
      if (symbol(t)%inner > 0) e = scope(symbol(t)%inner)%first
      do while (e > 0)
        b = entry(e)%symbol
        if (symbol(b)%kind == s_binding) then
          if (symbol(b)%is_deferred) then
            b = find_replacement(s, b)
            if (symbol(b)%is_deferred) call complain(symbol(s)%token, 'a deferred procedure is missing')
          end if
        end if
        e = entry(e)%next
      end do
      t = symbol(t)%parent
    end do
  end subroutine check_deferred

end module constraints
