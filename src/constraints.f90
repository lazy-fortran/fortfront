! What the standard forbids although every single name and type is right: attributes that exclude each other, types whose procedures do not
! fit, generic names that mean two procedures at once.
module constraints
  use fortran_tokens, only: is_lost, token, spelling, statement, statements, statement_of, symbol_code, k_name, k_symbol, &
                            k_end
  use names, only: put_name, enter_text
  use buffers, only: open_buffer
  use messages, only: detail, add_detail, complain, keeps_locals, has_rule, rule_locals
  use tree, only: node, e_name
  use symbols, only: symbol, types, entry, scope, specific, current_scope, is_procedure_kind, b_derived, b_any, b_character, &
                     any_rank, l_assumed, l_deferred, symbols_used, global_scope, find_in, &
                     a_assumed, a_assumed_size, a_explicit, s_variable, s_constant, s_type, s_component, s_generic, s_binding, &
                     s_module, s_intrinsic, intent_none, intent_in, s_parameter, b_unknown, s_unknown, sees_unknown, &
                     s_function, s_subroutine, intent_out
  use references, only: replaced_binding, find_replacement, find_bound_specific
  use references, only: interface_of, result_of, find_component, same_types, is_extension, procedure_named, is_protected
  implicit none
  private
  public :: check_symbols, check_external_types, check_outer_call, has_first_value

contains

  ! All names that the current scope declares, when the procedures of the unit are known
  subroutine check_symbols()
    integer :: e, s, owner, result
    owner = scope(current_scope)%owner
    result = 0
    if (owner > 0) result = symbol(owner)%result
    if (keeps_locals) call keep_locals()
    e = scope(current_scope)%first
    do while (e > 0)
      s = entry(e)%symbol
      if (.not. entry(e)%is_used .and. symbol(s)%scope == current_scope) then
        if (scope(current_scope)%saves_all .and. s /= result .and. .not. symbol(s)%is_automatic) call save_variable(s)
        select case (symbol(s)%kind)
        case (s_variable, s_constant)
          call check_variable(s, s == result)
        case (s_type)
          call check_type(s)
          if (symbol(s)%generic > 0) call check_generic(symbol(s)%generic, 0)
        case (s_generic)
          call check_generic(s, 0)
        end select
        if (is_procedure_kind(s)) call check_procedure(s)
      end if
      e = entry(e)%next
    end do
  end subroutine check_symbols

  !> A function outside of modules has one type in the whole file, also where it is only called. Calls of procedures that follow
  subroutine check_external_types()
    integer :: s, e, f, result
    do s = 1, symbols_used
      if (symbol(s)%called > 0 .and. symbol(s)%scope /= global_scope) &
        call check_outer_call(s, symbol(s)%called, symbol(s)%scope)
      if (symbol(s)%kind /= s_function .or. .not. symbol(s)%is_external .or. symbol(s)%scope == global_scope) cycle
      if (symbol(s)%argument > 0 .or. symbol(s)%inner > 0 .or. symbol(s)%type == 0 .or. symbol(s)%token == 0) cycle
      e = find_in(global_scope, symbol(s)%name)
      if (e == 0) cycle
      f = entry(e)%symbol
      if (symbol(f)%kind /= s_function .or. symbol(f)%inner == 0) cycle
      result = result_of(f)
      if (symbol(result)%type == 0) cycle
      if (.not. same_types(symbol(s)%type, symbol(result)%type)) &
        call complain(symbol(s)%token, 'the function has another type')
    end do
  end subroutine check_external_types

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
    if (is_dummy) call check_dummy(s, owner)
    if (symbol(s)%is_bound .and. .not. is_dummy .and. symbol(s)%kind == s_variable) call check_bound_variable(s, owner)
    if (symbol(s)%kind == s_constant) then
      if (symbol(s)%is_allocatable .or. symbol(s)%is_pointer .or. symbol(s)%is_target .or. is_dummy) &
        call complain(t, 'a constant cannot have this attribute')
      if (symbol(s)%rank /= 0 .and. symbol(s)%shape == a_assumed) call complain(t, 'a constant needs a size')
      return
    end if
    if (symbol(s)%is_protected .and. owner > 0) then
      if (symbol(owner)%kind /= s_module) call complain(t, 'protected is only possible in a module')
    end if
    if (symbol(s)%is_value .and. (symbol(s)%is_allocatable .or. symbol(s)%is_pointer .or. symbol(s)%intent > intent_in .or. &
                                  symbol(s)%shape == a_assumed_size)) call complain(t, 'value excludes another attribute')
    if (is_dummy .and. (symbol(s)%start > 0 .or. symbol(s)%is_saved)) call complain(t, 'a dummy argument cannot be saved')
    if (is_result .and. (symbol(s)%start > 0 .or. symbol(s)%is_saved)) call complain(t, 'the result cannot be saved')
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
    integer :: f, e, i, d, place, r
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
      place = scope(place)%outer
    end do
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
  end subroutine check_outer_call

  subroutine need_interface(t, reason)
    integer, intent(in) :: t
    character(len=*), intent(in) :: reason
    call open_buffer(detail, 100)
    call add_detail(reason)
    call complain(t, 'an explicit interface is needed for this procedure')
  end subroutine need_interface

  subroutine check_common(s, is_result)              ! all units have to find the same memory
    integer, intent(in) :: s
    logical, intent(in) :: is_result
    integer :: t, type
    t = symbol(s)%token
    type = symbol(s)%type
    if (is_result) call complain(t, 'the result cannot be in a common block')
    if (symbol(s)%is_allocatable) call complain(t, 'an allocatable variable cannot be in a common block')
    if (type == 0) return
    if (types(type)%base == b_character .and. types(type)%length < 0) call complain(t, &
      'a text in a common block needs a constant length')
    if (types(type)%base /= b_derived) return
    if (.not. symbol(types(type)%symbol)%is_sequence) call complain(t, 'a type in a common block needs sequence')
    if (has_first_value(types(type)%symbol)) call complain(t, 'a type with first values cannot be in a common block')
  end subroutine check_common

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

  subroutine check_pointer(s)                        ! to a procedure
    integer, intent(in) :: s
    integer :: procedure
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
    if (symbol(s)%is_contiguous) then
      if (symbol(s)%rank == 0 .or. .not. (symbol(s)%is_pointer .or. symbol(s)%shape == a_assumed .or. &
                                          symbol(s)%rank == any_rank)) call complain(t, &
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
    if (symbol(s)%is_elemental .and. result > 0) then
      if (symbol(result)%rank /= 0 .or. symbol(result)%is_pointer .or. symbol(result)%is_allocatable) &
        call complain(symbol(result)%token, 'the result of an elemental function is one value')
    end if
    if (symbol(s)%is_elemental .and. symbol(s)%is_recursive) return
    e = scope(symbol(s)%inner)%first
    do i = 1, symbol(s)%arguments
      dummy = entry(e)%symbol
      if (symbol(s)%is_elemental) then
        if (symbol(dummy)%rank /= 0 .or. symbol(dummy)%is_pointer .or. symbol(dummy)%is_allocatable .or. &
            symbol(dummy)%is_procedure .or. is_procedure_kind(dummy)) &
          call complain(symbol(dummy)%token, 'an elemental procedure needs arguments with one value')
      end if
      if (symbol(s)%is_pure .and. symbol(dummy)%kind == s_variable .and. &
          .not. symbol(dummy)%is_procedure .and. .not. is_lost(symbol(dummy)%name)) then
        if (symbol(dummy)%intent == intent_none .and. .not. symbol(dummy)%is_value .and. .not. symbol(dummy)%is_pointer) &
          call complain(symbol(dummy)%token, 'an argument of a pure procedure needs an intent')
        if (result > 0 .and. symbol(dummy)%intent > intent_in) &
          call complain(symbol(dummy)%token, 'a pure function cannot change its arguments')
      end if
      e = entry(e)%next
    end do
  end subroutine check_procedure

  ! ------ Types

  subroutine check_type(s)
    integer, intent(in) :: s
    integer :: e, c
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
    integer :: t
    t = symbol(c)%token
    if (symbol(type)%is_bound .and. (symbol(c)%is_pointer .or. symbol(c)%is_allocatable .or. symbol(c)%is_procedure)) &
      call complain(t, 'bind(c) excludes pointer and allocatable')
    if (symbol(type)%is_sequence .and. symbol(c)%type > 0 .and. .not. symbol(c)%is_procedure) then
      if (types(symbol(c)%type)%is_class) call complain(t, 'a type with sequence or bind(c) has no polymorphic component')
      if (symbol(type)%is_bound .and. types(symbol(c)%type)%base == b_character .and. types(symbol(c)%type)%length /= 1) &
        call complain(t, 'needs length 1 for C')
    end if
    if (symbol(type)%parent > 0) then
      if (find_component(symbol(type)%parent, symbol(c)%name) > 0) call complain(t, 'the extended type has this name already')
    end if
    if (symbol(c)%is_procedure) then
      if (.not. symbol(c)%is_pointer) call complain(t, 'needs pointer')
      return
    end if
    call check_storage(c)
    if (symbol(c)%rank /= 0 .and. symbol(c)%shape == a_assumed .and. .not. symbol(c)%is_allocatable .and. &
        .not. symbol(c)%is_pointer) call complain(t, 'needs a size')
    if (symbol(c)%rank /= 0 .and. symbol(c)%shape == a_explicit .and. (symbol(c)%is_allocatable .or. symbol(c)%is_pointer)) &
      call complain(t, 'the size of an allocatable array comes with allocate')
    if (symbol(c)%is_allocatable .or. symbol(c)%is_pointer) return
    if (symbol(c)%start > 0) then
      if (symbol(c)%bounds > 0) call refuse_length_parameter(symbol(c)%bounds, t)
      if (symbol(c)%length > 0) call refuse_length_parameter(symbol(c)%length, t)
    end if
    if (types(symbol(c)%type)%is_class .or. types(symbol(c)%type)%base == b_any) call complain(t, &
      'class needs allocatable or pointer')
    if (types(symbol(c)%type)%symbol == type) call complain(t, 'a type in itself needs allocatable or pointer')
  end subroutine check_component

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
    if (.not. symbol(b)%has_no_pass) call check_object(b, procedure, type)
    if (symbol(type)%parent == 0) return
    inherited = replaced_binding(b)
    if (inherited == 0) return
    if (symbol(inherited)%kind /= s_binding) call complain(t, 'the extended type has this name already')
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
    integer :: old, i, a, c, t
    t = symbol(b)%token
    old = interface_of(inherited)
    if (old == 0) return
    if (symbol(old)%arguments < 0) return
    if (symbol(b)%has_no_pass .neqv. symbol(inherited)%has_no_pass) call complain(t, 'nopass is different from the extended type')
    if (symbol(b)%is_deferred .and. .not. symbol(inherited)%is_deferred) call complain(t, 'replaces a procedure by a deferred one')
    if (symbol(procedure)%kind /= symbol(old)%kind .or. symbol(procedure)%arguments /= symbol(old)%arguments .or. &
        symbol(procedure)%rank /= symbol(old)%rank) call complain(t, 'does not fit to the procedure of the extended type')
    if (symbol(old)%is_pure .and. .not. symbol(procedure)%is_pure) call complain(t, 'has to be pure as in the extended type')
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
    end do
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

  function dummy_at(procedure, number) result(s)
    integer, intent(in) :: procedure, number
    integer :: s, e, i
    e = scope(symbol(procedure)%inner)%first
    do i = 2, number
      e = entry(e)%next
    end do
    s = entry(e)%symbol
  end function dummy_at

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

  ! ------ Generic names

  subroutine check_generic(g, type)                  ! type = 0: not of a type
    integer, intent(in) :: g, type
    integer :: i, k, a, b, object_a, object_b
    logical :: has_function, has_subroutine
    has_function = .false.
    has_subroutine = .false.
    i = symbol(g)%first_specific
    do while (i > 0)
      a = specific_symbol(i, type)
      if (a == 0 .and. .not. sees_unknown()) call complain(symbol(g)%token, 'a procedure of this name is not known')
      if (is_specific(a)) then
        object_a = object_place(a, type)
        a = interface_of(a)
        if (a > 0) then
          if (is_procedure_kind(a)) then
            if (symbol(a)%result > 0) has_function = .true.
            if (symbol(a)%result == 0) has_subroutine = .true.
          end if
          k = specific(i)%next
          do while (k > 0)
            b = specific_symbol(k, type)
            object_b = 0
            if (b > 0) then
              object_b = object_place(b, type)
              if (symbol(b)%kind /= s_generic) b = interface_of(b)
            end if
            if (b > 0) then
              if (is_specific(b)) then
                if (is_same_for_calls(a, b, object_a, object_b, .not. is_operator(g))) &
                  call complain_about_two(g, a, b, type)
              end if
            end if
            k = specific(k)%next
          end do
        end if
      end if
      i = specific(i)%next
    end do
    if (has_function .and. has_subroutine .and. .not. has_type_name(g)) &
      call complain(symbol(g)%token, 'functions and subroutines under one name')
  end subroutine check_generic

  subroutine complain_about_two(g, a, b, type)
    integer, intent(in) :: g, a, b, type
    integer :: t
    t = symbol(g)%token
    if (type == 0 .and. symbol(b)%scope == symbol(g)%scope .and. symbol(b)%token > 0) t = symbol(b)%token
    call open_buffer(detail, 100)
    call put_name(detail, spelling, symbol(a)%name)
    call add_detail(', ')
    call put_name(detail, spelling, symbol(b)%name)
    call complain(t, 'two procedures fit the same arguments')
  end subroutine complain_about_two

  function has_type_name(g) result(answer)           ! a type and its constructors
    integer, intent(in) :: g
    logical :: answer
    integer :: s
    s = procedure_named(symbol(g)%scope, symbol(g)%name)
    answer = .false.
    if (s > 0) answer = symbol(s)%kind == s_type
  end function has_type_name

  function is_specific(s) result(answer)
    integer, intent(in) :: s
    logical :: answer
    answer = .false.
    if (s > 0) answer = symbol(s)%kind /= s_generic .and. symbol(s)%kind /= s_unknown
  end function is_specific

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

  function is_for_procedure(s) result(answer)
    integer, intent(in) :: s
    logical :: answer
    answer = symbol(s)%is_procedure .or. is_procedure_kind(s)
  end function is_for_procedure

  function sort_of_procedure(s) result(kind)         ! function or subroutine
    integer, intent(in) :: s
    integer :: kind, p
    kind = s_unknown
    p = interface_of(s)
    if (p == 0) return
    if (symbol(p)%result > 0 .or. (symbol(p)%kind == s_function .and. symbol(p)%type > 0)) kind = s_function
    if (symbol(p)%kind == s_subroutine .and. symbol(p)%arguments >= 0) kind = s_subroutine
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
    integer :: a, b
    a = result_of(x)
    b = result_of(y)
    answer = .false.
    if (symbol(a)%type == 0 .or. symbol(b)%type == 0) return
    if (types(symbol(a)%type)%base > b_character .or. types(symbol(b)%type)%base > b_character) return
    answer = .not. same_types(symbol(a)%type, symbol(b)%type)
  end function has_other_result

  function is_different(x, y) result(answer)         ! dummy arguments of which no value fits both
    integer, intent(in) :: x, y
    logical :: answer
    integer :: a, b
    answer = .true.
    if (is_for_procedure(x) .and. is_for_procedure(y)) then
      a = sort_of_procedure(x)
      b = sort_of_procedure(y)
      answer = a /= b .or. a == s_unknown
      if (.not. answer .and. a == s_function) answer = has_other_result(x, y)
      return
    end if
    if (is_for_procedure(x) .or. is_for_procedure(y)) return
    a = symbol(x)%type
    b = symbol(y)%type
    if (a == 0 .or. b == 0) return
    if (types(a)%base == b_unknown .or. types(b)%base == b_unknown) return
    if (symbol(x)%rank /= symbol(y)%rank .and. symbol(x)%rank /= any_rank .and. symbol(y)%rank /= any_rank) return
    if (symbol(x)%is_allocatable .and. symbol(y)%is_pointer) return
    if (symbol(y)%is_allocatable .and. symbol(x)%is_pointer) return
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

end module constraints
