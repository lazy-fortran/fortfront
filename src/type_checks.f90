!> Final procedures (F2023 7.5.6.1), private types that others see, and names of types that the scope gives to something else, too
module type_checks
  use fortran_tokens, only: token
  use messages, only: complain, year_at
  use symbols, only: symbol, types, entry, scope, specific, current_scope, is_procedure_kind, b_derived, any_rank, access_private, &
                     s_variable, s_constant, s_type, s_component, s_generic, s_module, intent_out, find_in, global_scope
  use references, only: dummy_at, procedure_named, is_for_procedure
  implicit none
  private
  public :: check_finals, check_exposed_types, note_host_type, note_module, check_host_types, open_type_checks

  type :: use_record                                 ! a type of the host in this scope
    integer :: scope
    integer :: name
    integer :: token
    logical :: is_module                             ! or of a module that a use statement names
  end type use_record
  type(use_record), allocatable :: foreign(:)
  integer :: uses

contains

  subroutine open_type_checks()
    allocate (foreign(100))
    uses = 0
  end subroutine open_type_checks

  ! ------ Final procedures

  subroutine check_finals(type)
    integer, intent(in) :: type
    integer :: i, k, s, t, x, other
    i = symbol(type)%first_specific
    if (i == 0) return
    k = scope(symbol(type)%scope)%owner
    if (k > 0) then
      if (symbol(k)%kind /= s_module) call complain(symbol(type)%token, 'a type with final procedures needs a module')
    end if
    do while (i > 0)
      t = specific(i)%token
      s = procedure_named(specific(i)%scope, specific(i)%name)
      if (s == 0) call complain(t, 'no subroutine with this name')
      if (symbol(s)%kind == s_generic) call complain(t, 'no subroutine with this name')
      if (.not. is_procedure_kind(s)) return
      if (symbol(s)%result > 0) call complain(t, 'has to be a subroutine')
      if (symbol(s)%arguments < 0) return
      if (symbol(s)%arguments /= 1) call complain(t, 'a final procedure has one argument')
      x = dummy_at(s, 1)
      call check_object(x, type, s)
      k = symbol(type)%first_specific
      do while (k /= i)
        if (specific(k)%name == specific(i)%name) call complain(t, 'the type has this final procedure already')
        other = procedure_named(specific(k)%scope, specific(k)%name)
        other = dummy_at(other, 1)
        if (symbol(x)%type == symbol(other)%type) then
          if (symbol(other)%rank == symbol(x)%rank .or. symbol(other)%rank == any_rank .or. symbol(x)%rank == any_rank) &
            call complain(t, 'the type has a final procedure for this rank already')
        end if
        k = specific(k)%next
      end do
      i = specific(i)%next
    end do
  end subroutine check_finals

  subroutine check_object(x, type, s)                ! the argument x of the final procedure s
    integer, intent(in) :: x, type, s
    integer :: t, own
    t = symbol(x)%token
    if (symbol(x)%is_star .or. symbol(x)%type == 0 .or. is_for_procedure(x)) then
      if (symbol(x)%is_star) t = symbol(s)%token
      call complain(t, 'the argument of a final procedure has the type that it ends')
      return
    end if
    own = types(symbol(x)%type)%symbol
    if (types(symbol(x)%type)%base /= b_derived) own = 0
    if (symbol(type)%is_optional .and. own > 0) own = symbol(own)%result         ! the pattern of a type with parameters
    if ((own /= type .and. types(symbol(x)%type)%symbol /= type) .or. types(symbol(x)%type)%is_class) &
      call complain(t, 'the argument of a final procedure has the type that it ends')
    if (symbol(x)%is_pointer .or. symbol(x)%is_allocatable .or. symbol(x)%is_optional .or. symbol(x)%is_value .or. &
        symbol(x)%corank > 0) call complain(t, 'the argument of a final procedure is a plain variable')
    if (symbol(x)%intent == intent_out) call complain(t, 'the argument of a final procedure keeps its value until then')
  end subroutine check_object

  ! ------ Private types. Until Fortran 95 nothing public could have one

  subroutine check_exposed_types()                   ! of the module in the current scope
    integer :: e, s, i, x
    e = scope(current_scope)%owner                   ! in the runtime library other rules hold
    if (year_at(symbol(e)%token) >= 2003) return
    e = scope(current_scope)%first
    do while (e > 0)
      s = entry(e)%symbol
      if (symbol(s)%scope == current_scope .and. entry(e)%access /= access_private) then
        select case (symbol(s)%kind)
        case (s_variable, s_constant)
          if (has_private_type(s)) call complain(symbol(s)%token, 'a public variable with a private type')
        case (s_type)
          call check_components(s)
        case (s_generic)
          i = symbol(s)%first_specific
          do while (i > 0)
            x = procedure_named(specific(i)%scope, specific(i)%name)
            if (x > 0) call check_procedure(x)
            i = specific(i)%next
          end do
        case default
          if (is_procedure_kind(s)) call check_procedure(s)
        end select
      end if
      e = entry(e)%next
    end do
  end subroutine check_exposed_types

  subroutine check_procedure(s)
    integer, intent(in) :: s
    integer :: i
    if (.not. is_procedure_kind(s) .or. symbol(s)%scope /= current_scope) return
    if (symbol(s)%result > 0) then
      if (has_private_type(symbol(s)%result)) call complain(symbol(s)%token, 'a public function with a private type')
    end if
    do i = 1, symbol(s)%arguments
      if (has_private_type(dummy_at(s, i))) call complain(symbol(s)%token, 'an argument of a public procedure has a private type')
    end do
  end subroutine check_procedure

  subroutine check_components(type)
    integer, intent(in) :: type
    integer :: e
    if (symbol(type)%inner == 0) return
    e = scope(symbol(type)%inner)%first
    do while (e > 0)
      if (symbol(entry(e)%symbol)%kind == s_component .and. entry(e)%access /= access_private) then
        if (has_private_type(entry(e)%symbol)) call complain(symbol(type)%token, 'a component of a public type has a private one')
      end if
      e = entry(e)%next
    end do
  end subroutine check_components

  function has_private_type(s) result(answer)        ! of the current module
    integer, intent(in) :: s
    logical :: answer
    integer :: type, e
    answer = .false.
    if (symbol(s)%type == 0) return
    if (types(symbol(s)%type)%base /= b_derived) return
    type = types(symbol(s)%type)%symbol
    if (symbol(type)%scope /= current_scope) return
    e = find_in(current_scope, symbol(type)%name)
    if (e > 0) answer = entry(e)%access == access_private
  end function has_private_type

  ! ------ Names of types. In a scope that uses a type of its host the name cannot be declared, too (F2023 19.5.1.4)

  subroutine note_host_type(s, t)
    integer, intent(in) :: s, t
    integer :: e
    if (symbol(s)%scope == current_scope .or. current_scope == global_scope) return
    e = scope(current_scope)%owner
    if (e > 0) then
      if (symbol(e)%kind == s_type) return           ! a component can have the name of its type
    end if
    e = find_in(current_scope, symbol(s)%name)
    if (e == 0) call add_use(t, .false.)
  end subroutine note_host_type

  subroutine note_module(t)                          ! whose name stands at t in a use statement
    integer, intent(in) :: t
    call add_use(t, .true.)
  end subroutine note_module

  subroutine add_use(t, is_module)
    integer, intent(in) :: t
    logical, intent(in) :: is_module
    type(use_record), allocatable :: more(:)
    integer :: i
    if (uses == size(foreign)) then
      allocate (more(2*uses))
      do i = 1, uses
        more(i) = foreign(i)
      end do
      call move_alloc(more, foreign)
    end if
    uses = uses + 1
    foreign(uses)%scope = current_scope
    foreign(uses)%name = token(t)%value
    foreign(uses)%token = t
    foreign(uses)%is_module = is_module
  end subroutine add_use

  subroutine check_host_types(name)                  ! name: of a construct, 0: all names that the current scope declares
    integer, intent(in) :: name
    integer :: e
    logical :: is_other
    integer :: i
    do i = uses, 1, -1
      if (foreign(i)%scope /= current_scope) cycle
      if (foreign(i)%is_module .and. name > 0) cycle
      is_other = foreign(i)%name == name
      e = 0
      if (name == 0) e = find_in(current_scope, foreign(i)%name)
      if (e > 0) is_other = .not. entry(e)%is_used .and. symbol(entry(e)%symbol)%kind /= s_generic
      if (is_other .and. foreign(i)%is_module) is_other = symbol(entry(e)%symbol)%argument == 0
      if (is_other .and. foreign(i)%is_module) &
        call complain(symbol(entry(e)%symbol)%token, 'a use statement has a module of this name')
      if (is_other) call complain(foreign(i)%token, 'the type cannot come from outside, because the name means something else here')
    end do
  end subroutine check_host_types

end module type_checks
