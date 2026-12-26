! Types, and everything that has a name: where it is known and what it is. All are records known by their number.
module symbols
  use, intrinsic :: iso_fortran_env, only: int64
  use fortran_tokens, only: spelling, tokens
  use messages, only: reject
  implicit none
  private
  public :: type_record, get_type, types, t_integer, t_int64, t_logical, t_character
  public :: b_integer, b_real, b_complex, b_logical, b_character, b_derived, l_assumed, l_unknown
  public :: symbol_record, symbol, symbols_used, open_symbols, open_scope, leave_scope, resume_scope, current_scope
  public :: enter, enter_alias, find, find_in, scope_record, scope, entry_record, entry
  public :: s_variable, s_constant, s_type, s_component, s_subroutine, s_function, s_module, s_intrinsic, s_program
  public :: access_usual, access_public, access_private, intent_none, intent_in, intent_out, intent_inout

  ! ------ Types
  integer, parameter :: b_integer = 1, b_real = 2, b_complex = 3, b_logical = 4, b_character = 5, b_derived = 6
  integer, parameter :: l_assumed = -1               ! character(len=*)
  integer, parameter :: l_unknown = -2               ! only known when the program runs
  type :: type_record
    integer :: base
    integer :: kind                                  ! the kind type parameter
    integer :: length                                ! of texts
    integer :: symbol                                ! of a derived type
  end type type_record
  integer, parameter :: type_limit = 4000
  type(type_record) :: types(type_limit)
  integer :: type_count
  integer, parameter :: t_integer = 1, t_int64 = 2, t_logical = 3
  integer, parameter :: t_character = 4              ! one character

  ! ------ Names
  integer, parameter :: s_variable = 1, s_constant = 2, s_type = 3, s_component = 4, s_subroutine = 5, s_function = 6, &
                        s_module = 7, s_intrinsic = 8, s_program = 9
  integer, parameter :: access_usual = 0, access_public = 1, access_private = 2     ! access_usual: as the module says
  integer, parameter :: intent_none = 0, intent_in = 1, intent_out = 2, intent_inout = 3
  type :: symbol_record
    integer :: name
    integer :: kind
    integer :: token                                 ! of its declaration, 0: part of the language
    integer :: type, rank                            ! for functions: of the result
    integer :: scope                                 ! where it was declared
    integer :: inner                                 ! scope of a module, procedure or derived type, 0: none
    integer :: argument                              ! number of a dummy argument, 0: none
    integer :: arguments                             ! of a procedure, -1: not known
    integer :: result                                ! variable of a function
    integer :: intent
    integer :: start                                 ! node of the initial value, 0: none
    integer(int64) :: value                          ! of a scalar constant that is no text, or the number of an intrinsic procedure
    integer(int64) :: lower, elements                ! of an array with constant bounds
    integer(int64) :: place                          ! for the use of the compiler
    logical :: is_allocatable, is_recursive, is_external, is_saved
  end type symbol_record
  type(symbol_record), allocatable :: symbol(:)
  integer :: symbols_used

  ! An entry makes a symbol known in a scope under a name. The entries of a name that can be seen stand behind each other, the
  ! innermost first. So a name is found at once, and nothing is searched when a scope is left.
  type :: entry_record
    integer :: name, symbol, scope
    integer :: next                                  ! in the same scope
    integer :: hidden                                ! by it
    integer :: access
  end type entry_record
  type(entry_record), allocatable :: entry(:)
  integer :: entries
  integer, allocatable :: seen(:)                    ! innermost entry of a name

  type :: scope_record
    integer :: first, last
    integer :: outer
    integer :: owner                                 ! symbol
  end type scope_record
  type(scope_record), allocatable :: scope(:)
  integer :: scopes, current_scope

contains

  subroutine open_symbols()                          ! after the tokens have been read, which limit all numbers here
    integer :: i, t
    allocate (symbol(tokens/2 + 1000), entry(tokens + 1000), scope(tokens/4 + 1000), seen(spelling%count + 1000))
    do i = 1, size(seen)
      seen(i) = 0
    end do
    symbols_used = 0
    entries = 0
    scopes = 0
    current_scope = 0
    type_count = 0
    call get_type(b_integer, 4, 0, 0, t)
    call get_type(b_integer, 8, 0, 0, t)
    call get_type(b_logical, 4, 0, 0, t)
    call get_type(b_character, 1, 1, 0, t)
  end subroutine open_symbols

  subroutine get_type(base, kind, length, derived, t)            ! a type is stored once
    integer, intent(in) :: base, kind, length, derived
    integer, intent(out) :: t
    integer :: i
    do i = 1, type_count
      if (types(i)%base == base .and. types(i)%kind == kind .and. types(i)%length == length .and. types(i)%symbol == derived) then
        t = i
        return
      end if
    end do
    if (type_count == type_limit) call reject(tokens, 'too many types')
    type_count = type_count + 1
    t = type_count
    types(t)%base = base
    types(t)%kind = kind
    types(t)%length = length
    types(t)%symbol = derived
  end subroutine get_type

  ! ------ Scopes

  subroutine open_scope(owner)
    integer, intent(in) :: owner
    scopes = scopes + 1
    scope(scopes)%first = 0
    scope(scopes)%last = 0
    scope(scopes)%outer = current_scope
    scope(scopes)%owner = owner
    current_scope = scopes
    if (owner > 0) symbol(owner)%inner = scopes
  end subroutine open_scope

  subroutine leave_scope()
    integer :: e
    e = scope(current_scope)%first
    do while (e /= 0)
      seen(entry(e)%name) = entry(e)%hidden
      e = entry(e)%next
    end do
    current_scope = scope(current_scope)%outer
  end subroutine leave_scope

  subroutine resume_scope(s)                         ! the scope around it is the current one
    integer, intent(in) :: s
    integer :: e
    current_scope = s
    e = scope(s)%first
    do while (e /= 0)
      entry(e)%hidden = seen(entry(e)%name)
      seen(entry(e)%name) = e
      e = entry(e)%next
    end do
  end subroutine resume_scope

  subroutine enter(name, kind, t, s)                 ! a new symbol in the current scope, declared at token t
    integer, intent(in) :: name, kind, t
    integer, intent(out) :: s
    symbols_used = symbols_used + 1
    s = symbols_used
    symbol(s)%name = name
    symbol(s)%kind = kind
    symbol(s)%token = t
    symbol(s)%type = 0
    symbol(s)%rank = 0
    symbol(s)%scope = current_scope
    symbol(s)%inner = 0
    symbol(s)%argument = 0
    symbol(s)%arguments = -1
    symbol(s)%result = 0
    symbol(s)%intent = intent_none
    symbol(s)%start = 0
    symbol(s)%value = 0
    symbol(s)%lower = 1
    symbol(s)%elements = 1
    symbol(s)%place = 0
    symbol(s)%is_allocatable = .false.
    symbol(s)%is_recursive = .false.
    symbol(s)%is_external = .false.
    symbol(s)%is_saved = .false.
    call enter_alias(name, s, t)
  end subroutine enter

  subroutine enter_alias(name, s, t)
    integer, intent(in) :: name, s, t
    if (find_in(current_scope, name) > 0) call reject(t, 'declared twice')
    entries = entries + 1
    entry(entries)%name = name
    entry(entries)%symbol = s
    entry(entries)%scope = current_scope
    entry(entries)%next = 0
    entry(entries)%hidden = seen(name)
    entry(entries)%access = access_usual
    seen(name) = entries
    if (scope(current_scope)%first == 0) then
      scope(current_scope)%first = entries
    else
      entry(scope(current_scope)%last)%next = entries
    end if
    scope(current_scope)%last = entries
  end subroutine enter_alias

  function find(name) result(s)                      ! 0: unknown
    integer, intent(in) :: name
    integer :: s
    s = 0
    if (seen(name) > 0) s = entry(seen(name))%symbol
  end function find

  function find_in(place, name) result(e)            ! the entry in one scope, 0: none
    integer, intent(in) :: place, name
    integer :: e
    e = 0
    if (place == current_scope) then
      if (seen(name) > 0) e = seen(name)
      if (e == 0) return
      if (entry(e)%scope /= place) e = 0
      return
    end if
    if (place > 0) e = scope(place)%first
    do while (e /= 0)
      if (entry(e)%name == name) return
      e = entry(e)%next
    end do
  end function find_in

end module symbols
