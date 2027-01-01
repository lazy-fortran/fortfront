! Types, and everything that has a name: where it is known and what it is. All are records known by their number.
module symbols
  use, intrinsic :: iso_fortran_env, only: int64
  use messages, only: needs_types
  use fortran_tokens, only: spelling, token, tokens, has_lost_names, is_lost, statement, statements, statement_of, symbol_code, &
                            k_name, k_symbol, k_end
  use messages, only: reject, is_extended, add_detail, detail, default_integer, default_real, default_double
  use buffers, only: put_decimal
  use names, only: put_name, enter_text
  implicit none
  private
  public :: replace_type, type_record, get_type, get_class, change_length, make_real, make_class, types, &
    t_integer, t_int64, t_logical, &
    t_character, t_real, t_double, t_complex
  public :: t_typeless, t_nothing, t_procedure
  public :: is_unsigned, base_of, is_class_type, tell_types
  public :: b_integer, b_real, b_complex, b_logical, b_character, b_derived, b_any, b_typeless, b_nothing, b_procedure, b_unknown, &
    t_unknown, s_unknown, sees_unknown, can_be_unknown, enter_unknown, enter_module
  public :: l_assumed, l_unknown, l_deferred
  public :: symbol_record, symbol, symbols_used, open_symbols, open_scope, open_block, leave_scope, resume_scope, current_scope
  public :: scopes
  public :: change_scope, hides_procedures
  public :: forget_names, forget_procedure, forget_entry, last_entry
  public :: enter, enter_at, enter_alias, find, entry_behind, find_in, find_module_in, find_outward, scope_record, scope, &
               unit_scope, global_scope, &
    entry_record, entry
  public :: s_variable, s_constant, s_type, s_component, s_subroutine, s_function, s_module, s_intrinsic, s_program, s_generic, &
            s_binding, s_group, s_parameter, s_template, s_deferred, s_operator, s_type_name
  public :: access_usual, access_public, access_private, intent_none, intent_in, intent_out, intent_inout
  public :: a_explicit, a_assumed, a_deferred, a_assumed_size, a_implied, any_rank
  public :: specific_record, specific, add_specific
  public :: is_ambiguous, specifics, place_of, place_of_result, is_procedure_kind, set_usual_types, usual_type, usual_length

  ! ------ Types
  integer, parameter :: b_integer = 1, b_real = 2, b_complex = 3, b_logical = 4, b_character = 5, b_derived = 6
  integer, parameter :: b_any = 7                    ! class(*) and type(*)
  integer, parameter :: b_typeless = 8               ! z'ff'
  integer, parameter :: b_nothing = 9                ! null()
  integer, parameter :: b_unknown = 11               ! from a module whose source is not there
  integer, parameter :: b_procedure = 10             ! the name of a procedure as an argument or target
  integer, parameter :: l_assumed = -1               ! character(len=*)
  integer, parameter :: l_unknown = -2               ! only known when the program runs
  integer, parameter :: l_deferred = -3              ! character(len=:)
  type :: type_record
    integer :: base
    integer :: kind                                  ! the kind type parameter. 0: depends on a parameter of a derived type
    integer :: length                                ! of texts
    integer :: symbol                                ! of a derived type
    logical :: is_class                              ! class(...), of this type or an extension of it
    integer :: next                                  ! with the same hash
  end type type_record
  integer, parameter :: type_limit = 20000
  type(type_record) :: types(type_limit)
  integer :: type_count
  integer, parameter :: hash_size = 4099
  integer :: type_hash(hash_size)
  integer :: t_double
  integer, parameter :: t_integer = 1, t_int64 = 2, t_logical = 3
  integer, parameter :: t_character = 4              ! one character
  integer, parameter :: t_real = 5, t_complex = 7, t_typeless = 8, t_nothing = 9, t_procedure = 10, &
                        t_unknown = 11

  ! ------ Names
  integer, parameter :: s_variable = 1, s_constant = 2, s_type = 3, s_component = 4, s_subroutine = 5, s_function = 6, &
                        s_module = 7, s_intrinsic = 8, s_program = 9
  integer, parameter :: s_generic = 10               ! has a list of specific procedures
  integer, parameter :: s_binding = 11               ! a procedure of a type
  integer, parameter :: s_group = 12                 ! of namelist
  integer, parameter :: s_unknown = 14               ! from a module whose source is not there
  integer, parameter :: s_parameter = 13             ! of a derived type
  integer, parameter :: s_template = 15              ! or requirement: start is its node
  integer, parameter :: s_deferred = 16              ! a procedure given to a template, whose name is looked for later
  integer, parameter :: s_operator = 17              ! an operator given to a template: start is its token, target the scope
  integer, parameter :: s_type_name = 18             ! another name of a type of the language
  integer, parameter :: access_usual = 0, access_public = 1, access_private = 2
  integer, parameter :: intent_none = 0, intent_in = 1, intent_out = 2, intent_inout = 3
  integer, parameter :: a_explicit = 0, a_assumed = 1, a_deferred = 2, a_assumed_size = 3, a_implied = 4
  integer, parameter :: any_rank = -1                ! a(..)
  type :: symbol_record
    integer :: name, kind
    integer :: token                                 ! where it was declared, 0: known to the compiler
    integer :: declared                              ! where a statement behind the header gives its type or attributes, 0: nowhere
    integer :: type, rank                            ! for functions: of the result
    integer :: scope                                 ! where it was declared
    integer :: inner                                 ! scope of a module, procedure or derived type, 0: none
    integer :: argument                              ! number of a dummy argument, 0: none
    integer :: arguments                             ! of a procedure, -1: not known
    integer :: result                                ! variable of a function. Of a generic name: the procedure with the same name
    integer :: intent
    integer :: start                                 ! node of the initial value, 0: none
    integer(int64) :: value                          ! of a scalar constant that is no text, or the number of an intrinsic procedure
    integer(int64) :: lower, elements                ! of an array with constant bounds
    integer(int64) :: place                          ! for the use of the compiler
    integer :: collected                             ! number of the last search that went through this generic name
    integer :: called                                ! token of the first call of an external procedure, 0: none
    logical :: is_allocatable, is_recursive, is_external, is_saved
    logical :: is_pointer, is_target, is_optional, is_value, is_elemental, is_pure, is_protected, is_contiguous
    logical :: is_volatile
    logical :: is_bound                              ! bind(c)
    integer :: alignment, allocator                  ! nodes: how the directive allocate places its memory, 0: anywhere
    logical :: is_located                            ! has the attribute target only because of loc()
    logical :: is_asynchronous                       ! a pending transfer can change it at any call
    logical :: is_sequence                           ! a type that is the same as another one with the same name and parts
    logical :: is_incomplete                         ! extends something unknown, or a generic name with unknown procedures
    logical :: is_abstract                           ! type or interface
    logical :: is_module_procedure                   ! module subroutine s in an interface: its text can follow in a submodule
    logical :: is_procedure                          ! a component or variable that points to a procedure
    logical :: is_star                               ! a dummy argument *
    logical :: is_deferred, has_no_pass              ! of a binding, the second one also of a component
    logical :: has_any_type, has_any_kind, has_any_rank        ! a dummy argument whose check a comment takes away
    logical :: is_undeclared                         ! a dummy argument without a type of its own, perhaps a procedure
    logical :: is_known                              ! value has the constant
    logical :: is_fixed                              ! a variable that cannot be changed: index of a loop, name for an expression
    integer :: shape                                 ! how the bounds of an array are given
    integer :: bounds                                ! node with a dimension per child, 0: none
    integer :: length                                ! node of the length of a text, if it is not constant. 0: none
    integer :: corank
    integer :: cobounds                              ! node explicit-coshape-spec, 0: none or deferred
    integer :: address                               ! symbol of the number with the address in the dialect gnu, 0: none
    logical :: is_address                            ! such a number
    logical :: is_counted                            ! the variable of a do construct, within it
    logical :: is_associated                         ! a name for an expression or a variable in associate or select type
    logical :: is_of_argument                        ! its type is a deferred argument of a template
    integer :: level                                 ! of loops in a procedure with the directive routine, 0: none
    logical :: is_threadprivate                      ! each thread has its own one
    integer :: common                                ! name of its common block, -1: without a name, 0: none
    integer :: common_token                          ! where the common statement names it
    logical :: is_shared                             ! an equivalence statement names it
    logical :: is_kept                               ! saved without a word about it, as in a main program or a module
    logical :: is_automatic                          ! not saved by a save statement without names
    integer :: pass                                  ! name of the argument that gets the object, 0: the first
    integer :: target                                ! name of the interface or of the procedure of a binding, 0: none
    integer :: parent                                ! symbol of the type that is extended, 0: none
    integer :: host                                  ! of an entry: the procedure it stands in, 0: none
    integer :: convention                            ! 0, or stdcall and fastcall of !gcc$ attributes
    logical :: is_only_called                        ! an external procedure without external, as only calls name it
    integer :: passed_as                             ! external without a type, as an argument: 0: not yet, s_function, s_subroutine
    logical :: is_doubled                            ! two modules have a procedure with this generic name
    integer :: generic                               ! symbol of a generic name that is also the name of this type, 0: none
    integer :: first_specific, last_specific         ! of a generic name
  end type symbol_record
  type(symbol_record), allocatable :: symbol(:)
  integer :: symbols_used
  logical, public :: is_block_data = .false.         ! the present unit is one

  ! The procedures of a generic name. They can stand behind it in the text and are looked for when the name is used
  type :: specific_record
    integer :: name
    integer :: scope                                 ! where the name is looked for
    integer :: symbol                                ! 0: not looked for yet
    integer :: token                                 ! where the program names it, 0: nowhere
    integer :: next
  end type specific_record
  type(specific_record), allocatable :: specific(:)
  integer :: specifics

  ! An entry makes a symbol known in a scope under a name. The entries of a name that can be seen stand behind each other, the
  ! innermost first. So a name is found at once, and nothing is searched when a scope is left.
  type :: entry_record
    integer :: name, symbol, scope
    integer :: next                                  ! in the same scope
    integer :: hidden                                ! by it
    integer :: access
    logical :: is_used                               ! from a module
    logical :: is_ambiguous                          ! different things with this name from two modules
  end type entry_record
  type(entry_record), allocatable :: entry(:)
  integer :: entries
  integer, allocatable :: seen(:)                    ! innermost entry of a name

  type :: scope_record
    integer :: first, last
    integer :: outer
    integer :: owner                                 ! symbol
    logical :: is_block                              ! within the statements of the owner
    integer :: region                                ! the construct of OpenMP whose scope it is, 0: none
    integer :: usual_type(26)                        ! of names that are not declared, by the first letter. 0: none
    integer :: usual_length(26)                      ! node of the length of such a text, if it is not constant, else 0
    logical :: has_unknown                           ! uses all names of a module whose source is not there
    logical :: needs_external                        ! procedures have to be declared
    logical :: saves_all                             ! save without names
    logical :: has_no_types                          ! implicit none, in this scope itself
    integer :: body                                  ! the innermost interface body, which sees outside only what it imports. 0: none
    integer :: entry                                 ! token of the last entry statement between the statements, 0: none
    logical :: is_instance                           ! of a template, whose arguments nobody has checked yet
    integer :: import                                ! token of its first import statement, 0: none
  end type scope_record
  type(scope_record), allocatable :: scope(:)
  integer :: scopes, current_scope
  integer :: global_scope                            ! of modules and external procedures
  logical :: hides_procedures = .false.              ! a module of the runtime library does not mean procedures of the program

contains

  subroutine open_symbols()                          ! after the tokens have been read
    integer :: i, t
    allocate (symbol(tokens/4 + 1000), entry(tokens/2 + 1000), scope(tokens/50 + 100), seen(2*spelling%count + 1000))
    allocate (specific(200))
    do i = 1, size(seen)
      seen(i) = 0
    end do
    do i = 1, hash_size
      type_hash(i) = 0
    end do
    symbols_used = 0
    specifics = 0
    entries = 0
    scopes = 0
    current_scope = 0
    type_count = 0
    call get_type(b_integer, default_integer, 0, 0, t)
    call get_type(b_integer, 12 - default_integer, 0, 0, t)
    call get_type(b_logical, default_integer, 0, 0, t)
    call get_type(b_character, 1, 1, 0, t)
    call get_type(b_real, default_real, 0, 0, t)
    i = default_double
    if (i == default_real) then                      ! another one keeps the numbers of the types behind it
      i = 4
      if (default_real == 4) i = 8
    end if
    call get_type(b_real, i, 0, 0, t)
    call get_type(b_complex, default_real, 0, 0, t)
    call get_type(b_typeless, 0, 0, 0, t)
    call get_type(b_nothing, 0, 0, 0, t)
    call get_type(b_procedure, 0, 0, 0, t)
    call get_type(b_unknown, 0, 0, 0, t)
    call get_type(b_real, default_double, 0, 0, t_double)
  end subroutine open_symbols

  subroutine get_type(base, kind, length, derived, t)            ! a type is stored once
    integer, intent(in) :: base, kind, length, derived
    integer, intent(out) :: t
    call find_record(base, kind, length, derived, .false., t)
  end subroutine get_type

  subroutine replace_type(old, new)                  ! by the same one of the host
    integer, intent(in) :: old, new
    integer :: t
    do t = 1, type_count
      if (types(t)%symbol == old) types(t)%symbol = new
    end do
  end subroutine replace_type

  subroutine get_class(base, derived, t)
    integer, intent(in) :: base, derived
    integer, intent(out) :: t
    call find_record(base, 0, 0, derived, .true., t)
  end subroutine get_class

  subroutine change_length(t, length)                ! from a text to one of another length
    integer, intent(inout) :: t
    integer, intent(in) :: length
    integer :: kind
    kind = types(t)%kind
    call find_record(b_character, kind, length, 0, .false., t)
  end subroutine change_length

  subroutine make_real(t)                            ! from a complex number to its parts
    integer, intent(inout) :: t
    integer :: kind
    kind = types(t)%kind
    call find_record(b_real, kind, 0, 0, .false., t)
  end subroutine make_real

  subroutine make_class(t)                           ! from type(a) to class(a)
    integer, intent(inout) :: t
    integer :: derived
    derived = types(t)%symbol
    call find_record(b_derived, 0, 0, derived, .true., t)
  end subroutine make_class

  subroutine find_record(base, kind, length, derived, is_class, t)
    integer, intent(in) :: base, kind, length, derived
    logical, intent(in) :: is_class
    integer, intent(out) :: t
    integer :: place
    place = mod(base + 11*kind + 211*mod(abs(length), hash_size) + 17*derived, hash_size) + 1
    t = type_hash(place)
    do while (t > 0)
      if (types(t)%base == base .and. types(t)%kind == kind .and. types(t)%length == length .and. types(t)%symbol == derived &
          .and. (types(t)%is_class .eqv. is_class)) return
      t = types(t)%next
    end do
    if (type_count == type_limit) call reject(tokens, 'too many types')
    type_count = type_count + 1
    t = type_count
    types(t)%base = base
    types(t)%kind = kind
    types(t)%length = length
    types(t)%symbol = derived
    types(t)%is_class = is_class
    types(t)%next = type_hash(place)
    type_hash(place) = t
  end subroutine find_record

  ! ------ Scopes

  subroutine open_scope(owner)
    integer, intent(in) :: owner
    call add_scope(owner)
    if (owner > 0) symbol(owner)%inner = scopes
  end subroutine open_scope

  subroutine open_block()                            ! names that are only known in some statements
    integer :: owner
    owner = scope(current_scope)%owner
    call add_scope(owner)
    scope(scopes)%is_block = .true.
  end subroutine open_block

  subroutine add_scope(owner)
    integer, intent(in) :: owner
    type(scope_record), allocatable :: larger(:)
    integer :: i
    if (scopes == size(scope)) then
      allocate (larger(2*scopes))
      do i = 1, scopes
        larger(i) = scope(i)
      end do
      call move_alloc(larger, scope)
    end if
    scopes = scopes + 1
    if (current_scope > 0) then
      scope(scopes) = scope(current_scope)           ! with the types of names that are not declared
    else
      call set_usual_types(scopes)
    end if
    scope(scopes)%first = 0
    scope(scopes)%last = 0
    scope(scopes)%outer = current_scope
    scope(scopes)%owner = owner
    scope(scopes)%is_block = .false.
    scope(scopes)%region = 0
    scope(scopes)%entry = 0
    if (current_scope == 0) scope(scopes)%body = 0
    if (current_scope == 0) scope(scopes)%is_instance = .false.
    if (current_scope == 0) scope(scopes)%import = 0
    scope(scopes)%saves_all = .false.                ! holds for the variables of one scope (8.6.14)
    scope(scopes)%has_no_types = .false.
    current_scope = scopes
  end subroutine add_scope

  subroutine set_usual_types(s)                      ! integer for i to n, real for the others
    integer, intent(in) :: s
    integer :: i
    do i = 1, 26
      scope(s)%usual_type(i) = t_real
      scope(s)%usual_length(i) = 0
      if (i >= 9 .and. i <= 14) scope(s)%usual_type(i) = t_integer
      if (needs_types) scope(s)%usual_type(i) = 0
    end do
    scope(s)%needs_external = .false.
    scope(s)%has_unknown = .false.
    scope(s)%saves_all = .false.
  end subroutine set_usual_types

  function usual_type(place, name) result(type)      ! of a name without a declaration, 0: none
    integer, intent(in) :: place, name
    integer :: type, letter
    type = 0
    letter = ichar(spelling%text%c(spelling%first(name))) - ichar('a') + 1
    if (letter >= 1 .and. letter <= 26) type = scope(place)%usual_type(letter)
  end function usual_type

  function usual_length(place, name) result(n)       ! of such a text
    integer, intent(in) :: place, name
    integer :: n, letter
    n = 0
    letter = ichar(spelling%text%c(spelling%first(name))) - ichar('a') + 1
    if (letter >= 1 .and. letter <= 26) n = scope(place)%usual_length(letter)
  end function usual_length

  function unit_scope(s) result(r)                   ! of the program, module or procedure around it
    integer, intent(in) :: s
    integer :: r
    r = s
    do while (scope(r)%is_block)
      r = scope(r)%outer
    end do
  end function unit_scope

  function can_be_unknown(name) result(answer)       ! the same for one name, if a declaration was left out
    integer, intent(in) :: name
    logical :: answer
    integer :: p
    answer = is_lost(name)
    p = current_scope
    do while (p > 0 .and. .not. answer)
      answer = scope(p)%has_unknown
      p = scope(p)%outer
    end do
  end function can_be_unknown

  function sees_unknown() result(answer)             ! a name that is not declared can come from an unknown module
    logical :: answer
    integer :: p
    answer = has_lost_names
    p = current_scope
    do while (p > 0 .and. .not. answer)
      answer = scope(p)%has_unknown
      p = scope(p)%outer
    end do
  end function sees_unknown

  subroutine enter_unknown(name, t, s)
    integer, intent(in) :: name, t
    integer, intent(out) :: s
    call enter(name, s_unknown, t, s)
    symbol(s)%type = t_unknown
  end subroutine enter_unknown

  ! A module that nothing declares. What is seen under this name stays seen
  subroutine enter_module(name, t, s)
    integer, intent(in) :: name, t
    integer, intent(out) :: s
    integer :: e, first, last
    first = 0
    if (name <= size(seen)) first = seen(name)       ! a name can be new since the table was made
    call enter_at(global_scope, name, s_module, t, s)
    e = seen(name)
    if (first == 0) return
    if (entry(first)%scope <= global_scope) return
    last = first
    do while (entry(last)%hidden > 0)
      if (entry(entry(last)%hidden)%scope <= global_scope) exit
      last = entry(last)%hidden
    end do
    entry(e)%hidden = entry(last)%hidden
    entry(last)%hidden = e
    seen(name) = first
  end subroutine enter_module

  subroutine leave_scope()
    integer :: e
    e = scope(current_scope)%first
    do while (e /= 0)
      if (entry(e)%name > 0) seen(entry(e)%name) = entry(e)%hidden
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
      if (entry(e)%name > 0) then
        entry(e)%hidden = seen(entry(e)%name)
        seen(entry(e)%name) = e
      end if
      e = entry(e)%next
    end do
  end subroutine resume_scope

  recursive subroutine change_scope(s)               ! to any other one that is open or was open
    integer, intent(in) :: s
    integer :: p
    p = s
    do while (p > 0 .and. p /= current_scope)
      p = scope(p)%outer
    end do
    if (p == 0 .and. current_scope > 0) then         ! it is not in the current one
      call leave_scope()
      call change_scope(s)
    else if (s /= current_scope) then
      call change_scope((scope(s)%outer))
      call resume_scope(s)
    end if
  end subroutine change_scope

  subroutine enter(name, kind, t, s)                 ! a new symbol in the current scope, declared at token t
    integer, intent(in) :: name, kind, t
    integer, intent(out) :: s
    call enter_at(current_scope, name, kind, t, s)
  end subroutine enter

  subroutine enter_at(place, name, kind, t, s)       ! name = 0: a symbol without a name
    integer, intent(in) :: place, name, kind, t
    integer, intent(out) :: s
    if (symbols_used == size(symbol)) call add_room()
    symbols_used = symbols_used + 1
    s = symbols_used
    symbol(s)%name = name
    symbol(s)%kind = kind
    symbol(s)%token = t
    symbol(s)%type = 0
    symbol(s)%rank = 0
    symbol(s)%is_incomplete = .false.
    symbol(s)%scope = place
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
    symbol(s)%is_pointer = .false.
    symbol(s)%is_target = .false.
    symbol(s)%is_volatile = .false.
    symbol(s)%is_bound = .false.
    symbol(s)%alignment = 0
    symbol(s)%allocator = 0
    symbol(s)%called = 0
    symbol(s)%collected = 0
    symbol(s)%is_located = .false.
    symbol(s)%is_asynchronous = .false.
    symbol(s)%is_optional = .false.
    symbol(s)%is_value = .false.
    symbol(s)%is_elemental = .false.
    symbol(s)%is_pure = .false.
    symbol(s)%is_protected = .false.
    symbol(s)%is_contiguous = .false.
    symbol(s)%is_abstract = .false.
    symbol(s)%is_sequence = .false.
    symbol(s)%is_module_procedure = .false.
    symbol(s)%is_procedure = .false.
    symbol(s)%is_star = .false.
    symbol(s)%is_deferred = .false.
    symbol(s)%address = 0
    symbol(s)%is_address = .false.
    symbol(s)%is_associated = .false.
    symbol(s)%is_automatic = .false.
    symbol(s)%is_threadprivate = .false.
    symbol(s)%level = 0
    symbol(s)%common = 0
    symbol(s)%common_token = 0
    symbol(s)%is_shared = .false.
    symbol(s)%host = 0
    symbol(s)%is_doubled = .false.
    symbol(s)%passed_as = 0
    symbol(s)%convention = 0
    symbol(s)%is_only_called = .false.
    symbol(s)%is_kept = .false.
    symbol(s)%is_of_argument = .false.
    symbol(s)%has_no_pass = .false.
    symbol(s)%is_undeclared = .false.
    symbol(s)%has_any_type = .false.
    symbol(s)%has_any_kind = .false.
    symbol(s)%has_any_rank = .false.
    symbol(s)%is_known = .false.
    symbol(s)%is_fixed = .false.
    symbol(s)%is_counted = .false.
    symbol(s)%shape = a_explicit
    symbol(s)%bounds = 0
    symbol(s)%length = 0
    symbol(s)%corank = 0
    symbol(s)%cobounds = 0
    symbol(s)%pass = 0
    symbol(s)%target = 0
    symbol(s)%parent = 0
    symbol(s)%generic = 0
    symbol(s)%first_specific = 0
    symbol(s)%declared = 0
    symbol(s)%last_specific = 0
    if (name > 0) call enter_name_at(place, name, s, t)
  end subroutine enter_at

  subroutine add_room()
    type(symbol_record), allocatable :: larger(:)
    integer :: i
    allocate (larger(2*symbols_used))
    do i = 1, symbols_used
      larger(i) = symbol(i)
    end do
    call move_alloc(larger, symbol)
  end subroutine add_room

  subroutine enter_alias(name, s, t)
    integer, intent(in) :: name, s, t
    call enter_name_at(current_scope, name, s, t)
  end subroutine enter_alias

  subroutine enter_name_at(place, name, s, t)        ! place: the current scope, or one around it if the name is not known yet
    integer, intent(in) :: place, name, s, t
    type(entry_record), allocatable :: larger(:)
    integer, allocatable :: more(:)
    integer :: i
    if (name > size(seen)) then
      allocate (more(2*name))
      do i = 1, size(more)
        more(i) = 0
        if (i <= size(seen)) more(i) = seen(i)
      end do
      call move_alloc(more, seen)
    end if
    if (find_in(place, name) > 0) then
      if (.not. can_share(place, name, s)) call reject(t, 'declared twice')
    end if
    if (entries == size(entry)) then
      allocate (larger(2*entries))
      do i = 1, entries
        larger(i) = entry(i)
      end do
      call move_alloc(larger, entry)
    end if
    entries = entries + 1
    entry(entries)%name = name
    entry(entries)%symbol = s
    entry(entries)%scope = place
    entry(entries)%next = 0
    entry(entries)%hidden = seen(name)
    entry(entries)%access = access_usual
    entry(entries)%is_used = .false.
    entry(entries)%is_ambiguous = .false.
    seen(name) = entries
    if (scope(place)%first == 0) then
      scope(place)%first = entries
    else
      entry(scope(place)%last)%next = entries
    end if
    scope(place)%last = entries
  end subroutine enter_name_at

  function find(name) result(s)                      ! 0: unknown
    integer, intent(in) :: name
    integer :: s, e
    s = 0
    if (name == 0 .or. name > size(seen)) return
    e = seen(name)
    do while (e > 0)
      e = beside_module(e)
      if (is_outside_body(e)) then
        e = entry(e)%hidden
        cycle
      end if
      s = entry(e)%symbol
      if (entry(e)%scope == global_scope .and. symbol(s)%is_external) then
        if (hides_procedures .or. gives_way(e)) then
          e = entry(e)%hidden
          s = 0
          cycle
        end if
      end if
      if (symbol(s)%kind == s_program .and. entry(e)%scope == global_scope) then       ! only known within itself
        if (.not. is_owner(s)) then
          e = entry(e)%hidden
          s = 0
          cycle
        end if
      end if
      if (is_extended .and. symbol(s)%kind == s_module .and. entry(e)%scope == global_scope) then
        e = entry(e)%hidden                          ! only use means a module, see can_share
        s = 0
        cycle
      end if
      if (.not. is_part_of_type(s)) exit             ! these are only found behind %
      e = entry(e)%hidden
      s = 0
    end do
    if (has_lost_names .and. s > 0) then             ! the declaration hid an intrinsic procedure
      if (symbol(s)%kind == s_intrinsic .and. entry(e)%scope == 1 .and. is_lost(name)) s = 0
    end if
  end function find

  !> The entry e belongs to the host of an interface body without an import statement for it (F2023 8.8)
  function is_outside_body(e) result(answer)
    integer, intent(in) :: e
    logical :: answer
    integer :: body
    answer = .false.
    body = scope(current_scope)%body
    if (body == 0) return
    if (entry(e)%scope >= body .or. entry(e)%scope <= global_scope) return
    answer = .not. is_imported(scope(body)%import, entry(e)%name)
  end function is_outside_body

  function is_imported(first, name) result(answer)   ! first: token of the first import statement
    integer, intent(in) :: first, name
    logical :: answer
    integer :: k, t, last, w_all, w_none, w_only
    answer = .false.
    if (first == 0) return
    call enter_text(spelling, 'all', w_all)
    call enter_text(spelling, 'none', w_none)
    call enter_text(spelling, 'only', w_only)
    k = statement_of(first)
    do while (k < statements .and. .not. answer)
      t = statement(k)%first
      last = statement(k + 1)%first - 1
      if (token(t)%kind /= k_name .or. token(t)%value /= token(first)%value) return
      if (token(t + 1)%kind == k_end) answer = .true.
      if (token(t + 1)%value == symbol_code(',', ' ') .and. token(t + 1)%kind == k_symbol) then
        t = t + 2
        if (token(t)%value == w_all) answer = .true.
        if (token(t)%value == w_none) return
      end if
      do t = t + 1, last
        if (token(t)%kind == k_name .and. token(t)%value == name) answer = .true.
      end do
      k = k + 1
    end do
  end function is_imported

  !> An external procedure of the file with the name of an intrinsic one, which only EXTERNAL or an interface puts in its place
  !> (F2023 19.5.1.4). Inside the procedure its name means itself
  function gives_way(e) result(answer)
    integer, intent(in) :: e
    logical :: answer
    integer :: h
    h = entry(e)%hidden
    answer = .false.
    if (h == 0) return
    answer = symbol(entry(h)%symbol)%kind == s_intrinsic
    if (answer) answer = .not. is_owner(entry(e)%symbol)
  end function gives_way

  function is_owner(s) result(answer)                ! of the current scope or one around it
    integer, intent(in) :: s
    logical :: answer
    integer :: place
    answer = .false.
    place = current_scope
    do while (place > global_scope)
      if (scope(place)%owner == s) answer = .true.
      place = scope(place)%outer
    end do
  end function is_owner

  function entry_behind(name, e) result(next)        ! the next meaning of the name around that of entry e. e = 0: the first one
    integer, intent(in) :: name, e
    integer :: next
    next = 0
    if (e > 0) then
      next = entry(e)%hidden
    else if (name <= size(seen)) then
      next = seen(name)
    end if
    do while (next > 0)
      if (.not. is_part_of_type(entry(next)%symbol)) return
      next = entry(next)%hidden
    end do
  end function entry_behind

  function is_part_of_type(s) result(answer)
    integer, intent(in) :: s
    logical :: answer
    integer :: owner
    answer = symbol(s)%kind == s_component .and. .not. symbol(s)%is_fixed .or. symbol(s)%kind == s_binding     ! len parameters
    if (symbol(s)%kind /= s_generic) return
    owner = scope(symbol(s)%scope)%owner
    if (owner > 0) answer = symbol(owner)%kind == s_type
  end function is_part_of_type

  ! Takes the names of external procedures and programs that entered the current scope behind an entry out of it
  subroutine forget_names(behind)
    integer, intent(in) :: behind
    integer :: e
    do e = behind + 1, entries
      if (entry(e)%scope == current_scope .and. entry(e)%name > 0 .and. symbol(entry(e)%symbol)%kind /= s_module) then
        seen(entry(e)%name) = entry(e)%hidden
        entry(e)%name = 0
      end if
    end do
  end subroutine forget_names

  ! The same for an external procedure that entered it up to an entry
  subroutine forget_procedure(name, last)
    integer, intent(in) :: name, last
    integer :: e
    e = find_in(current_scope, name)
    if (e == 0 .or. e > last) return
    if (.not. symbol(entry(e)%symbol)%is_external) return
    call forget_entry(e)
  end subroutine forget_procedure

  subroutine forget_entry(e)                         ! of the current scope
    integer, intent(in) :: e
    seen(entry(e)%name) = entry(e)%hidden
    entry(e)%name = 0
  end subroutine forget_entry

  function last_entry() result(e)
    integer :: e
    e = entries
  end function last_entry

  function find_in(place, name) result(e)            ! the entry in one scope, 0: none
    integer, intent(in) :: place, name
    integer :: e
    e = 0
    if (place == current_scope) then
      if (name == 0 .or. name > size(seen)) return
      if (seen(name) > 0) e = seen(name)
      if (e == 0) return
      if (entry(e)%scope /= place) e = 0
      if (e > 0) e = beside_module(e)
      return
    end if
    if (place > 0) e = scope(place)%first
    do while (e /= 0)
      if (entry(e)%name == name) then
        if (symbol(entry(e)%symbol)%kind == s_module) e = beside_module(last_with_name(e))
        return
      end if
      e = entry(e)%next
    end do
  end function find_in

  ! gfortran accepts an external procedure with the name of a module, because it translates them one by one. The standard does
  ! not: both are global (19.2). Only use and submodule mean the module then
  function can_share(place, name, s) result(answer)
    integer, intent(in) :: place, name, s
    logical :: answer
    integer :: e
    logical :: is_module
    answer = .false.
    if (.not. is_extended .or. place /= global_scope) return
    is_module = symbol(s)%kind == s_module
    e = scope(place)%first
    do while (e /= 0)
      if (entry(e)%name == name) then
        if ((symbol(entry(e)%symbol)%kind == s_module) .eqv. is_module) return
      end if
      e = entry(e)%next
    end do
    answer = .true.
  end function can_share

  function beside_module(e) result(other)            ! the entry of the same name in the same scope if e is a module, otherwise e
    integer, intent(in) :: e
    integer :: other, h
    other = e
    if (symbol(entry(e)%symbol)%kind /= s_module) return
    h = entry(e)%hidden
    if (h == 0) return
    if (entry(h)%scope == entry(e)%scope) other = h
  end function beside_module

  function last_with_name(e) result(last)            ! in the scope of the entry e
    integer, intent(in) :: e
    integer :: last, k
    last = e
    k = entry(e)%next
    do while (k /= 0)
      if (entry(k)%name == entry(e)%name) last = k
      k = entry(k)%next
    end do
  end function last_with_name

  function find_module_in(place, name) result(e)     ! the entry of the module if there is one, otherwise as find_in
    integer, intent(in) :: place, name
    integer :: e
    e = scope(place)%first
    do while (e /= 0)
      if (entry(e)%name == name) then
        if (symbol(entry(e)%symbol)%kind == s_module) return
      end if
      e = entry(e)%next
    end do
    e = find_in(place, name)
  end function find_module_in

  function find_outward(place, name) result(s)       ! the symbol that a scope or one around it has under a name, 0: none
    integer, intent(in) :: place, name
    integer :: s, p, e
    s = 0
    p = place
    do while (p > 0)
      e = find_in(p, name)
      if (e > 0) then
        s = entry(e)%symbol
        return
      end if
      p = scope(p)%outer
    end do
  end function find_outward

  function is_ambiguous(name) result(answer)         ! two modules have different things with it
    integer, intent(in) :: name
    logical :: answer
    answer = .false.
    if (name == 0 .or. name > size(seen)) return
    if (seen(name) > 0) answer = entry(seen(name))%is_ambiguous
  end function is_ambiguous

  ! ------ Generic names

  subroutine add_specific(generic, name, place, s)   ! s = 0: look for the name in the scope when it is needed
    integer, intent(in) :: generic, name, place, s
    type(specific_record), allocatable :: larger(:)
    integer :: i
    if (specifics == size(specific)) then
      allocate (larger(2*specifics))
      do i = 1, specifics
        larger(i) = specific(i)
      end do
      call move_alloc(larger, specific)
    end if
    specifics = specifics + 1
    specific(specifics)%name = name
    specific(specifics)%scope = place
    specific(specifics)%symbol = s
    specific(specifics)%token = 0
    specific(specifics)%next = 0
    if (symbol(generic)%first_specific == 0) then
      symbol(generic)%first_specific = specifics
    else
      specific(symbol(generic)%last_specific)%next = specifics
    end if
    symbol(generic)%last_specific = specifics
  end subroutine add_specific

  function place_of(s) result(t)                     ! of its attributes
    integer, intent(in) :: s
    integer :: t
    t = symbol(s)%declared
    if (t == 0) t = symbol(s)%token
  end function place_of

  function place_of_result(f, r) result(t)           ! RESULT(r) stands behind the attributes, so it is the one that is too much
    integer, intent(in) :: f, r
    integer :: t
    t = symbol(r)%token
    if (symbol(f)%name == symbol(r)%name) t = place_of(r)
  end function place_of_result

  function is_procedure_kind(s) result(answer)
    integer, intent(in) :: s
    logical :: answer
    answer = symbol(s)%kind == s_function .or. symbol(s)%kind == s_subroutine
  end function is_procedure_kind

  subroutine tell_types(given, between, wanted)      ! in the next message: real(8) instead of integer(4)
    integer, intent(in) :: given, wanted
    character(len=*), intent(in) :: between
    call tell_type(given)
    call add_detail(between)
    call tell_type(wanted)
  end subroutine tell_types

  subroutine tell_type(type)
    integer, intent(in) :: type
    select case (types(type)%base)
    case (b_integer)
      if (is_unsigned(type)) then
        call add_detail('unsigned')
      else
        call add_detail('integer')
      end if
    case (b_real)
      call add_detail('real')
    case (b_complex)
      call add_detail('complex')
    case (b_logical)
      call add_detail('logical')
    case (b_character)
      call add_detail('character')
      if (types(type)%kind == 1) return
    case (b_derived)
      if (types(type)%is_class) then
        call add_detail('class(')
      else
        call add_detail('type(')
      end if
      call put_name(detail, spelling, symbol(types(type)%symbol)%name)
      call add_detail(')')
      return
    case (b_any)
      call add_detail('class(*)')
      return
    case (b_typeless)
      call add_detail('a constant without type')
      return
    case (b_nothing)
      call add_detail('null()')
      return
    case (b_procedure)
      call add_detail('a procedure')
      return
    case default
      call add_detail('an unknown type')
      return
    end select
    if (types(type)%kind == 0) return
    call add_detail('(')
    call put_decimal(detail, int(types(type)%kind, int64))
    call add_detail(')')
  end subroutine tell_type

  function is_unsigned(t) result(answer)             ! an integer without sign has the length 1
    integer, intent(in) :: t
    logical :: answer
    answer = types(t)%base == b_integer .and. types(t)%length == 1
  end function is_unsigned

  function base_of(t) result(base)                   ! 0 without a type: a procedure that nobody has declared with one
    integer, intent(in) :: t
    integer :: base
    base = 0
    if (t > 0) base = types(t)%base
  end function base_of

  function is_class_type(t) result(answer)
    integer, intent(in) :: t
    logical :: answer
    answer = .false.
    if (t > 0) answer = types(t)%is_class
  end function is_class_type

end module symbols
