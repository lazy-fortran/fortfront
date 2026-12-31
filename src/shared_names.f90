! Names that several units or procedures share: use, public and private, and generic names, which stand for several procedures.
module shared_names
  use fortran_tokens, only: spelling, token, symbol_code, k_name, k_dotted, k_symbol
  use names, only: enter_text
  use messages, only: accepts_all, object_to, reject, complain, hides_names, newest_standard
  use tree, only: node, child_of_kind
  use rule_numbers, only: r_directive_declaration_stmt, r_module_nature, r_module_options, r_rename, r_use_stmt, r_access_stmt
  use symbols, only: usual_type, global_scope, symbol, entry, scope, enter, enter_at, enter_alias, find, find_in, add_specific, &
      specific, &
                     find_module_in, &
                     is_procedure_kind, current_scope, s_variable, s_type, s_generic, s_module, s_template, access_usual, &
                         access_public, &
                     access_private, s_intrinsic, open_scope, s_unknown, forget_entry, last_entry, &
                     sees_unknown, t_unknown, enter_module, hides_procedures
  use references, only: procedure_named, operator_name, n_assignment, intrinsic_named, are_in_same_file
  use buffers, only: put_text
  use fortran_tokens, only: source_text, read_more_tokens, tokens, k_text, k_end
  use syntax, only: read_rule
  use tree, only: new_node
  use type_checks, only: note_module
  implicit none
  private
  public :: are_same_text, label_behind
  public :: need_module, has_body, open_shared_names, use_module, use_instance, set_access, set_entry_access, generic_name, &
      enter_procedure, &
               enter_generic, word_of, &
            enter_unknown_module, is_unknown_module, has_other_label, is_library_module, &
            is_library_part, is_runtime_module, is_omp_include, read_text_statement

  integer :: w_private, w_only, w_operator, w_assignment, w_read, w_formatted, w_intrinsic
  integer :: n_read_formatted, n_read_unformatted, n_write_formatted, n_write_unformatted
  integer :: n_hidden                                ! of a pointer whose name now stands for several procedures
  integer :: n_omp_lib, n_omp_lib_kinds, n_library_omp_lib, n_library_threads, n_openacc, n_library_openacc

contains

  subroutine open_shared_names()                     ! before the tokens are read
    call enter_text(spelling, 'private', w_private)
    call enter_text(spelling, 'only', w_only)
    call enter_text(spelling, 'operator', w_operator)
    call enter_text(spelling, 'assignment', w_assignment)
    call enter_text(spelling, 'read', w_read)
    call enter_text(spelling, 'formatted', w_formatted)
    call enter_text(spelling, 'intrinsic', w_intrinsic)
    call enter_text(spelling, 'read(formatted)', n_read_formatted)
    call enter_text(spelling, 'read(unformatted)', n_read_unformatted)
    call enter_text(spelling, 'write(formatted)', n_write_formatted)
    call enter_text(spelling, 'write(unformatted)', n_write_unformatted)
    call enter_text(spelling, 'a pointer', n_hidden)
    call enter_text(spelling, 'omp_lib', n_omp_lib)
    call enter_text(spelling, 'omp_lib_kinds', n_omp_lib_kinds)
    call enter_text(spelling, 'ffc_rt_omp_lib', n_library_omp_lib)
    call enter_text(spelling, 'ffc_rt_threads', n_library_threads)
    call enter_text(spelling, 'openacc', n_openacc)
    call enter_text(spelling, 'ffc_rt_openacc', n_library_openacc)
  end subroutine open_shared_names

  function word_of(n) result(name)                   ! its first token
    integer, intent(in) :: n
    integer :: name
    name = token(node(n)%token)%value
  end function word_of

  subroutine generic_name(n, name)                   ! of a node for g, operator(+), assignment(=) or read(formatted), or of a name
    integer, intent(in) :: n
    integer, intent(out) :: name
    integer :: t
    t = node(n)%token
    name = token(t)%value
    if (token(t + 1)%kind /= k_symbol .or. token(t + 1)%value /= symbol_code('(', ' ')) then
      if (token(t)%kind == k_dotted) call operator_name(t, name)
      if (token(t)%kind == k_symbol .and. token(t)%value == symbol_code('=', ' ')) name = n_assignment
      if (token(t)%kind == k_symbol .and. token(t)%value /= symbol_code('=', ' ')) call operator_name(t, name)
      return
    end if
    if (name == w_operator) then
      call operator_name(t + 2, name)
    else if (name == w_assignment) then
      name = n_assignment
    else if (name == w_read) then
      name = n_read_unformatted
      if (token(t + 2)%value == w_formatted) name = n_read_formatted
    else
      name = n_write_unformatted
      if (token(t + 2)%value == w_formatted) name = n_write_formatted
    end if
  end subroutine generic_name

  ! ------ Modules

  subroutine use_module(n, first_use)                ! first_use: the first part of the specification, for all renames of the module
    integer, intent(in) :: n, first_use
    integer :: child, nature, module, first, name
    logical :: is_intrinsic, is_own
    call find_module_name(n, child, nature)
    is_intrinsic = .false.
    is_own = .false.
    if (nature > 0) then
      is_intrinsic = word_of(nature) == w_intrinsic
      is_own = .not. is_intrinsic
    end if
    call find_module(word_of(child), is_intrinsic, is_own, module)
    if (module == 0) then
      call enter_unknown_module(word_of(child), node(child)%token, module)
    end if
    name = word_of(child)
    if (scope(current_scope)%owner > 0) then
      if (is_procedure_kind(scope(current_scope)%owner) .and. symbol(scope(current_scope)%owner)%name == name) &
        call object_to(node(child)%token, 'the procedure that uses it has this name')
    end if
    call check_other_nature(n, first_use, module)
    call note_module(node(child)%token)
    call check_labels(module, node(child)%token)
    module = symbol(module)%inner
    first = node(child)%next
    if (token(node(child)%behind)%value == symbol_code(',', ' ') .and. token(node(child)%behind + 1)%value == w_only .and. &
        token(node(child)%behind + 2)%value == symbol_code(':', ' ')) then
      call use_names(module, first, hides_procedures)
    else
      call use_everything(module, name, first_use, node(n)%token)
      call use_names(module, first, hides_procedures)
    end if
  end subroutine use_module

  !> use, intrinsic :: m and use, non_intrinsic :: m are not possible together (F2023 C1406)
  subroutine check_other_nature(n, first_use, module)
    integer, intent(in) :: n, first_use, module
    integer :: other, child, nature, s, own
    call find_module_name(n, own, nature)
    other = first_use
    do while (other > 0 .and. other /= n)
      if (node(other)%kind /= r_use_stmt) return
      call find_module_name(other, child, nature)
      if (nature > 0 .and. word_of(child) == word_of(own)) then
        call find_module(word_of(child), word_of(nature) == w_intrinsic, word_of(nature) /= w_intrinsic, s)
        if (s > 0 .and. s /= module) call complain(node(own)%token, 'another module of this name is in use')
      end if
      other = node(other)%next
    end do
  end subroutine check_other_nature

  subroutine find_module_name(n, name, nature)       ! of a use statement. nature: intrinsic or non_intrinsic, 0: none
    integer, intent(in) :: n
    integer, intent(out) :: name, nature
    name = node(n)%child
    nature = 0
    if (node(name)%kind == r_module_nature) nature = name
    if (node(name)%kind == r_module_options) nature = child_of_kind(name, r_module_nature)       ! Fortran 2028
    if (node(name)%kind /= 0) name = node(name)%next
  end subroutine find_module_name

  subroutine enter_unknown_module(name, t, s)        ! its source is not there. Nothing is said about what comes from it
    integer, intent(in) :: name, t
    integer, intent(out) :: s
    integer :: place
    place = current_scope
    call enter_module(name, t, s)
    call open_scope(s)
    scope(current_scope)%outer = global_scope
    scope(current_scope)%has_unknown = .true.
    current_scope = place
  end subroutine enter_unknown_module

  function is_unknown_module(s) result(answer)       ! has only a use statement been seen?
    integer, intent(in) :: s
    logical :: answer
    answer = .false.
    if (symbol(s)%inner > 0) answer = scope(symbol(s)%inner)%has_unknown .and. scope(symbol(s)%inner)%first == 0
  end function is_unknown_module

  subroutine find_module(name, is_intrinsic, is_own, s)          ! 0: unknown
    integer, intent(in) :: name
    logical, intent(in) :: is_intrinsic, is_own      ! intrinsic or non_intrinsic stands in front of it
    integer, intent(out) :: s
    integer :: e
    e = 0
    if (.not. is_intrinsic) e = find_module_in(global_scope, name)
    if (e == 0 .and. .not. is_own) e = find_in(1, name)
    if (e == 0) then                                 ! a runtime library behind the program can have these
      if (name == n_omp_lib .or. name == n_omp_lib_kinds) e = find_in(global_scope, n_library_omp_lib)
      if (name == n_openacc) e = find_in(global_scope, n_library_openacc)
    end if
    s = 0
    if (e > 0) s = entry(e)%symbol
    if (s > 0) then
      if (symbol(s)%kind /= s_module) s = 0
    end if
  end subroutine find_module

  subroutine read_text_statement(text, rule, statement)          ! a statement that is not in the source
    character(len=*), intent(in) :: text
    integer, intent(in) :: rule
    integer, intent(out) :: statement
    integer :: first, behind, start
    start = source_text%length + 1
    call put_text(source_text, text)
    call put_text(source_text, achar(10))
    call put_text(source_text, achar(10))
    source_text%length = source_text%length - 1
    first = tokens + 1
    call read_more_tokens(source_text, start, source_text%length)
    call new_node(0, first, statement)
    call read_rule(rule, first, behind)
    statement = statement + 1
  end subroutine read_text_statement

  function is_omp_include(n) result(answer)          ! include 'omp_lib.h', which is the module here
    integer, intent(in) :: n
    logical :: answer
    character(len=9), parameter :: name = 'omp_lib.h'
    integer :: t, i, place
    answer = .false.
    t = node(n)%token + 1
    if (token(t)%kind /= k_text .or. token(t)%length /= 11) return
    place = token(t)%place
    do i = 1, 9
      if (source_text%c(place + i) /= name(i:i)) return
    end do
    answer = .true.
  end function is_omp_include

  function is_library_module(name) result(answer)    ! a program can use it without having it
    integer, intent(in) :: name
    logical :: answer
    answer = name == n_omp_lib .or. name == n_omp_lib_kinds .or. name == n_openacc
  end function is_library_module

  function is_runtime_module(name) result(answer)    ! ffc_rt_...: it never means a procedure of the program
    integer, intent(in) :: name
    logical :: answer
    character(len=7), parameter :: start = 'ffc_rt_'
    integer :: i, first
    answer = .false.
    first = spelling%first(name)
    if (spelling%first(name + 1) - first <= 7) return
    do i = 1, 7
      if (spelling%text%c(first + i - 1) /= start(i:i)) return
    end do
    answer = .true.
  end function is_runtime_module

  function is_library_part(name) result(answer)      ! the same module as the runtime library names it, or one that it uses
    integer, intent(in) :: name
    logical :: answer
    answer = name == n_library_threads .or. name == n_library_omp_lib .or. name == n_library_openacc
  end function is_library_part

  subroutine use_names(module, first, takes_all)                ! a, b => c
    integer, intent(in) :: module, first
    logical, intent(in) :: takes_all
    integer :: n, local, original, name, e, unknown
    n = first
    do while (n > 0)
      local = n
      original = n
      if (node(n)%kind == r_rename) then
        local = node(n)%child
        original = node(local)%next
      end if
      call generic_name(original, name)
      e = find_in(module, name)
      if (e > 0) then
        if (entry(e)%access == access_private .and. .not. takes_all) call reject(node(n)%token, 'private in this module')
        call generic_name(local, name)
        call enter_used(name, (entry(e)%symbol), node(local)%token)
        if (entry(e)%is_ambiguous) call spread_ambiguity(name)
      else
        if (accepts_all .and. intrinsic_named(name) > 0) then        ! an intrinsic function that the module calls
          call generic_name(local, e)
          call enter_used(e, intrinsic_named(name), node(local)%token)
          n = node(n)%next
          cycle
        end if
        if (.not. scope(module)%has_unknown) call reject(node(n)%token, 'not in this module')
        call generic_name(local, name)
        call enter_at(module, 0, s_unknown, node(local)%token, unknown)
        symbol(unknown)%name = name
        symbol(unknown)%type = t_unknown
        call enter_used(name, unknown, node(local)%token)
      end if
      n = node(n)%next
    end do
  end subroutine use_names

  subroutine use_everything(module, module_name, first_use, t)
    integer, intent(in) :: module, module_name, first_use, t
    integer :: e
    if (scope(module)%has_unknown) scope(current_scope)%has_unknown = .true.
    e = scope(module)%first
    do while (e /= 0)
      if (entry(e)%access /= access_private) then
        if (.not. is_renamed_somewhere(entry(e)%name, module_name, first_use)) then
          call enter_used((entry(e)%name), (entry(e)%symbol), t)
          if (entry(e)%is_ambiguous) call spread_ambiguity(entry(e)%name)
        end if
      end if
      e = entry(e)%next
    end do
  end subroutine use_everything

  subroutine use_instance(place, first, is_only, t)  ! of a template: its names come into the current scope as from a module
    integer, intent(in) :: place, first, t
    logical, intent(in) :: is_only
    integer :: e, next
    if (.not. is_only) then
      e = scope(place)%first
      do while (e /= 0)
        next = entry(e)%next
        if (entry(e)%access /= access_private) then
          call enter_used((entry(e)%name), (entry(e)%symbol), t)            ! b => a gives a one more name
        end if
        e = next
      end do
    end if
    call use_names(place, first, is_only)            ! only: also names that are private in the template
  end subroutine use_instance

  function is_renamed_somewhere(name, module_name, first_use) result(answer)
    integer, intent(in) :: name, module_name, first_use
    logical :: answer
    integer :: n, child, nature
    answer = .false.
    n = first_use
    do while (n > 0 .and. .not. answer)
      if (node(n)%kind == r_use_stmt) then
        call find_module_name(n, child, nature)
        if (word_of(child) == module_name) answer = is_renamed(name, node(child)%next)
      else if (node(n)%kind /= r_directive_declaration_stmt) then
        return
      end if
      n = node(n)%next
    end do
  end function is_renamed_somewhere

  function is_renamed(name, renames) result(answer)
    integer, intent(in) :: name, renames
    logical :: answer
    integer :: n, original
    answer = .false.
    n = renames
    do while (n > 0 .and. .not. answer)
      if (node(n)%kind == r_rename) then
        call generic_name(node(node(n)%child)%next, original)
        answer = original == name
      end if
      n = node(n)%next
    end do
  end function is_renamed

  ! The module describes the external procedure that uses it. Whether 19.3.1 of Fortran 2023 allows that is not clear
  function is_same_procedure(unit, s) result(answer)
    integer, intent(in) :: unit, s
    logical :: answer
    answer = is_procedure_kind(unit)
    if (answer) answer = is_procedure_kind(s) .and. symbol(unit)%scope == global_scope
    if (answer) answer = symbol(s)%is_external .or. symbol(s)%kind == symbol(unit)%kind
  end function is_same_procedure

  ! The same thing can come through several modules, and generic names are joined
  subroutine enter_used(name, s, t)
    integer, intent(in) :: name, s, t
    integer :: e, old, generic
    e = scope(current_scope)%owner
    if (e > 0 .and. symbol(s)%kind /= s_generic .and. symbol(s)%kind /= s_unknown) then
      if (symbol(e)%name == name .and. symbol(e)%token > 0 .and. .not. (symbol(e)%kind == s_module .and. symbol(e)%parent > 0)) then
        if (is_same_procedure(e, s) .and. find_in(current_scope, name) == 0) return
        call object_to(t, 'the program unit or procedure that uses it has this name')
      end if
    end if
    e = find_in(current_scope, name)
    if (e == 0) then
      call enter_alias(name, s, t)
      e = find_in(current_scope, name)
      entry(e)%is_used = .true.
      return
    end if
    old = entry(e)%symbol
    if (old == s) return
    if (symbol(old)%kind == s_unknown) return
    if (symbol(s)%kind == s_unknown) then
      entry(e)%symbol = s
      return
    end if
    if (symbol(old)%kind == s_generic .and. symbol(s)%kind == s_generic) then
      call own_generic(e, t, generic)
      call add_specific(generic, name, current_scope, s)
      if (symbol(generic)%result > 0 .and. symbol(s)%result > 0 .and. symbol(generic)%result /= symbol(s)%result .or. &
          symbol(s)%is_doubled) symbol(generic)%is_doubled = .true.
      if (symbol(generic)%result == 0) symbol(generic)%result = symbol(s)%result
      if (symbol(generic)%value == 0) symbol(generic)%value = symbol(s)%value
    else if (symbol(old)%kind == s_generic .and. symbol(s)%kind == s_intrinsic) then
      call own_generic(e, t, generic)
      symbol(generic)%value = s
    else if (symbol(old)%kind == s_intrinsic .and. symbol(s)%kind == s_generic) then
      entry(e)%symbol = s
      call own_generic(e, t, generic)
      symbol(generic)%value = old
    else if (symbol(old)%kind == s_type .and. symbol(s)%kind == s_generic) then
      if (symbol(old)%generic == 0) symbol(old)%generic = s
    else if (symbol(old)%kind == s_generic .and. symbol(s)%kind == s_type) then
      if (symbol(s)%generic == 0) then
        symbol(s)%generic = old
      else
        call add_specific(symbol(s)%generic, name, current_scope, old)
      end if
      entry(e)%symbol = s
    else if (symbol(old)%kind == s_generic .and. procedure_named(symbol(old)%scope, name) == s) then
      return                                         ! the procedure that the generic name has itself
    else if (symbol(s)%kind == s_generic .and. procedure_named(symbol(s)%scope, name) == old) then
      entry(e)%symbol = s
    else if (symbol(old)%kind == s_generic .and. is_procedure_kind(s)) then
      return                                         ! gfortran takes the first one, too: omp_lib and an interface of the program
    else
      entry(e)%is_ambiguous = .true.
    end if
  end subroutine enter_used

  subroutine spread_ambiguity(name)                  ! the module, which nobody asked for it, has two things with this name
    integer, intent(in) :: name
    integer :: e
    e = find_in(current_scope, name)
    if (e > 0) entry(e)%is_ambiguous = .true.
  end subroutine spread_ambiguity

  subroutine set_access(specification)               ! of all names of a module, when they are known
    integer, intent(in) :: specification
    integer :: n, id, usual, access, e, name
    logical :: has_usual
    usual = access_public
    has_usual = .false.
    if (hides_names) usual = access_private
    n = 0
    if (specification > 0) n = node(specification)%child
    do while (n > 0)
      if (node(n)%kind == r_access_stmt) then
        access = access_public
        if (word_of(n) == w_private) access = access_private
        id = node(node(n)%child)%next
        if (id == 0 .and. has_usual) call complain(node(n)%token, 'public or private is given already')
        if (id == 0) usual = access
        if (id == 0) has_usual = .true.
        do while (id > 0)
          call generic_name(id, name)
          e = find_in(current_scope, name)
          if (e == 0) then
            if (name == word_of(id) .and. .not. is_module(name) .and. .not. sees_unknown() .and. .not. is_intrinsic(name)) &
              call enter_undeclared(id)
            e = find_in(current_scope, name)
            if (e > 0) entry(e)%access = access
            if (e == 0 .and. is_listed(node(specification)%child, id, name)) &
              call object_to(node(id)%token, 'this name is public or private already')
          else
            if (entry(e)%is_ambiguous) call reject(node(id)%token, 'two modules have different things with this name')
            if (entry(e)%access /= access_usual) call object_to(node(id)%token, 'this name is public or private already')
            entry(e)%access = access
          end if
          id = node(id)%next
        end do
      end if
      n = node(n)%next
    end do
    e = scope(current_scope)%first
    do while (e /= 0)
      if (entry(e)%access == access_usual) entry(e)%access = usual
      e = entry(e)%next
    end do
  end subroutine set_access

  function is_listed(first, last, name) result(answer)           ! in an access statement in front of the node last
    integer, intent(in) :: first, last, name
    logical :: answer
    integer :: n, id, other
    answer = .false.
    n = first
    do while (n > 0)
      id = 0
      if (node(n)%kind == r_access_stmt) id = node(node(n)%child)%next
      do while (id > 0)
        if (id == last) return
        call generic_name(id, other)
        if (other == name) answer = .true.
        id = node(id)%next
      end do
      n = node(n)%next
    end do
  end function is_listed

  subroutine enter_undeclared(n)                     ! public :: x, for a variable that nothing else declares
    integer, intent(in) :: n
    integer :: s, type
    type = usual_type(current_scope, word_of(n))
    if (type == 0) call reject(node(n)%token, 'not declared')
    call enter(word_of(n), s_variable, node(n)%token, s)
    symbol(s)%type = type
    symbol(s)%is_saved = .true.
  end subroutine enter_undeclared

  function is_intrinsic(name) result(answer)         ! private aint: nobody else gets it from here anyway
    integer, intent(in) :: name
    logical :: answer
    integer :: s
    s = find(name)
    answer = .false.
    if (s > 0) answer = symbol(s)%kind == s_intrinsic
  end function is_intrinsic

  function is_module(name) result(answer)            ! private :: m, for all that comes from it
    integer, intent(in) :: name
    logical :: answer
    integer :: e
    e = find_module_in(global_scope, name)
    if (e == 0) e = find_in(1, name)
    answer = .false.
    if (e > 0) answer = symbol(entry(e)%symbol)%kind == s_module
  end function is_module

  subroutine need_module(t)                          ! or a template, or a type in one of them (F2023 C815, C873)
    integer, intent(in) :: t
    integer :: owner
    logical :: is_right
    owner = scope(current_scope)%owner
    if (owner > 0) then
      if (symbol(owner)%kind == s_type) owner = scope(symbol(owner)%scope)%owner
    end if
    is_right = .false.
    if (owner > 0) is_right = symbol(owner)%kind == s_module .and. symbol(owner)%parent == 0 .or. symbol(owner)%kind == s_template
    if (.not. is_right .and. .not. scope(current_scope)%is_instance) &
      call complain(t, 'public and private are only possible in a module')
  end subroutine need_module

  subroutine set_entry_access(name, n)               ! n: node for public, private or protected
    integer, intent(in) :: name, n
    integer :: e
    call need_module(node(n)%token)
    e = find_in(current_scope, name)
    entry(e)%access = access_public
    if (word_of(n) == w_private) entry(e)%access = access_private
  end subroutine set_entry_access

  ! ------ Generic names

  ! A generic name in the current scope, new or with what is known already under this name: other procedures, a procedure or a type
  subroutine enter_generic(name, t, s)
    integer, intent(in) :: name, t
    integer, intent(out) :: s
    integer :: e, old, outside
    e = find_in(current_scope, name)
    if (e == 0) then
      outside = find(name)
      call enter(name, s_generic, t, s)
      if (outside == 0) return
      if (symbol(outside)%kind == s_generic) then
        call add_specific(s, name, 0, outside)       ! place 0: the inner procedures come first
        symbol(s)%result = symbol(outside)%result
        symbol(s)%is_incomplete = symbol(outside)%is_incomplete
      end if
      return
    end if
    old = entry(e)%symbol
    if (symbol(old)%kind == s_unknown .or. symbol(old)%kind == s_intrinsic) then
      call enter_at(current_scope, 0, s_generic, t, s)
      symbol(s)%name = name
      symbol(s)%is_incomplete = symbol(old)%kind == s_unknown
      if (symbol(old)%kind == s_intrinsic) symbol(s)%value = old
      entry(e)%symbol = s
    else if (symbol(old)%kind == s_generic) then
      call own_generic(e, t, s)
    else if (symbol(old)%kind == s_type) then
      s = symbol(old)%generic
      if (s > 0) return
      call enter_at(current_scope, 0, s_generic, t, s)
      symbol(s)%name = name
      symbol(old)%generic = s
    else if (is_procedure_kind(old) .or. (symbol(old)%kind == s_variable .and. symbol(old)%is_procedure)) then
      call enter_at(current_scope, 0, s_generic, t, s)
      symbol(s)%name = name
      symbol(s)%result = old
      entry(e)%symbol = s
      if (symbol(old)%kind == s_variable) then
        call enter_alias(n_hidden, old, t)
        call forget_entry(last_entry())
      end if
    else
      call reject(t, 'declared twice')
    end if
  end subroutine enter_generic

  subroutine own_generic(e, t, s)                    ! that of another scope stays as it is
    integer, intent(in) :: e, t
    integer, intent(out) :: s
    integer :: old
    old = entry(e)%symbol
    s = old
    if (symbol(old)%scope == current_scope) return
    call enter_at(current_scope, 0, s_generic, t, s)
    symbol(s)%name = entry(e)%name
    symbol(s)%result = symbol(old)%result
    symbol(s)%value = symbol(old)%value
    symbol(s)%is_incomplete = symbol(old)%is_incomplete
    symbol(s)%is_doubled = symbol(old)%is_doubled
    call add_specific(s, entry(e)%name, current_scope, old)
    entry(e)%symbol = s
  end subroutine own_generic

  !> interface g with interface bodies. As with gfortran, a procedure with this name can only stand beside a list of procedures
  recursive function has_body(generic) result(answer)
    integer, intent(in) :: generic
    logical :: answer
    integer :: i, s
    answer = .false.
    if (symbol(generic)%result > 0) return
    i = symbol(generic)%first_specific
    do while (i > 0 .and. .not. answer)
      s = specific(i)%symbol
      if (s > 0) then
        if (is_procedure_kind(s)) answer = symbol(s)%name /= symbol(generic)%name .and. symbol(s)%argument == 0
        if (symbol(s)%kind == s_generic .and. specific(i)%scope > 0) answer = has_body(s)
      end if
      i = specific(i)%next
    end do
  end function has_body

  ! A procedure in the current scope. Its name can be known as a dummy argument, a generic name or module procedure of an interface
  subroutine enter_procedure(name, kind, t, s)
    integer, intent(in) :: name, kind, t
    integer, intent(out) :: s
    integer :: e, old
    e = find_in(current_scope, name)
    if (e == 0) then
      call enter(name, kind, t, s)
      return
    end if
    old = entry(e)%symbol
    if (symbol(old)%kind == s_module) then           ! rejects it unless both can have the name
      call enter(name, kind, t, s)
      return
    end if
    if (is_second(e, old)) then
      call object_to(t, 'declared twice')
      call enter_at(current_scope, 0, kind, t, s)    ! the first one counts
      symbol(s)%name = name
      return
    end if
    if (symbol(old)%kind == s_generic) then
      call own_generic(e, t, old)
      call enter_at(current_scope, 0, kind, t, s)
      symbol(s)%name = name
      symbol(old)%result = s
    else if (symbol(old)%is_module_procedure .or. (symbol(old)%kind == s_variable .and. symbol(old)%type == 0 .and. &
             .not. symbol(old)%is_procedure) .or. (is_procedure_kind(old) .and. symbol(old)%argument > 0 .and. &
             symbol(old)%inner == 0 .and. symbol(old)%type == 0)) then         ! external :: f, then its interface
      s = old
      symbol(s)%kind = kind
      symbol(s)%token = t
      symbol(s)%is_module_procedure = .false.
    end if
  end subroutine enter_procedure

  function is_second(e, old) result(answer)          ! no other procedure can have the name of this entry here
    integer, intent(in) :: e, old
    logical :: answer
    integer :: s
    if (symbol(old)%kind == s_generic) then
      answer = .false.
      s = symbol(old)%result
      if (s > 0) answer = symbol(s)%scope == current_scope .and. .not. symbol(s)%is_module_procedure
    else if (symbol(old)%is_module_procedure) then
      answer = .false.
    else if (entry(e)%is_used) then
      answer = .true.
    else if (symbol(old)%kind == s_variable) then
      answer = symbol(old)%type /= 0 .or. symbol(old)%is_procedure
    else if (is_procedure_kind(old)) then            ! after external :: f its interface can follow
      answer = symbol(old)%argument == 0 .or. symbol(old)%inner /= 0 .or. symbol(old)%type /= 0
    else
      answer = .true.
    end if
  end function is_second

  !> The binding labels of the procedures of all modules are global (F2023, 19.2). t: the name of the module in its use statement
  subroutine check_labels(module, t)
    integer, intent(in) :: module, t
    integer :: e, f, g, s
    if (symbol(module)%inner == 0) return
    e = scope(symbol(module)%inner)%first
    do while (e > 0)
      s = entry(e)%symbol
      if (has_own_label(s, symbol(module)%inner)) then
        f = scope(global_scope)%first
        do while (f > 0)
          g = entry(f)%symbol
          if (symbol(g)%kind == s_module .and. g /= module .and. symbol(g)%inner > 0) call compare_labels(s, symbol(g)%inner, t)
          f = entry(f)%next
        end do
      end if
      e = entry(e)%next
    end do
  end subroutine check_labels

  subroutine compare_labels(s, place, t)
    integer, intent(in) :: s, place, t
    integer :: e, other, here, there
    logical :: is_same
    here = label_behind(symbol(s)%token)
    e = scope(place)%first
    do while (e > 0)
      other = entry(e)%symbol
      if (has_own_label(other, place) .and. other /= s) then
        there = label_behind(symbol(other)%token)
        is_same = are_same_text(here, there)
        if (here == 0 .and. there == 0) is_same = symbol(s)%name == symbol(other)%name
        if (is_same .and. are_in_same_file(symbol(s)%token, symbol(other)%token)) then
          call complain(max(symbol(s)%token, symbol(other)%token), 'a procedure in front of this one has the same name for C')
        else if (is_same) then
          call complain(t, 'procedures of two modules have the same name for C')
        end if
      end if
      e = entry(e)%next
    end do
  end subroutine compare_labels

  function has_own_label(s, place) result(answer)    ! a module procedure with bind(c) and no interface
    integer, intent(in) :: s, place
    logical :: answer
    answer = is_procedure_kind(s)
    if (answer) answer = symbol(s)%is_bound .and. symbol(s)%scope == place
    if (answer) answer = .not. symbol(s)%is_external .and. symbol(s)%token > 0
  end function has_own_label

  !> The procedure at the token t and one in front of it have the same name and different binding labels. Then only the labels are
  !> global (F2023, 19.2)
  function has_other_label(name, t) result(answer)
    integer, intent(in) :: name, t
    logical :: answer
    integer :: e, s, here, there
    answer = .false.
    e = find_in(current_scope, name)
    if (e == 0 .or. newest_standard < 2008) return
    s = entry(e)%symbol
    if (.not. symbol(s)%is_external) return
    here = label_behind(t)
    there = label_behind(symbol(s)%token)
    answer = .not. are_same_text(here, there)
  end function has_other_label

  function are_same_text(here, there) result(answer)             ! two texts, 0: none
    integer, intent(in) :: here, there
    logical :: answer
    integer :: i
    answer = here == 0 .and. there == 0
    if (here == 0 .or. there == 0) return
    answer = token(here)%length == token(there)%length
    if (.not. answer) return
    do i = 0, token(here)%length - 1
      if (source_text%c(token(here)%place + i) /= source_text%c(token(there)%place + i)) answer = .false.
    end do
  end function are_same_text

  function label_behind(first) result(t)             ! the text in the statement of this token, 0: none
    integer, intent(in) :: first
    integer :: t
    t = first
    do while (token(t)%kind /= k_end)
      if (token(t)%kind == k_text) return
      t = t + 1
    end do
    t = 0
  end function label_behind

end module shared_names
