! The interface of a module as text: the module without what its users cannot see. It is Fortran again, with every procedure as an interface body
! (module subroutine s), so whatever reads Fortran reads it too. If the text stays the same after a change, no user of the module has to be
! translated again. Order and names are those of the source. Comments, layout, bodies, local names, initial values and private names that
! nothing public needs are left out. Short procedures keep their bodies, so that they can be read in place of a call.
!
! Names are compared, not their meanings. So a name that is needed in one place is kept everywhere, which can keep too much but never too little.
module module_interfaces
  use buffers, only: buffer, put_byte_to, put_text
  use fortran_tokens, only: hint, hints, source_text, spelling, token, tokens, read_more_tokens, symbol_code, &
                            ends_line, skip_continuation, reads_openmp, k_name, k_text, k_boz, k_symbol, k_end, k_hollerith
  use directive_lines, only: find_line
  use omp_directives, only: directive, directive_count
  use names, only: enter_text, put_name
  use tree, only: node, e_name
  use expressions, only: is_symbol
  use rule_numbers, only: r_access_id, r_access_spec, r_access_stmt, r_allocatable_stmt, r_array_spec, r_asynchronous_stmt, &
                          r_attr_spec, r_bind_stmt, r_coarray_spec, r_codimension_stmt, r_common_stmt, r_contiguous_stmt, &
                          r_data_stmt, r_declaration_type_spec, r_derived_type_def, r_dimension_stmt, r_entity_decl, &
                          r_entry_stmt, r_equivalence_stmt, r_external_stmt, r_format_stmt, r_function_subprogram, &
                          r_defined_io_generic_spec, r_generic_spec, r_implicit_part, r_initialization, r_integer_type_spec, &
                              r_intent_spec, &
                          r_intent_stmt, r_interface_block, r_interface_body, r_interface_stmt, &
                          r_internal_subprogram_part, r_intrinsic_stmt, &
                          r_intrinsic_type_spec, r_language_binding_spec, r_module, r_module_subprogram_part, r_namelist_stmt, &
                          r_optional_stmt, r_parameter_stmt, r_pointer_stmt, r_prefix_spec, r_proc_attr_spec, &
                          r_proc_interface, r_procedure_declaration_stmt, r_procedure_stmt, r_protected_stmt, r_rename, &
                          r_save_stmt, r_specification_part, r_stmt_function_stmt, r_subroutine_subprogram, r_target_stmt, &
                          r_type_declaration_stmt, r_use_stmt, r_value_stmt, r_volatile_stmt
  implicit none
  private
  public :: open_module_interfaces, write_module_interface

  integer, parameter :: note_contract = 1, note_openmp = 2, note_use = 3, note_openacc = 4, note_hint = 5
  ! A directive that users need: a contract, a declaration of OpenMP or OpenACC, a use statement behind !$, or a hint for arguments
  type :: note
    integer :: kind
    integer :: first                                 ! its tokens go on to the end of a statement
    integer :: unit                                  ! node of the module, procedure or interface body around it
    integer :: behind                                ! token of the program behind it
  end type note
  type(note), allocatable :: notes(:)
  integer :: note_count
  integer :: w_only, w_public, w_private, w_module, w_parameter, w_abstract, w_save, w_use, w_require, w_ensure, w_must_use
  integer :: w_loc, w_target, w_pointer
  integer :: own_specification                       ! node of the module that is written
  integer :: w_declare, w_routine
  integer, allocatable :: needed(:)                  ! by name: 1 in the module, 0 not
  integer, allocatable :: local(:)                   ! by name: the last visit of a procedure in which it was needed
  integer, allocatable :: hidden(:)                  ! by name: 1 behind private ::
  integer :: visit                                   ! of a procedure, 0: outside
  integer :: visits
  integer :: marks, local_marks                      ! names that were found to be needed
  logical :: has_bodies                              ! short procedures keep them
  logical :: is_writing                              ! otherwise names are marked
  logical :: is_directive                            ! the line begins with !$omp
  integer :: line_length, last_token                 ! of the output, last_token: 0 at the start of a line
  integer, parameter :: line_limit = 100
  integer, parameter :: body_limit = 300            ! tokens of a procedure that keeps its body

contains

  subroutine open_module_interfaces(with_bodies)     ! after read_program and find_directives
    logical, intent(in) :: with_bodies               ! those of short procedures
    integer :: own_tokens, d, w_threadprivate, word
    has_bodies = with_bodies
    call enter_text(spelling, 'only', w_only)
    call enter_text(spelling, 'public', w_public)
    call enter_text(spelling, 'private', w_private)
    call enter_text(spelling, 'module', w_module)
    call enter_text(spelling, 'parameter', w_parameter)
    call enter_text(spelling, 'save', w_save)
    call enter_text(spelling, 'loc', w_loc)
    call enter_text(spelling, 'target', w_target)
    call enter_text(spelling, 'pointer', w_pointer)
    call enter_text(spelling, 'abstract', w_abstract)
    call enter_text(spelling, 'use', w_use)
    call enter_text(spelling, 'require', w_require)
    call enter_text(spelling, 'ensure', w_ensure)
    call enter_text(spelling, 'must_use', w_must_use)
    call enter_text(spelling, 'declare', w_declare)
    call enter_text(spelling, 'routine', w_routine)
    call enter_text(spelling, 'threadprivate', w_threadprivate)
    if (allocated(notes)) deallocate (notes)
    allocate (notes(100))
    note_count = 0
    own_tokens = tokens
    call find_notes('!$fo', note_contract, own_tokens)
    call find_notes('!$', note_use, own_tokens)
    call find_notes('!$acc', note_openacc, own_tokens)
    call find_hints(own_tokens)
    do d = 1, directive_count
      word = token(directive(d)%first)%value
      if (reads_openmp) exit                         ! they are declarations like others
      if (word == w_declare .or. word == w_threadprivate) call add_note(note_openmp, directive(d)%first, directive(d)%behind)
    end do
  end subroutine open_module_interfaces

  subroutine find_notes(line_start, kind, own_tokens)
    character(len=*), intent(in) :: line_start
    integer, intent(in) :: kind, own_tokens
    integer :: start, first, last, t, d, word
    t = 1
    call find_line(line_start, 1, first, last)
    do while (first > 0)
      do while (t < own_tokens .and. token(t)%place < first)
        t = t + 1
      end do
      d = tokens + 1
      call read_more_tokens(source_text, first, last)
      if (tokens >= d) then
        word = token(d)%value
        if (kind == note_openacc .and. (word == w_declare .or. word == w_routine)) call add_note(kind, d, t)
        if (kind == note_use .and. word == w_use) call add_note(kind, d, t)
        if (kind == note_contract .and. (word == w_require .or. word == w_ensure .or. word == w_must_use)) call add_note(kind, d, t)
      end if
      start = last + 1
      call find_line(line_start, start, first, last)
    end do
  end subroutine find_notes

  subroutine find_hints(own_tokens)                  ! those that go on in the next line are left out
    integer, intent(in) :: own_tokens
    integer :: i, t, d, last
    logical :: goes_on
    t = 1
    do i = 1, hints
      last = hint(i)
      goes_on = .false.
      do while (source_text%c(last) /= achar(10))
        if (source_text%c(last) == '&') goes_on = .true.
        last = last + 1
      end do
      if (goes_on) cycle
      do while (t < own_tokens .and. token(t)%place < last)
        t = t + 1
      end do
      d = tokens + 1
      call read_more_tokens(source_text, hint(i), last)
      if (tokens >= d) call add_note(note_hint, d, t)
    end do
  end subroutine find_hints

  subroutine add_note(kind, first, behind)
    integer, intent(in) :: kind
    integer, intent(in) :: first, behind             ! tokens: of the directive, of the program behind it
    type(note), allocatable :: larger(:)
    integer :: i
    if (note_count == size(notes)) then
      allocate (larger(2*note_count))
      do i = 1, note_count
        larger(i) = notes(i)
      end do
      call move_alloc(larger, notes)
    end if
    note_count = note_count + 1
    notes(note_count)%kind = kind
    notes(note_count)%first = first
    notes(note_count)%unit = unit_around(1, behind)
    notes(note_count)%behind = behind
  end subroutine add_note

  recursive function unit_around(n, t) result(unit)  ! the innermost one in n that begins in front of token t, 0: none
    integer, intent(in) :: n, t
    integer :: unit, child
    unit = 0
    child = node(n)%child
    do while (child > 0)
      if (node(child)%token < t .and. t < node(child)%behind) unit = unit_around(child, t)
      child = node(child)%next
    end do
    if (unit > 0) return
    if (is_procedure(n) .or. node(n)%kind == r_module .or. node(n)%kind == r_interface_body) unit = n
  end function unit_around

  subroutine write_module_interface(n, b)            ! n: node of the module. The text is added to b
    integer, intent(in) :: n
    type(buffer), intent(inout) :: b
    integer :: specification, procedures, before, start, i
    if (allocated(needed)) deallocate (needed, local, hidden)
    allocate (needed(spelling%count), local(spelling%count), hidden(spelling%count))
    do i = 1, spelling%count
      needed(i) = 0
      local(i) = 0
      hidden(i) = 0
    end do
    visit = 0
    visits = 0
    marks = 0
    local_marks = 0
    line_length = 0
    last_token = 0
    is_writing = .true.
    if (has_entry(n)) then                           ! an entry has no interface body
      i = node(n)%child
      do while (node(i)%next > 0)                    ! to the end, which does not always name the module
        i = node(i)%next
      end do
      start = node(n)%token
      do before = 1, note_count                      ! hints stand in the order of the text
        if (notes(before)%kind /= note_hint .or. notes(before)%behind <= start .or. notes(before)%behind > node(i)%token) cycle
        call put_range(b, start, notes(before)%behind)
        call end_line(b)
        start = notes(before)%behind
        call put_note(b, notes(before))
      end do
      call put_range(b, start, node(i)%token)
      call put_word(b, 'end')
      call put_statement(b, node(n)%child)
      return
    end if
    specification = part_of_kind(n, r_specification_part)
    procedures = part_of_kind(n, r_module_subprogram_part)
    own_specification = specification
    call mark_public(specification, procedures)
    is_writing = .false.
    before = -1
    do while (marks > before)
      before = marks
      call put_specification(b, n)
      call put_procedures(b, procedures)
    end do
    is_writing = .true.
    call put_statement(b, node(n)%child)
    call put_specification(b, n)
    call put_procedures(b, procedures)
    call put_word(b, 'end')
    call put_statement(b, node(n)%child)
  end subroutine write_module_interface

  function part_of_kind(n, kind) result(part)        ! 0: none
    integer, intent(in) :: n, kind
    integer :: part
    part = node(n)%child
    do while (part > 0)
      if (node(part)%kind == kind) return
      part = node(part)%next
    end do
  end function part_of_kind

  recursive function has_entry(n) result(answer)     ! a procedure of the module, not one inside of it
    integer, intent(in) :: n
    logical :: answer
    integer :: child
    answer = node(n)%kind == r_entry_stmt
    child = node(n)%child
    do while (child > 0 .and. .not. answer)
      answer = has_entry(child)
      child = node(child)%next
    end do
  end function has_entry

  ! Which names are public. If a submodule can follow, all are needed, because it sees the private ones
  subroutine mark_public(specification, procedures)
    integer, intent(in) :: specification, procedures
    integer :: item, child
    logical :: is_public, is_all
    is_all = has_separate_procedure(specification)
    is_public = .true.
    item = first_item(specification)
    do while (item > 0)
      if (node(item)%kind == r_access_stmt) then
        child = node(node(item)%child)%next          ! behind the word public or private
        if (child == 0 .and. token(node(item)%token)%value == w_private) is_public = .false.
        do while (child > 0)
          if (name_in(child) > 0) then
            if (token(node(item)%token)%value == w_public) call mark(name_in(child))
            if (token(node(item)%token)%value == w_private) hidden(name_in(child)) = 1
          end if
          child = node(child)%next
        end do
      end if
      item = next_item(specification, item)
    end do
    item = first_item(specification)
    do while (item > 0)
      call mark_declared(item, is_public, is_all)
      item = next_item(specification, item)
    end do
    if (procedures == 0) return
    item = node(procedures)%child
    do while (item > 0)
      if (is_procedure(item)) call mark_visible(name_of_procedure(item), is_public, is_all)
      item = node(item)%next
    end do
  end subroutine mark_public

  subroutine mark_visible(name, is_public, is_all)
    integer, intent(in) :: name
    logical, intent(in) :: is_public, is_all
    if (name == 0) return
    if (is_all .or. (is_public .and. hidden(name) == 0)) call mark(name)
  end subroutine mark_visible

  recursive subroutine mark_declared(item, is_usual, is_all)
    integer, intent(in) :: item
    logical, intent(in) :: is_usual, is_all          ! is_usual: names are public without a word
    logical :: is_public
    integer :: child, access
    is_public = is_usual
    access = part_of_kind(item, r_access_spec)
    if (node(item)%kind == r_derived_type_def) access = part_of_kind(node(item)%child, r_access_spec)
    if (access > 0) is_public = token(node(access)%token)%value == w_public
    child = node(item)%child
    select case (node(item)%kind)
    case (r_access_stmt)
      return
    case (r_derived_type_def)
      call mark_visible(name_of_procedure(item), is_public, is_all)
    case (r_interface_block)
      do while (child > 0)
        if (node(child)%kind == r_interface_stmt) then
          access = part_of_kind(child, r_generic_spec)
          if (access > 0) call mark_visible(name_in(access), is_public, is_all)
        else if (node(child)%kind == r_interface_body) then
          call mark_visible(name_of_procedure(child), is_public, is_all)
        end if
        child = node(child)%next
      end do
    case (r_use_stmt)
      if (.not. has_only(item)) return
      child = node(first_name(item))%next
      do while (child > 0)
        call mark_visible(name_in(child), is_public, is_all)
        child = node(child)%next
      end do
    case default
      do while (child > 0)
        if (declares(child)) call mark_visible(name_in(child), is_public, is_all)
        child = node(child)%next
      end do
    end select
  end subroutine mark_declared

  recursive function has_separate_procedure(n) result(answer)          ! an interface body such as module subroutine s
    integer, intent(in) :: n
    logical :: answer
    integer :: child
    answer = .false.
    if (n == 0) return
    if (node(n)%kind == r_prefix_spec) answer = token(node(n)%token)%value == w_module
    child = node(n)%child
    do while (child > 0 .and. .not. answer)
      answer = has_separate_procedure(child)
      child = node(child)%next
    end do
  end function has_separate_procedure

  ! The declarations of a specification part, also those in its part with implicit
  function first_item(part) result(item)
    integer, intent(in) :: part
    integer :: item
    item = 0
    if (part == 0) return
    item = node(part)%child
    if (item == 0) return
    if (node(item)%kind == r_implicit_part) item = node(item)%child
  end function first_item

  function next_item(part, item) result(next)
    integer, intent(in) :: part, item
    integer :: next, child
    next = node(item)%next
    child = node(part)%child
    do while (child > 0)
      if (node(child)%kind == r_implicit_part) then
        if (node(child)%token > node(item)%token) then
          if (node(item)%next == child) next = node(child)%child
          return
        end if
        if (next == 0 .and. node(child)%behind > node(item)%token) next = node(child)%next
        return
      end if
      if (child == item) then
        if (next > 0) then
          if (node(next)%kind == r_implicit_part) next = node(next)%child
        end if
        return
      end if
      child = node(child)%next
    end do
  end function next_item

  function is_procedure(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    answer = node(n)%kind == r_function_subprogram .or. node(n)%kind == r_subroutine_subprogram
  end function is_procedure

  function first_name(n) result(child)               ! the first part that is a name alone, 0: none
    integer, intent(in) :: n
    integer :: child
    child = part_of_kind(n, 0)
  end function first_name

  function name_of_procedure(n) result(name)         ! also of an interface body or type
    integer, intent(in) :: n
    integer :: name
    name = token(node(first_name(node(n)%child))%token)%value
  end function name_of_procedure

  ! The name that a part of a statement declares, 0: none, such as operator(+)
  function name_in(n) result(name)
    integer, intent(in) :: n
    integer :: name, part
    name = 0
    if (node(n)%kind == r_generic_spec .or. node(n)%kind == r_rename .or. node(n)%kind == r_access_id) then
      if (token(node(n)%token)%kind == k_name .and. .not. is_symbol(node(n)%token + 1, '(', ' ')) &
        name = token(node(n)%token)%value
      return
    end if
    part = n
    if (node(n)%kind /= 0) part = first_name(n)
    if (part == 0) part = part_of_kind(n, e_name)
    if (part == 0) return
    if (token(node(part)%token)%kind == k_name) name = token(node(part)%token)%value
  end function name_in

  function declares(n) result(answer)                ! this part of a statement can be a name with what it gets
    integer, intent(in) :: n
    logical :: answer
    select case (node(n)%kind)
    case (r_proc_interface, r_declaration_type_spec, r_intrinsic_type_spec, r_integer_type_spec, r_attr_spec, &
          r_proc_attr_spec, r_access_spec, r_intent_spec, r_language_binding_spec, r_array_spec, r_coarray_spec)
      answer = .false.
    case default
      answer = name_in(n) > 0
    end select
  end function declares

  function has_only(n) result(answer)                ! use m, only: a
    integer, intent(in) :: n
    logical :: answer
    integer :: t
    t = node(first_name(n))%token + 2
    answer = .false.
    if (is_symbol(t - 1, ',', ' ') .and. is_symbol(t + 1, ':', ' ')) answer = token(t)%value == w_only
  end function has_only

  ! What is needed

  subroutine mark(name)
    integer, intent(in) :: name
    if (visit > 0) then
      if (local(name) /= visit) local_marks = local_marks + 1
      local(name) = visit
    end if
    if (needed(name) == 0) marks = marks + 1
    needed(name) = 1
  end subroutine mark

  function is_needed(name) result(answer)
    integer, intent(in) :: name
    logical :: answer
    answer = needed(name) == 1
    if (visit > 0) answer = local(name) == visit
  end function is_needed

  ! From here on everything is done twice in the same way, first to mark names, then to write

  subroutine put_specification(b, unit)
    type(buffer), intent(inout) :: b
    integer, intent(in) :: unit
    integer :: part, item, start
    part = part_of_kind(unit, r_specification_part)
    start = 0
    item = first_item(part)
    do while (item > 0)
      call put_notes(b, unit, start, node(item)%token)
      start = node(item)%token
      call put_item(b, item)
      item = next_item(part, item)
    end do
    call put_notes(b, unit, start, tokens)
  end subroutine put_specification

  function names_procedures(item) result(answer)     ! an interface with module procedure s
    integer, intent(in) :: item
    logical :: answer
    answer = .false.
    if (node(item)%kind == r_interface_block) answer = part_of_kind(item, r_procedure_stmt) > 0
  end function names_procedures

  subroutine put_item(b, item)
    type(buffer), intent(inout) :: b
    integer, intent(in) :: item
    integer :: child
    logical :: is_kept
    is_kept = .false.
    select case (node(item)%kind)
    case (r_data_stmt, r_save_stmt, r_format_stmt, r_stmt_function_stmt)
    case (r_use_stmt)
      if (has_only(item)) then
        call put_list(b, item, node(first_name(item))%next)
      else
        is_kept = .true.
      end if
    case (r_access_stmt)
      child = node(node(item)%child)%next
      is_kept = child == 0
      if (.not. is_kept) call put_list(b, item, child)
    case (r_type_declaration_stmt)
      child = node(item)%child
      do while (node(child)%kind /= r_entity_decl)
        child = node(child)%next
        if (child == 0) exit
      end do
      if (child > 0) call put_list(b, item, child)
      is_kept = child == 0
    case (r_derived_type_def)
      is_kept = is_needed(name_of_procedure(item))
    case (r_interface_block)
      call put_interface_block(b, item)
    case (r_equivalence_stmt)
      is_kept = visit == 0
    case (r_common_stmt, r_parameter_stmt, r_allocatable_stmt, r_asynchronous_stmt, r_bind_stmt, r_codimension_stmt, &
          r_contiguous_stmt, r_dimension_stmt, r_intent_stmt, r_optional_stmt, r_pointer_stmt, r_protected_stmt, &
          r_target_stmt, r_value_stmt, r_volatile_stmt, r_namelist_stmt, r_external_stmt, r_intrinsic_stmt, &
          r_procedure_declaration_stmt)
      is_kept = node(item)%kind == r_common_stmt .and. visit == 0                ! its order is that in memory
      child = node(item)%child
      do while (child > 0)
        if (declares(child)) then
          if (is_needed(name_in(child))) is_kept = .true.
        end if
        child = node(child)%next
      end do
    case default
      is_kept = .true.
    end select
    if (is_kept) call put_statement(b, item)
  end subroutine put_item

  function has_constants(item) result(answer)        ! a declaration with the attribute `parameter`
    integer, intent(in) :: item
    logical :: answer
    integer :: child
    answer = .false.
    child = node(item)%child
    do while (child > 0 .and. .not. answer)
      if (node(child)%kind == r_attr_spec) answer = token(node(child)%token)%value == w_parameter
      child = node(child)%next
    end do
  end function has_constants

  ! The statement with those of its names that are needed. first: node of the first one
  subroutine put_list(b, item, first)
    type(buffer), intent(inout) :: b
    integer, intent(in) :: item, first
    integer :: child, value, behind
    logical :: is_first, is_kept, is_constant
    is_first = .true.
    is_constant = has_constants(item)
    child = first
    do while (child > 0)
      is_kept = name_in(child) == 0                  ! an operator
      if (.not. is_kept) is_kept = is_needed(name_in(child))
      if (is_kept) then
        if (is_first) then
          call put_range(b, node(item)%token, node(first)%token)
        else if (is_writing) then
          call put_text(b, ',')
          line_length = line_length + 1
        end if
        is_first = .false.
        behind = node(child)%behind
        value = part_of_kind(child, r_initialization)
        if (value > 0 .and. .not. is_constant) behind = node(value)%token
        call put_range(b, node(child)%token, behind)
      end if
      child = node(child)%next
    end do
    if (.not. is_first) call end_line(b)
  end subroutine put_list

  subroutine put_interface_block(b, item)
    type(buffer), intent(inout) :: b
    integer, intent(in) :: item
    integer :: child, generic
    logical :: is_open, is_whole
    child = node(item)%child
    generic = part_of_kind(child, r_generic_spec)
    if (generic == 0) generic = part_of_kind(child, r_defined_io_generic_spec)
    is_whole = .false.
    if (generic > 0) then
      is_whole = name_in(generic) == 0 .and. (visit == 0 .or. .not. names_procedures(item))       ! those of a procedure stay inside
      if (name_in(generic) > 0) is_whole = is_needed(name_in(generic))
    end if
    is_open = is_whole
    if (is_whole) call put_statement(b, child)
    child = node(child)%next
    do while (child > 0)
      if (node(child)%kind == r_interface_body) then
        if (is_whole .or. is_needed(name_of_procedure(child))) then
          if (.not. is_open) then
            if (token(node(item)%token)%value == w_abstract) call put_word(b, 'abstract')
            call put_word(b, 'interface')
            call end_line(b)
          end if
          is_open = .true.
          call put_body(b, child)
        end if
      else if (is_whole .and. node(child)%next > 0) then
        call put_statement(b, child)
      end if
      child = node(child)%next
    end do
    if (.not. is_open) return
    call put_word(b, 'end interface')
    call end_line(b)
  end subroutine put_interface_block

  subroutine put_body(b, body)                       ! of an interface, with everything in it
    type(buffer), intent(inout) :: b
    integer, intent(in) :: body
    integer :: part, item, start, last
    call put_statement(b, node(body)%child)
    part = part_of_kind(body, r_specification_part)
    start = 0
    item = first_item(part)
    do while (item > 0)
      call put_notes(b, body, start, node(item)%token)
      start = node(item)%token
      call put_statement(b, item)
      item = next_item(part, item)
    end do
    call put_notes(b, body, start, tokens)
    last = node(body)%child
    do while (node(last)%next > 0)
      last = node(last)%next
    end do
    call put_statement(b, last)
  end subroutine put_body

  subroutine put_procedures(b, part)
    type(buffer), intent(inout) :: b
    integer, intent(in) :: part
    integer :: child
    logical :: is_open
    if (part == 0) return
    is_open = .false.
    child = node(part)%child
    do while (child > 0)
      if (is_procedure(child)) then
        if (is_needed(name_of_procedure(child)) .and. .not. has_interface(child) .and. .not. keeps_body(child)) then
          if (.not. is_open) then
            call put_word(b, 'interface')
            call end_line(b)
          end if
          is_open = .true.
          call put_procedure(b, child)
        end if
      end if
      child = node(child)%next
    end do
    if (is_open) then
      call put_word(b, 'end interface')
      call end_line(b)
    end if
    is_open = .false.
    child = node(part)%child
    do while (child > 0)
      if (is_procedure(child)) then
        if (is_needed(name_of_procedure(child)) .and. keeps_body(child)) then
          if (.not. is_open) then
            call put_word(b, 'contains')
            call end_line(b)
          end if
          is_open = .true.
          call put_statement(b, child)
        end if
      end if
      child = node(child)%next
    end do
  end subroutine put_procedures

  ! module subroutine s with an interface body in this module. Without one it is as every other procedure, as with gfortran
  function has_interface(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    integer :: item, child, name
    answer = .false.
    if (.not. has_separate_procedure(node(n)%child)) return
    name = name_of_procedure(n)
    item = first_item(own_specification)
    do while (item > 0 .and. .not. answer)
      if (node(item)%kind == r_interface_block) then
        child = node(item)%child
        do while (child > 0)
          if (node(child)%kind == r_interface_body) then
            if (name_of_procedure(child) == name) answer = .true.
          end if
          child = node(child)%next
        end do
      end if
      item = next_item(own_specification, item)
    end do
  end function has_interface

  ! It is short and nothing in it belongs to its file alone: no saved variable, no procedure inside, no directive.
  ! Constants and modules that it uses itself may be there
  function keeps_body(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    integer :: i
    answer = .false.
    if (.not. has_bodies .or. node(n)%behind - node(n)%token > body_limit) return
    if (has_separate_procedure(node(n)%child)) return
    do i = 1, note_count
      if (notes(i)%unit == n) return
    end do
    do i = 1, directive_count
      if (directive(i)%behind > node(n)%token .and. directive(i)%behind < node(n)%behind) return
    end do
    answer = .not. has_own_state(n)
  end function keeps_body

  recursive function has_own_state(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    integer :: child
    select case (node(n)%kind)
    case (r_data_stmt, r_save_stmt, r_format_stmt, r_stmt_function_stmt, r_entry_stmt, r_internal_subprogram_part, &
          r_initialization, r_language_binding_spec, r_common_stmt, r_equivalence_stmt, r_interface_block, r_derived_type_def, &
          r_namelist_stmt)
      answer = .true.
    case (r_type_declaration_stmt)
      answer = .false.
      if (has_constants(n)) return
    case (r_attr_spec)
      answer = token(node(n)%token)%value == w_save
    case default
      answer = .false.
    end select
    child = node(n)%child
    do while (child > 0 .and. .not. answer)
      answer = has_own_state(child)
      child = node(child)%next
    end do
  end function has_own_state

  subroutine put_procedure(b, n)
    type(buffer), intent(inout) :: b
    integer, intent(in) :: n
    integer :: before
    logical :: will_write
    will_write = is_writing
    is_writing = .false.
    visits = visits + 1
    visit = visits
    call put_statement(b, node(n)%child)
    before = -1
    do while (local_marks > before)
      before = local_marks
      call put_specification(b, n)
    end do
    is_writing = will_write
    if (is_writing) then
      if (.not. has_separate_procedure(node(n)%child)) call put_word(b, 'module')
      call put_statement(b, node(n)%child)
      call put_specification(b, n)
      call put_located(b, n)
      if (node(n)%kind == r_function_subprogram) call put_word(b, 'end function')
      if (node(n)%kind == r_subroutine_subprogram) call put_word(b, 'end subroutine')
      call end_line(b)
    end if
    visit = 0
  end subroutine put_procedure

  ! An argument in loc(a) has a place, so it is no value for the callers, who do not see the body
  subroutine put_located(b, n)
    type(buffer), intent(inout) :: b
    integer, intent(in) :: n
    integer :: t, i
    logical :: is_new
    do t = node(node(n)%child)%behind, node(n)%behind - 4
      if (token(t)%value /= w_loc .or. token(t)%kind /= k_name .or. token(t + 2)%kind /= k_name) cycle
      if (.not. is_symbol(t + 1, '(', ' ') .or. .not. is_symbol(t + 3, ')', ' ')) cycle
      is_new = is_argument(n, token(t + 2)%value)
      do i = node(node(n)%child)%behind, t - 1
        if (token(i)%value == w_loc .and. token(i)%kind == k_name .and. token(i + 2)%value == token(t + 2)%value) is_new = .false.
      end do
      if (.not. is_new) cycle
      call put_word(b, 'target ::')
      call put_range(b, t + 2, t + 3)
      call end_line(b)
    end do
  end subroutine put_located

  ! In the first statement of procedure n, and not declared as a target or pointer
  function is_argument(n, name) result(answer)
    integer, intent(in) :: n, name
    logical :: answer, has_name, has_attribute
    integer :: part, item, t
    answer = .false.
    do t = node(node(n)%child)%token, node(node(n)%child)%behind - 1
      if (token(t)%kind == k_name .and. token(t)%value == name) answer = .true.
    end do
    part = part_of_kind(n, r_specification_part)
    item = first_item(part)
    do while (item > 0 .and. answer)
      has_name = .false.
      has_attribute = .false.
      do t = node(item)%token, node(item)%behind - 1
        if (token(t)%kind == k_name) then
          if (token(t)%value == name) has_name = .true.
          if (token(t)%value == w_target .or. token(t)%value == w_pointer) has_attribute = .true.
        end if
      end do
      if (has_name .and. has_attribute) answer = .false.
      item = next_item(part, item)
    end do
  end function is_argument

  ! Those of a unit that stand in front of the token `last` and not in front of the token `start`
  subroutine put_notes(b, unit, start, last)
    type(buffer), intent(inout) :: b
    integer, intent(in) :: unit, start, last
    integer :: i
    do i = 1, note_count
      if (notes(i)%unit /= unit .or. (notes(i)%kind == note_contract .and. node(unit)%kind == r_module)) cycle
      if (notes(i)%behind <= start .or. notes(i)%behind > last) cycle
      call put_note(b, notes(i))
    end do
  end subroutine put_notes

  subroutine put_note(b, one)
    type(buffer), intent(inout) :: b
    type(note), intent(in) :: one
    integer :: t
    if (is_writing) then
      if (one%kind == note_contract) call put_text(b, '!$fo ')
      if (one%kind == note_openmp) call put_text(b, '!$omp ')
      if (one%kind == note_use) call put_text(b, '!$ ')
      if (one%kind == note_openacc) call put_text(b, '!$acc ')
      if (one%kind == note_hint) call put_text(b, '!dir$ ')
      line_length = -100000                        ! no second line
    end if
    t = one%first
    do while (token(t)%kind /= k_end)
      t = t + 1
    end do
    call put_range(b, one%first, t)
    call end_line(b)
  end subroutine put_note

  ! Characters

  subroutine put_statement(b, n)
    type(buffer), intent(inout) :: b
    integer, intent(in) :: n
    call put_range(b, node(n)%token, node(n)%behind)
    call end_line(b)
  end subroutine put_statement

  subroutine put_word(b, word)
    type(buffer), intent(inout) :: b
    character(len=*), intent(in) :: word
    if (.not. is_writing) return
    call put_text(b, word)
    call put_text(b, ' ')
    line_length = line_length + len(word) + 1
  end subroutine put_word

  subroutine end_line(b)
    type(buffer), intent(inout) :: b
    if (.not. is_writing .or. line_length == 0) return
    if (b%c(b%length) == ' ') b%length = b%length - 1
    call put_byte_to(b, 10)
    line_length = 0
    last_token = 0
  end subroutine end_line

  subroutine put_range(b, first, behind)
    type(buffer), intent(inout) :: b
    integer, intent(in) :: first, behind
    integer :: t
    do t = first, behind - 1
      if (.not. is_writing) then
        if (token(t)%kind == k_name) call mark(token(t)%value)
        if (token(t)%suffix > 0) call mark(token(t)%suffix)
      else if (token(t)%kind == k_end) then
        call end_line(b)
      else
        call put_token(b, t)
      end if
    end do
  end subroutine put_range

  subroutine put_token(b, t)
    type(buffer), intent(inout) :: b
    integer, intent(in) :: t
    integer :: i, byte, before
    logical :: is_text
    if (last_token == 0) is_directive = source_text%c(token(t)%place) == '!'
    if (last_token > 0) then
      if (line_length > line_limit .and. .not. is_symbol(t, ',', ' ')) then
        call put_text(b, ' &')
        call put_byte_to(b, 10)
        if (is_directive) call put_text(b, '!$omp& ')
        if (.not. is_directive) call put_text(b, '  ')
        line_length = 2
      else if (needs_blank(last_token, t)) then
        call put_text(b, ' ')
        line_length = line_length + 1
      end if
    end if
    before = b%length
    is_text = token(t)%kind == k_text .or. token(t)%kind == k_hollerith
    if (token(t)%kind == k_boz) call put_byte_to(b, ior(token(t)%value, 32))
    if (is_text .and. token(t)%suffix > 0) then
      call put_name(b, spelling, token(t)%suffix)
      call put_text(b, '_')
    end if
    i = token(t)%place
    do while (i < token(t)%place + token(t)%length)
      if (is_text .and. source_text%c(i) == '&') then
        if (ends_line(source_text, i + 1)) then
          call skip_continuation(source_text, i)
          cycle
        end if
      end if
      byte = ichar(source_text%c(i))
      if (byte >= ichar('A') .and. byte <= ichar('Z') .and. .not. is_text) byte = byte + ichar('a') - ichar('A')
      call put_byte_to(b, byte)
      i = i + 1
    end do
    if (.not. is_text .and. token(t)%suffix > 0) then
      call put_text(b, '_')
      call put_name(b, spelling, token(t)%suffix)
    end if
    line_length = line_length + b%length - before
    last_token = t
  end subroutine put_token

  function needs_blank(a, t) result(answer)          ! between two tokens of the output
    integer, intent(in) :: a, t
    logical :: answer
    answer = .true.
    if (token(a)%kind == k_symbol) then
      answer = is_wide(token(a)%value) .or. is_symbol(a, ',', ' ') .or. (is_symbol(a, ')', ' ') .and. token(t)%kind == k_name)
      if (token(t)%kind == k_symbol) answer = answer .or. is_wide(token(t)%value) .or. mod(token(a)%value, 256) == ichar('/') .or. &
        mod(token(t)%value, 256) == ichar('/')       ! operator( / ), because (/ is a bracket
    else if (token(t)%kind == k_symbol) then
      answer = is_wide(token(t)%value)
    end if
  end function needs_blank

  function is_wide(code) result(answer)
    integer, intent(in) :: code
    logical :: answer
    answer = code == symbol_code(':', ':') .or. code == symbol_code('=', '>')
  end function is_wide

end module module_interfaces
