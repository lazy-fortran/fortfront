! The syntax rules of the standard as a graph, and the parser that follows it. The rules themselves are the data in syntax_rules.f90, so there is
! no procedure for a single statement or construct here.
!
! Several ways to read something are tried in turn and the longest wins. A rule whose name ends in -stmt takes a whole statement, so the same
! procedure reads statements and constructs. Expressions and variables are read by expressions.f90.
module syntax
  use, intrinsic :: iso_fortran_env, only: int64
  use names, only: enter_name, enter_text
  use fortran_tokens, only: token, statement, statement_of, spelling, symbol_code, &
                            k_name, k_integer, k_symbol, k_dotted, k_format, k_end
  use tree, only: node, nodes, new_node, set_end, e_complex
  use expressions, only: read_expression, read_primary
  implicit none
  private
  public :: fits_alone, program_rule, open_syntax, add_part, add_rule, close_syntax, is_used, read_rule, rule_name, farthest, wanted

  integer, parameter :: g_word = 1                   ! value = name
  integer, parameter :: g_symbol = 2                 ! value = symbol_code
  integer, parameter :: g_rule = 3                   ! value = number of the rule
  integer, parameter :: g_name = 4, g_expression = 5, g_primary = 6, g_label = 7, g_format = 8, g_operator = 12, g_rest = 15
  integer, parameter :: g_labelled = 13, g_closed = 14           ! the statements up to the one with the label of the loop
  integer, parameter :: g_optional = 9, g_repeated = 10          ! value = first element inside
  integer, parameter :: g_list = 11                  ! value = the element

  integer, parameter :: r_format = 1215              ! as in syntax_rules, which uses this module
  integer, parameter :: rule_limit = 2000, element_limit = 12000
  type :: grammar_element
    integer :: kind, value
    integer :: next                                  ! element behind it, 0: none
  end type grammar_element
  type(grammar_element) :: element(element_limit)
  integer :: elements

  type :: syntax_rule
    integer :: name                                  ! 0: no such rule
    integer :: first                                 ! way to read it
    logical :: is_used                               ! by the first rule, or by one that is used
    logical :: is_statement
    logical :: has_statements                        ! a construct: its first statement decides, so the first way that fits is final
  end type syntax_rule
  type(syntax_rule) :: rule(rule_limit)
  integer, allocatable :: rule_of(:)                 ! rule with a name
  integer :: way(element_limit), next_way(element_limit), ways   ! first elements of the ways of a rule

  ! Words with which a rule can begin, as bits from 0: start_groups numbers for each rule, each with group_bits of them. Word 0 stands for
  ! everything that is no word
  integer, parameter :: group_bits = 62
  integer, allocatable :: start_word(:)              ! of a name, 0 if it begins no statement
  integer(int64), allocatable :: can_begin(:)
  logical :: can_be_empty(rule_limit), is_new
  integer :: start_groups

  integer :: chosen                                  ! language, as in syntax_rules.f90
  character(len=600) :: line                         ! a rule that takes several calls
  integer :: line_length

  integer, parameter :: program_rule = 501, end_do_stmt = 1134, continue_stmt = 1171

  integer :: farthest, wanted                        ! last token that fitted nowhere, and the element that was tried there

contains

  subroutine open_syntax(language)
    integer, intent(in) :: language
    integer :: i
    chosen = language
    elements = 0
    ways = 0
    line_length = 0
    if (allocated(rule_of)) deallocate (rule_of, start_word, can_begin)        ! of another language
    allocate (rule_of(20000))
    do i = 1, size(rule_of)
      rule_of(i) = 0
    end do
    do i = 1, rule_limit
      rule(i)%name = 0
      rule(i)%first = 0
      rule(i)%is_used = .false.
      rule(i)%is_statement = .false.
      rule(i)%has_statements = .false.
    end do
  end subroutine open_syntax

  ! ------ Reading the rules: 'end-do-stmt = END DO [ do-construct-name ]'

  subroutine add_part(text)
    character(len=*), intent(in) :: text
    line(line_length + 1:line_length + len(text)) = text
    line_length = line_length + len(text)
  end subroutine add_part

  subroutine add_rule(number, languages, text)       ! the last part of a rule or all of it, and the languages that have it
    integer, intent(in) :: number, languages
    character(len=*), intent(in) :: text
    call add_part(text)
    if (iand(languages, chosen) /= 0) call read_whole_rule(number, line(1:line_length))
    line_length = 0
  end subroutine add_rule

  subroutine read_whole_rule(number, text)
    integer, intent(in) :: number
    character(len=*), intent(in) :: text
    integer :: at, last, name, w, before
    at = index(text, ' = ')
    call enter_text(spelling, text(1:at - 1), name)
    if (rule(number)%name == 0) then
      rule(number)%name = name
      rule_of(name) = number
      rule(number)%is_statement = ends_with(text(1:at - 1), '-stmt') .and. .not. ends_with(text, '-stmt')
      if (ends_with(text(1:at - 1), '-stmt') .and. index(text(at + 3:len(text)), ' ') > 0) rule(number)%is_statement = .true.
    end if
    ways = ways + 1
    w = ways
    next_way(w) = 0
    if (rule(number)%first == 0) then
      rule(number)%first = w
    else
      before = rule(number)%first
      do while (next_way(before) /= 0)
        before = next_way(before)
      end do
      next_way(before) = w
    end if
    at = at + 3
    call read_sequence(text, at, way(w), last)
  end subroutine read_whole_rule

  function ends_with(text, ending) result(r)
    character(len=*), intent(in) :: text, ending
    logical :: r
    integer :: i
    r = len(text) >= len(ending)
    if (.not. r) return
    do i = 1, len(ending)
      if (text(len(text) - len(ending) + i:len(text) - len(ending) + i) /= ending(i:i)) r = .false.
    end do
  end function ends_with

  recursive subroutine read_sequence(text, at, first, last)      ! up to ] or the end
    character(len=*), intent(in) :: text
    integer, intent(inout) :: at
    integer, intent(out) :: first, last
    integer :: behind, e, inner, inner_last
    first = 0
    last = 0
    do while (at <= len(text))
      if (text(at:at) == ' ') then
        at = at + 1
        cycle
      end if
      behind = at
      do while (behind <= len(text))
        if (text(behind:behind) == ' ') exit
        behind = behind + 1
      end do
      if (text(at:at) == ']') then
        at = behind
        return
      else if (text(at:at) == '[') then
        at = behind
        call read_sequence(text, at, inner, inner_last)
        call new_element(g_optional, inner, e)
      else if (behind - at == 3 .and. text(at:at) == '.') then   ! ...
        element(last)%kind = g_repeated
        at = behind
        cycle
      else
        call read_term(text(at:behind - 1), e)
        at = behind
      end if
      if (last == 0) then
        first = e
      else
        element(last)%next = e
      end if
      last = e
    end do
  end subroutine read_sequence

  subroutine new_element(kind, value, e)
    integer, intent(in) :: kind, value
    integer, intent(out) :: e
    elements = elements + 1
    e = elements
    element(e)%kind = kind
    element(e)%value = value
    element(e)%next = 0
  end subroutine new_element

  recursive subroutine read_term(text, e)
    character(len=*), intent(in) :: text
    integer, intent(out) :: e
    character(len=1) :: lower(40)
    integer :: i, n, inner
    if (text(1:1) >= 'A' .and. text(1:1) <= 'Z') then
      do i = 1, len(text)
        lower(i) = text(i:i)
        if (lower(i) >= 'A' .and. lower(i) <= 'Z') lower(i) = achar(ichar(lower(i)) + 32)
      end do
      call enter_name(spelling, lower(1:len(text)), n)
      call new_element(g_word, n, e)
    else if (len(text) <= 2 .and. (text(1:1) < 'a' .or. text(1:1) > 'z')) then
      if (len(text) == 1) call new_element(g_symbol, symbol_code(text(1:1), ' '), e)
      if (len(text) == 2) call new_element(g_symbol, symbol_code(text(1:1), text(2:2)), e)
    else if (index(text, 'scalar-') == 1) then
      call read_term(text(8:len(text)), e)
    else if (ends_with(text, '-list')) then
      call read_term(text(1:len(text) - 5), inner)
      call new_element(g_list, inner, e)
    else if (ends_with(text, '-name') .or. text == 'name') then
      call new_element(g_name, 0, e)
    else if (ends_with(text, 'expr')) then
      call new_element(g_expression, 0, e)
    else if (ends_with(text, 'variable') .or. ends_with(text, 'constant')) then
      call new_element(g_primary, 0, e)
    else if (ends_with(text, 'label')) then
      call new_element(g_label, 0, e)
    else if (text == 'labelled-block') then
      call new_element(g_labelled, 0, e)
    else if (text == 'closed-block') then
      call new_element(g_closed, 0, e)
    else if (text == 'rest-of-statement') then
      call new_element(g_rest, 0, e)
    else if (text == 'operator-symbol') then
      call new_element(g_operator, 0, e)
    else if (ends_with(text, 'format-specification')) then
      call new_element(g_format, 0, e)
    else
      call enter_text(spelling, text, n)             ! the number of the rule is looked up in close_syntax
      call new_element(g_rule, n, e)
    end if
  end subroutine read_term

  ! ------ What a rule can begin with

  subroutine close_syntax()
    integer :: e, r, i, words
    call use_rule(program_rule)
    call use_rule(end_do_stmt)                       ! read_labelled reads it
    allocate (start_word(spelling%count + 100))
    do i = 1, size(start_word)
      start_word(i) = 0
    end do
    words = 0
    do e = 1, elements
      if (element(e)%kind == g_word) then
        if (start_word(element(e)%value) == 0) then
          words = words + 1
          start_word(element(e)%value) = words
        end if
      end if
    end do
    start_groups = words/group_bits + 1
    allocate (can_begin(rule_limit*start_groups))
    do i = 1, size(can_begin)
      can_begin(i) = 0
    end do
    do r = 1, rule_limit
      can_be_empty(r) = .false.
    end do
    is_new = .true.
    do while (is_new)                                ! rules contain each other, so this is repeated until nothing changes
      is_new = .false.
      do r = 1, rule_limit
        if (rule(r)%is_used) call find_beginnings(r)
      end do
    end do
  end subroutine close_syntax

  recursive subroutine use_rule(r)
    integer, intent(in) :: r
    integer :: w
    if (rule(r)%is_used) return
    rule(r)%is_used = .true.
    w = rule(r)%first
    do while (w /= 0)
      call use_sequence(way(w))
      w = next_way(w)
    end do
  end subroutine use_rule

  recursive subroutine use_sequence(first)           ! names of rules become their numbers
    integer, intent(in) :: first
    integer :: e, r
    e = first
    do while (e /= 0)
      select case (element(e)%kind)
      case (g_optional, g_repeated, g_list)
        call use_sequence(element(e)%value)
      case (g_rule)
        r = rule_of(element(e)%value)
        if (r == 0) call unknown_rule(element(e)%value)
        element(e)%value = r
        call use_rule(r)
      end select
      e = element(e)%next
    end do
  end subroutine use_sequence

  function is_used(r) result(answer)
    integer, intent(in) :: r
    logical :: answer
    answer = rule(r)%is_used
  end function is_used

  subroutine unknown_rule(name)
    integer, intent(in) :: name
    external :: put_error_byte
    integer :: i
    do i = spelling%first(name), spelling%first(name + 1) - 1
      call put_error_byte(ichar(spelling%text%c(i)))
    end do
    call put_error_byte(10)
    stop 1
  end subroutine unknown_rule

  subroutine find_beginnings(r)
    integer, intent(in) :: r
    integer :: w
    logical :: is_empty
    w = rule(r)%first
    do while (w /= 0)
      call add_beginnings(r, way(w), is_empty)
      if (is_empty .and. .not. can_be_empty(r)) is_new = .true.
      if (is_empty) can_be_empty(r) = .true.
      w = next_way(w)
    end do
  end subroutine find_beginnings

  recursive subroutine add_beginnings(r, first, is_empty)
    integer, intent(in) :: r, first
    logical, intent(out) :: is_empty                 ! nothing in the sequence needs a token
    integer :: e, i, other
    logical :: inner
    is_empty = .false.
    e = first
    if (e /= 0) then
      if (element(e)%kind == g_optional) then        ! NAME : in front of a statement, see may_begin
        if (is_construct_name(element(e)%value)) e = element(e)%next
      end if
    end if
    do while (e /= 0)
      inner = .false.
      select case (element(e)%kind)
      case (g_word)
        call add_beginning(r, start_word(element(e)%value))
      case (g_rule)
        other = element(e)%value
        if ((rule(other)%is_statement .or. rule(other)%has_statements) .and. .not. rule(r)%has_statements) then
          rule(r)%has_statements = .true.
          is_new = .true.
        end if
        do i = 1, start_groups
          call add_group(r, i, can_begin((other - 1)*start_groups + i))
        end do
        inner = can_be_empty(other)
      case (g_optional, g_repeated)
        call add_beginnings(r, element(e)%value, inner)
        inner = .true.
      case (g_list)
        call add_beginnings(r, element(e)%value, inner)
      case default
        call add_beginning(r, 0)
      end select
      if (.not. inner) return
      e = element(e)%next
    end do
    is_empty = .true.
  end subroutine add_beginnings

  subroutine add_beginning(r, word)
    integer, intent(in) :: r, word
    call add_group(r, word/group_bits + 1, ishft(1_int64, mod(word, group_bits)))
  end subroutine add_beginning

  subroutine add_group(r, group, bits)
    integer, intent(in) :: r, group
    integer(int64), intent(in) :: bits
    integer :: place
    integer(int64) :: old
    place = (r - 1)*start_groups + group
    old = can_begin(place)
    can_begin(place) = ior(old, bits)
    if (can_begin(place) /= old) is_new = .true.
  end subroutine add_group

  function begins_with(r, word) result(answer)
    integer, intent(in) :: r, word
    logical :: answer
    answer = iand(ishft(can_begin((r - 1)*start_groups + word/group_bits + 1), -mod(word, group_bits)), 1_int64) /= 0
  end function begins_with

  function is_construct_name(first) result(r)
    integer, intent(in) :: first
    logical :: r
    r = .false.
    if (first == 0) return
    if (element(first)%kind /= g_name .or. element(first)%next == 0) return
    r = element(element(first)%next)%value == symbol_code(':', ' ')
  end function is_construct_name

  function may_begin(r, at) result(answer)
    integer, intent(in) :: r, at
    logical :: answer
    integer :: t, n
    answer = begins_with(r, 0) .or. can_be_empty(r)
    if (answer) return
    t = at
    if (token(t)%kind /= k_name) return
    n = token(t)%value
    if (n < size(start_word)) answer = begins_with(r, start_word(n))
    if (answer) return
    if (token(t + 1)%kind == k_symbol .and. token(t + 1)%value == symbol_code(':', ' ') .and. token(t + 2)%kind == k_name) then
      n = token(t + 2)%value
      if (n < size(start_word)) answer = begins_with(r, start_word(n))
    end if
  end function may_begin

  ! ------ Reading a program

  subroutine miss(at, e)
    integer, intent(in) :: at, e
    if (at <= farthest) return
    farthest = at
    wanted = e
  end subroutine miss

  recursive subroutine read_rule(r, at, behind)      ! behind = 0: does not fit
    integer, intent(in) :: r, at
    integer, intent(out) :: behind
    integer :: w, n, best, start, next, length
    behind = 0
    if (.not. may_begin(r, at)) return
    call new_node(r, at, n)
    start = nodes
    best = 0
    length = 0
    w = rule(r)%first
    do while (w /= 0)
      call read_sequence_at(way(w), at, n, next)
      if (next > 0 .and. rule(r)%is_statement) then
        if (token(next)%kind == k_end) then
          next = next + 1
        else if (next == at .or. token(max(next - 1, 1))%kind /= k_end) then       ! in if (a) STATEMENT the inner one took the end
          call miss(next, 0)
          next = 0
        end if
      end if
      if (next > length) then
        length = next
        best = w
        if (rule(r)%is_statement .or. rule(r)%has_statements .or. next_way(w) == 0) exit
      end if
      nodes = start
      node(n)%child = 0
      node(n)%last = 0
      w = next_way(w)
    end do
    if (best == 0) then
      nodes = start - 1
      return
    end if
    behind = length
    if (w == 0) call read_sequence_at(way(best), at, n, next)    ! the longest one was not the last one that was tried
    call set_end(n, behind)
    if (names_a_rule(way(best))) node(n) = node(node(n)%child)
  end subroutine read_rule

  function names_a_rule(e) result(answer)            ! and nothing else: action-stmt = call-stmt. It leaves no node of its own
    integer, intent(in) :: e
    logical :: answer
    answer = .false.
    if (e > 0) answer = element(e)%kind == g_rule .and. element(e)%next == 0
  end function names_a_rule

  recursive subroutine read_sequence_at(first, at, parent, behind)
    integer, intent(in) :: first, at, parent
    integer, intent(out) :: behind
    integer :: e, here, next, saved_nodes, saved_last
    e = first
    here = at
    do while (e /= 0)
      select case (element(e)%kind)
      case (g_optional, g_repeated)
        do
          saved_nodes = nodes
          saved_last = node(parent)%last
          call read_sequence_at(element(e)%value, here, parent, next)
          if (next <= here) then
            call forget(parent, saved_nodes, saved_last)
            exit
          end if
          here = next
          if (element(e)%kind == g_optional) exit
        end do
      case (g_list)
        call read_element(element(e)%value, here, parent, next)
        if (next == 0) then
          behind = 0
          return
        end if
        here = next
        do while (token(here)%kind == k_symbol .and. token(here)%value == symbol_code(',', ' '))
          saved_nodes = nodes
          saved_last = node(parent)%last
          call read_element(element(e)%value, here + 1, parent, next)
          if (next == 0) exit
          if (token(next)%kind == k_symbol .and. token(next)%value == symbol_code('=', ' ')) then
            call forget(parent, saved_nodes, saved_last)         ! allocate (a, stat = i): the list ends in front of it
            exit
          end if
          here = next
        end do
      case default
        call read_element(e, here, parent, next)
        if (next == 0) then
          behind = 0
          return
        end if
        here = next
      end select
      e = element(e)%next
    end do
    behind = here
  end subroutine read_sequence_at

  subroutine forget(parent, count, last)             ! the parts read since then
    integer, intent(in) :: parent, count, last
    nodes = count
    node(parent)%last = last
    if (last == 0) then
      node(parent)%child = 0
    else
      node(last)%next = 0
    end if
  end subroutine forget

  recursive subroutine read_element(e, at, parent, behind)
    integer, intent(in) :: e, at, parent
    integer, intent(out) :: behind
    integer :: child
    behind = 0
    child = nodes + 1
    select case (element(e)%kind)
    case (g_word)
      if (token(at)%kind == k_name .and. token(at)%value == element(e)%value) behind = at + 1
      child = 0
    case (g_symbol)
      if (token(at)%kind == k_symbol .and. token(at)%value == element(e)%value) behind = at + 1
      child = 0
    case (g_name)
      if (token(at)%kind == k_name) then
        call new_node(0, at, child)
        behind = at + 1
      end if
    case (g_label)
      if (token(at)%kind == k_integer) then
        call new_node(0, at, child)
        behind = at + 1
      end if
    case (g_format)
      if (token(at)%kind == k_format) then
        call new_node(0, at, child)
        behind = at + 1
      end if
    case (g_operator)
      if (token(at)%kind == k_symbol .or. token(at)%kind == k_dotted) then
        call new_node(0, at, child)
        behind = at + 1
      end if
    case (g_rest)
      child = 0
      behind = at
      do while (token(behind)%kind /= k_end)
        behind = behind + 1
      end do
    case (g_labelled)
      child = 0
      call read_labelled(at, parent, .false., behind)
    case (g_closed)
      child = 0
      call read_labelled(at, parent, .true., behind)
    case (g_expression)
      call read_expression(at, behind)
    case (g_primary)
      call read_primary(at, behind)
    case (g_rule)
      call read_rule(element(e)%value, at, behind)
      if (element(e)%value == r_format .and. behind > 0) then    ! read (5, 'x'), a: these are no complex number
        if (node(child)%kind == e_complex) behind = 0
        if (node(child)%child > 0) then
          if (node(node(child)%child)%kind == e_complex) behind = 0
        end if
      end if
    end select
    if (behind == 0) then
      call miss(at, e)
    else if (child > 0) then
      if (node(parent)%last == 0) then
        node(parent)%child = child
      else
        node(node(parent)%last)%next = child
      end if
      node(parent)%last = child
    end if
  end subroutine read_element

  ! The statements of a loop up to the one with its label, which is END DO or CONTINUE if the loop is closed
  recursive subroutine read_labelled(at, parent, is_closed, behind)
    integer, intent(in) :: at, parent
    logical, intent(in) :: is_closed
    integer, intent(out) :: behind
    integer, parameter :: execution_part_construct = 510
    integer :: label, child, next
    label = node(node(parent)%child)%child
    do while (token(node(label)%token)%kind /= k_integer)
      label = node(label)%next
    end do
    behind = at
    do
      child = nodes + 1
      call read_rule(execution_part_construct, behind, next)
      if (next == 0) call read_rule(end_do_stmt, behind, next)
      if (next == 0) then
        behind = 0
        return
      end if
      node(node(parent)%last)%next = child
      node(parent)%last = child
      behind = next
      if (has_label(statement_of(next - 1), node(label)%token)) then
        if (is_closed .and. node(child)%kind /= end_do_stmt .and. node(child)%kind /= continue_stmt) behind = 0
        if (ends_construct(statement_of(next - 1)) .and. node(child)%kind /= end_do_stmt) behind = 0
        return
      end if
    end do
  end subroutine read_labelled

  function ends_construct(s) result(answer)          ! 10 end if: no statement of the loop outside the construct
    integer, intent(in) :: s
    logical :: answer
    integer :: w_end, w_endif, w_do, first
    call enter_text(spelling, 'end', w_end)
    call enter_text(spelling, 'endif', w_endif)
    call enter_text(spelling, 'do', w_do)
    first = statement(s)%first
    answer = token(first)%value == w_endif .or. token(first)%value == w_end .and. token(first + 1)%value /= w_do
  end function ends_construct

  function has_label(s, t) result(r)                 ! the same as the digits of token t, without zeros in front
    integer, intent(in) :: s, t
    logical :: r
    r = .false.
    if (statement(s)%label == 0) return
    r = statement(s)%label == token(t)%value
  end function has_label

  subroutine fits_alone(first, fits)                 ! whether a statement is right, but not possible at its place
    integer, intent(in) :: first
    logical, intent(out) :: fits
    integer :: r, behind, saved, place, wish
    fits = .false.
    saved = nodes
    place = farthest
    wish = wanted
    do r = 1, rule_limit
      if (rule(r)%is_used .and. rule(r)%is_statement .and. .not. fits) then
        call read_rule(r, first, behind)
        if (behind > 0) fits = token(behind - 1)%kind == k_end
        nodes = saved
      end if
    end do
    farthest = place
    wanted = wish
  end subroutine fits_alone

  function rule_name(r) result(name)                 ! 0 if there is none
    integer, intent(in) :: r
    integer :: name
    name = 0
    if (r > 0) name = rule(r)%name
  end function rule_name

end module syntax
