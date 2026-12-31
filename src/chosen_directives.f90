! Directives of OpenMP that are settled before the syntax is read: metadirective becomes one of its directives, and those without
! any effect are left out. ffc translates for one device, the host, so all but the conditions of the user are known.
module chosen_directives
  use names, only: enter_text
  use fortran_tokens, only: source_token, token, tokens, statement, statements, spelling, symbol_code, put_token, begin_statement, &
                            remove_tokens, k_name, k_integer, k_symbol, k_dotted, k_end
  use messages, only: reject
  implicit none
  private
  public :: choose_directives, is_choice_with_teams

  integer, parameter :: candidate_limit = 20, context_limit = 60
  type :: candidate_record
    integer :: first, last                           ! tokens of the directive, first > last: none
    integer :: condition, condition_end              ! that only the running program knows
    integer :: score
  end type candidate_record

  type(source_token), allocatable :: old(:)
  integer, allocatable :: first(:), label(:)         ! of the statements. An entry behind the last one is their end
  integer :: old_statements
  integer, parameter :: choice_limit = 1000
  integer :: choice(choice_limit), choices = 0       ! tokens of the directives in the place of a metadirective that also offers teams
  logical :: offers_teams = .false.                  ! the metadirective that was read last
  integer, parameter :: copy_limit = 60, new_limit = 2000
  integer :: new_copy(new_limit), new_label(new_limit), new_value(new_limit), new_labels = 0, last_label = 99999
  integer :: copy_from(copy_limit), copy_to(copy_limit), copy_number(copy_limit), copies = 0, last_copy = 0   ! being written
  integer :: w_goto, w_go, w_to, w_print, w_read, w_write, w_fmt, w_err, w_eor
  integer :: context(context_limit), depth = 0       ! names of the constructs around the statement, of those that have an end
  integer, parameter :: word_count = 25
  integer :: part_word(word_count)                   ! what names of directives with statements consist of
  integer :: w_declaration
  integer :: w_directive, w_metadirective, w_begin, w_end, w_when, w_default, w_otherwise, w_nothing, w_allocate, w_error, &
             w_severity, w_warning, w_at, w_execution, w_do, w_enddo, w_if, w_then, w_else, w_true, w_false, w_construct, &
             w_device, w_target_device, w_implementation, w_user, w_condition, w_kind, w_arch, w_isa, w_vendor, w_score, &
             w_host, w_any, w_cpu, w_x86_64, w_x86, w_sse, w_sse2, w_gnu, w_extension, w_requires, w_device_num, &
             w_dispatch, w_nocontext, w_novariants, w_parallel, w_for, w_use, w_import, w_implicit, w_teams
  integer :: open_paren, close_paren, open_brace, close_brace, comma, colon, equals

contains

  function is_choice_with_teams(t) result(answer)    ! t: token of a directive
    integer, intent(in) :: t
    logical :: answer
    integer :: i
    answer = .false.
    do i = 1, choices
      if (choice(i) == t) answer = .true.
    end do
  end function is_choice_with_teams

  !> From this token and statement on
  subroutine choose_directives(start, start_statement)
    integer, intent(in) :: start, start_statement
    integer :: i, k, last
    logical :: is_needed
    call enter_words()
    is_needed = .false.
    do k = start_statement, statements
      i = statement(k)%first
      if (k > start_statement .and. token(i)%kind == k_name) then
        if (token(i)%value == w_use .or. token(i)%value == w_import .or. token(i)%value == w_implicit) then
          i = statement(k - 1)%first
          if (token(i)%kind == k_name .and. token(i)%value == w_declaration) is_needed = .true.
          cycle
        end if
      end if
      if (token(i)%kind /= k_name .or. token(i)%value /= w_directive .or. i + 2 > tokens) cycle
      if (token(i + 1)%value == w_metadirective .or. token(i + 2)%value == w_metadirective .or. &
          token(i + 1)%value == w_nothing .or. token(i + 1)%value == w_allocate .or. token(i + 1)%value == w_error .or. &
          token(i + 1)%value == w_dispatch) &
        is_needed = .true.
    end do
    if (.not. is_needed) return
    last = tokens
    old_statements = statements - start_statement + 1
    allocate (old(last - start + 1), first(old_statements + 1), label(old_statements))
    do i = start, last
      old(i - start + 1) = token(i)
    end do
    do k = 1, old_statements
      first(k) = statement(start_statement + k - 1)%first - start + 1
      label(k) = statement(start_statement + k - 1)%label
    end do
    first(old_statements + 1) = last - start + 2
    call remove_tokens(start - 1, start_statement - 1)
    depth = 0
    copies = 0
    last_copy = 0
    new_labels = 0
    last_label = 99999
    call write_statements(1, old_statements)
    deallocate (old, first, label)
  end subroutine choose_directives

  subroutine enter_words()
    character(len=11), parameter :: words(word_count) = ['parallel   ', 'do         ', 'simd       ', 'target     ', &
      'teams      ', 'distribute ', 'loop       ', 'sections   ', 'section    ', 'single     ', 'master     ', 'masked     ', &
      'task       ', 'taskloop   ', 'taskgroup  ', 'critical   ', 'workshare  ', 'scope      ', 'data       ', 'atomic     ', &
      'ordered    ', 'dispatch   ', 'assume     ', 'allocators ', 'tile       ']
    integer :: i, n
    do i = 1, word_count
      n = 11
      do while (words(i)(n:n) == ' ')
        n = n - 1
      end do
      call enter_text(spelling, words(i)(1:n), part_word(i))
    end do
    call enter_text(spelling, 'omp$directive', w_directive)
    call enter_text(spelling, 'omp$declaration', w_declaration)
    call enter_text(spelling, 'metadirective', w_metadirective)
    call enter_text(spelling, 'begin', w_begin)
    call enter_text(spelling, 'dispatch', w_dispatch)
    call enter_text(spelling, 'nocontext', w_nocontext)
    call enter_text(spelling, 'novariants', w_novariants)
    call enter_text(spelling, 'end', w_end)
    call enter_text(spelling, 'when', w_when)
    call enter_text(spelling, 'default', w_default)
    call enter_text(spelling, 'otherwise', w_otherwise)
    call enter_text(spelling, 'nothing', w_nothing)
    call enter_text(spelling, 'allocate', w_allocate)
    call enter_text(spelling, 'error', w_error)
    call enter_text(spelling, 'use', w_use)
    call enter_text(spelling, 'import', w_import)
    call enter_text(spelling, 'implicit', w_implicit)
    call enter_text(spelling, 'teams', w_teams)
    call enter_text(spelling, 'severity', w_severity)
    call enter_text(spelling, 'warning', w_warning)
    call enter_text(spelling, 'at', w_at)
    call enter_text(spelling, 'execution', w_execution)
    call enter_text(spelling, 'do', w_do)
    call enter_text(spelling, 'enddo', w_enddo)
    call enter_text(spelling, 'goto', w_goto)
    call enter_text(spelling, 'go', w_go)
    call enter_text(spelling, 'to', w_to)
    call enter_text(spelling, 'print', w_print)
    call enter_text(spelling, 'read', w_read)
    call enter_text(spelling, 'write', w_write)
    call enter_text(spelling, 'fmt', w_fmt)
    call enter_text(spelling, 'err', w_err)
    call enter_text(spelling, 'eor', w_eor)
    call enter_text(spelling, 'if', w_if)
    call enter_text(spelling, 'then', w_then)
    call enter_text(spelling, 'else', w_else)
    call enter_text(spelling, 'true', w_true)
    call enter_text(spelling, 'false', w_false)
    call enter_text(spelling, 'construct', w_construct)
    call enter_text(spelling, 'device', w_device)
    call enter_text(spelling, 'target_device', w_target_device)
    call enter_text(spelling, 'implementation', w_implementation)
    call enter_text(spelling, 'user', w_user)
    call enter_text(spelling, 'condition', w_condition)
    call enter_text(spelling, 'kind', w_kind)
    call enter_text(spelling, 'arch', w_arch)
    call enter_text(spelling, 'isa', w_isa)
    call enter_text(spelling, 'vendor', w_vendor)
    call enter_text(spelling, 'score', w_score)
    call enter_text(spelling, 'host', w_host)
    call enter_text(spelling, 'any', w_any)
    call enter_text(spelling, 'cpu', w_cpu)
    call enter_text(spelling, 'x86_64', w_x86_64)
    call enter_text(spelling, 'x86', w_x86)
    call enter_text(spelling, 'sse', w_sse)
    call enter_text(spelling, 'sse2', w_sse2)
    call enter_text(spelling, 'gnu', w_gnu)
    call enter_text(spelling, 'extension', w_extension)
    call enter_text(spelling, 'requires', w_requires)
    call enter_text(spelling, 'device_num', w_device_num)
    call enter_text(spelling, 'parallel', w_parallel)
    call enter_text(spelling, 'for', w_for)
    open_paren = symbol_code('(', ' ')
    close_paren = symbol_code(')', ' ')
    open_brace = symbol_code('{', '{')
    close_brace = symbol_code('}', '}')
    comma = symbol_code(',', ' ')
    colon = symbol_code(':', ' ')
    equals = symbol_code('=', ' ')
  end subroutine enter_words

  function is_word(t, word) result(answer)
    integer, intent(in) :: t, word
    logical :: answer
    answer = t <= size(old)
    if (answer) answer = old(t)%kind == k_name .and. old(t)%value == word
  end function is_word

  function is_symbol(t, code) result(answer)
    integer, intent(in) :: t, code
    logical :: answer
    answer = t <= size(old)
    if (answer) answer = old(t)%kind == k_symbol .and. old(t)%value == code
  end function is_symbol

  function is_directive(k) result(answer)
    integer, intent(in) :: k
    logical :: answer
    answer = k <= old_statements
    if (answer) answer = is_word(first(k), w_directive)
  end function is_directive

  function is_part(name) result(answer)
    integer, intent(in) :: name
    logical :: answer
    integer :: i
    answer = .false.
    do i = 1, word_count
      if (part_word(i) == name) answer = .true.
    end do
  end function is_part

  !> The token behind the ) or } that belongs to the bracket at t
  function behind_bracket(t) result(r)
    integer, intent(in) :: t
    integer :: r, level
    level = 0
    r = t
    do while (r < size(old))
      if (old(r)%kind == k_end) return
      if (is_symbol(r, open_paren) .or. is_symbol(r, open_brace)) level = level + 1
      if (is_symbol(r, close_paren) .or. is_symbol(r, close_brace)) level = level - 1
      r = r + 1
      if (level == 0) return
    end do
  end function behind_bracket

  subroutine reject_old(t, reason)
    integer, intent(in) :: t
    character(len=*), intent(in) :: reason
    call begin_statement(0)
    call put_token(old(t))
    call reject(tokens, reason)
  end subroutine reject_old

  ! ------ Statements

  recursive subroutine write_statements(from, to)
    integer, intent(in) :: from, to
    integer :: k, t, last, behind
    k = from
    do while (k <= to)
      if (is_word(first(k), w_declaration)) then
        call write_declarations(k, to)
        cycle
      end if
      if (.not. is_directive(k)) then
        call copy_statement(k, 0)
        k = k + 1
        cycle
      end if
      t = first(k) + 1
      if (is_word(t, w_metadirective)) then
        call check_loop_behind(k)
        call write_choice(k, t + 1, k + 1, k, behind)
        k = behind
        cycle
      else if (is_word(t, w_begin) .and. is_word(t + 1, w_metadirective)) then
        last = end_of(k, to)
        call write_choice(k, t + 2, k + 1, last - 1, behind)
        k = last + 1
        cycle
      else if (is_word(t, w_end) .and. is_word(t + 1, w_metadirective)) then
        call reject_old(t, 'an end without its beginning')
      end if
      if (is_word(t, w_dispatch) .and. k < to) then
        call write_dispatch(k)
        k = k + 2
        cycle
      end if
      if (is_declaration(k)) then
        call copy_statement(k, w_declaration)
      else if (.not. is_without_effect(k)) then
        call copy_statement(k, 0)
      end if
      call note_construct(t)
      k = k + 1
    end do
  end subroutine write_statements

  !> declare simd (f) can stand in front of use, import and implicit. It comes behind them
  subroutine write_declarations(k, to)
    integer, intent(inout) :: k
    integer, intent(in) :: to
    integer :: i, behind
    behind = k
    do while (behind <= to)
      if (.not. is_word(first(behind), w_declaration) .and. .not. is_first_part(behind)) exit
      behind = behind + 1
    end do
    do i = k, behind - 1
      if (is_first_part(i)) call copy_statement(i, 0)
    end do
    do i = k, behind - 1
      if (.not. is_first_part(i)) call copy_statement(i, 0)
    end do
    k = behind
  end subroutine write_declarations

  !> dispatch nocontext (a) novariants (b) in front of a statement: if (b) then, else if (a) then, else, each with the statement
  subroutine write_dispatch(k)
    integer, intent(in) :: k
    type(candidate_record) :: without, plain
    integer :: t
    logical :: is_next
    without%condition = 0
    plain%condition = 0
    t = first(k) + 2
    do while (t < first(k + 1) - 1)
      if (is_symbol(t + 1, open_paren)) then
        if (is_word(t, w_novariants)) then
          without%condition = t + 2
          without%condition_end = behind_bracket(t + 1) - 2
        else if (is_word(t, w_nocontext)) then
          plain%condition = t + 2
          plain%condition_end = behind_bracket(t + 1) - 2
        end if
        t = behind_bracket(t + 1)
      else
        t = t + 1
      end if
    end do
    is_next = .false.
    if (without%condition > 0) then
      call open_condition(k, without, .false.)
      call begin_statement(0)
      call put_name(w_directive, first(k))
      call put_name(w_dispatch, first(k))
      call put_name(w_novariants, first(k))
      call put_end(first(k))
      call copy_statement(k + 1, 0)
      is_next = .true.
    end if
    if (plain%condition > 0) then
      call open_condition(k, plain, is_next)
      call copy_statement(k + 1, 0)
      is_next = .true.
    end if
    if (is_next) then
      call begin_statement(0)
      call put_name(w_else, first(k))
      call put_end(first(k))
    end if
    call copy_statement(k, 0)
    call copy_statement(k + 1, 0)
    if (.not. is_next) return
    call begin_statement(0)
    call put_name(w_end, first(k))
    call put_name(w_if, first(k))
    call put_end(first(k))
  end subroutine write_dispatch

  function is_first_part(k) result(answer)
    integer, intent(in) :: k
    logical :: answer
    integer :: t
    t = first(k)
    answer = (is_word(t, w_use) .or. is_word(t, w_import) .or. is_word(t, w_implicit)) .and. .not. is_symbol(t + 1, equals)
  end function is_first_part

  subroutine copy_statement(k, word)                 ! word: instead of the first one, 0: none
    integer, intent(in) :: k, word
    integer :: t
    type(source_token) :: new
    call begin_statement(label_in_copy((label(k))))
    do t = first(k), first(k + 1) - 1
      new = old(t)
      if (copies > 0 .and. new%kind == k_integer) then
        if (is_label(first(k), t)) new%value = label_in_copy((new%value))
      end if
      if (t == first(k) .and. word > 0) new%value = word
      call put_token(new)
    end do
  end subroutine copy_statement

  !> Statements that are written several times have other labels each time
  function label_in_copy(l) result(r)
    integer, intent(in) :: l
    integer :: r, i, k
    r = l
    if (l == 0) return
    do i = copies, 1, -1
      do k = copy_from(i), copy_to(i)
        if (label(k) == l) then
          call find_label(copy_number(i), l, r)
          return
        end if
      end do
    end do
  end function label_in_copy

  subroutine find_label(number, l, r)                ! of this copy: one that the program does not have, the same one each time
    integer, intent(in) :: number, l
    integer, intent(out) :: r
    integer :: i
    logical :: is_used
    do i = new_labels, 1, -1
      if (new_copy(i) == number .and. new_label(i) == l) then
        r = new_value(i)
        return
      end if
    end do
    if (new_labels == new_limit) call reject_old(1, 'too many labels in metadirectives')
    is_used = .true.
    do while (is_used)
      is_used = .false.
      do i = 1, old_statements
        if (label(i) == last_label) is_used = .true.
      end do
      if (is_used) last_label = last_label - 1
    end do
    new_labels = new_labels + 1
    new_copy(new_labels) = number
    new_label(new_labels) = l
    new_value(new_labels) = last_label
    r = last_label
    last_label = last_label - 1
  end subroutine find_label

  function is_label(start, t) result(answer)         ! do 10, goto 10, (10, 20) of goto, print 10, write (*, 10), end=10
    integer, intent(in) :: start, t
    logical :: answer
    integer :: i
    logical :: is_transfer
    answer = .false.
    if (t == start) return
    answer = is_word(t - 1, w_do) .or. is_word(t - 1, w_goto) .or. is_word(t - 1, w_print) .or. &
             is_word(t - 1, w_read)
    if (t > start + 1) then
      if (is_word(t - 1, w_to) .and. is_word(t - 2, w_go)) answer = .true.
      if (is_symbol(t - 1, equals)) answer = is_word(t - 2, w_fmt) .or. is_word(t - 2, w_err) .or. &
                                             is_word(t - 2, w_eor) .or. is_word(t - 2, w_end)
    end if
    if (answer) return
    is_transfer = .false.
    do i = start, t - 1
      if (is_symbol(i, open_paren) .and. i > start) then
        if (is_word(i - 1, w_read) .or. is_word(i - 1, w_write)) then
          is_transfer = behind_bracket(i) > t
          if (is_transfer) answer = is_symbol(t - 1, comma) .and. (is_symbol(t + 1, comma) .or. is_symbol(t + 1, close_paren))
          return
        end if
        if (is_word(i - 1, w_goto) .or. is_word(i - 1, w_to)) then
          answer = behind_bracket(i) > t
          return
        end if
      end if
    end do
  end function is_label

  subroutine find_other_end(k, to)                   ! end parallel instead of end metadirective
    integer, intent(in) :: k, to
    integer :: e, level, t
    level = 0
    do e = k + 1, to
      if (.not. is_directive(e)) cycle
      t = first(e) + 1
      if (is_word(t, w_end)) then
        if (level == 0) call reject_old(t, 'needs end metadirective')
        level = level - 1
      else if (is_part(old(t)%value) .and. .not. has_loop(t)) then
        level = level + 1
      end if
    end do
  end subroutine find_other_end

  function end_of(k, to) result(e)                   ! the statement end metadirective
    integer, intent(in) :: k, to
    integer :: e, level
    level = 1
    e = k
    do while (level > 0)
      e = e + 1
      if (e > to) then
        call find_other_end(k, to)
        call reject_old(first(k), 'no end of the directive')
      end if
      if (.not. is_directive(e)) cycle
      if (.not. is_word(first(e) + 2, w_metadirective)) cycle
      if (is_word(first(e) + 1, w_begin)) level = level + 1
      if (is_word(first(e) + 1, w_end)) level = level - 1
    end do
  end function end_of

  !> allocate (a, b) without the statement allocate behind it
  function is_declaration(k) result(answer)
    integer, intent(in) :: k
    logical :: answer
    integer :: i
    answer = .false.
    if (.not. is_word(first(k) + 1, w_allocate) .or. k == old_statements) return
    i = k + 1
    do while (i < old_statements .and. is_directive(i))
      if (.not. is_word(first(i) + 1, w_allocate)) exit
      i = i + 1
    end do
    answer = .not. is_word(first(i), w_allocate) .and. is_symbol(first(k) + 2, open_paren)
  end function is_declaration

  !> nothing and a warning of the compiler
  function is_without_effect(k) result(answer)
    integer, intent(in) :: k
    logical :: answer
    integer :: t, i
    logical :: is_warning
    t = first(k) + 1
    answer = is_word(t, w_nothing) .and. old(t + 1)%kind == k_end
    if (.not. is_word(t, w_error)) return
    is_warning = .false.
    answer = .true.
    do i = t + 1, first(k + 1) - 1
      if (is_word(i, w_severity) .and. is_word(i + 2, w_warning)) is_warning = .true.
      if (is_word(i, w_at) .and. is_word(i + 2, w_execution)) answer = .false.
    end do
    answer = answer .and. is_warning
  end function is_without_effect

  subroutine note_construct(t)                       ! t: behind the word for a directive
    integer, intent(in) :: t
    integer :: i
    if (is_word(t, w_end)) then
      i = t + 1
      do while (old(i)%kind == k_name .and. depth > 0)
        if (.not. is_part(old(i)%value)) return
        if (is_word(i, w_do) .and. context(depth) /= w_do) return
        depth = depth - 1
        i = i + 1
      end do
      return
    end if
    if (has_loop(t)) return
    i = t
    do while (old(i)%kind == k_name .and. depth < context_limit)
      if (.not. is_part(old(i)%value)) return
      depth = depth + 1
      context(depth) = old(i)%value
      i = i + 1
    end do
  end subroutine note_construct

  function has_loop(t) result(answer)                ! a directive for the loop behind it, which needs no end
    integer, intent(in) :: t
    logical :: answer
    integer :: i
    answer = .false.
    i = t
    do while (old(i)%kind == k_name)
      if (.not. is_part(old(i)%value)) return
      if (old(i)%value == part_word(2) .or. old(i)%value == part_word(3) .or. old(i)%value == part_word(6) .or. &
          old(i)%value == part_word(7) .or. old(i)%value == part_word(14) .or. old(i)%value == part_word(25)) answer = .true.
      i = i + 1
    end do
  end function has_loop

  ! ------ The choice

  !> t: the first clause. The body has the statements from body to body_end, none if the metadirective has no end of its own.
  !> behind: the next statement
  !> Every variant has to fit to what follows, also those that are not chosen: one of a loop needs a loop
  subroutine check_loop_behind(k)
    integer, intent(in) :: k
    integer :: t, i, loops(4)
    call enter_text(spelling, 'do', loops(1))
    call enter_text(spelling, 'distribute', loops(2))
    call enter_text(spelling, 'simd', loops(3))
    call enter_text(spelling, 'taskloop', loops(4))
    if (k == old_statements) return
    if (.not. is_directive(k + 1)) return
    if (.not. is_word(first(k + 1) + 1, w_metadirective)) return
    do i = 1, size(loops)
      do t = first(k), first(k + 1) - 1
        if (is_word(t, loops(i)) .and. .not. is_symbol(t + 1, equals)) &
          call reject_old(first(k + 1) + 1, 'a variant of the directive before needs a loop')
      end do
    end do
  end subroutine check_loop_behind

  recursive subroutine write_choice(k, t, body, body_end, behind)
    integer, intent(in) :: k, t, body, body_end
    integer, intent(out) :: behind
    type(candidate_record) :: list(candidate_limit), one
    integer :: count, i, j, best, before, last
    logical :: has_teams
    call read_candidates(t, list, count)
    has_teams = offers_teams
    do i = 2, count                                  ! the highest score first, among equal ones the first
      one = list(i)
      j = i - 1
      do while (j > 0)
        if (list(j)%score >= one%score) exit
        list(j + 1) = list(j)
        j = j - 1
      end do
      list(j + 1) = one
    end do
    best = 1
    do while (list(best)%condition > 0)              ! the last one always fits
      best = best + 1
    end do
    behind = body_end + 1
    last = body_end
    if (best > 1 .and. body_end < body) then         ! the statements behind it are needed several times
      last = loop_end(body)
      behind = last + 1
    end if
    before = depth
    do i = 1, best
      if (i < best) then
        call open_condition(k, list(i), i > 1)
      else if (best > 1) then
        call begin_statement(0)
        call put_name(w_else, first(k))
        call put_end(first(k))
      end if
      if (has_teams .and. list(i)%first <= list(i)%last .and. choices < choice_limit) then
        choices = choices + 1
        choice(choices) = tokens + 1
      end if
      call write_directive(k, list(i))
      if (last >= body) then
        if (best > 1) then
          if (copies == copy_limit) call reject_old(first(k), 'too many directives in each other')
          copies = copies + 1
          last_copy = last_copy + 1
          copy_from(copies) = body
          copy_to(copies) = last
          copy_number(copies) = last_copy
        end if
        call write_statements(body, last)
        if (best > 1) copies = copies - 1
        if (body_end >= body) call write_end(body_end + 1, list(i))
      end if
      depth = before
    end do
    if (best == 1) return
    call begin_statement(0)
    call put_name(w_end, first(k))
    call put_name(w_if, first(k))
    call put_end(first(k))
  end subroutine write_choice

  function loop_end(k) result(e)                     ! of the loop that begins with statement k. Another statement stands alone
    integer, intent(in) :: k
    integer :: e, level
    e = k
    if (k > old_statements) return
    if (.not. begins_loop(k)) return
    if (old(first(k) + 1)%kind == k_integer) then    ! do 50 j = 0, 5
      do while (e < old_statements .and. label(e) /= old(first(k) + 1)%value)
        e = e + 1
      end do
      return
    end if
    level = 1
    do while (level > 0 .and. e < old_statements)
      e = e + 1
      if (begins_loop(e) .and. .not. old(first(e) + 1)%kind == k_integer) level = level + 1
      if (is_word(first(e), w_enddo) .or. is_word(first(e), w_end) .and. is_word(first(e) + 1, w_do)) level = level - 1
    end do
  end function loop_end

  function begins_loop(k) result(answer)             ! do i = 1, n and name: do
    integer, intent(in) :: k
    logical :: answer
    integer :: t
    t = first(k)
    if (is_symbol(t + 1, colon)) t = t + 2
    answer = is_word(t, w_do) .and. .not. is_symbol(t + 1, equals) .and. .not. is_symbol(t + 1, open_paren)
  end function begins_loop

  subroutine put_name(name, t)                       ! at the place of token t
    integer, intent(in) :: name, t
    type(source_token) :: new
    new = old(t)
    new%kind = k_name
    new%value = name
    new%suffix = 0
    call put_token(new)
  end subroutine put_name

  subroutine put_symbol(code, t)
    integer, intent(in) :: code, t
    type(source_token) :: new
    new = old(t)
    new%kind = k_symbol
    new%value = code
    new%suffix = 0
    call put_token(new)
  end subroutine put_symbol

  subroutine put_end(t)
    integer, intent(in) :: t
    type(source_token) :: new
    new = old(t)
    new%kind = k_end
    new%value = 0
    new%length = 0
    new%suffix = 0
    call put_token(new)
  end subroutine put_end

  subroutine open_condition(k, one, is_next)         ! if (...) then, else if (...) then
    integer, intent(in) :: k
    type(candidate_record), intent(in) :: one
    logical, intent(in) :: is_next
    integer :: t
    call begin_statement(0)
    if (is_next) call put_name(w_else, first(k))
    call put_name(w_if, first(k))
    call put_symbol(open_paren, first(k))
    do t = one%condition, one%condition_end
      call put_token(old(t))
    end do
    call put_symbol(close_paren, first(k))
    call put_name(w_then, first(k))
    call put_end(first(k))
  end subroutine open_condition

  subroutine write_directive(k, one)
    integer, intent(in) :: k
    type(candidate_record), intent(in) :: one
    integer :: t
    if (one%first > one%last) return
    if (is_word(one%first, w_nothing)) return
    call begin_statement(0)
    call put_name(w_directive, first(k))
    do t = one%first, one%last
      call put_token(old(t))
    end do
    call put_end(one%last)
    call note_construct(one%first)
  end subroutine write_directive

  subroutine write_end(k, one)                       ! end parallel in the place of end metadirective, the statement k
    integer, intent(in) :: k
    type(candidate_record), intent(in) :: one
    integer :: t
    if (one%first > one%last) return
    if (.not. is_part(old(one%first)%value) .or. has_loop(one%first)) return
    call begin_statement(0)
    call put_name(w_directive, first(k))
    call put_name(w_end, first(k))
    t = one%first
    do while (t <= one%last)
      if (old(t)%kind /= k_name) exit
      if (.not. is_part(old(t)%value)) exit
      call put_token(old(t))
      t = t + 1
    end do
    call put_end(first(k))
  end subroutine write_end

  ! ------ The clauses

  !> when(selector: directive), and default or otherwise at the end. Those that do not fit are left out. The last one always fits
  subroutine read_candidates(start, list, count)
    integer, intent(in) :: start
    type(candidate_record), intent(out) :: list(:)
    integer, intent(out) :: count
    type(candidate_record) :: one, last
    integer :: t, behind, middle
    logical :: fits
    count = 0
    offers_teams = .false.
    last%first = 1                                   ! no directive
    last%last = 0
    last%condition = 0
    last%condition_end = 0
    last%score = -1
    t = start
    do while (old(t)%kind /= k_end)
      if (is_symbol(t, comma)) t = t + 1
      if (.not. is_symbol(t + 1, open_paren)) call reject_old(t, 'needs a clause')
      behind = behind_bracket(t + 1)
      if (is_word(t, w_when)) then
        middle = colon_in(t + 2, behind - 2)
        if (middle == 0) call reject_old(t, 'needs a selector and :')
        one%first = middle + 1
        if (is_word(one%first, w_teams)) offers_teams = .true.
        one%last = behind - 2
        one%condition = 0
        one%condition_end = 0
        one%score = 0
        call read_selector(t + 2, middle - 1, one, fits)
        if (fits) then
          if (count + 1 >= size(list)) call reject_old(t, 'too many clauses')
          count = count + 1
          list(count) = one
        end if
      else if (is_word(t, w_default) .or. is_word(t, w_otherwise)) then
        last%first = t + 2
        if (is_word(last%first, w_teams)) offers_teams = .true.
        last%last = behind - 2
      else
        call reject_old(t, 'unknown clause')
      end if
      t = behind
    end do
    count = count + 1
    list(count) = last
  end subroutine read_candidates

  function colon_in(from, to) result(t)              ! the first : outside of brackets, 0: none
    integer, intent(in) :: from, to
    integer :: t, level
    level = 0
    do t = from, to
      if (is_symbol(t, open_paren) .or. is_symbol(t, open_brace)) level = level + 1
      if (is_symbol(t, close_paren) .or. is_symbol(t, close_brace)) level = level - 1
      if (level == 0 .and. is_symbol(t, colon)) return
    end do
    t = 0
  end function colon_in

  subroutine read_selector(from, to, one, fits)      ! device={arch("x86_64")}, user={condition(n > 3)}
    integer, intent(in) :: from, to
    type(candidate_record), intent(inout) :: one
    logical, intent(out) :: fits
    integer :: t, behind, set
    fits = .true.
    t = from
    do while (t <= to)
      if (is_symbol(t, comma)) t = t + 1
      set = old(t)%value
      if (.not. is_symbol(t + 1, equals) .or. .not. is_symbol(t + 2, open_brace)) call reject_old(t, 'needs = and { }')
      behind = behind_bracket(t + 2)
      if (set /= w_implementation .and. set /= w_user) call check_no_score(t + 3, behind - 2)
      if (set == w_construct) then
        call match_constructs(t + 3, behind - 2, one, fits)
      else if (set == w_user) then
        call match_user(t + 3, behind - 2, one, fits)
      else if (set == w_device .or. set == w_target_device .or. set == w_implementation) then
        call match_traits(t + 3, behind - 2, one, fits)
      else
        call reject_old(t, 'unknown selector')
      end if
      t = behind
    end do
  end subroutine read_selector

  subroutine check_no_score(from, to)
    integer, intent(in) :: from, to
    integer :: t
    do t = from, to
      if (is_word(t, w_score) .and. is_symbol(t + 1, open_paren)) call reject_old(t, 'only possible for implementation and user')
    end do
  end subroutine check_no_score

  function weight(place) result(w)                   ! a power of two
    integer, intent(in) :: place
    integer :: w, i
    w = 1
    do i = 1, min(place, 22)
      w = 2*w
    end do
  end function weight

  subroutine match_constructs(from, to, one, fits)   ! they stand around this place in this order
    integer, intent(in) :: from, to
    type(candidate_record), intent(inout) :: one
    logical, intent(inout) :: fits
    integer :: t, place, last
    last = depth + 1
    do t = to, from, -1                              ! the innermost places count most
      if (.not. (old(t)%kind == k_name)) cycle
      place = last - 1
      do while (place > 0)
        if (context(place) == old(t)%value) exit
        if (context(place) == w_do .and. old(t)%value == w_for) exit
        place = place - 1
      end do
      if (place <= 0) then
        fits = .false.
        return
      end if
      one%score = one%score + weight(place - 1)
      last = place
    end do
  end subroutine match_constructs

  subroutine match_user(from, to, one, fits)         ! condition(score(3): x > 1)
    integer, intent(in) :: from, to
    type(candidate_record), intent(inout) :: one
    logical, intent(inout) :: fits
    integer :: start
    if (.not. is_word(from, w_condition) .or. .not. is_symbol(from + 1, open_paren)) then
      call reject_old(from, 'needs condition (...)')
    end if
    start = from + 2
    call read_score(start, one)
    if (start == to - 1 .and. old(start)%kind == k_dotted) then
      if (old(start)%value == w_true) return
      if (old(start)%value == w_false) then
        fits = .false.
        return
      end if
    end if
    one%condition = start
    one%condition_end = to - 1
  end subroutine match_user

  subroutine read_score(t, one)                      ! t: behind score(3): afterwards
    integer, intent(inout) :: t
    type(candidate_record), intent(inout) :: one
    if (.not. is_word(t, w_score) .or. .not. is_symbol(t + 1, open_paren)) return
    if (old(t + 2)%kind == k_integer) one%score = one%score + old(t + 2)%value
    t = behind_bracket(t + 1) + 1
  end subroutine read_score

  subroutine match_traits(from, to, one, fits)       ! kind(host, cpu), arch(x86_64), isa("sse2"), vendor(gnu)
    integer, intent(in) :: from, to
    type(candidate_record), intent(inout) :: one
    logical, intent(inout) :: fits
    integer :: t, i, behind, trait, start
    t = from
    do while (t <= to)
      if (is_symbol(t, comma)) t = t + 1
      trait = old(t)%value
      behind = t + 1
      if (is_symbol(t + 1, open_paren)) behind = behind_bracket(t + 1)
      start = t + 2
      if (behind > t + 1) call read_score(start, one)
      if (trait == w_kind) one%score = one%score + weight(depth)
      if (trait == w_arch) one%score = one%score + weight(depth + 1)
      if (trait == w_isa) one%score = one%score + weight(depth + 2)
      if (trait == w_kind .or. trait == w_arch .or. trait == w_isa .or. trait == w_vendor) then
        do i = start, behind - 2
          if (is_symbol(i, comma)) cycle
          if (.not. is_own_trait(trait, i)) fits = .false.
        end do
      else if (trait == w_extension) then
        fits = .false.
      end if
      t = behind
    end do
  end subroutine match_traits

  function is_own_trait(trait, t) result(answer)
    integer, intent(in) :: trait, t                  ! t: a name or a text
    logical :: answer
    integer :: name
    call read_word(t, name)
    answer = .false.
    if (trait == w_kind) answer = name == w_host .or. name == w_any .or. name == w_cpu
    if (trait == w_arch) answer = name == w_x86_64 .or. name == w_x86
    if (trait == w_isa) answer = name == w_sse .or. name == w_sse2
    if (trait == w_vendor) answer = name == w_gnu
  end function is_own_trait

  subroutine read_word(t, name)                      ! x86_64 and "x86_64"
    use fortran_tokens, only: source_text
    integer, intent(in) :: t
    integer, intent(out) :: name
    character(len=40) :: word
    integer :: i, n
    name = old(t)%value
    if (old(t)%kind == k_name) return
    word = ' '
    n = min(old(t)%length - 2, 40)
    do i = 1, n
      word(i:i) = source_text%c(old(t)%place + i)
    end do
    name = 0
    if (n > 0) call enter_text(spelling, word(1:n), name)
  end subroutine read_word

end module chosen_directives
