! The directives of OpenMP and OpenACC as constructs of the tree. The syntax rules only know them as statements. Here each one gets its
! clauses and, if it stands for statements, takes these out of the list behind it. A combined directive becomes constructs in each other:
! parallel do is a parallel construct with a do construct. node%type of a construct and of a clause says which one it is.
module directive_constructs
  use fortran_tokens, only: token, spelling, symbol_code, source_text, k_name, k_integer, k_symbol, k_end
  use names, only: enter_text
  use messages, only: reject
  use clause_rules, only: is_word, check_clauses, check_end
  use tree, only: node, new_node, set_end, child_of_kind, e_empty, e_name
  use expressions, only: read_expression, is_symbol
  use rule_numbers, only: r_directive_stmt, r_directive_construct, r_directive_clause, r_block, r_block_construct, r_do_construct, &
                          r_assignment_stmt, r_if_stmt, r_if_construct, r_else_stmt
  implicit none
  private
  public :: read_name, name_word, name_words, part_limit, is_loop
  public :: closing, read_node, open_directives, group_directives, has_directives, read_items, clause_of
  public :: d_parallel, d_do, d_sections, d_section, d_single, d_master, d_critical, d_atomic, d_ordered, d_workshare, d_task, &
            d_taskgroup, d_taskloop, d_simd, d_target, d_teams, d_distribute, d_loop, d_scope, d_data, d_barrier, d_taskwait, &
            d_taskyield, d_flush, d_cancel, d_error, d_other, d_assume, d_tile
  public :: k_private, k_firstprivate, k_lastprivate, k_reduction, k_shared, k_default, k_copyin, k_copyprivate, k_threads, k_if, &
            k_schedule, k_collapse, k_ordered, k_nowait, k_linear, k_filter, k_depend, k_map, k_expression, k_word, k_update, &
            k_read, k_write, k_capture, k_in_reduction, k_variables, k_teams, k_limit, k_final, k_detach, &
            k_grain, k_tasks, k_at, k_severity, k_message, k_numbers, k_placement, k_allocators

  ! Constructs with statements
  integer, parameter :: d_parallel = 1, d_do = 2, d_sections = 3, d_section = 4, d_single = 5, d_master = 6, d_critical = 7, &
                        d_atomic = 8, d_ordered = 9, d_workshare = 10, d_task = 11, d_taskgroup = 12, d_taskloop = 13, &
                        d_simd = 14, &
                        d_target = 15, d_teams = 16, d_distribute = 17, d_loop = 18, d_scope = 19, d_data = 20, d_assume = 21, &
                        d_tile = 22                  ! and what else changes only the order of a loop
  ! Without statements. d_other: nothing happens
  integer, parameter :: d_barrier = 30, d_taskwait = 31, d_taskyield = 32, d_flush = 33, d_cancel = 34, d_error = 35, d_other = 36
  ! Words that are only parts of names
  integer, parameter :: d_end = 40, d_enter = 41, d_exit = 42, d_update = 43, d_point = 44, d_cancellation = 45, d_unknown = 46

  ! Clauses. k_variables: a list, k_expression: one value, k_word: anything else, which nobody needs
  integer, parameter :: k_private = 1, k_firstprivate = 2, k_lastprivate = 3, k_reduction = 4, k_shared = 5, k_default = 6, &
                        k_copyin = 7, k_copyprivate = 8, k_threads = 9, k_if = 10, k_schedule = 11, k_collapse = 12, &
                        k_ordered = 13, &
                        k_nowait = 14, k_linear = 15, k_filter = 16, k_depend = 17, k_map = 18, k_expression = 19, k_word = 20, &
                        k_update = 21, k_read = 22, k_write = 23, k_capture = 24, k_in_reduction = 25, k_variables = 26, &
                                                k_teams = 27, k_limit = 28, k_final = 29, &
                        k_detach = 30, k_grain = 31, k_tasks = 32, k_at = 33, k_severity = 34, k_message = 35, &
                        k_placement = 37, k_allocators = 38, &
                        k_numbers = 36               ! any number of integers in OpenACC, also none

  integer, parameter :: word_limit = 60, clause_limit = 160, part_limit = 10
  integer :: word(word_limit), word_code(word_limit), words = 0
  integer :: clause(clause_limit), clause_kind(clause_limit), clauses = 0, openmp_clauses
  integer :: w_allocate, w_allocators, w_allocator, w_align, w_conditional, w_memspace, w_traits
  integer :: name_word(part_limit), name_words       ! those of the directive whose name was read last, without end
  logical :: is_openacc = .false., is_update = .false.          ! the directive that is being read
  integer :: w_omp_directive, w_acc_directive, w_inscan, w_scan, w_inclusive, w_exclusive
  integer :: scans = -1                              ! in the loop that is being read. -1: none can stand here

  logical :: has_waited = .false.                    ! the last directive dispatch had nowait

contains

  subroutine open_directives()                       ! before the tokens are read
    words = 0
    clauses = 0
    call enter_text(spelling, 'omp$directive', w_omp_directive)
    call enter_text(spelling, 'acc$directive', w_acc_directive)
    call enter_text(spelling, 'inscan', w_inscan)
    call enter_text(spelling, 'allocate', w_allocate)
    call enter_text(spelling, 'allocators', w_allocators)
    call enter_text(spelling, 'allocator', w_allocator)
    call enter_text(spelling, 'memspace', w_memspace)
    call enter_text(spelling, 'traits', w_traits)
    call enter_text(spelling, 'align', w_align)
    call enter_text(spelling, 'conditional', w_conditional)
    ! A word that begins like another one stands in front of it
    call add_word('parallel', d_parallel)
    call add_word('distribute', d_distribute)
    call add_word('dispatch', d_other)
    call add_word('do', d_do)
    call add_word('sections', d_sections)
    call add_word('section', d_section)
    call add_word('single', d_single)
    call add_word('master', d_master)
    call add_word('masked', d_master)
    call add_word('critical', d_critical)
    call add_word('atomic', d_atomic)
    call add_word('ordered', d_ordered)
    call add_word('workshare', d_workshare)
    call add_word('workdistribute', d_assume)
    call add_word('taskgroup', d_taskgroup)
    call add_word('taskloop', d_taskloop)
    call add_word('taskwait', d_taskwait)
    call add_word('taskyield', d_taskyield)
    call add_word('task', d_task)
    call add_word('simd', d_simd)
    call add_word('target', d_target)
    call add_word('teams', d_teams)
    call add_word('loop', d_loop)
    call add_word('scope', d_scope)
    call add_word('scan', d_other)                   ! the loop around it runs in order
    call enter_text(spelling, 'scan', w_scan)
    call enter_text(spelling, 'inclusive', w_inclusive)
    call enter_text(spelling, 'exclusive', w_exclusive)
    call add_word('data', d_data)
    call add_word('barrier', d_barrier)
    call add_word('flush', d_flush)
    call add_word('cancellation', d_cancellation)
    call add_word('cancel', d_cancel)
    call add_word('point', d_point)
    call add_word('error', d_error)
    call add_word('assume', d_assume)
    call add_word('allocators', d_other)
    call add_word('allocate', d_other)
    call add_word('nothing', d_other)
    call add_word('interop', d_other)
    call add_word('depobj', d_other)
    call add_word('tile', d_tile)
    call add_word('unroll', d_tile)
    call add_word('interchange', d_tile)
    call add_word('reverse', d_tile)
    call add_word('stripe', d_tile)
    call add_word('enter', d_enter)
    call add_word('exit', d_exit)
    call add_word('end', d_end)
    call add_word('update', d_update)
    call add_word('kernels', d_target)               ! OpenACC from here on
    call add_word('serial', d_target)
    call add_word('host_data', d_data)
    call add_word('wait', d_other)
    call add_word('cache', d_other)
    call add_word('init', d_other)
    call add_word('shutdown', d_other)
    call add_word('set', d_other)
    call add_all_clauses()
  end subroutine open_directives

  subroutine add_all_clauses()
    call add_clause('private', k_private)
    call add_clause('firstprivate', k_firstprivate)
    call add_clause('lastprivate', k_lastprivate)
    call add_clause('reduction', k_reduction)
    call add_clause('in_reduction', k_reduction)
    call add_clause('task_reduction', k_in_reduction)
    call add_clause('shared', k_shared)
    call add_clause('default', k_default)
    call add_clause('copyin', k_copyin)
    call add_clause('copyprivate', k_copyprivate)
    call add_clause('num_threads', k_threads)
    call add_clause('if', k_if)
    call add_clause('schedule', k_schedule)
    call add_clause('collapse', k_collapse)
    call add_clause('ordered', k_ordered)
    call add_clause('nowait', k_nowait)
    call add_clause('linear', k_linear)
    call add_clause('filter', k_filter)
    call add_clause('depend', k_depend)
    call add_clause('doacross', k_depend)
    call add_clause('map', k_map)
    call add_clause('is_device_ptr', k_variables)
    call add_clause('use_device_ptr', k_variables)
    call add_clause('use_device_addr', k_variables)
    call add_clause('has_device_addr', k_variables)
    call add_clause('num_teams', k_teams)
    call add_clause('thread_limit', k_limit)
    call add_clause('priority', k_expression)
    call add_clause('final', k_final)
    call add_clause('grainsize', k_grain)
    call add_clause('num_tasks', k_tasks)
    call add_clause('hint', k_expression)
    call add_clause('safelen', k_expression)
    call add_clause('simdlen', k_expression)
    call add_clause('update', k_update)
    call add_clause('read', k_read)
    call add_clause('write', k_write)
    call add_clause('capture', k_capture)
    call add_clause('device', k_word)
    call add_clause('proc_bind', k_word)
    call add_clause('aligned', k_word)
    call add_clause('nontemporal', k_word)
    call add_clause('allocate', k_placement)
    call add_clause('uses_allocators', k_allocators)
    call add_clause('defaultmap', k_word)
    call add_clause('dist_schedule', k_word)
    call add_clause('interop', k_variables)
    call add_clause('dyn_groupprivate', k_word)
    call add_clause('order', k_word)
    call add_clause('bind', k_word)
    call add_clause('mergeable', k_word)
    call add_clause('untied', k_word)
    call add_clause('nogroup', k_word)
    call add_clause('detach', k_detach)
    call add_clause('affinity', k_word)
    call add_clause('threads', k_word)
    call add_clause('simd', k_word)
    call add_clause('seq_cst', k_word)
    call add_clause('acq_rel', k_word)
    call add_clause('acquire', k_word)
    call add_clause('release', k_word)
    call add_clause('relaxed', k_word)
    call add_clause('compare', k_word)
    call add_clause('fail', k_word)
    call add_clause('weak', k_word)
    call add_clause('at', k_at)
    call add_clause('severity', k_severity)
    call add_clause('message', k_message)
    call add_clause('sizes', k_word)
    call add_clause('partial', k_word)
    call add_clause('full', k_word)
    call add_clause('permutation', k_word)
    call add_clause('to', k_word)
    call add_clause('from', k_word)
    call add_clause('inclusive', k_word)
    call add_clause('exclusive', k_word)
    call add_clause('destroy', k_word)
    call add_clause('init', k_word)
    call add_clause('use', k_word)
    call add_clause('absent', k_word)
    call add_clause('contains', k_word)
    call add_clause('holds', k_word)
    call add_clause('no_openmp', k_word)
    call add_clause('no_openmp_routines', k_word)
    call add_clause('no_openmp_constructs', k_word)
    call add_clause('no_parallelism', k_word)
    call add_clause('nocontext', k_word)
    call add_clause('novariants', k_word)
    call add_clause('allocator', k_word)
    call add_clause('align', k_word)
    call add_clause('device_type', k_word)
    call add_clause('memscope', k_word)
    call add_clause('no', k_word)
    openmp_clauses = clauses                         ! OpenACC from here on, where some have another meaning
    call add_clause('private', k_private)
    call add_clause('firstprivate', k_firstprivate)
    call add_clause('reduction', k_reduction)
    call add_clause('default', k_default)
    call add_clause('if', k_if)
    call add_clause('collapse', k_collapse)
    call add_clause('num_gangs', k_numbers)
    call add_clause('num_workers', k_numbers)
    call add_clause('vector_length', k_numbers)
    call add_clause('read', k_read)
    call add_clause('write', k_write)
    call add_clause('update', k_update)
    call add_clause('capture', k_capture)
    call add_clause('async', k_numbers)
    call add_clause('wait', k_numbers)
    call add_clause('gang', k_numbers)
    call add_clause('worker', k_numbers)
    call add_clause('vector', k_numbers)
    call add_clause('seq', k_word)
    call add_clause('auto', k_word)
    call add_clause('independent', k_word)
    call add_clause('tile', k_numbers)
    call add_clause('copy', k_map)
    call add_clause('copyout', k_map)
    call add_clause('create', k_map)
    call add_clause('no_create', k_map)
    call add_clause('present', k_map)
    call add_clause('deviceptr', k_map)
    call add_clause('attach', k_map)
    call add_clause('delete', k_map)
    call add_clause('finalize', k_word)
    call add_clause('if_present', k_word)
    call add_clause('self', k_word)
    call add_clause('host', k_map)
    call add_clause('default_async', k_word)
    call add_clause('device_num', k_word)
    call add_clause('pcopy', k_map)
    call add_clause('pcopyin', k_map)
    call add_clause('pcopyout', k_map)
    call add_clause('pcreate', k_map)
    call add_clause('present_or_copy', k_map)
    call add_clause('present_or_copyin', k_map)
    call add_clause('present_or_copyout', k_map)
    call add_clause('present_or_create', k_map)
    call add_clause('copyin', k_map)
    call add_clause('detach', k_map)
    call add_clause('device', k_map)
    call add_clause('use_device', k_map)
    call add_clause('device_type', k_word)
    call add_clause('dtype', k_word)
  end subroutine add_all_clauses

  subroutine add_word(text, code)
    character(len=*), intent(in) :: text
    integer, intent(in) :: code
    words = words + 1
    call enter_text(spelling, text, word(words))
    word_code(words) = code
  end subroutine add_word

  subroutine add_clause(text, kind)
    character(len=*), intent(in) :: text
    integer, intent(in) :: kind
    clauses = clauses + 1
    call enter_text(spelling, text, clause(clauses))
    clause_kind(clauses) = kind
  end subroutine add_clause

  ! ------ Names of directives

  ! Words can be written together, as in ENDPARALLELDO. codes: what they mean, 0 behind the last one
  subroutine split_name(name, codes, count)
    integer, intent(in) :: name
    integer, intent(inout) :: codes(:), count
    integer :: at, behind, i, length, found, before
    before = count
    at = spelling%first(name)
    behind = spelling%first(name + 1)
    do while (at < behind)
      found = 0
      do i = words, 1, -1
        length = spelling%first(word(i) + 1) - spelling%first(word(i))
        if (at + length <= behind) then
          if (stands_at(word(i), at)) found = i
        end if
      end do
      if (found == 0 .or. count + 1 >= size(codes)) then
        count = before
        return
      end if
      count = count + 1
      codes(count) = word_code(found)
      name_word(count) = word(found)
      at = at + spelling%first(word(found) + 1) - spelling%first(word(found))
    end do
  end subroutine split_name

  function stands_at(name, at) result(answer)        ! the letters of a name in the table of all names
    integer, intent(in) :: name, at
    logical :: answer
    integer :: i, first
    answer = .false.
    first = spelling%first(name)
    do i = 0, spelling%first(name + 1) - first - 1
      if (spelling%text%c(first + i) /= spelling%text%c(at + i)) return
    end do
    answer = .true.
  end function stands_at

  function can_follow(before, code) result(answer)
    integer, intent(in) :: before, code
    logical :: answer
    answer = .false.
    select case (before)
    case (d_end)
      answer = .true.
    case (d_target)
      answer = code == d_teams .or. code == d_parallel .or. code == d_simd .or. code == d_loop .or. code == d_data .or. &
               code == d_enter .or. code == d_exit .or. code == d_update
    case (d_teams)
      answer = code == d_distribute .or. code == d_loop
    case (d_distribute)
      answer = code == d_parallel .or. code == d_simd
    case (d_parallel)
      answer = code == d_do .or. code == d_sections .or. code == d_workshare .or. code == d_master .or. code == d_loop
    case (d_do, d_taskloop)
      answer = code == d_simd
    case (d_master)
      answer = code == d_taskloop
    case (d_enter, d_exit)
      answer = code == d_data
    case (d_cancellation)
      answer = code == d_point
    case (d_cancel, d_point)
      answer = code == d_parallel .or. code == d_do .or. code == d_sections .or. code == d_taskgroup
    end select
  end function can_follow

  ! t: token behind the name afterwards. is_end: end parallel
  subroutine read_name(n, codes, count, is_end, t)
    integer, intent(in) :: n
    integer, intent(inout) :: codes(:)
    integer, intent(out) :: count, t
    logical, intent(out) :: is_end
    integer :: before, i
    count = 0
    name_words = 0
    t = node(n)%token + 1
    do while (token(t)%kind == k_name)
      before = count
      call split_name(token(t)%value, codes, count)
      if (count == before) exit
      name_words = count
      if (before > 0) then
        if (.not. can_follow(codes(before), codes(before + 1))) then
          count = before
          name_words = before
          exit
        end if
      end if
      t = t + 1
    end do
    is_end = .false.
    if (count == 0) then
      if (token(t)%kind == k_end) return             ! nothing behind !$omp
      call reject(t, 'unknown directive')
    end if
    is_end = codes(1) == d_end
    if (is_end) then
      count = count - 1
      if (count == 0) call reject(t, 'unknown directive')
      do i = 1, count
        codes(i) = codes(i + 1)
        name_word(i) = name_word(i + 1)
      end do
      name_words = count
    end if
    if (codes(1) == d_cancel .or. codes(1) == d_cancellation) then
      count = 1
      codes(1) = d_cancel
    end if
    do i = 1, count                                  ! target enter data, target update, enter data, update
      if (codes(i) == d_enter .or. codes(i) == d_exit .or. codes(i) == d_update) then
        count = 1
        codes(1) = d_other
        return
      end if
    end do
    if (count == 2 .and. codes(1) == d_target .and. codes(2) == d_data) then
      count = 1
      codes(1) = d_data
    end if
  end subroutine read_name

  ! ------ Clauses

  function clause_of(n, kind) result(c)              ! the first one of a construct, 0: none
    integer, intent(in) :: n, kind
    integer :: c
    c = node(n)%child
    do while (c > 0)
      if (node(c)%kind == r_directive_clause .and. node(c)%type == kind) return
      c = node(c)%next
    end do
  end function clause_of

  subroutine add_child(parent, child)
    integer, intent(in) :: parent, child
    node(child)%next = 0
    if (node(parent)%last == 0) then
      node(parent)%child = child
    else
      node(node(parent)%last)%next = child
    end if
    node(parent)%last = child
  end subroutine add_child

  function closing(t) result(r)                      ! the token ) of the ( at t
    integer, intent(in) :: t
    integer :: r, depth
    depth = 0
    r = t
    do while (token(r)%kind /= k_end)
      if (is_symbol(r, '(', ' ')) depth = depth + 1
      if (is_symbol(r, ')', ' ')) depth = depth - 1
      if (depth == 0) return
      r = r + 1
    end do
    call reject(r, 'the statement is not complete')
  end function closing

  subroutine read_clauses(first, list)               ! from the token first to the end of the statement, as children of list
    integer, intent(in) :: first, list
    integer :: t, i, c, kind, last, first_clause, last_clause
    t = first
    do while (token(t)%kind /= k_end)
      if (is_symbol(t, ',', ' ')) t = t + 1
      if (token(t)%kind /= k_name) call reject(t, 'needs a clause')
      kind = 0
      first_clause = 1
      last_clause = openmp_clauses
      if (is_openacc) first_clause = openmp_clauses + 1
      if (is_openacc) last_clause = clauses
      do i = first_clause, last_clause
        if (clause(i) == token(t)%value) kind = clause_kind(i)
      end do
      if (kind == 0) call reject(t, 'unknown clause')
      if (is_openacc .and. is_word(t, 'self')) then     ! a list at update, a condition elsewhere
        kind = k_word
        if (is_symbol(t + 1, '(', ' ')) kind = k_if
        if (is_update) kind = k_map
      end if
      call new_node(r_directive_clause, t, c)
      node(c)%type = kind
      if (is_symbol(t + 1, '(', ' ')) then
        last = closing(t + 1)
        call read_clause(c, kind, t + 2, last)
        t = last
      else if (needs_text(kind)) then
        call reject(t, 'the clause needs (...)')
      end if
      t = t + 1
      call set_end(c, t)
      call add_child(list, c)
    end do
  end subroutine read_clauses

  function needs_text(kind) result(answer)
    integer, intent(in) :: kind
    logical :: answer
    answer = kind /= k_ordered .and. kind /= k_nowait .and. kind /= k_word .and. kind /= k_update .and. kind /= k_read .and. &
             kind /= k_write .and. kind /= k_capture .and. kind /= k_numbers
  end function needs_text

  function colon_in(first, last) result(t)           ! the first : outside of (), 0: none
    integer, intent(in) :: first, last
    integer :: t, depth
    depth = 0
    do t = first, last - 1
      if (is_symbol(t, '(', ' ')) depth = depth + 1
      if (is_symbol(t, ')', ' ')) depth = depth - 1
      if (depth == 0 .and. is_symbol(t, ':', ' ')) return
    end do
    t = 0
  end function colon_in

  ! the text between ( and the ) at last. node%rank: token of what stands in front
  subroutine read_clause(c, kind, first, last)
    integer, intent(in) :: c, kind, first, last      ! of the list, such as an operator
    integer :: colon, at
    if (first == last .and. kind /= k_word) call reject(last, 'an expression is missing')
    at = first
    select case (kind)
    case (k_private, k_firstprivate, k_shared, k_copyin, k_copyprivate, k_variables, k_detach)
      call read_items(c, at, last)
    case (k_lastprivate)
      colon = colon_in(first, last)
      if (colon > 0) at = colon + 1
      if (colon > 0 .and. token(first)%value == w_conditional) node(c)%rank = 1
      call read_items(c, at, last)
    case (k_placement)
      colon = colon_in(first, last)
      if (colon == 0) colon = first - 1
      call read_placement(c, first, colon)
      call read_items(c, colon + 1, last)
    case (k_allocators)
      call read_allocators(c, first, last)
    case (k_reduction, k_in_reduction)
      colon = colon_in(first, last)
      if (colon == 0) call reject(first, 'needs an operator and :')
      node(c)%rank = colon - 1
      call read_items(c, colon + 1, last)
    case (k_linear)
      call read_linear(c, first, last)
    case (k_if)
      colon = colon_in(first, last)
      if (colon > 0) at = colon + 1
      if (colon > 0) node(c)%rank = first
      call read_value(c, at, last)
    case (k_teams)                                   ! 2, or 2: 4 from two to four
      colon = colon_in(first, last)
      if (colon == 0) colon = last
      call read_value(c, at, colon)
    case (k_threads, k_collapse, k_ordered, k_filter, k_expression, k_limit, k_final, k_message)
      call read_value(c, at, last)
    case (k_grain, k_tasks)                          ! 10 or strict: 10
      colon = colon_in(first, last)
      if (colon > 0) then
        at = colon + 1
        node(c)%rank = 1
      end if
      call read_value(c, at, last)
    case (k_at, k_severity)
      node(c)%rank = first
    case (k_schedule)
      colon = colon_in(first, last)
      if (colon > 0) at = colon + 1
      node(c)%rank = at
      if (at + 1 < last .and. .not. is_symbol(at + 1, ',', ' ')) call reject(at + 1, 'needs a comma')
      if (at + 1 < last) call read_value(c, at + 2, last)
    case (k_default)
      node(c)%rank = first
      if (is_openacc .and. .not. is_word(first, 'none') .and. .not. is_word(first, 'present')) &
        call reject(first, 'needs none or present')
      if (first + 1 /= last) call reject(first + 1, 'needs )')
    case (k_numbers)
      call read_numbers(c, first, last)
    case (k_depend)
      call read_iteration(c, first, last)
    case (k_map)
      call read_names(c, first, last)
    end select
  end subroutine read_clause

  !> 1, 2 or gang (num: 2, static: *), worker (num: 2), vector (length: 8), wait (devnum: 1: queues: 2, 3), tile (2, *)
  subroutine read_numbers(c, first, last)
    integer, intent(in) :: c, first, last
    integer :: name, t, e, behind, count, others
    logical :: is_gang, is_other
    name = node(c)%token
    is_gang = is_word(name, 'gang')
    t = first
    count = 0
    others = 0                                       ! static
    do
      is_other = is_gang .and. is_word(t, 'static') .and. is_symbol(t + 1, ':', ' ')
      if (is_other .or. (is_gang .or. is_word(name, 'worker')) .and. is_word(t, 'num') .and. is_symbol(t + 1, ':', ' ') .or. &
          is_word(name, 'vector') .and. is_word(t, 'length') .and. is_symbol(t + 1, ':', ' ')) t = t + 2
      if (is_word(name, 'wait') .and. t == first .and. is_symbol(t + 1, ':', ' ')) then
        if (is_word(t, 'queues')) t = t + 2
        if (is_word(t, 'devnum') .and. is_symbol(t + 1, ':', ' ')) then
          call read_node(t + 2, e, behind)
          call add_child(c, e)
          if (.not. is_symbol(behind, ':', ' ')) call reject(behind, 'needs :')
          t = behind + 1
          if (is_word(t, 'queues') .and. is_symbol(t + 1, ':', ' ')) t = t + 2
        end if
      end if
      if (is_symbol(t, '*', ' ') .and. (is_other .or. is_word(name, 'tile'))) then
        behind = t + 1
      else
        call read_node(t, e, behind)
        call add_child(c, e)
      end if
      if (is_other) others = others + 1
      if (.not. is_other) count = count + 1
      if (behind == last) exit
      if (.not. is_symbol(behind, ',', ' ')) call reject(behind, 'needs a comma')
      t = behind + 1
    end do
    if (others > 1 .or. count > 1 .and. .not. is_word(name, 'wait') .and. .not. is_word(name, 'tile') .and. &
        .not. is_word(name, 'num_gangs')) call reject(first, 'only one number')
  end subroutine read_numbers

  subroutine read_queues(n, list)                    ! wait (1, 2) as a clause of the directive wait
    integer, intent(in) :: n, list
    integer :: t, c
    t = node(n)%token + 1
    if (.not. is_word(t, 'wait') .or. .not. is_symbol(t + 1, '(', ' ')) return
    call new_node(r_directive_clause, t, c)
    node(c)%type = k_numbers
    call read_clause(c, k_numbers, t + 2, closing(t + 1))
    call set_end(c, closing(t + 1) + 1)
    call add_child(list, c)
  end subroutine read_queues

  ! allocator (h), align (64) from first up to the token behind, or only h. The first child of c is the alignment, the second one the allocator
  subroutine read_placement(c, first, behind)
    integer, intent(in) :: c, first, behind
    integer :: t, e, alignment, allocator, rest
    call new_node(e_empty, first, alignment)
    call new_node(e_empty, first, allocator)
    t = first
    do while (t < behind)
      if (is_symbol(t, ',', ' ')) t = t + 1
      if (token(t)%value == w_align .and. is_symbol(t + 1, '(', ' ')) then
        call read_node(t + 2, alignment, rest)
        rest = rest + 1
      else if (token(t)%value == w_allocator .and. is_symbol(t + 1, '(', ' ')) then
        call read_node(t + 2, allocator, rest)
        rest = rest + 1
      else
        call read_node(t, e, rest)
        allocator = e
      end if
      t = max(rest, t + 1)
    end do
    call add_child(c, alignment)
    call add_child(c, allocator)
  end subroutine read_placement

  !> memspace (m), traits (t): h; h2, or h (t), h2. Three children of c for each allocator: the memory, the traits, the allocator
  subroutine read_allocators(c, first, last)
    integer, intent(in) :: c, first, last
    integer :: at, behind, colon, space, traits, allocator
    at = first
    do while (at < last)
      behind = at
      do while (behind < last .and. .not. is_symbol(behind, ';', ' '))
        behind = behind + 1
      end do
      call new_node(e_empty, at, space)
      call new_node(e_empty, at, traits)
      colon = colon_in(at, behind)
      do while (at < colon)
        if (.not. is_symbol(at + 1, '(', ' ')) call reject(at, 'needs memspace (...) or traits (...)')
        if (token(at)%value == w_memspace) then
          call read_value_of(at + 2, space)
        else if (token(at)%value == w_traits) then
          call read_value_of(at + 2, traits)
        else
          call reject(at, 'needs memspace (...) or traits (...)')
        end if
        at = closing(at + 1) + 1
        if (at < colon .and. .not. is_symbol(at, ',', ' ')) call reject(at, 'needs a comma')
        at = at + 1
      end do
      if (at >= behind) call reject(at, 'needs an allocator')
      if (token(at)%kind /= k_name) call reject(at, 'needs an allocator')
      call read_name_node(at, allocator)
      at = at + 1
      if (is_symbol(at, '(', ' ') .and. colon == 0) then
        call read_value_of(at + 1, traits)
        at = closing(at) + 1
      end if
      call add_child(c, space)
      call add_child(c, traits)
      call add_child(c, allocator)
      if (at < last) then
        if (.not. is_symbol(at, ',', ' ') .and. .not. is_symbol(at, ';', ' ')) call reject(at, 'needs a semicolon')
        at = at + 1
        if (at == last) call reject(at, 'needs an allocator')
      end if
    end do
  end subroutine read_allocators

  subroutine read_value_of(first, e)                 ! the text of (...), whose first token this is
    integer, intent(in) :: first
    integer, intent(out) :: e
    integer :: behind
    call read_node(first, e, behind)
    if (.not. is_symbol(behind, ')', ' ')) call reject(behind, 'needs )')
  end subroutine read_value_of

  subroutine read_name_node(t, e)
    integer, intent(in) :: t
    integer, intent(out) :: e
    call new_node(e_name, t, e)
    call set_end(e, t + 1)
  end subroutine read_name_node

  !> The directive allocate (a, b) allocator (h) as the clause allocate (allocator (h): a, b). behind: token behind (a, b)
  subroutine add_placement(n, behind, list)
    integer, intent(in) :: n, behind, list
    integer :: c, t, open
    call new_node(r_directive_clause, behind, c)
    node(c)%type = k_placement
    t = behind
    do while (token(t)%kind /= k_end)
      t = t + 1
    end do
    call set_end(c, t)
    call read_placement(c, behind, t)
    open = node(n)%token + 2
    if (behind > open) call read_items(c, open + 1, behind - 1)
    call add_child(list, c)
  end subroutine add_placement

  ! The variables in map (always, to: a, b%c, d(1:2)): nodes 0 with node%rank = -1
  subroutine read_names(c, first, last)
    integer, intent(in) :: c, first, last
    integer :: t, colon, depth, item
    logical :: begins
    colon = first - 1
    depth = 0
    do t = first, last - 1
      if (is_symbol(t, '(', ' ')) depth = depth + 1
      if (is_symbol(t, ')', ' ')) depth = depth - 1
      if (depth == 0 .and. is_symbol(t, ':', ' ')) colon = t
    end do
    depth = 0
    begins = .true.
    do t = colon + 1, last - 1
      if (begins .and. token(t)%kind == k_name) then
        call new_node(0, t, item)
        node(item)%rank = -1
        call add_child(c, item)
      end if
      if (is_symbol(t, '(', ' ')) depth = depth + 1
      if (is_symbol(t, ')', ' ')) depth = depth - 1
      begins = depth == 0 .and. is_symbol(t, ',', ' ')
    end do
  end subroutine read_names

  ! source: node%rank becomes 1. sink: i - 1, j: 2, with an expression for each loop. sink: omp_cur_iteration - 1: 3
  subroutine read_iteration(c, first, last)
    integer, intent(in) :: c, first, last
    integer :: w_source, w_sink, w_present, at, item, behind
    call enter_text(spelling, 'source', w_source)
    call enter_text(spelling, 'sink', w_sink)
    call enter_text(spelling, 'omp_cur_iteration', w_present)
    if (token(first)%kind /= k_name) return
    if (token(first)%value == w_source) node(c)%rank = 1
    if (token(first)%value /= w_sink .or. .not. is_symbol(first + 1, ':', ' ')) return
    node(c)%rank = 2
    at = first + 2
    if (token(at)%value == w_present .and. token(at)%kind == k_name) then
      node(c)%rank = 3
      return
    end if
    do while (at < last)
      call read_node(at, item, behind)
      call add_child(c, item)
      if (behind < last .and. .not. is_symbol(behind, ',', ' ')) call reject(behind, 'needs a comma')
      at = behind + 1
    end do
  end subroutine read_iteration

  subroutine read_value(c, first, last)
    integer, intent(in) :: c, first, last
    integer :: e, behind
    call read_node(first, e, behind)
    if (behind /= last) call reject(max(behind, first), 'the expression is not complete')
    call add_child(c, e)
  end subroutine read_value

  subroutine read_node(first, e, behind)
    integer, intent(in) :: first
    integer, intent(out) :: e, behind
    call new_node(0, first, e)
    call read_expression(first, behind)
    if (behind == 0) call reject(first, 'an expression is missing')
    e = e + 1
  end subroutine read_node

  ! a, b(1:3), /common/. A common block is a node of the kind 0 with its name
  subroutine read_items(c, first, last)
    integer, intent(in) :: c, first, last
    integer :: at, item, behind
    at = first
    do while (at < last)
      if (is_symbol(at, '/', ' ')) then
        if (token(at + 1)%kind /= k_name .or. .not. is_symbol(at + 2, '/', ' ')) &
          call reject(at + 1, 'needs the name of a common block')
        call new_node(0, at + 1, item)
        behind = at + 3
      else
        if (token(at)%kind /= k_name) call reject(at, 'needs a variable')
        call read_node(at, item, behind)
      end if
      call add_child(c, item)
      if (behind < last .and. .not. is_symbol(behind, ',', ' ')) call reject(behind, 'needs a comma')
      at = behind + 1
      if (at == last) call reject(last, 'needs a variable')
    end do
  end subroutine read_items

  subroutine read_linear(c, first, last)             ! linear(a, b: 2), linear(ref(a): 2), linear(a: step(2))
    integer, intent(in) :: c, first, last
    integer :: colon, step, at, behind
    integer :: w_step, w_val, w_ref, w_uval
    call enter_text(spelling, 'step', w_step)
    call enter_text(spelling, 'val', w_val)
    call enter_text(spelling, 'ref', w_ref)
    call enter_text(spelling, 'uval', w_uval)
    do at = first, last - 1
      if (token(at)%value == w_ref .or. token(at)%value == w_uval) then
        if (at == first .and. is_symbol(at + 1, '(', ' ') .or. at > colon_in(first, last) .and. colon_in(first, last) > 0 .and. &
            (is_symbol(at + 1, ',', ' ') .or. is_symbol(at - 1, ',', ' ') .and. at + 1 == last)) &
          call reject(first, 'only val at a loop')
      end if
    end do
    colon = colon_in(first, last)
    behind = last
    if (colon > 0) behind = colon
    step = colon                                     ! val, step (2)
    if (colon > 0) then
      if ((token(colon + 1)%value == w_val .or. token(colon + 1)%value == w_ref .or. token(colon + 1)%value == w_uval) .and. &
          is_symbol(colon + 2, ',', ' ')) step = colon + 2
    end if
    at = first
    if ((token(at)%value == w_val .or. token(at)%value == w_ref .or. token(at)%value == w_uval) .and. &
        is_symbol(at + 1, '(', ' ')) then
      at = at + 2
      behind = behind - 1
    end if
    call read_items(c, at, behind)
    if (colon == 0) return
    if (token(step + 1)%kind == k_name .and. is_symbol(step + 2, '(', ' ')) then
      if (token(step + 1)%value == w_step) then
        call read_node(step + 3, at, behind)
        node(c)%rank = at
        return
      end if
    end if
    if (token(colon + 1)%kind == k_name .and. colon + 2 == last) then
      if (token(colon + 1)%value == w_val .or. token(colon + 1)%value == w_ref .or. token(colon + 1)%value == w_uval) return
    end if
    call read_node(colon + 1, at, behind)
    node(c)%rank = at                                ! here a node: the step
  end subroutine read_linear

  ! ------ Constructs

  function has_directives(first, last) result(answer)            ! among these nodes
    integer, intent(in) :: first, last
    logical :: answer
    integer :: i
    answer = .true.
    do i = first, last
      if (node(i)%kind == r_directive_stmt) return
    end do
    answer = .false.
  end function has_directives

  recursive subroutine group_directives(parent)      ! in the lists of statements of a node and of everything in it
    integer, intent(in) :: parent
    integer :: child, before
    child = node(parent)%child
    before = 0
    do while (child > 0)
      if (node(child)%kind == r_directive_stmt) then
        call build(child)
      else if (node(child)%kind < 3000 .and. node(child)%child > 0) then
        call group_directives(child)
      end if
      before = child
      child = node(child)%next
    end do
    node(parent)%last = before
  end subroutine group_directives

  function is_section(n) result(answer)              ! the block belongs to the first section then
    integer, intent(in) :: n
    logical :: answer
    answer = n > 0
    if (answer) answer = node(n)%kind == r_directive_stmt
    if (answer) answer = is_word(node(n)%token + 1, 'section')
  end function is_section

  recursive subroutine build(n)                      ! node%next then is the statement behind the construct
    integer, intent(in) :: n
    integer :: codes(part_limit), count, t, list, first, inner, i, c, following, place, outer_scans
    logical :: is_end
    call read_name(n, codes, count, is_end, t)
    call new_node(0, (node(n)%token), list)
    if (is_end .and. codes(1) == d_other) then       ! end dispatch: no block of its own
      if (is_word(node(n)%token + 2, 'dispatch')) call check_end(name_word, name_words, t, .false., has_waited)
      call set_construct(n, d_other)
      return
    end if
    if (is_end) call reject(node(n)%token + 1, 'an end without its beginning')
    if (token(node(n)%token + 1)%value == w_scan .and. token(node(n)%token)%value == w_omp_directive) call check_scan(n)
    if (count == 0) then
      call set_construct(n, d_other)
      return
    end if
    if (is_symbol(t, '(', ' ') .and. count == 1) t = closing(t) + 1   ! critical (name), flush (a), allocate (a)
    is_openacc = token(node(n)%token)%value == w_acc_directive
    is_update = is_word(node(n)%token + 1, 'update')
    call check_clauses(name_word, name_words, t, is_openacc)
    call read_clauses(t, list)
    if (is_openacc .and. codes(1) == d_other) call read_queues(n, list)
    if (codes(1) == d_other .and. is_word(node(n)%token + 1, 'dispatch')) has_waited = clause_of(list, k_nowait) > 0
    if (codes(1) == d_other .and. token(node(n)%token + 1)%value == w_allocate) call add_placement(n, t, list)
    first = 0
    outer_scans = scans
    scans = -1
    if (has_scan(list)) then
      call check_scan_clauses(codes, count, list)
      scans = 0
    end if
    if (codes(1) < 30) then
      if (is_loop(codes(count))) then
        call take_loop(n, codes, count, list, first)
      else if (codes(1) == d_atomic) then
        call take_atomic(n, list, first)
      else if (codes(1) /= d_section .and. .not. (codes(1) == d_ordered .and. clause_of(list, k_depend) > 0)) then
        call take_block(n, codes, count, list, first)
      end if
    end if
    if (scans == 0) call reject(node(n)%token, 'needs scan in the loop')
    if (scans > 0 .and. first > 0) call check_perfect(n, list, first)
    if (scans > 0) call run_in_order(codes, count, list)
    scans = outer_scans
    following = node(n)%next
    node(n)%child = 0
    node(n)%last = 0
    call set_construct(n, codes(1))
    inner = n
    do i = 2, count
      call new_node(r_directive_construct, (node(n)%token), c)
      node(c)%type = codes(i)
      call add_body(inner, c)
      inner = c
    end do
    c = node(list)%child
    do while (c > 0)
      list = node(c)%next
      place = place_of((node(c)%type), c, codes, count)
      inner = n
      do i = 2, place
        inner = node(node(inner)%last)%child         ! its block is the last part so far
      end do
      call add_clause_to(inner, c)
      c = list
    end do
    inner = n
    do i = 2, count
      inner = node(node(inner)%last)%child
    end do
    if (first > 0) call add_body(inner, first)
    node(n)%next = following
    if (codes(count) == d_sections) call divide_sections(inner)
  end subroutine build

  function is_none(clause) result(answer)            ! default (none): the limits of the loop need not be listed
    integer, intent(in) :: clause
    logical :: answer
    integer :: none
    call enter_text(spelling, 'none', none)
    answer = node(clause)%type == k_default
    if (answer) answer = token(node(clause)%token + 2)%value == none
  end function is_none

  function has_scan(list) result(answer)             ! reduction (inscan, +: a)
    integer, intent(in) :: list
    logical :: answer
    integer :: c
    answer = .false.
    c = node(list)%child
    do while (c > 0 .and. .not. answer)
      if (node(c)%type == k_reduction) answer = token(node(c)%token + 2)%value == w_inscan
      c = node(c)%next
    end do
  end function has_scan

  subroutine check_scan_clauses(codes, count, list)
    integer, intent(in) :: codes(:), count, list
    integer :: i, c
    do i = 1, count
      if (codes(i) /= d_parallel .and. codes(i) /= d_do .and. codes(i) /= d_simd .or. .not. is_loop(codes(count))) &
        call reject(node(list)%token, 'inscan needs one of the loops do and simd')
    end do
    c = node(list)%child
    do while (c > 0)
      if (node(c)%type == k_ordered .or. node(c)%type == k_schedule) &
        call reject(node(c)%token, 'not together with inscan')
      if (node(c)%type == k_linear) call reject(node(c)%token, 'not together with inscan')
      if (node(c)%type == k_reduction) then
        if (token(node(c)%token + 2)%value /= w_inscan) call reject(node(c)%token, 'the other reduction has inscan')
      end if
      c = node(c)%next
    end do
  end subroutine check_scan_clauses

  subroutine check_perfect(n, list, first)           ! inscan with collapse (2): nothing stands between the loops
    integer, intent(in) :: n, list, first
    integer :: c, t, count, i, loop, s
    c = clause_of(list, k_collapse)
    if (c == 0) return
    t = node(c)%token + 2
    if (token(t)%kind /= k_integer .or. token(t)%length /= 1) return
    count = index('123456789', source_text%c(token(t)%place))
    loop = first
    do i = 2, count
      if (node(loop)%kind /= r_do_construct) return
      s = child_of_kind(loop, r_block)
      if (s == 0) return
      s = node(s)%child
      if (s == 0) return
      if (node(s)%kind /= r_do_construct .or. node(s)%next > 0) &
        call reject(node(n)%token, 'needs loops with nothing between them')
      loop = s
    end do
  end subroutine check_perfect

  subroutine check_scan(n)                           ! scan inclusive (a, b)
    integer, intent(in) :: n
    integer :: t
    if (scans < 0) call reject(node(n)%token, 'scan stands in no loop with inscan')
    if (scans > 0) call reject(node(n)%token, 'a second scan in the loop')
    scans = 1
    t = node(n)%token + 2
    if (token(t)%value /= w_inclusive .and. token(t)%value /= w_exclusive .or. .not. is_symbol(t + 1, '(', ' ')) &
      call reject(t, 'needs inclusive (...) or exclusive (...)')
    if (token(closing(t + 1) + 1)%kind /= k_end) call reject(closing(t + 1) + 1, 'text behind the end of the directive')
  end subroutine check_scan

  !> A loop with scan: one thread runs it, and the variable of the reduction is the shared one
  subroutine run_in_order(codes, count, list)
    integer, intent(inout) :: codes(:), count
    integer, intent(in) :: list
    integer :: c, before, i, kept
    logical :: has_parallel
    has_parallel = .false.
    kept = 0
    do i = 1, count
      if (codes(i) == d_parallel) has_parallel = .true.
      if (codes(i) == d_simd .and. (kept > 0 .or. i < count)) cycle
      kept = kept + 1
      codes(kept) = codes(i)
      if (codes(kept) == d_do) codes(kept) = d_single
      if (codes(kept) == d_simd) codes(kept) = d_assume
    end do
    count = kept
    before = 0
    c = node(list)%child
    do while (c > 0)                                 ! without what only loops have
      if (node(c)%type == k_reduction .and. has_parallel) then
        node(c)%type = k_shared
        node(c)%rank = 0
      end if
      if (node(c)%type == k_reduction .or. node(c)%type == k_schedule .or. node(c)%type == k_collapse .or. &
          node(c)%type == k_ordered .or. is_none(c) .or. node(c)%type == k_linear .or. node(c)%type == k_lastprivate .or. &
          node(c)%type == k_nowait .and. has_parallel) then
        if (before == 0) node(list)%child = node(c)%next
        if (before > 0) node(before)%next = node(c)%next
      else
        before = c
      end if
      c = node(c)%next
    end do
    node(list)%last = before
  end subroutine run_in_order

  subroutine set_construct(n, code)
    integer, intent(in) :: n, code
    node(n)%kind = r_directive_construct
    node(n)%type = code
  end subroutine set_construct

  subroutine add_body(n, first)                      ! first: of a list of statements
    integer, intent(in) :: n, first
    integer :: block, last
    call new_node(r_block, (node(first)%token), block)
    node(block)%child = first
    last = first
    do while (node(last)%next > 0)
      last = node(last)%next
    end do
    node(block)%last = last
    call add_child(n, block)
  end subroutine add_body

  subroutine add_clause_to(n, c)                     ! in front of the other parts, whose last one is the block
    integer, intent(in) :: n, c
    node(c)%next = node(n)%child
    node(n)%child = c
    if (node(n)%last == 0) node(n)%last = c
  end subroutine add_clause_to

  function is_loop(code) result(answer)
    integer, intent(in) :: code
    logical :: answer
    answer = code == d_do .or. code == d_simd .or. code == d_taskloop .or. code == d_distribute .or. code == d_loop .or. &
             code == d_tile
  end function is_loop

  ! Which part of a combined directive gets a clause
  function place_of(kind, c, codes, count) result(place)
    integer, intent(in) :: kind, c, codes(:), count
    integer :: place, i, w_parallel
    place = 1
    select case (kind)
    case (k_shared, k_default, k_threads, k_if, k_copyin, k_filter, k_map, k_word, k_expression, k_variables)
      do i = 1, count
        if (codes(i) == d_parallel) place = i
        if (codes(i) == d_master .and. kind == k_filter) then
          place = i
          return
        end if
      end do
      if (kind == k_map .or. kind == k_word .or. kind == k_expression .or. kind == k_variables) place = 1
      if (kind == k_if .and. node(c)%rank > 0) then
        call enter_text(spelling, 'parallel', w_parallel)
        if (token(node(c)%rank)%value /= w_parallel) place = 1
      end if
    case (k_allocators)                              ! target
      place = 1
    case (k_teams, k_limit)
      do i = 1, count
        if (codes(i) == d_teams) place = i
      end do
    case default                                     ! the innermost one, except for simd and master, which have no variables here
      place = count
      if ((codes(count) == d_simd .or. codes(count) == d_master) .and. count > 1) place = count - 1
    end select
  end function place_of

  ! Whether the statement n is the end of a directive. If so, its clauses are added
  function ends_with(n, codes, count, list) result(answer)
    integer, intent(in) :: n, codes(:), count, list
    logical :: answer, is_end
    integer :: own(part_limit), own_count, t, i
    answer = .false.
    if (n == 0) return
    if (node(n)%kind /= r_directive_stmt) return
    call read_name(n, own, own_count, is_end, t)
    if (.not. is_end .or. own_count /= count) return
    do i = 1, count
      if (own(i) /= codes(i)) return
    end do
    if (is_symbol(t, '(', ' ') .and. count == 1) t = closing(t) + 1
    is_openacc = token(node(n)%token)%value == w_acc_directive
    call check_end(name_word, name_words, t, is_openacc, clause_of(list, k_nowait) > 0)
    call read_clauses(t, list)
    answer = .true.
  end function ends_with

  recursive subroutine take_block(n, codes, count, list, first)  ! the statements up to the end
    integer, intent(in) :: n, codes(:), count, list
    integer, intent(out) :: first
    integer :: s, before
    logical :: is_last
    first = node(n)%next
    if (first == 0) call reject(node(n)%token, 'no end of the directive')
    if (node(first)%kind == r_block_construct .and. .not. is_openacc .and. &
        .not. (codes(count) == d_sections .and. is_section(node(first)%next))) then
      call group_directives(first)                   ! nothing but the block belongs to the directive, with or without an end
      s = node(first)%next
      if (ends_with(s, codes, count, list)) s = node(s)%next
      node(n)%next = s
      node(first)%next = 0
      return
    end if
    s = first
    before = 0
    do
      if (s == 0) call reject(node(n)%token, 'no end of the directive')
      is_last = ends_with(s, codes, count, list)
      if (is_last) exit
      if (node(s)%kind == r_directive_stmt) then
        call build(s)
      else if (node(s)%child > 0) then
        call group_directives(s)
      end if
      before = s
      s = node(s)%next
    end do
    node(n)%next = node(s)%next
    if (before == 0) then
      first = 0
    else
      node(before)%next = 0
    end if
  end subroutine take_block

  recursive subroutine take_loop(n, codes, count, list, first)
    integer, intent(in) :: n, codes(:), count, list
    integer, intent(out) :: first
    integer :: s
    first = node(n)%next
    if (first == 0) call reject(node(n)%token, 'needs a loop')
    if (node(first)%kind == r_directive_stmt) then
      call build(first)
      if (node(first)%kind /= r_directive_construct) call reject(node(n)%token, 'needs a loop')
      if (.not. is_loop(node(first)%type) .and. node(first)%type /= d_other) &
        call reject(node(first)%token, 'needs a loop')
    else if (node(first)%kind == r_do_construct) then
      call group_directives(first)
    else
      call reject(node(first)%token, 'needs a loop')
    end if
    s = node(first)%next
    node(first)%next = 0
    if (ends_with(s, codes, count, list)) s = node(s)%next
    node(n)%next = s
  end subroutine take_loop

  ! One assignment, or with capture two. A comparison is an if statement or construct
  recursive subroutine take_atomic(n, list, first)
    integer, intent(in) :: n, list
    integer, intent(out) :: first
    integer :: s, before, codes(1)
    codes(1) = d_atomic
    first = node(n)%next
    if (first == 0) call reject(node(n)%token, 'needs an assignment')
    if (node(first)%kind == r_block_construct) then
      call take_block(n, codes, 1, list, first)
      return
    end if
    s = first
    if (node(s)%kind == r_directive_stmt) call reject(node(s)%token, 'needs an assignment')
    if (clause_of(list, k_capture) > 0 .and. .not. has_else(s)) then
      if (node(s)%next == 0) call reject(node(s)%token, 'capture needs a second statement')
      if (.not. is_second(node(s)%next)) call reject(node(node(s)%next)%token, 'capture needs a second assignment')
      s = node(s)%next
    end if
    before = s
    s = node(s)%next
    node(before)%next = 0
    if (ends_with(s, codes, 1, list)) s = node(s)%next
    node(n)%next = s
  end subroutine take_atomic

  function is_second(n) result(answer)               ! of atomic capture
    integer, intent(in) :: n
    logical :: answer
    answer = node(n)%kind == r_assignment_stmt .or. node(n)%kind == r_if_stmt .or. node(n)%kind == r_if_construct
  end function is_second

  function has_else(n) result(answer)                ! if (x == e) then; x = d; else; v = x; end if
    integer, intent(in) :: n
    logical :: answer
    answer = node(n)%kind == r_if_construct
    if (answer) answer = child_of_kind(n, r_else_stmt) > 0
  end function has_else

  subroutine divide_sections(n)                      ! each section gets a construct of its own. The first one can have no directive
    integer, intent(in) :: n
    integer :: block, s, next, section, last
    block = child_of_kind(n, r_block)
    if (block == 0) return
    s = node(block)%child
    node(block)%child = 0
    node(block)%last = 0
    section = 0
    last = 0
    do while (s > 0)
      next = node(s)%next
      node(s)%next = 0
      if (node(s)%kind == r_directive_construct .and. node(s)%type == d_section) then
        section = s
        last = 0
        call add_child(block, section)
      else
        if (section == 0) then
          call new_node(r_directive_construct, (node(s)%token), section)
          node(section)%type = d_section
          call add_child(block, section)
        end if
        if (last == 0) then
          call add_body(section, s)
          last = node(section)%last
        else
          call add_child(last, s)
        end if
      end if
      s = next
    end do
  end subroutine divide_sections

end module directive_constructs
