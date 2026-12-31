! Which directives of OpenMP and OpenACC can stand in which constructs. Each part of a combined construct counts as one of its own.
module region_rules
  use fortran_tokens, only: token, spelling, source_text, k_end
  use requires_rules, only: note_device, check_ancestor, check_order_of_atomic
  use messages, only: object_to, complain
  use directive_constructs, only: d_section
  use tree, only: node
  use symbols, only: symbol, scope, current_scope
  use clause_rules, only: is_word, is_mark, is_name_in, find_clause_from, behind_brackets
  use directive_constructs, only: read_name, name_word, name_words, part_limit
  implicit none
  private
  public :: check_later_levels
  public :: check_region, enter_region, leave_region, has_regions, check_call_in_region, check_critical
  public :: region_clauses, regions, is_in, begins_with_omp, has_any_region
  public :: check_thread_variable
  public :: l_gang, l_worker, l_vector, l_seq

  integer, parameter :: region_limit = 200
  integer, parameter :: l_gang = 1, l_worker = 2, l_vector = 3, l_seq = 4      ! of loops

  ! The parts of the constructs around the present statement, the outer ones first
  integer :: region_word(region_limit)
  integer :: region_token(region_limit)              ! the one that says that it is a directive
  integer :: region_clauses(region_limit)            ! first token of the clauses
  integer :: region_plain(region_limit)              ! a directive ordered for statements in the loop, 0: none
  logical :: region_waits(region_limit)              ! the loop has ordered doacross
  logical :: is_openacc_region(region_limit)
  integer :: regions = 0
  integer, public :: own_tokens = 2000000000         ! those behind them were added for the values of variables
  integer, public :: loops = 0                       ! do constructs around the present statement

  integer, parameter :: later_limit = 1000
  integer :: later_token(later_limit), later_symbol(later_limit), later_level(later_limit), laters = 0     ! see check_later_levels

contains

  subroutine check_region(n)                         ! before its statements. n: directive
    integer, intent(in) :: n
    integer :: codes(part_limit), count, first
    logical :: is_end
    if (is_part(n) .or. is_first_section(n)) return
    call read_name(n, codes, count, is_end, first)
    if (is_end .or. count == 0) return
    if (is_word(node(n)%token, 'acc$directive')) then
      call check_openacc(n, first)
    else
      call check_openmp(n, first)
    end if
  end subroutine check_region

  subroutine enter_region(n)
    integer, intent(in) :: n
    integer :: codes(part_limit), count, first, i
    logical :: is_end
    if (is_part(n) .or. is_first_section(n)) return
    call read_name(n, codes, count, is_end, first)
    if (is_word(node(n)%token + 1, 'section')) return
    do i = 1, name_words
      if (regions == region_limit) return
      regions = regions + 1
      region_word(regions) = name_word(i)
      region_token(regions) = node(n)%token
      region_clauses(regions) = first
      region_plain(regions) = 0
      region_waits(regions) = .false.
      is_openacc_region(regions) = is_word(node(n)%token, 'acc$directive')
    end do
  end subroutine enter_region

  subroutine leave_region(n, around_it)              ! around_it: the construct around this one, 0: none
    integer, intent(in) :: n, around_it
    integer :: outer, t
    outer = 0
    if (is_first_section(n)) return
    if (around_it > 0) then
      if (.not. is_first_section(around_it)) outer = node(around_it)%token
    end if
    t = node(n)%token
    if (outer == t) return                           ! an inner part
    do while (regions > 0)
      if (region_token(regions) /= t) exit
      regions = regions - 1
    end do
    if (.not. is_word(t, 'acc$directive') .or. .not. is_word(t + 1, 'loop')) return
    if (.not. is_in(regions, 'parallel kernels serial loop ') .and. own_level() == 0) &
      call complain(t, 'needs a construct with a computation around it')
  end subroutine leave_region

  function is_first_section(n) result(answer)        ! without a directive. It has the token of its first statement
    integer, intent(in) :: n
    logical :: answer
    answer = node(n)%type == d_section
    if (answer) answer = .not. is_word(node(n)%token + 1, 'section')
  end function is_first_section

  function is_part(n) result(answer)                 ! no directive of its own
    integer, intent(in) :: n
    logical :: answer
    answer = .not. is_word(node(n)%token, 'omp$directive') .and. .not. is_word(node(n)%token, 'acc$directive')
    if (regions > 0) answer = answer .or. region_token(regions) == node(n)%token
  end function is_part

  function is_in(i, list) result(answer)             ! the region is one of these
    integer, intent(in) :: i
    character(len=*), intent(in) :: list
    logical :: answer
    answer = .false.
    if (i > 0) answer = is_name_in((region_word(i)), list)
  end function is_in

  function has_any_region(list) result(answer)       ! one of the regions around this place
    character(len=*), intent(in) :: list
    logical :: answer
    integer :: i
    answer = .false.
    do i = 1, regions
      if (is_in(i, list)) answer = .true.
    end do
  end function has_any_region

  ! ------ OpenMP

  subroutine check_openmp(n, first)                  ! first: token of the first clause
    integer, intent(in) :: n, first
    integer :: t, i, word, c
    t = node(n)%token
    word = name_word(1)
    if (is_name_in(word, 'cancel cancellation ')) then
      call check_cancel(t)
      if (regions == 0) return
    end if
    if (is_name_in(word, 'loop ')) then
      if (regions == 0 .and. find_clause_from(first, 'bind') == 0) &
        call complain(t, 'needs the clause bind, as no construct is around it')
      i = find_clause_from(first, 'bind')
      if (i > 0 .and. regions > 0) then
        if (is_word(i + 2, 'teams') .and. .not. is_in(regions, 'teams ')) call complain(i, 'needs the construct teams around it')
        if (is_word(i + 2, 'parallel') .and. is_in(regions, 'simd ')) call complain(i, 'not possible in the construct simd')
      end if
    end if
    if (is_name_in(word, 'ordered ') .and. is_dependence(first)) then
      if (.not. has_ordered(regions) .or. is_in(regions, 'simd ')) &
        call complain(t, 'needs a loop with the clause ordered around it')
      if (is_in(regions, 'do ')) call note_waiting()
      return
    end if
    if (is_name_in(word, 'target ')) call note_device(current_scope)
    c = find_clause_from(first, 'device')
    if (c > 0) then
      if (is_word(c + 2, 'ancestor') .and. is_mark(c + 3, ':')) &
        call check_ancestor(t, first, c, name_words == 1 .and. is_name_in(word, 'target '))
    end if
    if (is_name_in(word, 'atomic ')) call check_order_of_atomic(t, first)
    if (is_on_ancestor()) call complain(t, 'no construct of OpenMP is possible in target with ancestor')
    if (is_name_in(word, 'allocators allocate ')) call check_own_memory(t, first, is_name_in(word, 'allocators '))
    if (regions == 0) return
    if (is_openacc_region(regions)) return
    if (is_name_in(word, 'critical ')) call check_same_name(t, first)
    if (is_in(regions, 'workshare ')) then
      if (.not. is_name_in(word, 'critical atomic parallel error nothing ')) call complain(t, 'not possible in workshare')
      return
    end if
    if (is_name_in(word, 'flush error nothing scan assume allocators allocate interop depobj tile unroll dispatch ')) return
    if (is_name_in(word, 'interchange reverse stripe fuse split workdistribute ')) return
    if (is_in(regions, 'simd ')) then
      if (is_name_in(word, 'simd loop atomic ')) return
      if (is_name_in(word, 'ordered ') .and. find_clause_from(first, 'simd') > 0) return
      call complain(t, 'not possible in the construct simd')
    else if (is_concurrent(regions)) then
      if (.not. is_name_in(word, 'parallel loop simd ')) call complain(t, 'not possible in a loop with iterations in any order')
    else if (is_in(regions, 'teams ')) then
      if (.not. is_name_in(word, 'parallel loop distribute ')) call complain(t, 'not possible directly in the construct teams')
    else if (is_name_in(word, 'teams ')) then
      if (.not. is_in(regions, 'target ')) call complain(t, 'only possible in target or outside of all constructs')
    else if (is_name_in(word, 'distribute ')) then
      call complain(t, 'needs the construct teams around it')
    else if (is_name_in(word, 'do sections single workshare scope barrier ')) then
      call check_closely(t, 'do sections single workshare master masked critical ordered task taskloop ')
    else if (is_name_in(word, 'master masked ')) then
      call check_closely(t, 'do sections single workshare task taskloop ')
    else if (is_name_in(word, 'ordered ')) then
      call check_ordered(t, first)
    end if
  end subroutine check_openmp

  !> Memory on a device needs an allocator, unless requires dynamic_allocators stands in front (OpenMP 6.0, 8.2 and 8.6)
  subroutine check_own_memory(t, first, has_clauses)
    integer, intent(in) :: t, first
    logical, intent(in) :: has_clauses               ! allocators allocate (allocator (a), align (8): x)
    integer :: c, i
    logical :: is_given
    if (.not. has_any_region('target ')) then
      if (.not. is_for_device(t)) return
    end if
    do i = 1, t
      if (is_word(i, 'dynamic_allocators')) return
    end do
    if (.not. has_clauses) then
      if (find_clause_from(first, 'allocator') == 0) call complain(t, 'needs the clause allocator within target')
      return
    end if
    c = find_clause_from(first, 'allocate')
    if (c == 0) return
    is_given = .false.
    do i = c + 2, behind_brackets(c + 1) - 1
      if (is_word(i, 'allocator')) is_given = .true.
      if (is_mark(i, ':') .and. .not. is_word(c + 2, 'align')) is_given = .true.
    end do
    if (.not. is_given) call complain(t, 'needs an allocator within target')
  end subroutine check_own_memory

  function is_for_device(t) result(answer)           ! declare target stands between the head of the procedure and t
    integer, intent(in) :: t
    logical :: answer
    integer :: owner, i
    answer = .false.
    owner = scope(current_scope)%owner
    if (owner == 0) return
    do i = max(symbol(owner)%token, 1), t
      if (is_word(i, 'omp$declaration') .and. is_word(i + 1, 'declare') .and. is_word(i + 2, 'target')) answer = .true.
    end do
  end function is_for_device

  function is_concurrent(i) result(answer)           ! the iterations have no order
    integer, intent(in) :: i
    logical :: answer
    integer :: c, t
    answer = is_in(i, 'loop ')
    if (answer) return
    if (.not. is_in(i, 'do distribute simd ')) return
    c = find_clause_from(region_clauses(i), 'order')
    if (c == 0) return
    do t = c, behind_brackets(c + 1)
      if (is_word(t, 'concurrent')) answer = .true.
    end do
  end function is_concurrent

  subroutine check_closely(t, list)                  ! in the threads of the same team
    integer, intent(in) :: t
    character(len=*), intent(in) :: list
    integer :: i
    do i = regions, 1, -1
      if (is_in(i, list)) then
        call object_to(t, 'not possible in this construct, as not all threads of the team come here')
        return
      end if
      if (is_in(i, 'parallel teams target distribute ')) then
        if (.not. is_data_region(i)) return
      end if
    end do
  end subroutine check_closely

  function is_data_region(i) result(answer)          ! target data, which has no threads of its own
    integer, intent(in) :: i
    logical :: answer
    answer = .false.
    if (i < regions) answer = region_token(i + 1) == region_token(i) .and. is_in(i + 1, 'data ')
  end function is_data_region

  function is_dependence(first) result(answer)       ! ordered as a statement
    integer, intent(in) :: first
    logical :: answer
    answer = find_clause_from(first, 'depend') > 0 .or. find_clause_from(first, 'doacross') > 0
  end function is_dependence

  function has_ordered(i) result(answer)             ! a loop with this clause
    integer, intent(in) :: i
    logical :: answer
    integer :: k
    answer = .false.
    k = i
    if (is_in(k, 'simd ') .and. k > 1) k = k - 1     ! do simd
    if (is_in(k, 'do ')) answer = find_clause_from(region_clauses(k), 'ordered') > 0
  end function has_ordered

  subroutine check_ordered(t, first)
    integer, intent(in) :: t, first
    integer :: i
    if (find_clause_from(first, 'simd') > 0) then
      call complain(t, 'needs the construct simd around it')
      return
    end if
    do i = regions, 1, -1
      if (is_in(i, 'critical ordered task taskloop ')) then
        call complain(t, 'not possible in this construct')
        return
      else if (is_in(i, 'do ')) then
        if (.not. has_ordered(i)) call complain(t, 'the loop around it needs the clause ordered')
        if (region_plain(i) == 0) region_plain(i) = t
        if (region_waits(i)) call complain(t, 'the loop has ordered with doacross or depend too')
        if (number_in((region_clauses(i)), 'ordered') > number_in((region_clauses(i)), 'collapse')) &
          call complain(t, 'the numbers of ordered and collapse of the loop differ')
        return
      else if (is_in(i, 'parallel target teams distribute ')) then
        if (is_data_region(i)) cycle
        call complain(t, 'needs a loop with the clause ordered around it')
        return
      end if
    end do
  end subroutine check_ordered

  subroutine note_waiting()                          ! ordered doacross in the present loop
    if (region_plain(regions) > 0) call complain((region_plain(regions)), 'the loop has ordered with doacross or depend too')
    if (.not. region_waits(regions) .and. find_clause_from(region_clauses(regions), 'linear') > 0) &
      call complain((region_token(regions)), 'linear is not possible, as an iteration waits for another one')
    region_waits(regions) = .true.
  end subroutine note_waiting

  function number_in(first, clause) result(value)    ! ordered (2). Without a number 1
    integer, intent(in) :: first
    character(len=*), intent(in) :: clause
    integer :: value, c
    value = 1
    c = find_clause_from(first, clause)
    if (c == 0) return
    if (.not. is_mark(c + 1, '(') .or. .not. is_mark(c + 3, ')')) return
    if (token(c + 2)%length /= 1) return
    c = index('123456789', source_text%c(token(c + 2)%place))
    if (c > 0) value = c
  end function number_in

  function is_on_ancestor() result(answer)           ! target device (ancestor: 1)
    logical :: answer
    integer :: i, c
    answer = .false.
    do i = 1, regions
      if (.not. is_in(i, 'target ')) cycle
      c = find_clause_from(region_clauses(i), 'device')
      if (c > 0) answer = answer .or. is_word(c + 2, 'ancestor') .and. is_mark(c + 3, ':')
    end do
  end function is_on_ancestor

  !> A variable that each thread has for itself stands at the token t
  subroutine check_thread_variable(t)
    integer, intent(in) :: t
    integer :: i, k
    if (t > own_tokens) return
    do i = regions, 1, -1
      if (is_openacc_region(i)) return
      k = region_clauses(i)
      do while (k < t .and. token(k)%kind /= k_end)
        k = k + 1
      end do
      if (k == t) return                             ! in a clause
      if (is_in(i, 'do simd distribute ') .and. is_concurrent(i)) then
        call complain(t, 'threadprivate in a loop with iterations in any order')
        return
      end if
      if (is_in(i, 'task ')) then
        if (find_clause_from(region_clauses(i), 'untied') > 0) call complain(t, 'threadprivate in a task that changes its thread')
        return
      end if
      if (is_in(i, 'parallel ')) return
    end do
  end subroutine check_thread_variable

  subroutine check_same_name(t, first)               ! a thread would wait for itself
    integer, intent(in) :: t, first
    integer :: i, name, other
    name = critical_name(first)
    do i = 1, regions
      if (.not. is_in(i, 'critical ')) cycle
      other = critical_name((region_clauses(i)))
      if (other == name) call object_to(t, 'stands in a critical construct with the same name')
    end do
  end subroutine check_same_name

  function critical_name(first) result(name)         ! 0: none
    integer, intent(in) :: first
    integer :: name
    name = 0
    if (is_mark(first, '(')) name = token(first + 1)%value
  end function critical_name

  subroutine check_cancel(t)                         ! cancel parallel, cancellation point do
    integer, intent(in) :: t
    integer :: what
    logical :: is_right
    what = t + 2
    if (is_word(what, 'point')) what = what + 1
    is_right = .true.
    if (is_word(what, 'parallel')) then
      is_right = is_in(regions, 'parallel ')
    else if (is_word(what, 'do')) then
      is_right = is_in(regions, 'do ')
    else if (is_word(what, 'sections')) then
      is_right = is_in(regions, 'sections ')
    else if (is_word(what, 'taskgroup')) then
      is_right = is_in_taskgroup()
    end if
    if (.not. is_right) call complain(t, 'needs the construct that it names around it')
  end subroutine check_cancel

  function is_in_taskgroup() result(answer)          ! in a task of it. taskloop has one of its own
    logical :: answer
    integer :: i
    answer = .false.
    if (.not. is_in(regions, 'task taskloop ')) return
    do i = regions, 1, -1
      answer = is_in(i, 'taskgroup ')
      if (is_in(i, 'taskloop ')) answer = find_clause_from(region_clauses(i), 'nogroup') == 0
      if (answer .or. is_in(i, 'parallel teams target ')) return
    end do
    answer = .true.                                  ! perhaps in the procedure that called this one
  end function is_in_taskgroup

  ! ------ OpenACC

  subroutine check_openacc(n, first)
    integer, intent(in) :: n, first
    integer :: t, i, word
    logical :: is_loop
    t = node(n)%token
    word = name_word(1)
    if (is_name_in(word, 'wait atomic ')) return
    is_loop = is_name_in(word, 'loop ')
    if (is_name_in(word, 'cache ')) then
      if (loops == 0) call complain(t, 'only possible in a loop')
      return
    end if
    if (is_loop) then
      call check_levels(t, first)
      call check_numbers(first)
      return
    end if
    if (name_words > 1 .and. is_name_in(word, 'parallel serial ')) call check_numbers(first)
    do i = 1, regions
      if (is_openacc_region(i) .and. is_in(i, 'parallel kernels serial loop ')) then
        call complain(t, 'not possible in a construct with a computation')
        return
      end if
    end do
  end subroutine check_openacc

  subroutine check_numbers(first)                    ! gang (2) in a loop: only kernels has them there
    integer, intent(in) :: first
    if (is_in_kernels()) return
    call check_number(find_clause_from(first, 'gang'))
    call check_number(find_clause_from(first, 'worker'))
    call check_number(find_clause_from(first, 'vector'))
  end subroutine check_numbers

  subroutine check_number(c)                         ! c: clause, 0: none
    integer, intent(in) :: c
    integer :: i, last
    if (c == 0) return
    if (.not. is_mark(c + 1, '(')) return
    last = behind_brackets(c + 1) - 1
    i = c + 2
    do while (i < last)
      if (.not. is_word(i, 'static')) call complain(i, 'the number belongs to the construct with the computation')
      do while (i < last .and. .not. is_mark(i, ','))
        if (is_mark(i, '(')) then
          i = behind_brackets(i)
        else
          i = i + 1
        end if
      end do
      i = i + 1
    end do
  end subroutine check_number

  subroutine find_levels(first, outer, inner)        ! of a loop: the outermost and the innermost of gang, worker, vector. 0: none
    integer, intent(in) :: first
    integer, intent(out) :: outer, inner
    outer = 0
    inner = 0
    if (find_clause_from(first, 'vector') > 0) outer = l_vector
    inner = outer
    if (find_clause_from(first, 'worker') > 0) outer = l_worker
    if (inner == 0) inner = outer
    if (find_clause_from(first, 'gang') > 0) outer = l_gang
    if (inner == 0) inner = outer
  end subroutine find_levels

  subroutine check_levels(t, first)                  ! gang contains worker, and worker vector
    integer, intent(in) :: t, first
    integer :: outer, inner, i, around_outer, around_inner
    logical :: is_kernels
    call find_levels(first, outer, inner)
    if (own_level() == l_gang .and. regions == 0 .and. find_clause_from(first, 'reduction') > 0) then
      if (outer == l_gang .or. outer == 0 .and. find_clause_from(first, 'seq') == 0) &
        call complain(t, 'a reduction of all gangs needs the construct with the computation around the loop')
    end if
    if (outer == 0) return
    if (outer < own_level()) call complain(t, 'the procedure has a level below this one')
    is_kernels = is_in_kernels()
    do i = regions, 1, -1
      if (.not. is_in(i, 'loop ')) cycle
      call find_levels((region_clauses(i)), around_outer, around_inner)
      if (around_outer == 0) cycle
      if (.not. is_kernels .and. outer <= around_inner .or. has_same(first, (region_clauses(i)))) &
        call complain(t, 'the loop around it already uses this level or one below it')
      return
    end do
  end subroutine check_levels

  function is_in_kernels() result(answer)            ! the compiler can change the levels there
    logical :: answer
    integer :: i
    answer = .false.
    do i = 1, regions
      if (is_in(i, 'kernels ')) answer = .true.
    end do
  end function is_in_kernels

  function own_level() result(level)                 ! of the procedure with this statement
    integer :: level, p
    level = 0
    p = current_scope
    do while (p > 0)
      if (.not. scope(p)%is_block) exit
      p = scope(p)%outer
    end do
    if (p == 0) return
    if (scope(p)%owner > 0) level = mod(symbol(scope(p)%owner)%level, 10)
  end function own_level

  function has_same(first, second) result(answer)    ! a level of both loops
    integer, intent(in) :: first, second
    logical :: answer
    answer = find_clause_from(first, 'gang') > 0 .and. find_clause_from(second, 'gang') > 0
    if (.not. answer) answer = find_clause_from(first, 'worker') > 0 .and. find_clause_from(second, 'worker') > 0
    if (.not. answer) answer = find_clause_from(first, 'vector') > 0 .and. find_clause_from(second, 'vector') > 0
  end function has_same

  subroutine check_critical(t)                       ! the construct critical of Fortran
    integer, intent(in) :: t
    integer :: i
    do i = 1, regions
      if (is_openacc_region(i)) then
        call complain(t, 'not possible in a construct of OpenACC')
        return
      end if
    end do
  end subroutine check_critical

  ! ------ Calls

  function has_regions() result(answer)
    logical :: answer
    answer = regions > 0
    if (.not. answer) answer = own_level() > 0
  end function has_regions

  subroutine check_later_levels()                    ! when all procedures of the file are known
    integer :: i, level
    do i = 1, laters
      level = mod(symbol(later_symbol(i))%level, 10)
      if (level > 0 .and. level < l_seq .and. level <= later_level(i)) &
        call complain(later_token(i), 'a loop around the call already uses the level of the procedure or one below it')
    end do
    laters = 0
  end subroutine check_later_levels

  !> At the token t a procedure is called. description: its interface, 0: not known
  subroutine check_call_in_region(t, s, description)
    integer, intent(in) :: t, s, description
    integer :: level, i, outer, inner
    if (description > 0) then
      level = mod(symbol(description)%level, 10)
      if (level == 0 .and. regions > 0 .and. laters < later_limit) then          ! its directive can follow
        do i = regions, 1, -1
          if (.not. is_in(i, 'loop ')) cycle
          call find_levels((region_clauses(i)), outer, inner)
          if (outer == 0 .or. is_in_kernels()) exit
          laters = laters + 1
          later_token(laters) = t
          later_symbol(laters) = description
          later_level(laters) = inner
          exit
        end do
      end if
      if (level > 0 .and. level < own_level()) call complain(t, 'the called procedure has a level above this one')
      if (level > 0 .and. level < l_seq .and. .not. is_in_kernels()) then
        do i = regions, 1, -1
          if (.not. is_in(i, 'loop ')) cycle
          call find_levels((region_clauses(i)), outer, inner)
          if (outer == 0) cycle
          if (level <= inner) call complain(t, 'a loop around the call already uses the level of the procedure or one below it')
          exit
        end do
      end if
    end if
    if (regions == 0) return
    if (is_openacc_region(regions)) return
    if (is_on_ancestor() .and. begins_with_omp((symbol(s)%name))) then
      if (symbol(s)%is_external .or. is_of_openmp(s)) call complain(t, 'a procedure of omp_lib in target with ancestor')
      return
    end if
    if (.not. is_of_openmp(s)) return
    if (is_concurrent(regions)) then
      call complain(t, 'a procedure of omp_lib in a loop with iterations in any order')
    else if (is_in(regions, 'teams ')) then
      if (.not. is_name_in((symbol(s)%name), 'omp_get_num_teams omp_get_team_num ')) &
        call complain(t, 'a procedure of omp_lib directly in the construct teams')
    end if
  end subroutine check_call_in_region

  function is_of_openmp(s) result(answer)
    integer, intent(in) :: s
    logical :: answer
    integer :: owner
    answer = begins_with_omp((symbol(s)%name))
    if (.not. answer .or. symbol(s)%is_external .or. symbol(s)%scope == 0) return
    owner = scope(symbol(s)%scope)%owner
    answer = .false.
    if (owner > 0) answer = is_name_in((symbol(owner)%name), 'omp_lib ffc_rt_omp_lib ')
  end function is_of_openmp

  function begins_with_omp(name) result(answer)      ! these names are reserved for it
    integer, intent(in) :: name
    logical :: answer
    integer :: first
    first = spelling%first(name)
    answer = .false.
    if (spelling%first(name + 1) - first < 5) return
    answer = spelling%text%c(first) == 'o' .and. spelling%text%c(first + 1) == 'm' .and. spelling%text%c(first + 2) == 'p' .and. &
             spelling%text%c(first + 3) == '_'
  end function begins_with_omp

end module region_rules
