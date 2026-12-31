! Which clauses a directive of OpenMP or OpenACC takes, how often, and which of them exclude each other. Everything here follows
! from the tokens of the directive, before names have a meaning. A combined directive takes the clauses of its parts.
module clause_rules
  use fortran_tokens, only: token, spelling, symbol_code, k_name, k_symbol, k_end
  use messages, only: reject
  implicit none
  private
  public :: is_word, is_mark, is_one_of, is_name_in, behind_brackets, colon_before, check_clauses, check_end, find_clause, &
            find_clause_from

  ! The clauses of the directive that was checked last
  integer, parameter :: clause_limit = 200
  integer :: place(clause_limit), clauses = 0
  character(len=40) :: directive                     ! its name, or a part of it
  character(len=24) :: clause
  logical :: is_known, is_taken

contains

  function is_word(t, text) result(answer)           ! the token is this name
    integer, intent(in) :: t
    character(len=*), intent(in) :: text
    logical :: answer
    answer = .false.
    if (token(t)%kind /= k_name) return
    answer = is_text(token(t)%value, text)
  end function is_word

  function is_text(name, text) result(answer)
    integer, intent(in) :: name
    character(len=*), intent(in) :: text
    logical :: answer
    integer :: i, first
    answer = .false.
    first = spelling%first(name)
    if (spelling%first(name + 1) - first /= len(text)) return
    do i = 1, len(text)
      if (spelling%text%c(first + i - 1) /= text(i:i)) return
    end do
    answer = .true.
  end function is_text

  function is_mark(t, letter) result(answer)         ! the token is this symbol of one letter
    integer, intent(in) :: t
    character(len=1), intent(in) :: letter
    logical :: answer
    answer = token(t)%kind == k_symbol .and. token(t)%value == symbol_code(letter, ' ')
  end function is_mark

  function behind_brackets(t) result(r)              ! the token behind the ) of the ( at t
    integer, intent(in) :: t
    integer :: r, depth
    depth = 0
    r = t
    do while (token(r)%kind /= k_end)
      if (is_mark(r, '(')) depth = depth + 1
      if (is_mark(r, ')')) depth = depth - 1
      r = r + 1
      if (depth == 0) return
    end do
    call reject(r, 'the statement is not complete')
  end function behind_brackets

  function colon_before(first, last) result(t)       ! the first : outside of brackets in front of the token last, 0: none
    integer, intent(in) :: first, last
    integer :: t, depth
    depth = 0
    do t = first, last - 1
      if (is_mark(t, '(')) depth = depth + 1
      if (is_mark(t, ')')) depth = depth - 1
      if (depth == 0 .and. is_mark(t, ':')) return
    end do
    t = 0
  end function colon_before

  ! ------ The table

  subroutine row(name, list)                         ! a directive and its clauses, with a blank behind each
    character(len=*), intent(in) :: name, list
    if (directive /= name) return
    is_known = .true.
    if (stands_in(list)) is_taken = .true.
  end subroutine row

  function stands_in(list) result(answer)            ! the present clause
    character(len=*), intent(in) :: list
    logical :: answer
    answer = has_text(list, clause)
  end function stands_in

  function is_one_of(t, list) result(answer)         ! the token is one of the names in a text with a blank behind each one
    integer, intent(in) :: t
    character(len=*), intent(in) :: list
    logical :: answer
    answer = .false.
    if (token(t)%kind == k_name) answer = is_name_in((token(t)%value), list)
  end function is_one_of

  function is_name_in(name, list) result(answer)
    integer, intent(in) :: name
    character(len=*), intent(in) :: list
    logical :: answer
    character(len=24) :: text
    call set_text(name, text)
    answer = has_text(list, text)
  end function is_name_in

  function find_clause_from(first, text) result(t)   ! of a directive whose first clause stands at first. 0: not there
    integer, intent(in) :: first
    character(len=*), intent(in) :: text
    integer :: t
    t = first
    do while (token(t)%kind /= k_end)
      if (is_word(t, text)) return
      if (is_mark(t, '(')) then
        t = behind_brackets(t)
      else
        t = t + 1
      end if
    end do
    t = 0
  end function find_clause_from

  function has_text(list, text) result(answer)
    character(len=*), intent(in) :: list, text
    logical :: answer
    integer :: first, last
    answer = .false.
    first = 1
    do while (first <= len(list) .and. .not. answer)
      last = first
      do while (list(last:last) /= ' ' .and. last < len(list))
        last = last + 1
      end do
      answer = list(first:last) == text
      first = last + 1
    end do
  end function has_text

  subroutine openmp_clauses()
    call row('parallel', 'allocate copyin default firstprivate if num_threads private proc_bind reduction shared message severity ')
    call row('do', 'allocate collapse firstprivate lastprivate linear nowait order ordered private reduction schedule ')
    call row('sections', 'allocate firstprivate lastprivate nowait private reduction ')
    call row('section', ' ')
    call row('single', 'allocate copyprivate firstprivate nowait private ')
    call row('workshare', 'nowait ')
    call row('scope', 'allocate firstprivate nowait private reduction ')
    call row('master', ' ')
    call row('masked', 'filter ')
    call row('critical', 'hint ')
    call row('ordered', 'depend doacross simd threads ')
    call row('simd', 'aligned collapse if lastprivate linear nontemporal order private reduction safelen simdlen ')
    call row('loop', 'bind collapse lastprivate order private reduction ')
    call row('distribute', 'allocate collapse dist_schedule firstprivate lastprivate order private ')
    call row('teams', 'allocate default firstprivate if num_teams private reduction shared thread_limit ')
    call row('task', 'affinity allocate default depend detach final firstprivate if in_reduction mergeable priority private ')
    call row('task', 'shared threadset untied ')
    call row('taskloop', 'allocate collapse default final firstprivate grainsize if in_reduction lastprivate mergeable nogroup ')
    call row('taskloop', 'num_tasks priority private reduction shared threadset untied ')
    call row('taskgroup', 'allocate task_reduction ')
    call row('taskwait', 'depend nowait ')
    call row('target', 'allocate defaultmap depend device device_type dyn_groupprivate firstprivate has_device_addr if ')
    call row('target', 'in_reduction is_device_ptr map nowait private thread_limit uses_allocators ')
    call row('target data', 'affinity allocate default depend detach device firstprivate if in_reduction map mergeable ')
    call row('target data', 'nogroup nowait priority private shared use_device_addr use_device_ptr ')
    call row('target enter data', 'depend device if map nowait priority ')
    call row('target exit data', 'depend device if map nowait priority ')
    call row('target update', 'depend device from if nowait priority to ')
    call row('cancel', 'if ')
    call row('flush', 'acq_rel acquire release seq_cst memscope ')
    call row('error', 'at message severity ')
    call row('interop', 'depend destroy device init nowait use ')
    call row('dispatch', 'depend device has_device_addr interop is_device_ptr nocontext novariants nowait ')
    call row('atomic', 'acq_rel acquire capture compare fail hint memscope read relaxed release seq_cst update weak write ')
    call row('tile', 'sizes ')
    call row('stripe', 'sizes ')
    call row('unroll', 'full partial ')
    call row('interchange', 'permutation ')
    call row('assume', 'absent contains holds no_openmp no_openmp_constructs no_openmp_routines no_parallelism ')
    call row('allocators', 'allocate ')
    call row('allocate', 'align allocator ')
    call row('depobj', 'depend destroy init update ')
  end subroutine openmp_clauses

  subroutine openacc_clauses()
    call data_row('parallel')
    call row('parallel', 'async firstprivate num_gangs num_workers private reduction self vector_length wait ')
    call data_row('kernels')
    call row('kernels', 'async num_gangs num_workers self vector_length wait ')
    call data_row('serial')
    call row('serial', 'async firstprivate private reduction self wait ')
    call data_row('data')
    call row('data', 'async wait ')
    call row('host_data', 'if if_present use_device ')
    call row('loop', 'auto collapse device_type dtype gang independent private reduction seq tile vector worker ')
    call row('enter data', 'async attach copyin create if pcopyin pcreate present_or_copyin present_or_create wait ')
    call row('exit data', 'async copyout delete detach finalize if pcopyout present_or_copyout wait ')
    call row('update', 'async device device_type dtype host if if_present self wait ')
    call row('wait', 'async if ')
    call row('atomic', 'capture if read update write ')
    call row('cache', ' ')
    call row('routine', 'bind device_type dtype gang nohost seq vector worker ')
    call row('declare', 'copy copyin copyout create device_resident deviceptr link pcopy pcopyin pcopyout pcreate present ')
    call row('declare', 'present_or_copy present_or_copyin present_or_copyout present_or_create ')
  end subroutine openacc_clauses

  subroutine data_row(name)
    character(len=*), intent(in) :: name
    call row(name, 'attach copy copyin copyout create default deviceptr if no_create pcopy pcopyin pcopyout pcreate present ')
    call row(name, 'present_or_copy present_or_copyin present_or_copyout present_or_create device_type dtype ')
  end subroutine data_row

  function can_repeat(is_openacc) result(answer)     ! lists, and what has another meaning in another place
    logical, intent(in) :: is_openacc
    logical :: answer
    answer = stands_in('private firstprivate shared copyin copyprivate lastprivate reduction in_reduction task_reduction linear ')
    if (answer) return
    if (is_openacc) then
      answer = stands_in('attach copy copyout create deviceptr no_create pcopy pcopyin pcopyout pcreate present present_or_copy ')
      if (answer) return
      answer = stands_in('present_or_copyin present_or_copyout present_or_create use_device device host delete detach wait ')
      if (answer) return
      answer = stands_in('device_type dtype self device_resident link ')
    else
      answer = stands_in('aligned nontemporal map to from depend doacross affinity allocate uses_allocators defaultmap ')
      if (answer) return
      answer = stands_in('holds absent contains use_device_ptr use_device_addr is_device_ptr has_device_addr init use destroy if ')
    end if
  end function can_repeat

  ! ------ The checks

  subroutine set_text(name, text)                    ! a name as a text
    integer, intent(in) :: name
    character(len=24), intent(out) :: text
    integer :: i, first
    text = ' '
    first = spelling%first(name)
    do i = 1, min(24, spelling%first(name + 1) - first)
      text(i:i) = spelling%text%c(first + i - 1)
    end do
  end subroutine set_text

  subroutine add_part(name, length)                  ! to the name of the directive
    integer, intent(in) :: name
    integer, intent(inout) :: length                 ! of the text until now
    integer :: i, first
    if (length > 0) length = length + 1
    first = spelling%first(name)
    do i = first, spelling%first(name + 1) - 1
      length = length + 1
      if (length <= len(directive)) directive(length:length) = spelling%text%c(i)
    end do
  end subroutine add_part

  subroutine find_row(is_openacc)
    logical, intent(in) :: is_openacc
    if (is_openacc) call openacc_clauses()
    if (.not. is_openacc) call openmp_clauses()
  end subroutine find_row

  !> Whether the directive with these words takes the clause. If it has no row of its own, each word is a directive
  subroutine look_up(words, count, is_openacc)
    integer, intent(in) :: words(:), count
    logical, intent(in) :: is_openacc
    integer :: i, length
    is_known = .false.
    is_taken = .false.
    directive = ' '
    length = 0
    do i = 1, count
      call add_part(words(i), length)
      if (i == 1 .and. is_text(words(1), 'cancel')) exit
    end do
    call find_row(is_openacc)
    if (is_known) return
    do i = 1, count
      directive = ' '
      length = 0
      call add_part(words(i), length)
      call find_row(is_openacc)
    end do
    if (is_openacc .or. .not. is_taken) return
    if (clause == 'nowait' .and. .not. is_text(words(1), 'target') .and. has_part(words, count, 'parallel')) is_taken = .false.
    if (clause == 'copyin' .and. is_text(words(1), 'target')) is_taken = .false.
    if (clause == 'in_reduction' .and. is_text(words(1), 'parallel')) is_taken = .false.
    if (has_part(words, count, 'distribute') .and. has_part(words, count, 'parallel')) then
      if (clause == 'ordered') is_taken = .false.
      if (clause == 'linear' .and. .not. has_part(words, count, 'simd')) is_taken = .false.
    end if
  end subroutine look_up

  function has_part(words, count, text) result(answer)
    integer, intent(in) :: words(:), count
    character(len=*), intent(in) :: text
    logical :: answer
    integer :: i
    answer = .false.
    do i = 1, count
      if (is_text(words(i), text)) answer = .true.
    end do
  end function has_part

  function find_clause(text) result(t)               ! its first token in the directive that was checked last, 0: it has none
    character(len=*), intent(in) :: text
    integer :: t, i
    t = 0
    do i = clauses, 1, -1
      if (is_word((place(i)), text)) t = place(i)
    end do
  end function find_clause

  !> words: those of the name. first: the token behind them
  subroutine check_clauses(words, count, first, is_openacc)
    integer, intent(in) :: words(:), count, first
    logical, intent(in) :: is_openacc
    integer :: t, i
    clauses = 0
    t = first
    do while (token(t)%kind /= k_end)
      if (is_mark(t, ',')) t = t + 1
      if (token(t)%kind /= k_name) call reject(t, 'needs a clause')
      call set_text(token(t)%value, clause)
      call look_up(words, count, is_openacc)
      if (is_known .and. .not. is_taken) call reject(t, 'this directive has no such clause')
      do i = 1, clauses
        if (token(place(i))%value /= token(t)%value) cycle
        if (.not. can_repeat(is_openacc)) call reject(t, 'the clause stands there twice')
      end do
      if (clauses < clause_limit) then
        clauses = clauses + 1
        place(clauses) = t
      end if
      t = t + 1
      if (.not. is_openacc .and. is_mark(t, '(')) call check_iterator(t + 1)
      if (is_mark(t, '(')) t = behind_brackets(t)
    end do
    if (is_openacc) then
      call check_openacc(words, first)
    else
      call check_openmp(words, count, first)
    end if
  end subroutine check_clauses

  !> iterator (integer :: i = 1: 10: 2, j = 1: 5) at token t. iterator (3) is an element of an array
  subroutine check_iterator(t)
    integer, intent(in) :: t
    integer :: k, start, last, equal, colon, colons
    if (.not. is_word(t, 'iterator') .or. .not. is_mark(t + 1, '(')) return
    last = behind_brackets(t + 1) - 1
    start = t + 2
    do while (start < last)
      equal = 0
      colon = 0
      colons = 0
      k = start
      do while (k < last .and. .not. is_mark(k, ','))
        if (token(k)%kind == k_symbol .and. token(k)%value == symbol_code(':', ':')) then
          start = k + 1
          colons = k
        end if
        if (is_mark(k, '=')) equal = k
        if (is_mark(k, ':') .and. colon == 0) colon = k
        if (is_mark(k, '(') .or. is_mark(k, '[')) then
          k = behind_brackets(k)
        else
          k = k + 1
        end if
      end do
      if (equal == 0 .and. colons == 0) return
      if (equal /= start + 1 .or. token(start)%kind /= k_name) call reject(start, 'an iterator needs a name and =')
      if (colon <= equal + 1 .or. colon + 1 >= k) call reject(equal, 'an iterator needs a first and a last value')
      start = k + 1
    end do
    if (.not. is_mark(last + 1, ':') .and. .not. is_mark(last + 1, ',')) call reject(last + 1, 'needs : behind the iterator')
  end subroutine check_iterator

  subroutine exclude(one, other)                     ! both in one directive are wrong
    character(len=*), intent(in) :: one, other
    integer :: a, b
    a = find_clause(one)
    b = find_clause(other)
    if (a > 0 .and. b > 0) call reject(max(a, b), 'not together with the other clause')
  end subroutine exclude

  subroutine check_openmp(words, count, first)
    integer, intent(in) :: words(:), count, first
    call exclude('grainsize', 'num_tasks')
    call exclude('nogroup', 'reduction')
    call exclude('detach', 'mergeable')
    call exclude('full', 'partial')
    call exclude('copyprivate', 'nowait')
    call allow_one('read write update ', first)
    call allow_one('seq_cst acq_rel acquire release relaxed ', first)
    if (count < 2) return
    if (is_text(words(count), 'data') .and. is_text(words(1), 'target')) then
      if (find_clause('map') > 0) return
      if (count == 2 .and. (find_clause('use_device_ptr') > 0 .or. find_clause('use_device_addr') > 0)) return
      call reject(first - 1, 'needs the clause map')
    end if
    if (is_text(words(2), 'update') .and. find_clause('to') == 0 .and. find_clause('from') == 0) &
      call reject(first - 1, 'needs the clause to or from')
  end subroutine check_openmp

  subroutine check_openacc(words, first)
    integer, intent(in) :: words(:), first
    call exclude('tile', 'collapse')
    call exclude('seq', 'gang')
    call exclude('seq', 'worker')
    call exclude('seq', 'vector')
    call exclude('auto', 'gang')
    call exclude('auto', 'worker')
    call exclude('auto', 'vector')
    call exclude('seq', 'auto')
    call allow_one('read write update capture ', first)
    if (is_text(words(1), 'routine')) call allow_one('gang worker vector seq ', first)
    if (is_text(words(1), 'update') .and. find_clause('device') == 0 .and. find_clause('host') == 0 .and. &
        find_clause('self') == 0) call reject(first - 1, 'needs the clause device, host or self')
    if (is_text(words(1), 'host_data') .and. find_clause('use_device') == 0) call reject(first - 1, 'needs the clause use_device')
  end subroutine check_openacc

  subroutine allow_one(list, first)                  ! of these clauses
    character(len=*), intent(in) :: list
    integer, intent(in) :: first
    integer :: i, found
    found = 0
    do i = 1, clauses
      if (place(i) < first) cycle
      call set_text(token(place(i))%value, clause)
      if (.not. stands_in(list)) cycle
      if (found > 0) call reject((place(i)), 'not together with the other clause')
      found = i
    end do
  end subroutine allow_one

  !> end do nowait. has_nowait: the directive itself has it already
  subroutine check_end(words, count, first, is_openacc, has_nowait)
    integer, intent(in) :: words(:), count, first
    logical, intent(in) :: is_openacc, has_nowait
    integer :: t
    logical :: had_one
    had_one = has_nowait
    t = first
    do while (token(t)%kind /= k_end)
      if (is_mark(t, ',') .and. t > first) t = t + 1
      if (token(t)%kind /= k_name) call reject(t, 'text behind the end of the directive')
      call set_text(token(t)%value, clause)
      call look_up(words, count, is_openacc)
      if (.not. is_taken .or. clause /= 'nowait' .and. clause /= 'copyprivate') &
        call reject(t, 'text behind the end of the directive')
      if (clause == 'nowait' .and. had_one) call reject(t, 'the clause stands there twice')
      if (clause == 'nowait') had_one = .true.
      t = t + 1
      if (is_mark(t, '(')) t = behind_brackets(t)
    end do
  end subroutine check_end

end module clause_rules
