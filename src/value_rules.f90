! What stands in the brackets of a clause of OpenMP: words, modifiers and expressions, and the clauses that do not go together because
! of them.
module value_rules
  use, intrinsic :: iso_fortran_env, only: int64
  use references, only: is_in_pure
  use fortran_tokens, only: token, k_end, k_name, spelling
  use names, only: enter_text
  use messages, only: object_to, complain
  use tree, only: node, e_name
  use rule_numbers, only: r_directive_clause, r_directive_construct
  use symbols, only: base_of, symbol, types, scope, current_scope, find_outward, s_variable, s_module, s_program, b_integer, &
                     b_logical, b_unknown, s_unknown
  use constant_values, only: find_value
  use expression_types, only: find_types
  use references, only: is_unknown
  use clause_rules, only: is_word, is_mark, is_one_of, is_name_in, behind_brackets, colon_before, find_clause_from
  use directive_constructs, only: read_node, read_name, name_word, name_words, part_limit, clause_of, k_nowait, k_copyprivate, &
                                  k_firstprivate, k_lastprivate, k_reduction, d_target, d_parallel, d_teams, d_task, d_taskloop
  use region_rules, only: regions, is_in, has_any_region
  use list_rules, only: clause_with_name
  implicit none
  private
  public :: check_values, check_absent, check_holds

  integer :: words(part_limit), word_count           ! of the directive
  integer :: start                                   ! token of the first clause

contains

  subroutine check_values(n)                         ! of the directive n
    integer, intent(in) :: n
    integer :: codes(part_limit), count, c, i
    logical :: is_end
    if (.not. is_word(node(n)%token, 'omp$directive')) return
    call read_name(n, codes, count, is_end, start)
    if (is_end) return
    word_count = name_words
    do i = 1, name_words
      words(i) = name_word(i)
    end do
    c = start
    do while (token(c)%kind /= k_end)
      if (is_mark(c, ',')) c = c + 1
      if (.not. is_mark(c + 1, '(')) then
        c = c + 1
        cycle
      end if
      call check_clause(n, c, behind_brackets(c + 1) - 1)
      c = behind_brackets(c + 1)
    end do
    if (has_word('taskwait ') .and. find_clause_from(start, 'nowait') > 0 .and. find_clause_from(start, 'depend') == 0) &
      call complain(node(n)%token, 'nowait needs the clause depend')
    if (has_word('interop ')) call check_interop()
    if (has_word('error ')) then
      c = find_clause_from(start, 'at')
      if (c > 0 .and. is_in_pure(0)) then
        if (is_word(c + 2, 'execution')) call complain(node(n)%token, 'only possible at compilation in a pure procedure')
      end if
    end if
    if (is_name_in(words(1), 'do sections single scope distribute ')) call check_outer_variables(n)
  end subroutine check_values

  function has_word(list) result(answer)             ! in the name of the directive
    character(len=*), intent(in) :: list
    logical :: answer
    integer :: i
    answer = .false.
    do i = 1, word_count
      if (is_name_in(words(i), list)) answer = .true.
    end do
  end function has_word

  subroutine check_clause(n, c, last)                ! last: the closing bracket
    integer, intent(in) :: n, c, last
    if (is_word(c, 'defaultmap')) call check_defaultmap(c)
    if (is_word(c, 'map') .and. is_name_in(words(1), 'target ')) call check_map(c, last)
    if (is_word(c, 'schedule')) call check_schedule(c, last)
    if (is_one_of(c, 'reduction in_reduction task_reduction ')) call check_reduction(n, c, last)
    if (is_word(c, 'lastprivate')) call check_conditional(c, last)
    if (is_word(c, 'linear')) call check_linear(c, last)
    if (is_word(c, 'if')) call check_if(c)
    if (is_word(c, 'holds')) call check_holds(c)
    if (is_word(c, 'allocate') .and. .not. has_word('allocators ')) call check_allocate(c, last)
    if (is_one_of(c, 'absent contains ')) call check_absent(start, c)
    if (is_word(c, 'depend') .and. has_word('taskwait ')) then
      if (is_word(c + 2, 'mutexinoutset')) call complain(c, 'mutexinoutset is only possible for tasks')
    end if
  end subroutine check_clause

  function find_before(c, text) result(t)            ! the same clause again in front of c. 0: none
    integer, intent(in) :: c
    character(len=*), intent(in) :: text
    integer :: t
    t = find_clause_from(start, text)
    if (t >= c) t = 0
  end function find_before

  subroutine check_defaultmap(c)                     ! each category once, and none beside all of them
    integer, intent(in) :: c
    integer :: before
    before = find_before(c, 'defaultmap')
    do while (before > 0 .and. before < c)
      if (is_for_all(before) .or. is_for_all(c)) then
        call complain(c, 'another defaultmap is there for the same variables')
        return
      end if
      if (token(before + 4)%value == token(c + 4)%value) call complain(c, 'another defaultmap is there for the same variables')
      before = find_clause_from(behind_brackets(before + 1), 'defaultmap')
    end do
  end subroutine check_defaultmap

  function is_for_all(c) result(answer)              ! defaultmap (to), defaultmap (to: all)
    integer, intent(in) :: c
    logical :: answer
    answer = .not. is_mark(c + 3, ':')
    if (.not. answer) answer = is_word(c + 4, 'all')
  end function is_for_all

  subroutine check_map(c, last)                      ! the direction
    integer, intent(in) :: c, last
    integer :: colon
    logical :: is_right
    colon = colon_before(c + 2, last)
    if (colon == 0) return
    if (token(colon - 1)%kind /= k_name) return
    if (has_word('enter ')) then
      is_right = .not. is_one_of(colon - 1, 'from release delete ')
    else if (has_word('exit ')) then
      is_right = .not. is_one_of(colon - 1, 'to alloc ')
    else
      is_right = .not. is_one_of(colon - 1, 'release delete ')
    end if
    if (.not. is_right) call complain(colon - 1, 'this directive cannot copy in this way')
  end subroutine check_map

  function has_modifier(c, last, text) result(t)     ! in front of the : of the clause. 0: not there
    integer, intent(in) :: c, last
    character(len=*), intent(in) :: text
    integer :: t, colon
    t = 0
    colon = colon_before(c + 2, last)
    if (colon == 0) return
    do t = c + 2, colon - 1
      if (is_word(t, text)) return
    end do
    t = 0
  end function has_modifier

  subroutine check_schedule(c, last)
    integer, intent(in) :: c, last
    integer :: t, colon
    colon = colon_before(c + 2, last)
    do t = c + 2, colon - 1
      if (.not. is_mark(t, ',') .and. .not. is_one_of(t, 'monotonic nonmonotonic simd ')) &
        call complain(t, 'the modifiers are monotonic, nonmonotonic and simd')
    end do
    t = has_modifier(c, last, 'nonmonotonic')
    if (t == 0) return
    if (has_modifier(c, last, 'monotonic') > 0) call complain(t, 'monotonic and nonmonotonic exclude each other')
    if (find_clause_from(start, 'ordered') > 0) call complain(t, 'nonmonotonic is not possible with ordered')
  end subroutine check_schedule

  subroutine check_reduction(n, c, last)
    integer, intent(in) :: n, c, last
    integer :: t, colon
    if (.not. is_word(c, 'reduction')) then
      colon = colon_before(c + 2, last)
      if (colon > 0 .and. is_mark(c + 3, ',')) call complain(c + 2, 'only the clause reduction has a modifier')
      return
    end if
    if (.not. is_mark(c + 3, ',')) return
    t = has_modifier(c, last, 'task')
    if (t /= c + 2) return
    if (has_word('simd taskloop loop teams distribute ')) call complain(t, 'task needs parallel, do, sections or scope')
    if (clause_of(n, k_nowait) > 0) call complain(t, 'task is not possible with nowait')
  end subroutine check_reduction

  subroutine check_conditional(c, last)              ! lastprivate (conditional: a)
    integer, intent(in) :: c, last
    integer :: t, s
    if (has_modifier(c, last, 'conditional') == 0) return
    if (has_word('distribute taskloop ')) call complain(c, 'conditional is not possible for distribute and taskloop')
    do t = c + 4, last - 1
      if (token(t)%kind /= k_name) cycle
      s = find_outward(current_scope, token(t)%value)
      if (s == 0) cycle
      if (symbol(s)%kind /= s_variable .or. symbol(s)%type == 0) cycle
      if (symbol(s)%rank /= 0 .or. base_of((symbol(s)%type)) > b_logical .and. base_of((symbol(s)%type)) /= b_unknown) &
        call complain(t, 'conditional needs one number or logical value')
    end do
  end subroutine check_conditional

  subroutine check_linear(c, last)                   ! linear (a: val, step (2))
    integer, intent(in) :: c, last
    integer :: colon, t, steps, kinds, e, behind
    colon = colon_before(c + 2, last)
    if (colon == 0) return
    steps = 0
    kinds = 0
    t = colon + 1
    do while (t < last)
      if (is_mark(t, ',')) t = t + 1
      if (is_one_of(t, 'val ref uval ') .and. (is_mark(t + 1, ',') .or. t + 1 == last)) then
        kinds = kinds + 1
        if (kinds > 1) call complain(t, 'the clause already has such a word')
        if (.not. is_word(t, 'val')) call complain(t, 'only val at a loop')
        t = t + 1
      else
        steps = steps + 1
        if (steps > 1) call complain(t, 'the clause already has a step')
        e = t
        if (is_word(t, 'step') .and. is_mark(t + 1, '(')) then
          if (behind_brackets(t + 1) == last .or. is_mark(behind_brackets(t + 1), ',')) e = t + 2
        end if
        call read_node(e, t, behind)
        if (e > colon + 1 .and. is_word(e - 2, 'step')) behind = behind + 1
        call find_types(t)
        if (.not. is_unknown(t) .and. (base_of((node(t)%type)) /= b_integer .or. node(t)%rank /= 0)) &
          call complain(e, 'the step has to be one integer')
        t = max(behind, e + 1)
        if (t < last .and. .not. is_mark(t, ',')) then
          call complain(t, 'the step is one value')
          return
        end if
      end if
    end do
  end subroutine check_linear

  subroutine check_if(c)                             ! if (parallel: a)
    integer, intent(in) :: c
    integer :: before
    if (is_modified(c)) then
      if (.not. has_word_of(c + 2)) call complain(c + 2, 'the directive has no such part')
    end if
    before = find_before(c, 'if')
    do while (before > 0 .and. before < c)
      if (.not. is_modified(before) .or. .not. is_modified(c)) then
        call complain(c, 'several clauses if need the names of different parts of the directive')
        return
      end if
      if (token(before + 2)%value == token(c + 2)%value) call complain(c, 'another clause if is there for this part')
      before = find_clause_from(behind_brackets(before + 1), 'if')
    end do
  end subroutine check_if

  function is_modified(c) result(answer)
    integer, intent(in) :: c
    logical :: answer
    answer = colon_before(c + 2, behind_brackets(c + 1) - 1) > 0 .and. token(c + 2)%kind == k_name
  end function is_modified

  function has_word_of(t) result(answer)             ! the name of the directive has this word
    integer, intent(in) :: t
    logical :: answer
    integer :: i
    answer = .false.
    do i = 1, word_count
      if (words(i) == token(t)%value) answer = .true.
    end do
  end function has_word_of

  subroutine check_holds(c)
    integer, intent(in) :: c
    integer :: e, behind
    call read_node(c + 2, e, behind)
    call find_types(e)
    if (is_unknown(e)) return
    if (base_of((node(e)%type)) /= b_logical .or. node(e)%rank /= 0) call complain(c, 'needs one logical value')
  end subroutine check_holds

  ! ------ absent and contains

  !> The names of directives in the clause c. first: token of the first clause
  subroutine check_absent(first, c)
    integer, intent(in) :: first, c
    integer :: t, other, last, u, length
    last = behind_brackets(c + 1) - 1
    t = c + 2
    do while (t < last)
      length = name_length(t)
      if (is_one_of(t, 'declare threadprivate requires assumes assume begin metadirective allocate groupprivate ')) then
        call complain(t, 'only directives that do something when the program runs')
      else if (.not. is_known(t, length)) then
        call complain(t, 'no directive, or a combined one')
      end if
      other = first
      do while (other > 0 .and. other < t)           ! the same name in front of this one
        if (is_one_of(other, 'absent contains ') .and. is_mark(other + 1, '(')) then
          u = other + 2
          do while (u < min(t, behind_brackets(other + 1) - 1))
            if (is_same_name(t, u, length)) then
              call complain(t, 'the directive is already there')
              return
            end if
            u = u + name_length(u) + 1
          end do
        end if
        other = other + 1
        do while (other < t .and. .not. is_one_of(other, 'absent contains '))
          other = other + 1
        end do
      end do
      t = t + length + 1
    end do
  end subroutine check_absent

  function name_length(t) result(count)              ! words up to the comma or bracket
    integer, intent(in) :: t
    integer :: count
    count = 0
    do while (token(t + count)%kind == k_name)
      count = count + 1
    end do
    count = max(count, 1)
  end function name_length

  function is_same_name(t, u, length) result(answer)
    integer, intent(in) :: t, u, length
    logical :: answer
    integer :: i
    answer = name_length(u) == length
    do i = 0, length - 1
      if (token(t + i)%value /= token(u + i)%value) answer = .false.
    end do
  end function is_same_name

  function is_known(t, length) result(answer)
    integer, intent(in) :: t, length
    logical :: answer
    if (length > 1) then
      answer = is_word(t, 'target') .and. is_one_of(t + 1, 'data enter exit update ') .or. is_word(t, 'cancellation')
      return
    end if
    answer = is_one_of(t, 'parallel do sections section single workshare master masked critical atomic ordered flush barrier ')
    if (.not. answer) answer = is_one_of(t, 'task taskloop taskwait taskyield taskgroup target teams distribute loop simd scan ')
    if (.not. answer) answer = is_one_of(t, 'scope cancel depobj dispatch interop error nothing tile unroll allocators ')
    if (.not. answer) answer = is_one_of(t, 'interchange reverse stripe fuse split workdistribute ')
  end function is_known

  ! ------ allocate

  subroutine check_allocate(c, last)                 ! allocate (allocator (h), align (8): a, b)
    integer, intent(in) :: c, last
    integer :: t, colon, behind
    logical :: has_align, has_allocator
    colon = colon_before(c + 2, last)
    t = c + 2
    has_align = .false.
    has_allocator = .false.
    do while (t < colon)
      if (is_mark(t, ',')) t = t + 1
      if (is_word(t, 'align') .and. is_mark(t + 1, '(')) then
        if (has_align) call complain(t, 'the clause already has an alignment')
        has_align = .true.
        call check_alignment(t + 2)
        behind = behind_brackets(t + 1)
      else if (is_word(t, 'allocator') .and. is_mark(t + 1, '(')) then
        if (has_allocator) call complain(t, 'the clause already has an allocator')
        has_allocator = .true.
        call check_handle(t + 2, behind)
        behind = behind_brackets(t + 1)
      else
        has_allocator = .true.
        call check_handle(t, behind)
        if (behind < colon .or. t > c + 2) call complain(t, 'several modifiers need the words allocator and align')
      end if
      t = max(behind, t + 1)
    end do
    t = max(colon + 1, c + 2)
    do while (t < last)
      if (is_mark(t, '/')) then                      ! a common block stands for its variables
        t = t + 2
      else if (token(t)%kind == k_name) then
        call check_placed(t)
      end if
      t = t + 1
    end do
  end subroutine check_allocate

  subroutine check_alignment(t)                      ! 1, 2, 4, 8 ...
    integer, intent(in) :: t
    integer :: e, behind
    integer(int64) :: value, power
    logical :: is_known
    call read_node(t, e, behind)
    call find_types(e)
    if (is_unknown(e)) return
    call find_value(e, value, is_known)
    if (base_of((node(e)%type)) /= b_integer) is_known = .false.
    power = 1
    do while (is_known .and. power < value .and. power < 1000000000)
      power = 2*power
    end do
    if (.not. is_known .or. power /= value) call complain(t, 'the alignment has to be a constant power of two')
  end subroutine check_alignment

  subroutine check_handle(t, behind)                 ! omp_default_mem_alloc
    integer, intent(in) :: t
    integer, intent(out) :: behind
    integer :: e, s, name
    call read_node(t, e, behind)
    call find_types(e)
    if (is_unknown(e)) return
    call enter_text(spelling, 'omp_allocator_handle_kind', name)
    s = find_outward(current_scope, name)
    if (s > 0) then
      if (symbol(s)%kind == s_unknown) return        ! the source of omp_lib is not there
    end if
    if (base_of((node(e)%type)) /= b_integer .or. types(node(e)%type)%kind /= 8 .or. node(e)%rank /= 0) &
      call complain(t, 'needs an integer with the kind omp_allocator_handle_kind')
  end subroutine check_handle

  subroutine check_placed(t)                         ! the directive makes a copy of the variable
    integer, intent(in) :: t
    integer :: c, name, s
    name = token(t)%value
    s = find_outward(current_scope, name)
    if (s > 0) then
      if (symbol(s)%common /= 0) return              ! a clause may have the common block
    end if
    c = clause_with_name(name, 'private firstprivate lastprivate reduction linear in_reduction task_reduction ')
    if (c == 0) then
      call complain(t, 'needs a clause of the directive that makes a copy of the variable')
      return
    end if
    if (word_count > 1 .and. is_name_in(words(word_count), 'simd ') .and. is_word(c, 'private')) &
      call complain(t, 'private belongs to simd, which cannot choose the memory')
  end subroutine check_placed

  ! ------ interop

  subroutine check_interop()
    integer :: c, last, colon, t, without
    without = 0
    c = start
    do while (token(c)%kind /= k_end)
      if (is_mark(c, ',')) c = c + 1
      if (.not. is_mark(c + 1, '(')) then
        c = c + 1
        cycle
      end if
      last = behind_brackets(c + 1) - 1
      if (is_word(c, 'init')) then
        colon = colon_before(c + 2, last)
        call check_init(c, colon)
        if (has_modifier(c, last, 'targetsync') == 0) without = c
        do t = max(colon + 1, c + 2), last - 1
          if (.not. is_mark(t, ',')) call check_object(t)
        end do
      else if (is_one_of(c, 'use destroy ')) then
        do t = c + 2, last - 1
          if (.not. is_mark(t, ',')) call check_object(t)
        end do
      end if
      c = last + 1
    end do
    if (without > 0 .and. find_clause_from(start, 'depend') > 0) call complain(without, 'depend needs targetsync here')
  end subroutine check_interop

  subroutine check_init(c, colon)                    ! init (target, prefer_type ("cuda"): x)
    integer, intent(in) :: c, colon
    integer :: t, targets, syncs
    targets = 0
    syncs = 0
    t = c + 2
    do while (t < colon)
      if (is_word(t, 'target')) targets = targets + 1
      if (is_word(t, 'targetsync')) syncs = syncs + 1
      if (is_mark(t, '(')) then
        t = behind_brackets(t)
      else
        t = t + 1
      end if
    end do
    if (targets + syncs == 0) call complain(c, 'needs target or targetsync')
    if (targets > 1 .or. syncs > 1) call complain(c, 'the same word twice')
  end subroutine check_init

  subroutine check_object(t)
    integer, intent(in) :: t
    integer :: s, u
    logical :: is_right
    if (token(t)%kind /= k_name) then
      call complain(t, 'needs a variable')
      return
    end if
    do u = start, t - 1                              ! no word of the clauses can be the name of such a variable
      if (token(u)%kind /= k_name .or. token(u)%value /= token(t)%value) cycle
      if (.not. is_mark(u + 1, '(') .and. .not. is_mark(u + 1, ':')) call complain(t, 'stands already in the directive')
    end do
    s = find_outward(current_scope, token(t)%value)
    if (s == 0) return
    if (symbol(s)%type == 0) return
    if (base_of((symbol(s)%type)) == b_unknown) return
    is_right = symbol(s)%kind == s_variable .and. symbol(s)%rank == 0 .and. base_of((symbol(s)%type)) == b_integer
    if (is_right) is_right = types(symbol(s)%type)%kind == 8
    if (.not. is_right) call complain(t, 'needs one integer variable with the kind omp_interop_kind')
  end subroutine check_object

  ! ------ Variables that are private around a construct that divides work

  subroutine check_outer_variables(n)
    integer, intent(in) :: n
    integer :: part, c, item, inner
    part = n
    do while (part > 0)
      inner = 0
      c = node(part)%child
      do while (c > 0)
        if (node(c)%kind == r_directive_clause .and. is_outer_clause((node(c)%type))) then
          item = node(c)%child
          do while (item > 0)
            if (node(item)%kind == e_name) call check_outer(n, (node(item)%token), (node(c)%type))
            item = node(item)%next
          end do
        end if
        if (node(c)%kind < e_name .and. node(c)%kind /= r_directive_clause) inner = node(c)%child
        c = node(c)%next
      end do
      part = 0
      if (inner > 0) then
        if (node(inner)%kind == r_directive_construct .and. node(inner)%token == node(n)%token) part = inner
      end if
    end do
  end subroutine check_outer_variables

  function is_outer_clause(kind) result(answer)
    integer, intent(in) :: kind
    logical :: answer
    answer = kind == k_copyprivate .or. kind == k_firstprivate .or. kind == k_lastprivate
    if (kind == k_reduction .and. .not. is_name_in(words(1), 'distribute ')) answer = .true.
  end function is_outer_clause

  subroutine check_outer(n, t, clause)
    integer, intent(in) :: n, t, clause
    logical :: is_copyprivate
    integer :: s, place, owner, k
    logical :: is_private, is_static
    is_copyprivate = clause == k_copyprivate
    s = find_outward(current_scope, token(t)%value)
    if (s == 0) return
    if (symbol(s)%kind /= s_variable .or. symbol(s)%argument > 0 .or. symbol(s)%is_threadprivate) return
    place = symbol(s)%scope
    if (place == 0) return
    if (scope(place)%is_block .and. scope(place)%region == 0) return
    if (scope(place)%region == d_target) return      ! teams shares the copy of target
    if (symbol(s)%elements < 0) return
    k = current_scope                                ! a region between them shares the copy
    do while (k /= place .and. k > 0)
      if (is_sharing(scope(k)%region)) then
        if (is_copyprivate) call complain(node(n)%token, 'copyprivate needs a private variable')
        return
      end if
      k = scope(k)%outer
    end do
    is_private = scope(place)%is_block
    is_static = .false.
    if (.not. is_private .and. .not. has_any_region('parallel teams task taskloop target ')) then
      owner = scope(place)%owner
      is_static = symbol(s)%is_saved .or. symbol(s)%common /= 0 .or. symbol(s)%start > 0 .or. scope(place)%saves_all
      if (owner > 0) then
        if (symbol(owner)%kind == s_module) is_static = .true.
        if (symbol(owner)%kind == s_program) return             ! saved, but not shared by a clause
      end if
      is_private = .not. is_static .and. clause /= k_lastprivate           ! else no construct around it tells it
    else if (.not. is_private .and. has_any_region('target ')) then
      return
    end if
    if (is_copyprivate .and. .not. is_private) call complain(node(n)%token, 'copyprivate needs a private variable')
    if (.not. is_copyprivate .and. is_private) call object_to(t, 'the variable is already private around the construct')
  end subroutine check_outer

  function is_sharing(region) result(answer)
    integer, intent(in) :: region
    logical :: answer
    answer = region == d_parallel .or. region == d_teams .or. region == d_target .or. region == d_task .or. region == d_taskloop
  end function is_sharing

end module value_rules
