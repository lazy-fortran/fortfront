! The loops that belong to a directive: how many there are, their bounds, and what can stand between them and in them. The names in
! the bounds have no meaning yet, so they are compared as names. Loops with a directive that writes new loops are counted by it.
module loop_rules
  use, intrinsic :: iso_fortran_env, only: int64
  use fortran_tokens, only: token, k_end, k_name
  use messages, only: complain
  use tree, only: node, child_of_kind, e_name, e_binary
  use rule_numbers, only: r_do_construct, r_block, r_block_construct, r_associate_construct, r_directive_construct, &
                          r_loop_control, r_concurrent_header, r_end_do_stmt, r_exit_stmt, r_cycle_stmt, &
                          r_continue_stmt, r_entity_decl, &
                          r_assignment_stmt, r_block_specification_part, r_block_stmt, r_end_block_stmt, r_associate_stmt, &
                          r_end_associate_stmt, r_specification_part, r_call_stmt
  use symbols, only: symbol, types, find_outward, current_scope, b_integer, b_unknown, s_variable
  use constant_values, only: find_value
  use expression_types, only: find_types
  use clause_rules, only: is_word, is_mark, is_one_of, find_clause_from, behind_brackets, colon_before
  use directive_constructs, only: read_node, d_tile, d_assume
  use region_rules, only: region_clauses, regions, is_in, begins_with_omp
  use list_rules, only: clause_with_name
  use branch_rules, only: note_inner_loop
  implicit none
  private
  public :: check_loops

  integer, parameter :: loop_limit = 50
  integer :: loop(loop_limit), loops                 ! the outer ones first
  integer :: needed                                  ! so many belong to the directive
  logical :: is_openacc
  ! Between two of them
  integer :: nested                                  ! the inner loop, or a directive that writes loops
  integer :: other_loop, other_directive, other_call ! tokens. 0: none
  logical :: has_other
  integer, parameter :: declared_limit = 200
  integer :: declared(declared_limit), declared_names            ! in blocks between the loops

contains

  subroutine check_loops(n, of_openacc)              ! n: the innermost part of the directive
    integer, intent(in) :: n
    logical, intent(in) :: of_openacc
    integer :: first, t, ordered, first_statement
    logical :: is_perfect, is_rectangular
    is_openacc = of_openacc
    loops = 0
    declared_names = 0
    if (regions == 0) return
    first = region_clauses(regions)
    t = node(n)%token
    needed = 1
    call read_count(find_clause_from(first, 'collapse'), needed)
    ordered = 0
    call read_count(find_clause_from(first, 'ordered'), ordered)
    needed = max(needed, ordered)
    is_perfect = ordered > 0
    if (is_word(t + 1, 'tile')) then
      needed = max(needed, count_items(find_clause_from(first, 'sizes')))
      is_perfect = .true.
    end if
    if (is_openacc) needed = max(needed, count_items(find_clause_from(first, 'tile')))
    if (has_scan(first)) is_perfect = .true.
    first_statement = child_of_kind(n, r_block)
    if (first_statement == 0) return
    nested = node(first_statement)%child
    is_rectangular = .true.
    do
      if (nested == 0) exit
      if (node(nested)%kind == r_directive_construct) then
        if (node(nested)%type == d_tile .and. .not. is_openacc) call check_written(t, first)
        exit
      end if
      if (node(nested)%kind /= r_do_construct) exit
      if (loops == loop_limit) return
      loops = loops + 1
      loop(loops) = nested
      if (loops > 1 .and. .not. is_openacc) call note_inner_loop(nested)
      call check_control(is_rectangular)
      if (loops == needed) exit
      call read_between()
      if (nested == 0) then
        call complain(t, 'not enough loops for the directive')
        return
      end if
      if (is_perfect .and. has_other) then
        call complain(t, 'needs loops with nothing between them')
        return
      end if
      if (other_loop > 0 .and. .not. is_openacc) call complain(other_loop, 'a loop between the loops of a directive')
      if (other_directive > 0) call complain(other_directive, 'a directive between the loops of another one')
      if (other_call > 0) call complain(other_call, 'a procedure of omp_lib between the loops of a directive')
    end do
    if (.not. is_rectangular .and. .not. is_openacc) call check_rectangle(t, first)
    if (loops == needed .and. .not. is_openacc) call check_copies(t + 1, first)
    if (loops > 0) call check_branches(node(node(loop(1))%child)%next, 1, 0)
  end subroutine check_loops

  subroutine read_count(c, count)                    ! collapse (2)
    integer, intent(in) :: c                         ! 0: not there
    integer, intent(inout) :: count
    integer :: e, behind
    integer(int64) :: value
    logical :: is_known
    if (c == 0) return
    if (.not. is_mark(c + 1, '(')) return
    call read_node(c + 2, e, behind)
    call find_types(e)
    call find_value(e, value, is_known)
    if (is_known .and. value > 0 .and. value <= loop_limit) count = int(value)
  end subroutine read_count

  function count_items(c) result(count)              ! sizes (2, 3)
    integer, intent(in) :: c
    integer :: count, t, last
    count = 0
    if (c == 0) return
    if (.not. is_mark(c + 1, '(')) return
    last = behind_brackets(c + 1) - 1
    t = c + 2
    count = 1
    do while (t < last)
      if (is_mark(t, ',')) count = count + 1
      if (is_mark(t, '(')) then
        t = behind_brackets(t)
      else
        t = t + 1
      end if
    end do
  end function count_items

  function has_scan(first) result(answer)            ! reduction (inscan, +: a)
    integer, intent(in) :: first
    logical :: answer
    integer :: t
    answer = .false.
    t = first
    do while (token(t)%kind /= k_end)
      if (is_word(t, 'reduction') .and. is_mark(t + 1, '(')) answer = answer .or. is_word(t + 2, 'inscan')
      t = t + 1
    end do
  end function has_scan

  ! ------ Loops that a directive writes

  subroutine check_written(t, first)                 ! nested is the directive
    integer, intent(in) :: t, first
    integer :: count, clauses, w
    w = node(nested)%token
    clauses = w + 2
    if (is_word(w + 1, 'tile')) then
      count = count_items(find_clause_from(clauses, 'sizes'))
    else if (is_word(w + 1, 'unroll')) then
      count = 0
      if (find_clause_from(clauses, 'partial') > 0) count = 1
    else
      return
    end if
    if (find_clause_from(first, 'ordered') > 0) call complain(t, 'ordered needs loops that stand in the program')
    if (count == 0) then
      call complain(w, 'after this directive there is no loop for the one before it')
    else if (count < needed - loops) then
      call complain(w, 'after this directive there are not enough loops for the one before it')
    end if
  end subroutine check_written

  ! ------ From one loop to the next one in it

  subroutine read_between()
    nested = 0
    other_loop = 0
    other_directive = 0
    other_call = 0
    has_other = .false.
    call read_statements((node(node(loop(loops))%child)%next))
  end subroutine read_between

  recursive subroutine read_statements(first)
    integer, intent(in) :: first
    integer :: s
    s = first
    do while (s > 0)
      select case (node(s)%kind)
      case (r_block)
        call read_statements((node(s)%child))
      case (r_do_construct)
        if (nested == 0 .and. is_counted(s)) nested = s
        if (nested /= s) then
          has_other = .true.
          if (other_loop == 0) other_loop = node(s)%token
        end if
      case (r_block_construct, r_associate_construct)
        has_other = .true.
        if (is_openacc) then
          call read_other(s)
        else
          if (nested == 0) call note_declared((node(s)%child))
          call read_statements((node(s)%child))
        end if
      case (r_directive_construct)
        if (node(s)%type == d_tile .and. nested == 0) then
          nested = s
        else
          call read_other(s)
        end if
      case (r_end_do_stmt, r_continue_stmt, r_block_specification_part, r_specification_part, r_block_stmt, r_end_block_stmt, &
            r_associate_stmt, r_end_associate_stmt)
      case default
        call read_other(s)
      end select
      s = node(s)%next
    end do
  end subroutine read_statements

  recursive subroutine read_other(s)                 ! a statement and everything in it
    integer, intent(in) :: s
    integer :: child
    has_other = .true.
    if (node(s)%kind == r_do_construct .and. other_loop == 0) other_loop = node(s)%token
    if (node(s)%kind == r_directive_construct .and. other_directive == 0) then
      if (node(s)%type /= d_assume .and. .not. is_openacc) other_directive = node(s)%token
    end if
    if (node(s)%kind == e_name .or. node(s)%kind == 0) then
      if (token(node(s)%token)%kind == k_name .and. other_call == 0) call note_call((node(s)%token))
    end if
    child = node(s)%child
    do while (child > 0)
      call read_other(child)
      child = node(child)%next
    end do
  end subroutine read_other

  subroutine note_call(t)                            ! omp_get_thread_num ()
    integer, intent(in) :: t
    if (.not. begins_with_omp((token(t)%value))) return
    if (is_mark(t + 1, '(') .or. is_word(t - 1, 'call')) other_call = t
  end subroutine note_call

  recursive subroutine note_declared(first)          ! integer :: v
    integer, intent(in) :: first
    integer :: n
    n = first
    do while (n > 0)
      if (node(n)%kind == r_entity_decl .and. declared_names < declared_limit) then
        declared_names = declared_names + 1
        declared(declared_names) = token(node(n)%token)%value
      else if (node(n)%kind /= r_block) then
        call note_declared((node(n)%child))
      end if
      n = node(n)%next
    end do
  end subroutine note_declared

  ! ------ The control of a loop

  function is_counted(s) result(answer)              ! do i = 1, 3
    integer, intent(in) :: s
    logical :: answer
    answer = variable_of(s) > 0
    if (is_openacc) answer = .not. has_other
  end function is_counted

  function variable_of(s) result(name)               ! node. 0: do while and the like
    integer, intent(in) :: s
    integer :: name, control
    name = 0
    control = child_of_kind(node(s)%child, r_loop_control)
    if (control == 0) return
    if (node(control)%child == 0) return
    if (node(node(control)%child)%next == 0) return
    if (node(node(control)%child)%kind == e_name) name = node(control)%child
  end function variable_of

  subroutine check_control(is_rectangular)           ! of the last loop
    logical, intent(inout) :: is_rectangular
    integer :: name, s, control, lower, upper, step, one, two
    name = variable_of(loop(loops))
    if (name == 0) then
      control = child_of_kind(node(loop(loops))%child, r_loop_control)
      if (control > 0 .and. is_in(regions, 'loop ') .and. .not. is_openacc) then
        if (child_of_kind(control, r_concurrent_header) > 0) return
      end if
      call complain((node(loop(loops))%token), 'the directive needs a loop with a counter')
      return
    end if
    s = find_outward(current_scope, (token(node(name)%token)%value))
    if (is_declared(name)) then
      call complain((node(name)%token), 'the counter is declared between the loops')
    else if (s > 0) then
      if (symbol(s)%kind == s_variable .and. symbol(s)%type > 0) then
        if (types(symbol(s)%type)%base /= b_integer .and. types(symbol(s)%type)%base /= b_unknown) &
          call complain((node(name)%token), 'the counter has to be an integer')
      end if
      call check_clause(name)
    end if
    lower = node(name)%next
    upper = node(lower)%next
    step = node(upper)%next
    if (uses_declared(lower) .or. uses_declared(upper)) &
      call complain((node(lower)%token), 'a bound with a variable that is declared between the loops')
    if (step > 0) then
      if (uses_declared(step)) call complain((node(step)%token), 'the step has a variable that is declared between the loops')
    end if
    one = 0
    two = 0
    call find_counter(lower, one)
    call find_counter(upper, two)
    if (one > 0 .or. two > 0) is_rectangular = .false.
    if (is_openacc) then
      if (step > 0) call find_counter(step, two)
      if (one > 0 .or. two > 0) call complain((node(name)%token), 'the bounds depend on an outer loop of the directive')
      return
    end if
    if (one > 0 .and. .not. is_simple(lower) .or. two > 0 .and. .not. is_simple(upper)) then
      call complain((node(name)%token), 'a bound can only have the form a*i + b with the counter i of an outer loop')
    else if (one > 0 .and. two > 0 .and. one /= two) then
      call complain((node(name)%token), 'both bounds have to depend on the same outer loop')
    end if
    if (step > 0) then
      two = 0
      call find_counter(step, two)
      if (two > 0) call complain((node(step)%token), 'the step depends on an outer loop of the directive')
    end if
  end subroutine check_control

  subroutine check_clause(name)                      ! the counter in a clause of the directive
    integer, intent(in) :: name
    integer :: c, counter
    counter = token(node(name)%token)%value
    if (is_openacc) then
      c = clause_with_name(counter, &
                           'firstprivate reduction copy copyin copyout create no_create present attach deviceptr ')
      if (c > 0) call complain(c, 'the clause has the counter of the loop')
      return
    end if
    c = clause_with_name(counter, 'firstprivate shared reduction in_reduction linear ')
    if (c == 0) return
    if (is_word(c, 'linear') .and. is_in(regions, 'simd ') .and. needed == 1) return
    call complain((node(name)%token), 'the counter can only be private or lastprivate')
  end subroutine check_clause

  subroutine check_copies(name, first)               ! loop lastprivate (i), distribute simd linear (i)
    integer, intent(in) :: name, first               ! tokens of the directive and of its first clause
    integer :: t
    logical :: is_loop, has_distribute, has_simd
    is_loop = .false.
    has_distribute = .false.
    has_simd = .false.
    do t = name, first - 1
      if (is_word(t, 'loop')) is_loop = .true.
      if (is_word(t, 'distribute')) has_distribute = .true.
      if (is_word(t, 'simd')) has_simd = .true.
    end do
    t = first
    do while (token(t)%kind /= k_end)
      if (is_mark(t + 1, '(')) then
        if (is_loop .and. is_word(t, 'lastprivate')) call check_counters(t + 2, behind_brackets(t + 1) - 1)
        if (has_distribute .and. has_simd .and. is_word(t, 'linear')) call check_counters(t + 2, behind_brackets(t + 1) - 1)
        t = behind_brackets(t + 1)
      else
        t = t + 1
      end if
    end do
  end subroutine check_copies

  subroutine check_counters(first, last)             ! only counters of the loops stand in the list
    integer, intent(in) :: first, last
    integer :: t, i, name, colon
    logical :: is_counter
    t = first
    colon = colon_before(first, last)                ! of a step
    if (colon == 0) colon = last
    do while (t < colon)
      if (token(t)%kind == k_name .and. (is_mark(t + 1, ',') .or. t + 1 == colon)) then
        is_counter = .false.
        do i = 1, loops
          name = variable_of(loop(i))
          if (name == 0) return
          if (token(node(name)%token)%value == token(t)%value) is_counter = .true.
        end do
        if (.not. is_counter) call complain(t, 'only the counters of the loops can stand in this clause')
      end if
      t = t + 1
    end do
  end subroutine check_counters

  function is_declared(n) result(answer)             ! the name was declared between the loops
    integer, intent(in) :: n
    logical :: answer
    integer :: i
    answer = .false.
    do i = 1, declared_names
      if (declared(i) == token(node(n)%token)%value) answer = .true.
    end do
  end function is_declared

  recursive function uses_declared(e) result(answer)
    integer, intent(in) :: e
    logical :: answer
    integer :: child
    answer = .false.
    if (declared_names == 0) return
    if (node(e)%kind == e_name) answer = is_declared(e)
    child = node(e)%child
    do while (child > 0 .and. .not. answer)
      answer = uses_declared(child)
      child = node(child)%next
    end do
  end function uses_declared

  recursive subroutine find_counter(e, number)       ! of an outer loop in an expression
    integer, intent(in) :: e
    integer, intent(inout) :: number                 ! of the loop
    integer :: child, i, name
    if (node(e)%kind == e_name) then
      do i = 1, loops - 1
        name = variable_of(loop(i))
        if (name == 0) cycle
        if (token(node(name)%token)%value == token(node(e)%token)%value) number = i
      end do
    end if
    child = node(e)%child
    do while (child > 0)
      call find_counter(child, number)
      child = node(child)%next
    end do
  end subroutine find_counter

  function is_free(e) result(answer)                 ! of the counters of outer loops
    integer, intent(in) :: e
    logical :: answer
    integer :: number
    number = 0
    call find_counter(e, number)
    answer = number == 0
  end function is_free

  function is_product(e) result(answer)              ! i, a*i or i*a
    integer, intent(in) :: e
    logical :: answer
    integer :: a, b
    answer = node(e)%kind == e_name
    if (answer .or. node(e)%kind /= e_binary) return
    if (.not. is_mark(node(e)%token, '*')) return
    a = node(e)%child
    b = node(a)%next
    if (is_free(a)) then
      answer = node(b)%kind == e_name
    else if (is_free(b)) then
      answer = node(a)%kind == e_name
    end if
  end function is_product

  function is_simple(e) result(answer)               ! a*i + b
    integer, intent(in) :: e
    logical :: answer
    integer :: a, b
    answer = is_product(e)
    if (answer .or. node(e)%kind /= e_binary) return
    if (.not. is_mark(node(e)%token, '+') .and. .not. is_mark(node(e)%token, '-')) return
    a = node(e)%child
    b = node(a)%next
    if (is_free(a)) then
      answer = is_product(b)
    else if (is_free(b)) then
      answer = is_product(a)
    end if
  end function is_simple

  subroutine check_rectangle(t, first)               ! what needs the same number of iterations each time
    integer, intent(in) :: t, first
    integer :: c
    c = 0
    if (is_word(t + 1, 'tile')) c = t
    if (c == 0) c = find_clause_from(first, 'schedule')
    if (c == 0) c = find_clause_from(first, 'ordered')
    if (c == 0) c = find_clause_from(first, 'dist_schedule')
    if (c == 0) c = find_clause_from(first, 'grainsize')
    if (c == 0) c = find_clause_from(first, 'num_tasks')
    if (c > 0) call complain(c, 'the bounds depend on an outer loop of the directive')
  end subroutine check_rectangle

  ! ------ exit and cycle

  !> depth: so many loops of the directive stand around these statements, inner: so many others in them
  recursive subroutine check_branches(first, depth, inner)
    integer, intent(in) :: first, depth, inner
    integer :: s
    s = first
    do while (s > 0)
      select case (node(s)%kind)
      case (r_exit_stmt)
        if (leaves(s, loops, depth == 0 .or. inner > 0)) call complain((node(s)%token), 'leaves a loop of a directive')
      case (r_cycle_stmt)
        if (leaves(s, loops - 1, depth == loops .or. inner > 0)) &
          call complain((node(s)%token), 'goes on with a loop of a directive that is not the innermost one')
      case (r_do_construct)
        if (is_inner_loop(s, depth)) then
          call check_branches(node(node(s)%child)%next, depth + 1, 0)
        else
          call check_branches(node(node(s)%child)%next, depth, inner + 1)
        end if
      case default
        call check_branches((node(s)%child), depth, inner)
      end select
      s = node(s)%next
    end do
  end subroutine check_branches

  function is_inner_loop(s, depth) result(answer)
    integer, intent(in) :: s, depth
    logical :: answer
    answer = .false.
    if (depth < loops) answer = loop(depth + 1) == s
  end function is_inner_loop

  !> exit or cycle belongs to one of the first loops of the directive. is_harmless: without a name it does not
  function leaves(s, last, is_harmless) result(answer)
    integer, intent(in) :: s, last
    logical, intent(in) :: is_harmless
    logical :: answer
    integer :: i, name, t
    name = node(s)%child
    answer = .false.
    if (name == 0) then
      answer = .not. is_harmless
      return
    end if
    do i = 1, last
      t = node(loop(i))%token
      if (token(t)%kind /= k_name .or. .not. is_mark(t + 1, ':')) cycle
      if (token(t)%value == token(node(name)%token)%value) answer = .true.
    end do
  end function leaves

end module loop_rules
