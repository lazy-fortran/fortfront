! The meaning of the clauses of OpenMP and OpenACC: which variables a construct has for itself, with which values they begin and what
! happens with their last ones. Each becomes a symbol in the scope of the construct, so its statements find it without knowing about it.
!
! A node r_directive_private stands for such a variable. Its symbol is the new one, its type the sum of the ways f_... and its parts are the
! variable outside, the statement for the first value and the statement for the last one, both perhaps e_empty.
module directive_meaning
  use, intrinsic :: iso_fortran_env, only: int64
  use region_rules, only: has_any_region
  use rule_numbers, only: r_save_stmt, r_data_stmt
  use value_rules, only: check_holds
  use symbols, only: s_function, base_of, is_class_type
  use buffers, only: put_text
  use fortran_tokens, only: source_text, token, tokens, spelling, read_more_tokens, copy_token, symbol_code, &
                            k_name, k_symbol, k_dotted, k_end
  use names, only: enter_text
  use messages, only: object_to, reject, complain, is_extended
  use tree, only: e_implied_do, node, nodes, new_node, child_of_kind, e_name, e_empty, e_member, e_arguments, e_named
  use expressions, only: is_symbol
  use references, only: is_in_pure, operator_name, intrinsic_named
  use syntax, only: read_rule
  use rule_numbers, only: r_directive_construct, r_directive_clause, r_directive_private, r_block, r_do_construct, &
                          r_loop_control, &
                          r_assignment_stmt, r_if_stmt, r_pointer_assignment_stmt, r_call_stmt, r_block_construct, &
                          r_declaration_type_spec, r_association, r_concurrent_control, r_allocate_stmt, &
                          r_namelist_stmt, r_namelist_group_object, r_io_control_spec, r_forall_construct, r_forall_stmt, &
                            r_associate_construct, r_select_type_construct, &
                          r_select_rank_construct
  use symbols, only: symbol, symbols_used, scope, types, enter, enter_alias, enter_at, find_outward, open_block, &
                     current_scope, unit_scope, change_scope, s_variable, s_unknown, s_intrinsic, s_type, s_generic, &
                                             s_component, s_group, s_function, entry, usual_type, &
                     b_integer, b_real, b_complex, b_logical, b_derived, b_character, b_unknown, a_assumed_size, a_deferred, &
                     intent_none, intent_in, is_procedure_kind, find
  use constant_values, only: find_value
  use expression_types, only: find_types, need_scalar, find_type
  use directive_constructs, only: clause_of, read_items, d_parallel, d_do, d_task, d_taskloop, d_target, d_teams, &
                                  d_distribute, d_loop, d_assume, d_tile, d_error, d_other, &
                                  k_private, k_firstprivate, k_lastprivate, k_reduction, k_shared, k_default, k_copyin, &
                                  k_copyprivate, k_threads, k_if, k_schedule, k_collapse, k_ordered, k_linear, k_filter, &
                                  k_expression, k_in_reduction, k_depend, d_simd, k_teams, k_limit, k_final, k_detach, &
                                  k_grain, k_tasks, k_message, k_numbers, k_placement, k_allocators
  use symbols, only: s_module, s_program, s_constant
  use directive_constructs, only: read_node, is_loop
  use list_rules, only: check_lists
  use value_rules, only: check_values
  use loop_rules, only: check_loops
  use branch_rules, only: note_block
  use clause_rules, only: is_word
  use declared_directives, only: check_declared
  use variant_rules, only: local_way, w_group
  use region_rules, only: own_tokens, check_region, enter_region, leave_region
  implicit none
  private
  public :: open_directive_meaning, open_region, close_region, find_clauses, find_placements, next_private, &
            open_statement_of, set_statement_of, add_local, &
            find_directive_declaration
  public :: f_private, f_first, f_last, f_reduction, f_copyin, f_copyprivate, f_loop, f_linear

  integer, parameter :: placed_limit = 200
  integer :: placed_symbol(placed_limit), placed = 0 ! by directives allocate
  integer, parameter :: f_private = 1, f_first = 2, f_last = 4, f_reduction = 8, f_copyin = 16, f_copyprivate = 32, f_loop = 64, &
                        f_linear = 128

  ! Statements for the values of these variables. Their names are known in a scope around each statement
  integer :: w_transfer, w_priv, w_orig, w_in, w_out, w_call, w_huge, w_allocated
  integer :: w_procedure(4)                          ! what procedures omp_priv, omp_orig, omp_in and omp_out are called
  integer :: w_operator(9)                          ! and, or, eqv, neqv, iand, ior, ieor, max, min
  integer, parameter :: s_copy = 1, s_point = 2, s_copy_allocated = 3, s_give_back = 4, s_zero = 5, s_one = 6, s_true = 7, &
                        s_false = 8, s_all_bits = 9, s_least = 10, s_least_real = 11, s_most = 12, s_add = 13, s_multiply = 14, &
                        s_and = 15, s_or = 16, s_eqv = 17, s_neqv = 18, s_iand = 19, s_ior = 20, s_ieor = 21, s_max = 22, &
                        s_min = 23, s_point_back = 24, s_allocate = 25, s_allocate_there = 26
  integer :: text_of(26)                             ! first token of each, 0: they have not been read

  ! declare reduction (name : types : combiner) initializer(...)
  type :: reduction_record
    integer :: name                                  ! value of the token of the operator
    integer :: type
    integer :: scope
    integer :: combiner, combiner_end                ! tokens
    integer :: start, start_end                      ! of the initializer, 0: none
  end type reduction_record
  integer, parameter :: reduction_limit = 500
  type(reduction_record) :: reduction(reduction_limit)
  integer :: reductions

  integer, parameter :: around_limit = 100
  integer :: around(around_limit), arounds = 0       ! constructs that are being read, the outer ones first

  integer, parameter :: seen_limit = 5000
  integer :: seen_token(seen_limit), seen_count      ! names in a construct
  logical :: seen_used(seen_limit)                   ! somewhere the name means the variable outside
  logical :: seen_excluded(seen_limit)               ! somewhere it means one of an inner construct
  logical :: seen_loop(seen_limit)
  integer :: hidden(seen_limit), hidden_count = 0    ! values of the names that mean one of an inner construct here
  logical :: seen_simd(seen_limit)                   ! variable of a loop with simd
  logical :: seen_inner(seen_limit)                  ! variable of a loop within another parallel construct or an array

contains

  subroutine open_directive_meaning()                ! before the tokens are read
    call enter_text(spelling, 'omp_priv', w_priv)
    call enter_text(spelling, 'transfer', w_transfer)
    call enter_text(spelling, 'omp_orig', w_orig)
    call enter_text(spelling, 'omp_in', w_in)
    call enter_text(spelling, 'omp_out', w_out)
    call enter_text(spelling, 'call', w_call)
    call enter_text(spelling, 'huge', w_huge)
    call enter_text(spelling, 'allocated', w_allocated)
    call enter_text(spelling, 'and', w_operator(1))
    call enter_text(spelling, 'or', w_operator(2))
    call enter_text(spelling, 'eqv', w_operator(3))
    call enter_text(spelling, 'neqv', w_operator(4))
    call enter_text(spelling, 'iand', w_operator(5))
    call enter_text(spelling, 'ior', w_operator(6))
    call enter_text(spelling, 'ieor', w_operator(7))
    call enter_text(spelling, 'max', w_operator(8))
    call enter_text(spelling, 'min', w_operator(9))
    call enter_text(spelling, 'omp_priv()', w_procedure(1))
    call enter_text(spelling, 'omp_orig()', w_procedure(2))
    call enter_text(spelling, 'omp_in()', w_procedure(3))
    call enter_text(spelling, 'omp_out()', w_procedure(4))
    text_of(1) = 0
    reductions = 0
  end subroutine open_directive_meaning

  subroutine read_texts()
    if (text_of(1) > 0) return
    own_tokens = tokens
    call add_text(s_copy, 'omp_priv=omp_orig')
    call add_text(s_point, 'omp_priv=>omp_orig')
    call add_text(s_point_back, 'omp_orig=>omp_priv')
    call add_text(s_copy_allocated, 'if(allocated(omp_orig))omp_priv=omp_orig')
    call add_text(s_allocate, 'allocate(omp_priv,source=omp_orig)')
    call add_text(s_allocate_there, 'if(allocated(omp_orig))allocate(omp_priv,source=omp_orig)')
    call add_text(s_give_back, 'omp_orig=omp_priv')
    call add_text(s_zero, 'omp_priv=0')
    call add_text(s_one, 'omp_priv=1')
    call add_text(s_true, 'omp_priv=.true.')
    call add_text(s_false, 'omp_priv=.false.')
    call add_text(s_all_bits, 'omp_priv=-1')
    call add_text(s_least, 'omp_priv=-huge(omp_priv)-1')
    call add_text(s_least_real, 'omp_priv=-huge(omp_priv)')
    call add_text(s_most, 'omp_priv=huge(omp_priv)')
    call add_text(s_add, 'omp_out=omp_out+omp_in')
    call add_text(s_multiply, 'omp_out=omp_out*omp_in')
    call add_text(s_and, 'omp_out=omp_out.and.omp_in')
    call add_text(s_or, 'omp_out=omp_out.or.omp_in')
    call add_text(s_eqv, 'omp_out=omp_out.eqv.omp_in')
    call add_text(s_neqv, 'omp_out=omp_out.neqv.omp_in')
    call add_text(s_iand, 'omp_out=iand(omp_out,omp_in)')
    call add_text(s_ior, 'omp_out=ior(omp_out,omp_in)')
    call add_text(s_ieor, 'omp_out=ieor(omp_out,omp_in)')
    call add_text(s_max, 'omp_out=max(omp_out,omp_in)')
    call add_text(s_min, 'omp_out=min(omp_out,omp_in)')
  end subroutine read_texts

  subroutine add_text(number, text)                  ! behind the source
    integer, intent(in) :: number
    character(len=*), intent(in) :: text
    integer :: first
    first = source_text%length + 1
    call put_text(source_text, text)
    call put_text(source_text, achar(10))
    call put_text(source_text, achar(10))
    source_text%length = source_text%length - 1
    text_of(number) = tokens + 1
    call read_more_tokens(source_text, first, source_text%length)
  end subroutine add_text

  ! ------ Constructs

  ! Clauses, and the scope of the construct with its variables. The scope stays open
  subroutine open_region(n)
    integer, intent(in) :: n
    integer :: code, c, outside
    call read_texts()
    code = node(n)%type
    if (code /= d_simd .and. code /= d_assume .and. code /= d_tile .and. code /= d_error .and. code /= d_other) then
      if (is_in_pure(0)) call reject(node(n)%token, 'not possible in a pure procedure')
    end if
    call find_clauses(n)
    arounds = min(arounds + 1, around_limit)
    around(arounds) = n
    call enter_region(n)
    if (combined_part(n) == 0) then
      if (is_loop(code)) call check_loops(n, is_openacc(n))
      if (code /= d_tile .and. code /= d_assume) call note_block(n)
    end if
    outside = current_scope
    call open_block()
    node(n)%symbol = current_scope
    scope(current_scope)%region = code
    c = node(n)%child
    do while (c > 0)
      if (node(c)%kind == r_directive_clause) call find_list(n, c, outside)
      c = node(c)%next
    end do
    if (code == d_do .or. code == d_taskloop .or. code == d_distribute .or. code == d_loop) call find_loop_variables(n, outside)
    if (code == d_simd .and. .not. is_inner_part(n)) call find_loop_variables(n, outside)
    if (code == d_parallel .or. code == d_task .or. code == d_target .or. code == d_teams) call find_others(n, code, outside)
    c = node(n)%child
    do while (c > 0)
      if (node(c)%kind == r_directive_clause .and. node(c)%type == k_placement) call place_privates(n, c, outside)
      c = node(c)%next
    end do
  end subroutine open_region

  subroutine close_region()                          ! behind its statements
    integer :: around_it
    around_it = 0
    if (arounds > 1) around_it = around(arounds - 1)
    call leave_region((around(arounds)), around_it)
    arounds = arounds - 1
  end subroutine close_region

  function is_openacc(n) result(answer)              ! a directive of OpenACC
    integer, intent(in) :: n
    logical :: answer
    integer :: w_openacc
    call enter_text(spelling, 'acc$directive', w_openacc)
    answer = token(node(n)%token)%value == w_openacc
  end function is_openacc

  subroutine find_clauses(n)
    integer, intent(in) :: n
    integer :: c, around_it
    around_it = 0
    if (arounds > 0) around_it = node(around(arounds))%token
    if (around_it /= node(n)%token) then             ! once for a combined directive
      call check_region(n)
      call check_lists(n, is_openacc(n))
    end if
    c = node(n)%child
    do while (c > 0)
      if (node(c)%kind == r_directive_clause) call find_values(c)
      c = node(c)%next
    end do
    if (around_it /= node(n)%token) call check_values(n)
  end subroutine find_clauses

  subroutine find_values(c)                          ! outside of the construct. node%rank of collapse and ordered: the number
    integer, intent(in) :: c
    integer(int64) :: value
    logical :: is_known
    integer :: e
    e = node(c)%child
    select case (node(c)%type)
    case (k_threads, k_schedule, k_filter, k_expression, k_teams, k_limit, k_grain, k_tasks)
      if (e == 0) return
      call find_types(e)
      if (base_of((node(e)%type)) == b_logical .and. node(c)%type == k_expression) return
      call need_scalar(e, b_integer)
    case (k_numbers)
      do while (e > 0)
        call find_types(e)
        call need_scalar(e, b_integer)
        e = node(e)%next
      end do
    case (k_placement)
      call find_placement(c)
    case (k_message)
      call find_types(e)
      call need_scalar(e, b_character)
    case (k_if, k_final)
      call find_types(e)
      call need_scalar(e, b_logical)
    case (k_depend)
      do while (e > 0)
        call find_types(e)
        call need_scalar(e, b_integer)
        e = node(e)%next
      end do
    case (k_collapse, k_ordered)
      node(c)%rank = 0
      if (e == 0) return
      call find_types(e)
      call need_scalar(e, b_integer)
      call find_value(e, value, is_known)
      if (.not. is_known) call reject(node(e)%token, 'has to be constant')
      if (value <= 0) call reject(node(e)%token, 'has to be positive')
      node(c)%rank = int(value)
    end select
  end subroutine find_values

  subroutine find_placement(c)                       ! the alignment and the allocator. The variables follow
    integer, intent(in) :: c
    integer :: e, i
    e = node(c)%child
    do i = 1, 2
      if (node(e)%kind /= e_empty) then
        call find_types(e)
        call need_scalar(e, b_integer)
      end if
      e = node(e)%next
    end do
  end subroutine find_placement

  !> allocate (...: a, b): the variables that the clauses of this directive have made
  subroutine place_privates(n, c, outside)
    integer, intent(in) :: n, c, outside
    integer :: alignment, allocator, item, s, here
    alignment = node(c)%child
    allocator = node(alignment)%next
    item = node(allocator)%next
    here = current_scope
    do while (item > 0)
      if (node(item)%kind == e_name) then
        s = find_outward(here, token(node(item)%token)%value)
        if (s > 0) then
          if (symbol(s)%token > node(n)%token .and. symbol(s)%token < node_end(n)) then
            if (node(alignment)%kind /= e_empty) symbol(s)%alignment = alignment
            if (node(allocator)%kind /= e_empty) symbol(s)%allocator = allocator
            if (symbol(s)%alignment == 0 .and. symbol(s)%allocator == 0) symbol(s)%allocator = allocator
          end if
        end if
      end if
      item = node(item)%next
    end do
    call change_scope(outside)
    item = node(allocator)%next
    do while (item > 0)
      if (node(item)%kind == e_name) call find_variable(item)
      item = node(item)%next
    end do
    call change_scope(here)
  end subroutine place_privates

  subroutine find_placements(n)                      ! allocate and allocators in front of the statement allocate
    integer, intent(in) :: n
    integer :: c, item
    c = node(n)%child
    do while (c > 0)
      if (node(c)%kind == r_directive_clause .and. node(c)%type == k_placement) then
        item = node(node(node(c)%child)%next)%next
        do while (item > 0)
          if (node(item)%kind /= 0) call find_types(item)
          item = node(item)%next
        end do
      end if
      c = node(c)%next
    end do
  end subroutine find_placements

  function node_end(n) result(t)                     ! the end of the directive
    integer, intent(in) :: n
    integer :: t
    t = node(n)%token
    do while (token(t)%kind /= k_end)
      t = t + 1
    end do
  end function node_end

  subroutine find_list(n, c, outside)                ! the variables of a clause. outside: scope around the construct
    integer, intent(in) :: n, c, outside
    integer :: item, ways, following
    ways = 0
    select case (node(c)%type)
    case (k_private)
      ways = f_private
    case (k_firstprivate)
      ways = f_first
    case (k_lastprivate)
      ways = f_last
      if (node(c)%rank > 0) ways = f_first + f_last  ! conditional: it stays if no iteration sets it
      if (node(n)%type == d_simd) ways = f_first + f_last            ! it stays if the loop does nothing
    case (k_reduction)
      ways = f_reduction
    case (k_linear)
      ways = f_linear
    case (k_copyin)
      ways = f_copyin
    case (k_copyprivate)
      ways = f_copyprivate
    case (k_shared, k_in_reduction, k_detach, k_allocators)
      ways = 0
    case default
      return
    end select
    if (node(c)%type == k_in_reduction) return
    if (node(c)%type == k_allocators) then
      call find_allocators(n, c, outside)
      return
    end if
    if (ways == f_linear .and. node(c)%rank > 0) call find_step(node(c)%rank, outside)
    item = node(c)%child
    do while (item > 0)
      following = node(item)%next
      if (node(item)%kind == 0) then
        call find_common(n, c, item, ways, outside)
      else
        call find_item(n, c, item, ways, outside)
      end if
      item = following
    end do
  end subroutine find_list

  ! A variable among the allocators of the clause is private and gets a new allocator. One of OpenMP is there already
  subroutine find_allocators(n, c, outside)
    integer, intent(in) :: n, c, outside
    integer :: space, traits, allocator, following, here
    space = node(c)%child
    do while (space > 0)
      traits = node(space)%next
      allocator = node(traits)%next
      following = node(allocator)%next
      here = current_scope
      call change_scope(outside)
      if (node(space)%kind /= e_empty) then
        call find_types(space)
        call need_scalar(space, b_integer)
      end if
      if (node(traits)%kind /= e_empty) then
        call find_types(traits)
        if (base_of((node(traits)%type)) /= b_unknown) then       ! omp_lib is not known everywhere
          if (node(traits)%rank /= 1 .or. base_of((node(traits)%type)) /= b_derived) call reject(node(traits)%token, &
            'needs an array of the type omp_alloctrait')
        end if
      end if
      call find_types(allocator)
      call need_scalar(allocator, b_integer)
      call change_scope(here)
      if (symbol(node(allocator)%symbol)%kind == s_variable) then
        call add_private(n, c, (node(allocator)%token), (node(allocator)%symbol), 0, f_private)
      else if (node(space)%kind /= e_empty .or. node(traits)%kind /= e_empty) then
        call reject(node(allocator)%token, 'an allocator of OpenMP has its memory and traits already')
      end if
      space = following
    end do
  end subroutine find_allocators

  subroutine find_step(e, outside)
    integer, intent(in) :: e, outside
    integer :: here
    here = current_scope
    call change_scope(outside)
    call find_types(e)
    call change_scope(here)
  end subroutine find_step

  subroutine find_common(n, c, item, ways, outside)              ! all variables of /name/ that are known here
    integer, intent(in) :: n, c, item, ways, outside
    integer :: s, last, name, seen
    logical :: is_found, is_own
    name = token(node(item)%token)%value
    is_found = .false.
    is_own = .false.
    last = symbols_used
    do s = 1, last
      if (symbol(s)%common == name .and. symbol(s)%scope == unit_scope(outside)) is_own = .true.
    end do
    do s = 1, last
      if (symbol(s)%common /= name .or. symbol(s)%scope == current_scope) cycle
      if (is_own .and. symbol(s)%scope /= unit_scope(outside)) cycle       ! that of a module with the same name
      seen = find_outward(outside, symbol(s)%name)
      if (seen == 0) cycle
      if (seen /= s .and. scope(symbol(seen)%scope)%region == 0) cycle             ! otherwise it is private around the construct
      is_found = .true.
      if (ways > 0) call add_private(n, c, (node(item)%token), seen, 0, ways)
    end do
    if (.not. is_found) call reject(node(item)%token, 'no common block')
  end subroutine find_common

  subroutine find_item(n, c, item, ways, outside)
    integer, intent(in) :: n, c, item, ways, outside
    integer :: name, s, here, section
    name = item
    do while (node(name)%kind /= e_name .and. node(name)%child > 0)
      name = node(name)%child
    end do
    section = 0
    if (name /= item) then
      if (node(c)%type /= k_reduction .or. node(item)%kind /= e_arguments) call reject(node(item)%token, 'needs a variable')
      section = item
    end if
    here = current_scope
    call change_scope(outside)
    call find_variable(name)
    if (section > 0) call find_types(section)
    call change_scope(here)
    s = node(name)%symbol
    if (section > 0) then
      if (node(section)%rank /= symbol(s)%rank) call reject(node(section)%token, 'needs a section in each dimension')
    end if
    if (symbol(s)%kind == s_unknown .or. symbol(s)%kind == s_constant .and. is_openacc(n)) return
    if (symbol(s)%kind /= s_variable) call reject(node(name)%token, 'needs a variable')
    if (ways == 0) return
    call add_private(n, c, (node(name)%token), s, section, ways)
  end subroutine find_item

  subroutine find_variable(name)                     ! or a procedure pointer, which is no value
    integer, intent(in) :: name
    integer :: s
    s = find_outward(current_scope, token(node(name)%token)%value)
    if (s > 0) then
      if (symbol(s)%kind == s_variable .and. symbol(s)%is_procedure) then
        node(name)%symbol = s
        node(name)%type = symbol(s)%type
        return
      end if
    end if
    call find_types(name)
  end subroutine find_variable

  ! ------ Variables of a construct

  function private_of(n, s) result(p)                ! the node for the variable s outside, 0: none
    integer, intent(in) :: n, s
    integer :: p
    p = node(n)%child
    do while (p > 0)
      if (node(p)%kind == r_directive_private) then
        if (node(node(p)%child)%symbol == s) return
      end if
      p = node(p)%next
    end do
  end function private_of

  subroutine add_local(n, t, s, ways)                ! do concurrent ... local (s). n: the locality with its list
    integer, intent(in) :: n, t, s, ways
    call read_texts()
    node(n)%rank = node(n)%token + 2                 ! reduce (+: s)
    call add_private(n, n, t, s, 0, ways)
  end subroutine add_local

  ! c: clause, 0: none. t: token with the name. s: the variable outside. section: node of a part of it, 0: all
  subroutine add_private(n, c, t, s, section, ways)
    integer, intent(in) :: n, c, t, s, section, ways
    integer :: p, own, outer, before, place
    before = private_of(n, s)
    if (before > 0) then
      if (node(before)%type == f_first .and. (ways == f_last .or. ways == f_first + f_last) .or. &
          (node(before)%type == f_last .or. node(before)%type == f_first + f_last) .and. ways == f_first) then
        node(before)%type = f_first + f_last
        call set_statements(before, c, s, node(before)%symbol)
        return
      end if
      if (c > 0) call reject(t, 'stands already in another clause')
      return
    end if
    call check_private(t, s, ways)
    call new_node(r_directive_private, t, p)
    node(p)%type = ways
    if (section > 0) then
      outer = section
    else
      call new_node(e_name, t, outer)
      node(outer)%symbol = s
      node(outer)%type = symbol(s)%type
      node(outer)%rank = symbol(s)%rank
    end if
    node(outer)%next = 0
    node(p)%child = outer
    if (ways == f_copyin .or. ways == f_copyprivate) then
      call enter_at(current_scope, 0, s_variable, t, own)        ! the same variable of another thread
      place = symbol(own)%scope
      symbol(own) = symbol(s)
      symbol(own)%scope = place
      symbol(own)%is_threadprivate = .false.
      symbol(own)%is_saved = .false.
      symbol(own)%alignment = 0
      symbol(own)%allocator = 0
      symbol(own)%argument = 0
      symbol(own)%common = 0
      node(p)%symbol = own
      call set_statements(p, c, own, s)
    else
      call enter(name_here(t, s), s_variable, t, own)
      place = symbol(own)%scope
      symbol(own) = symbol(s)
      symbol(own)%scope = place
      symbol(own)%token = t
      symbol(own)%alignment = 0
      symbol(own)%allocator = 0
      symbol(own)%argument = 0
      symbol(own)%intent = intent_none
      symbol(own)%is_optional = .false.
      symbol(own)%is_value = .false.
      symbol(own)%is_saved = .false.
      symbol(own)%is_protected = .false.
      symbol(own)%is_fixed = .false.
      symbol(own)%is_threadprivate = .false.
      symbol(own)%common = 0
      symbol(own)%start = 0
      ! memory of its own instead of a target, and for another dynamic type
      if (ways == f_reduction .and. symbol(s)%is_pointer .or. is_class_type((symbol(s)%type)) .and. .not. symbol(s)%is_pointer) then
        symbol(own)%is_pointer = .false.
        symbol(own)%is_allocatable = .true.
      end if
      node(p)%symbol = own
      if (symbol(s)%is_address) call add_pointees(s, own)
      outer = s
      if (section > 0) then
        call make_section(own)
        call enter_at(current_scope, 0, s_variable, t, outer)    ! the section outside
        symbol(outer) = symbol(own)
        symbol(outer)%name = 0
        node(p)%rank = outer
      end if
      call set_statements(p, c, outer, own)
    end if
    node(p)%next = node(n)%child                     ! the block stays the last part
    node(n)%child = p
  end subroutine add_private

  function name_here(t, s) result(name)              ! of the variable s, which can have another one in its module. t can name its block
    integer, intent(in) :: t, s
    integer :: name
    name = symbol(s)%name
    if (token(t)%kind == k_name) then
      if (find_outward(current_scope, token(t)%value) == s) name = token(t)%value
    end if
  end function name_here

  subroutine add_pointees(p, own)                    ! pointer (p, a): in the construct a stands at the address in the own p
    integer, intent(in) :: p, own
    integer :: s, last, new, place
    last = symbols_used
    do s = 1, last
      if (symbol(s)%address /= p) cycle
      call enter((symbol(s)%name), s_variable, (symbol(s)%token), new)
      place = symbol(new)%scope
      symbol(new) = symbol(s)
      symbol(new)%scope = place
      symbol(new)%address = own
    end do
  end subroutine add_pointees

  subroutine make_section(own)                       ! an array whose bounds only the run knows
    integer, intent(in) :: own
    symbol(own)%shape = a_deferred
    symbol(own)%bounds = 0
    symbol(own)%elements = -1
    symbol(own)%is_allocatable = .false.
  end subroutine make_section

  subroutine check_private(t, s, ways)
    integer, intent(in) :: t, s, ways
    if (ways == f_copyin) then
      if (.not. symbol(s)%is_threadprivate) call reject(t, 'needs a threadprivate variable')
      return
    end if
    if (ways == f_copyprivate) then
      if (symbol(s)%intent == intent_in) call reject(t, 'cannot be changed')
      return
    end if
    if (symbol(s)%is_threadprivate) call reject(t, 'a threadprivate variable')
    if (symbol(s)%shape == a_assumed_size .and. symbol(s)%rank > 0 .and. ways /= f_reduction) call reject(t, &
      'the size of the array is not known')
    if (symbol(s)%intent == intent_in .and. ways /= f_first) then
      call reject(t, 'cannot be changed')
    end if
    if (ways == f_reduction .and. symbol(s)%is_pointer .and. symbol(s)%rank < 0) call reject(t, 'not possible here')
  end subroutine check_private

  ! ------ First and last values. The parts of the node p behind the variable: texts as nodes 0 whose symbol is the first token, which
  ! find_statement reads

  subroutine set_statements(p, c, outside, own)
    integer, intent(in) :: p, c, outside, own
    integer :: first, last, ways, outer, more
    ways = node(p)%type
    first = 0
    last = 0
    more = 0                                         ! user reduction
    if (iand(ways, f_first) > 0 .or. ways == f_copyin .or. ways == f_copyprivate) then
      first = text_of(s_copy)
      if (symbol(own)%is_pointer .or. symbol(own)%is_procedure) first = text_of(s_point)
      if (symbol(own)%is_allocatable) first = text_of(s_copy_allocated)
      if (is_class_type((symbol(own)%type)) .and. .not. symbol(own)%is_pointer) then
        first = text_of(s_allocate)
        if (symbol(own)%is_allocatable .and. symbol(outside)%is_allocatable) first = text_of(s_allocate_there)
      end if
    end if
    if (ways == f_linear) then
      first = text_of(s_copy)
      if (symbol(own)%is_allocatable) first = text_of(s_copy_allocated)
      last = text_of(s_give_back)
    end if
    if (iand(ways, f_last) > 0) then
      last = text_of(s_give_back)
      if (symbol(own)%is_pointer .or. symbol(own)%is_procedure) last = text_of(s_point_back)
    end if
    if (ways == f_reduction) call find_reduction(c, own, first, last, more)
    outer = node(p)%child
    call add_part_for(outer, first, own, outside, more)
    call add_part_for((node(outer)%next), last, own, outside, more)
  end subroutine set_statements

  subroutine add_part_for(before, text, own, outside, more)      ! own, outside: the symbols that the text means
    integer, intent(in) :: before, text, own, outside, more
    integer :: part
    call new_node(0, (node(before)%token), part)
    if (text == 0) node(part)%kind = e_empty
    node(part)%symbol = text
    node(part)%type = own
    node(part)%rank = outside
    node(part)%last = more                           ! scope of the declaration of a reduction, 0: none
    node(before)%next = part
  end subroutine add_part_for

  ! The next one of these texts in the node p, 0: none
  function next_private(p) result(part)
    integer, intent(in) :: p
    integer :: part
    part = node(node(p)%child)%next
    do while (part > 0)
      if (node(part)%kind == 0) return
      part = node(part)%next
    end do
  end function next_private

  ! Opens a scope in which the names of the text have their meaning, and reads it. here: the scope to return to
  subroutine open_statement_of(part, statement, here)
    integer, intent(in) :: part
    integer, intent(out) :: statement, here
    integer :: behind, rule, own, outside, first, i, s
    here = current_scope
    own = node(part)%type
    outside = node(part)%rank
    first = node(part)%symbol
    if (node(part)%last > 0) call change_scope(node(part)%last)
    call open_block()
    if (node(part)%last > 0) then
      do i = 1, 4
        s = find_outward(current_scope, variable_of(i))
        if (s > 0) call enter_alias(w_procedure(i), s, 0)
      end do
    end if
    call enter_alias(w_priv, own, 0)
    call enter_alias(w_orig, outside, 0)
    call enter_alias(w_in, own, 0)
    call enter_alias(w_out, outside, 0)
    if (node(part)%last == 0) then                   ! max can be another name here
      do i = 1, 7
        s = 0
        if (i <= 5) s = intrinsic_named(w_operator(i + 4))
        if (i == 6) s = intrinsic_named(w_huge)
        if (i == 7) s = intrinsic_named(w_allocated)
        if (s > 0) call enter_alias((symbol(s)%name), s, 0)
      end do
    end if
    rule = r_assignment_stmt
    if (first == text_of(s_point) .or. first == text_of(s_point_back)) rule = r_pointer_assignment_stmt
    if (first == text_of(s_copy_allocated) .or. first == text_of(s_allocate_there)) rule = r_if_stmt
    if (first == text_of(s_allocate)) rule = r_allocate_stmt
    if (token(first)%value == w_call .and. token(first)%kind == k_name) rule = r_call_stmt
    call new_node(0, first, statement)
    call read_rule(rule, first, behind)
    if (behind == 0) call reject(first, 'needs an assignment or a call')
    statement = statement + 1
  end subroutine open_statement_of

  function variable_of(i) result(name)               ! of a reduction
    integer, intent(in) :: i
    integer :: name
    name = w_priv
    if (i == 2) name = w_orig
    if (i == 3) name = w_in
    if (i == 4) name = w_out
  end function variable_of

  subroutine set_statement_of(p, part, statement)    ! puts it in the place of its text
    integer, intent(in) :: p, part, statement
    integer :: before
    before = node(p)%child
    do while (node(before)%next /= part)
      before = node(before)%next
    end do
    node(statement)%next = node(part)%next
    node(before)%next = statement
  end subroutine set_statement_of

  subroutine find_reduction(c, own, first, last, more)
    integer, intent(in) :: c, own
    integer, intent(out) :: first, last, more
    integer :: t, base, i, t_place, word
    character(len=1) :: op
    logical :: is_real
    first = 0
    last = 0
    more = 0
    t = node(c)%rank                                 ! the operator
    call find_declared(t, own, i)
    if (i > 0) then
      first = reduction(i)%start
      if (first == 0) then                           ! as if it were saved
        select case (base_of((symbol(own)%type)))
        case (b_integer, b_real, b_complex)
          first = text_of(s_zero)
        case (b_logical)
          first = text_of(s_false)
        end select
      end if
      last = reduction(i)%combiner
      more = reduction(i)%scope
      if (base_of((symbol(own)%type)) == b_character .and. symbol(own)%rank > 0) then
        call copy_for_elements(first, symbol(own)%rank)
        call copy_for_elements(last, symbol(own)%rank)
      end if
      return
    end if
    base = base_of((symbol(own)%type))
    is_real = base == b_real
    t_place = node(c)%child
    if (token(t)%kind == k_symbol) then
      op = ' '
      if (is_symbol(t, '+', ' ') .or. is_symbol(t, '-', ' ')) op = '+'
      if (is_symbol(t, '*', ' ')) op = '*'
      if (op == ' ') call reject(t, 'no operator for a reduction')
      if (base /= b_integer .and. base /= b_real .and. base /= b_complex) call reject(node(t_place)%token, &
        'the reduction needs a number')
      first = text_of(s_zero)
      last = text_of(s_add)
      if (op == '*') first = text_of(s_one)
      if (op == '*') last = text_of(s_multiply)
      return
    end if
    word = token(t)%value
    if (token(t)%kind == k_name) then
      i = find_outward(current_scope, word)          ! ior can have another name here
      if (i > 0) then
        if (symbol(i)%kind == s_intrinsic) word = symbol(i)%name
        if (symbol(i)%kind == s_function) call reject(t, 'no operator for a reduction')
        if (symbol(i)%kind == s_variable) then       ! integer :: ior only gives the function its type
          if (symbol(i)%rank > 0 .or. .not. is_called_behind(t)) call reject(t, 'no operator for a reduction')
        end if
      end if
    end if
    do i = 1, 9
      if (word /= w_operator(i)) cycle
      if ((token(t)%kind == k_dotted) .neqv. i <= 4) cycle
      last = text_of(s_and + i - 1)
      first = text_of(s_false)
      if (i == 1 .or. i == 3) first = text_of(s_true)
      if (i == 5) first = text_of(s_all_bits)
      if (i == 6 .or. i == 7) first = text_of(s_zero)
      if (i == 8) first = text_of(s_least)
      if (i == 8 .and. is_real) first = text_of(s_least_real)
      if (i == 9) first = text_of(s_most)
      if (i <= 4 .and. base /= b_logical) call reject(node(t_place)%token, 'the reduction needs a logical value')
      if (i >= 5 .and. base /= b_integer .and. .not. (i >= 8 .and. is_real)) call reject(node(t_place)%token, &
        'the reduction needs another type')
    end do
    if (last == 0) call reject(t, 'no operator for a reduction')
  end subroutine find_reduction

  function is_called_behind(t) result(answer)        ! ior (i, 3) in the statements that follow in this unit
    integer, intent(in) :: t
    logical :: answer
    integer :: i, w_end, unit, w_unit(3)
    call enter_text(spelling, 'end', w_end)
    call enter_text(spelling, 'program', w_unit(1))
    call enter_text(spelling, 'subroutine', w_unit(2))
    call enter_text(spelling, 'function', w_unit(3))
    answer = .false.
    i = t + 2
    do while (i < size(token) - 1)
      if (token(i)%kind == k_end .and. token(i + 1)%kind == k_name .and. token(i + 1)%value == w_end) then
        if (token(i + 2)%kind == k_end) return
        do unit = 1, 3
          if (token(i + 2)%value == w_unit(unit) .and. token(i + 2)%kind == k_name) return
        end do
      end if
      if (token(i)%kind == k_name .and. token(i)%value == token(t)%value .and. is_symbol(i + 1, '(', ' ')) then
        answer = .true.
        return
      end if
      i = i + 1
    end do
  end function is_called_behind

  ! omp_out(1:2) means a part of each element of the array: omp_out(:, :)(1:2)
  subroutine copy_for_elements(first, rank)
    integer, intent(inout) :: first
    integer, intent(in) :: rank
    integer :: t, i, k, copy
    logical :: is_part
    if (first == 0) return
    copy = tokens + 1
    t = first
    do while (token(t)%kind /= k_end)
      call copy_token(t)
      is_part = .false.
      if (token(t)%kind == k_name .and. is_symbol(t + 1, '(', ' ')) then
        do i = 1, 4
          if (token(t)%value == variable_of(i)) is_part = .true.
        end do
      end if
      if (is_part) then
        do k = 1, rank
          if (k == 1) call copy_symbol(t, '(')
          if (k > 1) call copy_symbol(t, ',')
          call copy_symbol(t, ':')
        end do
        call copy_symbol(t, ')')
      end if
      t = t + 1
    end do
    call copy_token(t)
    first = copy
  end subroutine copy_for_elements

  subroutine copy_symbol(t, text)                    ! t: the token at whose place it stands
    integer, intent(in) :: t
    character(len=1), intent(in) :: text
    call copy_token(t)
    token(tokens)%kind = k_symbol
    token(tokens)%value = symbol_code(text, ' ')
    token(tokens)%suffix = 0
  end subroutine copy_symbol

  ! ------ Loops and the variables that no clause names

  subroutine find_loop_variables(n, outside)         ! those of the loops that belong to the construct are private
    integer, intent(in) :: n, outside
    integer :: loop, name, s, i, count, here, ways
    logical :: keeps_last                            ! with simd in the same directive
    count = loops_of(n)
    loop = child_of_kind(n, r_block)
    if (loop == 0) return
    loop = node(loop)%child
    keeps_last = .false.
    i = combined_part(n)
    do while (i > 0)
      if (node(i)%type == d_simd) keeps_last = .true.
      i = combined_part(i)
    end do
    do i = 1, count
      call find_inner_loop(loop)
      if (loop == 0) exit
      name = variable_of_loop(loop)
      if (name > 0) then
        here = current_scope
        call change_scope(outside)
        call find_types(name)
        call change_scope(here)
        s = node(name)%symbol
        if (symbol(s)%kind == s_variable .and. .not. symbol(s)%is_threadprivate .and. private_of(n, s) == 0) then
          ways = f_private + f_loop
          if (combined_part(n) > 0 .and. is_listed(n, s)) ways = 0           ! lastprivate of an inner part
          if (keeps_last .and. ways > 0) ways = f_last + f_loop
          if (node(n)%type == d_simd .and. ways > 0) ways = f_first + f_last + f_loop
          if (ways > 0) call add_private(n, 0, (node(name)%token), s, 0, ways)
        end if
      end if
      loop = node(node(loop)%child)%next             ! in it
    end do
  end subroutine find_loop_variables

  function is_inner_part(n) result(answer)           ! simd of do simd
    integer, intent(in) :: n
    logical :: answer
    answer = .false.
    if (arounds > 1) answer = node(around(arounds - 1))%token == node(n)%token
  end function is_inner_part

  function combined_part(n) result(inner)            ! the next construct of the same directive, 0: none
    integer, intent(in) :: n
    integer :: inner
    inner = child_of_kind(n, r_block)
    if (inner > 0) inner = node(inner)%child
    if (inner == 0) return
    if (node(inner)%kind /= r_directive_construct .or. node(inner)%token /= node(n)%token) inner = 0
  end function combined_part

  function loops_of(n) result(count)
    integer, intent(in) :: n
    integer :: count, c
    count = 1
    c = clause_of(n, k_collapse)
    if (c > 0) count = max(count, node(c)%rank)
    c = clause_of(n, k_ordered)
    if (c > 0) count = max(count, node(c)%rank)
  end function loops_of

  recursive subroutine find_inner_loop(loop)         ! from the first statement of a list to the loop in it, 0: none
    integer, intent(inout) :: loop
    do while (loop > 0)
      if (node(loop)%kind == r_do_construct) return
      if (node(loop)%kind == r_block .or. node(loop)%kind == r_block_construct .or. node(loop)%kind == r_directive_construct) then
        loop = node(loop)%child
        call find_inner_loop(loop)
        return
      end if
      loop = node(loop)%next
    end do
  end subroutine find_inner_loop

  function variable_of_loop(loop) result(name)       ! node, 0: do while and the like
    integer, intent(in) :: loop
    integer :: name, control
    name = 0
    control = child_of_kind(node(loop)%child, r_loop_control)
    if (control == 0) return
    if (node(control)%child == 0) return
    if (node(node(control)%child)%next == 0) return
    if (node(node(control)%child)%kind == e_name) name = node(control)%child
  end function variable_of_loop

  subroutine find_others(n, code, outside)
    integer, intent(in) :: n, code, outside
    integer :: i, s, ways, w_none, w_private, w_firstprivate, w_shared, clause, given
    seen_count = 0
    hidden_count = 0
    call collect_names(node(n)%last, .false.)
    call collect_members(outside)
    clause = clause_of(n, k_default)
    given = 0
    if (clause > 0) given = token(node(clause)%rank)%value
    call enter_text(spelling, 'none', w_none)
    call enter_text(spelling, 'private', w_private)
    call enter_text(spelling, 'firstprivate', w_firstprivate)
    call enter_text(spelling, 'shared', w_shared)
    do i = 1, seen_count
      if (.not. seen_used(i)) cycle
      s = find_outward(outside, token(seen_token(i))%value)
      if (s == 0) then
        if (.not. seen_loop(i) .and. given /= w_private .and. given /= w_firstprivate) cycle
        if (is_called(seen_token(i), outside)) cycle
        call declare_usual(seen_token(i), outside, s)
        if (s == 0) cycle
      end if
      if (symbol(s)%address > 0) then
        s = symbol(s)%address
        if (is_own_within(symbol(s)%name)) cycle
      end if
      if (symbol(s)%kind /= s_variable .or. symbol(s)%is_threadprivate) cycle
      if (symbol(s)%is_procedure .and. .not. symbol(s)%is_pointer) cycle
      if (symbol(s)%rank == 0 .and. .not. symbol(s)%is_pointer .and. is_symbol(seen_token(i) + 1, '(', ' ')) then
        if (base_of((symbol(s)%type)) /= b_character) cycle   ! a function that is only known by its type
      end if
      if (private_of(n, s) > 0) cycle
      ways = 0
      if (seen_loop(i) .and. code /= d_target .and. .not. is_listed(n, s)) ways = f_private + f_loop
      if (ways == 0 .and. is_listed(n, s)) cycle
      if (ways == 0 .and. given == w_private) ways = f_private
      if (ways == 0 .and. given == w_firstprivate) ways = f_first
      if (ways == 0 .and. given == w_none) then
        if ((code /= d_target .or. is_openacc(n)) .and. .not. seen_inner(i)) call check_listed(seen_token(i), s)
      end if
      if (ways == 0 .and. code == d_target .and. .not. is_openacc(n)) then
        if (needs_map(n) .and. .not. (seen_loop(i) .or. seen_simd(i) .or. seen_inner(i))) call check_listed(seen_token(i), s)
        if (symbol(s)%shape == a_assumed_size .and. symbol(s)%rank > 0) &
          call check_size_there(s)
      end if
      if (ways == 0 .and. code == d_task .and. given /= w_shared .and. is_private_there(s)) ways = f_first
      if (ways == 0 .and. code == d_target .and. is_copied_there(n, s)) ways = f_first
      if (ways == f_first .and. symbol(s)%is_optional .and. .not. (code == d_target .and. symbol(s)%is_pointer)) ways = 0
      if (ways == f_private .and. symbol(s)%shape == a_assumed_size .and. symbol(s)%rank > 0) ways = 0
      if (ways == f_first .and. (symbol(s)%rank < 0 .or. is_class_type((symbol(s)%type)) .or. symbol(s)%shape == a_assumed_size &
                                 .and. symbol(s)%rank > 0)) ways = 0
      if (ways > 0) call add_private(n, 0, seen_token(i), s, 0, ways)
    end do
  end subroutine find_others

  ! The variables behind the names of namelists and statement functions
  subroutine collect_members(outside)
    integer, intent(in) :: outside
    integer :: i, s, n, child
    logical :: is_group
    i = 0
    do while (i < seen_count)
      i = i + 1
      if (.not. seen_used(i)) cycle
      s = find_outward(outside, token(seen_token(i))%value)
      if (s == 0) cycle
      if (symbol(s)%kind == s_function .and. symbol(s)%start > 0) then
        hidden_count = 0
        child = node(symbol(s)%start)%child
        child = node(child)%next
        do while (node(child)%next > 0)              ! its arguments
          call hide_name(token(node(child)%token)%value)
          child = node(child)%next
        end do
        call collect_names(child, .false.)
        hidden_count = 0
      end if
      if (symbol(s)%kind /= s_group) cycle
      do n = 1, nodes
        if (node(n)%kind /= r_namelist_stmt) cycle
        is_group = .false.
        child = node(n)%child
        do while (child > 0)
          if (node(child)%kind /= r_namelist_group_object) then
            is_group = token(node(child)%token)%value == symbol(s)%name
          else if (is_group) then
            call note_name((node(child)%token), .false.)
          end if
          child = node(child)%next
        end do
      end do
    end do
  end subroutine collect_members

  function needs_map(n) result(answer)               ! defaultmap (none)
    integer, intent(in) :: n
    logical :: answer
    integer :: c, t
    answer = .false.
    c = node(n)%child
    do while (c > 0)
      if (node(c)%kind == r_directive_clause) then
        t = node(c)%token
        if (is_word(t, 'defaultmap')) answer = is_word(t + 2, 'none') .and. is_symbol(t + 3, ')', ' ')
      end if
      if (answer) return
      c = node(c)%next
    end do
  end function needs_map

  function is_own_within(name) result(answer)        ! a construct within this one has a variable of its own with the name
    integer, intent(in) :: name
    logical :: answer
    integer :: i
    answer = .false.
    do i = 1, seen_count
      if (token(seen_token(i))%value == name) answer = seen_excluded(i)
    end do
  end function is_own_within

  function is_copied_there(n, s) result(answer)      ! to the device: defaultmap (firstprivate: pointer), or what is usual
    integer, intent(in) :: n, s
    logical :: answer
    integer :: c, t, category, w_defaultmap, w_usual, w_firstprivate, w_all, w_category
    call enter_text(spelling, 'defaultmap', w_defaultmap)
    call enter_text(spelling, 'default', w_usual)
    call enter_text(spelling, 'firstprivate', w_firstprivate)
    call enter_text(spelling, 'all', w_all)
    category = 0
    if (symbol(s)%is_pointer) then
      call enter_text(spelling, 'pointer', category)
    else if (symbol(s)%is_allocatable) then
      call enter_text(spelling, 'allocatable', category)
    else if (symbol(s)%rank /= 0 .or. base_of((symbol(s)%type)) == b_derived) then
      call enter_text(spelling, 'aggregate', category)
    else
      call enter_text(spelling, 'scalar', category)
    end if
    answer = is_plain_scalar(s)
    c = node(n)%child
    do while (c > 0)
      if (node(c)%kind == r_directive_clause .and. token(node(c)%token)%value == w_defaultmap) then
        t = node(c)%token + 2
        w_category = w_all
        if (is_symbol(t + 1, ':', ' ')) w_category = token(t + 2)%value
        if ((w_category == w_all .or. w_category == category) .and. token(t)%value /= w_usual) &
          answer = token(t)%value == w_firstprivate
      end if
      c = node(c)%next
    end do
  end function is_copied_there

  function is_plain_scalar(s) result(answer)         ! what a device gets as a copy
    integer, intent(in) :: s
    logical :: answer
    answer = symbol(s)%rank == 0 .and. base_of((symbol(s)%type)) /= b_derived .and. .not. symbol(s)%is_saved
    if (symbol(s)%is_target .or. symbol(s)%is_allocatable .or. symbol(s)%is_pointer) answer = .false.
  end function is_plain_scalar

  function is_called(t, outside) result(answer)      ! f(...) without a declaration
    integer, intent(in) :: t, outside
    logical :: answer
    integer :: type
    call enter_text(spelling, 'call', type)
    answer = token(t - 1)%kind == k_name .and. token(t - 1)%value == type
    if (answer) return
    if (.not. is_symbol(t + 1, '(', ' ')) return
    type = usual_type(outside, token(t)%value)
    if (type > 0) answer = types(type)%base /= b_character
  end function is_called

  subroutine declare_usual(t, outside, s)            ! a variable without a declaration is known outside of the construct
    integer, intent(in) :: t, outside
    integer, intent(out) :: s
    integer :: here, name
    here = current_scope
    s = 0
    ! declared in a block within the construct, or an error that comes later
    if (usual_type(outside, token(t)%value) == 0) return
    call change_scope(outside)
    call new_node(e_name, t, name)
    call find_types(name)
    s = node(name)%symbol
    call change_scope(here)
  end subroutine declare_usual

  subroutine check_size_there(s)                     ! the device needs the size of the array
    integer, intent(in) :: s
    integer :: i
    do i = 1, arounds
      if (is_listed(around(i), s)) return
    end do
    call complain(node(around(arounds))%token, 'the size of an array is not known, so it cannot be copied')
  end subroutine check_size_there

  subroutine check_listed(t, s)                      ! default (none)
    integer, intent(in) :: t, s
    integer :: i
    if (symbol(s)%shape == a_assumed_size .and. symbol(s)%rank > 0) return
    if (symbol(s)%token == 0 .or. is_procedure_kind(s)) return
    if (is_openacc(around(arounds))) then            ! a construct data around it names the variable
      do i = 1, arounds
        if (is_listed(around(i), s)) return
      end do
    end if
    if (scope(symbol(s)%scope)%is_block .and. scope(symbol(s)%scope)%region == 0) return         ! associate names
    call object_to(t, 'stands in no clause, but default (none) needs it')
  end subroutine check_listed

  function is_private_there(s) result(answer)        ! in the construct around a task, or in the procedure if there is none
    integer, intent(in) :: s
    logical :: answer
    integer :: place
    answer = .false.
    if (symbol(s)%is_associated) return
    if (symbol(s)%is_saved .and. (.not. symbol(s)%is_kept .or. scope(symbol(s)%scope)%saves_all)) return
    place = scope(current_scope)%outer
    do while (place > 0)
      if (place == symbol(s)%scope) then
        answer = .true.
        return
      end if
      if (scope(place)%region == d_parallel) return
      if (.not. scope(place)%is_block) return
      place = scope(place)%outer
    end do
  end function is_private_there

  recursive function is_listed(n, s) result(answer)  ! in a clause such as shared or map, also of the next part of the directive
    integer, intent(in) :: n, s
    logical :: answer
    integer :: c, item
    answer = .false.
    c = combined_part(n)
    if (c > 0) answer = is_listed(c, s)
    c = node(n)%child
    do while (c > 0)
      if (node(c)%kind == r_directive_clause .and. node(c)%type /= k_placement) then
        item = node(c)%child
        do while (item > 0)
          if (node(item)%kind == e_name .and. token(node(item)%token)%value == symbol(s)%name) answer = .true.
          if (node(item)%kind == 0) then
            if (node(item)%rank < 0 .and. token(node(item)%token)%value == symbol(s)%name) answer = .true.
            if (node(item)%rank >= 0 .and. symbol(s)%common == token(node(item)%token)%value) answer = .true.
          end if
          item = node(item)%next
        end do
      end if
      c = node(c)%next
    end do
  end function is_listed

  function is_transfer(n) result(answer)             ! transfer (a, b) of the language with a variable b
    integer, intent(in) :: n
    logical :: answer
    integer :: name, first, second, s
    answer = .false.
    if (node(n)%kind /= e_arguments) return
    name = node(n)%child
    if (name == 0) return
    if (node(name)%kind /= e_name .or. token(node(name)%token)%value /= w_transfer) return
    first = node(name)%next
    if (first == 0) return
    second = node(first)%next
    if (second == 0) return
    if (node(first)%kind == e_named .or. node(second)%kind /= e_name .or. node(second)%next > 0) return
    s = find_outward(current_scope, w_transfer)
    if (s > 0) answer = symbol(s)%kind == s_intrinsic
  end function is_transfer

  ! The names in the statements of a construct. is_inner: within another construct whose loop variables are its own
  recursive subroutine collect_names(n, is_inner)
    integer, intent(in) :: n
    logical, intent(in) :: is_inner
    integer :: child, name, before
    logical :: is_own
    if (n == 0) return
    if (node(n)%kind == e_name) then
      call note_name(node(n)%token, .false.)
      return
    end if
    child = node(n)%child
    if (node(n)%kind == e_member) then
      call collect_names(child, is_inner)
      return
    end if
    if (node(n)%kind == r_association) then          ! the associate name is another variable
      name = child
      do while (node(name)%next > 0)                 ! its bounds and the selector
        name = node(name)%next
        call collect_names(name, is_inner)
      end do
      call hide_name(token(node(child)%token)%value)
      return
    end if
    if (is_transfer(n)) then                         ! only the type of the second argument counts
      call collect_names((node(child)%next), is_inner)
      return
    end if
    if (node(n)%kind == r_io_control_spec .and. child > 0) then          ! nml=group
      if (node(child)%kind == 0 .and. token(node(child)%token)%kind == k_name) call note_name(node(child)%token, .false.)
    end if
    if (node(n)%kind == r_concurrent_control) call hide_name(token(node(child)%token)%value)
    before = hidden_count
    is_own = is_inner
    if (node(n)%kind == r_assignment_stmt .and. child > 0) then          ! the value comes first
      call collect_names((node(child)%next), is_inner)
      call collect_names(child, is_inner)
      return
    end if
    if (node(n)%kind == r_directive_clause) then
      if (node(n)%type == k_placement .or. node(n)%type == k_private) return
      if (is_word(node(n)%token, 'affinity') .or. is_word(node(n)%token, 'depend')) call collect_list(node(n)%token)
      do while (child > 0)
        call collect_names(child, is_inner)
        child = node(child)%next
      end do
      return
    end if
    if (node(n)%kind == r_do_construct .and. .not. is_inner) then
      name = variable_of_loop(n)
      if (name > 0) call note_name(node(name)%token, .true.)
    end if
    if (node(n)%kind == r_do_construct .and. is_inner) then
      name = variable_of_loop(n)
      if (name > 0) call note_inner(node(name)%token)
    end if
    if (node(n)%kind == e_implied_do) then
      name = child
      do while (name > 0)
        if (node(name)%kind == e_name .and. is_symbol(node(name)%token + 1, '=', ' ')) call note_inner(node(name)%token)
        name = node(name)%next
      end do
    end if
    if (node(n)%kind == r_directive_construct) then
      if (node(n)%type == d_parallel .or. node(n)%type == d_task) is_own = .true.
      do while (child > 0)                           ! the clauses mean the variables outside
        if (node(child)%kind == r_directive_clause) call collect_names(child, is_own)
        child = node(child)%next
      end do
      call hide_own(n)
      child = node(n)%child
    end if
    do while (child > 0)
      if (node(child)%kind /= r_directive_clause) call collect_names(child, is_own)
      child = node(child)%next
    end do
    select case (node(n)%kind)
    case (r_directive_construct, r_do_construct, r_forall_construct, r_forall_stmt, r_associate_construct, &
          r_select_type_construct, r_select_rank_construct)
      hidden_count = before
    end select
  end subroutine collect_names

  !> affinity (iterator (i = 1: n): a(i)), t: token of the clause. Its names are only read as tokens
  subroutine collect_list(t)
    integer, intent(in) :: t
    integer :: k, last, first, i
    logical :: is_index
    if (.not. is_symbol(t + 1, '(', ' ')) return
    last = closing_of(t + 1)
    first = t + 2
    k = first
    do while (k < last)
      if (is_symbol(k, ':', ' ')) first = k + 1
      if (is_symbol(k, '(', ' ')) then
        k = closing_of(k)
      else
        k = k + 1
      end if
    end do
    do k = first, last - 1
      if (token(k)%kind /= k_name .or. is_symbol(k - 1, '%', ' ')) cycle
      is_index = .false.
      do i = t + 2, first - 2
        if (token(i)%value == token(k)%value .and. is_symbol(i + 1, '=', ' ')) is_index = token(i)%kind == k_name
      end do
      if (.not. is_index) call note_name(k, .false.)
    end do
  end subroutine collect_list

  subroutine hide_own(n)                             ! the variables that belong to the inner construct n
    integer, intent(in) :: n
    integer :: c, item, name, i, count, loop
    c = node(n)%child
    do while (c > 0)
      if (node(c)%kind == r_directive_clause) then
        if (node(c)%type == k_reduction .or. node(c)%type == k_lastprivate .or. node(c)%type == k_linear .or. &
            node(c)%type == k_private) then
          item = node(c)%child
          do while (item > 0)
            if (node(item)%kind == e_name) call hide_name(token(node(item)%token)%value)
            if (node(item)%kind == 0 .and. node(c)%type == k_private) call exclude_block(token(node(item)%token)%value)
            item = node(item)%next
          end do
        end if
      end if
      c = node(c)%next
    end do
    if (node(n)%type /= d_do .and. node(n)%type /= d_taskloop .and. node(n)%type /= d_distribute .and. &
        node(n)%type /= d_loop .and. node(n)%type /= d_simd) return
    if (clause_of(n, k_collapse) > 0) call find_values(clause_of(n, k_collapse))
    if (clause_of(n, k_ordered) > 0) call find_values(clause_of(n, k_ordered))
    count = loops_of(n)
    loop = child_of_kind(n, r_block)
    if (loop > 0) loop = node(loop)%child
    do i = 1, count
      call find_inner_loop(loop)
      if (loop == 0) exit
      name = variable_of_loop(loop)
      if (name > 0 .and. node(n)%type == d_simd) then
        call note_name(node(name)%token, .false.)    ! it gets the last value
        call note_simd(node(name)%token)
      end if
      if (name > 0) call hide_name(token(node(name)%token)%value)
      loop = node(node(loop)%child)%next
    end do
  end subroutine hide_own

  subroutine exclude_block(name)                     ! private (/name/) in an inner construct
    integer, intent(in) :: name
    integer :: s
    do s = 1, symbols_used
      if (symbol(s)%common == name .and. symbol(s)%token > 0) then
        if (find_outward(current_scope, symbol(s)%name) == s) call hide_name((symbol(s)%name))
      end if
    end do
  end subroutine exclude_block

  subroutine note_inner(t)
    integer, intent(in) :: t
    integer :: i
    call note_name(t, .false.)
    do i = 1, seen_count
      if (token(seen_token(i))%value == token(t)%value) seen_inner(i) = .true.
    end do
  end subroutine note_inner

  subroutine hide_name(name)
    integer, intent(in) :: name
    if (hidden_count == seen_limit) return
    hidden_count = hidden_count + 1
    hidden(hidden_count) = name
  end subroutine hide_name

  subroutine note_simd(t)
    integer, intent(in) :: t
    integer :: i
    do i = 1, seen_count
      if (token(seen_token(i))%value == token(t)%value) seen_simd(i) = .true.
    end do
  end subroutine note_simd

  subroutine note_name(t, is_loop)
    integer, intent(in) :: t
    logical, intent(in) :: is_loop
    integer :: i
    logical :: is_hidden
    is_hidden = .false.
    do i = 1, hidden_count
      if (hidden(i) == token(t)%value) is_hidden = .true.
    end do
    do i = 1, seen_count
      if (token(seen_token(i))%value == token(t)%value) then
        if (is_hidden) then
          seen_excluded(i) = .true.
        else
          if (.not. seen_used(i)) seen_token(i) = t
          seen_used(i) = .true.
          if (is_loop) seen_loop(i) = .true.
        end if
        return
      end if
    end do
    if (seen_count == seen_limit) return
    seen_count = seen_count + 1
    seen_token(seen_count) = t
    seen_used(seen_count) = .not. is_hidden
    seen_excluded(seen_count) = is_hidden
    seen_loop(seen_count) = is_loop .and. .not. is_hidden
    seen_inner(seen_count) = .false.
    seen_simd(seen_count) = .false.
  end subroutine note_name

  ! ------ Declarations

  subroutine find_directive_declaration(n)           ! threadprivate and declare reduction. The others change nothing here
    integer, intent(in) :: n
    integer :: t, w_threadprivate, w_declare, w_reduction, w_allocate, item, list, s, last
    call read_texts()
    call enter_text(spelling, 'threadprivate', w_threadprivate)
    call enter_text(spelling, 'declare', w_declare)
    call enter_text(spelling, 'reduction', w_reduction)
    call enter_text(spelling, 'allocate', w_allocate)
    call check_declared(n, .false.)
    if (is_word(node(n)%token + 1, 'groupprivate')) call check_groupprivate(n, node(n)%token + 2)
    if (is_word(node(n)%token, 'acc$declaration')) return
    t = node(n)%token + 1
    if (is_word(t, 'assumes')) then
      s = t + 1
      do while (token(s)%kind /= k_end)
        if (is_word(s, 'holds') .and. is_symbol(s + 1, '(', ' ')) call check_holds(s)
        s = s + 1
        if (is_symbol(s, '(', ' ')) s = closing_of(s) + 1
      end do
      return
    end if
    if (token(t)%value == w_declare .and. token(t + 1)%value == w_reduction .and. token(t)%kind == k_name) then
      call declare_reduction(t + 2)
      return
    end if
    if (token(t)%value == w_allocate .and. token(t)%kind == k_name) call check_allocate(t)
    if (token(t)%value /= w_threadprivate .or. token(t)%kind /= k_name) return
    if (.not. is_symbol(t + 1, '(', ' ')) call reject(t + 1, 'needs (')
    last = closing_of(t + 1)
    call new_node(0, t, list)
    call read_items(list, t + 2, last)
    item = node(list)%child
    do while (item > 0)
      if (node(item)%kind == 0) then
        call set_common(item)
      else
        if (node(item)%kind /= e_name) call reject(node(item)%token, 'needs a variable')
        s = find(token(node(item)%token)%value)
        if (s > 0 .and. is_extended) then            ! external :: p has no copy for each thread
          if (is_procedure_kind(s) .or. symbol(s)%is_external) then
            item = node(item)%next
            cycle
          end if
        end if
        call find_variable(item)
        s = node(item)%symbol
        if (symbol(s)%kind /= s_variable) call reject(node(item)%token, 'needs a variable')
        if (symbol(s)%argument > 0) call reject(node(item)%token, 'a dummy argument')
        if (local_way(s) == w_group) call reject(node(item)%token, 'groupprivate already')
        if (symbol(s)%address > 0) call reject(node(item)%token, 'the variable has the address of a pointer')
        if (.not. is_kept(s) .and. .not. scope(symbol(s)%scope)%saves_all .and. .not. is_saved_later(n, symbol(s)%name)) &
          call reject(symbol(s)%token, 'threadprivate needs the attribute save')
        symbol(s)%is_threadprivate = .true.
        symbol(s)%is_saved = .true.
      end if
      item = node(item)%next
    end do
  end subroutine find_directive_declaration

  function is_saved_later(n, name) result(answer)    ! by a statement save or data behind the directive n
    integer, intent(in) :: n, name
    logical :: answer
    integer :: m, t
    answer = .false.
    m = node(n)%next
    do while (m > 0)
      if (node(m)%kind == r_save_stmt .or. node(m)%kind == r_data_stmt) then
        if (node(m)%kind == r_save_stmt .and. node(m)%child == 0) answer = .true.
        t = node(m)%token
        do while (token(t)%kind /= k_end)
          if (token(t)%kind == k_name .and. token(t)%value == name) answer = .true.
          t = t + 1
        end do
      end if
      m = node(m)%next
    end do
  end function is_saved_later

  subroutine check_groupprivate(n, open)             ! open: token (
    integer, intent(in) :: n, open
    integer :: t, s
    if (.not. is_symbol(open, '(', ' ')) return
    do t = open + 1, closing_of(open) - 1
      if (token(t)%kind /= k_name .or. is_symbol(t - 1, '/', ' ')) cycle
      s = find_outward(current_scope, token(t)%value)
      if (s == 0) cycle
      if (symbol(s)%kind /= s_variable .or. symbol(s)%type == 0) cycle
      if (symbol(s)%is_threadprivate) call complain(t, 'threadprivate already')
      if (symbol(s)%start > 0) call complain((symbol(s)%token), 'groupprivate needs a variable without a first value')
      if (.not. is_kept(s) .and. .not. scope(symbol(s)%scope)%saves_all .and. .not. is_saved_later(n, symbol(s)%name)) &
        call complain((symbol(s)%token), 'groupprivate needs the attribute save')
    end do
  end subroutine check_groupprivate

  !> allocate (a, b) allocator (...) align (...): the place in memory changes no result, so only the rules are checked
  subroutine check_allocate(t)
    integer, intent(in) :: t
    integer :: list, last, item, s, i, w_allocator, w_align, allocator, alignment
    integer(int64) :: value
    logical :: is_known
    call enter_text(spelling, 'allocator', w_allocator)
    call enter_text(spelling, 'align', w_align)
    if (.not. is_symbol(t + 1, '(', ' ')) call reject(t + 1, 'needs (')
    last = closing_of(t + 1)
    call new_node(0, t, list)
    call read_items(list, t + 2, last)
    allocator = 0
    alignment = 0
    i = last + 1
    do while (token(i)%kind /= k_end)
      if (is_symbol(i, ',', ' ')) i = i + 1
      if (token(i)%value == w_allocator .and. is_symbol(i + 1, '(', ' ')) then
        allocator = i + 2
      else if (token(i)%value == w_align .and. is_symbol(i + 1, '(', ' ')) then
        alignment = i + 2
      else
        call reject(i, 'unknown clause')
      end if
      i = closing_of(i + 1) + 1
    end do
    item = node(list)%child
    do while (item > 0)
      s = 0
      if (node(item)%kind == e_name) then
        call find_variable(item)
        s = node(item)%symbol
        if (symbol(s)%kind /= s_variable) call reject(node(item)%token, 'needs a variable')
        if (symbol(s)%scope /= current_scope) call reject(node(item)%token, 'declared elsewhere')
        if (symbol(s)%argument > 0) call reject(node(item)%token, 'a dummy argument')
        if (symbol(s)%common /= 0) call reject(node(item)%token, 'stands in a common block, which has to be named')
        if (symbol(s)%is_allocatable .or. symbol(s)%is_pointer) call reject(node(item)%token, 'has memory of its own')
        do i = 1, placed
          if (placed_symbol(i) == s) call reject(node(item)%token, 'named twice')
        end do
        if (placed < placed_limit) then
          placed = placed + 1
          placed_symbol(placed) = s
        end if
        if (alignment > 0) then
          call check_alignment(alignment)
          call read_node(alignment, i, last)
          call find_types(i)
          symbol(s)%alignment = i
        end if
        if (allocator > 0 .and. .not. is_kept(s)) then
          call read_node(allocator, i, last)
          call find_types(i)
          symbol(s)%allocator = i
        end if
        if (is_kept(s)) then
          if (allocator == 0) call reject(node(item)%token, 'needs an allocator, as the variable is saved')
          call read_constant(allocator, value, is_known)
          if (.not. is_known .or. value < 1 .or. value > 8 .and. value /= 200 .and. value /= 201) &
            call reject(allocator, 'needs one of the allocators of OpenMP, as the variable is saved')
          call check_shared_place(value, allocator)
        end if
        if (allocator == 0 .and. has_any_region('target ') .and. .not. has_word(t, 'dynamic_allocators')) &
          call reject(symbol(s)%token, 'needs an allocator within target')
      else if (allocator > 0) then
        call read_constant(allocator, value, is_known)
        if (is_known) call check_shared_place(value, allocator)
      end if
      item = node(item)%next
    end do
  end subroutine check_allocate

  subroutine check_shared_place(allocator, t)        ! omp_cgroup_mem_alloc and those of smaller groups lose it with their group
    integer(int64), intent(in) :: allocator
    integer, intent(in) :: t
    if (allocator >= 6 .and. allocator <= 8) call reject(t, 'a saved variable cannot stand in the memory of a group of threads')
  end subroutine check_shared_place

  function has_word(last, word) result(answer)       ! in front of a token, for a clause of the directive requires
    integer, intent(in) :: last
    character(len=*), intent(in) :: word
    logical :: answer
    integer :: t
    answer = .false.
    do t = 1, last
      if (is_word(t, word)) answer = .true.
    end do
  end function has_word

  function is_kept(s) result(answer)
    integer, intent(in) :: s
    logical :: answer
    integer :: owner
    answer = symbol(s)%is_saved .or. symbol(s)%start > 0
    owner = scope(current_scope)%owner
    if (owner > 0 .and. .not. answer) answer = symbol(owner)%kind == s_module .or. symbol(owner)%kind == s_program
  end function is_kept

  subroutine check_alignment(first)
    integer, intent(in) :: first
    integer(int64) :: value
    logical :: is_known
    call read_constant(first, value, is_known)
    if (is_known) is_known = value > 0 .and. iand(value, value - 1) == 0
    if (.not. is_known) call reject(first, 'needs a power of two')
  end subroutine check_alignment

  subroutine read_constant(first, value, is_known)   ! an integer in ( ) that begins with this token
    integer, intent(in) :: first
    integer(int64), intent(out) :: value
    logical, intent(out) :: is_known
    integer :: n, behind
    value = 0
    is_known = .false.
    call read_node(first, n, behind)
    call find_types(n)
    if (node(n)%rank /= 0 .or. base_of((node(n)%type)) /= b_integer) return
    call find_value(n, value, is_known)
  end subroutine read_constant

  function closing_of(t) result(r)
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
  end function closing_of

  subroutine set_common(item)
    integer, intent(in) :: item
    integer :: s, name
    logical :: is_found
    name = token(node(item)%token)%value
    is_found = .false.
    do s = 1, symbols_used
      if (symbol(s)%common == name .and. symbol(s)%scope == current_scope) then
        symbol(s)%is_threadprivate = .true.
        is_found = .true.
      end if
    end do
    if (.not. is_found) call reject(node(item)%token, 'no common block')
  end subroutine set_common

  subroutine declare_reduction(open)                 ! open: token (
    integer, intent(in) :: open
    integer :: last, colon, second, t, name, first, i, start, start_end, w_initializer, type, combiner, combiner_end
    integer :: list(20), count, operator_value
    if (.not. is_symbol(open, '(', ' ')) call reject(open, 'needs (')
    last = closing_of(open)
    name = open + 1
    if (token(name)%kind == k_end) call reject(name, 'needs a name')
    colon = name + 1
    if (.not. is_symbol(colon, ':', ' ')) call reject(colon, 'needs :')
    operator_value = token(name)%value
    if (token(name)%kind == k_dotted) call operator_name(name, operator_value)
    second = colon + 1
    i = 0
    do while (second < last)
      if (is_symbol(second, '(', ' ')) i = i + 1
      if (is_symbol(second, ')', ' ')) i = i - 1
      if (i == 0 .and. is_symbol(second, ':', ' ')) exit
      second = second + 1
    end do
    if (second >= last) call reject(last, 'needs :')
    count = 0
    first = colon + 1
    do t = colon + 1, second                         ! the types
      if (is_symbol(t, '(', ' ')) i = i + 1
      if (is_symbol(t, ')', ' ')) i = i - 1
      if ((i == 0 .and. is_symbol(t, ',', ' ')) .or. t == second) then
        call find_type_at(first, t, type)
        if (count == size(list)) call reject(t, 'too many types')
        count = count + 1
        list(count) = type
        first = t + 1
      end if
    end do
    call copy_statement(second + 1, last - 1, .true., combiner, combiner_end)
    call enter_text(spelling, 'initializer', w_initializer)
    if (types(list(1))%base /= b_character) call mark_procedures(combiner, combiner_end)
    start = 0
    start_end = 0
    if (token(last + 1)%kind == k_name .and. token(last + 1)%value == w_initializer) then
      t = closing_of(last + 2)
      call copy_statement(last + 3, t - 1, .true., start, start_end)
      if (types(list(1))%base /= b_character) call mark_procedures(start, start_end)
    end if
    call check_combiner(second + 1, last)
    do i = 1, count
      if (start == 0 .and. types(list(i))%base == b_derived) then
        if (.not. has_first_value(list(i), 0)) call complain(name, 'needs initializer, as the type has no first value')
      end if
      if (is_known_reduction(name, list(i))) call complain(name, 'the language already has this reduction')
      do t = 1, reductions
        if (reduction(t)%name == operator_value .and. reduction(t)%type == list(i) .and. reduction(t)%scope == current_scope) &
          call reject(name, 'declared twice')
      end do
      if (reductions == reduction_limit) call reject(name, 'too many reductions')
      reductions = reductions + 1
      reduction(reductions)%name = operator_value
      reduction(reductions)%type = list(i)
      reduction(reductions)%scope = current_scope
      reduction(reductions)%combiner = combiner
      reduction(reductions)%combiner_end = combiner_end
      reduction(reductions)%start = start
      reduction(reductions)%start_end = start_end
    end do
  end subroutine declare_reduction

  subroutine check_combiner(first, last)             ! omp_out (omp_in) calls no procedure
    integer, intent(in) :: first, last
    integer :: t
    if (token(first)%value == w_out .and. is_symbol(first + 1, '(', ' ')) then
      if (closing_of(first + 1) + 1 == last) call complain(first, 'needs an assignment or a call')
    end if
    t = last + 3
    if (token(last + 1)%kind /= k_name .or. token(t)%kind /= k_name) return
    if (token(t)%value == w_priv .and. is_symbol(t + 1, '(', ' ')) then
      if (is_symbol(closing_of(t + 1) + 1, ')', ' ')) call complain(t, 'needs an assignment or a call')
    end if
  end subroutine check_combiner

  recursive function has_first_value(type, depth) result(answer)  ! a component of a derived type
    integer, intent(in) :: type, depth
    logical :: answer
    integer :: e, c
    answer = depth > 10
    if (answer .or. type <= 0) return
    if (types(type)%base /= b_derived) return
    c = types(type)%symbol
    if (symbol(c)%inner == 0) return
    e = scope(symbol(c)%inner)%first
    do while (e > 0 .and. .not. answer)
      c = entry(e)%symbol
      if (symbol(c)%kind == s_component .and. symbol(c)%start > 0) answer = .true.
      if (symbol(c)%kind == s_component .and. .not. symbol(c)%is_pointer .and. .not. symbol(c)%is_allocatable) then
        if (.not. answer) answer = has_first_value((symbol(c)%type), depth + 1)
      end if
      e = entry(e)%next
    end do
  end function has_first_value

  function is_known_reduction(name, type) result(answer)          ! + for integer
    integer, intent(in) :: name, type
    logical :: answer
    integer :: base, i
    base = types(type)%base
    answer = .false.
    if (token(name)%kind == k_symbol) then
      if (is_symbol(name, '+', ' ') .or. is_symbol(name, '-', ' ') .or. is_symbol(name, '*', ' ')) &
        answer = base == b_integer .or. base == b_real .or. base == b_complex
    else
      do i = 1, 9
        if (token(name)%value /= w_operator(i)) cycle
        if ((token(name)%kind == k_dotted) .neqv. i <= 4) cycle
        if (i <= 4) answer = base == b_logical
        if (i >= 5) answer = base == b_integer .or. i >= 8 .and. base == b_real
      end do
    end if
  end function is_known_reduction

  subroutine mark_procedures(first, last)            ! omp_out(...) is a call, since a variable that is no text has no parts
    integer, intent(in) :: first, last
    integer :: t, i
    do t = first, last - 1
      if (token(t)%kind /= k_name .or. .not. is_symbol(t + 1, '(', ' ')) cycle
      do i = 1, 4
        if (token(t)%value == variable_of(i)) token(t)%value = w_procedure(i)
      end do
    end do
  end subroutine mark_procedures

  subroutine find_type_at(first, behind, type)
    integer, intent(in) :: first, behind
    integer, intent(out) :: type
    integer :: n, next, copy, copy_end, s
    if (behind == first + 1 .and. token(first)%kind == k_name) then
      s = find_outward(current_scope, token(first)%value)
      if (s > 0) then
        if (symbol(s)%kind == s_generic) s = symbol(s)%result
      end if
      if (s > 0) then
        if (symbol(s)%kind == s_type) then
          type = symbol(s)%type
          return
        end if
      end if
    end if
    call copy_statement(first, behind - 1, .false., copy, copy_end)
    call new_node(0, first, n)
    call read_rule(r_declaration_type_spec, copy, next)
    if (next /= copy_end) call reject(first, 'needs a type')
    call find_type(n + 1, type)
  end subroutine find_type_at

  ! The tokens as a statement of their own. A procedure gets the word call
  subroutine copy_statement(first, last, is_statement, start, start_end)
    integer, intent(in) :: first, last
    logical, intent(in) :: is_statement
    integer, intent(out) :: start, start_end
    integer :: t, depth
    logical :: is_assignment
    is_assignment = .not. is_statement
    depth = 0
    do t = first, last
      if (is_symbol(t, '(', ' ')) depth = depth + 1
      if (is_symbol(t, ')', ' ')) depth = depth - 1
      if (depth == 0 .and. is_symbol(t, '=', ' ')) is_assignment = .true.
    end do
    start = tokens + 1
    if (.not. is_assignment .and. token(first)%kind == k_name) then
      call copy_token(first)
      token(tokens)%value = w_call
    end if
    do t = first, last
      call copy_token(t)
    end do
    call copy_token(last)
    token(tokens)%kind = k_end
    start_end = tokens
  end subroutine copy_statement

  subroutine find_declared(t, own, i)       ! the declaration of a reduction for the type of a variable, 0: none
    integer, intent(in) :: t, own
    integer, intent(out) :: i
    integer :: place, k, type, name, s
    i = 0
    if (reductions == 0) return
    name = token(t)%value
    if (token(t)%kind == k_dotted) then              ! the operator can have another name here
      call operator_name(t, name)
      s = find_outward(current_scope, name)
      if (s > 0) name = symbol(s)%name
    end if
    type = symbol(own)%type
    place = current_scope
    do while (place > 0)
      do k = 1, reductions
        if (reduction(k)%name == name .and. reduction(k)%scope == place .and. fits(reduction(k)%type, type)) then
          i = k
          return
        end if
      end do
      place = scope(place)%outer
    end do
    do k = 1, reductions                             ! of a module that is used
      if (reduction(k)%name == name .and. fits(reduction(k)%type, type)) i = k
    end do
  end subroutine find_declared

  function fits(declared, type) result(answer)
    integer, intent(in) :: declared, type
    logical :: answer
    answer = types(declared)%base == types(type)%base .and. types(declared)%kind == types(type)%kind .and. &
             types(declared)%symbol == types(type)%symbol
    if (types(declared)%length >= 0 .and. types(type)%length >= 0 .and. types(declared)%base == b_character) &
      answer = answer .and. types(declared)%length == types(type)%length
  end function fits

end module directive_meaning
