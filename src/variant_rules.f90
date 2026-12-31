! The directives of OpenMP that describe procedures: declare variant, declare simd and declare target
module variant_rules
  use fortran_tokens, only: tokens
  use symbols, only: is_block_data, sees_unknown
  use fortran_tokens, only: token, k_name, k_integer, k_symbol, k_end, k_text, source_text, spelling
  use names, only: enter_text
  use messages, only: complain
  use symbols, only: symbol, types, scope, current_scope, find_outward, entry, is_procedure_kind, s_variable, &
                     s_generic, s_unknown, s_subroutine, s_function, s_program, s_module, b_derived, b_unknown
  use clause_rules, only: is_word, is_mark, is_one_of, find_clause_from, behind_brackets, colon_before
  use references, only: compare_interfaces
  use requires_rules, only: check_requires, note_device, forget_requires
  implicit none
  private
  public :: compare_variants, check_procedure_directive, forget_variants, local_way, w_group

  integer, parameter :: variant_limit = 2000
  integer :: used_variant(variant_limit), used_first(variant_limit), used_last(variant_limit), used_at(variant_limit), variants = 0
  integer, parameter :: listed_limit = 2000
  integer :: listed(listed_limit), listed_scope(listed_limit), lists = 0
  integer, parameter :: pair_limit = 1000
  integer :: pair_base(pair_limit), pair_token(pair_limit), pair_scope(pair_limit), pairs = 0      ! pair_token: the variant
  integer :: pair_more(pair_limit)                   ! arguments of append_args, -1: other clauses change the arguments
  integer, parameter :: w_enter = 1, w_link = 2, w_local = 3, w_group = 4
  integer :: listed_way(listed_limit), listed_device(listed_limit)
  integer, parameter :: set_limit = 100
  integer :: seen_at(set_limit)                      ! the first tokens of what has to be there once

contains

  subroutine forget_variants()                       ! another file begins
    variants = 0
    pairs = 0
    lists = 0
    call forget_requires()
  end subroutine forget_variants

  !> t: the token behind omp$declaration. place: the scope of the procedure with the directive, owner: its symbol
  subroutine check_procedure_directive(t, place, owner, in_interface)
    integer, intent(in) :: t, place, owner
    logical, intent(in) :: in_interface
    if (is_word(t, 'requires') .and. .not. in_interface) call check_requires(t, place)
    if (is_word(t, 'declare') .and. is_word(t + 1, 'target') .and. .not. in_interface) call note_device(place)
    if (is_word(t + 1, 'target') .or. is_word(t, 'groupprivate')) call check_target(t + 1, place, is_word(t, 'groupprivate'))
    if (is_word(t, 'assumes') .and. .not. in_interface) then
      if (scope(place)%is_block) call complain(t, 'not possible in a block')
      if (owner > 0 .and. .not. scope(place)%is_block) then
        if (symbol(owner)%kind == s_program .and. .not. has_statement(symbol(owner)%token)) &
          call complain(t, 'not possible in a main program')
      end if
    end if
    if (.not. is_word(t, 'declare')) return
    if (is_word(t + 1, 'simd') .and. is_block_data) call complain(t, 'not possible in block data')
    if (is_word(t + 1, 'variant')) call check_variant(t + 1, place, owner)
    if (is_word(t + 1, 'simd')) call check_simd(t + 1, owner)
  end subroutine check_procedure_directive

  ! ------ declare variant (base: variant) match (...) adjust_args (...) append_args (...)

  function has_statement(t) result(answer)           ! program p, t: the name or the word in front of it
    integer, intent(in) :: t
    logical :: answer
    answer = is_word(max(1, t - 1), 'program') .or. is_word(max(1, t), 'program')
  end function has_statement

  function follows(name) result(answer)              ! a procedure of the file that is not declared yet
    integer, intent(in) :: name
    logical :: answer
    integer :: t
    answer = .false.
    do t = 2, tokens
      if (token(t)%kind /= k_name .or. token(t)%value /= token(name)%value) cycle
      if (is_word(t - 1, 'subroutine') .or. is_word(t - 1, 'function')) answer = .true.
    end do
  end function follows

  subroutine check_variant(t, place, owner)
    integer, intent(in) :: t, place, owner
    integer :: last, colon, base, first, c, match, adjusts, variant
    if (.not. is_mark(t + 1, '(')) return
    last = behind_brackets(t + 1) - 1
    colon = colon_before(t + 2, last)
    base = owner
    if (colon > 0) then
      call find_base(t + 2, place, base)
      if (base == 0) return
    else if (owner == 0) then
      return
    else if (symbol(owner)%kind == s_program .or. symbol(owner)%kind == s_module) then
      call complain(t, 'needs the name of the base')
      return
    end if
    variant = last - 1
    if (token(variant)%value == symbol(base)%name) then
      call complain(variant, 'the variant is the base itself')
      return
    end if
    if (token(variant)%kind == k_name .and. .not. sees_unknown()) then
      if (find_outward(place, token(variant)%value) == 0 .and. .not. follows(variant)) &
        call complain(variant, 'the variant is not known')
    end if
    first = last + 1
    match = 0
    adjusts = 0
    c = first
    do while (token(c)%kind /= k_end)
      if (is_mark(c, ',')) c = c + 1
      if (is_word(c, 'match')) then
        if (match > 0) call complain(c, 'the clause stands there twice')
        match = c
      end if
      if (is_word(c, 'adjust_args') .or. is_word(c, 'append_args')) adjusts = c
      c = c + 1
      if (is_mark(c, '(')) c = behind_brackets(c)
    end do
    if (match == 0) then
      call complain(t, 'needs the clause match')
      return
    end if
    if (.not. is_mark(match + 1, '(')) return
    call check_selectors(match + 2, behind_brackets(match + 1) - 1)
    call compare_constructs(variant, match + 2, behind_brackets(match + 1) - 1)
    if (token(variant)%kind == k_name .and. pairs < pair_limit) then
      pairs = pairs + 1
      pair_base(pairs) = base
      pair_token(pairs) = variant
      pair_scope(pairs) = place
      pair_more(pairs) = appended(first)
    end if
    if (adjusts > 0) then
      call check_appended(first)
      if (.not. has_dispatch(match + 2, behind_brackets(match + 1) - 1)) then
        call complain(match, 'needs construct={dispatch}')
        return
      end if
      call check_adjusted(first, base)
    end if
  end subroutine check_variant

  function appended(first) result(count)             ! append_args (interop (target), interop (targetsync)): 2
    integer, intent(in) :: first
    integer :: count, c, t
    count = 0
    c = first
    do while (token(c)%kind /= k_end)
      if (is_mark(c, ',')) c = c + 1
      if (is_word(c, 'append_args') .and. is_mark(c + 1, '(')) then
        t = c + 2
        do while (is_word(t, 'interop'))
          count = count + 1
          t = behind_brackets(t + 1)
          if (is_mark(t, ',')) t = t + 1
        end do
      end if
      c = c + 1
      if (is_mark(c, '(')) c = behind_brackets(c)
    end do
  end function appended

  function has_simd(first) result(answer)
    integer, intent(in) :: first
    logical :: answer
    integer :: t
    answer = .false.
    t = first
    do while (token(t)%kind /= k_end)
      if (is_word(t, 'simd')) answer = .true.
      t = t + 1
    end do
  end function has_simd

  !> At the end of a file, when all procedures are known: a variant has the arguments of its base
  subroutine compare_variants()
    integer :: i, variant, difference, dummy
    do i = 1, pairs
      if (pair_more(i) > 0) cycle
      variant = find_outward(pair_scope(i), token(pair_token(i))%value)
      if (variant == 0) cycle
      if (.not. is_procedure_kind(variant) .or. .not. is_procedure_kind(pair_base(i))) cycle
      if (symbol(variant)%arguments < 0 .or. symbol(pair_base(i))%arguments < 0) cycle
      if (symbol(variant)%inner == 0 .or. symbol(pair_base(i))%inner == 0) cycle
      if (has_simd(pair_token(i))) cycle             ! it takes vectors
      call compare_interfaces(pair_base(i), variant, difference, dummy)
      if (difference > 0) call complain(pair_token(i), 'the variant has other arguments than the base')
    end do
    call compare_dispatches()
  end subroutine compare_variants

  !> dispatch interop (a, b): the variant takes as many further arguments
  subroutine compare_dispatches()
    integer :: t, c, k, i, count, more, call_at
    if (pairs == 0) return
    do t = 2, tokens - 1
      if (.not. is_word(t, 'dispatch') .or. .not. is_word(t - 1, 'omp$directive')) cycle
      if (find_clause_from(t + 1, 'nocontext') > 0 .or. find_clause_from(t + 1, 'novariants') > 0) cycle
      c = find_clause_from(t + 1, 'interop')
      if (c == 0) cycle
      if (.not. is_mark(c + 1, '(')) cycle
      count = 1
      do k = c + 2, behind_brackets(c + 1) - 2
        if (is_mark(k, ',')) count = count + 1
      end do
      k = c
      do while (token(k)%kind /= k_end)
        k = k + 1
      end do
      more = -1
      k = k + 1
      do while (token(k)%kind /= k_end .and. more < 0)
        do i = 1, pairs
          if (token(k)%kind == k_name .and. token(k)%value == symbol(pair_base(i))%name) more = max(more, pair_more(i))
        end do
        call_at = k
        k = k + 1
      end do
      if (more >= 0 .and. count > more) call complain(call_at, 'the variant takes fewer objects by append_args')
    end do
  end subroutine compare_dispatches

  subroutine find_base(t, place, base)               ! 0: with a message
    integer, intent(in) :: t, place
    integer, intent(out) :: base
    base = find_outward(place, token(t)%value)
    if (base > 0) then
      if (symbol(base)%kind == s_unknown) base = 0
      if (base == 0) return
      if (is_procedure_kind(base) .and. symbol(base)%arguments >= 0 .and. .not. symbol(base)%is_pointer) return
    end if
    call complain(t, 'the base needs an explicit interface')
    base = 0
  end subroutine find_base

  function has_dispatch(first, last) result(answer)
    integer, intent(in) :: first, last
    logical :: answer
    integer :: t
    answer = .false.
    do t = first, last
      if (is_word(t, 'dispatch')) answer = .true.
    end do
  end function has_dispatch

  !> The same words with quotes or without them
  function is_same_word(t, u) result(answer)
    integer, intent(in) :: t, u
    logical :: answer
    integer :: a, b, length, other, i
    a = token(t)%place
    b = token(u)%place
    length = token(t)%length
    other = token(u)%length
    if (token(t)%kind == k_text) a = a + 1
    if (token(t)%kind == k_text) length = length - 2
    if (token(u)%kind == k_text) b = b + 1
    if (token(u)%kind == k_text) other = other - 2
    answer = length == other
    if (.not. answer) return
    do i = 0, length - 1
      if (source_text%c(a + i) /= source_text%c(b + i)) answer = .false.
    end do
  end function is_same_word

  subroutine note_once(t, count, reason)             ! t is not among the first count of seen_at. It comes behind them
    integer, intent(in) :: t
    integer, intent(inout) :: count
    character(len=*), intent(in) :: reason
    integer :: i
    do i = 1, count
      if (is_same_word(seen_at(i), t)) then
        call complain(t, reason)
        return
      end if
    end do
    if (count == set_limit) return
    count = count + 1
    seen_at(count) = t
  end subroutine note_once

  !> construct={parallel}, device={kind(host)}: each set once and each trait in it once
  subroutine check_selectors(first, last)
    integer, intent(in) :: first, last
    integer :: t, set, count
    count = 0
    t = first
    do while (t < last)
      if (is_mark(t, ',')) t = t + 1
      if (token(t)%kind /= k_name .or. .not. is_mark(t + 1, '=')) return
      call note_once(t, count, 'this set stands there twice')
      t = behind_set(t + 2)
      if (t == 0) return
    end do
    t = first
    do while (t < last)
      if (is_mark(t, ',')) t = t + 1
      set = t
      t = behind_set(t + 2)
      call check_traits(set, set + 3, t - 1)
    end do
  end subroutine check_selectors

  function opens_set(t) result(answer)
    integer, intent(in) :: t
    logical :: answer
    answer = token(t)%kind == k_symbol .and. source_text%c(token(t)%place) == '{'
  end function opens_set

  function behind_set(t) result(r)                   ! t: {. 0: there is none
    integer, intent(in) :: t
    integer :: r, depth
    r = 0
    if (.not. opens_set(t)) return
    depth = 0
    r = t
    do while (token(r)%kind /= k_end)
      if (opens_set(r)) depth = depth + 1
      if (token(r)%kind == k_symbol .and. source_text%c(token(r)%place) == '}') depth = depth - 1
      r = r + 1
      if (depth == 0) return
    end do
    r = 0
  end function behind_set

  subroutine check_traits(set, first, last)          ! last: }
    integer, intent(in) :: set, first, last
    integer :: t, count, behind, any, others
    count = 0
    any = 0
    others = 0
    t = first
    do while (t < last)
      if (is_mark(t, ',')) t = t + 1
      if (token(t)%kind /= k_name) return
      behind = t + 1
      if (is_mark(behind, '(')) behind = behind_brackets(behind)
      call note_once(t, count, 'this trait stands there twice')
      if (behind > t + 1 .and. (is_word(set, 'device') .or. is_word(set, 'target_device'))) then
        if (is_word(t + 2, 'score')) call complain(t + 2, 'no score for a device')
      end if
      if (is_word(t, 'atomic_default_mem_order') .and. behind > t + 1) then
        if (.not. is_word(t + 2, 'score') .and. .not. is_one_of(t + 2, 'relaxed seq_cst acq_rel acquire release ')) &
          call complain(t + 2, 'no order of memory')
      end if
      if (is_word(t, 'condition') .and. behind == t + 4) then
        if (token(t + 2)%kind == k_integer .or. token(t + 2)%kind == k_text) call complain(t + 2, 'no logical value')
      end if
      if (is_word(t, 'device_num') .and. is_mark(t + 2, '-') .and. behind == t + 5) then
        if (token(t + 3)%value /= 1 .and. token(t + 3)%value /= 4) call complain(t + 2, 'no number of a device')
      end if
      others = others + 1
      if (is_word(t, 'kind') .and. behind > t + 1) call find_any(t + 2, behind - 1, any, others)
      t = behind
    end do
    if (any > 0 .and. others > 1) call complain(any, 'any stands alone')
    t = first
    do while (t < last)
      if (is_mark(t, ',')) t = t + 1
      behind = t + 1
      if (is_mark(behind, '(')) behind = behind_brackets(behind)
      if (behind > t + 1 .and. is_one_of(t, 'kind isa arch vendor extension ')) call check_properties(t + 2, behind - 1)
      t = behind
    end do
  end subroutine check_traits

  subroutine find_any(first, last, any, others)      ! kind (any, gpu)
    integer, intent(in) :: first, last
    integer, intent(inout) :: any, others
    integer :: t
    do t = first, last - 1
      if (is_mark(t, ',')) others = others + 1
      if (is_word(t, 'any')) any = t
      if (token(t)%kind == k_text .and. token(t)%length == 5) then
        if (source_text%c(token(t)%place + 1) == 'a' .and. source_text%c(token(t)%place + 2) == 'n' .and. &
            source_text%c(token(t)%place + 3) == 'y') any = t
      end if
    end do
  end subroutine find_any

  subroutine check_properties(first, last)           ! last: )
    integer, intent(in) :: first, last
    integer :: t, count
    if (is_word(first, 'score')) return
    count = 0
    do t = first, last - 1
      if (token(t)%kind == k_name .or. token(t)%kind == k_text) call note_once(t, count, 'this property stands there twice')
      if (is_mark(t, '(')) return
    end do
  end subroutine check_properties

  !> A variant belongs to one list of constructs, also for another base (OpenMP 5.2, 7.5.4)
  subroutine compare_constructs(variant, first, last)
    integer, intent(in) :: variant, first, last
    integer :: s, a, b, i, k
    logical :: is_same
    s = find_outward(current_scope, token(variant)%value)
    if (s == 0) return
    if (symbol(s)%kind == s_generic .or. symbol(s)%kind == s_unknown) return
    a = 0
    b = 0
    do i = first, last
      if (a == 0 .and. is_word(i, 'construct') .and. is_mark(i + 1, '=')) then
        a = i + 3
        b = behind_set(i + 2) - 1
      end if
    end do
    do i = 1, variants
      if (used_variant(i) == s) then
        is_same = b - a == used_last(i) - used_first(i)
        if (is_same) then
          do k = 0, b - a - 1
            if (.not. is_same_word(a + k, used_first(i) + k)) is_same = .false.
          end do
        end if
        if (.not. is_same) call complain(used_at(i), 'another directive uses the variant in other constructs')
        if (.not. is_same) call complain(variant, 'another directive uses the variant in other constructs')
        return
      end if
    end do
    if (variants == variant_limit) return
    variants = variants + 1
    used_variant(variants) = s
    used_at(variants) = variant
    used_first(variants) = a
    used_last(variants) = b
  end subroutine compare_constructs

  subroutine check_appended(first)                   ! append_args (interop (target, targetsync))
    integer, intent(in) :: first
    integer :: c, t, last, k
    logical :: has_kind
    c = find_clause_from(first, 'append_args')
    if (c == 0) return
    if (.not. is_mark(c + 1, '(')) return
    last = behind_brackets(c + 1) - 1
    t = c + 2
    do while (t < last)
      if (is_mark(t, ',')) t = t + 1
      if (.not. is_word(t, 'interop') .or. .not. is_mark(t + 1, '(')) return
      has_kind = .false.
      do k = t + 2, behind_brackets(t + 1) - 2
        if (is_one_of(k, 'target targetsync ')) has_kind = .true.
      end do
      if (.not. has_kind) call complain(t, 'interop needs target or targetsync')
      t = behind_brackets(t + 1)
    end do
  end subroutine check_appended

  subroutine check_adjusted(first, base)             ! first: token of the first clause
    integer, intent(in) :: first, base
    integer :: c, last, colon, t, count
    count = 0
    c = first
    do while (token(c)%kind /= k_end)
      if (is_mark(c, ',')) c = c + 1
      if (is_word(c, 'adjust_args') .and. is_mark(c + 1, '(')) then
        last = behind_brackets(c + 1) - 1
        if (.not. is_one_of(c + 2, 'nothing need_device_ptr need_device_addr ')) then
          call complain(c + 2, 'needs nothing, need_device_ptr or need_device_addr')
          return
        end if
        colon = colon_before(c + 2, last)
        if (colon /= c + 3 .or. colon == last - 1) then
          call complain(c + 3, 'needs : and arguments')
          return
        end if
        call check_ranges(colon + 1, last)
        do t = colon + 1, last - 1
          if (token(t)%kind == k_name .and. (is_mark(t - 1, ',') .or. is_mark(t - 1, ':')) .and. &
              (is_mark(t + 1, ',') .or. t + 1 == last)) then
            call check_argument(t, c + 2, base)
            call note_once(t, count, 'this argument stands there twice')
          end if
          if (token(t)%kind == k_integer .and. (is_mark(t - 1, ',') .or. is_mark(t - 1, ':') .and. t == colon + 1) .and. &
              (is_mark(t + 1, ',') .or. t + 1 == last)) call note_once(t, count, 'this argument stands there twice')
        end do
      end if
      c = c + 1
      if (is_mark(c, '(')) c = behind_brackets(c)
    end do
  end subroutine check_adjusted

  !> adjust_args (nothing: a, 1, 2: omp_num_args - 1), last: token of the )
  subroutine check_ranges(first, last)
    integer, intent(in) :: first, last
    integer :: t, start, colon
    start = first
    do while (start < last)
      t = start
      colon = 0
      do while (t < last .and. .not. is_mark(t, ','))
        if (is_mark(t, ':')) colon = t
        if (is_mark(t, '(')) then
          t = behind_brackets(t)
        else
          t = t + 1
        end if
      end do
      if (colon == 0) then
        if (t /= start + 1 .or. token(start)%kind /= k_name .and. token(start)%kind /= k_integer) &
          call complain(start, 'needs the name or the number of an argument, or first: last')
      else
        call check_limit(start, colon)
        call check_limit(colon + 1, t)
      end if
      start = t + 1
    end do
  end subroutine check_ranges

  subroutine check_limit(first, last)                ! the tokens from first to that in front of last
    integer, intent(in) :: first, last
    integer :: s
    logical :: is_wrong
    if (first == last) return
    is_wrong = is_mark(first, '-')
    if (last == first + 1 .and. token(first)%kind == k_name .and. .not. is_word(first, 'omp_num_args')) then
      s = find_outward(current_scope, token(first)%value)
      if (s > 0) is_wrong = symbol(s)%kind == s_variable
    end if
    if (is_wrong) call complain(first, 'needs a positive constant')
  end subroutine check_limit

  subroutine check_argument(t, way, base)            ! need_device_ptr: a
    integer, intent(in) :: t, way, base
    integer :: e, s, i, type
    if (is_word(t, 'omp_num_args')) return
    if (symbol(base)%inner == 0) return
    s = 0
    e = scope(symbol(base)%inner)%first
    do i = 1, symbol(base)%arguments
      if (e == 0) exit
      if (entry(e)%name == token(t)%value) s = entry(e)%symbol
      e = entry(e)%next
    end do
    if (s == 0) then
      call complain(t, 'no argument of the base')
      return
    end if
    type = symbol(s)%type
    if (type <= 0) return
    if (is_word(way, 'need_device_ptr') .and. types(type)%base /= b_unknown) then
      if (types(type)%base /= b_derived .or. symbol(s)%rank /= 0) then
        call complain((symbol(s)%token), 'needs type(c_ptr)')
      else if (symbol(types(type)%symbol)%token /= 0) then
        call complain((symbol(s)%token), 'needs type(c_ptr)')
      else if (.not. is_address(types(type)%symbol)) then
        call complain((symbol(s)%token), 'needs type(c_ptr)')
      end if
    end if
    if (is_word(way, 'need_device_addr') .and. symbol(s)%is_value) &
      call complain((symbol(s)%token), 'an argument with value has no address')
  end subroutine check_argument

  function is_address(type) result(answer)           ! c_ptr of the compiler
    integer, intent(in) :: type
    logical :: answer
    integer :: w_c_ptr
    call enter_text(spelling, 'c_ptr', w_c_ptr)
    answer = symbol(type)%token == 0 .and. symbol(type)%name == w_c_ptr
  end function is_address

  ! ------ declare simd (name), declare target

  subroutine check_simd(t, owner)
    integer, intent(in) :: t, owner
    integer :: first, c
    first = t + 1
    if (is_mark(first, '(')) then
      if (owner > 0) then
        if (token(first + 1)%value /= symbol(owner)%name .and. is_procedure_kind(owner)) &
          call complain(first + 1, 'needs the name of the procedure around it')
      end if
      first = first + 3
    end if
    if (find_clause_from(first, 'inbranch') > 0 .and. find_clause_from(first, 'notinbranch') > 0) &
      call complain(first, 'not together with the other clause')
    c = first
    do while (token(c)%kind /= k_end)
      if (is_mark(c, ',')) c = c + 1
      if (is_word(c, 'linear') .and. is_mark(c + 1, '(')) call check_steps(c, first)
      c = c + 1
      if (is_mark(c, '(')) c = behind_brackets(c)
    end do
  end subroutine check_simd

  !> linear (a: val, step (2)) and in the older form linear (val (a): 2). first: token of the first clause
  subroutine check_steps(c, first)
    integer, intent(in) :: c, first
    integer :: last, t, ways, steps
    last = behind_brackets(c + 1) - 1
    t = colon_before(c + 2, last)
    if (t == 0) return
    t = t + 1
    if (is_one_of(c + 2, 'val ref uval ') .and. is_mark(c + 3, '(')) then
      if (is_mark(t + 1, '(')) call complain(c, 'the step has to be constant or a uniform argument')
      if (t + 1 == last) call check_step(t, first)
      return
    end if
    ways = 0
    steps = 0
    do while (t < last)
      if (is_mark(t, ',')) t = t + 1
      if (is_one_of(t, 'val ref uval ')) ways = ways + 1
      if (is_word(t, 'step') .and. is_mark(t + 1, '(')) steps = steps + 1
      if (ways > 1 .or. steps > 1) then
        call complain(t, 'the clause already has such a word')
        return
      end if
      t = t + 1
      if (is_mark(t, '(')) t = behind_brackets(t)
    end do
  end subroutine check_steps

  subroutine check_step(t, first)                    ! a single name
    integer, intent(in) :: t, first
    integer :: s, c, i
    if (token(t)%kind /= k_name) return
    s = find_outward(current_scope, token(t)%value)
    if (s == 0) return
    if (symbol(s)%kind /= s_variable) return
    c = find_clause_from(first, 'uniform')
    if (c > 0) then
      do i = c + 1, behind_brackets(c + 1)
        if (token(i)%value == token(t)%value .and. token(i)%kind == k_name) return
      end do
    end if
    call complain(t, 'the step has to be constant or a uniform argument')
  end subroutine check_step

  !> declare target enter (a) device_type (host) and groupprivate (a) device_type (host). t: token in front of the first clause
  subroutine check_target(t, place, is_group)
    integer, intent(in) :: t, place
    logical, intent(in) :: is_group
    integer :: c, last, k, before, way, device
    before = lists
    device = 0
    c = t
    if (is_mark(c, '(')) c = behind_brackets(c)
    if (.not. is_group) c = c + 1
    c = find_clause_from(c, 'device_type')
    if (c > 0) then
      if (is_mark(c + 1, '(')) device = c + 2
      if (device > 0) then
        if (.not. is_one_of(device, 'host nohost any ')) call complain(device, 'needs host, nohost or any')
        if (is_word(device, 'any')) device = 0
      end if
    end if
    c = t + 1
    if (is_group) c = t
    do while (token(c)%kind /= k_end)
      if (is_mark(c, ',')) c = c + 1
      if (is_word(c, 'indirect') .and. is_mark(c + 1, '(')) call check_indirect(c + 2)
      if ((is_one_of(c, 'to enter link local ') .and. is_mark(c + 1, '(')) .or. is_mark(c, '(')) then
        way = w_enter
        if (is_word(c, 'link')) way = w_link
        if (is_word(c, 'local')) way = w_local
        if (is_group) way = w_group
        if (.not. is_mark(c, '(')) c = c + 1
        last = behind_brackets(c) - 1
        do k = c + 1, last - 1
          if (token(k)%kind == k_name .and. .not. is_mark(k - 1, '/')) call note_target(k, way, device, before, place)
        end do
        c = last + 1
      else
        c = c + 1
        if (is_mark(c, '(')) c = behind_brackets(c)
      end if
    end do
  end subroutine check_target

  subroutine check_indirect(t)
    integer, intent(in) :: t
    integer :: s
    if (token(t)%kind == k_name) then
      s = find_outward(current_scope, token(t)%value)
      if (s > 0) then
        if (symbol(s)%kind == s_variable) call complain(t, 'has to be constant')
      end if
    else if (source_text%c(token(t)%place) >= '0' .and. source_text%c(token(t)%place) <= '9') then
      call complain(t, 'needs a logical value')
    end if
  end subroutine check_indirect

  subroutine note_target(t, way, device, before, place)          ! device: token host or nohost, 0: any
    integer, intent(in) :: t, way, device, before, place
    integer :: i, s
    s = find_outward(place, token(t)%value)
    if (s > 0) then
      if ((way == w_link .or. way == w_local) .and. (symbol(s)%kind == s_subroutine .or. symbol(s)%kind == s_function)) then
        call complain((symbol(s)%token), 'a procedure can only be entered')
        return
      end if
    end if
    if (way == w_link .and. device > 0) then
      if (is_word(device, 'nohost')) call complain(t, 'link needs the variable on the host')
    end if
    do i = 1, lists
      if (listed(i) /= token(t)%value .or. listed_scope(i) /= place) cycle
      if (i > before .or. way == w_group .and. listed_way(i) == w_group) then
        call complain(t, 'the name stands there twice')
      else if (is_shared(listed_way(i)) .neqv. is_shared(way)) then
        call complain(t, 'another directive places it in another way')
      else if (is_shared(way) .and. listed_way(i) /= way) then
        call complain(t, 'another directive places it in another way')
      else if (way >= w_local .and. .not. is_same_device(device, listed_device(i))) then
        call complain(t, 'another directive places it on another device')
      end if
      return
    end do
    if (lists == listed_limit) return
    lists = lists + 1
    listed(lists) = token(t)%value
    listed_scope(lists) = place
    listed_way(lists) = way
    listed_device(lists) = device
  end subroutine note_target

  function is_shared(way) result(answer)             ! one variable for the whole device
    integer, intent(in) :: way
    logical :: answer
    answer = way == w_enter .or. way == w_link
  end function is_shared

  function is_same_device(a, b) result(answer)
    integer, intent(in) :: a, b
    logical :: answer
    answer = a == 0 .and. b == 0
    if (a > 0 .and. b > 0) answer = token(a)%value == token(b)%value
  end function is_same_device

  !> The variable s has one copy for each device or team: 0: no, w_local, w_group
  function local_way(s) result(way)
    integer, intent(in) :: s
    integer :: way, i
    way = 0
    do i = 1, lists
      if (listed(i) /= symbol(s)%name .or. listed_scope(i) /= symbol(s)%scope) cycle
      if (listed_way(i) >= w_local) way = listed_way(i)
      return
    end do
  end function local_way

end module variant_rules
