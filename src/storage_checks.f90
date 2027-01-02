! What allocate and equivalence forbid, although each object is right for itself
module storage_checks
  use, intrinsic :: iso_fortran_env, only: int64
  use messages, only: object_to, complain
  use symbols, only: l_deferred
  use fortran_tokens, only: source_text, token, spelling, symbol_code, k_symbol, k_name
  use names, only: enter_text
  use messages, only: reject, need_extension, default_integer, default_real, default_double
  use constant_values, only: find_value
  use tree, only: node, e_name, e_images, e_arguments, e_member, e_element, e_part, e_substring, e_section, e_empty
  use rule_numbers, only: r_allocation, r_alloc_opt, r_dealloc_opt, r_allocate_object
  use symbols, only: symbol, types, entry, scope, current_scope, find_in, tell_types, b_derived, b_any, b_character, b_integer, &
                     b_unknown, s_component, b_real, b_complex, b_logical
  use references, only: types_fit, is_unknown, is_in_pure
  use constraints, only: has_first_value
  implicit none
  private
  public :: open_storage_checks, check_allocate, check_equivalence, is_same_token

  integer :: w_source, w_mold, w_stat, w_errmsg

  integer :: joined = 0, joined_scope = 0            ! variables that share memory with a common block of this scope
  integer :: joined_symbol(200), joined_common(200)

contains

  subroutine open_storage_checks()                   ! before the tokens are read
    call enter_text(spelling, 'source', w_source)
    call enter_text(spelling, 'mold', w_mold)
    call enter_text(spelling, 'stat', w_stat)
    call enter_text(spelling, 'errmsg', w_errmsg)
  end subroutine open_storage_checks

  ! ------ allocate and deallocate, with the types of all parts

  subroutine check_allocate(n, type)                 ! type: the one in front of ::, 0: none
    integer, intent(in) :: n, type
    integer :: child, other, given
    logical :: is_new
    given = 0
    child = node(n)%child
    do while (child > 0)
      if (is_option(child)) then
        call check_option(n, child)
        if (word_at(child) == w_source .or. word_at(child) == w_mold) given = child
      end if
      child = node(child)%next
    end do
    child = node(n)%child
    do while (child > 0)
      is_new = node(child)%kind == r_allocation
      if (is_new .or. node(child)%kind == r_allocate_object) then
        if (is_new) call check_object((node(child)%child), type, given)
        other = node(child)%next
        do while (other > 0)
          if (node(other)%kind == node(child)%kind) then
            if (is_part_of(other, child, is_new)) call object_to(node(other)%token, 'the statement has this object already')
          end if
          other = node(other)%next
        end do
      end if
      child = node(child)%next
    end do
  end subroutine check_allocate

  function is_option(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    answer = node(n)%kind == r_alloc_opt .or. node(n)%kind == r_dealloc_opt
  end function is_option

  function word_at(n) result(word)
    integer, intent(in) :: n
    integer :: word
    word = token(node(n)%token)%value
  end function word_at

  subroutine check_option(n, option)
    integer, intent(in) :: n, option
    integer :: other, value
    other = node(n)%child
    do while (other /= option)
      if (is_option(other)) then
        if (word_at(other) == word_at(option)) call reject(node(option)%token, 'given twice')
        if ((word_at(other) == w_source .or. word_at(other) == w_mold) .and. &
            (word_at(option) == w_source .or. word_at(option) == w_mold)) &
          call reject(node(option)%token, 'source or mold, not both')
      end if
      other = node(other)%next
    end do
    if (word_at(option) /= w_stat .and. word_at(option) /= w_errmsg) return
    value = node(option)%child
    if (is_unknown(value)) return
    if (word_at(option) == w_stat .and. (types(node(value)%type)%base /= b_integer .or. node(value)%rank /= 0)) &
      call reject(node(value)%token, 'needs one integer variable')
    other = node(n)%child
    do while (other > 0)
      if (node(other)%kind == r_allocation .or. node(other)%kind == r_allocate_object) then
        if (is_part_of(value, other, .true.)) call object_to(node(value)%token, 'a part of an object of this statement')
      end if
      other = node(other)%next
    end do
  end subroutine check_option

  ! The tokens of the object a and then the end, or with takes_parts a component or an index
  function is_part_of(part, a, takes_parts) result(answer)
    integer, intent(in) :: part, a
    logical, intent(in) :: takes_parts
    logical :: answer
    integer :: object, length, i, t, first
    answer = .false.
    object = node(a)%child
    if (node(object)%kind == e_images) object = node(object)%child
    if (node(object)%kind == e_arguments .and. node(a)%kind == r_allocation) object = node(object)%child
    length = node(object)%behind - node(a)%token
    first = first_token(part)
    if (node(part)%behind - first < length) return
    do i = 0, length - 1
      if (.not. is_same_token(node(a)%token + i, first + i)) return
    end do
    t = first + length
    answer = t >= node(part)%behind
    if (answer .or. .not. takes_parts) return
    answer = token(t)%kind == k_symbol .and. (token(t)%value == symbol_code('(', ' ') .or. token(t)%value == symbol_code('%', ' '))
  end function is_part_of

  function first_token(n) result(t)                  ! a%b(1): the node has the token of its last part
    integer, intent(in) :: n
    integer :: t, a
    a = n
    do while (node(a)%kind == e_member .or. node(a)%kind == e_element .or. node(a)%kind == e_part .or. &
              node(a)%kind == e_substring .or. node(a)%kind == e_images)
      a = node(a)%child
    end do
    t = node(a)%token
  end function first_token

  function is_same_token(t, u) result(answer)
    integer, intent(in) :: t, u
    logical :: answer
    integer :: i, length
    answer = token(t)%kind == token(u)%kind .and. token(t)%value == token(u)%value
    if (.not. answer .or. token(t)%kind == k_name .or. token(t)%kind == k_symbol) return
    length = token(t)%length
    answer = length == token(u)%length
    if (.not. answer) return
    do i = 0, length - 1
      if (source_text%c(token(t)%place + i) /= source_text%c(token(u)%place + i)) answer = .false.
    end do
  end function is_same_token

  subroutine check_cobounds(object)                  ! allocate (x[2:1, *]), which also for images is no range
    integer, intent(in) :: object
    integer :: range, first, last
    integer(int64) :: low, high
    logical :: is_known, both
    range = node(object)%next
    do while (range > 0)
      if (node(range)%kind == e_section) then
        first = node(range)%child
        last = node(first)%next
        if (node(first)%kind /= e_empty .and. node(last)%kind /= e_empty) then
          call find_value(first, low, is_known)
          call find_value(last, high, both)
          if (is_known .and. both .and. high < low) call reject(node(last)%token, 'smaller than the first bound')
        end if
      end if
      range = node(range)%next
    end do
  end subroutine check_cobounds

  subroutine check_object(n, type, given)            ! given: source= or mold=, 0: none
    integer, intent(in) :: n, type, given
    integer :: object, own, value
    logical :: has_size
    object = n
    has_size = .false.
    if (node(object)%kind == e_images) then
      object = node(object)%child
      call check_cobounds(object)
    end if
    if (node(object)%kind == e_arguments) then
      object = node(object)%child
      has_size = .true.
    end if
    if (is_unknown(object)) return
    own = node(object)%type
    if (own == 0) return
    if (type > 0) then
      if (types(type)%base == b_unknown) return
      if (types(type)%base == b_derived) then
        if (symbol(types(type)%symbol)%is_abstract) call reject(node(object)%token, 'an abstract type has no values')
      end if
      if (.not. types_fit(type, own)) then
        call tell_types(type, ' instead of ', own)
        call reject(node(object)%token, 'allocated with another type')
      end if
    else if (given == 0) then
      if (types(own)%base == b_any) call reject(node(object)%token, 'needs a type')
      if (types(own)%base == b_character .and. types(own)%length == l_deferred) &
        call reject(node(object)%token, 'needs a type with the length, or a source')
      if (types(own)%base == b_derived) then
        if (symbol(types(own)%symbol)%is_abstract) call reject(node(object)%token, 'needs a type that is not abstract')
      end if
    else
      value = node(given)%child
      if (.not. has_size .and. node(object)%rank > 0 .and. node(value)%rank == 0) call reject(node(object)%token, 'needs a size')
    end if
  end subroutine check_object

  ! ------ equivalence (a, b(2))

  subroutine check_equivalence(set)                  ! with the types of its objects
    integer, intent(in) :: set
    integer :: child, s, common, first_values, kind, other
    common = 0
    other = 0
    first_values = 0
    child = node(set)%child
    do while (child > 0)
      s = variable_in(child)
      if (s > 0) then
        call check_shared(s, (node(child)%token))
        if (symbol(s)%type > 0) then
          kind = memory_kind((symbol(s)%type))
          if (other == 0) other = symbol(s)%type
          if (kind /= memory_kind(other) .or. (kind == 0 .and. other /= symbol(s)%type)) &
            call need_extension(node(child)%token, 'these types cannot share their memory')
        end if
        if (symbol(s)%common /= 0) common = child
        if (symbol(s)%type > 0) then
          if (types(symbol(s)%type)%base == b_derived) then
            if (has_first_value(types(symbol(s)%type)%symbol)) first_values = child
          end if
        end if
      end if
      child = node(child)%next
    end do
    call join_commons(set)
    if (common > 0 .and. first_values > 0) call reject(node(first_values)%token, &
      'a type with first values cannot share the memory of a common block')
  end subroutine check_equivalence

  !> equivalence (a, c) and (b, c) join the common blocks of a and b, which is not possible
  subroutine join_commons(set)
    integer, intent(in) :: set
    integer :: child, s, k, name, found, place
    if (joined_scope /= current_scope) joined = 0
    joined_scope = current_scope
    name = 0
    place = 0
    child = node(set)%child
    do while (child > 0)
      s = variable_in(child)
      found = 0
      if (s > 0) found = symbol(s)%common
      do k = 1, joined
        if (s == joined_symbol(k)) found = joined_common(k)
      end do
      place = max(place, node(child)%token)
      if (s > 0) place = max(place, symbol(s)%common_token)
      if (name /= 0 .and. found /= 0 .and. found /= name) call complain(place, 'two common blocks cannot share their memory')
      if (name == 0) name = found
      child = node(child)%next
    end do
    child = node(set)%child
    if (name == 0) return
    do while (child > 0)
      s = variable_in(child)
      if (joined < size(joined_symbol)) then
        joined = joined + 1
        joined_symbol(joined) = s
        joined_common(joined) = name
      end if
      child = node(child)%next
    end do
  end subroutine join_commons

  !> 1: numbers and logical values of the usual kinds or a type made of them, 2: texts, 0: all others, which share their memory only
  !> with the same type (F2023 8.10.1.1)
  recursive function memory_kind(type) result(kind)
    integer, intent(in) :: type
    integer :: kind, e, c, other
    kind = 0
    select case (types(type)%base)
    case (b_character)
      if (types(type)%kind == 1) kind = 2
    case (b_integer, b_logical)
      if (types(type)%kind == default_integer) kind = 1
    case (b_real)
      if (types(type)%kind == default_real .or. types(type)%kind == default_double) kind = 1
    case (b_complex)
      if (types(type)%kind == default_real) kind = 1
    case (b_derived)
      if (symbol(types(type)%symbol)%inner == 0) return
      e = scope(symbol(types(type)%symbol)%inner)%first
      do while (e > 0)
        c = entry(e)%symbol
        if (symbol(c)%kind == s_component) then
          other = 0
          if (symbol(c)%type > 0) other = memory_kind((symbol(c)%type))
          if (kind > 0 .and. other /= kind) other = 0
          kind = other
          if (kind == 0) return
        end if
        e = entry(e)%next
      end do
    end select
  end function memory_kind

  function variable_in(n) result(s)
    integer, intent(in) :: n
    integer :: s, a
    a = n
    do while (a > 0)
      if (node(a)%kind == e_name) exit
      a = node(a)%child
    end do
    s = 0
    if (a > 0) s = node(a)%symbol
  end function variable_in

  subroutine check_shared(s, t)
    integer, intent(in) :: s, t
    integer :: e
    if (symbol(s)%is_target) call reject(t, 'a target cannot share its memory')
    if (symbol(s)%is_pointer) call reject(t, 'a pointer cannot share its memory')
    if (symbol(s)%is_allocatable) call reject(t, 'an allocatable variable cannot share its memory')
    if (symbol(s)%argument > 0) call reject(t, 'an argument cannot share its memory')
    if (symbol(s)%rank /= 0 .and. symbol(s)%elements < 0) call reject(t, 'an array that shares memory has a constant size')
    if (symbol(s)%common /= 0) then
      if (is_in_pure(0)) call reject(t, 'a variable of a common block cannot share its memory in a pure procedure')
    end if
    if (symbol(s)%is_bound) call reject(t, 'a variable with bind(c) cannot share its memory')
    e = find_in(current_scope, token(t)%value)
    if (e > 0) then
      if (entry(e)%is_used) call reject(t, 'comes from a module')
    end if
    if (symbol(s)%type == 0) return
    if (types(symbol(s)%type)%base /= b_derived) return
    if (.not. symbol(types(symbol(s)%type)%symbol)%is_sequence) call reject(t, 'a type that shares memory needs sequence')
    if (has_pointer(types(symbol(s)%type)%symbol)) call reject(t, 'a type with pointers or allocatable parts cannot share memory')
  end subroutine check_shared

  recursive function has_pointer(type) result(answer)
    integer, intent(in) :: type
    logical :: answer
    integer :: e, c
    answer = .false.
    if (symbol(type)%inner == 0) return
    e = scope(symbol(type)%inner)%first
    do while (e > 0 .and. .not. answer)
      c = entry(e)%symbol
      if (symbol(c)%kind == s_component) then
        answer = symbol(c)%is_pointer .or. symbol(c)%is_allocatable
        if (.not. answer .and. symbol(c)%type > 0) then
          if (types(symbol(c)%type)%base == b_derived) answer = has_pointer(types(symbol(c)%type)%symbol)
        end if
      end if
      e = entry(e)%next
    end do
  end function has_pointer

end module storage_checks
