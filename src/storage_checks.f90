! What allocate and equivalence forbid, although each object is right for itself
module storage_checks
  use fortran_tokens, only: source_text, token, spelling, symbol_code, k_symbol, k_name
  use names, only: enter_text
  use messages, only: reject
  use tree, only: node, e_name, e_images, e_arguments
  use rule_numbers, only: r_allocation, r_alloc_opt, r_dealloc_opt, r_allocate_object
  use symbols, only: symbol, types, entry, scope, current_scope, find_in, tell_types, b_derived, b_any, b_character, b_integer, &
                     b_unknown, s_component
  use references, only: types_fit, is_unknown, is_in_pure
  use constraints, only: has_first_value
  implicit none
  private
  public :: open_storage_checks, check_allocate, check_equivalence

  integer :: w_source, w_mold, w_stat

contains

  subroutine open_storage_checks()                   ! before the tokens are read
    call enter_text(spelling, 'source', w_source)
    call enter_text(spelling, 'mold', w_mold)
    call enter_text(spelling, 'stat', w_stat)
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
            if (is_part_of(other, child, is_new)) call reject(node(other)%token, 'the statement has this object already')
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
    if (word_at(option) /= w_stat) return
    value = node(option)%child
    if (is_unknown(value)) return
    if (types(node(value)%type)%base /= b_integer .or. node(value)%rank /= 0) &
      call reject(node(value)%token, 'needs one integer variable')
    other = node(n)%child
    do while (other > 0)
      if (node(other)%kind == r_allocation .or. node(other)%kind == r_allocate_object) then
        if (is_part_of(value, other, .true.)) call reject(node(value)%token, 'a part of an object of this statement')
      end if
      other = node(other)%next
    end do
  end subroutine check_option

  ! The tokens of the object a and then the end, or with takes_parts a component or an index
  function is_part_of(part, a, takes_parts) result(answer)
    integer, intent(in) :: part, a
    logical, intent(in) :: takes_parts
    logical :: answer
    integer :: object, length, i, t
    answer = .false.
    object = node(a)%child
    if (node(object)%kind == e_images) object = node(object)%child
    if (node(object)%kind == e_arguments .and. node(a)%kind == r_allocation) object = node(object)%child
    length = node(object)%behind - node(a)%token
    if (node(part)%behind - node(part)%token < length) return
    do i = 0, length - 1
      if (.not. is_same_token(node(a)%token + i, node(part)%token + i)) return
    end do
    t = node(part)%token + length
    answer = t >= node(part)%behind
    if (answer .or. .not. takes_parts) return
    answer = token(t)%kind == k_symbol .and. (token(t)%value == symbol_code('(', ' ') .or. token(t)%value == symbol_code('%', ' '))
  end function is_part_of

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

  subroutine check_object(n, type, given)            ! given: source= or mold=, 0: none
    integer, intent(in) :: n, type, given
    integer :: object, own, value
    logical :: has_size
    object = n
    has_size = .false.
    if (node(object)%kind == e_images) object = node(object)%child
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
    integer :: child, s, common, first_values
    common = 0
    first_values = 0
    child = node(set)%child
    do while (child > 0)
      s = variable_in(child)
      if (s > 0) then
        call check_shared(s, (node(child)%token))
        if (symbol(s)%common /= 0) common = child
        if (symbol(s)%type > 0) then
          if (types(symbol(s)%type)%base == b_derived) then
            if (has_first_value(types(symbol(s)%type)%symbol)) first_values = child
          end if
        end if
      end if
      child = node(child)%next
    end do
    if (common > 0 .and. first_values > 0) call reject(node(first_values)%token, &
      'a type with first values cannot share the memory of a common block')
  end subroutine check_equivalence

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
    e = find_in(current_scope, symbol(s)%name)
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
