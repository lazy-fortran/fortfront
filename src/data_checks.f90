! Values from data statements: as many as the variables need, of their types and within their bounds.
module data_checks
  use, intrinsic :: iso_fortran_env, only: int64
  use fortran_tokens, only: token, add_text, k_text, k_hollerith, takes_any_boz, source_text
  use messages, only: object_to, reject, need_standard, need_extension, year_at, accepts_all
  use tree, only: node, child_of_kind, e_literal, e_name, e_unary, e_member, e_element, e_part, e_section, e_substring, &
                  e_implied_do, e_typed, e_empty, e_structure
  use symbols, only: symbol, types, entry, scope, s_constant, s_component, b_character, b_complex, b_derived, b_integer, &
                     b_logical, b_nothing, b_procedure, b_real, b_typeless, b_unknown, is_block_data
  use rule_numbers, only: r_data_stmt_object, r_data_stmt_value
  use constant_values, only: find_character, find_value, find_range, is_constant_expression
  use array_sizes, only: count_elements, find_bounds_of, part
  use references, only: has_attribute, is_target, is_unknown, same_types
  use part_checks, only: check_range
  use constraints, only: has_first_value
  implicit none
  private
  public :: open_data_checks, check_data, check_first_values

  integer, parameter :: long_loop = 100              ! of a longer one only the first and the last round are looked at
  integer, parameter :: seen_limit = 1000
  integer :: value = 0                               ! node of the present value, 0: none is left
  integer(int64) :: times = 0                        ! how often it was used
  integer :: first_value = 0
  integer :: statement_token = 0
  integer :: seen = 0                                ! variables with values: the symbol, the number of its element or -1, the value
  integer :: seen_symbol(seen_limit), seen_value(seen_limit)
  integer(int64) :: seen_element(seen_limit)

contains

  subroutine open_data_checks()                      ! for each unit
    seen = 0
  end subroutine open_data_checks

  subroutine check_data(set, t)                      ! a, b(1:2) / 1, 2*3 /. t: token of the statement
    integer, intent(in) :: set, t
    integer :: n
    logical :: is_open
    statement_token = t
    if (node(node(set)%child)%token == t) statement_token = 0  ! integer a(2) /1, 2/
    value = node(set)%child
    do while (value > 0)
      if (node(value)%kind == r_data_stmt_value) exit
      value = node(value)%next
    end do
    first_value = value
    times = 0
    is_open = .true.                                 ! all numbers are known so far
    n = node(set)%child
    do while (n > 0)
      if (node(n)%kind == r_data_stmt_object .and. is_open) call check_object(node(n)%child, is_open)
      n = node(n)%next
    end do
    if (.not. is_open .or. value == 0) return
    call skip_used()
    if (value > 0) call reject(node(first_value)%token, 'more values than variables')
  end subroutine check_data

  ! ------ The values one after the other

  subroutine read_value(constant, count)             ! 3*2.0
    integer, intent(out) :: constant
    integer(int64), intent(out) :: count
    integer :: first
    logical :: is_known
    first = node(node(value)%child)%child
    constant = first
    count = 1
    if (node(node(value)%child)%next == 0) return
    call find_value(first, count, is_known)
    if (.not. is_known) call reject(node(first)%token, 'has to be constant')
    if (count < 0) call reject(node(first)%token, 'cannot be negative')
    constant = node(node(node(value)%child)%next)%child
  end subroutine read_value

  subroutine skip_used()                             ! to a value that is left
    integer :: constant
    integer(int64) :: count
    do while (value > 0)
      call read_value(constant, count)
      if (times < count) return
      value = node(value)%next
      times = 0
    end do
  end subroutine skip_used

  subroutine take(wanted, constant, count)           ! the same constant for `count` elements, at most those wanted
    integer(int64), intent(in) :: wanted
    integer, intent(out) :: constant
    integer(int64), intent(out) :: count
    call skip_used()
    if (value == 0) call reject(node(first_value)%token, 'more variables than values')
    call read_value(constant, count)
    count = min(count - times, wanted)
    times = times + count
  end subroutine take

  ! ------ The variables

  recursive subroutine check_object(n, is_open)
    integer, intent(in) :: n
    logical, intent(inout) :: is_open
    integer :: constant
    integer(int64) :: count, taken
    if (node(n)%kind == e_typed) return
    if (node(n)%kind == e_implied_do) then
      call check_loop(n, is_open)
      return
    end if
    if (is_unknown(n)) is_open = .false.
    if (.not. is_open) return
    call check_place(n)
    count = 1
    if (node(n)%rank /= 0 .and. .not. has_attribute(n, .true.)) call count_elements(n, count)
    if (count < 0) is_open = .false.
    call note_variable(n)
    do while (count > 0)
      call take(count, constant, taken)
      call check_type(n, constant)
      call note_value(n, constant)
      count = count - taken
    end do
  end subroutine check_object

  recursive subroutine check_loop(n, is_open)        ! (a(i), i = 1, 3)
    integer, intent(in) :: n
    logical, intent(inout) :: is_open
    integer :: control, index, kind, child, constant
    integer(int64) :: first, last, step, i, rounds, taken
    logical :: is_known, is_single
    call find_range(n, control, first, last, step, is_known)
    if (.not. is_known) then
      if (step == 0) call reject(node(control)%token, 'the step cannot be zero')
      call reject(node(control)%token, 'the bounds of this loop have to be constant')
    end if
    index = node(control)%symbol
    if (index == 0) is_open = .false.
    if (.not. is_open) return
    kind = symbol(index)%kind
    symbol(index)%kind = s_constant
    symbol(index)%is_known = .true.
    child = node(n)%child
    is_single = node(child)%next == control .and. node(child)%rank == 0 .and. node(child)%kind /= e_implied_do
    rounds = max((last - first + step)/step, 0_int64)
    i = first
    do while (rounds > 0 .and. is_open)
      symbol(index)%value = i
      child = node(n)%child
      do while (child /= control)
        if (node(child)%kind == e_substring) then
          if (node(node(child)%child)%kind == e_name) &
            call object_to(node(child)%token, 'a loop needs elements of an array')
        end if
        if (node(child)%kind == e_member .and. node(child)%symbol == 0) &
          call object_to(node(child)%token, 'a loop needs elements of an array, but no parts of complex numbers')     ! R841
        call check_object(child, is_open)
        child = node(child)%next
      end do
      rounds = rounds - 1
      taken = 0
      if (is_single .and. rounds > long_loop .and. is_open) then           ! the rounds with the same value again
        call take(rounds - 1, constant, taken)
        rounds = rounds - taken
      end if
      if (rounds > 0) i = i + (taken + 1)*step
    end do
    symbol(index)%kind = kind
    symbol(index)%is_known = .false.
  end subroutine check_loop

  subroutine check_place(n)                          ! a, a(1), a%b(2), t(1:3)
    integer, intent(in) :: n
    integer :: a, s
    a = n
    s = 0
    do while (node(a)%kind /= e_name)
      if (node(a)%kind == e_element .or. node(a)%kind == e_part) call check_indices(a)
      if (node(a)%kind == e_substring) call check_range(a, int(types(node(node(a)%child)%type)%length, int64))
      a = node(a)%child
      if (a == 0) return
    end do
    s = node(a)%symbol
    if (symbol(s)%bounds > 0) then
      if (node(symbol(s)%bounds)%token > statement_token .and. statement_token > 0) &
        call reject(node(a)%token, 'the dimensions of this array have to stand in front of its values')
    end if
    if (symbol(s)%common == 0) then
      if (is_block_data .and. .not. symbol(s)%is_shared) call reject(symbol(s)%token, 'has to be in a common block')
    else if (.not. is_block_data .or. symbol(s)%common < 0) then
      call need_extension(max(node(a)%token, symbol(s)%common_token), &
        'a variable of a common block gets its value in block data')
    end if
    if (types(node(n)%type)%base == b_derived .and. .not. has_attribute(n, .true.)) then
      if (has_first_value(types(node(n)%type)%symbol)) call object_to(node(n)%token, 'the type has first values already')
    end if
  end subroutine check_place

  subroutine check_indices(n)                        ! an extension lets one index leave its dimension, but not the array
    integer, intent(in) :: n
    integer :: i, k, s
    integer(int64) :: index, last, step, lower, extent, distance, stride
    logical :: is_known
    s = node(n)%symbol
    if (s == 0) return
    distance = 0
    stride = 1
    k = 0
    i = node(node(n)%child)%next
    do while (i > 0)
      k = k + 1
      call find_bounds_of(s, k, lower, extent)
      if (extent < 0 .or. node(i)%rank > 0) return
      if (node(i)%kind == e_section) then
        index = lower
        last = lower + extent - 1
        is_known = .true.
        if (node(part(i, 1))%kind /= e_empty) call find_value(part(i, 1), index, is_known)
        if (.not. is_known) return
        if (node(part(i, 2))%kind /= e_empty) call find_value(part(i, 2), last, is_known)
        if (.not. is_known) return
        step = 1
        if (part(i, 3) > 0) call find_value(part(i, 3), step, is_known)
        if (.not. is_known .or. step == 0) return
        if ((step > 0 .and. last < index) .or. (step < 0 .and. last > index)) return
        if (index < lower) call reject(node(i)%token, 'in front of the array')
        index = max(index + (last - index)/step*step, index)
      else
        call find_value(i, index, is_known)
        if (.not. is_known) return
        if (index < lower .or. index >= lower + extent) call need_extension(node(i)%token, 'outside of this dimension')
      end if
      distance = distance + (index - lower)*stride
      stride = stride*extent
      i = node(i)%next
    end do
    if (distance < 0) call reject(node(n)%token, 'in front of the array')
    if (distance >= stride) call reject(node(n)%token, 'behind the array')
  end subroutine check_indices

  ! ------ Types

  subroutine check_type(n, constant)
    integer, intent(in) :: n, constant
    integer :: base, own, t
    base = types(node(n)%type)%base
    own = types(node(constant)%type)%base
    t = node(constant)%token
    if (own == b_unknown .or. base == b_unknown) return
    if (has_attribute(n, .true.)) then
      if (own == b_nothing .or. own == b_procedure .or. base == b_procedure) return
      if (.not. is_target(constant)) call reject(t, 'a pointer needs null() or a target')
      return
    end if
    if (own == b_nothing) call reject(t, 'only for a pointer')
    if (own == b_typeless) then
      if (takes_any_boz .or. base == b_integer) return
      if (base /= b_real) call reject(t, 'a constant without a type is only possible for an integer')
      call need_standard(t, 2023, 'a constant without a type is only possible for an integer')
      return
    end if
    if (.not. is_constant_value(constant)) call reject(t, 'has to be constant')
    if (is_text(constant)) return                    ! as a number: an extension that find_data does not decide about
    if (is_number(base) .and. is_number(own)) return
    if (base == b_derived .and. own == b_derived) then
      if (.not. same_types(node(n)%type, node(constant)%type)) call reject(t, 'the variable has another type')
    else if (base /= own) then
      if (accepts_all .and. (base == b_logical .and. is_number(own) .or. is_number(base) .and. own == b_logical)) return
      if (accepts_all .and. is_number(base) .and. own == b_character) then
        call make_literal(constant)
        return
      end if
      call reject(t, 'the variable has another type')
    end if
  end subroutine check_type

  subroutine make_literal(n)                         ! data x /text(6:9)/: as if the characters stood there
    integer, intent(in) :: n
    character(len=34) :: text
    integer :: i, last, code
    last = 1
    text(1:1) = "'"
    do i = 1, min(16, types(node(n)%type)%length)
      call find_character(n, i, code)
      if (code < 0 .or. code > 255) return
      last = last + 1
      text(last:last) = achar(code)
      if (code /= ichar("'")) cycle
      last = last + 1
      text(last:last) = "'"
    end do
    last = last + 1
    text(last:last) = "'"
    call add_text(text(1:last), node(n)%token)
    node(n)%kind = e_literal
    node(n)%child = 0
  end subroutine make_literal

  function is_number(base) result(answer)
    integer, intent(in) :: base
    logical :: answer
    answer = base == b_integer .or. base == b_real .or. base == b_complex
  end function is_number

  function is_text(n) result(answer)                 ! 'abcd' or 4habcd
    integer, intent(in) :: n
    logical :: answer
    answer = node(n)%kind == e_literal
    if (answer) answer = token(node(n)%token)%kind == k_text .or. token(node(n)%token)%kind == k_hollerith
  end function is_text

  function is_constant_value(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    answer = node(n)%kind == e_literal .or. node(n)%kind == e_structure
    if (.not. answer) answer = is_constant_expression(n)
  end function is_constant_value

  ! ------ Values given twice, and shared by an equivalence

  subroutine note_variable(n)                        ! a or a(3)
    integer, intent(in) :: n
    integer :: s, i
    integer(int64) :: number, lower, extent
    logical :: is_known
    number = -1
    if (node(n)%kind == e_element) then
      if (node(node(n)%child)%kind /= e_name .or. node(node(n)%child)%rank /= 1) return
      s = node(node(n)%child)%symbol
      call find_bounds_of(s, 1, lower, extent)
      call find_value(part(n, 2), number, is_known)
      if (.not. is_known .or. extent < 0) return
      number = number - lower
      if (number < 0) return
    else if (node(n)%kind == e_name) then
      s = node(n)%symbol
    else
      return
    end if
    do i = 1, seen
      if (seen_symbol(i) == s .and. (seen_element(i) == number .or. seen_element(i) < 0 .or. number < 0)) &
        call need_extension(node(n)%token, 'has a value already')
    end do
    if (seen == seen_limit) return
    seen = seen + 1
    seen_symbol(seen) = s
    seen_element(seen) = number
    seen_value(seen) = 0
  end subroutine note_variable

  subroutine note_value(n, constant)                 ! the first one
    integer, intent(in) :: n, constant
    integer :: s
    if (seen == 0) return
    if (node(n)%kind /= e_name .and. node(n)%kind /= e_element) return
    s = node(n)%symbol
    if (seen_symbol(seen) == s .and. seen_value(seen) == 0 .and. seen_element(seen) <= 0) seen_value(seen) = constant
  end subroutine note_value

  !> equivalence (a, b): both can have a value, if it is the same one
  subroutine check_first_values(set)
    integer, intent(in) :: set
    integer :: child, a, number, former
    former = -1
    child = node(set)%child
    do while (child > 0)
      a = node(child)%child
      number = -1
      if (a > 0) then
        if (node(a)%kind == e_name) number = first_byte_of(node(a)%symbol)
        if (node(a)%kind == e_element) then
          if (is_first_element(a)) number = first_byte_of(node(a)%symbol)
        end if
        if (number >= 0 .and. former >= 0 .and. number /= former) call object_to(node(a)%token, &
            'other value than the memory has already')
      end if
      if (number >= 0) former = number
      child = node(child)%next
    end do
  end subroutine check_first_values

  function is_first_element(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    integer(int64) :: index, lower, extent
    integer :: s
    answer = .false.
    s = node(n)%symbol
    if (s == 0 .or. node(node(n)%child)%kind /= e_name) return
    if (symbol(s)%rank /= 1) return
    call find_bounds_of(s, 1, lower, extent)
    call find_value(part(n, 2), index, answer)
    if (answer) answer = index == lower
  end function is_first_element

  recursive function first_byte_of(s) result(byte)   ! -1: not known, or without a value
    integer, intent(in) :: s
    integer :: byte
    integer :: i, constant, e
    byte = -1
    if (s == 0) return
    constant = 0
    if (symbol(s)%rank == 0 .or. symbol(s)%elements > 0) constant = symbol(s)%start
    if (constant > 0) then
      if (node(constant)%rank /= 0) return
    end if
    do i = 1, seen
      if (seen_symbol(i) == s .and. seen_value(i) > 0) constant = seen_value(i)
    end do
    if (constant > 0) byte = first_byte(constant, symbol(s)%type)
    if (constant > 0 .or. symbol(s)%type == 0) return
    if (types(symbol(s)%type)%base /= b_derived) return
    e = scope(symbol(types(symbol(s)%type)%symbol)%inner)%first
    do while (e > 0)                                 ! the first component is the last entry
      if (symbol(entry(e)%symbol)%kind == s_component) i = entry(e)%symbol
      e = entry(e)%next
    end do
    if (i > 0) byte = first_byte_of(i)
  end function first_byte_of

  function first_byte(n, type) result(byte)
    integer, intent(in) :: n, type
    integer :: byte
    integer(int64) :: number
    logical :: is_known
    byte = -1
    if (types(type)%base == b_character .and. node(n)%kind == e_literal) then
      if (token(node(n)%token)%kind == k_text .and. token(node(n)%token)%length > 2) &
        byte = ichar(source_text%c(token(node(n)%token)%place + 1))
    else if (types(type)%base == b_integer .or. types(type)%base == b_logical) then
      call find_value(n, number, is_known)
      if (is_known) byte = int(iand(number, 255_int64))
    end if
  end function first_byte

end module data_checks
