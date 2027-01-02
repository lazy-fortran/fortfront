! How many elements an array has, as far as the program text tells it.
module array_sizes
  use, intrinsic :: iso_fortran_env, only: int64
  use fortran_tokens, only: source_text, token, spelling
  use names, only: enter_text
  use expressions, only: op_add, op_subtract
  use tree, only: node, e_literal, e_call, e_structure, e_name, e_unary, e_binary, e_member, e_section, e_empty, &
      e_constructor, e_typed, e_implied_do, &
                  e_parentheses, e_part, e_intrinsic, e_named, e_substring
  use symbols, only: entry, scope, s_component, s_parameter, b_derived, symbol, types, b_unknown, b_integer, b_real, &
      b_logical, b_complex, b_character, &
                     s_constant, a_explicit, a_implied
  use rule_numbers, only: r_explicit_shape_spec, r_lower_bound
  use intrinsics, only: intrinsic, argument, c_elemental, c_reduction, i_cshift, i_eoshift, i_spread, i_unpack, i_matmul, &
      i_shape, i_lbound, i_ubound, i_reshape, i_transpose, i_pack, i_transfer, &
                        i_maxloc, i_minloc, i_findloc, i_bessel
  use constant_values, only: find_value, find_element, find_range, is_control
  implicit none
  private
  public :: open_array_sizes, argument_of, count_elements, count_dimension, find_bounds_of, part, same_values, find_extent, &
      bytes_of, needs_elements

  integer :: n_dim, n_first, n_last

contains

  subroutine open_array_sizes()                      ! before the tokens are read
    call enter_text(spelling, 'dim', n_dim)
    call enter_text(spelling, 'n1', n_first)
    call enter_text(spelling, 'n2', n_last)
  end subroutine open_array_sizes

  function part(n, number) result(child)             ! 0: none
    integer, intent(in) :: n, number
    integer :: child, i
    child = node(n)%child
    do i = 2, number
      if (child > 0) child = node(child)%next
    end do
  end function part

  function argument_value(n) result(value)           ! without its name
    integer, intent(in) :: n
    integer :: value
    value = n
    if (node(n)%kind == e_named) value = node(n)%child
  end function argument_value

  recursive subroutine count_elements(n, count)      ! -1: not known
    integer, intent(in) :: n
    integer(int64), intent(out) :: count
    integer :: child, rule, dim
    integer(int64) :: more
    count = 1
    if (node(n)%rank == 0 .and. types(node(n)%type)%base /= b_unknown) return
    count = -1
    if (types(node(n)%type)%base == b_unknown) return
    select case (node(n)%kind)
    case (e_parentheses, e_unary, e_substring)
      call count_elements(node(n)%child, count)
    case (e_binary)
      call count_elements(node(n)%child, count)
      if (node(part(n, 2))%rank > 0 .and. (count < 0 .or. node(node(n)%child)%rank == 0)) call count_elements(part(n, 2), count)
    case (e_name)
      count = symbol(node(n)%symbol)%elements
    case (e_member)
      if (node(node(n)%child)%rank > 0) then
        call count_elements(node(n)%child, count)
      else if (node(n)%symbol > 0) then
        count = symbol(node(n)%symbol)%elements
      end if
    case (e_intrinsic)
      child = part(n, 2)
      rule = intrinsic(node(n)%symbol)%rule
      if (rule == node(n)%symbol .and. (rule == i_shape .or. rule == i_lbound .or. rule == i_ubound)) count = node(child)%rank
      if (rule == i_reshape .or. rule == i_transpose .or. (has_dimensions(rule) .and. node(n)%rank > 1)) then
        count = 1
        do dim = 1, node(n)%rank
          call count_dimension(n, dim, more)
          if (more < 0 .or. count < 0) count = -1
          if (count >= 0) count = count*more
        end do
        return
      end if
      if (rule == i_pack) call count_packed(n, count)
      if (rule == i_transfer) call count_transferred(n, count)
      if ((rule == i_maxloc .or. rule == i_minloc .or. rule == i_findloc) .and. argument_of(n, n_dim) == 0) &
        count = node(argument_value(child))%rank
      if (count < 0 .and. node(n)%rank == 1 .and. has_dimensions(rule)) then
        call count_dimension(n, 1, count)
        return
      end if
      if (rule == i_bessel .and. part(n, 4) > 0) then
        call count_orders(n, count)
        return
      end if
      if (intrinsic(node(n)%symbol)%class /= c_elemental .and. rule /= i_bessel) return
      do while (child > 0)
        if (node(argument_value(child))%rank > 0) then
          call count_elements(argument_value(child), count)
          if (count >= 0) return                     ! all of them have the same shape
        end if
        child = node(child)%next
      end do
    case (e_part)
      count = 1
      dim = 0
      child = part(n, 2)
      do while (child > 0)
        dim = dim + 1
        if (node(child)%kind == e_section .or. node(child)%rank > 0) then
          call count_section(n, child, dim, more)
          if (more < 0) then
            count = -1
            return
          end if
          count = count*more
        end if
        child = node(child)%next
      end do
    case (e_constructor)
      count = 0
      child = node(n)%child
      do while (child > 0)
        if (node(child)%kind == e_implied_do) then
          call count_loop(child, more)
        else if (node(child)%kind == e_typed) then
          more = 0
        else
          call count_elements(child, more)
        end if
        if (more < 0) then
          count = -1
          return
        end if
        count = count + more
        child = node(child)%next
      end do
    end select
  end subroutine count_elements

  subroutine count_orders(n, count)                  ! bessel_jn(n1, n2, x)
    integer, intent(in) :: n
    integer(int64), intent(out) :: count
    integer :: child, place, number
    integer(int64) :: value, first, last
    logical :: is_known
    count = -1
    first = 0
    last = -1
    child = part(n, 2)
    do place = 1, 3
      number = place
      if (node(child)%kind == e_named) then
        number = 3
        if (token(node(child)%token)%value == n_first) number = 1
        if (token(node(child)%token)%value == n_last) number = 2
      end if
      if (number < 3) then
        call find_value(argument_value(child), value, is_known)
        if (.not. is_known) return
        if (number == 1) first = value
        if (number == 2) last = value
      end if
      child = node(child)%next
    end do
    count = max(last - first + 1, 0_int64)
  end subroutine count_orders

  function argument_of(n, name) result(a)            ! of an intrinsic function, 0: missing
    integer, intent(in) :: n, name
    integer :: a, row, child, last
    row = intrinsic(node(n)%symbol)%first
    last = row + intrinsic(node(n)%symbol)%count - 1
    child = part(n, 2)
    a = 0
    do while (child > 0 .and. a == 0)
      if (node(child)%kind == e_named) then
        if (token(node(child)%token)%value == name) a = node(child)%child
      else if (row <= last) then
        ! sum(a, mask): the second value is no dimension
        if (argument(row)%name == n_dim .and. types(node(child)%type)%base == b_logical) row = row + 1
        if (argument(row)%name == name) a = child
        row = row + 1
      end if
      child = node(child)%next
    end do
  end function argument_of

  function has_dimensions(rule) result(answer)       ! count_of_intrinsic knows them
    integer, intent(in) :: rule
    logical :: answer
    answer = .false.
    if (rule == 0) return
    answer = rule == i_cshift .or. rule == i_eoshift .or. rule == i_spread .or. rule == i_unpack .or. rule == i_matmul .or. &
             rule == i_maxloc .or. rule == i_minloc .or. rule == i_findloc .or. intrinsic(rule)%class == c_reduction
  end function has_dimensions

  function needs_elements(number) result(answer)     ! and not only properties of the arguments
    integer, intent(in) :: number
    logical :: answer
    integer :: rule
    rule = intrinsic(number)%rule
    answer = intrinsic(number)%class == c_elemental .or. has_dimensions(rule) .or. rule == i_transfer .or. rule == i_pack .or. &
             rule == i_reshape .or. rule == i_transpose .or. rule == i_bessel
  end function needs_elements

  recursive subroutine count_of_intrinsic(n, rule, k, count)     ! dimension k of the result
    integer, intent(in) :: n, rule, k
    integer(int64), intent(out) :: count
    integer :: a, b
    integer(int64) :: dim
    logical :: is_known
    count = -1
    a = argument_value(part(n, 2))
    b = argument_of(n, n_dim)
    select case (rule)
    case (i_cshift, i_eoshift)
      call count_dimension(a, k, count)
    case (i_unpack)
      call count_dimension(argument_value(part(n, 3)), k, count)
    case (i_matmul)
      b = argument_value(part(n, 3))
      if (k == 1 .and. node(a)%rank == 2) call count_dimension(a, 1, count)
      if (k == 2 .or. node(a)%rank == 1) call count_dimension(b, 2, count)
    case (i_spread)
      if (b == 0) return
      call find_value(b, dim, is_known)
      if (.not. is_known) return
      if (k < dim) call count_dimension(a, k, count)
      if (k > dim) call count_dimension(a, k - 1, count)
      if (k == dim) then
        call find_value(argument_value(part(n, 4)), count, is_known)
        count = max(count, 0_int64)
        if (.not. is_known) count = -1
      end if
    case default                                     ! along one dimension
      if (b == 0) then
        if (rule == i_maxloc .or. rule == i_minloc .or. rule == i_findloc) count = node(a)%rank
        return
      end if
      call find_value(b, dim, is_known)
      if (.not. is_known) return
      if (k < dim) call count_dimension(a, k, count)
      if (k >= dim) call count_dimension(a, k + 1, count)
    end select
  end subroutine count_of_intrinsic

  recursive subroutine count_packed(n, count)        ! pack(array, mask [, vector])
    integer, intent(in) :: n
    integer(int64), intent(inout) :: count
    integer :: array, mask, vector, a, number
    integer(int64) :: i, elements, value
    logical :: is_known
    array = 0
    mask = 0
    vector = 0
    number = 0
    a = part(n, 2)
    do while (a > 0)
      number = number + 1
      if (node(a)%kind /= e_named) then
        if (number == 1) array = a
        if (number == 2) mask = a
        if (number == 3) vector = a
      else
        return
      end if
      a = node(a)%next
    end do
    if (vector > 0) then
      call count_elements(vector, count)
      return
    end if
    if (mask == 0) return
    if (node(mask)%rank == 0) then
      call find_value(mask, value, is_known)
      if (.not. is_known) return
      if (value /= 0) call count_elements(array, count)
      if (value == 0) count = 0
      return
    end if
    call count_elements(mask, elements)
    if (elements < 0) return
    i = 0
    a = 0
    do while (i < elements)
      call find_element(mask, i, value, is_known)
      if (.not. is_known) return
      if (value /= 0) a = a + 1
      i = i + 1
    end do
    count = a
  end subroutine count_packed

  recursive subroutine count_section(n, section, dim, count)     ! first:last:step or a vector in dimension dim of the part n
    integer, intent(in) :: n, section, dim
    integer(int64), intent(out) :: count
    integer :: array
    integer(int64) :: first, last, step, extent
    logical :: is_known, both
    count = -1
    if (node(section)%kind /= e_section) then
      call count_elements(section, count)
      return
    end if
    if (node(section)%rank > 0) return
    first = 1
    last = -1
    is_known = .false.
    both = .false.
    array = node(n)%child
    if (node(array)%symbol > 0 .and. (node(array)%kind == e_name .or. node(array)%kind == e_member)) then
      call find_bounds_of(node(array)%symbol, dim, first, extent)
      is_known = extent >= 0
      both = is_known
      last = first + extent - 1
    end if
    if (node(part(section, 1))%kind /= e_empty) call find_value(part(section, 1), first, is_known)
    if (node(part(section, 2))%kind /= e_empty) call find_value(part(section, 2), last, both)
    if (node(part(section, 1))%kind /= e_empty .and. node(part(section, 2))%kind /= e_empty .and. .not. (is_known .and. both)) then
      call find_extent(part(section, 1), part(section, 2), last, is_known)
      first = 1
      both = is_known
    end if
    if (.not. is_known .or. .not. both) return
    step = 1
    if (part(section, 3) > 0) call find_value(part(section, 3), step, is_known)
    if (is_known .and. step /= 0) count = max((last - first + step)/step, 0_int64)
  end subroutine count_section

  recursive function bytes_of(type) result(bytes)    ! -1: not known
    integer, intent(in) :: type
    integer(int64) :: bytes
    bytes = -1
    if (types(type)%base == b_character .and. types(type)%length >= 0) bytes = int(types(type)%kind, int64)*types(type)%length
    if (types(type)%base == b_derived .and. .not. types(type)%is_class) then
      if (is_empty_type(types(type)%symbol)) bytes = 0
    end if
    if (types(type)%base /= b_integer .and. types(type)%base /= b_real .and. types(type)%base /= b_logical .and. &
        types(type)%base /= b_complex) return
    bytes = types(type)%kind
    if (bytes == 0) bytes = -1
    if (bytes == 10) bytes = 16
    if (types(type)%base == b_complex .and. bytes > 0) bytes = 2*bytes
  end function bytes_of

  function is_empty_type(s) result(answer)           ! nothing that needs memory
    integer, intent(in) :: s
    logical :: answer
    integer :: e
    answer = .false.
    if (symbol(s)%inner == 0 .or. symbol(s)%is_incomplete .or. symbol(s)%parent > 0 .or. symbol(s)%token == 0) return
    e = scope(symbol(s)%inner)%first
    do while (e > 0)
      if (symbol(entry(e)%symbol)%kind == s_component .or. symbol(entry(e)%symbol)%kind == s_parameter) return
      e = entry(e)%next
    end do
    answer = .true.
  end function is_empty_type

  recursive subroutine count_transferred(n, count)   ! transfer(source, mold, size) of numbers
    integer, intent(in) :: n
    integer(int64), intent(inout) :: count
    integer :: source, mold
    integer(int64) :: bytes, mold_bytes
    logical :: is_known
    source = argument_value(part(n, 2))
    mold = argument_value(part(n, 3))
    if (part(n, 4) > 0) then
      call find_value(argument_value(part(n, 4)), count, is_known)
      if (.not. is_known) count = -1
      return
    end if
    call count_elements(source, count)
    bytes = bytes_of(node(source)%type)
    mold_bytes = bytes_of(node(mold)%type)
    if (count < 0 .or. bytes < 0 .or. mold_bytes <= 0) then
      count = -1
    else
      count = (count*bytes + mold_bytes - 1)/mold_bytes
    end if
  end subroutine count_transferred

  recursive subroutine count_dimension(n, k, count)  ! of an array expression. -1: not known
    integer, intent(in) :: n, k
    integer(int64), intent(out) :: count
    integer(int64) :: lower
    integer :: child, rule, dim, seen
    logical :: is_known
    count = -1
    if (types(node(n)%type)%base == b_unknown) return
    rule = 0
    if (node(n)%kind == e_intrinsic) rule = intrinsic(node(n)%symbol)%rule
    if (rule == i_reshape) then
      call find_element(argument_value(part(n, 3)), k - 1_int64, count, is_known)
      if (.not. is_known) count = -1
      if (is_known) count = max(count, 0_int64)
    else if (rule == i_transpose) then
      call count_dimension(argument_value(part(n, 2)), 3 - k, count)
    else if (rule > 0 .and. has_dimensions(rule)) then
      call count_of_intrinsic(n, rule, k, count)
    else if (node(n)%rank == 1) then
      call count_elements(n, count)
    else if (node(n)%kind == e_name) then
      call find_bounds_of(node(n)%symbol, k, lower, count)
    else if (node(n)%kind == e_part) then
      dim = 0
      seen = 0
      child = part(n, 2)
      do while (child > 0)
        dim = dim + 1
        if (node(child)%kind == e_section .or. node(child)%rank > 0) seen = seen + 1
        if (seen == k) then
          call count_section(n, child, dim, count)
          return
        end if
        child = node(child)%next
      end do
    else if (node(n)%kind == e_parentheses .or. node(n)%kind == e_unary .or. node(n)%kind == e_binary .or. &
             node(n)%kind == e_intrinsic) then
      if (rule > 0) then
        if (intrinsic(node(n)%symbol)%class /= c_elemental) return
      end if
      child = node(n)%child
      if (rule > 0) child = node(child)%next
      do while (child > 0)
        if (node(argument_value(child))%rank > 0) then
          call count_dimension(argument_value(child), k, count)
          if (count >= 0) return
        end if
        child = node(child)%next
      end do
    end if
  end subroutine count_dimension

  ! The bounds of dimension k. extent = -1: not known, or the one of an array with *
  recursive subroutine find_bounds_of(s, k, lower, extent)
    integer, intent(in) :: s, k
    integer(int64), intent(out) :: lower, extent
    integer :: n, bound, i
    logical :: is_known, both
    integer(int64) :: upper
    lower = symbol(s)%lower
    extent = symbol(s)%elements
    if (symbol(s)%rank <= 1 .and. symbol(s)%shape /= a_explicit) return
    if (symbol(s)%rank > 1) extent = -1              ! an associate name only knows the number of all elements
    if (symbol(s)%bounds == 0) return
    n = node(symbol(s)%bounds)%child
    i = 0
    do while (n > 0)
      if (node(n)%kind /= 0) i = i + 1
      if (i == k .and. node(n)%kind /= 0) exit
      n = node(n)%next
    end do
    if (n == 0) return
    if (node(n)%kind /= r_explicit_shape_spec .and. symbol(s)%shape /= a_implied) return
    lower = 1
    bound = node(n)%child
    if (node(n)%kind /= r_explicit_shape_spec) then
      if (bound > 0) then
        if (node(bound)%kind == r_lower_bound) call find_value(node(bound)%child, lower, is_known)
      end if
      call count_dimension(symbol(s)%start, k, extent)
      return
    end if
    is_known = .true.
    if (node(bound)%next > 0) then
      call find_value(node(bound)%child, lower, is_known)
      bound = node(bound)%next
    end if
    call find_value(node(bound)%child, upper, both)
    extent = -1
    if (is_known .and. both) extent = max(upper - lower + 1, 0_int64)
  end subroutine find_bounds_of

  recursive subroutine count_loop(n, count)
    integer, intent(in) :: n
    integer(int64), intent(out) :: count
    integer :: control, index, kind
    integer(int64) :: more, first, last, step, i
    logical :: is_known
    count = -1
    call find_range(n, control, first, last, step, is_known)
    if (.not. is_known) return
    call count_round(n, control, more)
    if (more >= 0) then
      count = more*max((last - first + step)/step, 0_int64)
      return
    end if
    index = node(control)%symbol                     ! the number can be another one in each round
    if (index == 0) return
    kind = symbol(index)%kind
    symbol(index)%kind = s_constant
    symbol(index)%is_known = .true.
    count = 0
    i = first
    do while (step > 0 .and. i <= last .or. step < 0 .and. i >= last)
      symbol(index)%value = i
      call count_round(n, control, more)
      count = count + more
      if (more < 0) then
        count = -1
        exit
      end if
      i = i + step
    end do
    symbol(index)%kind = kind
    symbol(index)%is_known = .false.
  end subroutine count_loop

  recursive subroutine count_round(n, control, count)            ! the values of a loop for one value of its index
    integer, intent(in) :: n, control
    integer(int64), intent(out) :: count
    integer(int64) :: more
    integer :: child
    count = 0
    child = node(n)%child
    do while (child /= control)
      more = 0
      if (node(child)%kind == e_implied_do) call count_loop(child, more)
      if (node(child)%kind /= e_implied_do .and. node(child)%kind /= e_typed) call count_elements(child, more)
      if (more < 0) then
        count = -1
        return
      end if
      count = count + more
      child = node(child)%next
    end do
  end subroutine count_round
  recursive function same_values(a, b) result(answer)            ! written in the same way, without calls
    integer, intent(in) :: a, b
    logical :: answer
    integer :: i, k
    answer = .false.
    if (node(a)%kind /= node(b)%kind .or. node(a)%symbol /= node(b)%symbol .or. node(a)%type /= node(b)%type) return
    if (node(a)%kind == e_call .or. node(a)%kind == e_intrinsic) return
    if (node(a)%kind == e_literal .or. node(a)%child == 0) then
      if (token(node(a)%token)%length /= token(node(b)%token)%length) return
      do i = 0, token(node(a)%token)%length - 1
        if (source_text%c(token(node(a)%token)%place + i) /= source_text%c(token(node(b)%token)%place + i)) return
      end do
    end if
    i = node(a)%child
    k = node(b)%child
    do while (i > 0 .and. k > 0)
      if (.not. same_values(i, k)) return
      i = node(i)%next
      k = node(k)%next
    end do
    answer = i == 0 .and. k == 0
  end function same_values


  ! last - first + 1, also for n + 1 and n + 5 with a variable n
  recursive subroutine find_extent(first, last, extent, is_known)
    integer, intent(in) :: first, last
    integer(int64), intent(out) :: extent
    logical, intent(out) :: is_known
    integer :: a, b
    integer(int64) :: low, high
    call divide_sum(first, a, low)
    call divide_sum(last, b, high)
    extent = high - low + 1
    is_known = a == 0 .and. b == 0
    if (a > 0 .and. b > 0) is_known = same_values(a, b)
  end subroutine find_extent

  recursive subroutine divide_sum(n, base, offset)   ! base + offset. base = 0: a constant
    integer, intent(in) :: n
    integer, intent(out) :: base
    integer(int64), intent(out) :: offset
    integer :: a, b
    logical :: is_known
    base = 0
    call find_value(n, offset, is_known)
    if (is_known) return
    base = n
    offset = 0
    if (node(n)%kind == e_parentheses) call divide_sum(node(n)%child, base, offset)
    if (node(n)%kind /= e_binary) return
    if (node(n)%symbol /= op_add .and. node(n)%symbol /= op_subtract) return
    a = node(n)%child
    b = node(a)%next
    call find_value(b, offset, is_known)
    if (is_known) then
      if (node(n)%symbol == op_subtract) offset = -offset
      base = a
      return
    end if
    if (node(n)%symbol == op_add) call find_value(a, offset, is_known)
    if (is_known) base = b
    if (.not. is_known) offset = 0
  end subroutine divide_sum

end module array_sizes
