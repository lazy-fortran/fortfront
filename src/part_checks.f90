! Parts of arrays and texts: indices and bounds outside of what they are taken from, and the sizes of results and constants.
module part_checks
  use, intrinsic :: iso_fortran_env, only: int64
  use messages, only: reject, need_standard, default_integer, wraps_numbers, most_elements, is_extended, object_to
  use tree, only: node, e_literal, e_name, e_member, e_element, e_part, e_section, e_empty, e_unary, e_binary, e_parentheses, &
                  e_constructor, e_intrinsic, e_substring
  use symbols, only: symbol, types, a_assumed_size, b_integer, s_constant, s_variable, any_rank
  use intrinsics, only: intrinsic, i_len, i_size, i_shape, i_ubound, i_spread, i_reshape, i_findloc
  use constant_values, only: find_value, find_element
  use array_sizes, only: count_elements, count_dimension, find_bounds_of, find_extent, part, needs_elements
  use references, only: is_unknown
  implicit none
  private
  public :: check_part, check_value, check_constant_part, check_range, check_whole, check_sizes, check_constant_size, check_rank

  integer(int64), parameter :: element_limit = 1000  ! more of them are not looked at
  integer, parameter :: rank_limit = 15              ! with the codimensions
  integer, parameter :: old_rank_limit = 7           ! before Fortran 2008

contains

  subroutine check_rank(s, t)                        ! t: token
    integer, intent(in) :: s, t
    integer :: rank
    rank = symbol(s)%rank + symbol(s)%corank
    if (symbol(s)%rank == any_rank .or. rank <= old_rank_limit) return
    if (rank > rank_limit) call reject(t, 'more than 15 dimensions')
    call need_standard(t, 2008, 'more than 7 dimensions')
  end subroutine check_rank

  subroutine check_part(n)                           ! a(1, 2:3)
    integer, intent(in) :: n
    integer :: i, last, s
    integer(int64) :: step
    logical :: is_known
    last = 0
    i = node(node(n)%child)%next
    do while (i > 0)
      last = i
      if (node(i)%kind == e_section) then
        if (part(i, 3) > 0) then
          call find_value(part(i, 3), step, is_known)
          if (is_known .and. step == 0) call reject(node(part(i, 3))%token, 'the step cannot be zero')
        end if
      end if
      i = node(i)%next
    end do
    s = 0
    if (node(node(n)%child)%kind == e_name) s = node(node(n)%child)%symbol
    if (s == 0 .or. last == 0) return
    if (.not. has_no_size(s) .or. node(last)%kind /= e_section) return
    if (node(part(last, 2))%kind == e_empty) call reject(node(last)%token, 'the last dimension of this array has no upper bound')
  end subroutine check_part

  function has_no_size(s) result(answer)             ! a(*)
    integer, intent(in) :: s
    logical :: answer
    answer = symbol(s)%kind == s_variable .and. symbol(s)%shape == a_assumed_size .and. symbol(s)%rank > 0
  end function has_no_size

  subroutine check_whole(n)                          ! a variable whose value is needed
    integer, intent(in) :: n
    if (node(n)%kind /= e_name) return
    if (node(n)%symbol == 0) return
    if (has_no_size(node(n)%symbol)) call reject(node(n)%token, 'the size of this array is not known')
  end subroutine check_whole

  subroutine check_value(n)                          ! an operand, an argument or a part of a constant
    integer, intent(in) :: n
    if (is_unknown(n)) return
    call check_whole(n)
    call check_constant_part(n)
  end subroutine check_value

  !> Elements of a named constant, where the value is needed
  subroutine check_constant_part(n)
    integer, intent(in) :: n
    integer :: i, k, s
    integer(int64) :: lower, extent, first, last, step, count
    logical :: is_known, both
    if (node(n)%kind /= e_element .and. node(n)%kind /= e_part) return
    if (node(node(n)%child)%kind /= e_name) return
    s = node(node(n)%child)%symbol
    if (symbol(s)%kind /= s_constant) return
    i = node(node(n)%child)%next
    k = 0
    do while (i > 0)
      k = k + 1
      call find_bounds_of(s, k, lower, extent)
      if (extent < 0) return
      if (node(i)%kind == e_section) then
        first = lower
        last = lower + extent - 1
        step = 1
        is_known = .true.
        both = .true.
        if (part(i, 3) > 0) return
        if (node(part(i, 1))%kind /= e_empty) call find_value(part(i, 1), first, is_known)
        if (node(part(i, 2))%kind /= e_empty) call find_value(part(i, 2), last, both)
        if (is_known .and. both .and. first <= last) then
          if (first < lower .or. last > lower + extent - 1) call reject(node(i)%token, 'the array has no such elements')
        end if
      else if (node(i)%rank == 0) then
        call find_value(i, first, is_known)
        if (is_known) call check_index(i, first, lower, extent)
      else
        call count_elements(i, count)
        step = 0
        do while (step < min(count, element_limit))
          call find_element(i, step, first, is_known)
          if (.not. is_known) exit
          call check_index(i, first, lower, extent)
          step = step + 1
        end do
      end if
      i = node(i)%next
    end do
  end subroutine check_constant_part

  subroutine check_index(n, index, lower, extent)
    integer, intent(in) :: n
    integer(int64), intent(in) :: index, lower, extent
    if (index < lower .or. index >= lower + extent) call reject(node(n)%token, 'the array has no such element')
  end subroutine check_index

  subroutine check_range(n, length)                  ! t(1:3), the length of t is -1 if it is not known
    integer, intent(in) :: n
    integer(int64), intent(in) :: length
    integer :: range, first, last
    integer(int64) :: low, high, extent
    logical :: is_known, both
    range = node(node(n)%child)%next
    first = part(range, 1)
    last = part(range, 2)
    low = 1
    high = length
    is_known = .true.
    both = length >= 0
    if (node(first)%kind /= e_empty) call find_value(first, low, is_known)
    if (node(last)%kind /= e_empty) call find_value(last, high, both)
    if (is_known .and. both) then
      if (low > high) return
      if (low < 1) call reject(node(first)%token, 'the first character is number 1')
      if (length >= 0 .and. high > length .and. .not. (is_extended .and. node(node(n)%child)%kind == e_literal)) &
        call reject(node(last)%token, 'the text is shorter')
    else if (node(last)%kind /= e_empty .and. .not. both) then
      if (.not. is_too_large(last)) return
      if (node(first)%kind /= e_empty .and. .not. is_known) then
        call find_extent(first, last, extent, is_known)
        if (.not. is_known .or. extent <= 0) return
      end if
      call reject(node(last)%token, 'no text is so long')
    end if
  end subroutine check_range

  recursive function is_too_large(n) result(answer)  ! a constant number that 64 bits cannot hold
    integer, intent(in) :: n
    logical :: answer
    integer :: a
    integer(int64) :: value
    answer = .false.
    if (types(node(n)%type)%base /= b_integer .or. types(node(n)%type)%kind /= 16) return
    if (node(n)%kind == e_parentheses) answer = is_too_large(node(n)%child)
    if (node(n)%kind == e_literal) then
      call find_value(n, value, answer)
      answer = .not. answer
    end if
    if (node(n)%kind /= e_binary) return
    call find_value(n, value, answer)
    answer = .not. answer
    a = node(n)%child
    if (answer) answer = is_number(a)
    if (answer) answer = is_number(node(a)%next)
  end function is_too_large

  recursive function is_number(n) result(answer)     ! of digits, without a sign
    integer, intent(in) :: n
    logical :: answer
    answer = node(n)%kind == e_literal
    if (node(n)%kind == e_parentheses) answer = is_number(node(n)%child)
    if (node(n)%kind /= e_binary) return
    answer = is_number(node(n)%child)
    if (answer) answer = is_number(part(n, 2))
  end function is_number

  subroutine check_sizes(n, number, slot)            ! arguments whose elements are needed, and results that are sizes
    integer, intent(in) :: n, number
    integer, intent(in) :: slot(:)
    integer :: i, rule
    rule = intrinsic(number)%rule
    if (slot(1) == 0) return
    if (rule == i_len) call check_kind_of_result(n, rule, slot(1), 0, slot(2))
    if (rule == i_shape) call check_kind_of_result(n, rule, slot(1), 0, slot(2))
    if (rule == i_size .or. rule == i_ubound) call check_kind_of_result(n, rule, slot(1), slot(2), slot(3))
    if (.not. needs_elements(number)) return
    do i = 1, intrinsic(number)%count
      if (slot(i) == 0) cycle
      if (is_unknown(slot(i))) cycle
      if (rule == i_findloc .and. is_extended) cycle
      call check_value(slot(i))
    end do
  end subroutine check_sizes

  !> size, shape, ubound and len of something that is larger than the kind of the result
  subroutine check_kind_of_result(n, rule, a, dim_node, kind_node)
    integer, intent(in) :: n, rule, a, dim_node, kind_node       ! 0: missing
    integer(int64) :: value, most, kind, lower, dim
    integer :: k, first, last
    logical :: is_known
    if (wraps_numbers .or. is_unknown(a)) return
    kind = default_integer
    if (kind_node > 0) call find_value(kind_node, kind, is_known)
    if (kind <= 0 .or. kind >= 8) return
    most = ishft(1_int64, int(8*kind) - 1) - 1
    if (rule == i_len) then
      if (node(a)%kind /= e_substring) return
      first = part(part(a, 2), 1)
      last = part(part(a, 2), 2)
      if (node(first)%kind == e_empty .or. node(last)%kind == e_empty) return
      call find_extent(first, last, value, is_known)
      if (is_known .and. value > most) call reject(node(n)%token, 'the kind of the result cannot hold the length')
      return
    end if
    if (node(a)%rank <= 0) return
    if (rule == i_size .and. dim_node == 0) then
      value = 1
      do k = 1, node(a)%rank
        call count_dimension(a, k, lower)
        if (lower < 0) return
        if (value > most) exit
        value = value*lower
      end do
      if (value > most) call reject(node(n)%token, 'the kind of the result cannot hold the size')
      return
    end if
    dim = 0
    if (dim_node > 0) then
      call find_value(dim_node, dim, is_known)
      if (.not. is_known) return
    end if
    do k = 1, node(a)%rank
      if (dim > 0 .and. k /= dim) cycle
      call count_dimension(a, k, value)
      if (rule == i_ubound .and. (node(a)%kind == e_name .or. node(a)%kind == e_member)) then
        if (node(a)%symbol > 0) then
          call find_bounds_of(node(a)%symbol, k, lower, value)
          if (value > 0) value = lower + value - 1
        end if
      end if
      if (value > most) call reject(node(n)%token, 'the kind of the result cannot hold the size')
    end do
  end subroutine check_kind_of_result

  !> A constant array, all of whose elements the compiler has to keep. gfortran has a limit for them
  recursive subroutine check_constant_size(n, is_outside)
    integer, intent(in) :: n
    logical, intent(in) :: is_outside
    integer(int64) :: count
    integer :: a
    logical :: is_list
    if (most_elements == 0) return
    is_list = node(n)%kind == e_constructor
    if (node(n)%kind == e_intrinsic) is_list = intrinsic(node(n)%symbol)%rule == i_spread .or. &
      intrinsic(node(n)%symbol)%rule == i_reshape
    if (node(n)%rank > 0 .and. (is_outside .or. is_list)) then
      call count_elements(n, count)
      if (count > most_elements) call object_to(node(n)%token, 'more elements than the option for constants allows')
    end if
    if (node(n)%kind /= e_unary .and. node(n)%kind /= e_binary .and. node(n)%kind /= e_parentheses .and. &
        node(n)%kind /= e_intrinsic .and. node(n)%kind /= e_constructor) return
    a = node(n)%child
    if (node(n)%kind == e_intrinsic) a = node(a)%next
    do while (a > 0)
      call check_constant_size(a, .false.)
      a = node(a)%next
    end do
  end subroutine check_constant_size

end module part_checks
