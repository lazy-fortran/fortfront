! How many elements an array has, as far as the program text tells it.
module array_sizes
  use, intrinsic :: iso_fortran_env, only: int64
  use fortran_tokens, only: token, symbol_code, k_symbol
  use tree, only: node, e_name, e_unary, e_binary, e_member, e_section, e_empty, e_constructor, e_typed, e_implied_do, &
                  e_parentheses, e_part, e_intrinsic
  use symbols, only: symbol, types, b_unknown
  use intrinsics, only: intrinsic, c_elemental, i_shape, i_lbound, i_ubound
  use constant_values, only: find_value
  implicit none
  private
  public :: count_elements, part, is_control

contains

  function part(n, number) result(child)             ! 0: none
    integer, intent(in) :: n, number
    integer :: child, i
    child = node(n)%child
    do i = 2, number
      if (child > 0) child = node(child)%next
    end do
  end function part

  function is_control(n) result(answer)              ! the name in front of =
    integer, intent(in) :: n
    logical :: answer
    integer :: t
    t = node(n)%token + 1
    answer = node(n)%kind == e_name .and. token(t)%kind == k_symbol .and. token(t)%value == symbol_code('=', ' ')
  end function is_control

  recursive subroutine count_elements(n, count)      ! -1: not known
    integer, intent(in) :: n
    integer(int64), intent(out) :: count
    integer :: child, rule
    integer(int64) :: more, first, last, step
    logical :: is_known, both
    count = 1
    if (node(n)%rank == 0 .and. types(node(n)%type)%base /= b_unknown) return
    count = -1
    if (types(node(n)%type)%base == b_unknown) return
    select case (node(n)%kind)
    case (e_parentheses, e_unary)
      call count_elements(node(n)%child, count)
    case (e_binary)
      call count_elements(node(n)%child, count)
      if (node(node(n)%child)%rank == 0) call count_elements(part(n, 2), count)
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
      if (intrinsic(node(n)%symbol)%class /= c_elemental) return
      do while (child > 0)
        if (node(child)%rank > 0) then
          call count_elements(child, count)
          return
        end if
        child = node(child)%next
      end do
    case (e_part)
      child = part(n, 2)
      if (node(child)%next > 0) return
      if (node(child)%kind /= e_section) then
        call count_elements(child, count)
        return
      end if
      if (node(child)%rank > 0) return
      first = 1
      last = -1
      is_known = .false.
      if (node(node(n)%child)%kind == e_name) then
        is_known = symbol(node(n)%symbol)%elements >= 0
        first = symbol(node(n)%symbol)%lower
        last = first + symbol(node(n)%symbol)%elements - 1
        both = symbol(node(n)%symbol)%elements >= 0
      else
        both = .false.
      end if
      if (node(part(child, 1))%kind /= e_empty) call find_value(part(child, 1), first, is_known)
      if (node(part(child, 2))%kind /= e_empty) call find_value(part(child, 2), last, both)
      if (.not. is_known .or. .not. both) return
      step = 1
      if (part(child, 3) > 0) call find_value(part(child, 3), step, is_known)
      if (is_known .and. step /= 0) count = max((last - first + step)/step, 0_int64)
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

  recursive subroutine count_loop(n, count)
    integer, intent(in) :: n
    integer(int64), intent(out) :: count
    integer :: child
    integer(int64) :: more, first, last, step
    logical :: is_known
    count = 0
    child = node(n)%child
    do while (.not. is_control(child))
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
    child = node(child)%next
    call find_value(child, first, is_known)
    child = node(child)%next
    more = count
    count = -1
    if (.not. is_known) return
    call find_value(child, last, is_known)
    if (.not. is_known) return
    step = 1
    if (node(child)%next > 0) call find_value(node(child)%next, step, is_known)
    if (.not. is_known .or. step == 0) return
    count = more*max((last - first + step)/step, 0_int64)
  end subroutine count_loop

end module array_sizes
