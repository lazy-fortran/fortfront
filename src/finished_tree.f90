!> Checks of expressions that need to know what stands around them. They come when the whole program has its types
module finished_tree
  use messages, only: complain
  use tree, only: node, nodes, e_member, e_element, e_part
  use symbols, only: symbol, types, b_derived, s_binding, s_component
  implicit none
  private
  public :: check_tree

contains

  subroutine check_tree()
    logical, allocatable :: has_part(:)              ! only a part of it is meant: x%parent%i
    integer :: n, a
    allocate (has_part(nodes))
    do n = 1, nodes
      has_part(n) = .false.
    end do
    do n = nodes, 1, -1
      if (node(n)%kind /= e_member .or. node(n)%child == 0) cycle
      a = node(n)%child
      if (node(n)%symbol > 0) then
        if (symbol(node(n)%symbol)%kind == s_binding .and. is_abstract_object(a)) cycle
      end if
      has_part(a) = .true.
      do while (node(a)%kind == e_element .or. node(a)%kind == e_part)
        a = node(a)%child
        has_part(a) = .true.
      end do
    end do
    do n = 1, nodes
      if (node(n)%kind /= e_member .or. has_part(n)) cycle
      if (is_abstract_object(n)) call complain(node(n)%token, 'an object cannot have an abstract type')
    end do
  end subroutine check_tree

  function is_abstract_object(n) result(answer)      ! the part of an object for an abstract type that its own type extends
    integer, intent(in) :: n
    logical :: answer
    integer :: type
    answer = .false.
    type = node(n)%type
    if (type <= 0 .or. node(n)%symbol == 0) return
    if (symbol(node(n)%symbol)%kind /= s_component) return
    if (types(type)%base == b_derived .and. .not. types(type)%is_class) answer = symbol(types(type)%symbol)%is_abstract
  end function is_abstract_object

end module finished_tree
