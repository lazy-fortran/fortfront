! The tree of a program: records known by their number. A node stands for a syntax rule of the standard, with the number of the rule as its kind,
! or for a part of an expression.
module tree
  implicit none
  private
  public :: syntax_node, node, nodes, open_tree, new_node, set_end, child_of_kind
  public :: e_name, e_literal, e_unary, e_binary, e_member, e_arguments, e_section, e_empty, e_named, e_constructor, e_typed, &
            e_implied_do, e_complex, e_choice, e_images, e_alternate, e_parentheses
  public :: e_element, e_part, e_substring, e_call, e_intrinsic, e_structure, e_passed_value, e_instance

  ! Kinds beyond the rules
  integer, parameter :: e_name = 3001                ! also any other single token
  integer, parameter :: e_literal = 3002
  integer, parameter :: e_unary = 3003, e_binary = 3004          ! token = operator
  integer, parameter :: e_member = 3005              ! a%b: a, name
  integer, parameter :: e_arguments = 3006           ! a(...): a, then the arguments. Array element, substring, call or structure
  integer, parameter :: e_section = 3007             ! first : last : step, each perhaps e_empty
  integer, parameter :: e_empty = 3008
  integer, parameter :: e_named = 3009               ! name = value
  integer, parameter :: e_constructor = 3010         ! [ ... ]
  integer, parameter :: e_typed = 3011               ! type :: in front of the values of a constructor
  integer, parameter :: e_implied_do = 3012          ! values, name, first, last, step
  integer, parameter :: e_complex = 3013
  integer, parameter :: e_choice = 3014              ! ( a ? b : c )
  integer, parameter :: e_images = 3015              ! a[...]
  integer, parameter :: e_alternate = 3016           ! *label
  integer, parameter :: e_parentheses = 3017
  ! What e_arguments is when the names are known. The parts stay the same
  integer, parameter :: e_element = 3018, e_part = 3019          ! of an array. e_part: a(i:j)
  integer, parameter :: e_substring = 3020
  integer, parameter :: e_call = 3021                ! symbol = the procedure
  integer, parameter :: e_intrinsic = 3022           ! symbol = its number
  integer, parameter :: e_structure = 3023           ! a value of a derived type: its name, then the components

  integer, parameter :: e_passed_value = 3024        ! %val(a)
  integer, parameter :: e_instance = 3025            ! name{...} of a template

  type :: syntax_node
    integer :: kind
    integer :: token                                 ! the first one, for operators the operator
    integer :: behind                                ! token behind the last one
    integer :: child, last                           ! first and last part, 0: none
    integer :: next                                  ! next part of the same node
    integer :: symbol                                ! what the name of an expression means, 0: nothing found yet
    integer :: type, rank                            ! of an expression, 0: none
  end type syntax_node
  type(syntax_node), allocatable :: node(:)
  integer :: nodes

contains

  subroutine open_tree(room)
    integer, intent(in) :: room
    allocate (node(room + 100))
    nodes = 0
  end subroutine open_tree

  subroutine new_node(kind, token, n)
    integer, intent(in) :: kind, token
    integer, intent(out) :: n
    type(syntax_node), allocatable :: larger(:)
    integer :: i
    if (nodes == size(node)) then
      allocate (larger(2*nodes))
      do i = 1, nodes
        larger(i) = node(i)
      end do
      call move_alloc(larger, node)
    end if
    nodes = nodes + 1
    n = nodes
    node(n)%kind = kind
    node(n)%token = token
    node(n)%behind = token + 1
    node(n)%child = 0
    node(n)%last = 0
    node(n)%next = 0
    node(n)%symbol = 0
    node(n)%type = 0
    node(n)%rank = 0
  end subroutine new_node

  function child_of_kind(n, kind) result(child)      ! 0: none
    integer, intent(in) :: n, kind
    integer :: child
    child = node(n)%child
    do while (child > 0)
      if (node(child)%kind == kind) return
      child = node(child)%next
    end do
  end function child_of_kind

  subroutine set_end(n, behind)
    integer, intent(in) :: n, behind
    node(n)%behind = behind
  end subroutine set_end

end module tree
