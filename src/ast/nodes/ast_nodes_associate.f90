module ast_nodes_associate
    use uid_generator, only: generate_uid
    use ast_base, only: ast_node, &
        ast_node_wrapper, ast_visitor_base_t, copy_ast_node_base
    implicit none
    private

    ! Public types
    public :: association_t, associate_node, block_construct_node

    ! Public factory functions

    ! Association type for ASSOCIATE construct
    type :: association_t
        character(len=:), allocatable :: name ! Associate name
        integer :: expr_index = 0 ! Expression index in arena
    end type association_t

    ! ASSOCIATE construct node
    type, extends(ast_node) :: associate_node
        type(association_t), allocatable :: associations(:) ! List of associations
        integer, allocatable :: body_indices(:) ! Body statement indices
    contains
        procedure :: accept => associate_accept
        procedure :: assign => associate_assign
        generic :: assignment(=) => assign
    end type associate_node

    ! BLOCK construct node (F2008 scoped block)
    type, extends(ast_node) :: block_construct_node
        integer, allocatable :: body_indices(:) ! Body statement indices
    contains
        procedure :: accept => block_construct_accept
        procedure :: assign => block_construct_assign
        generic :: assignment(=) => assign
    end type block_construct_node

contains

    ! ASSOCIATE node implementations
    subroutine associate_accept(this, visitor)
        class(associate_node), intent(in) :: this
        class(ast_visitor_base_t), intent(inout) :: visitor
    end subroutine associate_accept

    subroutine associate_assign(lhs, rhs)
        class(associate_node), intent(inout) :: lhs
        class(associate_node), intent(in) :: rhs
        integer :: i

        call copy_ast_node_base(lhs, rhs)

        ! Copy associations
        if (allocated(rhs%associations)) then
            allocate (lhs%associations(size(rhs%associations)))
            do i = 1, size(rhs%associations)
                lhs%associations(i)%name = rhs%associations(i)%name
                lhs%associations(i)%expr_index = rhs%associations(i)%expr_index
            end do
        end if

        ! Copy body indices
        if (allocated(rhs%body_indices)) then
            lhs%body_indices = rhs%body_indices
        end if
    end subroutine associate_assign

    ! BLOCK construct node implementations
    subroutine block_construct_accept(this, visitor)
        class(block_construct_node), intent(in) :: this
        class(ast_visitor_base_t), intent(inout) :: visitor
    end subroutine block_construct_accept

    subroutine block_construct_assign(lhs, rhs)
        class(block_construct_node), intent(inout) :: lhs
        class(block_construct_node), intent(in) :: rhs

        call copy_ast_node_base(lhs, rhs)

        if (allocated(rhs%body_indices)) then
            lhs%body_indices = rhs%body_indices
        end if
    end subroutine block_construct_assign

end module ast_nodes_associate
