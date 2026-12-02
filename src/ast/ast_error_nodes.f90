module ast_error_nodes
    use ast_base, only: ast_node, ast_visitor_base_t
    implicit none
    private

    public :: error_node_t

    ! Error node for unknown AST node types - safer than source= allocation
    type, extends(ast_node) :: error_node_t
        character(len=:), allocatable :: error_message
        character(len=:), allocatable :: original_data
        integer :: error_code = -1
    contains
        procedure :: accept => error_node_accept
        procedure :: cleanup => error_node_cleanup
    end type

contains

    ! Visitor pattern support for error nodes
    subroutine error_node_accept(this, visitor)
        class(error_node_t), intent(in) :: this
        class(ast_visitor_base_t), intent(inout) :: visitor
        ! Error nodes don't participate in normal AST visitation
        ! They represent failure states that should be handled separately
    end subroutine

    ! Cleanup for error nodes
    subroutine error_node_cleanup(this)
        class(error_node_t), intent(inout) :: this
        ! NEVER manually deallocate allocatable instances per Fortran rules
        ! Fortran handles automatic deallocation when variables go out of scope
        this%error_code = 0
    end subroutine

end module ast_error_nodes
