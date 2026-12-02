module ast_nodes_parallel
    ! Image control statements (Fortran 2018 11.6 and 2023 11.7).
    use ast_base, only: ast_node, ast_visitor_base_t
    implicit none
    private

    public :: image_control_node, image_control_children

    ! One node covers the single-line image control statements because they
    ! share the sync-stat list and differ only in their operands. statement is
    ! the lower-case keyword sequence with single blanks: "sync all",
    ! "sync images", "sync memory", "sync team", "lock", "unlock",
    ! "event post", "event wait", "form team", "fail image" or "notify wait".
    type, extends(ast_node) :: image_control_node
        character(len=:), allocatable :: statement
        ! Image set, lock, event, team, notify variable or team number.
        integer :: operand_index = 0
        ! SYNC IMAGES (*)
        logical :: all_images = .false.
        ! FORM TEAM team variable
        integer :: team_variable_index = 0
        integer :: stat_index = 0
        integer :: errmsg_index = 0
        integer :: acquired_lock_index = 0
        integer :: until_count_index = 0
        integer :: new_index_index = 0
    contains
        procedure :: accept => image_control_accept
    end type image_control_node

contains

    ! Expression children in source order of their specifiers.
    pure function image_control_children(node) result(children)
        type(image_control_node), intent(in) :: node
        integer, allocatable :: children(:)
        integer :: candidates(7)

        candidates = [node%operand_index, node%team_variable_index, node%stat_index, &
                  node%errmsg_index, node%acquired_lock_index, node%until_count_index, &
                      node%new_index_index]
        children = pack(candidates, candidates > 0)
    end function image_control_children

    subroutine image_control_accept(this, visitor)
        class(image_control_node), intent(in) :: this
        class(ast_visitor_base_t), intent(inout) :: visitor
    end subroutine image_control_accept

end module ast_nodes_parallel
