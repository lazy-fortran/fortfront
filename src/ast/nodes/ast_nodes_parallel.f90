module ast_nodes_parallel
    ! Image control statements (Fortran 2018 11.6 and 2023 11.7).
    use ast_base, only: ast_node, ast_visitor_base_t
    implicit none
    private

    public :: image_control_node, image_control_children
    public :: image_selector_node, image_selector_children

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

    ! Image selector of a coindexed part reference (Fortran 2023 9.6). The
    ! part reference owning it records its index in image_selector_index.
    type, extends(ast_node) :: image_selector_node
        integer, allocatable :: cosubscript_indices(:)
        integer :: team_index = 0
        integer :: team_number_index = 0
        integer :: stat_index = 0
        integer :: notify_index = 0
    contains
        procedure :: accept => image_selector_accept
    end type image_selector_node

contains

    ! Cosubscripts followed by the specifier expressions in a fixed order.
    pure function image_selector_children(node) result(children)
        type(image_selector_node), intent(in) :: node
        integer, allocatable :: children(:)
        integer :: specifiers(4)

        specifiers = [node%team_index, node%team_number_index, node%stat_index, &
                      node%notify_index]
        if (allocated(node%cosubscript_indices)) then
            children = [node%cosubscript_indices, pack(specifiers, specifiers > 0)]
        else
            children = pack(specifiers, specifiers > 0)
        end if
    end function image_selector_children

    subroutine image_selector_accept(this, visitor)
        class(image_selector_node), intent(in) :: this
        class(ast_visitor_base_t), intent(inout) :: visitor
    end subroutine image_selector_accept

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
