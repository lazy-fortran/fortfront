module codegen_arena_utils
    use ast_arena_modern, only: ast_arena_t
    use ast_base, only: ast_node
    use ast_nodes_core, only: identifier_node, literal_node
    use ast_nodes_data, only: declaration_node
    use ast_nodes_procedure, only: function_def_node
    implicit none
    private

    public :: check_result_is_simple_scalar

contains

    subroutine check_result_is_simple_scalar(arena, func_node, result_name, is_scalar)
        type(ast_arena_t), intent(in) :: arena
        type(function_def_node), intent(in) :: func_node
        character(len=*), intent(in) :: result_name
        logical, intent(out) :: is_scalar
        integer :: i
        integer :: decl_index

        is_scalar = .true.
        if (len_trim(result_name) == 0) return
        if (.not. allocated(func_node%body_indices)) return

        do i = 1, size(func_node%body_indices)
            decl_index = func_node%body_indices(i)
            if (.not. arena%has_node_at(decl_index)) cycle
            select type (decl => arena%entries(decl_index)%node)
                type is (declaration_node)
                if (trim(decl%var_name) /= trim(result_name)) cycle
                if (decl%is_array) then
                    is_scalar = .false.
                    return
                end if
                if (allocated(decl%dimension_indices)) then
                    if (size(decl%dimension_indices) > 0) then
                        is_scalar = .false.
                        return
                    end if
                end if
            end select
        end do
    end subroutine check_result_is_simple_scalar

end module codegen_arena_utils
