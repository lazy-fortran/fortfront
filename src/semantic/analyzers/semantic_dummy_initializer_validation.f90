module semantic_dummy_initializer_validation
    ! F2023 C808: an entity with an initialization shall not be a dummy
    ! argument. This covers `= expr` and pointer initialization `=> null()`.
    use ast_arena_modern, only: ast_arena_t
    use ast_nodes_data, only: declaration_node
    use ast_nodes_procedure, only: function_def_node, subroutine_def_node
    use error_handling, only: error_collection_t, ERROR_SEMANTIC
    use string_utils_mod, only: int_to_string
    use semantic_dummy_lookup, only: dummy_name, find_declaration
    implicit none
    private

    public :: validate_dummy_initializers

contains

    subroutine validate_dummy_initializers(arena, errors)
        type(ast_arena_t), intent(in) :: arena
        type(error_collection_t), intent(inout) :: errors
        integer :: i

        do i = 1, arena%size
            if (.not. arena%has_node_at(i)) cycle
            select type (node => arena%entries(i)%node)
            type is (subroutine_def_node)
                call check_procedure(arena, node%param_indices, &
                                     node%body_indices, errors)
            type is (function_def_node)
                call check_procedure(arena, node%param_indices, &
                                     node%body_indices, errors)
            end select
        end do
    end subroutine validate_dummy_initializers

    subroutine check_procedure(arena, param_indices, body_indices, errors)
        type(ast_arena_t), intent(in) :: arena
        integer, allocatable, intent(in) :: param_indices(:), body_indices(:)
        type(error_collection_t), intent(inout) :: errors
        character(len=:), allocatable :: name
        integer :: i, decl_index

        if (.not. allocated(param_indices) .or. .not. allocated(body_indices)) &
            return
        do i = 1, size(param_indices)
            name = dummy_name(arena, param_indices(i))
            if (len_trim(name) == 0) cycle
            decl_index = find_declaration(arena, body_indices, name)
            if (decl_index <= 0) cycle
            select type (decl => arena%entries(decl_index)%node)
            type is (declaration_node)
                ! An entity list carries one initializer for the node, which
                ! need not belong to this name.
                if (decl%is_multi_declaration .or. .not. decl%has_initializer) &
                    cycle
                call errors%add_error(message='dummy argument "'//trim(name)// &
                                  '" cannot have an initializer', code=ERROR_SEMANTIC, &
                                    component='semantic_dummy_initializer_validation', &
                              context='line '//int_to_string(decl%line)//', column '// &
                                      int_to_string(decl%column), &
                           suggestion='remove the initialization; a dummy argument '// &
                             'is associated with its actual argument', line=decl%line, &
                                      column=decl%column, end_line=decl%line, &
                                      end_column=decl%column + 1)
            end select
        end do
    end subroutine check_procedure
end module semantic_dummy_initializer_validation
