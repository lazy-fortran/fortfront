module semantic_dummy_lookup
    ! Names of dummy arguments and the declarations that declare them, shared
    ! by the validations of procedure dummies.
    use ast_arena_modern, only: ast_arena_t
    use ast_nodes_core, only: identifier_node
    use ast_nodes_data, only: declaration_node, parameter_declaration_node
    use string_utils_mod, only: to_lower
    implicit none
    private

    public :: dummy_name, declaration_declares, find_declaration

contains

    ! Name of the dummy argument at param_index, or empty.
    function dummy_name(arena, param_index) result(name)
        type(ast_arena_t), intent(in) :: arena
        integer, intent(in) :: param_index
        character(len=:), allocatable :: name

        name = ''
        if (.not. arena%has_node_at(param_index)) return
        select type (node => arena%entries(param_index)%node)
        type is (identifier_node)
            if (allocated(node%name)) name = trim(node%name)
        type is (declaration_node)
            if (allocated(node%var_name)) name = trim(node%var_name)
        type is (parameter_declaration_node)
            if (allocated(node%name)) name = trim(node%name)
        end select
    end function dummy_name

    ! Whether the declaration declares name, alone or in an entity list.
    function declaration_declares(node, name) result(matches)
        type(declaration_node), intent(in) :: node
        character(len=*), intent(in) :: name
        logical :: matches
        integer :: i
        character(len=:), allocatable :: lowered

        matches = .false.
        lowered = to_lower(trim(name))
        if (allocated(node%var_name)) then
            if (to_lower(trim(node%var_name)) == lowered) then
                matches = .true.
                return
            end if
        end if
        if (.not. allocated(node%var_names)) return
        do i = 1, size(node%var_names)
            if (to_lower(trim(node%var_names(i))) == lowered) then
                matches = .true.
                return
            end if
        end do
    end function declaration_declares

    ! Index of the first body declaration of name, or 0.
    function find_declaration(arena, body_indices, name) result(decl_index)
        type(ast_arena_t), intent(in) :: arena
        integer, intent(in) :: body_indices(:)
        character(len=*), intent(in) :: name
        integer :: decl_index
        integer :: i

        decl_index = 0
        do i = 1, size(body_indices)
            if (.not. arena%has_node_at(body_indices(i))) cycle
            select type (node => arena%entries(body_indices(i))%node)
            type is (declaration_node)
                if (declaration_declares(node, name)) then
                    decl_index = body_indices(i)
                    return
                end if
            type is (parameter_declaration_node)
                if (.not. allocated(node%name)) cycle
                if (to_lower(trim(node%name)) == to_lower(trim(name))) then
                    decl_index = body_indices(i)
                    return
                end if
            end select
        end do
    end function find_declaration
end module semantic_dummy_lookup
