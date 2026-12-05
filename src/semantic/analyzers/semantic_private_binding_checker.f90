module semantic_private_binding_checker
    ! F2018 7.5.5 and C1022: a PRIVATE type-bound procedure, specific or
    ! generic, is accessible only within the module that defines the type.
    use ast_arena_modern, only: ast_arena_t
    use ast_nodes_core, only: identifier_node, component_access_node, &
                              call_or_subscript_node
    use ast_nodes_data, only: module_node, derived_type_node, type_binding_node, &
                              declaration_node
    use frontend_compiler_resolution, only: declaration_binding_t, &
                                            resolve_name_at_node
    use string_utils_mod, only: to_lower
    use error_handling, only: error_collection_t, ERROR_SEMANTIC
    implicit none
    private

    public :: check_private_type_bindings

contains

    subroutine check_private_type_bindings(arena, errors)
        type(ast_arena_t), intent(in) :: arena
        type(error_collection_t), intent(inout) :: errors
        integer :: n, type_index, module_index

        do n = 1, arena%size
            if (.not. arena%has_node_at(n)) cycle
            select type (call => arena%entries(n)%node)
            type is (call_or_subscript_node)
                if (call%base_expr_index <= 0 .or. .not. allocated(call%name)) cycle
                call binding_owner(arena, call%base_expr_index, type_index, &
                                   module_index)
                if (type_index <= 0) cycle
                if (.not. binding_is_private(arena, type_index, call%name)) cycle
                if (inside_node(arena, n, module_index)) cycle
                call errors%add_error("'"//trim(call%name)//"' is PRIVATE in "// &
                              "the module that defines its type", code=ERROR_SEMANTIC, &
                                      line=call%line, column=call%column)
            end select
        end do
    end subroutine check_private_type_bindings

    subroutine binding_owner(arena, base_index, type_index, module_index)
        ! The derived type of v in v%binding and the module defining it.
        type(ast_arena_t), intent(in) :: arena
        integer, intent(in) :: base_index
        integer, intent(out) :: type_index, module_index
        type(declaration_binding_t) :: binding
        character(len=:), allocatable :: err, type_name
        integer :: object_index

        type_index = 0
        module_index = 0
        object_index = base_index
        select type (access => arena%entries(base_index)%node)
        type is (component_access_node)
            object_index = access%base_expr_index
        end select
        if (.not. arena%has_node_at(object_index)) return
        select type (object => arena%entries(object_index)%node)
        type is (identifier_node)
            if (.not. allocated(object%name)) return
            call resolve_name_at_node(arena, object_index, object%name, binding, err)
        class default
            return
        end select
        if (.not. binding%found) return
        if (.not. arena%has_node_at(binding%declaration_node_index)) return
        select type (decl => arena%entries(binding%declaration_node_index)%node)
        type is (declaration_node)
            if (.not. allocated(decl%type_name)) return
            type_name = derived_name(decl%type_name)
        class default
            return
        end select
        call find_module_type(arena, type_name, type_index, module_index)
    end subroutine binding_owner

    function derived_name(type_name) result(name)
        ! "type(t)", "class(t)" or "t" -> "t"
        character(len=*), intent(in) :: type_name
        character(len=:), allocatable :: name
        integer :: open_paren, close_paren

        name = to_lower(trim(adjustl(type_name)))
        open_paren = index(name, '(')
        close_paren = index(name, ')', back=.true.)
        if (open_paren > 0 .and. close_paren > open_paren) &
            name = trim(adjustl(name(open_paren + 1:close_paren - 1)))
    end function derived_name

    subroutine find_module_type(arena, type_name, type_index, module_index)
        type(ast_arena_t), intent(in) :: arena
        character(len=*), intent(in) :: type_name
        integer, intent(out) :: type_index, module_index
        integer :: m, k

        type_index = 0
        module_index = 0
        do m = 1, arena%size
            if (.not. arena%has_node_at(m)) cycle
            select type (module => arena%entries(m)%node)
            type is (module_node)
                if (.not. allocated(module%declaration_indices)) cycle
                do k = 1, size(module%declaration_indices)
                    if (.not. arena%has_node_at(module%declaration_indices(k))) cycle
                    select type (dt => &
                                 arena%entries(module%declaration_indices(k))%node)
                    type is (derived_type_node)
                        if (to_lower(trim(dt%name)) == type_name) then
                            type_index = module%declaration_indices(k)
                            module_index = m
                            return
                        end if
                    end select
                end do
            end select
        end do
    end subroutine find_module_type

    logical function binding_is_private(arena, type_index, name) result(is_private)
        type(ast_arena_t), intent(in) :: arena
        integer, intent(in) :: type_index
        character(len=*), intent(in) :: name
        integer :: k

        is_private = .false.
        select type (dt => arena%entries(type_index)%node)
        type is (derived_type_node)
            if (.not. allocated(dt%binding_indices)) return
            do k = 1, size(dt%binding_indices)
                if (.not. arena%has_node_at(dt%binding_indices(k))) cycle
                select type (b => arena%entries(dt%binding_indices(k))%node)
                type is (type_binding_node)
                    if (.not. allocated(b%binding_name)) cycle
                    if (to_lower(trim(b%binding_name)) /= to_lower(trim(name))) cycle
                    if (.not. allocated(b%accessibility)) return
                    is_private = to_lower(trim(b%accessibility)) == 'private'
                    return
                end select
            end do
        end select
    end function binding_is_private

    logical function inside_node(arena, node_index, ancestor) result(inside)
        type(ast_arena_t), intent(in) :: arena
        integer, intent(in) :: node_index, ancestor
        integer :: current, steps

        inside = .false.
        current = node_index
        steps = 0
        do while (current > 0 .and. steps < arena%size)
            if (current == ancestor) then
                inside = .true.
                return
            end if
            current = arena%entries(current)%parent_index
            steps = steps + 1
        end do
    end function inside_node

end module semantic_private_binding_checker
