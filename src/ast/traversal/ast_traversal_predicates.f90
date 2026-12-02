module ast_traversal_predicates
    use ast_arena_modern, only: ast_arena_t
    use ast_nodes_conditional, only: if_node, select_case_node
    use ast_nodes_core, only: assignment_node, binary_op_node, &
        call_or_subscript_node, identifier_node, &
        literal_node, program_node
    use ast_nodes_data, only: declaration_node, derived_type_node, module_node
    use ast_nodes_io, only: print_statement_node
    use ast_nodes_loops, only: do_loop_node, do_while_node
    use ast_nodes_misc, only: interface_block_node, use_statement_node
    use ast_nodes_procedure, only: function_def_node, subroutine_call_node, &
        subroutine_def_node
    implicit none
    private

    public :: is_program_node
    public :: is_declaration_node
    public :: is_if_node
    public :: is_print_statement_node
    public :: is_derived_type_node
    public :: is_module_node

contains

    function is_program_node(arena, index) result(is_program)
        type(ast_arena_t), intent(in) :: arena
        integer, intent(in) :: index
        logical :: is_program

        is_program = .false.
        if (.not. arena%has_node_at(index)) return

        select type (n => arena%entries(index)%node)
            type is (program_node)
            is_program = .true.
        end select
    end function is_program_node

    function is_declaration_node(arena, index) result(is_declaration)
        type(ast_arena_t), intent(in) :: arena
        integer, intent(in) :: index
        logical :: is_declaration

        is_declaration = .false.
        if (.not. arena%has_node_at(index)) return

        select type (n => arena%entries(index)%node)
            type is (declaration_node)
            is_declaration = .true.
        end select
    end function is_declaration_node

    function is_if_node(arena, index) result(is_if)
        type(ast_arena_t), intent(in) :: arena
        integer, intent(in) :: index
        logical :: is_if

        is_if = .false.
        if (.not. arena%has_node_at(index)) return

        select type (n => arena%entries(index)%node)
            type is (if_node)
            is_if = .true.
        end select
    end function is_if_node

    function is_print_statement_node(arena, index) result(is_print_statement)
        type(ast_arena_t), intent(in) :: arena
        integer, intent(in) :: index
        logical :: is_print_statement

        is_print_statement = .false.
        if (.not. arena%has_node_at(index)) return

        select type (n => arena%entries(index)%node)
            type is (print_statement_node)
            is_print_statement = .true.
        end select
    end function is_print_statement_node

    function is_derived_type_node(arena, index) result(is_derived_type)
        type(ast_arena_t), intent(in) :: arena
        integer, intent(in) :: index
        logical :: is_derived_type

        is_derived_type = .false.
        if (.not. arena%has_node_at(index)) return

        select type (n => arena%entries(index)%node)
            type is (derived_type_node)
            is_derived_type = .true.
        end select
    end function is_derived_type_node

    function is_module_node(arena, index) result(is_module)
        type(ast_arena_t), intent(in) :: arena
        integer, intent(in) :: index
        logical :: is_module

        is_module = .false.
        if (.not. arena%has_node_at(index)) return

        select type (n => arena%entries(index)%node)
            type is (module_node)
            is_module = .true.
        end select
    end function is_module_node

end module ast_traversal_predicates
