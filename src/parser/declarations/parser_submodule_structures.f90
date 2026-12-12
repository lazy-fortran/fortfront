module parser_submodule_structures_module
    ! Submodule structure parsing for Fortran 2008 submodule definitions
    ! ISO/IEC 1539-1:2008 Section 11.2
    use lexer_core, only: token_t, TK_EOF, TK_IDENTIFIER, &
        TK_OPERATOR, TK_KEYWORD, TK_NEWLINE, TK_COMMENT, &
        TK_WHITESPACE, to_lower
    use parser_state_module, only: parser_state_t
    use ast_arena_modern, only: ast_arena_t
    use ast_factory_procedures, only: push_submodule_structured
    use parser_prefix_buffer_module, only: parser_prefix_buffer_t
    use parser_module_structures_module, only: parse_module_body
    implicit none
    private

    public :: parse_submodule

contains

    function parse_parent_identifier(parser) result(parent_id)
        type(parser_state_t), intent(inout) :: parser
        character(len=:), allocatable :: parent_id
        type(token_t) :: token

        parent_id = ""

        token = parser%peek()
        if (token%kind /= TK_OPERATOR .or. token%text /= "(") return
        token = parser%consume()

        do while (.not. parser%is_at_end())
            token = parser%peek()

            if (token%kind == TK_OPERATOR .and. token%text == ")") then
                token = parser%consume()
                exit
            end if

            if (token%kind == TK_IDENTIFIER .or. token%kind == TK_KEYWORD) then
                if (len(parent_id) > 0) then
                    parent_id = parent_id//token%text
                else
                    parent_id = token%text
                end if
                token = parser%consume()
            else if (token%kind == TK_OPERATOR .and. token%text == ":") then
                parent_id = parent_id//":"
                token = parser%consume()
            else
                token = parser%consume()
            end if
        end do
    end function parse_parent_identifier

    recursive function parse_submodule(parser, arena) result(submod_index)
        type(parser_state_t), intent(inout) :: parser
        type(ast_arena_t), intent(inout) :: arena
        integer :: submod_index
        type(parser_prefix_buffer_t) :: prefix_buffer
        type(token_t) :: token
        character(len=:), allocatable :: submod_name
        character(len=:), allocatable :: parent_id
        integer :: line, column
        integer, allocatable :: declaration_indices(:), procedure_indices(:)
        logical :: has_contains, in_contains_section

        token = parser%consume()
        line = token%line
        column = token%column

        parent_id = parse_parent_identifier(parser)

        token = parser%peek()
        ! Fortran has no reserved words: a submodule may be called allocatable.
        if (token%kind == TK_IDENTIFIER .or. &
            (token%kind == TK_KEYWORD .and. token%line == line)) then
            token = parser%consume()
            submod_name = token%text
        else
            submod_name = "unnamed_submodule"
        end if

        allocate (declaration_indices(0))
        allocate (procedure_indices(0))
        has_contains = .false.
        in_contains_section = .false.

        call parse_module_body(parser, arena, prefix_buffer, &
            has_contains, in_contains_section, &
            declaration_indices, procedure_indices, &
            compact_end_keyword="endsubmodule", &
            paired_end_keyword="submodule")

        submod_index = push_submodule_structured(arena, submod_name, &
            parent_id, &
            declaration_indices, &
            procedure_indices, has_contains, &
            line, column)
    end function parse_submodule

end module parser_submodule_structures_module
