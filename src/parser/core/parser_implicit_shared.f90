module parser_implicit_shared_module
    use lexer_core, only: token_t, TK_KEYWORD, TK_IDENTIFIER, TK_OPERATOR, &
        TK_WHITESPACE, TK_COMMENT, TK_NEWLINE
    use parser_state_module, only: parser_state_t
    use ast_arena_modern, only: ast_arena_t
    use ast_factory_statements, only: push_implicit_statement
    implicit none
    private

    public :: parse_none_spec_list

contains

    subroutine parse_none_spec_list(parser, none_spec)
        type(parser_state_t), intent(inout) :: parser
        character(len=:), allocatable, intent(out) :: none_spec
        type(token_t) :: token
        logical :: done

        done = .false.
        do while (.not. done)
            token = parser%peek()
            select case (token%kind)
            case (TK_OPERATOR)
                if (token%text == ")") then
                    token = parser%consume()
                    exit
                else if (token%text == ",") then
                    token = parser%consume()
                else
                    token = parser%consume()
                end if
            case (TK_KEYWORD, TK_IDENTIFIER)
                if (.not. allocated(none_spec)) then
                    none_spec = trim(token%text)
                else
                    none_spec = trim(none_spec) // ", " // trim(token%text)
                end if
                token = parser%consume()
            case (TK_WHITESPACE, TK_COMMENT, TK_NEWLINE)
                token = parser%consume()
            case default
                exit
            end select
        end do
    end subroutine parse_none_spec_list

end module parser_implicit_shared_module
