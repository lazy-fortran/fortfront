module parser_assignment_module
    use lexer_core, only: token_t, TK_OPERATOR, TK_EOF, &
        TK_STRING, &
        TK_KEYWORD, TK_NEWLINE
    use parser_state_module, only: parser_state_t, create_parser_state, skip_simple_statements, skip_to_statement_end, at_statement_start
    use parser_expressions_module, only: parse_range, parse_logical_eqv
    use parser_utilities, only: peek_next_nontrivial_token
    use ast_arena_modern, only: ast_arena_t
    use ast_factory_statements, only: push_continue
    use ast_factory_core, only: push_assignment, push_complex_literal, &
        push_identifier, &
        push_literal, push_pointer_assignment
    use parser_assignment_shared_module, only: parse_multi_variable_assignment_core
    implicit none
    private

    public :: parse_assignment_statement

contains

    subroutine parse_assignment_statement(parser, arena, stmt_index, extra_indices)
        type(parser_state_t), intent(inout) :: parser
        type(ast_arena_t), intent(inout) :: arena
        integer, intent(out) :: stmt_index
        integer, allocatable, intent(inout), optional :: extra_indices(:)
        type(token_t) :: id_token, op_token
        type(token_t) :: target_start_token
        integer :: target_index, value_index
        character(len=:), allocatable :: assignment_op
        logical :: is_multi_assignment

        stmt_index = 0
        if (skip_simple_statements .and. at_statement_start(parser)) then
            ! A CONTINUE stands in: constructs such as a one-line IF need
            ! a statement node for their action.
            id_token = parser%peek()
            call skip_to_statement_end(parser)
           stmt_index = push_continue(arena, line=id_token%line, column=id_token%column)
            return
        end if

        is_multi_assignment = is_multi_var_assignment(parser)

        if (is_multi_assignment) then
            call parse_multi_variable_assignment(parser, arena, stmt_index, &
                extra_indices)
        else
            id_token = parser%consume()
            op_token = parser%peek()

            if (allocated(assignment_op)) then
                block
                    character(len=:), allocatable :: temp
                    call move_alloc(assignment_op, temp)
                end block
            end if

            if (op_token%kind == TK_OPERATOR) then
                select case (op_token%text)
                case ("=")
                    op_token = parser%consume()
                    target_index = push_identifier(arena, id_token%text, &
                        id_token%line, &
                        id_token%column)
                    ! Use parse_logical_eqv to exclude = operator (prevents chained
                    ! assignment like a = b = c which is not valid Fortran)
                    value_index = parse_logical_eqv(parser, arena)
                    if (value_index > 0) then
                        stmt_index = push_assignment(arena, target_index, &
                            value_index, &
                            id_token%line, id_token%column)
                    end if
                case (":=")
                    ! Walrus declaration-with-inference (LFortran extension):
                    ! name := expr declares name and infers its type from expr.
                    op_token = parser%consume()
                    target_index = push_identifier(arena, id_token%text, &
                        id_token%line, &
                        id_token%column)
                    value_index = parse_logical_eqv(parser, arena)
                    if (value_index > 0) then
                        stmt_index = push_assignment(arena, target_index, &
                            value_index, &
                            id_token%line, id_token%column, &
                            is_walrus=.true.)
                    end if
                case ("=>")
                    op_token = parser%consume()
                    target_index = push_identifier(arena, id_token%text, &
                        id_token%line, &
                        id_token%column)
                    target_start_token = peek_next_nontrivial_token(parser)
                    ! Use parse_logical_eqv to exclude = operator (prevents chained
                    ! pointer assignment)
                    value_index = parse_logical_eqv(parser, arena)
                    if (value_index > 0) then
                        if (target_start_token%kind == TK_OPERATOR .and. &
                            trim(target_start_token%text) == "(") then
                            call parser%error_at_token( &
                                'Pointer assignment target must be a designator', &
                                target_start_token)
                        else
                            stmt_index = push_pointer_assignment(arena, target_index, &
                                value_index, &
                                id_token%line, &
                                id_token%column)
                        end if
                    end if
                case ("(", "[", "%", ".")
                    block
                        integer :: start_pos, pos, paren_depth, left_end, lhs_len
                        type(token_t), allocatable, target :: lhs_tokens(:)
                        type(parser_state_t) :: lhs_parser

                        start_pos = parser%current_token - 1
                        paren_depth = 0
                        left_end = start_pos
                        do pos = parser%current_token, size(parser%tokens)
                            if (parser%tokens(pos)%kind == TK_EOF) exit
                            select case (parser%tokens(pos)%text)
                            case ("(", "[")
                                paren_depth = paren_depth + 1
                            case (")", "]")
                                if (paren_depth > 0) paren_depth = paren_depth - 1
                            case ("=", "=>")
                                if (paren_depth == 0) then
                                    left_end = pos - 1
                                    exit
                                end if
                            end select
                            left_end = pos
                        end do

                        lhs_len = (left_end - start_pos + 1) + 1
                        allocate (lhs_tokens(lhs_len))
                        lhs_tokens(1) = id_token
                        if (left_end >= parser%current_token) then
                            lhs_tokens(2:1 + (left_end - parser%current_token + 1)) = &
                                parser%tokens(parser%current_token:left_end)
                        end if
                        lhs_tokens(lhs_len)%kind = TK_EOF
                        lhs_tokens(lhs_len)%text = ""
                        lhs_tokens(lhs_len)%line = id_token%line
                        lhs_tokens(lhs_len)%column = id_token%column

                        lhs_parser = create_parser_state(lhs_tokens)
                        if (associated(parser%diagnostic_sink)) then
                            lhs_parser%diagnostic_sink => parser%diagnostic_sink
                        end if
                        target_index = parse_range(lhs_parser, arena)
                        call parser%absorb_errors(lhs_parser)
                        ! Resume at the assignment operator, not at a keyword
                        ! "=" inside the target such as x[1, stat=s].
                        parser%current_token = left_end + 1
                    end block

                    do while (.not. parser%is_at_end())
                        op_token = parser%peek()
                        if (op_token%kind == TK_OPERATOR .and. &
                            (op_token%text == "=" .or. op_token%text == "=>")) then
                            op_token = parser%consume()
                            assignment_op = op_token%text
                            exit
                        else
                            op_token = parser%consume()
                        end if
                    end do

                    target_start_token = peek_next_nontrivial_token(parser)

                    ! Use parse_logical_eqv to exclude = operator (prevents chained
                    ! assignment in array/derived type assignments)
                    value_index = parse_logical_eqv(parser, arena)
                    if (value_index > 0 .and. target_index > 0) then
                        if (.not. allocated(assignment_op)) assignment_op = "="
                        if (assignment_op == "=>") then
                            if (target_start_token%kind == TK_OPERATOR .and. &
                                trim(target_start_token%text) == "(") then
                                call parser%error_at_token( &
                                    'Pointer assignment target must be a designator', &
                                    target_start_token)
                            else
                                stmt_index = push_pointer_assignment(arena, target_index, &
                                    value_index, &
                                    id_token%line, &
                                    id_token%column)
                            end if
                        else
                            stmt_index = push_assignment(arena, target_index, &
                                value_index, &
                                id_token%line, &
                                id_token%column, &
                                operator_text=assignment_op)
                        end if
                    end if
                end select
            end if
        end if
    end subroutine parse_assignment_statement

    logical function is_multi_var_assignment(parser)
        type(parser_state_t), intent(in) :: parser
        integer :: pos
        logical :: saw_equals

        is_multi_var_assignment = .false.
        saw_equals = .false.

        do pos = parser%current_token, size(parser%tokens)
            select case (parser%tokens(pos)%kind)
            case (TK_OPERATOR)
                if (parser%tokens(pos)%text == "=") then
                    saw_equals = .true.
                    exit
                else if (parser%tokens(pos)%text == "=>") then
                    ! Pointer assignment, not multi-var assignment
                    return
                end if
            case default
                cycle
            end select
        end do

        if (.not. saw_equals) return

        pos = parser%current_token
        block
            integer :: paren_depth
            character(len=:), allocatable :: text
            paren_depth = 0

            do while (pos < size(parser%tokens))
                if (parser%tokens(pos)%kind == TK_OPERATOR) then
                    text = parser%tokens(pos)%text
                    select case (text)
                    case ("(", "[")
                        paren_depth = paren_depth + 1
                    case (")", "]")
                        if (paren_depth > 0) paren_depth = paren_depth - 1
                    case (",")
                        if (paren_depth == 0) then
                            is_multi_var_assignment = .true.
                            return
                        end if
                    case ("=")
                        if (paren_depth == 0) exit
                    end select
                end if
                pos = pos + 1
            end do
        end block
    end function is_multi_var_assignment

    subroutine parse_multi_variable_assignment(parser, arena, stmt_index, &
            extra_indices)
        type(parser_state_t), intent(inout) :: parser
        type(ast_arena_t), intent(inout) :: arena
        integer, intent(out) :: stmt_index
        integer, allocatable, intent(inout), optional :: extra_indices(:)
        integer, allocatable :: assignment_indices(:)

        call parse_multi_variable_assignment_core(parser, arena, stmt_index, &
            assignment_indices)

        if (stmt_index == 0) then
            if (allocated(assignment_indices)) then
                block
                    integer, allocatable :: temp(:)
                    call move_alloc(assignment_indices, temp)
                end block
            end if
            return
        end if

        if (allocated(assignment_indices)) then
            if (size(assignment_indices) > 1) then
                if (present(extra_indices)) then
                    if (allocated(extra_indices)) then
                        block
                            integer, allocatable :: temp(:)
                            call move_alloc(extra_indices, temp)
                        end block
                    end if
                    extra_indices = assignment_indices(2:)
                end if
            end if
        end if
    end subroutine parse_multi_variable_assignment

end module parser_assignment_module
