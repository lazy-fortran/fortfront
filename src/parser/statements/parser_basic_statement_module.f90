module parser_basic_statement_module
    ! Parser module for basic statement parsing and utilities
    use lexer_core, only: token_t, TK_EOF, TK_KEYWORD, TK_IDENTIFIER, TK_OPERATOR, TK_NEWLINE, &
        TK_COMMENT, TK_WHITESPACE, to_lower
    use parser_state_module, only: parser_state_t
    use parser_expressions_module, only: parse_range
    use parser_statement_core_module, only: parse_basic_statement_core, &
        statement_callbacks_t, &
        null_statement_callbacks, &
        find_statement_end, &
        extend_if_statement_end, extend_do_statement_end, &
        extend_block_statement_end
    use parser_block_statement_utils_module, only: block_construct_start, &
        locate_block_statement_end
    use parser_directive_nodes_module, only: push_body_directive
    use ast_arena_modern, only: ast_arena_t
    implicit none
    private

    public :: parse_basic_statement_multi, parse_statement_body

    interface
        recursive function parse_block_construct_bridge(parser, arena) &
                result(block_index)
            import :: parser_state_t, ast_arena_t
            type(parser_state_t), intent(inout) :: parser
            type(ast_arena_t), intent(inout) :: arena
            integer :: block_index
        end function parse_block_construct_bridge
        recursive function parse_associate_construct_bridge(parser, arena) &
                result(node_index)
            import :: parser_state_t, ast_arena_t
            type(parser_state_t), intent(inout) :: parser
            type(ast_arena_t), intent(inout) :: arena
            integer :: node_index
        end function parse_associate_construct_bridge
        recursive function parse_where_construct_bridge(parser, arena) &
                result(node_index)
            import :: parser_state_t, ast_arena_t
            type(parser_state_t), intent(inout) :: parser
            type(ast_arena_t), intent(inout) :: arena
            integer :: node_index
        end function parse_where_construct_bridge
    end interface

contains

    ! Parse basic statement with support for multi-variable declarations
    recursive function parse_basic_statement_multi(tokens, arena, parent_index, &
                                                   callbacks, &
            consumed_count, parent_parser) result(stmt_indices)
        type(token_t), intent(in) :: tokens(:)
        type(ast_arena_t), intent(inout) :: arena
        integer, intent(in), optional :: parent_index
        type(statement_callbacks_t), intent(in), optional :: callbacks
        integer, intent(out), optional :: consumed_count
        type(parser_state_t), intent(in), optional :: parent_parser
        integer, allocatable :: stmt_indices(:)
        type(statement_callbacks_t) :: local_callbacks

        if (present(callbacks)) then
            local_callbacks = callbacks
        else
            local_callbacks = null_statement_callbacks()
        end if

        if (present(parent_index)) then
            if (present(consumed_count)) then
                stmt_indices = parse_basic_statement_core( &
                    tokens, arena, parent_index=parent_index, &
                    callbacks=local_callbacks, &
                    consumed_count=consumed_count, parent_parser=parent_parser)
            else
                stmt_indices = parse_basic_statement_core( &
                    tokens, arena, parent_index=parent_index, &
                    callbacks=local_callbacks, parent_parser=parent_parser)
            end if
        else
            if (present(consumed_count)) then
                stmt_indices = parse_basic_statement_core( &
                    tokens, arena, callbacks=local_callbacks, &
                    consumed_count=consumed_count, parent_parser=parent_parser)
            else
                stmt_indices = parse_basic_statement_core(tokens, arena, &
                    callbacks=local_callbacks, parent_parser=parent_parser)
            end if
        end if
    end function parse_basic_statement_multi

    ! Unified function for parsing statement bodies (used by if blocks, &
    ! do while loops, etc.)
    recursive function parse_statement_body(parser, arena, end_keywords, callbacks, &
            parent_index) result(body_indices)
        type(parser_state_t), intent(inout) :: parser
        type(ast_arena_t), intent(inout) :: arena
        character(len=*), intent(in) :: end_keywords(:)
        type(statement_callbacks_t), intent(in), optional :: callbacks
        integer, intent(in), optional :: parent_index
        integer, allocatable :: body_indices(:)

        type(token_t), allocatable, target :: stmt_tokens(:)
        type(token_t) :: token
        integer :: stmt_start, stmt_end
        type(statement_callbacks_t) :: local_callbacks
        logical :: has_meaningful
        integer :: nested_block_index
        integer :: construct_start
        integer :: direct_block_index
        integer :: stmt_count

        allocate (body_indices(0))
        stmt_count = 0

        if (present(callbacks)) then
            local_callbacks = callbacks
        else
            local_callbacks = null_statement_callbacks()
        end if

        block
            integer :: safety_counter
            safety_counter = 0
            do while (.not. parser%is_at_end() .and. safety_counter < 10000)
                safety_counter = safety_counter + 1
                call keep_directives(parser, arena, body_indices)
                call skip_nonstatements(parser)
                if (parser%is_at_end()) exit

                token = parser%peek()
                if (check_end_keyword_match(token, parser, end_keywords)) exit

                nested_block_index = parse_nested_block(parser, arena, &
                    local_callbacks)
                if (nested_block_index <= 0) nested_block_index = &
                    parse_nested_construct(parser, arena, local_callbacks)
                if (nested_block_index > 0) then
                    body_indices = [body_indices, nested_block_index]
                    stmt_count = stmt_count + 1
                    cycle
                end if

                stmt_start = parser%current_token
                if (parser%tokens(stmt_start)%kind == TK_IDENTIFIER) then
                    construct_start = block_construct_start(parser%tokens, &
                        stmt_start)
                    if (construct_start > 0) then
                        if (to_lower(trim(parser%tokens(construct_start)%text)) == &
                            "block") then
                            parser%current_token = construct_start
                            direct_block_index = parse_block_construct_bridge( &
                                parser, arena)
                            if (direct_block_index > 0) then
                                body_indices = [body_indices, direct_block_index]
                                stmt_count = stmt_count + 1
                                cycle
                            end if
                            stmt_start = construct_start
                        end if
                    end if
                end if
                stmt_end = find_statement_end(parser%tokens, stmt_start)
                ! Hand a whole construct over, not just its header. This body
                ! parser serves case arms and other block bodies, and an `if`
                ! or `do` inside one was sliced at its first line, leaving the
                ! body and the closing `end if` to be parsed as loose
                ! statements. The parser then desynchronised and eventually
                ! transferred to a bogus address - a segfault under gfortran
                ! 13.3, silent corruption elsewhere.
                if (parser%tokens(stmt_start)%kind == TK_KEYWORD) then
                    select case (to_lower(trim(parser%tokens(stmt_start)%text)))
                    case ("if")
                        stmt_end = extend_if_statement_end(parser%tokens, &
                            stmt_start, stmt_end)
                    case ("do")
                        stmt_end = extend_do_statement_end(parser%tokens, &
                            stmt_start, stmt_end)
                    case ("block")
                        stmt_end = extend_block_statement_end(parser%tokens, &
                            stmt_start, stmt_end)
                    case ("associate", "select", "where", "forall")
                        if (block_construct_start(parser%tokens, stmt_start) == &
                            stmt_start) stmt_end = max(stmt_end, &
                            locate_block_statement_end(parser%tokens, stmt_start, &
                            to_lower(trim(parser%tokens(stmt_start)%text))))
                    end select
                end if
                if (stmt_end < stmt_start) stmt_end = stmt_start

                has_meaningful = has_meaningful_tokens(parser%tokens, stmt_start, &
                    stmt_end)
                if (.not. has_meaningful) then
                    call advance_past_empty_statement(parser, stmt_start, stmt_end)
                    cycle
                end if

                call extract_statement_tokens(parser%tokens, stmt_start, stmt_end, &
                    stmt_tokens)
                call parse_and_add_statement(stmt_tokens, arena, parent_index, &
                    local_callbacks, body_indices, &
                    stmt_count, parser)
                call release_statement_tokens(stmt_tokens)

                parser%current_token = next_statement_start(parser%tokens, stmt_end)
            end do
        end block
    end function parse_statement_body

    recursive integer function parse_nested_block(parser, arena, callbacks) &
            result(block_index)
        type(parser_state_t), intent(inout) :: parser
        type(ast_arena_t), intent(inout) :: arena
        type(statement_callbacks_t), intent(in) :: callbacks
        type(token_t) :: token

        block_index = 0
        token = parser%peek()
        if (token%kind /= TK_KEYWORD) return
        if (token%text /= 'block') return
        if (.not. associated(callbacks%parse_block)) return
        block_index = callbacks%parse_block(parser, arena)
    end function parse_nested_block

    recursive integer function parse_nested_construct(parser, arena, callbacks) &
            result(construct_index)
        !! ASSOCIATE and WHERE constructs parse against the body's own token
        !! stream, so their statements stay inside them.
        type(parser_state_t), intent(inout) :: parser
        type(ast_arena_t), intent(inout) :: arena
        type(statement_callbacks_t), intent(in) :: callbacks
        type(token_t) :: token

        construct_index = 0
        token = parser%peek()
        if (token%kind /= TK_KEYWORD) return
        if (block_construct_start(parser%tokens, parser%current_token) /= &
            parser%current_token) return
        select case (to_lower(trim(token%text)))
        case ("associate")
            if (associated(callbacks%parse_associate)) then
                construct_index = callbacks%parse_associate(parser, arena)
            else
                construct_index = parse_associate_construct_bridge(parser, arena)
            end if
        case ("where")
            if (associated(callbacks%parse_where)) then
                construct_index = callbacks%parse_where(parser, arena)
            else
                construct_index = parse_where_construct_bridge(parser, arena)
            end if
        end select
    end function parse_nested_construct

    subroutine keep_directives(parser, arena, body_indices)
        !! OpenMP and OpenACC directives between the statements of a body.
        type(parser_state_t), intent(inout) :: parser
        type(ast_arena_t), intent(inout) :: arena
        integer, allocatable, intent(inout) :: body_indices(:)
        type(token_t) :: token
        integer :: node_index

        do while (.not. parser%is_at_end())
            token = parser%peek()
            select case (token%kind)
            case (TK_NEWLINE, TK_WHITESPACE)
                token = parser%consume()
            case (TK_COMMENT)
                node_index = push_body_directive(arena, token)
                if (node_index > 0) body_indices = [body_indices, node_index]
                token = parser%consume()
            case default
                exit
            end select
        end do
    end subroutine keep_directives

    subroutine skip_nonstatements(parser)
        type(parser_state_t), intent(inout) :: parser
        type(token_t) :: token

        if (parser%is_at_end()) return
        token = parser%peek()

        do while (.not. parser%is_at_end())
            select case (token%kind)
            case (TK_NEWLINE, TK_COMMENT, TK_WHITESPACE)
                token = parser%consume()
            case (TK_OPERATOR)
                if (token%text == ";") then
                    token = parser%consume()
                else
                    exit
                end if
            case default
                exit
            end select
            if (parser%is_at_end()) exit
            token = parser%peek()
        end do
    end subroutine skip_nonstatements

    logical function check_end_keyword_match(token, parser, end_keywords) &
            result(found_end)
        type(token_t), intent(in) :: token
        type(parser_state_t), intent(in) :: parser
        character(len=*), intent(in) :: end_keywords(:)

        integer :: j
        integer :: lookahead
        character(len=:), allocatable :: trimmed_keyword
        character(len=:), allocatable :: suffix_keyword

        found_end = .false.
        if (token%kind /= TK_KEYWORD) return

        do j = 1, size(end_keywords)
            trimmed_keyword = trim(end_keywords(j))
            if (len_trim(trimmed_keyword) == 0) cycle

            if (index(trimmed_keyword, "end ") == 1) then
                if (token%text == "end") then
                    suffix_keyword = &
                        adjustl(trimmed_keyword(4:len_trim(trimmed_keyword)))
                    if (len_trim(suffix_keyword) == 0) cycle

                    lookahead = parser%current_token + 1
                    do while (lookahead <= size(parser%tokens))
                        select case (parser%tokens(lookahead)%kind)
                        case (TK_WHITESPACE, TK_COMMENT, TK_NEWLINE)
                            lookahead = lookahead + 1
                            cycle
                        end select
                        exit
                    end do

                    if (lookahead <= size(parser%tokens)) then
                        if (parser%tokens(lookahead)%kind == TK_KEYWORD .and. &
                            parser%tokens(lookahead)%text == suffix_keyword) then
                            found_end = .true.
                            return
                        end if
                    end if
                end if
            else if (token%text == trimmed_keyword) then
                found_end = .true.
                return
            end if
        end do
    end function check_end_keyword_match

    logical function has_meaningful_tokens(tokens, stmt_start, stmt_end) &
            result(has_meaningful)
        type(token_t), intent(in) :: tokens(:)
        integer, intent(in) :: stmt_start, stmt_end
        integer :: j

        has_meaningful = .false.
        if (stmt_end < stmt_start) return

        do j = stmt_start, stmt_end
            select case (tokens(j)%kind)
            case (TK_EOF, TK_NEWLINE, TK_COMMENT, TK_WHITESPACE)
                cycle
            case default
                if (len_trim(tokens(j)%text) > 0) then
                    has_meaningful = .true.
                    return
                end if
            end select
        end do
    end function has_meaningful_tokens

    subroutine advance_past_empty_statement(parser, stmt_start, stmt_end)
        type(parser_state_t), intent(inout) :: parser
        integer, intent(in) :: stmt_start, stmt_end

        if (stmt_end < stmt_start) then
            parser%current_token = parser%current_token + 1
        else
            parser%current_token = stmt_end + 1
        end if
    end subroutine advance_past_empty_statement

    subroutine extract_statement_tokens(tokens, stmt_start, stmt_end, stmt_tokens)
        type(token_t), intent(in) :: tokens(:)
        integer, intent(in) :: stmt_start, stmt_end
        type(token_t), allocatable, intent(out), target :: stmt_tokens(:)
        integer :: token_count, first, last

        ! Clamp to what the token array actually holds. A statement that runs
        ! to the end of input can leave `stmt_end` past the last token, and
        ! reading `tokens(stmt_end)` then walks off the array - which is a
        ! silent corruption on some builds and a segfault on others rather
        ! than an error anywhere near the cause.
        first = max(1, min(stmt_start, size(tokens)))
        last = max(first, min(stmt_end, size(tokens)))
        token_count = last - first + 1
        allocate (stmt_tokens(token_count + 1))
        stmt_tokens(1:token_count) = tokens(first:last)
        stmt_tokens(token_count + 1)%kind = TK_EOF
        stmt_tokens(token_count + 1)%text = ""
        stmt_tokens(token_count + 1)%line = tokens(last)%line
        stmt_tokens(token_count + 1)%column = tokens(last)%column + 1
    end subroutine extract_statement_tokens

    recursive subroutine parse_and_add_statement(stmt_tokens, arena, parent_index, &
            callbacks, body_indices, stmt_count, parent_parser)
        type(token_t), intent(in) :: stmt_tokens(:)
        type(ast_arena_t), intent(inout) :: arena
        integer, intent(in), optional :: parent_index
        type(statement_callbacks_t), intent(in) :: callbacks
        integer, allocatable, intent(inout) :: body_indices(:)
        integer, intent(inout) :: stmt_count
        type(parser_state_t), intent(in) :: parent_parser

        integer, allocatable :: stmt_indices(:)
        integer :: k

        if (present(parent_index)) then
            stmt_indices = parse_basic_statement_multi(stmt_tokens, arena, &
                parent_index, callbacks, parent_parser=parent_parser)
        else
            stmt_indices = parse_basic_statement_multi(stmt_tokens, arena, &
                callbacks=callbacks, parent_parser=parent_parser)
        end if

        do k = 1, size(stmt_indices)
            if (stmt_indices(k) > 0) then
                body_indices = [body_indices, stmt_indices(k)]
                stmt_count = stmt_count + 1
            end if
        end do
    end subroutine parse_and_add_statement

    subroutine release_statement_tokens(stmt_tokens)
        type(token_t), allocatable, intent(inout), target :: stmt_tokens(:)
        type(token_t), allocatable, target :: temp(:)

        call move_alloc(stmt_tokens, temp)
    end subroutine release_statement_tokens

    integer function next_statement_start(tokens, stmt_end) result(next_index)
        type(token_t), intent(in) :: tokens(:)
        integer, intent(in) :: stmt_end

        next_index = stmt_end + 1
        if (next_index <= size(tokens)) then
            if (tokens(next_index)%kind == TK_OPERATOR .and. &
                tokens(next_index)%text == ";") then
                next_index = next_index + 1
            end if
        end if
    end function next_statement_start

end module parser_basic_statement_module
