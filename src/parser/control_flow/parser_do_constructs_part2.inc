
    ! Helper function for parsing do while from do token
    recursive function parse_do_while_from_do(parser, arena, line, column, loop_label) &
        result(loop_index)
        type(parser_state_t), intent(inout) :: parser
        type(ast_arena_t), intent(inout) :: arena
        integer, intent(in) :: line, column
        character(len=*), intent(in), optional :: loop_label
        integer :: loop_index

        type(token_t) :: while_token, lparen_token, rparen_token
        integer :: condition_index
        integer, allocatable :: body_indices(:)
        type(statement_callbacks_t) :: callbacks

        call initialize_if_hooks()

        ! Consume 'while'
        while_token = parser%consume()
        if (while_token%kind /= TK_KEYWORD .or. while_token%text /= "while") then
            return
        end if

        ! Expect '('
        lparen_token = parser%consume()
        if (lparen_token%kind /= TK_OPERATOR .or. lparen_token%text /= "(") then
            return
        end if

        ! Parse condition
        condition_index = parse_logical_or(parser, arena)

        ! Expect ')'
        rparen_token = parser%consume()
        if (rparen_token%kind /= TK_OPERATOR .or. rparen_token%text /= ")") then
            return
        end if

        callbacks = build_do_body_callbacks()

        if (present(loop_label)) then
            loop_index = push_do_while(arena, condition_index, &
                                       body_indices=[integer ::], &
                                       loop_label=loop_label, line=line, column=column)
        else
            loop_index = push_do_while(arena, condition_index, &
                                       body_indices=[integer ::], &
                                       line=line, column=column)
        end if

        if (loop_index > 0) then
            call capture_trailing_comment(parser, arena, loop_index)
        end if

        ! Parse body statements until 'end' (same logic as if blocks)
        block
            integer, allocatable :: temp_body_indices(:)
            type(token_t) :: token
            integer :: stmt_start, stmt_end, j, token_count, next_index
            integer :: block_end, do_pos
            logical :: handled_block
            type(token_t), allocatable, target :: stmt_tokens(:)

            allocate (temp_body_indices(0))

            do while (.not. parser%is_at_end())
                ! The DO WHILE header is a complete line.  Consume its trailing
                ! trivia before taking the first body statement; otherwise the
                ! leading newline or indentation is handed to the one-line
                ! statement parser as if it were source code.
                parser%current_token = skip_trivia_tokens(parser%tokens, &
                                                          parser%current_token)
                if (parser%is_at_end()) exit
                token = parser%peek()
                if (token%kind == TK_OPERATOR .and. token%text == ";") then
                    parser%current_token = parser%current_token + 1
                    cycle
                end if

                if (token%kind == TK_KEYWORD .and. token%text == "end") then
                    ! Skip whitespace/newlines/comments after "end"
                    next_index = skip_trivia_tokens(parser%tokens, &
                                                    parser%current_token + 1)
                    if (next_index <= size(parser%tokens)) then
                        if (parser%tokens(next_index)%kind == TK_KEYWORD .and. &
                            parser%tokens(next_index)%text == "do") then
                            exit
                        end if
                    end if
                end if

                stmt_start = parser%current_token
                stmt_end = stmt_start

                ! A construct in a DO WHILE body must be handed to the
                ! construct parser as one token range.  Parsing only the
                ! header line creates an empty control node and leaves its
                ! body as siblings of that node.
                handled_block = .false.
                do_pos = stmt_start
                if (parser%tokens(do_pos)%kind == TK_IDENTIFIER) then
                    block_end = block_construct_start(parser%tokens, do_pos)
                    if (block_end > 0) then
                        if (to_lower(trim(parser%tokens(block_end)%text)) == &
                            "block") then
                            stmt_start = block_end
                            do_pos = block_end
                        end if
                    end if
                    ! A named DO (`name: do ...`) must also be handed over whole,
                    ! or its END DO name is matched against the enclosing loop.
                    if (do_pos == stmt_start .and. &
                        stmt_start + 2 <= size(parser%tokens)) then
                        if (parser%tokens(stmt_start + 1)%kind == TK_OPERATOR .and. &
                            parser%tokens(stmt_start + 1)%text == ":" .and. &
                            parser%tokens(stmt_start + 2)%kind == TK_KEYWORD .and. &
                            parser%tokens(stmt_start + 2)%text == "do") then
                            do_pos = stmt_start + 2
                        end if
                    end if
                end if
                if (parser%tokens(do_pos)%kind == TK_KEYWORD) then
                    select case (to_lower(parser%tokens(do_pos)%text))
                    case ("if")
                        block_end = find_matching_end_if(parser%tokens, do_pos)
                        if (block_end > do_pos) then
                            stmt_end = block_end
                            handled_block = .true.
                        end if
                    case ("do")
                        block_end = find_matching_end_do(parser%tokens, do_pos)
                        if (block_end > do_pos) then
                            stmt_end = block_end
                            handled_block = .true.
                        end if
                    case ("block")
                        block_end = extend_block_statement_end( &
                            parser%tokens, do_pos, do_pos)
                        if (block_end > do_pos) then
                            stmt_end = block_end
                            handled_block = .true.
                        end if
                    end select
                end if

                if (parser%tokens(stmt_start)%kind == TK_KEYWORD) then
                    if (parser%tokens(stmt_start)%text == "enddo" .or. &
                        parser%tokens(stmt_start)%text == "end do") then
                        parser%current_token = stmt_start
                        exit
                    else if (parser%tokens(stmt_start)%text == "end") then
                        ! Skip whitespace/newlines/comments after "end"
                        next_index = skip_trivia_tokens(parser%tokens, stmt_start + 1)
                        if (next_index <= size(parser%tokens)) then
                            if (parser%tokens(next_index)%kind == TK_KEYWORD .and. &
                                parser%tokens(next_index)%text == "do") then
                                parser%current_token = stmt_start
                                exit
                            end if
                        else
                            parser%current_token = stmt_start
                            exit
                        end if
                    end if
                end if

                if (.not. handled_block) then
                    do j = stmt_start, size(parser%tokens)
                        select case (parser%tokens(j)%kind)
                        case (TK_EOF)
                            stmt_end = j
                            exit
                        case (TK_NEWLINE)
                            if (j == stmt_start) then
                                stmt_end = j
                            else
                                stmt_end = j - 1
                            end if
                            exit
                        case (TK_OPERATOR)
                            if (j > stmt_start .and. &
                                parser%tokens(j)%text == ";") then
                                stmt_end = j - 1
                                exit
                            end if
                        end select
                        stmt_end = j
                    end do
                end if

                if (stmt_end >= stmt_start) then
                    token_count = stmt_end - stmt_start + 1
                    allocate (stmt_tokens(token_count + 1))
                    stmt_tokens(1:token_count) = parser%tokens(stmt_start:stmt_end)
                    stmt_tokens(token_count + 1)%kind = TK_EOF
                    stmt_tokens(token_count + 1)%text = ""
                    stmt_tokens(token_count + 1)%line = parser%tokens(stmt_end)%line
                    stmt_tokens(token_count + 1)%column = &
                        parser%tokens(stmt_end)%column + 1

                    block
                        integer, allocatable :: stmt_indices(:)
                        integer :: n

                        stmt_indices = parse_basic_statement_core(stmt_tokens, arena, &
                                                                  loop_index, &
                                                                  callbacks, &
                                                                  parent_parser=parser)

                        do n = 1, size(stmt_indices)
                            if (stmt_indices(n) > 0) then
                                temp_body_indices = [temp_body_indices, &
                                                     stmt_indices(n)]
                            end if
                        end do
                    end block

                    block
                        type(token_t), allocatable, target :: temp(:)
                        call move_alloc(stmt_tokens, temp)
                    end block
                end if

                parser%current_token = stmt_end + 1
            end do

            body_indices = temp_body_indices
        end block

        call consume_end_do(parser, loop_label)

        if (loop_index > 0) then
            if (allocated(arena%entries(loop_index)%node)) then
                select type (node => arena%entries(loop_index)%node)
                type is (do_while_node)
                    if (allocated(body_indices)) then
                        node%body_indices = body_indices
                    end if
                end select
                if (allocated(body_indices)) &
                    call link_children_to_parent(arena, loop_index, body_indices)
            end if
        end if

        if (allocated(body_indices)) then
            block
                integer, allocatable :: temp(:)
                call move_alloc(body_indices, temp)
            end block
        end if
    end function parse_do_while_from_do
