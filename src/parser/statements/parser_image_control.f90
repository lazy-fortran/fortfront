module parser_image_control_module
    ! SYNC, LOCK/UNLOCK, EVENT, FORM TEAM, FAIL IMAGE and NOTIFY WAIT
    ! statements (Fortran 2023 11.7).
    use lexer_core, only: token_t, TK_EOF, TK_IDENTIFIER, TK_KEYWORD, &
                          TK_OPERATOR, TK_NEWLINE, TK_COMMENT, TK_WHITESPACE, to_lower
    use parser_state_module, only: parser_state_t
    use parser_expressions_module, only: parse_logical_eqv
    use ast_arena_modern, only: ast_arena_t, link_children_to_parent
    use ast_nodes_parallel, only: image_control_node, image_control_children
    use uid_generator, only: generate_uid
    implicit none
    private

    public :: image_control_statement_keyword, parse_image_control_statement

contains

    ! The statement keyword sequence when the tokens at the parser position
    ! start an image control statement, "" otherwise. None of the keywords is
    ! reserved, so a top-level '=' or '=>' makes the statement an assignment.
    function image_control_statement_keyword(parser) result(statement)
        type(parser_state_t), intent(in) :: parser
        character(len=:), allocatable :: statement
        integer :: first, second
        character(len=:), allocatable :: word1, word2

        statement = ""
        first = next_significant(parser, parser%current_token)
        if (first == 0) return
        if (.not. is_word(parser%tokens(first))) return
        if (statement_has_top_level_assignment(parser, first)) return
        word1 = to_lower(trim(parser%tokens(first)%text))
        second = next_significant(parser, first + 1)
        word2 = ""
        if (second > 0) then
            if (is_word(parser%tokens(second))) &
                word2 = to_lower(trim(parser%tokens(second)%text))
        end if

        select case (word1)
        case ("sync")
            select case (word2)
            case ("all", "images", "memory", "team")
                statement = word1//" "//word2
            end select
        case ("event")
            if (word2 == "post" .or. word2 == "wait") statement = word1//" "//word2
        case ("form")
            if (word2 == "team") statement = word1//" "//word2
        case ("fail")
            if (word2 == "image") statement = word1//" "//word2
        case ("notify")
            if (word2 == "wait") statement = word1//" "//word2
        case ("lock", "unlock")
            if (second > 0) then
                if (is_operator(parser%tokens(second), "(")) statement = word1
            end if
        end select
    end function image_control_statement_keyword

    function parse_image_control_statement(parser, arena) result(stmt_index)
        type(parser_state_t), intent(inout) :: parser
        type(ast_arena_t), intent(inout) :: arena
        integer :: stmt_index
        type(image_control_node) :: node
        type(token_t) :: token
        integer :: words, i

        stmt_index = 0
        node%statement = image_control_statement_keyword(parser)
        if (len(node%statement) == 0) return
        node%uid = generate_uid()
        token = parser%peek()
        node%line = token%line
        node%column = token%column
        words = 1
        if (index(node%statement, " ") > 0) words = 2
        do i = 1, words
            call skip_trivia(parser)
            token = parser%consume()
        end do

        select case (node%statement)
        case ("sync all", "sync memory")
            if (accept_operator(parser, "(")) then
                if (.not. parse_specifiers(parser, arena, node, &
                                           first_is_operand=.false.)) return
            end if
        case ("fail image")
            continue
        case ("form team")
            if (.not. expect_operator(parser, "(")) return
            node%operand_index = parse_logical_eqv(parser, arena)
            if (node%operand_index <= 0) return
            if (.not. expect_operator(parser, ",")) return
            node%team_variable_index = parse_logical_eqv(parser, arena)
            if (node%team_variable_index <= 0) return
            if (accept_operator(parser, ",")) then
                if (.not. parse_specifiers(parser, arena, node, &
                                           first_is_operand=.false.)) return
            else if (.not. expect_operator(parser, ")")) then
                return
            end if
        case ("sync images")
            if (.not. expect_operator(parser, "(")) return
            call skip_trivia(parser)
            token = parser%peek()
            if (is_operator(token, "*")) then
                token = parser%consume()
                node%all_images = .true.
                if (accept_operator(parser, ",")) then
                    if (.not. parse_specifiers(parser, arena, node, &
                                               first_is_operand=.false.)) return
                else if (.not. expect_operator(parser, ")")) then
                    return
                end if
            else
                if (.not. parse_specifiers(parser, arena, node, &
                                           first_is_operand=.true.)) return
            end if
        case default
            if (.not. expect_operator(parser, "(")) return
            if (.not. parse_specifiers(parser, arena, node, &
                                       first_is_operand=.true.)) return
        end select

        if (needs_operand(node%statement) .and. node%operand_index == 0 .and. &
            .not. node%all_images) then
            call parser%error_at_token(to_upper_words(node%statement)// &
                                       " statement requires an operand", token)
            return
        end if
        call skip_trivia(parser)
        token = parser%peek()
        if (.not. at_statement_end(token)) then
            call parser%error_at_token("Syntax error: unexpected token after "// &
                                    to_upper_words(node%statement)//" statement", token)
            return
        end if

        call arena%push(node, "image_control_node")
        stmt_index = arena%size
        call link_children_to_parent(arena, stmt_index, &
                                     image_control_children(node))
    end function parse_image_control_statement

    ! Parses "[operand,] spec=value, ... )" after the opening parenthesis.
    logical function parse_specifiers(parser, arena, node, first_is_operand) &
        result(ok)
        type(parser_state_t), intent(inout) :: parser
        type(ast_arena_t), intent(inout) :: arena
        type(image_control_node), intent(inout) :: node
        logical, intent(in) :: first_is_operand
        type(token_t) :: token
        character(len=:), allocatable :: name
        integer :: value_index, eq_pos
        logical :: first

        ok = .false.
        first = .true.
        do
            call skip_trivia(parser)
            token = parser%peek()
            if (first .and. is_operator(token, ")") .and. &
                .not. first_is_operand) then
                token = parser%consume()
                exit
            end if
            eq_pos = next_significant(parser, parser%current_token + 1)
            name = ""
            if (is_word(token) .and. eq_pos > 0) then
                if (is_operator(parser%tokens(eq_pos), "=")) &
                    name = to_lower(trim(token%text))
            end if
            if (len(name) == 0) then
                if (.not. (first .and. first_is_operand) .or. &
                    is_operator(token, ")")) then
                   call parser%error_at_token("Expected an operand or specifier in "// &
                                    to_upper_words(node%statement)//" statement", token)
                    return
                end if
                node%operand_index = parse_logical_eqv(parser, arena)
                if (node%operand_index <= 0) return
            else
                if (.not. specifier_allowed(node%statement, name)) then
                    call parser%error_at_token("Specifier "// &
                                        to_upper_words(name)//"= is not allowed in "// &
                                    to_upper_words(node%statement)//" statement", token)
                    return
                end if
                token = parser%consume()
                call skip_trivia(parser)
                token = parser%consume()
                value_index = parse_logical_eqv(parser, arena)
                if (value_index <= 0) return
                if (.not. store_specifier(node, name, value_index)) then
                    call parser%error_at_token("Duplicate "// &
                                             to_upper_words(name)//"= specifier", token)
                    return
                end if
            end if
            first = .false.
            if (accept_operator(parser, ",")) cycle
            if (.not. expect_operator(parser, ")")) return
            exit
        end do
        ok = .true.
    end function parse_specifiers

    logical function specifier_allowed(statement, name) result(allowed)
        character(len=*), intent(in) :: statement, name

        select case (name)
        case ("stat", "errmsg")
            allowed = .true.
        case ("acquired_lock")
            allowed = statement == "lock"
        case ("until_count")
            allowed = statement == "event wait" .or. statement == "notify wait"
        case ("new_index")
            allowed = statement == "form team"
        case default
            allowed = .false.
        end select
    end function specifier_allowed

    logical function store_specifier(node, name, value_index) result(stored)
        type(image_control_node), intent(inout) :: node
        character(len=*), intent(in) :: name
        integer, intent(in) :: value_index

        stored = .false.
        select case (name)
        case ("stat")
            if (node%stat_index /= 0) return
            node%stat_index = value_index
        case ("errmsg")
            if (node%errmsg_index /= 0) return
            node%errmsg_index = value_index
        case ("acquired_lock")
            if (node%acquired_lock_index /= 0) return
            node%acquired_lock_index = value_index
        case ("until_count")
            if (node%until_count_index /= 0) return
            node%until_count_index = value_index
        case ("new_index")
            if (node%new_index_index /= 0) return
            node%new_index_index = value_index
        end select
        stored = .true.
    end function store_specifier

    logical function needs_operand(statement)
        character(len=*), intent(in) :: statement

        select case (statement)
        case ("sync images", "sync team", "lock", "unlock", "event post", &
              "event wait", "notify wait")
            needs_operand = .true.
        case default
            needs_operand = .false.
        end select
    end function needs_operand

    logical function statement_has_top_level_assignment(parser, start) &
        result(found)
        type(parser_state_t), intent(in) :: parser
        integer, intent(in) :: start
        integer :: i, depth

        found = .false.
        depth = 0
        do i = start, size(parser%tokens)
            if (at_statement_end(parser%tokens(i))) exit
            if (parser%tokens(i)%kind /= TK_OPERATOR) cycle
            select case (parser%tokens(i)%text)
            case ("(", "[", "(/")
                depth = depth + 1
            case (")", "]", "/)")
                depth = depth - 1
            case ("=", "=>")
                if (depth == 0) then
                    found = .true.
                    return
                end if
            end select
        end do
    end function statement_has_top_level_assignment

    integer function next_significant(parser, start) result(idx)
        type(parser_state_t), intent(in) :: parser
        integer, intent(in) :: start
        integer :: i

        idx = 0
        if (.not. associated(parser%tokens)) return
        do i = max(start, 1), size(parser%tokens)
            select case (parser%tokens(i)%kind)
            case (TK_WHITESPACE, TK_COMMENT)
                cycle
            case (TK_EOF, TK_NEWLINE)
                return
            case default
                idx = i
                return
            end select
        end do
    end function next_significant

    subroutine skip_trivia(parser)
        type(parser_state_t), intent(inout) :: parser
        type(token_t) :: token

        do
            token = parser%peek()
            if (token%kind /= TK_WHITESPACE .and. token%kind /= TK_COMMENT) exit
            token = parser%consume()
        end do
    end subroutine skip_trivia

    logical function accept_operator(parser, text) result(accepted)
        type(parser_state_t), intent(inout) :: parser
        character(len=*), intent(in) :: text
        type(token_t) :: token

        call skip_trivia(parser)
        token = parser%peek()
        accepted = is_operator(token, text)
        if (accepted) token = parser%consume()
    end function accept_operator

    logical function expect_operator(parser, text) result(found)
        type(parser_state_t), intent(inout) :: parser
        character(len=*), intent(in) :: text
        type(token_t) :: token

        found = accept_operator(parser, text)
        if (.not. found) then
            token = parser%peek()
            call parser%error_at_token("Expected '"//text//"'", token)
        end if
    end function expect_operator

    logical function is_operator(token, text)
        type(token_t), intent(in) :: token
        character(len=*), intent(in) :: text

        is_operator = .false.
        if (token%kind /= TK_OPERATOR) return
        if (.not. allocated(token%text)) return
        is_operator = token%text == text
    end function is_operator

    logical function is_word(token)
        type(token_t), intent(in) :: token

        is_word = token%kind == TK_IDENTIFIER .or. token%kind == TK_KEYWORD
    end function is_word

    logical function at_statement_end(token)
        type(token_t), intent(in) :: token

        at_statement_end = token%kind == TK_EOF .or. token%kind == TK_NEWLINE
        if (.not. at_statement_end) at_statement_end = is_operator(token, ";")
    end function at_statement_end

    function to_upper_words(text) result(upper)
        character(len=*), intent(in) :: text
        character(len=len(text)) :: upper
        integer :: i, code

        upper = text
        do i = 1, len(text)
            code = iachar(text(i:i))
            if (code >= iachar('a') .and. code <= iachar('z')) &
                upper(i:i) = achar(code - 32)
        end do
    end function to_upper_words

end module parser_image_control_module
