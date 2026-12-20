module parser_procedure_definition_bodies_module
    use, intrinsic :: iso_fortran_env, only: error_unit
    use string_utils_mod, only: to_lower
    use lexer_core, only: token_t, TK_KEYWORD, TK_IDENTIFIER, TK_NEWLINE, &
        TK_WHITESPACE, TK_OPERATOR, TK_COMMENT, TK_EOF, TK_NUMBER
    use parser_state_module, only: parser_state_t, create_parser_state, &
        reject_unconsumed_tokens
    use parser_do_constructs_module, only: parse_do_loop
    use parser_if_constructs_module, only: parse_if
    use parser_select_constructs_module, only: parse_select_case, parse_select_type, &
        parse_select_rank
    use parser_array_constructs_module, only: parse_associate, parse_block_construct, &
        parse_where_construct
    use parser_forall_module, only: parse_forall
    use parser_block_statement_utils_module, only: block_construct_start, &
        is_block_construct_keyword, &
        locate_block_statement_end, &
        locate_single_line_end
    use parser_statement_utilities_module, only: parse_statement_in_if_block, &
        parse_comment_or_directive, &
        get_stmt_util_additional_indices, &
        clear_stmt_util_additional_indices
    use parser_prefix_buffer_module, only: parser_prefix_buffer_t, &
        append_prefix_token
    use parser_procedure_shared_module, only: consume_optional_kind_spec
    use parser_interface_blocks_module, only: parse_interface_block
    use ast_nodes_misc, only: contains_node
    use ast_arena_modern, only: ast_arena_t
    implicit none
    private

    public :: parse_procedure_body
    public :: parse_interface_body
    public :: reset_nested_internal_procedure_error
    public :: has_nested_internal_procedure_error
    public :: get_nested_internal_procedure_message

    abstract interface
        function parse_function_definition_iface(parser, arena, prefix_buffer, &
                prefix_list) result(func_index)
            import :: parser_state_t, ast_arena_t, parser_prefix_buffer_t
            type(parser_state_t), intent(inout) :: parser
            type(ast_arena_t), intent(inout) :: arena
            type(parser_prefix_buffer_t), intent(inout) :: prefix_buffer
            character(len=16), intent(in), optional :: prefix_list(:)
            integer :: func_index
        end function parse_function_definition_iface

        function parse_subroutine_definition_iface(parser, arena, prefix_buffer, &
                prefix_list) &
                result(sub_index)
            import :: parser_state_t, ast_arena_t, parser_prefix_buffer_t
            type(parser_state_t), intent(inout) :: parser
            type(ast_arena_t), intent(inout) :: arena
            type(parser_prefix_buffer_t), intent(inout) :: prefix_buffer
            character(len=16), intent(in), optional :: prefix_list(:)
            integer :: sub_index
        end function parse_subroutine_definition_iface
    end interface

    logical :: nested_internal_procedure_error = .false.
    character(len=:), allocatable :: nested_internal_procedure_message

contains

    recursive subroutine parse_procedure_body(parser, arena, procedure_name, &
                                      end_keyword, body_indices, infer_recursive_flag, &
            parse_function_proc, parse_subroutine_proc)
        type(parser_state_t), intent(inout) :: parser
        type(ast_arena_t), intent(inout) :: arena
        character(len=*), intent(in) :: procedure_name
        character(len=*), intent(in) :: end_keyword
        integer, allocatable, intent(out) :: body_indices(:)
        logical, intent(inout), optional :: infer_recursive_flag
        procedure(parse_function_definition_iface), optional :: parse_function_proc
        procedure(parse_subroutine_definition_iface), optional :: parse_subroutine_proc

        type(token_t) :: token
        integer :: stmt_index

        allocate (body_indices(0))

        do while (.not. parser%is_at_end())
            token = parser%peek()

            if (check_procedure_end(parser, token, end_keyword, procedure_name)) exit

            if (token%kind == TK_NEWLINE) then
                token = parser%consume()
                cycle
            end if
            if (token%kind == TK_OPERATOR .and. token%text == ";") then
                token = parser%consume()
                cycle
            end if

            if (token%kind == TK_COMMENT) then
                stmt_index = parse_comment_or_directive(parser, arena, token)
                if (stmt_index > 0) then
                    body_indices = [body_indices, stmt_index]
                end if
                cycle
            end if

            if (handle_structural_contains(parser, arena, token, procedure_name, &
                end_keyword, body_indices, &
                parse_function_proc, &
                parse_subroutine_proc)) then
                exit
            end if

            if (handle_interface_block_in_body(parser, arena, token, body_indices)) &
                cycle

            ! Lazy fortran: detect nested internal procedures (not supported)
            if (token%kind == TK_KEYWORD .and. &
                (to_lower(token%text) == "function" .or. &
                to_lower(token%text) == "subroutine")) then
                call record_nested_internal_procedure_error(token, procedure_name)
                call skip_nested_internal_procedure(parser)
                cycle
            end if

            call parse_body_statement(parser, arena, token, procedure_name, &
                infer_recursive_flag, stmt_index)

            if (stmt_index > 0) then
                body_indices = [body_indices, stmt_index]
                block
                    integer, allocatable :: extra_indices(:)
                    extra_indices = get_stmt_util_additional_indices()
                    if (size(extra_indices) > 0) then
                        body_indices = [body_indices, extra_indices]
                    end if
                    call clear_stmt_util_additional_indices()
                end block
            end if
        end do
    end subroutine parse_procedure_body

    recursive logical function handle_structural_contains(parser, arena, token, &
            procedure_name, end_keyword, &
            body_indices, parse_function_proc, &
            parse_subroutine_proc) result(handled)
        type(parser_state_t), intent(inout) :: parser
        type(ast_arena_t), intent(inout) :: arena
        type(token_t), intent(in) :: token
        character(len=*), intent(in) :: procedure_name
        character(len=*), intent(in) :: end_keyword
        integer, allocatable, intent(inout) :: body_indices(:)
        procedure(parse_function_definition_iface), optional :: parse_function_proc
        procedure(parse_subroutine_definition_iface), optional :: parse_subroutine_proc

        integer :: lookahead_idx
        type(token_t) :: lookahead
        logical :: is_structural_contains
        character(len=:), allocatable :: op_text
        character(len=:), allocatable :: lowered
        type(token_t) :: consumed_token

        handled = .false.
        if (.not. (token%kind == TK_KEYWORD .or. token%kind == TK_IDENTIFIER)) return

        lowered = to_lower(token%text)
        if (trim(lowered) /= "contains") return

        is_structural_contains = .true.
        lookahead_idx = parser%current_token + 1

        do while (lookahead_idx <= size(parser%tokens))
            lookahead = parser%tokens(lookahead_idx)
            select case (lookahead%kind)
            case (TK_WHITESPACE)
                lookahead_idx = lookahead_idx + 1
                cycle
            case (TK_NEWLINE, TK_EOF, TK_COMMENT)
                exit
            case (TK_OPERATOR)
                op_text = trim(lookahead%text)
                select case (op_text)
                case (";")
                    exit
                case ("&")
                    is_structural_contains = .false.
                    exit
                case default
                    is_structural_contains = .false.
                    exit
                end select
            case default
                is_structural_contains = .false.
                exit
            end select
        end do

        if (.not. is_structural_contains) return

        consumed_token = parser%consume()
        call parse_contains_section(parser, arena, procedure_name, end_keyword, &
            body_indices, parse_function_proc, &
            parse_subroutine_proc)
        handled = .true.
    end function handle_structural_contains

    logical function handle_interface_block_in_body(parser, arena, token, &
            body_indices) result(handled)
        type(parser_state_t), intent(inout) :: parser
        type(ast_arena_t), intent(inout) :: arena
        type(token_t), intent(in) :: token
        integer, allocatable, intent(inout) :: body_indices(:)

        type(parser_prefix_buffer_t) :: iface_prefix_buffer
        integer :: stmt_index
        integer :: lookahead_idx
        type(token_t) :: lookahead_token
        type(token_t) :: consumed_token
        logical :: is_abstract_interface
        character(len=:), allocatable :: lowered
        character(len=:), allocatable :: lookahead_lowered

        handled = .false.
        if (token%kind /= TK_KEYWORD) return

        lowered = to_lower(trim(token%text))
        if (lowered == "interface") then
            call iface_prefix_buffer%clear()
            stmt_index = parse_interface_block(parser, arena, iface_prefix_buffer)
            if (stmt_index > 0) then
                body_indices = [body_indices, stmt_index]
            end if
            handled = .true.
            return
        end if

        if (lowered /= "abstract") return

        is_abstract_interface = .false.
        lookahead_idx = parser%current_token + 1
        do while (lookahead_idx <= size(parser%tokens))
            lookahead_token = parser%tokens(lookahead_idx)
            select case (lookahead_token%kind)
            case (TK_WHITESPACE, TK_NEWLINE, TK_COMMENT)
                lookahead_idx = lookahead_idx + 1
                cycle
            case (TK_KEYWORD, TK_IDENTIFIER)
                lookahead_lowered = to_lower(trim(lookahead_token%text))
                if (lookahead_lowered == "interface") then
                    is_abstract_interface = .true.
                end if
                exit
            case default
                exit
            end select
        end do

        if (.not. is_abstract_interface) return

        consumed_token = parser%consume()
        call iface_prefix_buffer%clear()
        stmt_index = parse_interface_block(parser, arena, iface_prefix_buffer, &
            is_abstract=.true.)
        if (stmt_index > 0) then
            body_indices = [body_indices, stmt_index]
        end if
        handled = .true.
    end function handle_interface_block_in_body

    subroutine reset_nested_internal_procedure_error()
        nested_internal_procedure_error = .false.
        if (allocated(nested_internal_procedure_message)) then
            deallocate (nested_internal_procedure_message)
        end if
    end subroutine reset_nested_internal_procedure_error

    logical function has_nested_internal_procedure_error()
        has_nested_internal_procedure_error = nested_internal_procedure_error
    end function has_nested_internal_procedure_error

    function get_nested_internal_procedure_message() result(message)
        character(len=:), allocatable :: message

        if (allocated(nested_internal_procedure_message)) then
            message = nested_internal_procedure_message
        else
            allocate (character(len=0) :: message)
        end if
    end function get_nested_internal_procedure_message

    logical function keyword_is_assigned_to(tokens) result(assigned)
        !! Whether the leading keyword is the target of an assignment.
        !!
        !! `block = registry%blocks(i)`, `block%kind = 0` and
        !! `block(:, 1) = column` all name a variable. Routing any of them into
        !! the construct parser sends it looking for an `end block` that is not
        !! there. A subscript is skipped as a balanced group before the
        !! assignment operator is looked for.
        type(token_t), intent(in) :: tokens(:)
        integer :: idx, depth

        assigned = .false.
        depth = 0
        do idx = 2, size(tokens)
            select case (tokens(idx)%kind)
            case (TK_WHITESPACE, TK_COMMENT)
                cycle
            case default
                if (tokens(idx)%kind /= TK_OPERATOR) then
                    if (depth == 0) return
                    cycle
                end if
                select case (trim(tokens(idx)%text))
                case ("(")
                    depth = depth + 1
                case (")")
                    if (depth == 0) return
                    depth = depth - 1
                case ("=", "=>", "%")
                    if (depth == 0) then
                        assigned = .true.
                        return
                    end if
                case default
                    if (depth == 0) return
                end select
            end select
        end do
    end function keyword_is_assigned_to

    subroutine record_nested_internal_procedure_error(token, procedure_name)
        type(token_t), intent(in) :: token
        character(len=*), intent(in) :: procedure_name
        character(len=32) :: line_str
        character(len=32) :: column_str
        character(len=:), allocatable :: message
        character(len=:), allocatable :: lowered_keyword

        write (line_str, '(I0)') token%line
        write (column_str, '(I0)') token%column
        lowered_keyword = to_lower(trim(token%text))

        call write_nested_procedure_error(lowered_keyword, procedure_name, &
            trim(line_str), trim(column_str))

        message = 'Nested internal procedures are not supported.' // &
            new_line('a') // 'Found "' // trim(lowered_keyword) // &
            '" inside procedure "' // trim(procedure_name) // '" at line ' // &
            trim(line_str) // ', column ' // trim(column_str) // '.' // &
            new_line('a') // 'Internal procedures cannot contain other ' // &
            'internal procedures.' // new_line('a') // 'Move the inner ' // &
            'procedure to the same contains section as the outer ' // &
            'procedure.'

        if (.not. nested_internal_procedure_error) then
            nested_internal_procedure_message = message
            nested_internal_procedure_error = .true.
        end if
    end subroutine record_nested_internal_procedure_error

    subroutine write_nested_procedure_error(keyword, procedure_name, line_str, &
            column_str)
        character(len=*), intent(in) :: keyword
        character(len=*), intent(in) :: procedure_name
        character(len=*), intent(in) :: line_str
        character(len=*), intent(in) :: column_str

        write (error_unit, '(A)') &
            'Error: Nested internal procedures are not supported.'
        write (error_unit, '(A)') '  Found "' // trim(keyword) // '" inside "' // &
            trim(procedure_name) // '" at line ' // trim(line_str) // ', column ' // &
            trim(column_str) // '.'
        write (error_unit, '(A)') &
            '  Internal procedures cannot contain other internal procedures.'
        write (error_unit, '(A)') &
            '  Move the inner procedure to the same contains section as the ' // &
            'outer procedure.'
    end subroutine write_nested_procedure_error

    subroutine skip_nested_internal_procedure(parser)
        type(parser_state_t), intent(inout) :: parser
        integer :: depth
        type(token_t) :: token
        character(len=:), allocatable :: lowered

        token = parser%consume()
        if (token%kind /= TK_KEYWORD) return

        depth = 1
        do while (depth > 0 .and. .not. parser%is_at_end())
            token = parser%consume()
            if (token%kind /= TK_KEYWORD) cycle
            lowered = to_lower(token%text)

            select case (trim(lowered))
            case ("function", "subroutine")
                depth = depth + 1
            case ("end")
                call consume_end_procedure(parser, depth)
            end select
        end do
    end subroutine skip_nested_internal_procedure

    subroutine consume_end_procedure(parser, depth)
        type(parser_state_t), intent(inout) :: parser
        integer, intent(inout) :: depth
        type(token_t) :: next_token

        if (parser%is_at_end()) return

        next_token = parser%peek()
        if (next_token%kind == TK_KEYWORD .and. &
            (to_lower(next_token%text) == "function" .or. &
            to_lower(next_token%text) == "subroutine")) then
            next_token = parser%consume()
            depth = depth - 1
            call consume_optional_identifier_token(parser)
        end if
    end subroutine consume_end_procedure

    subroutine consume_optional_identifier_token(parser)
        type(parser_state_t), intent(inout) :: parser
        type(token_t) :: token

        if (parser%is_at_end()) return

        token = parser%peek()
        if (token%kind == TK_IDENTIFIER) then
            token = parser%consume()
        end if
    end subroutine consume_optional_identifier_token

    logical function check_procedure_end(parser, first_token, end_keyword, &
            procedure_name) result(is_end)
        type(parser_state_t), intent(inout) :: parser
        type(token_t), intent(in) :: first_token
        character(len=*), intent(in) :: end_keyword
        character(len=*), intent(in) :: procedure_name
        integer :: next_idx, n_tokens
        type(token_t) :: token_local
        character(len=:), allocatable :: lowered_token
        character(len=:), allocatable :: combined_keyword

        is_end = .false.
        if (first_token%kind /= TK_KEYWORD) return

        lowered_token = to_lower(trim(first_token%text))
        combined_keyword = "end" // trim(end_keyword)

        if (lowered_token == combined_keyword) then
            token_local = parser%consume()
            call consume_optional_identifier_token(parser)
            is_end = .true.
            return
        end if

        if (lowered_token /= "end") return

        n_tokens = 0
        if (associated(parser%tokens)) n_tokens = size(parser%tokens)

        next_idx = parser%current_token + 1
        do while (next_idx <= n_tokens)
            if (parser%tokens(next_idx)%kind == TK_WHITESPACE) then
                next_idx = next_idx + 1
            else
                exit
            end if
        end do
        if (next_idx > n_tokens) then
            token_local = parser%consume()
            is_end = .true.
            return
        end if

        select case (parser%tokens(next_idx)%kind)
        case (TK_KEYWORD)
            if (to_lower(trim(parser%tokens(next_idx)%text)) == trim(end_keyword)) then
                token_local = parser%consume()
                token_local = parser%consume()
                if (.not. parser%is_at_end()) then
                    token_local = parser%peek()
                    if ((token_local%kind == TK_IDENTIFIER .or. &
                        token_local%kind == TK_KEYWORD) .and. &
                        token_local%text == procedure_name) then
                        token_local = parser%consume()
                    end if
                end if
                is_end = .true.
                return
            else
                return
            end if
        case (TK_NEWLINE, TK_COMMENT, TK_EOF)
            token_local = parser%consume()
            is_end = .true.
            return
        case default
            return
        end select
    end function check_procedure_end

    subroutine parse_body_statement(parser, arena, first_token, procedure_name, &
            infer_recursive_flag, stmt_index)
        type(parser_state_t), intent(inout) :: parser
        type(ast_arena_t), intent(inout) :: arena
        type(token_t), intent(in) :: first_token
        character(len=*), intent(in) :: procedure_name
        logical, intent(inout), optional :: infer_recursive_flag
        integer, intent(out) :: stmt_index

        type(token_t), allocatable, target :: stmt_tokens(:)
        integer :: stmt_size
        integer :: stmt_end

        call collect_statement_tokens(parser, first_token, stmt_tokens, stmt_size, &
            stmt_end)

        if (stmt_size <= 0) then
            stmt_index = 0
            return
        end if

        call maybe_mark_recursive_from_body(stmt_tokens, stmt_size, procedure_name, &
            infer_recursive_flag)

        stmt_index = parse_body_statement_tokens(stmt_tokens, stmt_size, arena, parser)

        parser%current_token = stmt_end + 1
    end subroutine parse_body_statement

    subroutine collect_statement_tokens(parser, first_token, stmt_tokens, stmt_size, &
            stmt_end)
        type(parser_state_t), intent(inout) :: parser
        type(token_t), intent(in) :: first_token
        type(token_t), allocatable, intent(out), target :: stmt_tokens(:)
        integer, intent(out) :: stmt_size
        integer, intent(out) :: stmt_end

        integer :: stmt_start
        integer :: construct_pos
        logical :: unaccounted

        ! Performance: work directly with parser%tokens instead of copying
        ! the entire token array for every statement
        stmt_start = parser%current_token
        ! A construct name ("check: if (...) then") precedes the construct
        ! keyword; the span still has to be located from the terminator of the
        ! construct, not from the end of the first line (issue #2967).
        construct_pos = block_construct_start(parser%tokens, stmt_start)
        if (construct_pos > 0) then
            stmt_end = locate_block_statement_end(parser%tokens, construct_pos, &
                parser%tokens(construct_pos)%text, unaccounted)
            ! The span scanner could not account for the tokens of this unit.
            ! The source is already known to close every construct it opens, so
            ! the span returned here is wrong and would swallow the statements
            ! that follow. Report it instead of emitting a shorter AST (#2983).
            if (unaccounted) then
                call parser%error_at_token( &
                    "internal: could not locate the end of this "// &
                    trim(to_lower(parser%tokens(construct_pos)%text))// &
                    " construct; refusing to drop the statements that follow", &
                    parser%tokens(construct_pos))
            end if
        else if (is_derived_type_definition_start(parser%tokens, stmt_start)) then
            stmt_end = locate_derived_type_statement_end(parser%tokens, stmt_start, &
                unaccounted)
        else
            stmt_end = locate_single_line_end(parser%tokens, stmt_start, &
                first_token%line)
        end if

        stmt_size = stmt_end - stmt_start + 1
        if (stmt_size <= 0) then
            allocate (stmt_tokens(0))
            return
        end if

        call copy_statement_slice(parser%tokens, stmt_start, stmt_end, first_token, &
            stmt_tokens)
    end subroutine collect_statement_tokens

    logical function is_derived_type_definition_start(tokens, start_pos) result(is_def)
        type(token_t), intent(in) :: tokens(:)
        integer, intent(in) :: start_pos
        integer :: pos
        integer :: depth
        type(token_t) :: token

        is_def = .false.
        pos = next_significant_type_token(tokens, start_pos)
        if (pos > size(tokens)) return
        if (to_lower(trim(tokens(pos)%text)) /= "type") return

        pos = next_significant_type_token(tokens, pos + 1)
        ! `type(name) :: object` is a declaration whose type specifier is
        ! parenthesized.  Only a bare `type` header can start a derived-type
        ! definition; do not let the declaration's later `::` extend its
        ! statement span through a following `end type`.
        if (pos <= size(tokens) .and. tokens(pos)%kind == TK_OPERATOR .and. &
                trim(tokens(pos)%text) == "(") return

        depth = 0
        do while (pos <= size(tokens))
            token = tokens(pos)
            if (token%kind == TK_OPERATOR) then
                select case (trim(token%text))
                case ("(")
                    depth = depth + 1
                case (")")
                    if (depth > 0) depth = depth - 1
                case ("::")
                    if (depth == 0) is_def = .true.
                    return
                end select
            else if (token%kind == TK_NEWLINE .and. depth == 0) then
                return
            end if
            pos = pos + 1
        end do
    end function is_derived_type_definition_start

    integer function locate_derived_type_statement_end(tokens, start_pos, &
            unaccounted) result(stmt_end)
        type(token_t), intent(in) :: tokens(:)
        integer, intent(in) :: start_pos
        logical, intent(out) :: unaccounted
        integer :: pos
        integer :: next_pos
        character(len=:), allocatable :: lowered

        stmt_end = start_pos
        unaccounted = .true.
        pos = start_pos + 1
        do while (pos <= size(tokens))
            if (tokens(pos)%kind == TK_KEYWORD .or. &
                    tokens(pos)%kind == TK_IDENTIFIER) then
                lowered = to_lower(trim(tokens(pos)%text))
                if (lowered == "endtype") then
                    stmt_end = include_derived_type_name(tokens, pos)
                    unaccounted = .false.
                    return
                end if
                if (lowered == "end") then
                    next_pos = next_significant_type_token(tokens, pos + 1)
                    if (next_pos <= size(tokens) .and. &
                            to_lower(trim(tokens(next_pos)%text)) == "type") then
                        stmt_end = include_derived_type_name(tokens, next_pos)
                        unaccounted = .false.
                        return
                    end if
                end if
            end if
            pos = pos + 1
        end do
        stmt_end = size(tokens)
    end function locate_derived_type_statement_end

    integer function include_derived_type_name(tokens, end_pos) result(last_pos)
        type(token_t), intent(in) :: tokens(:)
        integer, intent(in) :: end_pos
        integer :: pos

        last_pos = end_pos
        pos = next_significant_type_token(tokens, end_pos + 1)
        if (pos <= size(tokens) .and. tokens(pos)%kind == TK_IDENTIFIER) then
            last_pos = pos
        end if
    end function include_derived_type_name

    integer function next_significant_type_token(tokens, start_pos) result(pos)
        type(token_t), intent(in) :: tokens(:)
        integer, intent(in) :: start_pos

        pos = max(1, start_pos)
        do while (pos <= size(tokens))
            if (tokens(pos)%kind /= TK_WHITESPACE .and. &
                    tokens(pos)%kind /= TK_COMMENT) return
            pos = pos + 1
        end do
    end function next_significant_type_token

    subroutine copy_statement_slice(all_tokens, stmt_start, stmt_end, first_token, &
            stmt_tokens)
        type(token_t), intent(in) :: all_tokens(:)
        integer, intent(in) :: stmt_start, stmt_end
        type(token_t), intent(in) :: first_token
        type(token_t), allocatable, intent(out), target :: stmt_tokens(:)

        integer :: stmt_size

        stmt_size = stmt_end - stmt_start + 1
        allocate (stmt_tokens(stmt_size + 1))
        stmt_tokens(1:stmt_size) = all_tokens(stmt_start:stmt_end)
        stmt_tokens(stmt_size + 1)%kind = TK_EOF
        stmt_tokens(stmt_size + 1)%text = ""
        stmt_tokens(stmt_size + 1)%line = first_token%line
        stmt_tokens(stmt_size + 1)%column = first_token%column + 1
    end subroutine copy_statement_slice

    subroutine maybe_mark_recursive_from_body(stmt_tokens, stmt_size, procedure_name, &
            infer_recursive_flag)
        type(token_t), intent(in) :: stmt_tokens(:)
        integer, intent(in) :: stmt_size
        character(len=*), intent(in) :: procedure_name
        logical, intent(inout), optional :: infer_recursive_flag
        integer :: i

        if (.not. present(infer_recursive_flag)) return
        if (infer_recursive_flag) return

        do i = 1, stmt_size
            if (stmt_tokens(i)%kind == TK_IDENTIFIER) then
                if (trim(stmt_tokens(i)%text) == trim(procedure_name)) then
                    if (i < stmt_size) then
                        if (stmt_tokens(i + 1)%kind == TK_OPERATOR .and. &
                            stmt_tokens(i + 1)%text == "(") then
                            infer_recursive_flag = .true.
                            return
                        end if
                    end if
                end if
            end if
        end do
    end subroutine maybe_mark_recursive_from_body

    integer function parse_body_statement_tokens(stmt_tokens, stmt_size, arena, &
            parent_parser) &
            result(stmt_index)
        type(token_t), intent(in) :: stmt_tokens(:)
        integer, intent(in) :: stmt_size
        type(ast_arena_t), intent(inout) :: arena
        type(parser_state_t), intent(inout) :: parent_parser
        integer :: first_token
        integer :: keyword_token
        character(len=:), allocatable :: token_lower, stmt_label
        character(len=:), allocatable :: construct_name
        type(token_t), allocatable, target :: construct_tokens(:)
        type(parser_state_t) :: block_parser
        type(token_t) :: token

        stmt_index = 0
        first_token = 1
        do while (first_token <= stmt_size)
            select case (stmt_tokens(first_token)%kind)
            case (TK_WHITESPACE, TK_NEWLINE)
                first_token = first_token + 1
            case default
                exit
            end select
        end do

        if (first_token <= stmt_size) then
            if (stmt_tokens(first_token)%kind == TK_NUMBER) then
                stmt_label = trim(stmt_tokens(first_token)%text)
                first_token = first_token + 1
                do while (first_token <= stmt_size)
                    if (stmt_tokens(first_token)%kind /= TK_WHITESPACE) exit
                    first_token = first_token + 1
                end do
            end if
        end if

        ! A construct name (name: DO ...) precedes the construct keyword; the
        ! DO parser consumes the name itself, so only the dispatch position
        ! moves past it here (issue #2888).
        keyword_token = construct_keyword_position(stmt_tokens, stmt_size, &
                                                   first_token)
        ! Keep the construct name: EXIT and CYCLE refer to a construct by it,
        ! and a consumer cannot resolve them from an anonymous node (#2984).
        if (keyword_token > first_token) then
            construct_name = trim(stmt_tokens(first_token)%text)
        end if

        if (keyword_token <= stmt_size) then
            if (stmt_tokens(keyword_token)%kind == TK_KEYWORD) then
                token_lower = to_lower(stmt_tokens(keyword_token)%text)
                ! The DO parser consumes a leading construct name itself; the
                ! other construct parsers are handed the slice that starts at
                ! the construct keyword (issue #2967).
                if (trim(token_lower) == "do") then
                    allocate (construct_tokens, source=stmt_tokens)
                else
                    allocate (construct_tokens, &
                        source=stmt_tokens(keyword_token:size(stmt_tokens)))
                end if
                if (trim(token_lower) == "if") then
                    block_parser = create_parser_state(construct_tokens)
                    if (associated(parent_parser%diagnostic_sink)) then
                        block_parser%diagnostic_sink => &
                            parent_parser%diagnostic_sink
                    end if
                    stmt_index = parse_if(block_parser, arena)
                    call parent_parser%absorb_errors(block_parser)
                else if (trim(token_lower) == "do") then
                    stmt_index = parse_do_statement_tokens(construct_tokens, arena, &
                        parent_parser)
                else if (trim(token_lower) == "select") then
                    stmt_index = parse_select_statement_tokens(construct_tokens, &
                        arena, parent_parser)
                else if (trim(token_lower) == "associate") then
                    block_parser = create_parser_state(construct_tokens)
                    if (associated(parent_parser%diagnostic_sink)) then
                        block_parser%diagnostic_sink => &
                            parent_parser%diagnostic_sink
                    end if
                    stmt_index = parse_associate(block_parser, arena)
                else if ((trim(token_lower) == "where" .or. &
                          trim(token_lower) == "forall") .and. &
                         .not. keyword_is_assigned_to(construct_tokens)) then
                    block_parser = create_parser_state(construct_tokens)
                    if (associated(parent_parser%diagnostic_sink)) then
                        block_parser%diagnostic_sink => &
                            parent_parser%diagnostic_sink
                    end if
                    if (trim(token_lower) == "where") then
                        stmt_index = parse_where_construct(block_parser, arena)
                    else
                        stmt_index = parse_forall(block_parser, arena)
                    end if
                    call parent_parser%absorb_errors(block_parser)
                else if (trim(token_lower) == "block" .and. &
                         .not. keyword_is_assigned_to(construct_tokens)) then
                    block_parser = create_parser_state(construct_tokens)
                    if (associated(parent_parser%diagnostic_sink)) then
                        block_parser%diagnostic_sink => &
                            parent_parser%diagnostic_sink
                    end if
                    stmt_index = parse_block_construct(block_parser, arena)
                end if
            end if
        end if

        if (stmt_index <= 0) then
            block_parser = create_parser_state(stmt_tokens)
            if (associated(parent_parser%diagnostic_sink)) then
                block_parser%diagnostic_sink => parent_parser%diagnostic_sink
            end if
            do while (block_parser%current_token < first_token .and. &
                    .not. block_parser%is_at_end())
                token = block_parser%consume()
            end do
            if (.not. block_parser%is_at_end()) then
                stmt_index = parse_statement_in_if_block(block_parser, arena, &
                    stmt_tokens(max(1, &
                    first_token)))
                if (stmt_index > 0 .and. .not. block_parser%has_errors() .and. &
                        statement_needs_trailing_check(stmt_tokens, first_token)) then
                    call reject_unconsumed_tokens(block_parser)
                end if
                call parent_parser%absorb_errors(block_parser)
            else
                stmt_index = 0
            end if
        end if
        if (stmt_index > 0 .and. allocated(stmt_label)) then
            if (arena%has_node_at(stmt_index)) then
                arena%entries(stmt_index)%node%stmt_label = stmt_label
            end if
        end if
        if (stmt_index > 0 .and. allocated(construct_name)) then
            if (arena%has_node_at(stmt_index)) then
                arena%entries(stmt_index)%node%construct_name = construct_name
            end if
        end if
    end function parse_body_statement_tokens

    logical function statement_needs_trailing_check(stmt_tokens, first_token) &
            result(needs_check)
        type(token_t), intent(in) :: stmt_tokens(:)
        integer, intent(in) :: first_token
        character(len=:), allocatable :: lowered

        needs_check = .false.
        if (first_token < 1 .or. first_token > size(stmt_tokens)) return
        if (stmt_tokens(first_token)%kind /= TK_KEYWORD) return
        lowered = to_lower(trim(stmt_tokens(first_token)%text))
        select case (lowered)
        case ("integer", "real", "logical", "character", "complex", &
                "double", "class", "procedure", "type", "data")
            needs_check = .true.
        end select
    end function statement_needs_trailing_check

    ! Index of the construct keyword of a statement, skipping a leading
    ! construct name. Only the DO construct is named here: its parser accepts
    ! the name, the other construct parsers do not yet.
    integer function construct_keyword_position(stmt_tokens, stmt_size, &
            first_token) result(keyword_token)
        type(token_t), intent(in) :: stmt_tokens(:)
        integer, intent(in) :: stmt_size
        integer, intent(in) :: first_token
        integer :: colon_token
        integer :: candidate

        keyword_token = first_token
        if (first_token > stmt_size) return
        if (stmt_tokens(first_token)%kind /= TK_IDENTIFIER) return
        colon_token = next_significant_token(stmt_tokens, stmt_size, &
                                             first_token + 1)
        if (colon_token > stmt_size) return
        if (stmt_tokens(colon_token)%kind /= TK_OPERATOR) return
        if (trim(stmt_tokens(colon_token)%text) /= ":") return
        candidate = next_significant_token(stmt_tokens, stmt_size, colon_token + 1)
        if (candidate > stmt_size) return
        if (.not. is_block_construct_keyword(stmt_tokens(candidate))) return
        keyword_token = candidate
    end function construct_keyword_position

    ! Index of the next token that is not whitespace, a newline or a comment.
    integer function next_significant_token(stmt_tokens, stmt_size, start_token) &
            result(token_index)
        type(token_t), intent(in) :: stmt_tokens(:)
        integer, intent(in) :: stmt_size
        integer, intent(in) :: start_token

        token_index = start_token
        do while (token_index <= stmt_size)
            select case (stmt_tokens(token_index)%kind)
            case (TK_WHITESPACE, TK_NEWLINE, TK_COMMENT)
                token_index = token_index + 1
            case default
                return
            end select
        end do
    end function next_significant_token

    integer function parse_do_statement_tokens(stmt_tokens, arena, parent_parser) &
            result(do_index)
        type(token_t), intent(in) :: stmt_tokens(:)
        type(ast_arena_t), intent(inout) :: arena
        type(parser_state_t) :: do_parser
        type(parser_state_t), intent(in) :: parent_parser

        ! Create a parser state from the tokens
        do_parser = create_parser_state(stmt_tokens)
        if (associated(parent_parser%diagnostic_sink)) then
            do_parser%diagnostic_sink => parent_parser%diagnostic_sink
        end if

        ! Parse the DO loop using the existing DO loop parser
        do_index = parse_do_loop(do_parser, arena)
    end function parse_do_statement_tokens

    integer function parse_select_statement_tokens(stmt_tokens, arena, parent_parser) &
            result(select_index)
        type(token_t), intent(in) :: stmt_tokens(:)
        type(ast_arena_t), intent(inout) :: arena
        type(parser_state_t) :: select_parser
        type(parser_state_t), intent(inout) :: parent_parser
        type(token_t) :: next_token
        character(len=:), allocatable :: next_lower

        ! Create a parser state from the tokens
        select_parser = create_parser_state(stmt_tokens)
        if (associated(parent_parser%diagnostic_sink)) then
            select_parser%diagnostic_sink => parent_parser%diagnostic_sink
        end if

        ! Consume SELECT keyword
        next_token = select_parser%consume()

        ! Check what type of select construct (case/type/rank)
        do while (select_parser%current_token <= size(stmt_tokens))
            next_token = select_parser%peek()
            if (next_token%kind == TK_WHITESPACE .or. &
                next_token%kind == TK_NEWLINE .or. &
                next_token%kind == TK_COMMENT) then
                next_token = select_parser%consume()
            else
                exit
            end if
        end do

        if (select_parser%current_token <= size(stmt_tokens)) then
            next_token = select_parser%peek()
            if (next_token%kind == TK_KEYWORD) then
                next_lower = to_lower(next_token%text)
                if (trim(next_lower) == "case") then
                    ! Reset parser to beginning and call parse_select_case
                    select_parser = create_parser_state(stmt_tokens)
                    if (associated(parent_parser%diagnostic_sink)) then
                        select_parser%diagnostic_sink => &
                            parent_parser%diagnostic_sink
                    end if
                    select_index = parse_select_case(select_parser, arena)
                else if (trim(next_lower) == "type") then
                    ! Reset parser to beginning and call parse_select_type
                    select_parser = create_parser_state(stmt_tokens)
                    if (associated(parent_parser%diagnostic_sink)) then
                        select_parser%diagnostic_sink => &
                            parent_parser%diagnostic_sink
                    end if
                    select_index = parse_select_type(select_parser, arena)
                else if (trim(next_lower) == "rank") then
                    ! Reset parser to beginning and call parse_select_rank
                    select_parser = create_parser_state(stmt_tokens)
                    if (associated(parent_parser%diagnostic_sink)) then
                        select_parser%diagnostic_sink => &
                            parent_parser%diagnostic_sink
                    end if
                    select_index = parse_select_rank(select_parser, arena)
                else
                    select_index = 0
                end if
            else
                select_index = 0
            end if
        else
            select_index = 0
        end if

        ! The sub-parser is about to go out of scope; hand its diagnostics to
        ! the enclosing parser so a rejected SELECT arm is reported instead of
        ! silently dropping the construct.
        call parent_parser%absorb_errors(select_parser)
    end function parse_select_statement_tokens

    recursive logical function handle_contains_procedure(parser, arena, token, &
                                     prefix_buffer, body_indices, parse_function_proc, &
            parse_subroutine_proc) result(handled)
        type(parser_state_t), intent(inout) :: parser
        type(ast_arena_t), intent(inout) :: arena
        type(token_t), intent(in) :: token
        type(parser_prefix_buffer_t), intent(inout) :: prefix_buffer
        integer, allocatable, intent(inout) :: body_indices(:)
        procedure(parse_function_definition_iface), optional :: parse_function_proc
        procedure(parse_subroutine_definition_iface), optional :: parse_subroutine_proc

        integer :: proc_index
        character(len=:), allocatable :: lowered
        type(token_t) :: consumed_token

        handled = .false.
        if (token%kind /= TK_KEYWORD) return

        lowered = to_lower(token%text)
        select case (trim(lowered))
        case ("function")
            if (.not. present(parse_function_proc)) then
                consumed_token = parser%consume()
                handled = .true.
                return
            end if
            proc_index = parse_function_proc(parser, arena, prefix_buffer)
            if (proc_index > 0) then
                body_indices = [body_indices, proc_index]
            end if
            handled = .true.
        case ("subroutine")
            if (.not. present(parse_subroutine_proc)) then
                consumed_token = parser%consume()
                handled = .true.
                return
            end if
            proc_index = parse_subroutine_proc(parser, arena, prefix_buffer)
            if (proc_index > 0) then
                body_indices = [body_indices, proc_index]
            end if
            handled = .true.
        end select
    end function handle_contains_procedure

    logical function handle_contains_prefix(parser, prefix_buffer, token) &
            result(handled)
        type(parser_state_t), intent(inout) :: parser
        type(parser_prefix_buffer_t), intent(inout) :: prefix_buffer
        type(token_t), intent(in) :: token

        character(len=:), allocatable :: lowered
        character(len=:), allocatable :: lookahead_lower
        character(len=:), allocatable :: type_with_kind
        character(len=16), allocatable :: stored(:)
        type(token_t) :: lookahead
        type(token_t) :: consumed_token

        handled = .false.
        if (.not. (token%kind == TK_KEYWORD .or. token%kind == TK_IDENTIFIER)) return

        lowered = to_lower(token%text)
        select case (trim(lowered))
        case ("pure", "elemental", "impure", "recursive", "nonrecursive", &
                "non_recursive", "module")
            call prefix_buffer%get_all(stored)
            call append_prefix_token(stored, trim(lowered))
            call prefix_buffer%set(stored)
            if (allocated(stored)) deallocate (stored)
            consumed_token = parser%consume()
            handled = .true.
        case ("integer", "real", "logical", "character", "complex", "double", &
                "procedure")
            call prefix_buffer%get_all(stored)
            if (trim(lowered) == "double") then
                lookahead = parser%get_token_at_index(parser%current_token + 1)
                lookahead_lower = to_lower(trim(lookahead%text))
                select case (trim(lookahead_lower))
                case ("precision", "complex")
                    type_with_kind = trim(token%text) // " " // trim(lookahead%text)
                    consumed_token = parser%consume()
                    consumed_token = parser%consume()
                    call consume_optional_kind_spec(parser, type_with_kind)
                    call append_prefix_token(stored, type_with_kind)
                    call prefix_buffer%set(stored)
                    if (allocated(stored)) deallocate (stored)
                    handled = .true.
                    return
                end select
            end if
            type_with_kind = trim(token%text)
            consumed_token = parser%consume()
            call consume_optional_kind_spec(parser, type_with_kind)
            call append_prefix_token(stored, type_with_kind)
            call prefix_buffer%set(stored)
            if (allocated(stored)) deallocate (stored)
            handled = .true.
        case ("type", "class")
            ! Handle type(xxx) or class(xxx) as function return type prefix
            lookahead = parser%get_token_at_index(parser%current_token + 1)
            if (lookahead%kind == TK_OPERATOR .and. lookahead%text == "(") then
                call prefix_buffer%get_all(stored)
                type_with_kind = trim(token%text)
                consumed_token = parser%consume()
                call consume_optional_kind_spec(parser, type_with_kind)
                call append_prefix_token(stored, type_with_kind)
                call prefix_buffer%set(stored)
                if (allocated(stored)) deallocate (stored)
                handled = .true.
            end if
        end select
    end function handle_contains_prefix

    recursive subroutine parse_contains_section(parser, arena, procedure_name, &
                                       end_keyword, body_indices, parse_function_proc, &
            parse_subroutine_proc)
        type(parser_state_t), intent(inout) :: parser
        type(ast_arena_t), intent(inout) :: arena
        character(len=*), intent(in) :: procedure_name
        character(len=*), intent(in) :: end_keyword
        integer, allocatable, intent(inout) :: body_indices(:)
        procedure(parse_function_definition_iface), optional :: parse_function_proc
        procedure(parse_subroutine_definition_iface), optional :: parse_subroutine_proc
        type(token_t) :: token
        type(parser_prefix_buffer_t) :: prefix_buffer
        type(contains_node) :: contains_stmt

        call prefix_buffer%clear()

        contains_stmt%line = 0
        contains_stmt%column = 0
        call arena%push(contains_stmt, "contains", 0)
        body_indices = [body_indices, arena%size]

        do while (.not. parser%is_at_end())
            token = parser%peek()

            if (check_procedure_end(parser, token, end_keyword, procedure_name)) exit

            if (token%kind == TK_NEWLINE) then
                token = parser%consume()
                cycle
            end if

            if (token%kind == TK_KEYWORD .and. &
                handle_contains_procedure(parser, arena, token, prefix_buffer, &
                body_indices, parse_function_proc, &
                parse_subroutine_proc)) then
                cycle
            end if

            if (handle_contains_prefix(parser, prefix_buffer, token)) then
                cycle
            end if

            token = parser%consume()
        end do
    end subroutine parse_contains_section

    subroutine parse_interface_body(parser, arena, procedure_name, end_keyword, &
            body_indices)
        use parser_declarations_core_module, only: parse_declaration
        use parser_import_resolution_module, only: parse_use_statement
        use parser_interface_import_module, only: parse_import_statement
        type(parser_state_t), intent(inout) :: parser
        type(ast_arena_t), intent(inout) :: arena
        character(len=*), intent(in) :: procedure_name
        character(len=*), intent(in) :: end_keyword
        integer, allocatable, intent(out) :: body_indices(:)

        type(token_t) :: token
        integer :: stmt_index
        character(len=:), allocatable :: lowered

        allocate (body_indices(0))

        do while (.not. parser%is_at_end())
            token = parser%peek()

            if (check_interface_body_end(parser, token, end_keyword, &
                procedure_name)) exit

            if (token%kind == TK_NEWLINE) then
                token = parser%consume()
                cycle
            end if
            if (token%kind == TK_OPERATOR .and. token%text == ";") then
                token = parser%consume()
                cycle
            end if

            if (token%kind == TK_COMMENT) then
                stmt_index = parse_comment_or_directive(parser, arena, token)
                if (stmt_index > 0) then
                    body_indices = [body_indices, stmt_index]
                end if
                cycle
            end if

            if (token%kind == TK_KEYWORD .or. token%kind == TK_IDENTIFIER) then
                lowered = to_lower(trim(token%text))
                if (is_interface_body_declaration(lowered)) then
                    if (lowered == "use") then
                        stmt_index = parse_use_statement(parser, arena)
                    else if (lowered == "import") then
                        stmt_index = parse_import_statement(parser, arena)
                    else
                        stmt_index = parse_declaration(parser, arena)
                    end if
                    if (stmt_index > 0) then
                        body_indices = [body_indices, stmt_index]
                    end if
                    cycle
                end if
            end if

            token = parser%consume()
        end do
    end subroutine parse_interface_body

    logical function check_interface_body_end(parser, first_token, end_keyword, &
            procedure_name) result(is_end)
        type(parser_state_t), intent(inout) :: parser
        type(token_t), intent(in) :: first_token
        character(len=*), intent(in) :: end_keyword
        character(len=*), intent(in) :: procedure_name

        type(token_t) :: token_local
        character(len=:), allocatable :: lowered_token, combined_keyword
        character(len=:), allocatable :: name_lower, proc_lower
        integer :: next_idx, name_idx

        is_end = .false.
        if (first_token%kind /= TK_KEYWORD) return

        lowered_token = to_lower(trim(first_token%text))
        combined_keyword = "end" // trim(end_keyword)
        proc_lower = to_lower(trim(procedure_name))

        if (lowered_token == combined_keyword) then
            next_idx = parser%current_token + 1
            if (next_idx <= size(parser%tokens)) then
                token_local = parser%tokens(next_idx)
                if (token_local%kind == TK_IDENTIFIER .or. &
                    token_local%kind == TK_KEYWORD) then
                    name_lower = to_lower(trim(token_local%text))
                    if (name_lower == proc_lower) then
                        token_local = parser%consume()
                        token_local = parser%consume()
                        is_end = .true.
                        return
                    end if
                else if (token_local%kind == TK_NEWLINE .or. &
                        token_local%kind == TK_COMMENT .or. &
                        token_local%kind == TK_EOF) then
                    token_local = parser%consume()
                    is_end = .true.
                    return
                end if
            else
                token_local = parser%consume()
                is_end = .true.
                return
            end if
            return
        end if

        if (lowered_token /= "end") return

        next_idx = parser%current_token + 1
        if (next_idx > size(parser%tokens)) return

        token_local = parser%tokens(next_idx)
        ! Interface procedure bodies may use the abbreviated bare END form.
        ! It terminates the procedure when followed by a line boundary; if it
        ! is left for the outer interface parser, that parser can consume the
        ! following END INTERFACE as ordinary body text and swallow the next
        ! interface block.
        if (token_local%kind == TK_NEWLINE .or. &
            token_local%kind == TK_COMMENT .or. &
            token_local%kind == TK_EOF) then
            token_local = parser%consume()
            is_end = .true.
            return
        end if
        if (token_local%kind /= TK_KEYWORD) return

        if (to_lower(trim(token_local%text)) /= trim(end_keyword)) return

        name_idx = next_idx + 1
        if (name_idx <= size(parser%tokens)) then
            token_local = parser%tokens(name_idx)
            if (token_local%kind == TK_IDENTIFIER .or. &
                token_local%kind == TK_KEYWORD) then
                name_lower = to_lower(trim(token_local%text))
                if (name_lower == proc_lower) then
                    token_local = parser%consume()
                    token_local = parser%consume()
                    token_local = parser%consume()
                    is_end = .true.
                    return
                end if
            else if (token_local%kind == TK_NEWLINE .or. &
                    token_local%kind == TK_COMMENT .or. &
                    token_local%kind == TK_EOF) then
                token_local = parser%consume()
                token_local = parser%consume()
                is_end = .true.
                return
            end if
        else
            token_local = parser%consume()
            token_local = parser%consume()
            is_end = .true.
            return
        end if
    end function check_interface_body_end

    logical function is_interface_body_declaration(keyword) result(is_decl)
        character(len=*), intent(in) :: keyword

        is_decl = .false.
        select case (trim(keyword))
        case ("integer", "real", "logical", "character", "complex", &
                "double", "type", "class", "dimension", "intent", &
                "optional", "pointer", "target", "allocatable", &
                "parameter", "save", "external", "intrinsic", &
                "common", "equivalence", "data", "implicit", &
                "import", "procedure", "value", "volatile", &
                "asynchronous", "contiguous", "codimension", &
                "protected", "sequence", "bind", "use")
            is_decl = .true.
        end select
    end function is_interface_body_declaration

end module parser_procedure_definition_bodies_module
