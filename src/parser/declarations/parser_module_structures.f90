module parser_module_structures_module
    ! Module structure parsing for module definitions and bodies
    use lexer_core, only: token_t, TK_EOF, TK_IDENTIFIER, TK_NUMBER, &
        TK_OPERATOR, TK_KEYWORD, TK_NEWLINE, TK_COMMENT, &
        TK_WHITESPACE, to_lower
    use parser_state_module, only: parser_state_t
    use ast_arena_modern, only: ast_arena_t
    use ast_factory_core, only: push_assignment, push_identifier, push_literal
    use ast_factory_errors, only: push_error_node
    use ast_factory_procedures, only: push_module_structured, push_subroutine_def
    use ast_factory_statements, only: push_namelist_statement, push_visibility_statement
    use parser_namelist_shared_module, only: consume_namelist_group, append_name
    use parser_declarations, only: parse_declaration, parse_derived_type_def, &
        parser_is_at_type_definition, parse_multi_declaration
    use parser_utils, only: analyze_declaration_structure
    use parser_parameter_statements_module, only: parse_parameter_statement
    use parser_procedure_definitions_module, only: parse_function_definition, &
        parse_subroutine_definition, &
        parse_interface_block
    use parser_prefix_buffer_module, only: parser_prefix_buffer_t, append_prefix_token
    use parser_procedure_shared_module, only: consume_optional_kind_spec
    use parser_procedure_definition_bodies_module, only: parse_procedure_body
    use parser_import_resolution_module, only: parse_use_statement, &
        parse_include_statement
    use ast_types, only: LITERAL_STRING
    use parser_type_specifications_module, only: parse_implicit_statement, &
        take_implicit_additional_indices
    use parser_keyword_disambiguation_module, only: keyword_should_parse_as_identifier
    use parser_instantiate_statement_module, only: parse_instantiate_statement
    use parser_enum_statement_module, only: parse_enum_construct
    use parser_external_statements_module, only: parse_external_statement
    use parser_intrinsic_statements_module, only: parse_intrinsic_statement
    use parser_dimension_statements_module, only: parse_dimension_statement
    use parser_allocatable_statements_module, only: parse_allocatable_statement
    use parser_value_statements_module, only: parse_value_statement
    implicit none
    private

    public :: parse_module
    public :: parse_module_body

    ! Further entities of the last declaration statement parsed by
    ! parse_module_entities, appended by parse_module_body.
    integer, allocatable :: module_extra_indices(:)

contains

    function handle_contains_keyword_in_module(parser, arena, has_contains, &
            in_contains_section, &
            declaration_indices) &
            result(should_cycle)
        type(parser_state_t), intent(inout) :: parser
        type(ast_arena_t), intent(inout) :: arena
        logical, intent(inout) :: has_contains, in_contains_section
        integer, allocatable, intent(inout) :: declaration_indices(:)
        logical :: should_cycle
        type(token_t) :: token, next_token
        logical :: is_assignment

        should_cycle = .false.
        token = parser%peek()

        is_assignment = .false.
        if (parser%current_token + 1 <= size(parser%tokens)) then
            next_token = parser%tokens(parser%current_token + 1)
            if (next_token%kind == TK_OPERATOR .and. &
                (next_token%text == "=" .or. next_token%text == "=>")) then
                is_assignment = .true.
            end if
        end if

        if (.not. is_assignment) then
            has_contains = .true.
            in_contains_section = .true.
            token = parser%consume()
            should_cycle = .true.
        else
            if (.not. in_contains_section) then
                block
                    type(token_t) :: id_token, eq_token, rhs_token
                    integer :: target_index, rhs_index, assign_index
                    character(len=:), allocatable :: assignment_op

                    id_token = parser%consume()
                    eq_token = parser%consume()
                    assignment_op = eq_token%text

                    rhs_token = parser%peek()
                    if (rhs_token%kind == TK_NUMBER .or. &
                        rhs_token%kind == TK_IDENTIFIER) then
                        rhs_token = parser%consume()

                        target_index = push_identifier(arena, id_token%text, &
                            id_token%line, id_token%column)

                        if (rhs_token%kind == TK_IDENTIFIER) then
                            rhs_index = push_identifier(arena, rhs_token%text, &
                                rhs_token%line, &
                                rhs_token%column)
                        else
                            rhs_index = push_literal(arena, rhs_token%text, &
                                rhs_token%line, rhs_token%column, &
                                LITERAL_STRING)
                        end if

                        if (rhs_index > 0 .and. target_index > 0) then
                            assign_index = push_assignment(arena, target_index, &
                                rhs_index, id_token%line, &
                                id_token%column, &
                                operator_text=assignment_op)
                            if (assign_index > 0) then
                                declaration_indices = [declaration_indices, &
                                    assign_index]
                            end if
                        end if
                    end if
                end block
                should_cycle = .true.
            end if
        end if
    end function handle_contains_keyword_in_module

    recursive function parse_module_declaration_statement(parser, arena, &
            prefix_buffer) result(stmt_index)
        type(parser_state_t), intent(inout) :: parser
        type(ast_arena_t), intent(inout) :: arena
        type(parser_prefix_buffer_t), intent(inout) :: prefix_buffer
        integer :: stmt_index
        type(token_t) :: token
        integer, allocatable :: extra_indices(:)

        stmt_index = 0
        token = parser%peek()

        if (.not. module_declaration_keyword(to_lower(token%text)) .and. &
            keyword_should_parse_as_identifier(token, parser)) then
            return
        end if

        select case (to_lower(token%text))
        case ("public", "private")
            stmt_index = parse_visibility_statement(parser, arena)
        case ("use")
            stmt_index = parse_use_statement(parser, arena)
        case ("include")
            stmt_index = parse_include_statement(parser, arena)
        case ("namelist")
            stmt_index = parse_namelist_statement(parser, arena)
        case ("integer", "real", "logical", "character", "complex", "procedure")
            stmt_index = parse_module_entities(parser, arena)
        case ("parameter")
            if (parse_parameter_statement(parser, arena)) then
                stmt_index = -1
            else
                stmt_index = 0
            end if
        case ("type")
            if (parser_is_at_type_definition(parser)) then
                stmt_index = parse_derived_type_def(parser, arena)
            else
                stmt_index = parse_declaration(parser, arena)
            end if
        case ("class")
            stmt_index = parse_declaration(parser, arena)
        case ("module")
            if (.not. is_module_procedure_statement(parser)) then
                stmt_index = parse_module(parser, arena)
            end if
        case ("implicit")
            call parse_simple_implicit_in_module(parser, arena, stmt_index)
            if (stmt_index > 0) then
                extra_indices = take_implicit_additional_indices()
                if (size(extra_indices) > 0) then
                    stmt_index = -1
                end if
            end if
        case ("interface")
            stmt_index = parse_interface_block(parser, arena, prefix_buffer)
        case ("abstract")
            stmt_index = parse_abstract_interface_in_module(parser, arena, &
                prefix_buffer)
        case ("instantiate")
            stmt_index = parse_instantiate_statement(parser, arena)
        case ("enum")
            stmt_index = parse_enum_construct(parser, arena)
        case ("enumerator")
            stmt_index = handle_enum_construct(parser, arena, to_lower(token%text))
        case ("external")
            stmt_index = parse_external_statement(parser, arena)
        case ("intrinsic")
            stmt_index = parse_intrinsic_statement(parser, arena)
        case ("dimension")
            stmt_index = parse_dimension_statement(parser, arena)
        case ("allocatable")
            ! The ALLOCATABLE statement adds an attribute to a declaration
            ! that is already in the arena, so it contributes no new index.
            if (parse_allocatable_statement(parser, arena)) stmt_index = -1
        case ("value")
            stmt_index = parse_value_statement(parser, arena)
        end select
    end function parse_module_declaration_statement

    integer function parse_module_entities(parser, arena) result(stmt_index)
        !! `integer, parameter :: a = 0, b = 5` declares every entity; the
        !! entities after the first go to module_extra_indices.
        type(parser_state_t), intent(inout) :: parser
        type(ast_arena_t), intent(inout) :: arena
        integer, allocatable :: decl_indices(:)
        logical :: has_initializer, has_comma

        call analyze_declaration_structure(parser, has_initializer, has_comma)
        if (.not. (has_initializer .and. has_comma)) then
            stmt_index = parse_declaration(parser, arena)
            return
        end if
        decl_indices = parse_multi_declaration(parser, arena)
        stmt_index = 0
        if (.not. allocated(decl_indices)) return
        if (size(decl_indices) == 0) return
        stmt_index = decl_indices(1)
        module_extra_indices = decl_indices(2:)
    end function parse_module_entities

    ! A duplicate prefix is still visible while the module parser accumulates
    ! tokens. The prefix buffer deduplicates later, so diagnose it here.
    subroutine reject_repeated_procedure_prefix(parser, stored, token, lowered)
        type(parser_state_t), intent(inout) :: parser
        character(len=16), allocatable, intent(in) :: stored(:)
        type(token_t), intent(in) :: token
        character(len=*), intent(in) :: lowered
        integer :: i

        if (.not. allocated(stored)) return
        do i = 1, size(stored)
            if (trim(stored(i)) /= trim(lowered)) cycle
            call parser%error_at_token('duplicate '//trim(lowered)// &
                ' attribute specified for this procedure', token, &
                suggestion='specify each procedure prefix keyword at most once')
            return
        end do
    end subroutine reject_repeated_procedure_prefix

    function parse_contains_section_item(parser, arena, prefix_buffer) &
            result(stmt_index)
        type(parser_state_t), intent(inout) :: parser
        type(ast_arena_t), intent(inout) :: arena
        type(parser_prefix_buffer_t), intent(inout) :: prefix_buffer
        integer :: stmt_index
        type(token_t) :: token, lookahead
        character(len=:), allocatable :: lowered, lookahead_lower, type_with_kind
        character(len=16), allocatable :: stored(:)

        stmt_index = 0
        token = parser%peek()
        lowered = to_lower(token%text)

        if (token%kind == TK_KEYWORD .and. lowered == "module") then
            if (is_separate_module_procedure_start(parser)) then
                stmt_index = parse_separate_module_procedure(parser, arena, &
                                                             prefix_buffer)
                return
            end if
        end if

        if (token%kind == TK_KEYWORD .and. lowered == "interface") then
            stmt_index = parse_interface_block(parser, arena, prefix_buffer)
            return
        end if

        if (token%kind == TK_KEYWORD .and. lowered == "subroutine") then
            stmt_index = parse_subroutine_definition(parser, arena, prefix_buffer)
            return
        end if

        if (token%kind == TK_KEYWORD .and. lowered == "function") then
            stmt_index = parse_function_definition(parser, arena, prefix_buffer)
            return
        end if

        if (token%kind == TK_KEYWORD .or. token%kind == TK_IDENTIFIER) then
            lowered = to_lower(token%text)
            select case (trim(lowered))
            case ("pure", "elemental", "impure", "recursive", &
                    "nonrecursive", "non_recursive", "module")
                call prefix_buffer%get_all(stored)
                call reject_repeated_procedure_prefix(parser, stored, token, &
                    lowered)
                call append_prefix_token(stored, trim(lowered))
                call prefix_buffer%set(stored)
                if (allocated(stored)) deallocate (stored)
                token = parser%consume()
                stmt_index = -1
            case ("integer", "real", "logical", "character", "complex", &
                    "double", "procedure")
                call prefix_buffer%get_all(stored)
                if (trim(lowered) == "double") then
                    lookahead = parser%get_token_at_index(parser%current_token + 1)
                    lookahead_lower = to_lower(trim(lookahead%text))
                    select case (trim(lookahead_lower))
                    case ("precision", "complex")
                        type_with_kind = trim(token%text)//" "//trim(lookahead%text)
                        token = parser%consume()
                        token = parser%consume()
                        call consume_optional_kind_spec(parser, type_with_kind)
                        call append_prefix_token(stored, type_with_kind)
                        call prefix_buffer%set(stored)
                        if (allocated(stored)) deallocate (stored)
                        stmt_index = -1
                        return
                    end select
                end if
                type_with_kind = trim(token%text)
                token = parser%consume()
                call consume_optional_kind_spec(parser, type_with_kind)
                call append_prefix_token(stored, type_with_kind)
                call prefix_buffer%set(stored)
                if (allocated(stored)) deallocate (stored)
                stmt_index = -1
            case ("type", "class")
                ! Handle type(xxx) or class(xxx) as function return type prefix
                lookahead = parser%get_token_at_index(parser%current_token + 1)
                if (lookahead%kind == TK_OPERATOR .and. lookahead%text == "(") then
                    call prefix_buffer%get_all(stored)
                    type_with_kind = trim(token%text)
                    token = parser%consume()
                    call consume_optional_kind_spec(parser, type_with_kind)
                    call append_prefix_token(stored, type_with_kind)
                    call prefix_buffer%set(stored)
                    if (allocated(stored)) deallocate (stored)
                    stmt_index = -1
                end if
            end select
        end if
    end function parse_contains_section_item

    function check_named_block_end(parser, compact_end_keyword, paired_end_keyword) &
            result(at_end)
        type(parser_state_t), intent(inout) :: parser
        character(len=*), intent(in) :: compact_end_keyword
        character(len=*), intent(in) :: paired_end_keyword
        logical :: at_end
        type(token_t) :: token, lookahead
        character(len=:), allocatable :: lookahead_lower

        at_end = .false.
        token = parser%peek()

        if (token%kind == TK_KEYWORD) then
            lookahead_lower = to_lower(trim(token%text))
            select case (trim(lookahead_lower))
            case default
                if (trim(lookahead_lower) == to_lower(trim(compact_end_keyword))) then
                    token = parser%consume()
                    at_end = .true.
                    call consume_block_end_name(parser)
                    return
                end if
            case ("end")
                if (parser%current_token + 1 <= size(parser%tokens)) then
                    lookahead = parser%tokens(parser%current_token + 1)
                    lookahead_lower = to_lower(trim(lookahead%text))
                    if (lookahead%kind == TK_KEYWORD .and. &
                        lookahead_lower == to_lower(trim(paired_end_keyword))) then
                        token = parser%consume()
                        token = parser%consume()
                        at_end = .true.
                        call consume_block_end_name(parser)
                    else if (lookahead%kind == TK_NEWLINE .or. &
                            lookahead%kind == TK_COMMENT .or. &
                            lookahead%kind == TK_EOF) then
                        token = parser%consume()
                        at_end = .true.
                    end if
                else
                    token = parser%consume()
                    at_end = .true.
                end if
            end select
        end if
    end function check_named_block_end

    subroutine consume_block_end_name(parser)
        ! Fortran has no reserved words, so the unit name after END MODULE may
        ! be spelled like a keyword (module go).
        type(parser_state_t), intent(inout) :: parser
        type(token_t) :: token

        if (parser%current_token > size(parser%tokens)) return
        token = parser%tokens(parser%current_token)
        if (token%kind == TK_IDENTIFIER .or. token%kind == TK_KEYWORD) &
            token = parser%consume()
    end subroutine consume_block_end_name

    recursive subroutine parse_module_body(parser, arena, prefix_buffer, &
            has_contains, in_contains_section, &
            declaration_indices, procedure_indices, &
            compact_end_keyword, paired_end_keyword)
        type(parser_state_t), intent(inout) :: parser
        type(ast_arena_t), intent(inout) :: arena
        type(parser_prefix_buffer_t), intent(inout) :: prefix_buffer
        logical, intent(inout) :: has_contains, in_contains_section
        integer, allocatable, intent(inout) :: declaration_indices(:)
        integer, allocatable, intent(inout) :: procedure_indices(:)
        character(len=*), intent(in) :: compact_end_keyword
        character(len=*), intent(in) :: paired_end_keyword
        type(token_t) :: token
        integer :: stmt_index
        character(len=:), allocatable :: lowered

        do while (.not. parser%is_at_end())
            if (check_named_block_end(parser, compact_end_keyword, &
                paired_end_keyword)) exit

            token = parser%peek()
            select case (token%kind)
            case (TK_KEYWORD, TK_IDENTIFIER)
                lowered = to_lower(token%text)
            case default
                lowered = ""
            end select
            if ((token%kind == TK_KEYWORD .or. token%kind == TK_IDENTIFIER) .and. &
                trim(lowered) == "contains") then
                if (handle_contains_keyword_in_module(parser, arena, has_contains, &
                    in_contains_section, &
                    declaration_indices)) then
                    cycle
                end if
            end if

            if (.not. in_contains_section) then
                if (token%kind == TK_KEYWORD) then
                    if (.not. module_declaration_keyword(lowered) .and. &
                        keyword_should_parse_as_identifier(token, parser)) then
                        call handle_module_identifier_assignment(parser, arena, &
                            declaration_indices)
                        cycle
                    end if

                    if (allocated(module_extra_indices)) deallocate (module_extra_indices)
                    stmt_index = parse_module_declaration_statement(parser, arena, &
                        prefix_buffer)
                    if (stmt_index > 0) then
                        declaration_indices = [declaration_indices, stmt_index]
                        if (allocated(module_extra_indices)) declaration_indices = &
                            [declaration_indices, module_extra_indices]
                        cycle
                    else if (stmt_index == -1) then
                        block
                            integer, allocatable :: extra_indices(:)
                            extra_indices = take_implicit_additional_indices()
                            if (size(extra_indices) > 0) then
                                declaration_indices = [declaration_indices, &
                                    extra_indices]
                            end if
                        end block
                        cycle
                    end if
                else if (token%kind == TK_IDENTIFIER) then
                    if (module_declaration_keyword(lowered)) then
                        stmt_index = parse_module_declaration_statement(parser, arena, &
                            prefix_buffer)
                        if (stmt_index > 0) then
                            declaration_indices = [declaration_indices, stmt_index]
                            cycle
                        end if
                    end if
                    call handle_module_identifier_assignment(parser, arena, &
                        declaration_indices)
                    cycle
                end if
            end if

            if (token%kind == TK_COMMENT .or. token%kind == TK_NEWLINE) then
                token = parser%consume()
                cycle
            end if

            if (in_contains_section) then
                stmt_index = parse_contains_section_item(parser, arena, prefix_buffer)
                if (stmt_index > 0) then
                    procedure_indices = [procedure_indices, stmt_index]
                    cycle
                else if (stmt_index == -1) then
                    cycle
                end if

                if (.not. (token%kind == TK_KEYWORD .and. &
                    (trim(lowered) == "function" .or. trim(lowered) == &
                    "subroutine"))) then
                    token = parser%consume()
                end if
            else
                token = parser%consume()
            end if
        end do
    end subroutine parse_module_body

    logical function module_declaration_keyword(lowered)
        character(len=*), intent(in) :: lowered

        select case (trim(lowered))
        case ("public", "private", "use", "include", "namelist", "integer", &
                "real", "logical", "character", "complex", "procedure", &
                "type", "class", "module", "implicit", "interface", &
                "abstract", "instantiate", "enum", "enumerator", "parameter", &
                "external", "intrinsic", "dimension", "allocatable")
            module_declaration_keyword = .true.
        case default
            module_declaration_keyword = .false.
        end select
    end function module_declaration_keyword

    recursive function parse_module(parser, arena) result(module_index)
        type(parser_state_t), intent(inout) :: parser
        type(ast_arena_t), intent(inout) :: arena
        integer :: module_index
        type(parser_prefix_buffer_t) :: prefix_buffer
        type(token_t) :: token
        character(len=:), allocatable :: module_name
        integer :: line, column
        integer, allocatable :: declaration_indices(:), procedure_indices(:)
        logical :: has_contains, in_contains_section

        token = parser%consume()
        line = token%line
        column = token%column

        token = parser%peek()
        ! Fortran has no reserved words: a module may be called common.
        if (token%kind == TK_IDENTIFIER .or. &
            (token%kind == TK_KEYWORD .and. token%line == line)) then
            token = parser%consume()
            module_name = token%text
        else
            module_name = "unnamed_module"
        end if

        allocate (declaration_indices(0))
        allocate (procedure_indices(0))
        has_contains = .false.
        in_contains_section = .false.

        call parse_module_body(parser, arena, prefix_buffer, &
            has_contains, in_contains_section, &
            declaration_indices, procedure_indices, &
            compact_end_keyword="endmodule", &
            paired_end_keyword="module")
        module_index = push_module_structured(arena, module_name, &
            declaration_indices, &
            procedure_indices, has_contains, &
            line, column)
    end function parse_module

    logical function is_module_procedure_statement(parser) result(is_mod_proc)
        type(parser_state_t), intent(in) :: parser
        logical :: found_token
        type(token_t) :: lookahead
        integer :: next_index
        integer :: token_count
        character(len=:), allocatable :: lowered

        is_mod_proc = .false.
        found_token = .false.
        token_count = parser%get_token_count()
        next_index = parser%current_token + 1

        do while (next_index <= token_count)
            lookahead = parser%get_token_at_index(next_index)
            select case (lookahead%kind)
            case (TK_WHITESPACE, TK_NEWLINE, TK_COMMENT)
                next_index = next_index + 1
                cycle
            case default
                found_token = .true.
                exit
            end select
        end do

        if (.not. found_token) return

        lowered = to_lower(trim(lookahead%text))
        if (lookahead%kind == TK_KEYWORD) then
            if (lowered == "procedure") then
                is_mod_proc = .true.
            end if
        end if
    end function is_module_procedure_statement

    integer function handle_enum_construct(parser, arena, keyword) &
            result(stmt_index)
        type(parser_state_t), intent(inout) :: parser
        type(ast_arena_t), intent(inout) :: arena
        character(len=*), intent(in) :: keyword
        type(token_t) :: token
        character(len=:), allocatable :: normalized_keyword
        character(len=:), allocatable :: error_msg
        character(len=:), allocatable :: lowered_text
        integer :: line, column

        stmt_index = 0
        normalized_keyword = trim(keyword)

        token = parser%consume()
        line = token%line
        column = token%column

        error_msg = "Unsupported Fortran feature: "//normalized_keyword// &
            " constructs are not supported"

        if (normalized_keyword == "enum") then
            do while (.not. parser%is_at_end())
                token = parser%peek()
                if (token%kind == TK_KEYWORD) then
                    lowered_text = to_lower(trim(token%text))
                    if (lowered_text == "end" .or. lowered_text == "endenum") then
                        token = parser%consume()
                        if (lowered_text == "end") then
                            if (.not. parser%is_at_end()) then
                                token = parser%peek()
                                if (token%kind == TK_KEYWORD) then
                                    lowered_text = to_lower(trim(token%text))
                                    if (lowered_text == "enum") then
                                        token = parser%consume()
                                    end if
                                end if
                            end if
                        end if
                        exit
                    end if
                end if
                token = parser%consume()
            end do
        else
            do while (.not. parser%is_at_end())
                token = parser%peek()
                if (token%kind == TK_NEWLINE .or. token%kind == TK_COMMENT) then
                    exit
                end if
                token = parser%consume()
            end do
        end if

        stmt_index = push_error_node(arena, error_msg, normalized_keyword, &
            line, column)
    end function handle_enum_construct

    function parse_visibility_statement(parser, arena) result(stmt_index)
        type(parser_state_t), intent(inout) :: parser
        type(ast_arena_t), intent(inout) :: arena
        integer :: stmt_index
        type(token_t) :: keyword_token, token
        logical :: is_private
        logical :: has_double_colon
        character(len=:), allocatable :: names(:)

        stmt_index = 0
        if (parser%is_at_end()) return

        keyword_token = parser%consume()
        is_private = to_lower(keyword_token%text) == "private"
        has_double_colon = .false.

        if (.not. parser%is_at_end()) then
            token = parser%peek()
            if (token%kind == TK_OPERATOR .and. token%text == "::") then
                token = parser%consume()
                has_double_colon = .true.
            end if
        end if

        do while (.not. parser%is_at_end())
            token = parser%peek()
            select case (token%kind)
            case (TK_IDENTIFIER)
                call append_name(names, token%text)
                token = parser%consume()
            case (TK_OPERATOR)
                if (token%text == ",") then
                    token = parser%consume()
                    cycle
                else if (token%text == "::" .and. .not. has_double_colon) then
                    token = parser%consume()
                    has_double_colon = .true.
                    cycle
                else
                    exit
                end if
            case (TK_NEWLINE)
                token = parser%consume()
                exit
            case (TK_COMMENT)
                exit
            case default
                exit
            end select
        end do

        if (allocated(names)) then
            stmt_index = push_visibility_statement(arena, is_private, names, &
                keyword_token%line, &
                keyword_token%column, &
                has_double_colon=has_double_colon)
        else
            stmt_index = push_visibility_statement(arena, is_private, &
                line=keyword_token%line, &
                column=keyword_token%column, &
                has_double_colon=has_double_colon)
        end if
    end function parse_visibility_statement

    function parse_namelist_statement(parser, arena) result(stmt_index)
        type(parser_state_t), intent(inout) :: parser
        type(ast_arena_t), intent(inout) :: arena
        integer :: stmt_index
        type(token_t) :: keyword_token
        character(len=:), allocatable :: group_name
        character(len=:), allocatable :: names(:)
        integer :: line, column
        logical :: has_group

        stmt_index = 0
        if (parser%is_at_end()) return

        keyword_token = parser%consume()
        line = keyword_token%line
        column = keyword_token%column

        has_group = consume_namelist_group(parser, group_name, names)
        if (.not. has_group) return

        if (allocated(names)) then
            stmt_index = push_namelist_statement(arena, group_name, names, &
                line, column)
        else
            stmt_index = push_namelist_statement(arena, group_name, line=line, &
                column=column)
        end if
    end function parse_namelist_statement

    ! Parse a simple implicit statement in module context
    subroutine parse_simple_implicit_in_module(parser, arena, stmt_index)
        type(parser_state_t), intent(inout) :: parser
        type(ast_arena_t), intent(inout) :: arena
        integer, intent(out) :: stmt_index

        stmt_index = parse_implicit_statement(parser, arena)
    end subroutine parse_simple_implicit_in_module

    subroutine handle_module_identifier_assignment(parser, arena, declaration_indices)
        type(parser_state_t), intent(inout) :: parser
        type(ast_arena_t), intent(inout) :: arena
        integer, allocatable, intent(inout) :: declaration_indices(:)
        type(token_t) :: id_token, eq_token, rhs_token
        integer :: target_index, rhs_index, assign_index
        character(len=:), allocatable :: assignment_op

        assign_index = 0
        id_token = parser%consume()

        eq_token = parser%peek()
        if (eq_token%kind /= TK_OPERATOR) return
        if (eq_token%text /= "=" .and. eq_token%text /= "=>") return

        eq_token = parser%consume()
        assignment_op = eq_token%text

        target_index = push_identifier(arena, id_token%text, id_token%line, &
            id_token%column)

        rhs_token = parser%peek()
        if (rhs_token%kind /= TK_NUMBER .and. rhs_token%kind /= TK_IDENTIFIER) then
            return
        end if

        rhs_token = parser%consume()
        if (rhs_token%kind == TK_IDENTIFIER) then
            rhs_index = push_identifier(arena, rhs_token%text, rhs_token%line, &
                rhs_token%column)
        else
            rhs_index = push_literal(arena, rhs_token%text, rhs_token%line, &
                rhs_token%column, LITERAL_STRING)
        end if

        if (rhs_index <= 0 .or. target_index <= 0) return

        if (.not. allocated(assignment_op)) assignment_op = "="
        assign_index = push_assignment(arena, target_index, rhs_index, &
            id_token%line, id_token%column, &
            operator_text=assignment_op)
        if (assign_index > 0) then
            declaration_indices = [declaration_indices, assign_index]
        end if
    end subroutine handle_module_identifier_assignment

    function parse_abstract_interface_in_module(parser, arena, prefix_buffer) &
            result(stmt_index)
        type(parser_state_t), intent(inout) :: parser
        type(ast_arena_t), intent(inout) :: arena
        type(parser_prefix_buffer_t), intent(inout) :: prefix_buffer
        integer :: stmt_index
        type(token_t) :: token, next_token
        integer :: lookahead_idx
        logical :: is_abstract_interface

        stmt_index = 0
        is_abstract_interface = .false.

        lookahead_idx = parser%current_token + 1
        do while (lookahead_idx <= size(parser%tokens))
            next_token = parser%tokens(lookahead_idx)
            select case (next_token%kind)
            case (TK_WHITESPACE, TK_NEWLINE, TK_COMMENT)
                lookahead_idx = lookahead_idx + 1
                cycle
            case (TK_KEYWORD, TK_IDENTIFIER)
                if (to_lower(trim(next_token%text)) == "interface") then
                    is_abstract_interface = .true.
                end if
                exit
            case default
                exit
            end select
        end do

        if (is_abstract_interface) then
            token = parser%consume()
            stmt_index = parse_interface_block(parser, arena, prefix_buffer, &
                is_abstract=.true.)
        end if
    end function parse_abstract_interface_in_module

    logical function is_separate_module_procedure_start(parser) result(is_sep_proc)
        ! Check if current position starts a separate module procedure definition
        ! Pattern: module procedure <identifier> (not module procedure :: ...)
        type(parser_state_t), intent(in) :: parser
        integer :: idx
        type(token_t) :: token
        character(len=:), allocatable :: lowered
        logical :: found_procedure, found_identifier

        is_sep_proc = .false.
        found_procedure = .false.
        found_identifier = .false.
        idx = parser%current_token + 1

        ! Skip whitespace after module
        do while (idx <= parser%get_token_count())
            token = parser%get_token_at_index(idx)
            if (token%kind /= TK_WHITESPACE .and. token%kind /= TK_NEWLINE) exit
            idx = idx + 1
        end do

        if (idx > parser%get_token_count()) return

        ! Check for procedure keyword
        token = parser%get_token_at_index(idx)
        if (token%kind /= TK_KEYWORD) return
        lowered = to_lower(trim(token%text))
        if (lowered /= "procedure") return
        found_procedure = .true.
        idx = idx + 1

        ! Skip whitespace after procedure
        do while (idx <= parser%get_token_count())
            token = parser%get_token_at_index(idx)
            if (token%kind /= TK_WHITESPACE .and. token%kind /= TK_NEWLINE) exit
            idx = idx + 1
        end do

        if (idx > parser%get_token_count()) return

        ! Check next token - if it is identifier (not :: or (), this is
        ! a separate module procedure definition
        token = parser%get_token_at_index(idx)
        if (token%kind == TK_IDENTIFIER .or. token%kind == TK_KEYWORD) then
            ! This is module procedure <name> - a separate module procedure
            is_sep_proc = .true.
        else if (token%kind == TK_OPERATOR) then
            ! If :: or ( follows, this is NOT a separate module procedure
            ! module procedure :: name1, name2 is interface declaration
            ! module procedure(iface) is procedure declaration
            is_sep_proc = .false.
        end if
    end function is_separate_module_procedure_start

    function parse_separate_module_procedure(parser, arena, prefix_buffer) &
        result(proc_index)
        ! Parse a separate module procedure definition
        ! ISO/IEC 1539-1:2008 Section 12.6.2.5
        ! Syntax: module procedure <name>
        !             <body>
        !         end procedure [<name>]
        type(parser_state_t), intent(inout) :: parser
        type(ast_arena_t), intent(inout) :: arena
        type(parser_prefix_buffer_t), intent(inout) :: prefix_buffer
        integer :: proc_index

        type(token_t) :: token
        character(len=:), allocatable :: procedure_name
        integer :: line, column
        integer, allocatable :: body_indices(:)
        character(len=16), allocatable :: prefix_keywords(:)
        character(len=16), allocatable :: stored(:)
        logical :: infer_recursive

        proc_index = 0
        infer_recursive = .false.

        ! Get any accumulated prefix keywords
        call prefix_buffer%get_all(stored)
        if (allocated(stored) .and. size(stored) > 0) then
            allocate (prefix_keywords(size(stored) + 1))
            prefix_keywords(1:size(stored)) = stored
            prefix_keywords(size(stored) + 1) = "module"
        else
            allocate (prefix_keywords(1))
            prefix_keywords(1) = "module"
        end if
        call prefix_buffer%clear()

        ! Consume module keyword
        token = parser%consume()
        line = token%line
        column = token%column

        ! Skip whitespace
        do while (.not. parser%is_at_end())
            token = parser%peek()
            if (token%kind /= TK_WHITESPACE) exit
            token = parser%consume()
        end do

        ! Consume procedure keyword
        token = parser%peek()
        if (token%kind /= TK_KEYWORD) return
        if (to_lower(trim(token%text)) /= "procedure") return
        token = parser%consume()

        ! Skip whitespace
        do while (.not. parser%is_at_end())
            token = parser%peek()
            if (token%kind /= TK_WHITESPACE) exit
            token = parser%consume()
        end do

        ! Get procedure name
        token = parser%peek()
        if (token%kind /= TK_IDENTIFIER .and. token%kind /= TK_KEYWORD) then
            proc_index = push_error_node(arena, "Expected procedure name after " &
                                         //"module procedure", &
                                         line=line, column=column)
            return
        end if
        procedure_name = trim(token%text)
        token = parser%consume()

        ! Fortran 2018 R1505: an mp-subprogram-stmt is
        !     MODULE PROCEDURE procedure-name
        ! with no dummy argument list. The characteristics come from the
        ! module procedure interface body, so repeating them here is invalid.
        do while (.not. parser%is_at_end())
            token = parser%peek()
            if (token%kind /= TK_WHITESPACE) exit
            token = parser%consume()
        end do
        token = parser%peek()
        if (token%kind == TK_OPERATOR .and. token%text == "(") then
            call parser%error_at_token( &
                "MODULE PROCEDURE statement for '"//procedure_name// &
                "' must not have a dummy argument list", token, &
                suggestion="write 'module procedure "//procedure_name// &
                "' without arguments")
            proc_index = push_error_node(arena, &
                                  "MODULE PROCEDURE statement for '"//procedure_name// &
                                         "' must not have a dummy argument list", &
                                         line=line, column=column)
            return
        end if

        ! Parse the procedure body until end procedure
        call parse_procedure_body(parser, arena, procedure_name, "procedure", &
                                  body_indices, infer_recursive)

        ! Create subroutine def node with module prefix
        ! Note: module procedure has no parameters - they come from the interface
        proc_index = push_subroutine_def(arena, procedure_name, &
                                         body_indices=body_indices, &
                                         line=line, column=column, &
                                         prefix_keywords=prefix_keywords)
    end function parse_separate_module_procedure

end module parser_module_structures_module
