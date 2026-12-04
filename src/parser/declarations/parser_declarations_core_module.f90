module parser_declarations_core_module
    use lexer_core, only: token_t, TK_IDENTIFIER, TK_KEYWORD, TK_NEWLINE, TK_NUMBER, &
                          TK_WHITESPACE, TK_COMMENT, TK_OPERATOR, to_lower
    use parser_state_module, only: parser_state_t
    use ast_arena_modern, only: ast_arena_t
    use parser_declarations_construction_module, only: add_single_declaration, &
                                                       emit_multi_declaration, &
                                          handle_complex_initializer, apply_codimensions
    use parser_declarations_type_spec_support_module, only: type_specifier_t
    use parser_declarations_type_spec_module, only: parse_type_specifier
    use parser_result_types, only: parse_result_t, error_parse_result
    use error_handling, only: ERROR_PARSER
    use parser_expressions_module, only: parse_comparison
    use parser_declaration_attributes_module, only: parse_declaration_attributes, &
                                              parse_array_dimensions, parse_coarray_spec
    use declaration_attribute_utils, only: declaration_attribute_info_t
    use parser_utilities, only: peek_next_nontrivial_token
    use parser_keyword_disambiguation_module, only: looks_like_implicit_statement
    use ast_nodes_data, only: declaration_node
    implicit none
    private

    public :: parse_declaration
    public :: entity_char_length
    public :: parse_save_statement
    public :: parse_array_dimensions
    public :: skip_declaration_separator
    public :: procedure_decl_has_attributes

contains

    integer function parse_save_statement(parser, arena) result(stmt_index)
        type(parser_state_t), intent(inout) :: parser
        type(ast_arena_t), intent(inout) :: arena
        type(token_t) :: token
        character(len=:), allocatable :: name
        integer :: idx, name_idx

        stmt_index = 0
        token = parser%consume()
        call skip_save_trivia(parser)
        token = parser%peek()
        if (token%text == "::") then
            token = parser%consume()
            call skip_save_trivia(parser)
        end if

        do while (.not. parser%is_at_end())
            token = parser%peek()
            if (token%kind == TK_OPERATOR .and. trim(token%text) == "/") then
                token = parser%consume()
                call skip_save_trivia(parser)
                token = parser%peek()
                if (token%kind == TK_IDENTIFIER .or. token%kind == TK_KEYWORD) then
                    token = parser%consume()
                    call skip_save_trivia(parser)
                    token = parser%peek()
                    if (token%kind == TK_OPERATOR .and. trim(token%text) == "/") then
                        token = parser%consume()
                    end if
                end if
                call skip_save_trivia(parser)
                token = parser%peek()
                if (token%text /= ",") exit
                token = parser%consume()
                call skip_save_trivia(parser)
                cycle
            end if
            if (token%kind /= TK_IDENTIFIER .and. token%kind /= TK_KEYWORD) exit
            name = to_lower(trim(token%text))
            token = parser%consume()

            do idx = arena%size, 1, -1
                if (.not. allocated(arena%entries(idx)%node)) cycle
                select type (decl => arena%entries(idx)%node)
                type is (declaration_node)
                    if (allocated(decl%var_name)) then
                        if (to_lower(trim(decl%var_name)) == name) then
                            decl%is_save = .true.
                            if (stmt_index == 0) stmt_index = idx
                        end if
                    end if
                    if (decl%is_multi_declaration .and. allocated(decl%var_names)) then
                        do name_idx = 1, size(decl%var_names)
                            if (to_lower(trim(decl%var_names(name_idx))) == name) then
                                decl%is_save = .true.
                                if (stmt_index == 0) stmt_index = idx
                                exit
                            end if
                        end do
                    end if
                end select
            end do

            call skip_save_trivia(parser)
            token = parser%peek()
            if (token%text /= ",") exit
            token = parser%consume()
            call skip_save_trivia(parser)
        end do
    end function parse_save_statement

    subroutine skip_save_trivia(parser)
        type(parser_state_t), intent(inout) :: parser
        type(token_t) :: token

        do while (.not. parser%is_at_end())
            token = parser%peek()
            if (token%kind == TK_WHITESPACE .or. token%kind == TK_COMMENT) then
                token = parser%consume()
            else
                exit
            end if
        end do
    end subroutine skip_save_trivia

    function parse_declaration(parser, arena) result(decl_index)
        type(parser_state_t), intent(inout) :: parser
        type(ast_arena_t), intent(inout) :: arena
        integer :: decl_index

        type(type_specifier_t) :: type_spec
        type(declaration_attribute_info_t) :: attr_info
        type(token_t) :: identifier_token
        integer :: initializer_index
        integer, allocatable :: local_dimension_indices(:)
        integer, allocatable :: local_codimension_indices(:)
        logical :: has_local_dimensions
        character(len=:), allocatable :: var_name
        logical :: handled_multi
        logical :: had_double_colon

        decl_index = 0
        type_spec = parse_type_specifier(parser, arena)
        if (.not. allocated(type_spec%type_name)) then
            return
        end if

        call parse_declaration_attributes(parser, arena, attr_info)
        had_double_colon = skip_declaration_separator(parser)

        ! F2018 R1526: a procedure declaration that carries any proc-attr-spec
        ! (e.g. POINTER, NOPASS) must separate them from the entity list with
        ! '::'.  Accepting a missing separator silently turns the first entity
        ! name into part of the attribute stream (gfortran.dg proc_ptr_comp_3).
        if (.not. had_double_colon) then
            if (procedure_decl_has_attributes(type_spec, attr_info)) then
                call parser%error_at_token("Expected '::' in procedure declaration", &
                                           parser%peek())
            end if
        end if

        identifier_token = parser%consume()
        if (identifier_token%kind /= TK_IDENTIFIER) then
            if (.not. try_promote_keyword_identifier(parser, identifier_token, &
                                                     had_double_colon)) then
                return
            end if
        end if

        var_name = identifier_token%text
        call parse_variable_dimensions(parser, arena, local_dimension_indices, &
                                       has_local_dimensions)
        ! character line*80 gives this entity its own length.
        block
            character(len=64) :: own_length

            own_length = entity_char_length(parser)
            if (len_trim(own_length) > 0 .and. &
                to_lower(trim(type_spec%base_keyword)) == "character") &
                type_spec%type_name = "character(len="//trim(own_length)//")"
        end block
        call parse_coarray_spec(parser, arena, local_codimension_indices)
        ! A list whose first entity has its own coarray-spec is parsed by
        ! parse_multi_declaration, which keeps each entity's cobounds.
        handled_multi = .false.
        if (.not. allocated(local_codimension_indices)) &
            handled_multi = handle_multi_variable_declaration( &
                            parser, arena, type_spec, attr_info, identifier_token, &
                            decl_index, has_local_dimensions, local_dimension_indices)
        if (handled_multi) then
            call apply_codimensions(arena, decl_index, attr_info)
            if (decl_index > 0 .and. decl_index <= arena%size) then
                if (arena%has_node_at(decl_index)) then
                    if (allocated(arena%entries(decl_index)%node)) then
                        arena%entries(decl_index)%node%line = type_spec%line
                        arena%entries(decl_index)%node%column = type_spec%column
                    end if
                end if
            end if
            call attach_declaration_type_parameters(arena, decl_index, type_spec)
            return
        end if

        initializer_index = parse_variable_initializer(parser, arena, type_spec)
        call validate_entity_attributes(parser, attr_info, has_local_dimensions, &
                                        initializer_index, identifier_token)

        if (has_local_dimensions .and. allocated(local_dimension_indices)) then
            decl_index = add_single_declaration( &
                         arena, type_spec, attr_info, var_name, initializer_index, &
                         .true., local_dimension_indices)
        else
            decl_index = add_single_declaration( &
                         arena, type_spec, attr_info, var_name, initializer_index, &
                         .false.)
        end if
        call apply_codimensions(arena, decl_index, attr_info, &
                                local_codimension_indices)

        if (decl_index > 0 .and. decl_index <= arena%size) then
            if (arena%has_node_at(decl_index)) then
                if (allocated(arena%entries(decl_index)%node)) then
                    arena%entries(decl_index)%node%line = type_spec%line
                    arena%entries(decl_index)%node%column = type_spec%column
                end if
            end if
        end if
        call attach_declaration_type_parameters(arena, decl_index, type_spec)
    end function parse_declaration

    ! Issue #2952: keep the derived-type parameter actuals of an entity
    ! declaration, e.g. `type(box_t(3, 8)) :: a`, on the declaration node.
    subroutine attach_declaration_type_parameters(arena, decl_index, type_spec)
        type(ast_arena_t), intent(inout) :: arena
        integer, intent(in) :: decl_index
        type(type_specifier_t), intent(in) :: type_spec

        if (decl_index <= 0) return
        if (.not. allocated(type_spec%derived_parameter_nodes)) return
        if (size(type_spec%derived_parameter_nodes) == 0) return
        if (.not. arena%has_node_at(decl_index)) return

        select type (node => arena%entries(decl_index)%node)
        type is (declaration_node)
            node%type_param_indices = type_spec%derived_parameter_nodes
        end select
    end subroutine attach_declaration_type_parameters

    ! Attribute rules that the attr-spec list alone cannot decide because they
    ! also depend on the entity's array spec or its initializer.
    subroutine validate_entity_attributes(parser, attr_info, has_local_dims, &
                                          initializer_index, entity_token)
        type(parser_state_t), intent(inout) :: parser
        type(declaration_attribute_info_t), intent(in) :: attr_info
        logical, intent(in) :: has_local_dims
        integer, intent(in) :: initializer_index
        type(token_t), intent(in) :: entity_token

        logical :: is_array

        ! F2023 C8xx: an entity declared EXTERNAL is a procedure, so it has no
        ! object to initialize.
        if (attr_info%is_external) then
            if (initializer_index > 0) then
                call parser%error_at_token( &
                    "EXTERNAL attribute conflicts with initialization", &
                    entity_token)
                return
            end if
        end if

        ! F2023 C830: CONTIGUOUS requires an array pointer or an assumed-shape
        ! array. Only the unambiguous scalar case is rejected here.
        is_array = has_local_dims .or. attr_info%has_global_dimensions
        if (attr_info%is_contiguous) then
            if (.not. is_array) then
                call parser%error_at_token( &
                    "CONTIGUOUS attribute requires an array", entity_token)
            end if
        end if
    end subroutine validate_entity_attributes

    function skip_declaration_separator(parser) result(had_double_colon)
        type(parser_state_t), intent(inout) :: parser
        logical :: had_double_colon
        type(token_t) :: token

        had_double_colon = .false.
        token = parser%peek()
        if (token%text == "::") then
            token = parser%consume()
            had_double_colon = .true.
        end if

        do while (.not. parser%is_at_end())
            token = parser%peek()
            if (token%kind == TK_NEWLINE) then
                token = parser%consume()
            else
                exit
            end if
        end do
    end function skip_declaration_separator

    ! True when a procedure declaration carries one or more proc-attr-specs.
    ! F2018 R1526 requires '::' to separate the attribute list from the entity
    ! list whenever any attribute is present; a bare 'procedure() name' with no
    ! attributes does not need the separator.
    logical function procedure_decl_has_attributes(type_spec, attr_info) result(has)
        type(type_specifier_t), intent(in) :: type_spec
        type(declaration_attribute_info_t), intent(in) :: attr_info

        has = .false.
        if (.not. allocated(type_spec%base_keyword)) return
        if (to_lower(trim(type_spec%base_keyword)) /= "procedure") return

        has = attr_info%is_allocatable .or. attr_info%is_pointer .or. &
              attr_info%is_target .or. attr_info%is_parameter .or. &
              attr_info%is_external .or. attr_info%is_optional .or. &
              attr_info%is_save .or. attr_info%is_value .or. &
              attr_info%is_pass .or. attr_info%is_nopass .or. &
              attr_info%has_intent .or. attr_info%has_global_dimensions
    end function procedure_decl_has_attributes

    logical function handle_multi_variable_declaration(parser, arena, type_spec, &
                                                       attr_info, first_token, &
             decl_index, has_first_dimensions, first_dimension_indices) result(is_multi)
        type(parser_state_t), intent(inout) :: parser
        type(ast_arena_t), intent(inout) :: arena
        type(type_specifier_t), intent(in) :: type_spec
        type(declaration_attribute_info_t), intent(in) :: attr_info
        type(token_t), intent(in) :: first_token
        integer, intent(out) :: decl_index
        logical, intent(in), optional :: has_first_dimensions
        integer, allocatable, intent(in), optional :: first_dimension_indices(:)
        character(len=64), allocatable :: var_names(:)
        integer, allocatable :: entity_dimension_indices(:)
        integer :: var_count
        type(token_t) :: token
        type(declaration_attribute_info_t) :: multi_attr_info
        logical :: first_has_dimensions, has_entity_dimensions

        decl_index = 0
        is_multi = .false.

        first_has_dimensions = .false.
        if (present(has_first_dimensions)) first_has_dimensions = &
            has_first_dimensions

        if (parser%is_at_end()) then
            return
        end if

        token = parser%peek()
        if (token%text /= ",") then
            return
        end if

        allocate (var_names(10))
        var_names = ""
        var_count = 1
        var_names(1) = trim(first_token%text)

        do while (.not. parser%is_at_end())
            token = parser%peek()
            if (token%text /= ",") then
                exit
            end if

            token = parser%consume()
            if (parser%is_at_end()) then
                exit
            end if
            token = parser%consume()

            ! A trailing free-form continuation marker can survive the
            ! frontend's token normalization when a declaration is split
            ! immediately after a comma.  It is syntax, not an entity name;
            ! skip it before consuming the next declarator.
            do while (trim(token%text) == '&')
                if (parser%is_at_end()) exit
                token = parser%consume()
            end do
            if (token%kind /= TK_IDENTIFIER) then
                if (.not. try_promote_keyword_identifier(parser, token, &
                                                         .true.)) then
                    exit
                end if
            end if

            if (first_has_dimensions) then
               call parse_variable_dimensions(parser, arena, entity_dimension_indices, &
                                               has_entity_dimensions)
                if (.not. has_entity_dimensions) then
                    return
                end if
            end if

            var_count = var_count + 1
            if (var_count > size(var_names)) then
                call grow_var_name_buffer(var_names)
            end if
            var_names(var_count) = trim(token%text)
        end do

        multi_attr_info = attr_info
        if (first_has_dimensions .and. present(first_dimension_indices)) then
            multi_attr_info%has_global_dimensions = .true.
            if (allocated(multi_attr_info%global_dimension_indices)) then
                deallocate (multi_attr_info%global_dimension_indices)
            end if
            allocate (multi_attr_info%global_dimension_indices, &
                      source=first_dimension_indices)
        end if
        decl_index = emit_multi_declaration( &
                     arena, type_spec, multi_attr_info, var_names(1:var_count))
        if (decl_index > 0) then
            is_multi = .true.
        end if

        block
            character(len=64), allocatable :: temp(:)
            call move_alloc(var_names, temp)
        end block
    end function handle_multi_variable_declaration

    subroutine grow_var_name_buffer(var_names)
        character(len=64), allocatable, intent(inout) :: var_names(:)
        character(len=64), allocatable :: temp(:)
        integer :: old_size

        old_size = size(var_names)
        allocate (temp(old_size * 2))
        temp = ""
        temp(1:old_size) = var_names
        call move_alloc(temp, var_names)
    end subroutine grow_var_name_buffer

    subroutine parse_variable_dimensions(parser, arena, dimension_indices, &
                                         has_dimensions)
        type(parser_state_t), intent(inout) :: parser
        type(ast_arena_t), intent(inout) :: arena
        integer, allocatable, intent(inout) :: dimension_indices(:)
        logical, intent(out) :: has_dimensions
        type(token_t) :: token

        has_dimensions = .false.
        if (allocated(dimension_indices)) then
            block
                integer, allocatable :: temp(:)
                call move_alloc(dimension_indices, temp)
            end block
        end if

        if (parser%is_at_end()) then
            return
        end if

        token = parser%peek()
        if (token%text /= "(") then
            return
        end if

        token = parser%consume()
        call parse_array_dimensions(parser, arena, dimension_indices)
        if (allocated(dimension_indices)) then
            has_dimensions = size(dimension_indices) > 0
        end if
    end subroutine parse_variable_dimensions

    integer function parse_variable_initializer(parser, arena, type_spec) &
        result(initializer_index)
        type(parser_state_t), intent(inout) :: parser
        type(ast_arena_t), intent(inout) :: arena
        type(type_specifier_t), intent(in) :: type_spec
        type(token_t) :: token

        initializer_index = 0

        if (parser%is_at_end()) then
            return
        end if

        token = parser%peek()
        if (token%text == "=" .or. token%text == "=>") then
            token = parser%consume()
            if (type_spec%base_keyword == "complex") then
                initializer_index = handle_complex_initializer( &
                                    parser, arena, type_spec%base_keyword)
            else
                initializer_index = parse_comparison(parser, arena)
            end if
        end if
    end function parse_variable_initializer

    logical function try_promote_keyword_identifier(parser, token, any_keyword) &
        result(promoted)
        type(parser_state_t), intent(inout) :: parser
        type(token_t), intent(inout) :: token
        ! Fortran has no reserved words: after '::' or a comma in an entity
        ! list every keyword token is an entity name.
        logical, intent(in), optional :: any_keyword
        type(token_t) :: next_token
        character(len=:), allocatable :: lowered
        character(len=:), allocatable :: next_lower
        integer :: index
        type(parser_state_t) :: parser_copy

        promoted = .false.
        if (token%kind /= TK_KEYWORD) then
            return
        end if

        lowered = to_lower(trim(token%text))
        if (present(any_keyword)) then
            if (any_keyword) lowered = ""
        end if

        select case (lowered)
        case ("")
            ! Promoted unconditionally.
        case ("end")
            next_token = peek_next_nontrivial_token(parser)
            if (next_token%kind == TK_KEYWORD) then
                next_lower = to_lower(trim(next_token%text))
                select case (next_lower)
                case ("type", "module", "subroutine", "function", "program", &
                      "interface", "procedure", "select", "if", "do", &
                      "forall", "where", "associate", "block", "team", &
                      "critical", "blockdata")
                    return
                end select
            end if
        case ("double")
            next_token = parser%get_token_at_index(parser%current_token + 1)
            next_lower = to_lower(trim(next_token%text))
            if (trim(next_lower) == "precision") return
        case ("in", "out", "inout", "data")
            ! Contextual keywords can act as identifiers within declarations
        case ("stop", "call", "cycle", "exit", "return", "error", "continue", "goto", &
              "go", "entry", "select", "contains", "else", "dimension", &
              "common", "program", "module", "if", "format", &
              "read", "write", "print", "open", "close", "inquire", &
              "backspace", "rewind", "endfile")
            ! Allow executable keywords in identifier positions
        case ("implicit")
            parser_copy = parser
            if (parser_copy%current_token > 1) then
                parser_copy%current_token = parser_copy%current_token - 1
            end if
            if (looks_like_implicit_statement(parser_copy)) then
                return
            end if
        case default
            return
        end select

        if (.not. associated(parser%tokens)) then
            return
        end if

        index = parser%current_token - 1
        if (index < 1 .or. index > size(parser%tokens)) then
            return
        end if

        parser%tokens(index)%kind = TK_IDENTIFIER
        token%kind = TK_IDENTIFIER
        promoted = .true.
    end function try_promote_keyword_identifier

    ! The *char-length of one entity-decl (F2023 R803): a number, (expr), (*)
    ! or (:). Empty when the entity has none.
    function entity_char_length(parser) result(length_text)
        type(parser_state_t), intent(inout) :: parser
        character(len=64) :: length_text
        type(token_t) :: token
        integer :: depth

        length_text = ''
        if (parser%is_at_end()) return
        token = parser%peek()
        if (token%text /= "*") return
        token = parser%get_token_at_index(parser%current_token + 1)
        if (token%kind == TK_NUMBER) then
            token = parser%consume()
            token = parser%consume()
            length_text = trim(token%text)
            return
        end if
        if (token%text /= "(") return
        token = parser%consume()
        token = parser%consume()
        depth = 1
        do while (.not. parser%is_at_end())
            token = parser%consume()
            if (token%text == "(") depth = depth + 1
            if (token%text == ")") then
                depth = depth - 1
                if (depth == 0) exit
            end if
            length_text = trim(length_text)//trim(token%text)
        end do
    end function entity_char_length

end module parser_declarations_core_module
