module parser_dimension_statements_module
    use lexer_core, only: token_t, TK_IDENTIFIER, TK_KEYWORD, TK_OPERATOR, &
        & TK_WHITESPACE, TK_COMMENT, TK_NEWLINE, to_lower
    use parser_state_module, only: parser_state_t
    use ast_arena_modern, only: ast_arena_t
    use ast_nodes_data, only: declaration_node
    use parser_declaration_attributes_module, only: parse_array_dimensions
    use parser_type_hooks_module, only: register_type_annotation, &
        & update_type_annotation_entry
    use parser_entity_split_module, only: find_declaration_of, &
                                          split_declared_entity
    implicit none
    private

            public :: parse_dimension_statement

        contains

            integer function parse_dimension_statement(parser, arena) result(decl_index)
                type(parser_state_t), intent(inout) :: parser
                type(ast_arena_t), intent(inout) :: arena
                type(token_t) :: token
                character(len=:), allocatable :: var_name
                character(len=:), allocatable :: lowered_keyword
                integer, allocatable :: dimension_indices(:)
                integer :: applied_index

                decl_index = 0
                if (parser%is_at_end()) return

                call skip_trivia(parser)

                if (.not. parser%is_at_end()) then
                    token = parser%peek()
                    if (token%kind == TK_KEYWORD) then
                        lowered_keyword = to_lower(token%text)
                        if (trim(lowered_keyword) == "dimension") then
                            token = parser%consume()
                            call skip_trivia(parser)
                        end if
                    end if
                end if

                if (.not. parser%is_at_end()) then
                    token = parser%peek()
                    if (token%kind == TK_OPERATOR .and. token%text == "::") then
                        token = parser%consume()
                        call skip_trivia(parser)
                    end if
                end if

                do
                    if (parser%is_at_end()) exit

                    token = parser%peek()
                    if (token%kind == TK_OPERATOR .and. token%text == ",") then
                        token = parser%consume()
                        call skip_trivia(parser)
                        cycle
                    end if

                    if (.not. token_is_identifier(token)) exit
                    token = parser%consume()
                    var_name = adjustl(trim(token%text))

                    call skip_trivia(parser)
                    if (parser%is_at_end()) exit

                    token = parser%peek()
                    if (token%kind /= TK_OPERATOR .or. token%text /= "(") exit
                    token = parser%consume()

                    call parse_array_dimensions(parser, arena, dimension_indices)
                    applied_index = apply_dimension_to_variable(arena, var_name, dimension_indices)
                    if (allocated(dimension_indices)) deallocate (dimension_indices)
                    ! An entity declared earlier is already listed in its
                    ! scoping unit, so only a new declaration is returned.
                    if (applied_index > 0 .and. decl_index <= 0) then
                        decl_index = applied_index
                    else if (applied_index < 0 .and. decl_index == 0) then
                        decl_index = -1
                    end if

                    call skip_trivia(parser)
                    if (parser%is_at_end()) exit

                    token = parser%peek()
                    if (.not. (token%kind == TK_OPERATOR .and. token%text == ",")) exit
                    token = parser%consume()
                    call skip_trivia(parser)
                end do
            end function parse_dimension_statement

            subroutine skip_trivia(parser)
                type(parser_state_t), intent(inout) :: parser
                type(token_t) :: token

                do while (.not. parser%is_at_end())
                    token = parser%peek()
                    select case (token%kind)
                    case (TK_WHITESPACE, TK_COMMENT, TK_NEWLINE)
                        token = parser%consume()
                    case default
                        exit
                    end select
                end do
            end subroutine skip_trivia

            logical function token_is_identifier(token) result(is_ident)
                type(token_t), intent(in) :: token
                is_ident = (token%kind == TK_IDENTIFIER .or. token%kind == TK_KEYWORD)
            end function token_is_identifier

            integer function apply_dimension_to_variable(arena, name, dimension_indices) &
                    result(idx_result)
                type(ast_arena_t), intent(inout) :: arena
                character(len=*), intent(in) :: name
                integer, intent(in) :: dimension_indices(:)
                character(len=:), allocatable :: target
                type(declaration_node) :: entity
                integer :: idx

                idx_result = 0
                target = adjustl(trim(name))

                idx = find_declaration_of(arena, target)
                if (idx > 0) then
                    call split_declared_entity(arena, idx, target)
                    select type (decl => arena%entries(idx)%node)
                        type is (declaration_node)
                        entity = decl
                    end select
                    call apply_dimension_single(arena, idx, entity, target, &
                                                dimension_indices)
                    idx_result = -1
                    return
                end if

                idx_result = create_dimension_declaration(arena, name, dimension_indices)
            end function apply_dimension_to_variable

            integer function create_dimension_declaration(arena, name, dimension_indices) &
                    result(new_index)
                type(ast_arena_t), intent(inout) :: arena
                character(len=*), intent(in) :: name
                integer, intent(in) :: dimension_indices(:)
                type(declaration_node) :: decl
                character(len=:), allocatable :: annotation_names(:)

                decl%type_name = ""
                decl%var_name = adjustl(trim(name))
                decl%is_multi_declaration = .false.
                decl%is_array = .true.
                if (size(dimension_indices) > 0) then
                    allocate (decl%dimension_indices(size(dimension_indices)))
                    decl%dimension_indices = dimension_indices
                else
                    allocate (decl%dimension_indices(0))
                end if

                call arena%push(decl, "declaration", 0)
                new_index = arena%size
                allocate (character(len=len_trim(name)) :: annotation_names(1))
                annotation_names(1) = adjustl(trim(name))
                call register_type_annotation(new_index, "", annotation_names)
            end function create_dimension_declaration

            subroutine apply_dimension_single(arena, decl_index, decl, target, &
                    dimension_indices)
                type(ast_arena_t), intent(inout) :: arena
                integer, intent(in) :: decl_index
                type(declaration_node), intent(inout) :: decl
                character(len=*), intent(in) :: target
                integer, intent(in) :: dimension_indices(:)

                ! A DIMENSION statement applied to an entity that was already
                ! initialized or already had a shape hides a conflict
                ! ("Dimensions specified for m after its initialisation").
                ! Record it so drivers can diagnose.
                if (decl%has_initializer .or. decl%is_array) then
                    decl%shape_was_overridden = .true.
                end if
                call set_declaration_dimensions(decl, dimension_indices)
                decl%var_name = target
                decl%is_multi_declaration = .false.
                if (allocated(decl%var_names)) deallocate (decl%var_names)
                arena%entries(decl_index)%node = decl
                call update_type_annotation_entry(decl_index, [target], &
                    dimension_indices=dimension_indices)
            end subroutine apply_dimension_single

            subroutine set_declaration_dimensions(decl, dimension_indices)
                type(declaration_node), intent(inout) :: decl
                integer, intent(in) :: dimension_indices(:)
                integer :: n

                decl%is_array = .true.
                if (allocated(decl%dimension_indices)) then
                    deallocate (decl%dimension_indices)
                end if
                if (size(dimension_indices) > 0) then
                    allocate (decl%dimension_indices(size(dimension_indices)))
                    decl%dimension_indices = dimension_indices
                else
                    allocate (decl%dimension_indices(0))
                end if

                ! Only set allocatable for deferred dimensions if not a parameter constant
                ! (parameters cannot be allocatable - fixes issue #1810)
                decl%is_allocatable = .false.
                if (.not. decl%is_parameter) then
                    do n = 1, size(dimension_indices)
                        if (dimension_indices(n) == 0) then
                            decl%is_allocatable = .true.
                            exit
                        end if
                    end do
                end if
            end subroutine set_declaration_dimensions

        end module parser_dimension_statements_module
