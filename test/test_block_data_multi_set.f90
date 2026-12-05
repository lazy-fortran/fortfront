program test_block_data_multi_set
    ! DATA a /1/, b /2/ in a BLOCK DATA unit parses into one data_statement_node
    ! per object-value set. Only the first used to reach the unit's body, so
    ! b kept no initial value.
    use frontend_core, only: lex_source
    use frontend_parsing, only: parse_tokens
    use lexer_core, only: token_t
    use ast_arena_modern, only: ast_arena_t, create_ast_arena
    use ast_nodes_data, only: block_data_node
    use ast_nodes_misc, only: data_statement_node
    implicit none

    character(len=*), parameter :: nl = new_line('a')
    character(len=*), parameter :: src = &
                                   'block data init'//nl// &
                                   '  integer :: a(2), b, c'//nl// &
                                   '  common /blk/ a, b, c'//nl// &
                                   '  data a /2*7/, b /3/'//nl// &
                                   '  data c /4/'//nl// &
                                   'end block data'//nl
    character(len=:), allocatable :: error_msg
    type(token_t), allocatable :: tokens(:)
    type(ast_arena_t) :: arena
    integer :: prog_index, i, j, data_count

    arena = create_ast_arena()
    call lex_source(src, tokens, error_msg)
    if (len_trim(error_msg) > 0) error stop 'lex failed'
    call parse_tokens(tokens, arena, prog_index, error_msg)
    if (len_trim(error_msg) > 0) error stop 'parse failed'

    data_count = -1
    do i = 1, arena%size
        if (.not. allocated(arena%entries(i)%node)) cycle
        select type (n => arena%entries(i)%node)
        type is (block_data_node)
            data_count = 0
            do j = 1, size(n%statement_indices)
                select type (s => arena%entries(n%statement_indices(j))%node)
                type is (data_statement_node)
                    data_count = data_count + 1
                end select
            end do
        end select
    end do
    if (data_count /= 3) then
        print *, 'FAIL: expected 3 DATA sets in the BLOCK DATA body, found', &
            data_count
        error stop 1
    end if
    print *, 'PASS: every DATA set of a BLOCK DATA unit reaches its body'
end program test_block_data_multi_set
