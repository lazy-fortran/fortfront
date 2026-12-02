program test_nonblock_do
    use, intrinsic :: iso_fortran_env, only: error_unit
    use fortfront_compiler, only: compiler_frontend_options_t, &
                             compiler_frontend_result_t, compile_frontend_from_string, &
                                  INPUT_MODE_STANDARD
    use ast_arena_modern, only: ast_arena_t
    use ast_nodes_core, only: program_node
    use ast_nodes_loops, only: do_loop_node
    implicit none
    type(compiler_frontend_options_t) :: options
    type(compiler_frontend_result_t) :: result
    integer, allocatable :: loops(:)
    integer :: inner

    options%input_mode = INPUT_MODE_STANDARD

    ! Two DOs share the terminal statement 10, a third ends on a labeled
    ! END DO and a fourth uses the comma form with an action statement.
    call compile_frontend_from_string( &
        'program p'//new_line('a')// &
        '  integer :: i, j, s'//new_line('a')// &
        '  s = 0'//new_line('a')// &
        '  do 10 i = 1, 3'//new_line('a')// &
        '    do 10 j = 1, 2'//new_line('a')// &
        '      s = s + i*j'//new_line('a')// &
        '10 continue'//new_line('a')// &
        '  do 20 i = 1, 5'//new_line('a')// &
        '    if (i == 3) goto 20'//new_line('a')// &
        '    s = s + 1'//new_line('a')// &
        '20 end do'//new_line('a')// &
        '  do 30, i = 1, 2'//new_line('a')// &
        '30 s = s + 1'//new_line('a')// &
        '  print *, s'//new_line('a')// &
        'end program p'//new_line('a'), result, options)
    call require(result%success(), 'labeled DO forms are accepted')

    select type (root => result%arena%entries(result%root_index)%node)
    type is (program_node)
        loops = loops_in(result%arena, root%body_indices)
    end select
    call require(size(loops) == 3, 'three outer DO constructs')

    inner = loop_body_size(result%arena, loops(1))
    call require(inner == 1, 'shared terminal: outer DO holds only the inner DO')
    select type (node => result%arena%entries(loops(1))%node)
    type is (do_loop_node)
        call require(loop_body_size(result%arena, node%body_indices(1)) == 2, &
                     'shared terminal: inner DO holds the assignment and CONTINUE')
    end select
    call require(loop_body_size(result%arena, loops(2)) == 3, &
                 'labeled END DO keeps its label statement in the body')
    call require(loop_body_size(result%arena, loops(3)) == 1, &
                 'terminal action statement is the loop body')

    call compile_frontend_from_string( &
        'program p'//new_line('a')// &
        '  integer :: i'//new_line('a')// &
        '  do 10 i = 1, 3'//new_line('a')// &
        '  print *, i'//new_line('a')// &
        'end program p'//new_line('a'), result, options)
    call require(.not. result%parse_ok, 'labeled DO without terminal is refused')
    print *, 'PASS: labeled DO constructs become block DO constructs'

contains

    function loops_in(arena, indices) result(found)
        type(ast_arena_t), intent(in) :: arena
        integer, intent(in) :: indices(:)
        integer, allocatable :: found(:)
        integer :: i

        allocate (found(0))
        do i = 1, size(indices)
            select type (node => arena%entries(indices(i))%node)
            type is (do_loop_node)
                found = [found, indices(i)]
            end select
        end do
    end function loops_in

    integer function loop_body_size(arena, loop) result(n)
        type(ast_arena_t), intent(in) :: arena
        integer, intent(in) :: loop

        n = -1
        select type (node => arena%entries(loop)%node)
        type is (do_loop_node)
            n = 0
            if (allocated(node%body_indices)) n = size(node%body_indices)
        end select
    end function loop_body_size

    subroutine require(condition, message)
        logical, intent(in) :: condition
        character(len=*), intent(in) :: message

        if (condition) return
        write (error_unit, '(A)') 'FAIL: '//message
        error stop 1
    end subroutine require

end program test_nonblock_do
