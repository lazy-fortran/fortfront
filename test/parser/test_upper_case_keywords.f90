program test_upper_case_keywords
    use, intrinsic :: iso_fortran_env, only: error_unit
    use fortfront_compiler, only: compiler_frontend_options_t, &
                             compiler_frontend_result_t, compile_frontend_from_string, &
                                  INPUT_MODE_STANDARD
    use ast_nodes_core, only: program_node
    use ast_nodes_loops, only: do_loop_node
    implicit none
    type(compiler_frontend_options_t) :: options
    type(compiler_frontend_result_t) :: result
    integer :: i, loops, inner_loops

    ! Upper-case keywords, as in fixed-form codes, with nested DO constructs
    ! and a bare END closing the program.
    options%input_mode = INPUT_MODE_STANDARD
    call compile_frontend_from_string( &
        'PROGRAM MAIN'//new_line('a')// &
        '  INTEGER I, J'//new_line('a')// &
        '  DO J = 1, 3'//new_line('a')// &
        '    DO I = 1, 3'//new_line('a')// &
        '    END DO'//new_line('a')// &
        '  END DO'//new_line('a')// &
        '  PRINT *, I'//new_line('a')// &
        'END'//new_line('a'), result, options)
    call require(result%success(), 'upper-case nested DO program is accepted')

    loops = 0
    inner_loops = 0
    select type (root => result%arena%entries(result%root_index)%node)
    type is (program_node)
        do i = 1, size(root%body_indices)
            select type (node => result%arena%entries(root%body_indices(i))%node)
            type is (do_loop_node)
                loops = loops + 1
                inner_loops = size(node%body_indices)
            end select
        end do
    end select
    call require(loops == 1, 'one outer DO in the program body')
    call require(inner_loops == 1, 'inner DO stays in the outer DO body')
    print *, 'PASS: upper-case keywords parse like lower-case ones'

contains

    subroutine require(condition, message)
        logical, intent(in) :: condition
        character(len=*), intent(in) :: message

        if (condition) return
        write (error_unit, '(A)') 'FAIL: '//message
        error stop 1
    end subroutine require

end program test_upper_case_keywords
