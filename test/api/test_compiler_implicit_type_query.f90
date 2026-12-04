program test_compiler_implicit_type_query
    ! implicit_type_of through the compiler facade: the default map, an
    ! IMPLICIT statement and IMPLICIT NONE inherited by a contained procedure.
    use fortfront_compiler, only: compiler_frontend_options_t, &
                             compiler_frontend_result_t, compile_frontend_from_string, &
                      INPUT_MODE_STANDARD, implicit_type_of, mono_type_t, TINT, TREAL, &
                                  TDOUBLE
    use ast_nodes_core, only: program_node
    use ast_nodes_procedure, only: subroutine_def_node
    implicit none

    character(len=*), parameter :: nl = new_line('a')
    type(compiler_frontend_options_t) :: options
    type(compiler_frontend_result_t) :: result
    type(mono_type_t) :: typ
    integer :: program_index, subroutine_index, i

    options%run_semantics = .true.
    options%input_mode = INPUT_MODE_STANDARD
    call compile_frontend_from_string('program p'//nl// &
                 'implicit double precision (d)'//nl//'call s()'//nl//'contains'//nl// &
                   'subroutine s()'//nl//'implicit none'//nl//'end subroutine s'//nl// &
                                      'end program p', result, options)
    if (.not. result%success()) error stop 'frontend rejected the program'

    program_index = 0
    subroutine_index = 0
    do i = 1, result%arena%size
        if (.not. result%arena%has_node_at(i)) cycle
        select type (node => result%arena%entries(i)%node)
        type is (program_node)
            program_index = i
        type is (subroutine_def_node)
            subroutine_index = i
        end select
    end do

    if (.not. implicit_type_of(result%arena, program_index, 'k', typ)) &
        error stop 'k has no implicit type'
    if (typ%kind /= TINT) error stop 'k is not integer'
    if (.not. implicit_type_of(result%arena, program_index, 'x', typ)) &
        error stop 'x has no implicit type'
    if (typ%kind /= TREAL) error stop 'x is not real'
    if (.not. implicit_type_of(result%arena, program_index, 'd1', typ)) &
        error stop 'd1 has no implicit type'
    if (typ%kind /= TDOUBLE) error stop 'd1 is not double precision'
    if (implicit_type_of(result%arena, subroutine_index, 'k', typ)) &
        error stop 'k is typed under IMPLICIT NONE'
    print *, 'PASS: implicit_type_of follows the implicit map'
end program test_compiler_implicit_type_query
