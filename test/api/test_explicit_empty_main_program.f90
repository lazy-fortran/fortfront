program test_explicit_empty_main_program
    !! An explicit, empty PROGRAM main after a module is a unit of the source:
    !! it is neither dropped as a synthetic main nor allowed to wrap the module.
    use, intrinsic :: iso_fortran_env, only: error_unit, output_unit
    use fortfront_compiler, only: compiler_frontend_options_t, &
                             compiler_frontend_result_t, compile_frontend_from_string, &
                          INPUT_MODE_STANDARD, program_unit_query_t, query_program_units
    implicit none

    character(len=1), parameter :: nl = new_line('a')
    type(compiler_frontend_options_t) :: options
    type(compiler_frontend_result_t) :: result
    type(program_unit_query_t), allocatable :: units(:)
    integer :: mode

    do mode = 1, 2
        options = compiler_frontend_options_t()
        options%input_mode = INPUT_MODE_STANDARD
        options%run_semantics = .false.
        options%skip_simple_statements = mode == 2
        call compile_frontend_from_string('module a'//nl//'implicit none'//nl// &
             'end module a'//nl//'program main'//nl//'end program'//nl, result, options)
        call require(result%parse_ok, 'parses')
        units = query_program_units(result%arena, result%root_index)
        call require(size(units) == 2, 'finds the module and the program')
        if (size(units) /= 2) cycle
        call require(units(1)%unit_kind == 'module' .and. units(1)%name == 'a', &
                     'the module comes first')
        call require(units(2)%unit_kind == 'program' .and. units(2)%name == 'main', &
                     'the program comes second')
    end do
    write (output_unit, '(a)') 'PASS: explicit empty main program'

contains

    subroutine require(condition, message)
        logical, intent(in) :: condition
        character(len=*), intent(in) :: message

        if (condition) return
        write (error_unit, '(2a)') 'FAIL: ', message
        error stop 1
    end subroutine require
end program test_explicit_empty_main_program
