program test_unit_names_and_glued_ends
    !! Fortran has no reserved words, and END INTERFACE may be written as one
    !! word: every program unit keeps its name and none is lost, in a full
    !! parse and in the dependency scan mode.
    use, intrinsic :: iso_fortran_env, only: error_unit, output_unit
    use fortfront_compiler, only: compiler_frontend_options_t, &
                             compiler_frontend_result_t, compile_frontend_from_string, &
                          INPUT_MODE_STANDARD, program_unit_query_t, query_program_units
    implicit none

    character(len=1), parameter :: nl = new_line('a')
    logical :: skip
    integer :: mode

    do mode = 1, 2
        skip = mode == 2
      call expect_units('module common'//nl//'implicit none'//nl//'integer :: n'//nl// &
                          'end module common'//nl, skip, ['common'])
        call expect_units('submodule (parent) allocatable'//nl// &
                          'end submodule allocatable'//nl, skip, ['allocatable'])
        call expect_units('module m'//nl//'implicit none'//nl//'interface'//nl// &
                   '    subroutine a2(a)'//nl//'    integer, intent(inout) :: a'//nl// &
                      '    end subroutine'//nl//'endinterface'//nl//'end module'//nl// &
                      'program p'//nl//'use m, only: a2'//nl//'end program'//nl, skip, &
                          ['m', 'p'])
        call expect_units('module g'//nl//'implicit none'//nl//'endmodule g'//nl// &
                         'subroutine s()'//nl//'interface'//nl//'subroutine t()'//nl// &
                   'end subroutine t'//nl//'endinterface'//nl//'endsubroutine s'//nl// &
                          'program q'//nl//'endprogram q'//nl, skip, ['g', 's', 'q'])
    end do
    write (output_unit, '(a)') 'PASS: unit names and glued ends'

contains

    subroutine expect_units(text, skip, names)
        character(len=*), intent(in) :: text
        logical, intent(in) :: skip
        character(len=*), intent(in) :: names(:)
        type(compiler_frontend_options_t) :: options
        type(compiler_frontend_result_t) :: result
        type(program_unit_query_t), allocatable :: units(:)
        integer :: i

        options = compiler_frontend_options_t()
        options%input_mode = INPUT_MODE_STANDARD
        options%run_semantics = .false.
        options%skip_simple_statements = skip
        call compile_frontend_from_string(text, result, options)
        call require(result%parse_ok, 'parses: '//names(1))
        units = query_program_units(result%arena, result%root_index)
        call require(size(units) == size(names), 'finds every unit: '//names(1))
        if (size(units) /= size(names)) return
        do i = 1, size(names)
            call require(units(i)%found .and. allocated(units(i)%name), &
                         'unit has a name: '//names(i))
            if (allocated(units(i)%name)) &
                call require(units(i)%name == names(i), 'unit name: '//names(i))
        end do
    end subroutine expect_units

    subroutine require(condition, message)
        logical, intent(in) :: condition
        character(len=*), intent(in) :: message

        if (condition) return
        write (error_unit, '(2a)') 'FAIL: ', message
        error stop 1
    end subroutine require
end program test_unit_names_and_glued_ends
