program test_compiler_program_unit_query
    ! has_program_unit tells a bare statement fragment from a source with an
    ! explicit program unit, independent of whether semantics accepted it.
    use, intrinsic :: iso_fortran_env, only: error_unit
    use fortfront_compiler, only: compiler_frontend_options_t, &
                             compiler_frontend_result_t, compile_frontend_from_string, &
                                  INPUT_MODE_STANDARD
    implicit none

    character(len=*), parameter :: nl = new_line('a')
    logical :: ok

    ok = .true.
    call expect('program p'//nl//'implicit none'//nl//'print *, y'//nl// &
                'end program p', .true., 'program with undeclared name')
    call expect('module m'//nl//'end module m', .true., 'module')
    call expect('subroutine s()'//nl//'end subroutine s', .true., &
                'external subroutine')
    call expect('integer function f()'//nl//'f = 1'//nl//'end function f', &
                .true., 'typed external function')
    call expect('block data b'//nl//'end block data b', .true., 'block data')
    call expect('x = 1'//nl//'print *, x', .false., 'bare fragment')
    if (.not. ok) error stop 1
    print *, 'PASS: has_program_unit separates units from fragments'

contains

    subroutine expect(source, expected, label)
        character(len=*), intent(in) :: source, label
        logical, intent(in) :: expected
        type(compiler_frontend_options_t) :: options
        type(compiler_frontend_result_t) :: result

        options%run_semantics = .true.
        options%input_mode = INPUT_MODE_STANDARD
        call compile_frontend_from_string(source, result, options)
        if (result%has_program_unit() .neqv. expected) then
            write (error_unit, '(A)') 'FAIL: '//label
            ok = .false.
        end if
    end subroutine expect
end program test_compiler_program_unit_query
