program test_do_concurrent_locality_names
    ! Variables named in DO CONCURRENT locality-specs are resolved like any
    ! other reference: under IMPLICIT NONE an undeclared one is rejected.
    use, intrinsic :: iso_fortran_env, only: error_unit
    use frontend_compiler_api, only: compiler_frontend_options_t, &
                                compiler_frontend_result_t, compile_frontend_from_string
    use semantic_input_mode, only: INPUT_MODE_STANDARD
    implicit none

    type(compiler_frontend_options_t) :: options
    type(compiler_frontend_result_t) :: result

    options = compiler_frontend_options_t()
    options%input_mode = INPUT_MODE_STANDARD
    options%run_semantics = .true.

    call compile_frontend_from_string( &
        'program p'//new_line('a')// &
        '  implicit none'//new_line('a')// &
        '  integer :: i, total'//new_line('a')// &
        '  total = 0'//new_line('a')// &
        '  do concurrent (i = 1:4) reduce(+: s)'//new_line('a')// &
        '    total = total + i'//new_line('a')// &
        '  end do'//new_line('a')// &
        'end program p'//new_line('a'), result, options)
    if (result%semantic_ok) call fail('undeclared REDUCE variable accepted')
    if (index(result%diagnostic_text, &
              "Name 's' is not declared under IMPLICIT NONE") == 0) &
        call fail('diagnostic: '//trim(result%diagnostic_text))

    call compile_frontend_from_string( &
        'program p'//new_line('a')// &
        '  implicit none'//new_line('a')// &
        '  integer :: i, total'//new_line('a')// &
        '  real :: t'//new_line('a')// &
        '  total = 0'//new_line('a')// &
        '  do concurrent (i = 1:4) reduce(+: total) local(t)'//new_line('a')// &
        '    t = real(i)'//new_line('a')// &
        '    total = total + i'//new_line('a')// &
        '  end do'//new_line('a')// &
        'end program p'//new_line('a'), result, options)
    if (.not. result%success()) &
        call fail('declared locality variables rejected: '// &
                  trim(result%diagnostic_text))

    print *, 'PASS: DO CONCURRENT locality names are resolved'

contains

    subroutine fail(message)
        character(len=*), intent(in) :: message

        write (error_unit, '(A)') 'FAIL: '//trim(message)
        error stop 1
    end subroutine fail

end program test_do_concurrent_locality_names
