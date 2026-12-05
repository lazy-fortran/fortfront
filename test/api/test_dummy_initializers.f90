program test_dummy_initializers
    ! F2023 C808: a dummy argument has no initialization, neither `= expr`
    ! nor pointer initialization `=> null()`. Local variables keep theirs.
    use, intrinsic :: iso_fortran_env, only: error_unit
    use frontend_compiler_api, only: compiler_frontend_options_t, &
                                compiler_frontend_result_t, compile_frontend_from_string
    use semantic_input_mode, only: INPUT_MODE_STANDARD
    implicit none

    character(len=*), parameter :: nl = new_line('a')
    type(compiler_frontend_options_t) :: options
    type(compiler_frontend_result_t) :: result

    options = compiler_frontend_options_t()
    options%input_mode = INPUT_MODE_STANDARD
    options%run_semantics = .true.

    call compile_frontend_from_string( &
        'subroutine s(x, y)'//nl// &
        '  integer, intent(in) :: x'//nl// &
        '  integer, intent(out) :: y'//nl// &
        '  integer :: w = 3'//nl// &
        '  y = x + w'//nl// &
        'end subroutine s'//nl, result, options)
    if (.not. result%success()) &
        call fail('local initializer rejected: '//trim(result%diagnostic_text))

    call compile_frontend_from_string( &
        'module m'//nl// &
        'contains'//nl// &
        '  subroutine s(x, i)'//nl// &
        '    real, pointer, intent(out) :: x(:) => null()'//nl// &
        '    integer :: i'//nl// &
        '    allocate(x(i))'//nl// &
        '  end subroutine s'//nl// &
        'end module m'//nl, result, options)
    if (result%semantic_ok) call fail('pointer-initialized dummy accepted')
    if (index(result%diagnostic_text, 'dummy argument "x" cannot have an '// &
              'initializer') == 0) &
        call fail('diagnostic: '//trim(result%diagnostic_text))

    call compile_frontend_from_string( &
        'integer function f(n)'//nl// &
        '  integer :: n = 2'//nl// &
        '  f = n'//nl// &
        'end function f'//nl, result, options)
    if (result%semantic_ok) call fail('initialized dummy of a function accepted')

    print *, 'PASS: dummy arguments have no initialization'

contains

    subroutine fail(message)
        character(len=*), intent(in) :: message

        write (error_unit, '(A)') 'FAIL: '//trim(message)
        error stop 1
    end subroutine fail

end program test_dummy_initializers
