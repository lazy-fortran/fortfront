program test_accept_3084_declared_names
    ! Issue #3084: valid programs under IMPLICIT NONE reported names as not
    ! declared.
    !
    !   * An enumerator is a named constant of its scoping unit (7.6.1).
    !   * A MODULE PROCEDURE body takes its result from the interface body
    !     (15.6.2.5).
    !   * After '::' any keyword is an entity name; Fortran has no reserved
    !     words.
    !
    ! An undeclared neighbour of each stays rejected.
    use fortfront_compiler, only: compiler_frontend_result_t, &
                            compiler_frontend_options_t, compile_frontend_from_string, &
                                  INPUT_MODE_STANDARD
    implicit none

    character(len=*), parameter :: nl = new_line('a')
    logical :: ok

    ok = .true.
    call expect('enumerator', 'program p'//nl//'implicit none'//nl// &
                'enum, bind(c)'//nl//'enumerator :: red, blue = 3'//nl// &
                'end enum'//nl//'print *, red + blue'//nl//'end program p', .true.)
    call expect('undeclared beside enum', 'program p'//nl// &
                'implicit none'//nl//'enum, bind(c)'//nl// &
                'enumerator :: red'//nl//'end enum'//nl// &
                'print *, green'//nl//'end program p', .false.)
    call expect('module procedure result', separate_source('r = p + 1'), .true.)
    call expect('undeclared in module procedure', &
                separate_source('q = p + 1'), .false.)
    call expect('keyword entity names', 'program p'//nl//'implicit none'//nl// &
             'integer :: submodule'//nl//'integer :: block'//nl//'submodule = 7'//nl// &
                'block = submodule'//nl//'print *, block'//nl//'end program p', &
                .true.)
    if (.not. ok) error stop 1
    print *, 'PASS: issue 3084 declared names resolve'

contains

    function separate_source(statement) result(source)
        character(len=*), intent(in) :: statement
        character(len=:), allocatable :: source

        source = 'module m'//nl//'implicit none'//nl//'interface'//nl// &
                 'module function f(p) result(r)'//nl// &
                 'integer, intent(in) :: p'//nl//'integer :: r'//nl// &
                 'end function f'//nl//'end interface'//nl//'end module m'//nl// &
                 'submodule (m) s'//nl//'implicit none'//nl//'contains'//nl// &
                 'module procedure f'//nl//statement//nl// &
                 'end procedure f'//nl//'end submodule s'
    end function separate_source

    subroutine expect(label, source, accepted)
        character(len=*), intent(in) :: label, source
        logical, intent(in) :: accepted
        type(compiler_frontend_options_t) :: options
        type(compiler_frontend_result_t) :: result

        options%run_semantics = .true.
        options%input_mode = INPUT_MODE_STANDARD
        call compile_frontend_from_string(source, result, options)
        if (result%success() .neqv. accepted) then
            print *, 'FAIL: ', label, ': ', trim(result%diagnostic_text)
            ok = .false.
        end if
    end subroutine expect
end program test_accept_3084_declared_names
