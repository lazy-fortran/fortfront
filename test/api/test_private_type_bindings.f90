program test_private_type_bindings
    ! F2018 C1022: a PRIVATE type-bound procedure is accessible only in the
    ! module that defines its type.
    use, intrinsic :: iso_fortran_env, only: error_unit
    use frontend_compiler_api, only: compiler_frontend_options_t, &
                                compiler_frontend_result_t, compile_frontend_from_string
    use semantic_input_mode, only: INPUT_MODE_STANDARD
    implicit none

    character(len=*), parameter :: module_text = &
                                   'module m'//new_line('a')// &
                                   '  implicit none'//new_line('a')// &
                                   '  type :: t'//new_line('a')// &
                                   '    integer :: x = 1'//new_line('a')// &
                                   '  contains'//new_line('a')// &
                                   '    procedure, private :: hidden'//new_line('a')// &
                                   '    procedure :: shown'//new_line('a')// &
                                   '  end type t'//new_line('a')// &
                                   'contains'//new_line('a')// &
                                   '  integer function hidden(self)'//new_line('a')// &
                                   '    class(t), intent(in) :: self'//new_line('a')// &
                                   '    hidden = self%x'//new_line('a')// &
                                   '  end function hidden'//new_line('a')// &
                                   '  integer function shown(self)'//new_line('a')// &
                                   '    class(t), intent(in) :: self'//new_line('a')// &
                                   '    shown = self%hidden() + 1'//new_line('a')// &
                                   '  end function shown'//new_line('a')// &
                                   'end module m'//new_line('a')
    type(compiler_frontend_options_t) :: options
    type(compiler_frontend_result_t) :: result

    options = compiler_frontend_options_t()
    options%input_mode = INPUT_MODE_STANDARD
    options%run_semantics = .true.

    call compile_frontend_from_string(module_text// &
                                      'program p'//new_line('a')// &
                                      '  use m'//new_line('a')// &
                                      '  implicit none'//new_line('a')// &
                                      '  type(t) :: v'//new_line('a')// &
                                      '  print *, v%shown()'//new_line('a')// &
                                      'end program p'//new_line('a'), result, options)
    if (.not. result%success()) &
        call fail('public binding and internal private call rejected: '// &
                  trim(result%diagnostic_text))

    call compile_frontend_from_string(module_text// &
                                      'program p'//new_line('a')// &
                                      '  use m'//new_line('a')// &
                                      '  implicit none'//new_line('a')// &
                                      '  type(t) :: v'//new_line('a')// &
                                      '  print *, v%hidden()'//new_line('a')// &
                                      'end program p'//new_line('a'), result, options)
    if (result%semantic_ok) call fail('private binding used outside its module')
    if (index(result%diagnostic_text, "'hidden' is PRIVATE") == 0) &
        call fail('diagnostic: '//trim(result%diagnostic_text))

    print *, 'PASS: PRIVATE type-bound procedures stay inside their module'

contains

    subroutine fail(message)
        character(len=*), intent(in) :: message

        write (error_unit, '(A)') 'FAIL: '//trim(message)
        error stop 1
    end subroutine fail

end program test_private_type_bindings
