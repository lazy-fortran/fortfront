program test_module_submodule_body_parity
    ! A submodule specification part admits the same statements as a module
    ! (ISO/IEC 1539-1:2018 11.2.3), and a separate module procedure may be
    ! defined in the module that declares its interface (15.6.2.5).
    use, intrinsic :: iso_fortran_env, only: error_unit
    use string_utils_mod, only: to_lower
    use transformation_api, only: transform_context_t, transform_with_context, &
                                  INPUT_MODE_STANDARD
    implicit none

    logical :: passed

    passed = .true.
    call test_submodule_specification_statements(passed)
    call test_separate_module_procedure_in_module(passed)
    if (.not. passed) error stop 1
    print *, 'PASS: module and submodule bodies keep the same statements'

contains

    subroutine transform(source, output, passed)
        character(len=*), intent(in) :: source
        character(len=:), allocatable, intent(out) :: output
        logical, intent(inout) :: passed
        type(transform_context_t) :: ctx
        character(len=:), allocatable :: err

        ctx%input_mode = INPUT_MODE_STANDARD
        call transform_with_context(source, output, err, ctx)
        if (allocated(err)) then
            if (len_trim(err) > 0) then
                write (error_unit, '(A)') 'FAIL: transform error: '//trim(err)
                passed = .false.
            end if
        end if
        if (.not. allocated(output)) output = ''
        output = to_lower(output)
    end subroutine transform

    subroutine require(text, pattern, message, passed)
        character(len=*), intent(in) :: text, pattern, message
        logical, intent(inout) :: passed

        if (index(text, pattern) == 0) then
            write (error_unit, '(A)') 'FAIL: '//message
            write (error_unit, '(A)') text
            passed = .false.
        end if
    end subroutine require

    subroutine test_submodule_specification_statements(passed)
        logical, intent(inout) :: passed
        character(len=:), allocatable :: output
        character(len=*), parameter :: nl = new_line('a')

        call transform('module m'//nl// &
                       '  interface'//nl// &
                       '    module subroutine show()'//nl// &
                       '    end subroutine show'//nl// &
                       '  end interface'//nl// &
                       'end module m'//nl// &
                       'submodule (m) s'//nl// &
                       '  implicit none'//nl// &
                       '  integer, parameter :: n = 3'//nl// &
                       '  integer :: a'//nl// &
                       '  dimension a(n)'//nl// &
                       '  integer :: b'//nl// &
                       '  parameter (b = 7)'//nl// &
                       '  external :: ext'//nl// &
                       'contains'//nl// &
                       '  module subroutine show()'//nl// &
                       '    a = b'//nl// &
                       '  end subroutine show'//nl// &
                       'end submodule s'//nl, output, passed)
        call require(output, 'integer :: a(n)', &
                     'DIMENSION statement in a submodule was dropped', passed)
        call require(output, 'integer, parameter :: b = 7', &
                     'PARAMETER statement in a submodule was not applied', passed)
        call require(output, 'external :: ext', &
                     'EXTERNAL statement in a submodule was dropped', passed)
    end subroutine test_submodule_specification_statements

    subroutine test_separate_module_procedure_in_module(passed)
        logical, intent(inout) :: passed
        character(len=:), allocatable :: output
        character(len=*), parameter :: nl = new_line('a')

        call transform('module m'//nl// &
                       '  interface'//nl// &
                       '    module subroutine show(x)'//nl// &
                       '      integer, intent(in) :: x'//nl// &
                       '    end subroutine show'//nl// &
                       '  end interface'//nl// &
                       'contains'//nl// &
                       '  module procedure show'//nl// &
                       '    print *, x + 1'//nl// &
                       '  end procedure show'//nl// &
                       'end module m'//nl, output, passed)
        call require(output, 'print *, x + 1', &
                     'separate module procedure body in a module was dropped', passed)
    end subroutine test_separate_module_procedure_in_module

end program test_module_submodule_body_parity
