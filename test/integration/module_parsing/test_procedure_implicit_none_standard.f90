program test_procedure_implicit_none_standard
    ! Standard Fortran: an explicit IMPLICIT NONE in a contained procedure is
    ! kept, and none is added to a procedure that inherits its host's rules.
    use, intrinsic :: iso_fortran_env, only: error_unit
    use frontend_transformation, only: INPUT_MODE_STANDARD
    use transformation_api, only: transform_context_t, transform_with_context
    implicit none

    character(len=:), allocatable :: source_code, output_code, error_msg
    type(transform_context_t) :: ctx
    character(len=*), parameter :: nl = new_line('a')

    source_code = 'program p'//nl// &
                  'implicit none'//nl// &
                  'print *, f(1), g(2)'//nl// &
                  'contains'//nl// &
                  'function f(x) result(y)'//nl// &
                  'implicit none'//nl// &
                  'integer, intent(in) :: x'//nl// &
                  'integer :: y'//nl// &
                  'y = x'//nl// &
                  'end function f'//nl// &
                  'function g(x) result(y)'//nl// &
                  'integer, intent(in) :: x'//nl// &
                  'integer :: y'//nl// &
                  'y = 2*x'//nl// &
                  'end function g'//nl// &
                  'end program p'//nl

    ctx%input_mode = INPUT_MODE_STANDARD
    call transform_with_context(source_code, output_code, error_msg, ctx)
    if (len_trim(error_msg) > 0) then
        write (error_unit, '(A)') 'FAIL: transform error: '//trim(error_msg)
        error stop 1
    end if

    ! One in the program, one in f, none in g.
    if (count_occurrences(output_code, 'implicit none') /= 2) then
        write (error_unit, '(A)') 'FAIL: expected exactly two IMPLICIT NONE:'
        write (error_unit, '(A)') output_code
        error stop 1
    end if
    if (index(output_code, 'function g') < index(output_code, 'implicit none', &
                                                 back=.true.)) then
        write (error_unit, '(A)') 'FAIL: IMPLICIT NONE emitted in g:'
        write (error_unit, '(A)') output_code
        error stop 1
    end if

    print *, 'PASS: procedure IMPLICIT NONE kept, none injected'

contains

    integer function count_occurrences(text, pattern) result(n)
        character(len=*), intent(in) :: text, pattern
        integer :: start, pos

        n = 0
        start = 1
        do
            pos = index(text(start:), pattern)
            if (pos == 0) exit
            n = n + 1
            start = start + pos + len(pattern) - 1
        end do
    end function count_occurrences
end program test_procedure_implicit_none_standard
