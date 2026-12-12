program test_result_declaration_before_body
    ! The declaration added for an untyped function result precedes the
    ! body's first executable statement also when the body has no IMPLICIT
    ! statement in front of it, so the emitted function compiles.
    use, intrinsic :: iso_fortran_env, only: error_unit
    use frontend_transformation, only: INPUT_MODE_STANDARD
    use transformation_api, only: transform_context_t, transform_with_context
    implicit none

    character(len=:), allocatable :: source_code, output_code, error_msg
    type(transform_context_t) :: ctx
    character(len=*), parameter :: nl = new_line('a')
    integer :: declaration, statement

    source_code = 'module m'//nl// &
                  'contains'//nl// &
                  'subroutine foo()'//nl// &
                  'print *, 1'//nl// &
                  'end subroutine foo'//nl// &
                  'function twice(x)'//nl// &
                  'y = 2*x'//nl// &
                  'end function twice'//nl// &
                  'end module m'//nl

    ctx%input_mode = INPUT_MODE_STANDARD
    call transform_with_context(source_code, output_code, error_msg, ctx)
    if (len_trim(error_msg) > 0) then
        write (error_unit, '(A)') 'FAIL: transform error: '//trim(error_msg)
        error stop 1
    end if

    declaration = index(output_code, ':: y')
    statement = index(output_code, 'y = 2*x')
    if (declaration == 0 .or. statement == 0 .or. declaration > statement) then
        write (error_unit, '(A)') 'FAIL: result declared after the body:'
        write (error_unit, '(A)') output_code
        error stop 1
    end if

    print *, 'PASS: result declaration precedes the body'
end program test_result_declaration_before_body
