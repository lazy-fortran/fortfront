program test_namelist_in_procedure_body
    ! NAMELIST is not a lexer keyword; in a procedure body the statement
    ! must still become a namelist_statement node, not vanish (#3084).
    use frontend_transformation, only: INPUT_MODE_STANDARD
    use transformation_api, only: transform_context_t, transform_with_context
    use, intrinsic :: iso_fortran_env, only: error_unit
    implicit none

    character(len=*), parameter :: source = &
                                   'program p'//new_line('a')// &
                                   'implicit none'//new_line('a')// &
                                   'integer :: a'//new_line('a')// &
                                   'call s()'//new_line('a')// &
                                   'contains'//new_line('a')// &
                                   'subroutine s()'//new_line('a')// &
                                   'namelist /grp/ a'//new_line('a')// &
                                   'write(*, nml=grp)'//new_line('a')// &
                                   'end subroutine s'//new_line('a')// &
                                   'end program p'//new_line('a')
    character(len=:), allocatable :: output_code, error_msg
    type(transform_context_t) :: ctx

    ctx%input_mode = INPUT_MODE_STANDARD
    call transform_with_context(source, output_code, error_msg, ctx)
    if (allocated(error_msg)) then
        if (len_trim(error_msg) > 0) then
            write (error_unit, '(A)') 'FAIL: '//trim(error_msg)
            error stop 1
        end if
    end if
    if (index(output_code, 'namelist /grp/ a') == 0) then
        write (error_unit, '(A)') 'FAIL: NAMELIST statement lost in output'
        write (error_unit, '(A)') output_code
        error stop 1
    end if
    print *, 'PASS: NAMELIST in a procedure body'
end program test_namelist_in_procedure_body
