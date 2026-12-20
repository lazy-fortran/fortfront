program test_open_close_call_specifier
    ! A function reference inside an OPEN or CLOSE specifier, such as
    ! file=trim(path), must not end the specifier list at its closing
    ! parenthesis.
    use transformation_api, only: transform_lazy_fortran_string
    implicit none

    character(len=:), allocatable :: source, generated, error_msg

    source = "program p"//new_line('A')// &
             "implicit none"//new_line('A')// &
             "integer :: unit"//new_line('A')// &
             "character(len=8) :: path"//new_line('A')// &
             "path = 'f'"//new_line('A')// &
             "open (newunit=unit, file=trim(path), status='old', action='read')"// &
             new_line('A')// &
             "close (unit, status=trim('keep'))"//new_line('A')// &
             "end program p"

    call transform_lazy_fortran_string(source, generated, error_msg)
    if (len_trim(error_msg) > 0) then
        print *, "FAIL: ", trim(error_msg)
        stop 1
    end if
    if (index(generated, "status = 'old'") > 0 .or. &
        index(generated, "action = 'read'") > 0 .or. &
        index(generated, "status='old'") == 0 .or. &
        index(generated, "action='read'") == 0 .or. &
        index(generated, "trim ('keep'))") == 0) then
        print *, "FAIL: specifiers after a function reference were split off:"
        print *, generated
        stop 1
    end if
    print *, "PASS: function references inside OPEN and CLOSE specifiers"
end program test_open_close_call_specifier
