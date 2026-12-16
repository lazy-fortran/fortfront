program test_end_specifier_in_procedure
    ! The end= specifier of a READ inside a subroutine must not be taken for a
    ! bare END statement that closes the subroutine.
    use transformation_api, only: transform_lazy_fortran_string
    implicit none

    character(len=:), allocatable :: source, generated, error_msg

    source = "subroutine s(iunit, n, m)"//new_line('A')// &
             "integer, intent(in) :: iunit"//new_line('A')// &
             "integer, intent(out) :: n, m"//new_line('A')// &
             "read (iunit, *, end=1) n"//new_line('A')// &
             "read (iunit, *, end=1) m"//new_line('A')// &
             "1 continue"//new_line('A')// &
             "end subroutine s"

    call transform_lazy_fortran_string(source, generated, error_msg)
    if (len_trim(error_msg) > 0) then
        print *, "FAIL: ", trim(error_msg)
        stop 1
    end if
    if (index(generated, "read(iunit, *, end=1) n") == 0 .or. &
        index(generated, "read(iunit, *, end=1) m") == 0 .or. &
        index(generated, "1 continue") == 0) then
        print *, "FAIL: statements after end= lost:"
        print *, generated
        stop 1
    end if
    print *, "PASS: end= specifier inside a subroutine"
end program test_end_specifier_in_procedure
