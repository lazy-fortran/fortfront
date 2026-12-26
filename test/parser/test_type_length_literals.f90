program test_type_length_literals
    ! The number behind * of a type can have a kind. Anything but an integer
    ! must be reported or kept, never stop the program.
    use, intrinsic :: iso_fortran_env, only: error_unit
    use transformation_api, only: transform_lazy_fortran_string
    implicit none

    character(len=*), parameter :: nl = char(10)
    character(len=:), allocatable :: output, message

    call transform_lazy_fortran_string("program p"//nl//"  character*3_4 a"//nl// &
        "  a = 'abc'"//nl//"end program p", output, message)
    if (index(output, "3") == 0) then
        write (error_unit, '(a)') "FAIL: length 3_4 is lost: "//output//message
        stop 1
    end if
    call transform_lazy_fortran_string("program p"//nl//"  real*1.5 a"//nl// &
        "  a = 1"//nl//"end program p", output, message)
    print *, "PASS: numbers behind * of a type"
end program test_type_length_literals
