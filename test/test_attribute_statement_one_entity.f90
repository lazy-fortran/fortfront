program test_attribute_statement_one_entity
    ! PARAMETER, DIMENSION and ALLOCATABLE statements that name one entity
    ! of a type declaration with several entities change only that entity.
    use, intrinsic :: iso_fortran_env, only: error_unit
    use transformation_api, only: transform_lazy_fortran_string
    implicit none

    character(len=*), parameter :: nl = char(10)
    logical :: passed

    passed = .true.
    call check("PARAMETER in a program", &
               "program main"//nl// &
               "  integer i, n"//nl// &
               "  parameter (n = 3)"//nl// &
               "  i = n"//nl// &
               "  print *, i"//nl// &
               "end program", &
               [character(len=32) :: "integer, parameter :: n = 3", "integer :: i"], &
               [character(len=32) :: ":: i = 3"])
    call check("DIMENSION in a module", &
               "module m"//nl// &
               "  integer x, y"//nl// &
               "  dimension y(2)"//nl// &
               "end module", &
               [character(len=32) :: "integer :: x", "integer :: y(2)"], &
               [character(len=32) :: "integer :: x(2)"])
    call check("ALLOCATABLE in a function", &
               "integer function f(k)"//nl// &
               "  integer k, d"//nl// &
               "  allocatable d(:)"//nl// &
               "  allocate (d(2))"//nl// &
               "  d = k"//nl// &
               "  f = sum(d)"//nl// &
               "end function", &
               [character(len=32) :: "integer, allocatable :: d(:)", "d = k"], &
               [character(len=32) :: "allocatable :: k"])

    if (.not. passed) stop 1
    print *, "PASS: attribute statements change one entity"

contains

    subroutine check(label, source, wanted, unwanted)
        character(len=*), intent(in) :: label, source
        character(len=*), intent(in) :: wanted(:), unwanted(:)
        character(len=:), allocatable :: output, error_msg
        integer :: i

        call transform_lazy_fortran_string(source, output, error_msg)
        if (len_trim(error_msg) > 0) then
            write (error_unit, '(A)') label//": "//trim(error_msg)
            passed = .false.
            return
        end if
        do i = 1, size(wanted)
            if (count_of(output, trim(wanted(i))) /= 1) then
                write (error_unit, '(A)') label//": expected once: "// &
                    trim(wanted(i))//nl//output
                passed = .false.
            end if
        end do
        do i = 1, size(unwanted)
            if (index(output, trim(unwanted(i))) > 0) then
                write (error_unit, '(A)') label//": unexpected: "// &
                    trim(unwanted(i))//nl//output
                passed = .false.
            end if
        end do
    end subroutine check

    integer function count_of(text, part) result(n)
        character(len=*), intent(in) :: text, part
        integer :: at, p

        n = 0
        at = 1
        do
            p = index(text(at:), part)
            if (p == 0) exit
            n = n + 1
            at = at + p + len(part) - 1
        end do
    end function count_of

end program test_attribute_statement_one_entity
