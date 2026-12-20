program test_array_constructor_implied_do_items
    !! An implied DO is one item of an array constructor among others. The
    !! emitted program must keep every item: compiled and run, it prints the
    !! sums of the constructors.
    use transformation_api, only: transform_lazy_fortran_string
    implicit none
    character(len=:), allocatable :: input_code, output_code, error_msg
    character(len=*), parameter :: dir = 'build/test_array_constructor_items'
    character(len=256) :: line
    integer :: unit, status

    input_code = "program items" // new_line('A') // &
        "    implicit none" // new_line('A') // &
        "    integer :: i" // new_line('A') // &
        "    integer, allocatable :: a(:)" // new_line('A') // &
        "    a = [(i*i, i=1, 3), 10, 20]" // new_line('A') // &
        "    print '(i0)', sum(a), size(a)" // new_line('A') // &
        "    a = [3, (i, i=1, 2)]" // new_line('A') // &
        "    print '(i0)', sum(a), size(a)" // new_line('A') // &
        "    a = [(i, i=1, 2), (2*i, i=1, 2)]" // new_line('A') // &
        "    print '(i0)', sum(a), size(a)" // new_line('A') // &
        "    a = (/ (i, i=1, 2), (3*i, i=1, 2) /)" // new_line('A') // &
        "    print '(i0)', sum(a), size(a)" // new_line('A') // &
        "end program items"
    call transform_lazy_fortran_string(input_code, output_code, error_msg)
    if (len_trim(error_msg) > 0) then
        print *, "FAIL: unexpected error: ", trim(error_msg)
        error stop 1
    end if
    call execute_command_line("mkdir -p "//dir, exitstat=status)
    open (newunit=unit, file=dir//"/items.f90", status="replace", action="write")
    write (unit, '(a)') output_code
    close (unit)
    call execute_command_line("cd "//dir//" && gfortran -o items items.f90 && "// &
        "./items > items.out", exitstat=status)
    if (status /= 0) then
        print *, "FAIL: emitted program did not compile or run:"
        print '(a)', output_code
        error stop 1
    end if
    open (newunit=unit, file=dir//"/items.out", status="old", action="read")
    call expect("44")   ! 1 + 4 + 9 + 10 + 20
    call expect("5")
    call expect("6")    ! 3 + 1 + 2
    call expect("3")
    call expect("9")    ! 1 + 2 + 2 + 4
    call expect("4")
    call expect("12")   ! 1 + 2 + 3 + 6
    call expect("4")
    close (unit, status="delete")
    print *, "PASS: implied DO items among other constructor items"

contains

    subroutine expect(want)
        character(len=*), intent(in) :: want

        read (unit, '(a)', iostat=status) line
        if (status /= 0 .or. trim(line) /= want) then
            print *, "FAIL: expected ", want, ", got ", trim(line)
            print '(a)', output_code
            error stop 1
        end if
    end subroutine expect
end program test_array_constructor_implied_do_items
