program test_unformatted_io_codegen
    ! A data transfer without a format is unformatted. Emitting the
    ! list-directed format '*' turns binary I/O into text I/O.
    use transformation_api, only: transform_lazy_fortran_string
    implicit none

    character(len=:), allocatable :: source, generated, error_msg
    character(len=*), parameter :: expected(5) = [character(len=24) :: &
                              "write(u) n", "read(u, end=1) n, m", "read(u, err=2) n", &
                                                 "read(u, iostat=ios)", "write(u, *) n"]
    integer :: i

    source = "program t"//new_line('A')// &
             "implicit none"//new_line('A')// &
             "integer :: u, n, m, ios"//new_line('A')// &
             "u = 10"//new_line('A')// &
             "write (u) n"//new_line('A')// &
             "read (u, end=1) n, m"//new_line('A')// &
             "read (u, err=2) n"//new_line('A')// &
             "read (u, iostat=ios)"//new_line('A')// &
             "write (u, *) n"//new_line('A')// &
             "1 continue"//new_line('A')// &
             "2 continue"//new_line('A')// &
             "end program t"

    call transform_lazy_fortran_string(source, generated, error_msg)
    if (len_trim(error_msg) > 0) then
        print *, "FAIL: ", trim(error_msg)
        stop 1
    end if
    do i = 1, size(expected)
        if (index(generated, trim(expected(i))) == 0) then
            print *, "FAIL: expected ", trim(expected(i)), " in"
            print *, generated
            stop 1
        end if
    end do
    if (count_occurrences(generated, ", *)") /= 1) then
        print *, "FAIL: list-directed format added to an unformatted transfer"
        print *, generated
        stop 1
    end if
    print *, "PASS: unformatted read and write keep no format"

contains

    integer function count_occurrences(text, pattern) result(n)
        character(len=*), intent(in) :: text, pattern
        integer :: pos, k

        n = 0
        pos = 1
        do
            k = index(text(pos:), pattern)
            if (k == 0) exit
            n = n + 1
            pos = pos + k + len(pattern) - 1
        end do
    end function count_occurrences

end program test_unformatted_io_codegen
