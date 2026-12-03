program test_data_large_repeat_count
    ! A DATA repeat count expands to one value per element. Appending them one
    ! at a time took quadratic time and hung on gfortran.dg/pr49540-1.f90.
    use fortfront_compiler, only: compile_frontend_from_string, &
                                 compiler_frontend_options_t, compiler_frontend_result_t
    use ast_nodes_misc, only: data_statement_node
    implicit none

    character(len=*), parameter :: nl = new_line('a')
    integer, parameter :: n = 500000
    type(compiler_frontend_options_t) :: options
    type(compiler_frontend_result_t) :: fe
    integer :: i, values

    options = compiler_frontend_options_t()
    call compile_frontend_from_string( &
        "subroutine s()"//nl// &
        "  real :: b(1000, 500)"//nl// &
        "  data b /1 * 1.0, 499999 * 0.0/"//nl// &
        "end subroutine s"//nl, fe, options)
    if (.not. fe%success()) then
        print *, 'FAIL: ', trim(fe%diagnostic_text)
        error stop 1
    end if

    values = -1
    do i = 1, fe%arena%size
        if (.not. allocated(fe%arena%entries(i)%node)) cycle
        select type (d => fe%arena%entries(i)%node)
        type is (data_statement_node)
            values = size(d%value_indices)
        end select
    end do
    if (values /= n) then
        print *, 'FAIL: DATA has ', values, ' values, expected ', n
        error stop 1
    end if
    print *, 'PASS: DATA repeat counts expand in linear time'
end program test_data_large_repeat_count
