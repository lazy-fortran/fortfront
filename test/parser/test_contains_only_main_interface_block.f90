program test_contains_only_main_interface_block
    ! A main program without a PROGRAM statement may start with CONTAINS. An
    ! interface block in its contained procedures hung the parser.
    use fortfront_compiler, only: compile_frontend_from_string, &
                                 compiler_frontend_options_t, compiler_frontend_result_t
    use ast_nodes_procedure, only: function_def_node
    implicit none

    character(len=*), parameter :: nl = new_line('a')
    type(compiler_frontend_options_t) :: options
    type(compiler_frontend_result_t) :: fe
    integer :: i
    logical :: found

    options = compiler_frontend_options_t()
    call compile_frontend_from_string( &
        "contains"//nl// &
        "  subroutine s()"//nl// &
        "    interface"//nl// &
        "      function g(x)"//nl// &
        "        real, intent(in) :: x"//nl// &
        "        real :: g"//nl// &
        "      end function g"//nl// &
        "    end interface"//nl// &
        "  end subroutine s"//nl// &
        "end"//nl, fe, options)
    if (.not. fe%success()) then
        print *, 'FAIL: ', trim(fe%diagnostic_text)
        error stop 1
    end if

    found = .false.
    do i = 1, fe%arena%size
        if (.not. allocated(fe%arena%entries(i)%node)) cycle
        select type (n => fe%arena%entries(i)%node)
        type is (function_def_node)
            if (n%name == 'g') found = .true.
        end select
    end do
    if (.not. found) then
        print *, 'FAIL: interface body g is missing'
        error stop 1
    end if
    print *, 'PASS: interface block in a CONTAINS-only main program'
end program test_contains_only_main_interface_block
