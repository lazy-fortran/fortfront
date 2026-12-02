program test_end_unit_keyword_name
    use, intrinsic :: iso_fortran_env, only: error_unit
    use fortfront_compiler, only: compiler_frontend_options_t, &
                                  compiler_frontend_result_t, &
                                  compile_frontend_from_string, &
                                  INPUT_MODE_STANDARD
    use ast_nodes_transfer, only: goto_node
    implicit none
    character(len=1), parameter :: nl = new_line('a')
    type(compiler_frontend_options_t) :: options
    type(compiler_frontend_result_t) :: result
    integer :: i

    ! A module may be named like a keyword. gfortran accepts this program,
    ! and END MODULE GO must not leave GO behind as a GO TO statement.
    options%input_mode = INPUT_MODE_STANDARD
    call compile_frontend_from_string('module go'//nl// &
                                      '  implicit none'//nl// &
                                      '  integer :: k = 3'//nl// &
                                      'end module go'//nl// &
                                      'program p'//nl//'  use go'//nl// &
                                      '  print *, k'//nl//'end program p', &
                                      result, options)
    if (.not. result%success()) then
        write (error_unit, '(a)') 'FAIL: '//result%diagnostic_text
        stop 1
    end if
    do i = 1, result%arena%size
        if (.not. result%arena%has_node_at(i)) cycle
        select type (node => result%arena%entries(i)%node)
        type is (goto_node)
            write (error_unit, '(a)') 'FAIL: END MODULE name parsed as GO TO'
            stop 1
        end select
    end do
    print *, 'PASS: END MODULE consumes a keyword-spelled unit name'
end program test_end_unit_keyword_name
