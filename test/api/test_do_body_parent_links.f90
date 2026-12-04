program test_do_body_parent_links
    ! Every statement inside nested DO and DO WHILE bodies reaches its
    ! program unit through parent links; scope queries depend on it.
    use fortfront_compiler, only: compiler_frontend_options_t, &
                             compiler_frontend_result_t, compile_frontend_from_string, &
                                  INPUT_MODE_STANDARD
    use ast_nodes_core, only: program_node
    use ast_nodes_loops, only: do_loop_node, do_while_node
    implicit none

    character(len=*), parameter :: nl = new_line('a')
    type(compiler_frontend_options_t) :: options
    type(compiler_frontend_result_t) :: result
    integer :: i, loops

    options%run_semantics = .true.
    options%input_mode = INPUT_MODE_STANDARD
    call compile_frontend_from_string('program p'//nl// &
                            'real :: a(3)'//nl//'do i = 1, 3'//nl//'do j = 1, 2'//nl// &
                             'a(i) = 1'//nl//'end do'//nl//'end do'//nl//'k = 0'//nl// &
                          'do while (k < 2)'//nl//'do m = 1, 2'//nl//'k = k + 1'//nl// &
                           'end do'//nl//'end do'//nl//'end program p', result, options)
    if (.not. result%success()) error stop 'frontend rejected the program'

    loops = 0
    do i = 1, result%arena%size
        if (.not. result%arena%has_node_at(i)) cycle
        select type (node => result%arena%entries(i)%node)
        type is (do_loop_node)
            loops = loops + 1
            if (.not. reaches_program(i)) then
                print *, 'FAIL: DO ', node%var_name, ' has no path to its program'
                error stop 1
            end if
        type is (do_while_node)
            loops = loops + 1
            if (.not. reaches_program(i)) then
                print *, 'FAIL: DO WHILE has no path to its program'
                error stop 1
            end if
        end select
    end do
    if (loops /= 4) error stop 'expected four loops'
    print *, 'PASS: nested loop bodies keep parent links'

contains

    logical function reaches_program(start) result(found)
        integer, intent(in) :: start
        integer :: idx, steps

        found = .false.
        idx = result%arena%entries(start)%parent_index
        steps = 0
        do while (idx > 0 .and. steps < result%arena%size)
            steps = steps + 1
            select type (node => result%arena%entries(idx)%node)
            type is (program_node)
                found = .true.
                return
            end select
            idx = result%arena%entries(idx)%parent_index
        end do
    end function reaches_program
end program test_do_body_parent_links
