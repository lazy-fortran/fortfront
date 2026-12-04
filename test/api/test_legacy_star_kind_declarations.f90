program test_legacy_star_kind_declarations
    ! real*8, integer*4, logical*1 and complex*16 declare entities of kind 8,
    ! 4, 1 and 8; the statement was dropped without a diagnostic, so the
    ! names became implicitly typed default reals.
    use fortfront_compiler, only: compiler_frontend_options_t, &
                             compiler_frontend_result_t, compile_frontend_from_string, &
                                  INPUT_MODE_STANDARD
    use ast_nodes_data, only: declaration_node
    implicit none

    character(len=*), parameter :: nl = new_line('a')
    logical :: ok

    ok = .true.
    call expect('real*8 :: x', 'x', 'real(8)')
    call expect('real*8 x', 'x', 'real(8)')
    call expect('integer*4 :: n', 'n', 'integer(4)')
    call expect('logical*1 :: flag', 'flag', 'logical(1)')
    call expect('complex*16 :: z', 'z', 'complex(8)')
    call expect('real*4 :: a, b', 'b', 'real(4)')
    if (.not. ok) error stop 1
    print *, 'PASS: legacy star kind selectors declare their entities'

contains

    subroutine expect(statement, name, type_name)
        character(len=*), intent(in) :: statement, name, type_name
        type(compiler_frontend_options_t) :: options
        type(compiler_frontend_result_t) :: result
        integer :: i, k
        logical :: found

        options%run_semantics = .true.
        options%input_mode = INPUT_MODE_STANDARD
        call compile_frontend_from_string('program p'//nl//'implicit none'//nl// &
                                        statement//nl//'end program p', result, options)
        found = .false.
        do i = 1, result%arena%size
            if (.not. result%arena%has_node_at(i)) cycle
            select type (node => result%arena%entries(i)%node)
            type is (declaration_node)
                if (.not. allocated(node%type_name)) cycle
                if (trim(node%type_name) /= type_name) cycle
                if (allocated(node%var_name)) then
                    if (trim(node%var_name) == name) found = .true.
                end if
                if (allocated(node%var_names)) then
                    do k = 1, size(node%var_names)
                        if (trim(node%var_names(k)) == name) found = .true.
                    end do
                end if
            end select
        end do
        if (.not. result%success() .or. .not. found) then
            print *, 'FAIL: ', statement, ' does not declare ', name, ' as ', type_name
            ok = .false.
        end if
    end subroutine expect
end program test_legacy_star_kind_declarations
