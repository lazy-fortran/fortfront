program test_character_entity_lengths
    ! An entity's own *char-length (F2023 R803) overrides the type's length:
    ! character fmt*10, line*80 declared only fmt and dropped line, and
    ! character line*80 kept the default length 1.
    use fortfront_compiler, only: compiler_frontend_options_t, &
                             compiler_frontend_result_t, compile_frontend_from_string, &
                                  INPUT_MODE_STANDARD
    use ast_nodes_data, only: declaration_node
    implicit none

    character(len=*), parameter :: nl = new_line('a')
    logical :: ok

    ok = .true.
    call expect('character fmt*10, line*80', 'line', 'character(len=80)')
    call expect('character fmt*10, line*80', 'fmt', 'character(len=10)')
    call expect('character line*80', 'line', 'character(len=80)')
    call expect('character :: a*5, b*3', 'b', 'character(len=3)')
    call expect('character(len=4) :: c, d*7', 'd', 'character(len=7)')
    call expect('character(len=4) :: c, d*7', 'c', 'character(len=4)')
    call expect('character :: e*(2+3)', 'e', 'character(len=2+3)')
    if (.not. ok) error stop 1
    print *, 'PASS: entity character lengths are kept'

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
end program test_character_entity_lengths
