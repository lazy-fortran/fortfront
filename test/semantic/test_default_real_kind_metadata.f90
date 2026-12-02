program test_default_real_kind_metadata
    use, intrinsic :: iso_fortran_env, only: error_unit
    use fortfront_compiler, only: compiler_frontend_options_t, &
                             compiler_frontend_result_t, compile_frontend_from_string, &
                                  INPUT_MODE_STANDARD, INPUT_MODE_LAZY
    use ast_nodes_data, only: declaration_node
    implicit none
    character(len=1), parameter :: nl = new_line('a')
    character(len=*), parameter :: source = 'program p'//nl// &
                 'real :: x'//nl//'real(8) :: d'//nl//'x = 1.0'//nl//'d = 2.0d0'//nl// &
                                   'print *, x, d'//nl//'end program p'

    ! Standard Fortran default REAL is kind 4 (gfortran KIND(x) prints 4),
    ! also when the caller does not standardize and when a Lazy compilation
    ! ran earlier in the same process.
    call require_kinds(INPUT_MODE_STANDARD, .false., 4, 'standard')
    call require_kinds(INPUT_MODE_LAZY, .true., 8, 'lazy')
    call require_kinds(INPUT_MODE_STANDARD, .false., 4, 'standard after lazy')
    print *, 'PASS: default real kind follows the input dialect'

contains

    subroutine require_kinds(mode, standardize, expected_real, label)
        integer, intent(in) :: mode
        logical, intent(in) :: standardize
        integer, intent(in) :: expected_real
        character(len=*), intent(in) :: label
        type(compiler_frontend_options_t) :: options
        type(compiler_frontend_result_t) :: result
        integer :: i, checked

        options%input_mode = mode
        options%standardize = standardize
        call compile_frontend_from_string(source, result, options)
        if (.not. result%success()) then
            write (error_unit, '(a)') label//': '//result%diagnostic_text
            stop 1
        end if
        checked = 0
        do i = 1, result%arena%size
            if (.not. result%arena%has_node_at(i)) cycle
            select type (node => result%arena%entries(i)%node)
            type is (declaration_node)
                if (.not. allocated(node%var_name)) cycle
                if (node%var_name == 'x') then
                    call require(node%resolved_kind_value == expected_real, &
                                 label//': default real kind')
                    checked = checked + 1
                else if (node%var_name == 'd') then
                    call require(node%resolved_kind_value == 8, &
                                 label//': real(8) kind')
                    checked = checked + 1
                end if
            end select
        end do
        call require(checked == 2, label//': both declarations checked')
    end subroutine require_kinds

    subroutine require(condition, message)
        logical, intent(in) :: condition
        character(len=*), intent(in) :: message

        if (condition) return
        write (error_unit, '(a)') 'FAIL: '//message
        stop 1
    end subroutine require

end program test_default_real_kind_metadata
