program test_standard_implicit_typing
    ! Standard Fortran types an undeclared name by the implicit type of its
    ! first letter (F2023 8.7), never by the value assigned to it.
    use fortfront_compiler, only: compile_frontend_from_string, &
                                 compiler_frontend_options_t, compiler_frontend_result_t
    use fortfront_semantic, only: INPUT_MODE_STANDARD
    use ast_nodes_core, only: identifier_node
    use ast_nodes_data, only: declaration_node, parameter_declaration_node
    use ast_nodes_procedure, only: function_def_node
    use type_system_unified, only: TINT, TREAL, TDOUBLE
    implicit none

    character(len=*), parameter :: nl = new_line('a')
    type(compiler_frontend_options_t) :: options
    type(compiler_frontend_result_t) :: fe
    logical :: passed

    options = compiler_frontend_options_t()
    options%run_semantics = .true.
    options%input_mode = INPUT_MODE_STANDARD
    call compile_frontend_from_string( &
        "program main"//nl// &
        "  implicit integer (z), double precision (d)"//nl// &
        "  k = 2.7"//nl// &
        "  x = 3"//nl// &
        "  z = 7.9"//nl// &
        "  d = 1.0"//nl// &
        "  print *, k, x, z, d"//nl// &
        "end program main"//nl// &
        "subroutine s(n)"//nl// &
        "  dimension v(2)"//nl// &
        "  y = n / 3"//nl// &
        "  v = y"//nl// &
        "end subroutine s"//nl// &
        "function g(m, a)"//nl// &
        "  g = m / 2 + a"//nl// &
        "end function g"//nl, fe, options)
    if (.not. fe%success()) then
        print *, 'FAIL: ', trim(fe%diagnostic_text)
        error stop 1
    end if

    passed = .true.
    call expect_type('k', TINT)
    call expect_type('x', TREAL)
    call expect_type('z', TINT)
    call expect_type('d', TDOUBLE)
    call expect_type('y', TREAL)
    call expect_declared('v', 'real')
    call expect_dummy('a', 'real')
    call expect_dummy('m', 'integer')
    call expect_result('g', 'real')
    if (.not. passed) error stop 1
    print *, 'PASS: standard implicit typing follows the letter map'

contains

    ! Every reference to name carries the expected type.
    subroutine expect_type(name, kind)
        character(len=*), intent(in) :: name
        integer, intent(in) :: kind
        integer :: i, seen

        seen = 0
        do i = 1, fe%arena%size
            if (.not. allocated(fe%arena%entries(i)%node)) cycle
            select type (n => fe%arena%entries(i)%node)
            type is (identifier_node)
                if (n%name /= name) cycle
                seen = seen + 1
                if (n%inferred_type%kind == kind) cycle
                print *, 'FAIL: ', name, ' has type kind ', n%inferred_type%kind, &
                    ', expected ', kind
                passed = .false.
            end select
        end do
        if (seen > 0) return
        print *, 'FAIL: no reference to ', name
        passed = .false.
    end subroutine expect_type

    subroutine expect_declared(name, type_name)
        character(len=*), intent(in) :: name, type_name
        integer :: i

        do i = 1, fe%arena%size
            if (.not. allocated(fe%arena%entries(i)%node)) cycle
            select type (n => fe%arena%entries(i)%node)
            type is (declaration_node)
                if (.not. allocated(n%var_name)) cycle
                if (n%var_name /= name) cycle
                if (allocated(n%type_name)) then
                    if (n%type_name == type_name) return
                end if
            end select
        end do
        print *, 'FAIL: ', name, ' is not declared ', type_name
        passed = .false.
    end subroutine expect_declared

    subroutine expect_dummy(name, type_name)
        character(len=*), intent(in) :: name, type_name
        integer :: i

        do i = 1, fe%arena%size
            if (.not. allocated(fe%arena%entries(i)%node)) cycle
            select type (n => fe%arena%entries(i)%node)
            type is (parameter_declaration_node)
                if (n%name /= name) cycle
                if (allocated(n%type_name)) then
                    if (n%type_name == type_name) return
                end if
            end select
        end do
        print *, 'FAIL: dummy ', name, ' is not ', type_name
        passed = .false.
    end subroutine expect_dummy

    subroutine expect_result(name, type_name)
        character(len=*), intent(in) :: name, type_name
        integer :: i

        do i = 1, fe%arena%size
            if (.not. allocated(fe%arena%entries(i)%node)) cycle
            select type (n => fe%arena%entries(i)%node)
            type is (function_def_node)
                if (n%name /= name) cycle
                if (allocated(n%return_type)) then
                    if (n%return_type == type_name) return
                end if
            end select
        end do
        print *, 'FAIL: function ', name, ' does not return ', type_name
        passed = .false.
    end subroutine expect_result

end program test_standard_implicit_typing
