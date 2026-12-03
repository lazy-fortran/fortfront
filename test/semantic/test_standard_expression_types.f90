program test_standard_expression_types
    ! An array element has the type of its array and an intrinsic keeps its
    ! own result type. Integer subscripts and integer arguments typed these
    ! real expressions as integer.
    use fortfront_compiler, only: compile_frontend_from_string, &
                                 compiler_frontend_options_t, compiler_frontend_result_t
    use fortfront_semantic, only: INPUT_MODE_STANDARD
    use ast_nodes_core, only: identifier_node, call_or_subscript_node
    use type_system_unified, only: TREAL
    implicit none

    character(len=*), parameter :: nl = new_line('a')
    type(compiler_frontend_options_t) :: options
    type(compiler_frontend_result_t) :: fe
    integer :: i, seen
    logical :: passed

    options = compiler_frontend_options_t()
    options%run_semantics = .true.
    options%input_mode = INPUT_MODE_STANDARD
    call compile_frontend_from_string( &
        "program main"//nl// &
        "  implicit none"//nl// &
        "  real :: x(3), y, z"//nl// &
        "  integer :: i"//nl// &
        "  z = 2.0"//nl// &
        "  x = 4"//nl// &
        "  i = 2"//nl// &
        "  y = sin(z) + sin(x(i)) + sqrt(real(i))"//nl// &
        "  print *, y"//nl// &
        "end program main"//nl, fe, options)
    if (.not. fe%success()) then
        print *, 'FAIL: ', trim(fe%diagnostic_text)
        error stop 1
    end if

    passed = .true.
    seen = 0
    do i = 1, fe%arena%size
        if (.not. allocated(fe%arena%entries(i)%node)) cycle
        select type (n => fe%arena%entries(i)%node)
        type is (identifier_node)
            if (n%name /= 'z') cycle
            call expect_real('z', n%inferred_type%kind)
        type is (call_or_subscript_node)
            seen = seen + 1
            call expect_real(n%name, n%inferred_type%kind)
        end select
    end do
    if (seen /= 5) then
        print *, 'FAIL: expected 5 references, found ', seen
        passed = .false.
    end if
    if (.not. passed) error stop 1
    print *, 'PASS: element and intrinsic types stay real'

contains

    subroutine expect_real(name, kind)
        character(len=*), intent(in) :: name
        integer, intent(in) :: kind

        if (kind == TREAL) return
        print *, 'FAIL: ', name, ' has type kind ', kind
        passed = .false.
    end subroutine expect_real

end program test_standard_expression_types
