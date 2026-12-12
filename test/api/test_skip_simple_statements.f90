program test_skip_simple_statements
    !! A dependency scan skips assignments and CALL statements unparsed, yet
    !! still sees every program unit and every USE statement, including those
    !! in module procedures and in a BLOCK inside executable code.
    use, intrinsic :: iso_fortran_env, only: error_unit, output_unit
    use fortfront_compiler, only: compiler_frontend_options_t, &
                             compiler_frontend_result_t, compile_frontend_from_string, &
                     INPUT_MODE_STANDARD, program_unit_query_t, use_statement_query_t, &
                                  query_program_units, query_use_statements
    implicit none

    character(len=1), parameter :: nl = new_line('a')
    character(len=:), allocatable :: source
    type(compiler_frontend_result_t) :: scanned, full
    type(program_unit_query_t), allocatable :: units(:)
    type(use_statement_query_t), allocatable :: uses(:)

    source = &
        'module m'//nl// &
        'use iso_fortran_env, only: real64'//nl// &
        'implicit none'//nl// &
        'contains'//nl// &
        'subroutine s(x)'//nl// &
        'use helper, only: twice'//nl// &
        'real(real64), intent(inout) :: x'//nl// &
        'x = twice(x) + 1.0_real64'//nl// &
        'call twice_in_place(x)'//nl// &
        'end subroutine s'//nl// &
        'end module m'//nl// &
        'program p'//nl// &
        'use m, only: s'//nl// &
        'implicit none'//nl// &
        'real :: y'//nl// &
        'y = 2.0'//nl// &
        'if (y > 1.0) y = y * 3.0'//nl// &
        'block'//nl// &
        '    use other_mod'//nl// &
        '    y = other_value()'//nl// &
        'end block'//nl// &
        'call s(y)'//nl// &
        'end program p'//nl

    call parse(source, .true., scanned)
    call require(scanned%parse_ok, 'scan mode parses the source')
    units = query_program_units(scanned%arena, scanned%root_index)
    call require(size(units) == 2, 'scan mode finds both program units')
    if (size(units) == 2) then
        call require(trim(units(1)%name) == 'm', 'module unit name')
        call require(trim(units(2)%name) == 'p', 'program unit name')
    end if
    uses = query_use_statements(scanned%arena)
    call require(size(uses) == 4, 'scan mode finds all four USE statements')
    call require(has_use(uses, 'helper'), 'USE in a module procedure')
    call require(has_use(uses, 'other_mod'), 'USE in a BLOCK in executable code')

    call parse(source, .false., full)
    call require(size(query_use_statements(full%arena)) == size(uses), &
                 'a full parse finds the same USE statements')
    call require(scanned%arena%size < full%arena%size, &
                 'scan mode builds no nodes for assignments and calls')

    ! A one-line IF needs its skipped action as a statement node, also when
    ! the action continues on the next line.
    call parse('program q'//nl//'integer :: i'//nl//'i = 1'//nl// &
               'if (i > 0) i = 2'//nl//'if (i > 1) &'//nl//'call f(i)'//nl// &
               'end program q'//nl, .true., scanned)
    call require(scanned%parse_ok, 'scan mode parses one-line IF actions')

    ! Construct headers that look like assignments are parsed, not skipped.
    call parse('program a'//nl//'integer :: t(3), s'//nl//'s = 1'//nl// &
               'if (s > 0) then'//nl//'associate (e => t(s))'//nl//'e = 2'//nl// &
               'end associate'//nl//'end if'//nl//'end program a'//nl, .true., scanned)
    call require(scanned%parse_ok, 'scan mode parses an ASSOCIATE header')

    write (output_unit, '(a)') 'PASS: skip simple statements'

contains

    subroutine parse(text, skip, result)
        character(len=*), intent(in) :: text
        logical, intent(in) :: skip
        type(compiler_frontend_result_t), intent(out) :: result
        type(compiler_frontend_options_t) :: options

        options = compiler_frontend_options_t()
        options%input_mode = INPUT_MODE_STANDARD
        options%run_semantics = .false.
        options%skip_simple_statements = skip
        call compile_frontend_from_string(text, result, options)
    end subroutine parse

    logical function has_use(uses, name)
        type(use_statement_query_t), intent(in) :: uses(:)
        character(len=*), intent(in) :: name
        integer :: i

        has_use = .false.
        do i = 1, size(uses)
            if (.not. allocated(uses(i)%module_name)) cycle
            if (trim(uses(i)%module_name) == name) has_use = .true.
        end do
    end function has_use

    subroutine require(condition, message)
        logical, intent(in) :: condition
        character(len=*), intent(in) :: message

        if (condition) return
        write (error_unit, '(2a)') 'FAIL: ', message
        error stop 1
    end subroutine require

end program test_skip_simple_statements
