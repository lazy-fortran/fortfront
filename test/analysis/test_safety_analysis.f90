program test_safety_analysis
    !! Static safety checks: definite allocation, definite initialisation,
    !! bounds by value ranges, checked error status, no-alias at call sites,
    !! races on module state and integer overflow, with module summaries for
    !! separate analysis of each file.
    use fortfront_safety
    implicit none

    character(len=1), parameter :: nl = new_line('a')
    logical :: all_passed

    all_passed = .true.
    call test_allocation_through_call()
    call test_allocation_across_files()
    call test_zero_size_and_bounds()
    call test_guarded_code_is_clean()
    call test_definite_initialisation()
    call test_error_status()
    call test_aliasing()
    call test_races()
    call test_overflow()
    call test_summary_round_trip()
    call test_unsafe_directive()
    call test_status_dependent_effects()
    call test_lifetimes()
    call test_components()
    call test_contracts()
    call test_data_sharing()
    call test_sharing_precision()
    call test_disjoint_iterations()
    call test_deep_use_chain()
    call test_loop_outputs()
    call test_bounds_from_guards()
    call test_assert_helpers()
    call test_definite_precision()

    if (.not. all_passed) then
        print '(a)', 'Some safety analysis tests failed'
        stop 1
    end if
    print '(a)', 'All safety analysis tests passed'

contains

    function fields_module() result(source)
        !! Module allocatables allocated only when .not. ideal, through a
        !! call, but zeroed on both branches.
        character(len=:), allocatable :: source

        source = &
            'module fields'//nl// &
            '    implicit none'//nl// &
            '    real, allocatable :: m_e(:), m_j(:)'//nl// &
            'contains'//nl// &
            '    subroutine alloc_fields(n)'//nl// &
            '        integer, intent(in) :: n'//nl// &
            '        allocate (m_e(n), m_j(n))'//nl// &
            '    end subroutine alloc_fields'//nl// &
            '    subroutine update(ideal)'//nl// &
            '        logical, intent(in) :: ideal'//nl// &
            '        if (.not. ideal) then'//nl// &
            '            call alloc_fields(8)'//nl// &
            '            m_e = 0.0'//nl// &
            '            m_j = 0.0'//nl// &
            '        else'//nl// &
            '            m_e = 0.0'//nl// &
            '            m_j = 0.0'//nl// &
            '        end if'//nl// &
            '    end subroutine update'//nl// &
            'end module fields'//nl
    end function fields_module

    function main_program() result(source)
        character(len=:), allocatable :: source

        source = &
            'program main'//nl// &
            '    use fields, only: update'//nl// &
            '    implicit none'//nl// &
            '    logical :: ideal'//nl// &
            '    read (*, *) ideal'//nl// &
            '    call update(ideal)'//nl// &
            'end program main'//nl
    end function main_program

    subroutine test_allocation_through_call()
        type(safety_result_t) :: r

        call safety_check_source(fields_module()//main_program(), 'a.f90', '', r)
        call expect(r, SAFETY_ALLOC_MAYBE, 26, 'm_e', 'same-file call chain')
        call expect(r, SAFETY_ALLOC_MAYBE, 26, 'm_j', 'same-file call chain')
        call expect_none(r, SAFETY_ALLOC_DEFINITE, 'conditional use is not definite')
    end subroutine test_allocation_through_call

    subroutine test_allocation_across_files()
        type(safety_result_t) :: lib, prog
        type(safety_options_t) :: closed

        call safety_check_source(fields_module(), 'fields.f90', '', lib)
        call expect_count(lib, 0, 'module alone has no diagnostics')
        if (index(lib%summary, 'requires fields::m_e state=E') == 0 .or. &
            index(lib%summary, 'effect fields::m_e exit=A') == 0) &
            call fail('summary lacks the requirement or effect of update')
        call safety_check_source(main_program(), 'main.f90', '', prog)
        call expect_count(prog, 0, 'without the module summary nothing is known')
        closed%closed_world = .true.
        call safety_check_source(main_program(), 'main.f90', lib%summary, prog, closed)
        call expect(prog, SAFETY_ALLOC_MAYBE, 6, 'm_e may not be allocated', &
            'program reads the module summary')
        call expect(prog, SAFETY_ALLOC_MAYBE, 6, 'main > update', 'call chain')
        call safety_check_source( &
            'program main'//nl// &
            '    use fields, only: update'//nl// &
            '    use setup, only: init'//nl// &
            '    call init()'//nl// &
            '    call update(.true.)'//nl// &
            'end program main'//nl, 'main.f90', lib%summary, prog, closed)
        call expect_count(prog, 0, 'a module without summary may allocate')
        call safety_check_source( &
            'module wrapper'//nl// &
            'contains'//nl// &
            '    subroutine prepare()'//nl// &
            '        use setup, only: init'//nl// &
            '        call init()'//nl// &
            '    end subroutine prepare'//nl// &
            'end module wrapper'//nl, 'wrapper.f90', '', lib, closed)
        if (index(lib%summary, 'effect * exit=T') == 0) &
            call fail('a call into a module without summary is not passed on')
    end subroutine test_allocation_across_files

    subroutine test_zero_size_and_bounds()
        type(safety_result_t) :: r
        character(len=:), allocatable :: source

        source = &
            'module zero_size'//nl// &
            'contains'//nl// &
            '    subroutine from_dummy(n)'//nl// &
            '        integer, intent(in) :: n'//nl// &
            '        real, allocatable :: t(:)'//nl// &
            '        allocate (t(n))'//nl// &
            '        t(n) = 0.0'//nl// &
            '        print *, t'//nl// &
            '    end subroutine from_dummy'//nl// &
            '    subroutine from_input()'//nl// &
            '        integer :: n'//nl// &
            '        real, allocatable :: t(:)'//nl// &
            '        read (*, *) n'//nl// &
            '        allocate (t(n))'//nl// &
            '        t(n) = 0.0'//nl// &
            '        print *, t'//nl// &
            '    end subroutine from_input'//nl// &
            '    subroutine empty()'//nl// &
            '        integer, parameter :: n = 0'//nl// &
            '        real, allocatable :: t(:)'//nl// &
            '        allocate (t(n))'//nl// &
            '        t(n) = 0.0'//nl// &
            '        print *, t'//nl// &
            '    end subroutine empty'//nl// &
            '    subroutine past_end(n)'//nl// &
            '        integer, intent(in) :: n'//nl// &
            '        real :: t(n)'//nl// &
            '        integer :: i'//nl// &
            '        do i = 1, n'//nl// &
            '            t(i + 1) = 0.0'//nl// &
            '        end do'//nl// &
            '        t(n + 1) = 1.0'//nl// &
            '        print *, t'//nl// &
            '    end subroutine past_end'//nl// &
            'end module zero_size'//nl
        call safety_check_source(source, 'b.f90', '', r)
        call expect(r, SAFETY_BOUNDS_MAYBE, 7, 'zero size', 'extent from a dummy')
        call expect(r, SAFETY_BOUNDS_MAYBE, 15, 'zero size', 'extent read from input')
        call expect(r, SAFETY_BOUNDS_DEFINITE, 22, 'below its lower bound', &
            'extent zero')
        call expect(r, SAFETY_BOUNDS_MAYBE, 30, 'exceed', 'last loop iteration')
        call expect(r, SAFETY_BOUNDS_DEFINITE, 32, 'exceeds', 'index n + 1')
        call expect_count(r, 5, 'exactly the bounds findings')
    end subroutine test_zero_size_and_bounds

    subroutine test_guarded_code_is_clean()
        type(safety_result_t) :: r
        character(len=:), allocatable :: source

        source = &
            'module guarded'//nl// &
            '    implicit none'//nl// &
            '    real, allocatable :: a(:)'//nl// &
            'contains'//nl// &
            '    subroutine guarded_last(n)'//nl// &
            '        integer, intent(in) :: n'//nl// &
            '        real, allocatable :: t(:)'//nl// &
            '        allocate (t(n))'//nl// &
            '        if (n > 0) t(n) = 0.0'//nl// &
            '        print *, t'//nl// &
            '    end subroutine guarded_last'//nl// &
            '    subroutine allocate_once(n)'//nl// &
            '        integer, intent(in) :: n'//nl// &
            '        if (.not. allocated(a)) allocate (a(n))'//nl// &
            '        a = 0.0'//nl// &
            '    end subroutine allocate_once'//nl// &
            '    subroutine all_branches(flag, n)'//nl// &
            '        logical, intent(in) :: flag'//nl// &
            '        integer, intent(in) :: n'//nl// &
            '        real, allocatable :: t(:)'//nl// &
            '        if (flag) then'//nl// &
            '            allocate (t(n))'//nl// &
            '        else'//nl// &
            '            allocate (t(2*n))'//nl// &
            '        end if'//nl// &
            '        t = 1.0'//nl// &
            '        print *, t'//nl// &
            '    end subroutine all_branches'//nl// &
            '    subroutine early_return(n)'//nl// &
            '        integer, intent(in) :: n'//nl// &
            '        real, allocatable :: t(:)'//nl// &
            '        integer :: i, ios'//nl// &
            '        if (n < 1) return'//nl// &
            '        allocate (t(n), stat=ios)'//nl// &
            '        if (ios /= 0) return'//nl// &
            '        do i = 1, n'//nl// &
            '            t(i) = real(i)'//nl// &
            '        end do'//nl// &
            '        t(n) = 0.0'//nl// &
            '        print *, t(1), t(n)'//nl// &
            '    end subroutine early_return'//nl// &
            '    subroutine inside_loop(n)'//nl// &
            '        integer, intent(in) :: n'//nl// &
            '        real, allocatable :: t(:)'//nl// &
            '        integer :: i'//nl// &
            '        allocate (t(n))'//nl// &
            '        do i = 1, n'//nl// &
            '            t(n) = real(i)'//nl// &
            '        end do'//nl// &
            '        print *, t'//nl// &
            '    end subroutine inside_loop'//nl// &
            'end module guarded'//nl
        call safety_check_source(source, 'c.f90', '', r)
        call expect_count(r, 0, 'guarded code')
    end subroutine test_guarded_code_is_clean

    subroutine test_definite_initialisation()
        type(safety_result_t) :: r
        character(len=:), allocatable :: source

        source = &
            'module init'//nl// &
            'contains'//nl// &
            '    subroutine reads(flag, y)'//nl// &
            '        logical, intent(in) :: flag'//nl// &
            '        real, intent(out) :: y'//nl// &
            '        real :: x, z, w'//nl// &
            '        if (flag) x = 1.0'//nl// &
            '        y = x'//nl// &
            '        print *, z'//nl// &
            '        w = 2.0'//nl// &
            '        print *, w'//nl// &
            '    end subroutine reads'//nl// &
            '    real function f(flag)'//nl// &
            '        logical, intent(in) :: flag'//nl// &
            '        if (flag) f = 1.0'//nl// &
            '    end function f'//nl// &
            '    subroutine never(y)'//nl// &
            '        real, intent(out) :: y'//nl// &
            '        print *, 1'//nl// &
            '    end subroutine never'//nl// &
            'end module init'//nl
        call safety_check_source(source, 'd.f90', '', r)
        call expect(r, SAFETY_UNDEF_MAYBE, 8, 'x may be used', 'one branch defines x')
        call expect(r, SAFETY_UNDEF_DEFINITE, 9, 'z is used', 'z never defined')
        call expect(r, SAFETY_UNDEF_MAYBE, 13, 'result f', 'result on one path')
        call expect_count(r, 3, 'defined w and the unreferenced output are clean')
        call safety_check_source( &
            'subroutine batch(n, y)'//nl// &
            '    integer, intent(in) :: n'//nl// &
            '    real, intent(out) :: y(n)'//nl// &
            '#include "batch_body.inc"'//nl// &
            'end subroutine batch'//nl, 'batch.F90', '', r)
        call expect_count(r, 0, 'body from an include file is not judged')
    end subroutine test_definite_initialisation

    subroutine test_error_status()
        type(safety_result_t) :: r
        character(len=:), allocatable :: source

        source = &
            'module status'//nl// &
            'contains'//nl// &
            '    subroutine ignored(u)'//nl// &
            '        integer, intent(in) :: u'//nl// &
            '        integer :: ios, ierr'//nl// &
            '        real :: v'//nl// &
            '        real, allocatable :: t(:)'//nl// &
            '        read (u, *, iostat=ios) v'//nl// &
            '        read (u, *, iostat=ios) v'//nl// &
            '        if (ios /= 0) return'//nl// &
            '        allocate (t(3), stat=ierr)'//nl// &
            '        print *, v'//nl// &
            '    end subroutine ignored'//nl// &
            '    subroutine checked(u)'//nl// &
            '        integer, intent(in) :: u'//nl// &
            '        integer :: ios'//nl// &
            '        real :: v'//nl// &
            '        read (u, *, iostat=ios) v'//nl// &
            '        if (ios /= 0) return'//nl// &
            '        print *, v'//nl// &
            '    end subroutine checked'//nl// &
            '    subroutine solve(info)'//nl// &
            '        integer, intent(out) :: info'//nl// &
            '        !$fo must_use(info)'//nl// &
            '        info = 0'//nl// &
            '    end subroutine solve'//nl// &
            '    subroutine caller()'//nl// &
            '        integer :: info'//nl// &
            '        call solve(info)'//nl// &
            '    end subroutine caller'//nl// &
            'end module status'//nl
        call safety_check_source(source, 'status.f90', '', r)
        call expect(r, SAFETY_STATUS_DEFINITE, 9, 'overwritten', 'second read')
        call expect(r, SAFETY_STATUS_DEFINITE, 11, 'ierr is never checked', 'stat=')
        call expect(r, SAFETY_STATUS_DEFINITE, 29, 'info is never checked', &
            'must_use directive')
        call expect_count(r, 3, 'checked status is clean')
    end subroutine test_error_status

    subroutine test_aliasing()
        type(safety_result_t) :: r
        character(len=:), allocatable :: source

        source = &
            'module alias'//nl// &
            '    implicit none'//nl// &
            '    real :: field(4)'//nl// &
            'contains'//nl// &
            '    subroutine scale(a, b)'//nl// &
            '        real, intent(inout) :: a(:)'//nl// &
            '        real, intent(in) :: b(:)'//nl// &
            '        a = 2.0*b'//nl// &
            '    end subroutine scale'//nl// &
            '    subroutine user(k)'//nl// &
            '        integer, intent(in) :: k'//nl// &
            '        real :: u(10)'//nl// &
            '        u = 1.0'//nl// &
            '        call scale(u, u)'//nl// &
            '        call scale(u(1:5), u(6:10))'//nl// &
            '        call scale(u(1:6), u(5:10))'//nl// &
            '        call scale(u(k:k), u(k + 1:k + 1))'//nl// &
            '    end subroutine user'//nl// &
            '    subroutine reads_field(v)'//nl// &
            '        real, intent(inout) :: v(:)'//nl// &
            '        v = field'//nl// &
            '    end subroutine reads_field'//nl// &
            '    subroutine global_user()'//nl// &
            '        call reads_field(field)'//nl// &
            '    end subroutine global_user'//nl// &
            'end module alias'//nl
        call safety_check_source(source, 'alias.f90', '', r)
        call expect(r, SAFETY_ALIAS_DEFINITE, 14, 'u is passed to both', 'same array')
        call expect(r, SAFETY_ALIAS_DEFINITE, 16, 'u is passed to both', 'overlap')
        call expect(r, SAFETY_ALIAS_DEFINITE, 24, 'module variable', 'module data')
        call expect_count(r, 3, 'disjoint sections are clean')
        source = &
            'module parts'//nl// &
            '    implicit none'//nl// &
            '    type :: ring_t'//nl// &
            '        real :: x(3), b(3)'//nl// &
            '        real, allocatable :: w(:)'//nl// &
            '        real, pointer :: p(:) => null(), q(:) => null()'//nl// &
            '        type(ring_t), pointer :: next => null()'//nl// &
            '    end type ring_t'//nl// &
            'contains'//nl// &
            '    subroutine scale(a, b)'//nl// &
            '        real, intent(inout) :: a(:)'//nl// &
            '        real, intent(in) :: b(:)'//nl// &
            '        a = 2.0*b'//nl// &
            '    end subroutine scale'//nl// &
            '    subroutine user(rings, j)'//nl// &
            '        type(ring_t), intent(inout) :: rings(:)'//nl// &
            '        integer, intent(in) :: j'//nl// &
            '        call scale(rings(j)%x(:), rings(j)%b(:))'//nl// &
            '        call scale(rings(j)%w(1:2), rings(1)%x(2:3))'//nl// &
            '        call scale(rings(j)%p(1:2), rings(j)%q(1:2))'//nl// &
            '        call scale(rings(j)%x(1:2), rings(1)%x(2:3))'//nl// &
            '        call scale(rings(j)%next%x(:), rings(j)%next%b(:))'//nl// &
            '    end subroutine user'//nl// &
            'end module parts'//nl
        call safety_check_source(source, 'parts.f90', '', r)
        call expect(r, SAFETY_ALIAS_MAYBE, 20, 'rings is passed to both', &
            'pointer components may share a target')
        call expect(r, SAFETY_ALIAS_MAYBE, 21, 'rings is passed to both', &
            'one component of possibly the same element')
        call expect(r, SAFETY_ALIAS_MAYBE, 22, 'rings is passed to both', &
            'components below a pointer component')
        call expect_count(r, 3, 'distinct non-pointer components are disjoint')
    end subroutine test_aliasing

    subroutine test_races()
        type(safety_result_t) :: r
        character(len=:), allocatable :: source

        source = &
            'module races'//nl// &
            '    implicit none'//nl// &
            '    integer :: counter = 0, scratch'//nl// &
            '    real :: table(100)'//nl// &
            '    !$omp threadprivate(scratch)'//nl// &
            'contains'//nl// &
            '    subroutine fill(n)'//nl// &
            '        integer, intent(in) :: n'//nl// &
            '        integer :: i'//nl// &
            '        !$omp parallel do'//nl// &
            '        do i = 1, n'//nl// &
            '            table(i) = real(i)'//nl// &
            '            scratch = i'//nl// &
            '            counter = counter + 1'//nl// &
            '            call bump()'//nl// &
            '            !$omp critical'//nl// &
            '            counter = counter + 1'//nl// &
            '            !$omp end critical'//nl// &
            '        end do'//nl// &
            '        !$omp end parallel do'//nl// &
            '    end subroutine fill'//nl// &
            '    subroutine bump()'//nl// &
            '        counter = counter + 1'//nl// &
            '    end subroutine bump'//nl// &
            'end module races'//nl
        call safety_check_source(source, 'races.f90', '', r)
        call expect(r, SAFETY_RACE_DEFINITE, 14, 'counter', 'shared write')
        call expect(r, SAFETY_RACE_MAYBE, 15, 'bump writes', 'write in a callee')
        call expect_count(r, 2, 'per-iteration, threadprivate and critical writes')
    end subroutine test_races

    subroutine test_overflow()
        type(safety_result_t) :: r
        character(len=:), allocatable :: source

        source = &
            'subroutine overflow()'//nl// &
            '    integer :: n, m'//nl// &
            '    n = 50000'//nl// &
            '    m = n*n'//nl// &
            '    print *, m'//nl// &
            'end subroutine overflow'//nl
        call safety_check_source(source, 'overflow.f90', '', r)
        call expect(r, SAFETY_OVERFLOW_DEFINITE, 4, '32-bit', '50000**2')
    end subroutine test_overflow

    subroutine test_summary_round_trip()
        type(safety_result_t) :: r
        type(summary_set_t) :: set
        character(len=:), allocatable :: error, text

        call safety_check_source(fields_module(), 'fields.f90', '', r)
        call summary_read(r%summary, set, error)
        if (len(error) > 0) call fail('summary does not read back: '//error)
        call summary_write(set, text)
        if (text /= r%summary) call fail('summary changes on a round trip')
        call summary_read('not a summary', set, error)
        if (len(error) == 0) call fail('garbage accepted as a summary')
    end subroutine test_summary_round_trip

    subroutine test_unsafe_directive()
        type(safety_result_t) :: r
        character(len=:), allocatable :: source

        source = &
            'module marked'//nl// &
            '    integer :: hits = 0'//nl// &
            'contains'//nl// &
            '    subroutine reset()'//nl// &
            '        !$fo unsafe(global):'//nl// &
            '        hits = 0'//nl// &
            '    end subroutine reset'//nl// &
            '    subroutine reset_marked()'//nl// &
            '        !$fo unsafe(global): counter shared by design'//nl// &
            '        hits = 0'//nl// &
            '    end subroutine reset_marked'//nl// &
            'end module marked'//nl
        call safety_check_source(source, 'marked.f90', '', r)
        call expect(r, SAFETY_UNSAFE_DIRECTIVE, 5, 'reason', 'reason is mandatory')
        call expect_count(r, 1, 'directive with a reason')
        if (index(r%summary, 'unsafe global:counter%20shared%20by%20design') == 0) &
            call fail('summary lacks the unsafe inventory entry')
    end subroutine test_unsafe_directive

    subroutine test_status_dependent_effects()
        !! Outputs a callee provides only on success are complete after the
        !! caller checks the status; a callee that never returns ends the
        !! path; an absent optional dummy and an empty array need nothing.
        type(safety_result_t) :: r
        character(len=:), allocatable :: source

        source = &
            'module status_effects'//nl// &
            '    implicit none'//nl// &
            'contains'//nl// &
            '    subroutine make(n, x, values, status)'//nl// &
            '        integer, intent(in) :: n'//nl// &
            '        real, allocatable, intent(out) :: x(:)'//nl// &
            '        real, intent(out) :: values(3)'//nl// &
            '        integer, intent(out) :: status'//nl// &
            '        status = 1'//nl// &
            '        if (n < 1) return'//nl// &
            '        allocate (x(n))'//nl// &
            '        values = 0.0'//nl// &
            '        status = 0'//nl// &
            '    end subroutine make'//nl// &
            '    subroutine fail()'//nl// &
            '        error stop 1'//nl// &
            '    end subroutine fail'//nl// &
            '    subroutine checked(n)'//nl// &
            '        integer, intent(in) :: n'//nl// &
            '        real, allocatable :: x(:)'//nl// &
            '        real :: values(3)'//nl// &
            '        integer :: st'//nl// &
            '        call make(n, x, values, st)'//nl// &
            '        if (st /= 0) call fail()'//nl// &
            '        x = 1.0'//nl// &
            '        print *, values'//nl// &
            '    end subroutine checked'//nl// &
            '    subroutine unchecked(n)'//nl// &
            '        integer, intent(in) :: n'//nl// &
            '        real, allocatable :: x(:)'//nl// &
            '        real :: values(3)'//nl// &
            '        integer :: st'//nl// &
            '        call make(n, x, values, st)'//nl// &
            '        x = 1.0'//nl// &
            '        print *, values, st'//nl// &
            '    end subroutine unchecked'//nl// &
            '    subroutine logical_status(n, x, ok)'//nl// &
            '        integer, intent(in) :: n'//nl// &
            '        real, intent(out) :: x'//nl// &
            '        logical, intent(out) :: ok'//nl// &
            '        ok = .false.'//nl// &
            '        if (n < 1) return'//nl// &
            '        x = 2.0'//nl// &
            '        ok = .true.'//nl// &
            '    end subroutine logical_status'//nl// &
            '    subroutine logical_caller(n)'//nl// &
            '        integer, intent(in) :: n'//nl// &
            '        real :: x'//nl// &
            '        logical :: ok'//nl// &
            '        call logical_status(n, x, ok)'//nl// &
            '        if (.not. ok) return'//nl// &
            '        print *, x'//nl// &
            '    end subroutine logical_caller'//nl// &
            '    subroutine optional_out(a, b)'//nl// &
            '        real, intent(in) :: a'//nl// &
            '        real, intent(out), optional :: b'//nl// &
            '        if (present(b)) b = 0.0'//nl// &
            '        if (present(b)) b = b + a'//nl// &
            '    end subroutine optional_out'//nl// &
            '    subroutine fill(p, n)'//nl// &
            '        integer, intent(in) :: n'//nl// &
            '        real, intent(out) :: p(:)'//nl// &
            '        real :: q(n)'//nl// &
            '        integer :: i'//nl// &
            '        do i = 1, size(p)'//nl// &
            '            p(i) = 1.0'//nl// &
            '        end do'//nl// &
            '        do i = 1, n'//nl// &
            '            q(i) = 2.0'//nl// &
            '        end do'//nl// &
            '        print *, q'//nl// &
            '    end subroutine fill'//nl// &
            'end module status_effects'//nl
        call safety_check_source(source, 'status_effects.f90', '', r)
        call expect(r, SAFETY_ALLOC_MAYBE, 34, 'x is assigned', 'status not checked')
        call expect(r, SAFETY_UNDEF_MAYBE, 35, 'values may be used', &
            'output of a failed call')
        call expect_count(r, 2, 'checked status, logical status, present, empty array')
        if (index(r%summary, 'status arg:4 eq=0') == 0 .or. &
            index(r%summary, 'cond arg:2 al_in=A al_out=U') == 0 .or. &
            index(r%summary, 'proc fail kind=subroutine public=1 sound=1 returns=0') &
            == 0) call fail('summary lacks status, cond or returns records')
    end subroutine test_status_dependent_effects

    subroutine test_data_sharing()
        !! Variables of the procedure written by parallel iterations need a
        !! private, local or reduction clause unless each iteration writes its
        !! own element.
        type(safety_result_t) :: r
        character(len=:), allocatable :: source

        source = &
            'subroutine kernels(a, b, n)'//nl// &
            '    integer, intent(in) :: n'//nl// &
            '    real, intent(inout) :: a(n), b(n)'//nl// &
            '    real :: t, total'//nl// &
            '    integer :: i, j'//nl// &
            '    total = 0.0'//nl// &
            '    !$omp parallel do'//nl// &
            '    do i = 1, n'//nl// &
            '        t = a(i)*2.0'//nl// &
            '        a(i) = t'//nl// &
            '        do j = 1, 3'//nl// &
            '            b(2*i - 1) = b(i) + j'//nl// &
            '        end do'//nl// &
            '        b(i/2) = 0.0'//nl// &
            '    end do'//nl// &
            '    !$omp end parallel do'//nl// &
            '    !$omp parallel do private(t) reduction(+:total)'//nl// &
            '    do i = 1, n'//nl// &
            '        t = a(i)'//nl// &
            '        total = total + t'//nl// &
            '    end do'//nl// &
            '    !$omp end parallel do'//nl// &
            '    !$omp parallel'//nl// &
            '    !$omp single'//nl// &
            '    total = 1.0'//nl// &
            '    !$omp end single'//nl// &
            '    !$omp end parallel'//nl// &
            '    do concurrent (i = 1:n) local(t)'//nl// &
            '        t = a(i)'//nl// &
            '        a(i) = t'//nl// &
            '    end do'//nl// &
            '    print *, total'//nl// &
            'end subroutine kernels'//nl
        call safety_check_source(source, 'sharing.f90', '', r)
        call expect(r, SAFETY_RACE_DEFINITE, 9, 'shared variable t', 'shared scalar')
        call expect(r, SAFETY_RACE_MAYBE, 12, 'shared variable b', &
            'iteration (i + 1)/2 reads b(2*i - 1)')
        call expect(r, SAFETY_RACE_MAYBE, 14, 'shared variable b', &
            'index not injective in i')
        call expect_count(r, 3, 'injective indices, clauses, single, local')
    end subroutine test_data_sharing

    subroutine test_sharing_precision()
        !! Indices of DO loops inside a parallel region are private, an
        !! element of an array component is no function reference, a value of
        !! omp_get_thread_num selects one slot per thread, and no call can
        !! define an intent(in) dummy.
        type(safety_result_t) :: r
        character(len=:), allocatable :: source

        source = &
            'module sharing'//nl// &
            '    implicit none'//nl// &
            '    type :: strip_t'//nl// &
            '        real, allocatable :: normal(:, :, :)'//nl// &
            '        real :: scale(4)'//nl// &
            '    end type strip_t'//nl// &
            'contains'//nl// &
            '    subroutine action(s, n, y, w, g)'//nl// &
            '        type(strip_t), intent(in) :: s'//nl// &
            '        integer, intent(in) :: n'//nl// &
            '        real, intent(inout) :: y(n, n), w(n, 8, 2)'//nl// &
            '        real, intent(in) :: g'//nl// &
            '        real :: nr'//nl// &
            '        integer :: i, j, t, u'//nl// &
            '        !$omp parallel do collapse(2) private(nr)'//nl// &
            '        do j = 1, n'//nl// &
            '            do i = 1, n'//nl// &
            '                nr = s%normal(1, i, j) + s%scale(1)'//nl// &
            '                y(i, j) = nr'//nl// &
            '            end do'//nl// &
            '        end do'//nl// &
            '        !$omp end parallel do'//nl// &
            '        !$omp parallel private(i, t, u)'//nl// &
            '        t = 1'//nl// &
            '        !$ t = omp_get_thread_num() + 1'//nl// &
            '        u = 1'//nl// &
            '        !$ u = omp_get_thread_num() + 1'//nl// &
            '        u = u + 1'//nl// &
            '        !$omp do'//nl// &
            '        do j = 1, n'//nl// &
            '            call fill(w(:, t, 1), g)'//nl// &
            '            call fill(w(:, u, 2), g)'//nl// &
            '        end do'//nl// &
            '        !$omp end do'//nl// &
            '        !$omp end parallel'//nl// &
            '    end subroutine action'//nl// &
            'end module sharing'//nl
        call safety_check_source(source, 'sharing.f90', '', r)
        call expect(r, SAFETY_RACE_MAYBE, 32, 'shared variable w', &
            'thread number changed after it was taken')
        call expect_count(r, 1, 'loop indices, component elements, thread slots')
        source = &
            'subroutine device(n, a, total)'//nl// &
            '    integer, intent(in) :: n'//nl// &
            '    real, intent(inout) :: a(n)'//nl// &
            '    real, intent(out) :: total'//nl// &
            '    real :: t'//nl// &
            '    integer :: i'//nl// &
            '    total = 0'//nl// &
            '    !$omp target teams distribute parallel do map(tofrom:a)'//nl// &
            '    do i = 1, n'//nl// &
            '        t = a(i)'//nl// &
            '        a(i) = 2*t'//nl// &
            '    end do'//nl// &
            '    !$omp end target teams distribute parallel do'//nl// &
            '    !$omp teams distribute private(t) reduction(+:total)'//nl// &
            '    do i = 1, n'//nl// &
            '        t = a(i)'//nl// &
            '        total = total + t'//nl// &
            '    end do'//nl// &
            'end subroutine device'//nl
        call safety_check_source(source, 'device.f90', '', r)
        call expect(r, SAFETY_RACE_DEFINITE, 10, 'shared variable t', &
            'combined target construct')
        call expect_count(r, 1, 'private and reduction clauses of teams distribute')
        source = &
            'subroutine regions(n, out, width)'//nl// &
            '    integer, intent(in) :: n'//nl// &
            '    real, intent(out) :: out(n), width'//nl// &
            '    real, allocatable :: phi(:)'//nl// &
            '    real :: lower, upper'//nl// &
            '    integer :: node, e'//nl// &
            '    !$omp parallel sections default(shared)'//nl// &
            '    !$omp section'//nl// &
            '    lower = 1.0'//nl// &
            '    !$omp section'//nl// &
            '    upper = 2.0'//nl// &
            '    !$omp end parallel sections'//nl// &
            '    width = upper - lower'//nl// &
            '    !$omp parallel do default(shared) private(node)'//nl// &
            '    do node = 1, n'//nl// &
            '        block'//nl// &
            '            integer :: e'//nl// &
            '            e = node'//nl// &
            '            out(node) = real(e)'//nl// &
            '        end block'//nl// &
            '    end do'//nl// &
            '    !$omp end parallel do'//nl// &
            '    !$omp parallel default(shared) private(phi)'//nl// &
            '    allocate (phi(3))'//nl// &
            '    phi = 1'//nl// &
            '    !$omp end parallel'//nl// &
            '    allocate (phi(4))'//nl// &
            '    phi = 2'//nl// &
            '    e = 0'//nl// &
            '    width = width + sum(phi) + e'//nl// &
            'end subroutine regions'//nl
        call safety_check_source(source, 'regions.f90', '', r)
        call expect_count(r, 0, 'sections, a BLOCK in a loop, a private allocatable')
        source = &
            'module rings'//nl// &
            '    implicit none'//nl// &
            '    type :: ring_t'//nl// &
            '        real, allocatable :: x(:, :), t(:)'//nl// &
            '    end type ring_t'//nl// &
            'contains'//nl// &
            '    subroutine fill(sr, np)'//nl// &
            '        type(ring_t), intent(inout) :: sr'//nl// &
            '        integer, intent(in) :: np'//nl// &
            '        integer :: k'//nl// &
            '        !$omp parallel do'//nl// &
            '        do k = 1, np'//nl// &
            '            sr%x(:, k) = [real(k), 0.0]'//nl// &
            '            sr%t(k) = sr%x(1, k)'//nl// &
            '        end do'//nl// &
            '        !$omp end parallel do'//nl// &
            '        !$omp parallel do'//nl// &
            '        do k = 1, np - 1'//nl// &
            '            sr%x(:, k) = sr%x(:, k + 1)'//nl// &
            '        end do'//nl// &
            '        !$omp end parallel do'//nl// &
            '    end subroutine fill'//nl// &
            'end module rings'//nl
        call safety_check_source(source, 'rings.f90', '', r)
        call expect(r, SAFETY_RACE_MAYBE, 19, 'shared variable sr', &
            'iteration k + 1 writes what k reads')
        call expect_count(r, 1, 'components of one object, each element per iteration')
    end subroutine test_sharing_precision

    subroutine test_disjoint_iterations()
        !! Element writes of different parallel iterations go to disjoint
        !! elements when z3 finds no two iterations that overlap: affine
        !! indices of an inner loop, sections strided by the loop step, and
        !! row ranges of a required nondecreasing pointer array.
        type(safety_result_t) :: r
        character(len=:), allocatable :: source
        integer :: status, command_status

        ! Without a shell or without z3 the proofs cannot run.
        status = 1
        call execute_command_line('command -v z3 > /dev/null 2>&1', exitstat=status, &
            cmdstat=command_status)
        if (command_status /= 0 .or. status /= 0) then
            print '(a)', 'SKIP: disjoint iterations need z3'
            return
        end if
        source = &
            'module disjoint'//nl// &
            '    implicit none'//nl// &
            '    type :: csr_t'//nl// &
            '        integer :: n'//nl// &
            '        integer, allocatable :: rowptr(:)'//nl// &
            '    end type csr_t'//nl// &
            'contains'//nl// &
            '    subroutine blocks(nt, nx, r, h, m)'//nl// &
            '        integer, intent(in) :: nt, nx, m'//nl// &
            '        real, intent(inout) :: r(:), h(:, :)'//nl// &
            '        integer :: it, j, k, first, last'//nl// &
            '        !$omp parallel do private(j, k)'//nl// &
            '        do it = 1, nt'//nl// &
            '            do j = 1, nx'//nl// &
            '                k = j + (it - 1)*nx'//nl// &
            '                r(k) = 0'//nl// &
            '            end do'//nl// &
            '        end do'//nl// &
            '        !$omp end parallel do'//nl// &
            '        !$omp parallel do private(j, k)'//nl// &
            '        do it = 1, nt'//nl// &
            '            do j = 1, nx'//nl// &
            '                k = j + (it - 1)*(nx - 1)'//nl// &
            '                r(k) = 0'//nl// &
            '            end do'//nl// &
            '        end do'//nl// &
            '        !$omp end parallel do'//nl// &
            '        !$omp parallel do private(last)'//nl// &
            '        do first = 1, m, 64'//nl// &
            '            last = min(m, first + 63)'//nl// &
            '            h(first:last, 1) = 0'//nl// &
            '            r(first) = h( &'//nl// &
            '                last, 1)'//nl// &
            '        end do'//nl// &
            '        !$omp end parallel do'//nl// &
            '        !$omp parallel do private(last)'//nl// &
            '        do first = 1, m, 64'//nl// &
            '            last = min(m, first + 64)'//nl// &
            '            h(first:last, 2) = 0'//nl// &
            '        end do'//nl// &
            '        !$omp end parallel do'//nl// &
            '    end subroutine blocks'//nl// &
            '    subroutine rows(op, v)'//nl// &
            '        type(csr_t), intent(in) :: op'//nl// &
            '        real, intent(inout) :: v(:)'//nl// &
            '        integer :: i'//nl// &
            '        !$fo require(all(op%rowptr(2:op%n + 1) >= op%rowptr(1:op%n)))'//nl// &
            '        !$omp parallel do'//nl// &
            '        do i = 1, op%n'//nl// &
            '            v(op%rowptr(i):op%rowptr(i + 1) - 1) = 0'//nl// &
            '        end do'//nl// &
            '        !$omp end parallel do'//nl// &
            '    end subroutine rows'//nl// &
            '    subroutine any_rows(op, v)'//nl// &
            '        type(csr_t), intent(in) :: op'//nl// &
            '        real, intent(inout) :: v(:)'//nl// &
            '        integer :: i'//nl// &
            '        !$omp parallel do'//nl// &
            '        do i = 1, op%n'//nl// &
            '            v(op%rowptr(i):op%rowptr(i + 1) - 1) = 0'//nl// &
            '        end do'//nl// &
            '        !$omp end parallel do'//nl// &
            '    end subroutine any_rows'//nl// &
            'end module disjoint'//nl
        call safety_check_source(source, 'disjoint.f90', '', r)
        call expect_proof(r, 16, 'unsat', 'k = j + (it - 1)*nx with j = 1..nx')
        call expect_proof(r, 24, 'sat', 'blocks of nx - 1 elements overlap')
        call expect_proof(r, 31, 'unsat', 'sections of width 64 at step 64, own reads')
        call expect_proof(r, 39, 'sat', 'sections of width 65 at step 64')
        call expect_proof(r, 50, 'unsat', 'rows of a nondecreasing rowptr')
        call expect_proof(r, 60, 'sat', 'rows without the requirement')
        call safety_check_source( &
            'subroutine stencil_adjoint(n, f_b, z_b)'//nl// &
            '    integer, intent(in) :: n'//nl// &
            '    real, intent(in) :: f_b(n)'//nl// &
            '    real, intent(inout) :: z_b(0:n + 1)'//nl// &
            '    integer :: i'//nl// &
            '    !$omp parallel do'//nl// &
            '    do i = 1, n'//nl// &
            '        z_b(i - 1) = z_b(i - 1) + f_b(i)'//nl// &
            '        z_b(i + 1) = z_b(i + 1) + f_b(i)'//nl// &
            '    end do'//nl// &
            '    !$omp end parallel do'//nl// &
            '    !$omp parallel do'//nl// &
            '    do i = 1, n'//nl// &
            '        z_b(i) = z_b(i) + f_b(i)'//nl// &
            '    end do'//nl// &
            '    !$omp end parallel do'//nl// &
            'end subroutine stencil_adjoint'//nl, 'stencil.f90', '', r)
        call expect(r, SAFETY_RACE_MAYBE, 8, 'shared variable z_b', &
            'iteration i + 2 writes z_b(i + 1) as well')
        call expect_proof(r, 8, 'sat', 'scatter with neighbouring offsets')
        call expect_count(r, 2, 'one subscript for every reference is race-free')
    end subroutine test_disjoint_iterations

    subroutine expect_proof(res, line, answer, what)
        type(safety_result_t), intent(in) :: res
        integer, intent(in) :: line
        character(len=*), intent(in) :: answer, what
        integer :: k, unit, ios
        character(len=16) :: got
        character(len=64) :: script, output

        ! Concurrent runs in one directory must not read each other's scripts.
        write (script, '(a,i0,a)') 'test_disjoint_obligation_', getpid(), '.smt2'
        write (output, '(a,i0,a)') 'test_disjoint_obligation_', getpid(), '.out'
        do k = 1, size(res%obligations)
            if (res%obligations(k)%line /= line) cycle
            if (res%obligations(k)%code /= SAFETY_RACE_MAYBE) cycle
            open (newunit=unit, file=trim(script), status='replace', action='write')
            write (unit, '(a)') res%obligations(k)%smt
            close (unit)
            call execute_command_line('z3 -T:20 -smt2 '//trim(script)// &
                ' > '//trim(output), cmdstat=ios)
            open (newunit=unit, file=trim(output), status='old', action='read', iostat=ios)
            got = ''
            if (ios == 0) read (unit, '(a)', iostat=ios) got
            if (ios == 0) close (unit, status='delete')
            open (newunit=unit, file=trim(script), status='old')
            close (unit, status='delete')
            if (trim(got) /= answer) call fail(what//': z3 answers '//trim(got))
            return
        end do
        call fail(what//': no race obligation')
        call show(res)
    end subroutine expect_proof

    subroutine test_deep_use_chain()
        !! A module variable reached through eight nested USE statements is
        !! visible to the program like a directly used one.
        type(safety_result_t) :: r
        character(len=:), allocatable :: source
        integer :: k
        character(len=1) :: d, e

        source = ''
        do k = 1, 7
            d = achar(iachar('0') + k)
            e = achar(iachar('0') + k + 1)
            source = source//'module c'//d//nl//'    use c'//e//nl// &
                '    implicit none'//nl//'end module c'//d//nl
        end do
        source = 'module c8'//nl//'    implicit none'//nl// &
            '    real, allocatable :: deep(:)'//nl//'end module c8'//nl//source// &
            'program main'//nl//'    use c1'//nl//'    implicit none'//nl// &
            '    deep = 1.0'//nl//'end program main'//nl
        call safety_check_source(source, 'chain.f90', '', r)
        call expect(r, SAFETY_ALLOC_DEFINITE, 36, 'deep is assigned', &
            'variable eight modules down')
    end subroutine test_deep_use_chain

    subroutine test_loop_outputs()
        !! A counted loop over the extent of several outputs defines all of
        !! them: zero trips mean every one is empty.
        type(safety_result_t) :: r

        call safety_check_source( &
            'subroutine columns(n, x, f, g, h)'//nl// &
            '    integer, intent(in) :: n'//nl// &
            '    real, intent(in) :: x(n)'//nl// &
            '    real, intent(out) :: f(n), g(n), h(n + 1)'//nl// &
            '    integer :: i'//nl// &
            '    do i = 1, n'//nl// &
            '        f(i) = x(i)'//nl// &
            '        g(i) = 2*x(i)'//nl// &
            '        h(i) = 3*x(i)'//nl// &
            '    end do'//nl// &
            'end subroutine columns'//nl, 'columns.f90', '', r)
        call expect(r, SAFETY_UNDEF_MAYBE, 1, 'intent(out) h of columns', &
            'h has one element more than the loop covers')
        call expect_count(r, 1, 'f and g have the extent of the loop')
        call safety_check_source( &
            'subroutine blocks(n, x, f)'//nl// &
            '    integer, intent(in) :: n'//nl// &
            '    real, intent(in) :: x(n)'//nl// &
            '    real, intent(out) :: f(n)'//nl// &
            '    integer :: lo, hi'//nl// &
            '    do lo = 1, n, 64'//nl// &
            '        hi = min(n, lo + 63)'//nl// &
            '        f(lo:hi) = x(lo:hi)'//nl// &
            '    end do'//nl// &
            'end subroutine blocks'//nl, 'blocks.f90', '', r)
        call expect_count(r, 0, 'a loop with step 64 over the extent of f')
        call safety_check_source( &
            'subroutine sweeps(nc, u, y)'//nl// &
            '    integer, intent(in) :: nc'//nl// &
            '    real, intent(in) :: u(8)'//nl// &
            '    real, intent(out) :: y(8)'//nl// &
            '    real :: work(8), other(8)'//nl// &
            '    integer :: cell, m'//nl// &
            '    y = 0'//nl// &
            '    do cell = 1, nc'//nl// &
            '        work(cell) = u(cell)'//nl// &
            '    end do'//nl// &
            '    do cell = 1, nc'//nl// &
            '        y(cell) = 2*work(cell)'//nl// &
            '    end do'//nl// &
            '    m = nc + 1'//nl// &
            '    do cell = 1, m'//nl// &
            '        y(cell) = work(cell)'//nl// &
            '    end do'//nl// &
            '    do cell = 1, nc'//nl// &
            '        y(cell) = other(cell)'//nl// &
            '    end do'//nl// &
            'end subroutine sweeps'//nl, 'sweeps.f90', '', r)
        call expect(r, SAFETY_UNDEF_MAYBE, 16, 'work may be used', &
            'a loop with other bounds')
        call expect(r, SAFETY_UNDEF_MAYBE, 19, 'other may be used', 'never defined')
        call expect_count(r, 2, 'a second loop over 1..nc reads what the first defined')
        call safety_check_source( &
            'module extents'//nl// &
            '    implicit none'//nl// &
            '    type :: op_t'//nl// &
            '        integer :: nz'//nl// &
            '    end type op_t'//nl// &
            'contains'//nl// &
            '    subroutine shapes(o, m, n, x, s)'//nl// &
            '        type(op_t), intent(in) :: o'//nl// &
            '        integer, intent(in) :: m, n'//nl// &
            '        real, intent(in) :: x(:)'//nl// &
            '        real, intent(out) :: s'//nl// &
            '        real :: a(o%nz), b(2*n), d(min(m, n)), t(size(x))'//nl// &
            '        integer :: i'//nl// &
            '        do i = 1, o%nz'//nl// &
            '            a(i) = i'//nl// &
            '        end do'//nl// &
            '        do i = 1, 2*n'//nl// &
            '            b(i) = i'//nl// &
            '        end do'//nl// &
            '        do i = 1, min(m, n)'//nl// &
            '            d(i) = i'//nl// &
            '        end do'//nl// &
            '        do i = 1, size(x)'//nl// &
            '            t(i) = x(i)'//nl// &
            '        end do'//nl// &
            '        s = sum(a) + sum(b) + sum(d) + sum(t)'//nl// &
            '    end subroutine shapes'//nl// &
            '    subroutine copied(f, g)'//nl// &
            '        real, intent(out) :: f(:), g(:)'//nl// &
            '        integer :: i, m'//nl// &
            '        m = size(f)'//nl// &
            '        do i = 1, m'//nl// &
            '            f(i) = i'//nl// &
            '        end do'//nl// &
            '        m = size(g)'//nl// &
            '        m = m - 1'//nl// &
            '        do i = 1, m'//nl// &
            '            g(i) = i'//nl// &
            '        end do'//nl// &
            '    end subroutine copied'//nl// &
            '    subroutine moved(n, s)'//nl// &
            '        integer, intent(inout) :: n'//nl// &
            '        real, intent(out) :: s'//nl// &
            '        real :: b(2*n)'//nl// &
            '        integer :: i'//nl// &
            '        n = n + 1'//nl// &
            '        do i = 1, 2*n'//nl// &
            '            b(i) = i'//nl// &
            '        end do'//nl// &
            '        s = sum(b)'//nl// &
            '    end subroutine moved'//nl// &
            'end module extents'//nl, 'extents.f90', '', r)
        call expect(r, SAFETY_UNDEF_MAYBE, 28, 'intent(out) g of copied', &
            'the loop stops one short of size(g)')
        call expect(r, SAFETY_UNDEF_MAYBE, 50, 'b may be used', &
            'the bound changed after the declaration')
        call expect_count(r, 2, 'loops up to the declared or copied extent')
    end subroutine test_loop_outputs

    subroutine test_bounds_from_guards()
        !! A comparison of two variables bounds one by the other.
        type(safety_result_t) :: r

        call safety_check_source( &
            'subroutine band(m, tt)'//nl// &
            '    integer, intent(in) :: m'//nl// &
            '    real, intent(inout) :: tt(m, m)'//nl// &
            '    integer :: i, j'//nl// &
            '    do i = 1, m'//nl// &
            '        if (i < m) tt(i, i + 1) = 0'//nl// &
            '        if (i <= m) tt(i, i + 1) = 1'//nl// &
            '        j = i + 1'//nl// &
            '        if (m > i) tt(i, j) = 2'//nl// &
            '    end do'//nl// &
            'end subroutine band'//nl, 'band.f90', '', r)
        call expect(r, SAFETY_BOUNDS_MAYBE, 7, 'may exceed its upper bound by 1', &
            'i <= m allows i + 1 = m + 1')
        call expect_count(r, 1, 'i < m and m > i keep i + 1 within m')
    end subroutine test_bounds_from_guards

    subroutine test_assert_helpers()
        !! A helper that stops when its condition is false makes the
        !! condition hold after the call.
        type(safety_result_t) :: r

        call safety_check_source( &
            'module checks'//nl// &
            '    implicit none'//nl// &
            'contains'//nl// &
            '    subroutine require(ok, what)'//nl// &
            '        logical, intent(in) :: ok'//nl// &
            '        character(len=*), intent(in) :: what'//nl// &
            '        if (.not. ok) error stop what'//nl// &
            '    end subroutine require'//nl// &
            '    subroutine report(ok, what)'//nl// &
            '        logical, intent(in) :: ok'//nl// &
            '        character(len=*), intent(in) :: what'//nl// &
            '        if (.not. ok) print *, what'//nl// &
            '    end subroutine report'//nl// &
            '    subroutine make(n, x, st)'//nl// &
            '        integer, intent(in) :: n'//nl// &
            '        real, allocatable, intent(out) :: x(:)'//nl// &
            '        integer, intent(out) :: st'//nl// &
            '        st = 1'//nl// &
            '        if (n < 1) return'//nl// &
            '        allocate (x(n))'//nl// &
            '        x = 0'//nl// &
            '        st = 0'//nl// &
            '    end subroutine make'//nl// &
            '    subroutine user(n)'//nl// &
            '        integer, intent(in) :: n'//nl// &
            '        real, allocatable :: a(:), b(:)'//nl// &
            '        integer :: st'//nl// &
            '        call make(n, a, st)'//nl// &
            '        call require(st == 0, "make")'//nl// &
            '        print *, sum(a)'//nl// &
            '        call make(n, b, st)'//nl// &
            '        call report(st == 0, "make")'//nl// &
            '        print *, sum(b)'//nl// &
            '    end subroutine user'//nl// &
            'end module checks'//nl, 'checks.f90', '', r)
        call expect(r, SAFETY_ALLOC_MAYBE, 33, 'b', 'a helper that only reports')
        call expect_count(r, 1, 'require(st == 0) implies a is allocated')
    end subroutine test_assert_helpers

    subroutine test_lifetimes()
        !! Pointers are non-owning references: their target must outlive
        !! them, be associated when used and be freed only through a pointer.
        type(safety_result_t) :: r
        character(len=:), allocatable :: source

        source = &
            'module life'//nl// &
            '    implicit none'//nl// &
            '    real, pointer :: gp(:) => null()'//nl// &
            '    real, target, allocatable :: store(:)'//nl// &
            'contains'//nl// &
            '    subroutine escape_local()'//nl// &
            '        real, target :: local(4)'//nl// &
            '        local = 1.0'//nl// &
            '        gp => local'//nl// &
            '    end subroutine escape_local'//nl// &
            '    subroutine keep(x)'//nl// &
            '        real, target, intent(in) :: x(:)'//nl// &
            '        gp => x'//nl// &
            '    end subroutine keep'//nl// &
            '    subroutine caller()'//nl// &
            '        real, target :: buffer(3)'//nl// &
            '        buffer = 0.0'//nl// &
            '        call keep(buffer)'//nl// &
            '    end subroutine caller'//nl// &
            '    subroutine after_free()'//nl// &
            '        real, pointer :: p(:)'//nl// &
            '        allocate (store(3))'//nl// &
            '        p => store'//nl// &
            '        deallocate (store)'//nl// &
            '        print *, p(1)'//nl// &
            '    end subroutine after_free'//nl// &
            '    subroutine not_associated()'//nl// &
            '        real, pointer :: p(:)'//nl// &
            '        print *, p(1)'//nl// &
            '    end subroutine not_associated'//nl// &
            '    subroutine bad_free()'//nl// &
            '        real, target :: t(3)'//nl// &
            '        real, pointer :: p(:)'//nl// &
            '        p => t'//nl// &
            '        deallocate (p)'//nl// &
            '    end subroutine bad_free'//nl// &
            '    subroutine fine()'//nl// &
            '        real, pointer :: p(:)'//nl// &
            '        allocate (p(3))'//nl// &
            '        p = 1.0'//nl// &
            '        gp => store'//nl// &
            '        if (associated(p)) deallocate (p)'//nl// &
            '        nullify (p)'//nl// &
            '    end subroutine fine'//nl// &
            'end module life'//nl
        call safety_check_source(source, 'life.f90', '', r)
        call expect(r, SAFETY_LIFETIME_DEFINITE, 6, 'ceases to exist', 'local escapes')
        call expect(r, SAFETY_LIFETIME_DEFINITE, 15, 'buffer', 'stored by callee')
        call expect(r, SAFETY_LIFETIME_DEFINITE, 25, 'deallocated', 'use after free')
        call expect(r, SAFETY_LIFETIME_DEFINITE, 29, 'not associated', 'no target')
        call expect(r, SAFETY_LIFETIME_DEFINITE, 35, 'not allocated through', &
            'freeing a non-pointer target')
        call expect_count(r, 5, 'module targets, allocate, associated, nullify')
        if (index(r%summary, 'stores arg:1 into=life::gp') == 0) &
            call fail('summary lacks the stores record of keep')
    end subroutine test_lifetimes

    subroutine test_components()
        !! Allocatable components of derived-type variables have their own
        !! allocation state.
        type(safety_result_t) :: r
        character(len=:), allocatable :: source

        source = &
            'module comp'//nl// &
            '    implicit none'//nl// &
            '    type :: grid_t'//nl// &
            '        real, allocatable :: x(:)'//nl// &
            '    end type'//nl// &
            '    type(grid_t) :: shared'//nl// &
            'contains'//nl// &
            '    subroutine local_use()'//nl// &
            '        type(grid_t) :: g'//nl// &
            '        g%x(1) = 1.0'//nl// &
            '    end subroutine local_use'//nl// &
            '    subroutine guarded(g)'//nl// &
            '        type(grid_t), intent(inout) :: g'//nl// &
            '        if (.not. allocated(g%x)) allocate (g%x(3))'//nl// &
            '        g%x = 0.0'//nl// &
            '    end subroutine guarded'//nl// &
            '    subroutine outd(g)'//nl// &
            '        type(grid_t), intent(out) :: g'//nl// &
            '        print *, size(g%x)'//nl// &
            '    end subroutine outd'//nl// &
            '    subroutine init_shared()'//nl// &
            '        allocate (shared%x(5))'//nl// &
            '    end subroutine init_shared'//nl// &
            'end module comp'//nl// &
            'program use_comp'//nl// &
            '    use comp'//nl// &
            '    call init_shared()'//nl// &
            '    shared%x = 1.0'//nl// &
            'end program use_comp'//nl
        call safety_check_source(source, 'comp.f90', '', r)
        call expect(r, SAFETY_ALLOC_DEFINITE, 10, 'g%x is assigned', 'local component')
        call expect(r, SAFETY_ALLOC_DEFINITE, 19, 'g%x is inquired', 'intent(out) component')
        call expect_count(r, 2, 'guarded and allocated components')
        if (index(r%summary, 'dtypes grid_t%x:1') == 0) &
            call fail('summary lacks the allocatable component')
    end subroutine test_components

    subroutine test_contracts()
        !! require, ensure and invariant are checked where the analysis can
        !! decide them; the rest become SMT obligations.
        type(safety_result_t) :: r
        character(len=:), allocatable :: source

        source = &
            'module ct'//nl// &
            '    implicit none'//nl// &
            'contains'//nl// &
            '    subroutine solve(m, lda)'//nl// &
            '        integer, intent(in) :: m, lda'//nl// &
            '        !$fo require(lda >= max(1, m))'//nl// &
            '        print *, m, lda'//nl// &
            '    end subroutine solve'//nl// &
            '    subroutine caller(n)'//nl// &
            '        integer, intent(in) :: n'//nl// &
            '        call solve(4, 0)'//nl// &
            '        call solve(4, 4)'//nl// &
            '        if (n < 1 .or. n > 9) return'//nl// &
            '        call solve(n, n)'//nl// &
            '    end subroutine caller'//nl// &
            '    subroutine make(n, x)'//nl// &
            '        integer, intent(in) :: n'//nl// &
            '        real, allocatable, intent(out) :: x(:)'//nl// &
            '        !$fo ensure(size(x) == n)'//nl// &
            '        allocate (x(n))'//nl// &
            '    end subroutine make'//nl// &
            '    subroutine bad_make(n, x)'//nl// &
            '        integer, intent(in) :: n'//nl// &
            '        real, allocatable, intent(out) :: x(:)'//nl// &
            '        !$fo ensure(size(x) == n)'//nl// &
            '        allocate (x(n + 1))'//nl// &
            '    end subroutine bad_make'//nl// &
            '    subroutine loop(n)'//nl// &
            '        integer, intent(in) :: n'//nl// &
            '        integer :: i'//nl// &
            '        do i = 1, n'//nl// &
            '            !$fo invariant(i > n)'//nl// &
            '            print *, i'//nl// &
            '        end do'//nl// &
            '        do i = 1, n'//nl// &
            '            !$fo invariant(i <= n)'//nl// &
            '            print *, i'//nl// &
            '        end do'//nl// &
            '    end subroutine loop'//nl// &
            'end module ct'//nl
        call safety_check_source(source, 'ct.f90', '', r)
        call expect(r, SAFETY_CONTRACT_DEFINITE, 11, 'require(lda >= max(1, m))', &
            'violated precondition')
        call expect(r, SAFETY_CONTRACT_DEFINITE, 22, 'ensure(size(x) == n)', &
            'broken postcondition')
        call expect(r, SAFETY_CONTRACT_DEFINITE, 32, 'invariant(i > n)', &
            'broken invariant')
        call expect(r, SAFETY_CONTRACT_MAYBE, 14, 'is not proven', 'needs a solver')
        call expect_count(r, 4, 'proven contracts are silent')
        if (size(r%obligations) /= 1) then
            call fail('expected one obligation')
        else if (index(r%obligations(1)%smt, '(assert (<= v_n 9))') == 0 .or. &
            index(r%obligations(1)%smt, '(check-sat)') == 0) then
            call fail('obligation lacks facts or the query')
        end if
        if (index(r%summary, 'contract require lda%20>=%20max(1,%20m)') == 0) &
            call fail('summary lacks the require contract')
    end subroutine test_contracts

    subroutine test_definite_precision()
        !! Definite findings need a failing execution: a parenthesized actual
        !! is a copy, an unreferenced intent(out) dummy fails nothing, and a
        !! callee that only inquires shape does not read the value.
        type(safety_result_t) :: r
        character(len=:), allocatable :: source

        source = &
            'module prec'//nl// &
            '    implicit none'//nl// &
            'contains'//nl// &
            '    subroutine step(x0, x1)'//nl// &
            '        real, intent(in) :: x0(2)'//nl// &
            '        real, intent(out) :: x1(2)'//nl// &
            '        x1 = 2*x0'//nl// &
            '    end subroutine step'//nl// &
            '    subroutine solve(x, work, info)'//nl// &
            '        real, intent(inout) :: x(2)'//nl// &
            '        real, intent(out) :: work(*)'//nl// &
            '        integer, intent(out) :: info'//nl// &
            '        x = 2*x'//nl// &
            '        info = 0'//nl// &
            '    end subroutine solve'//nl// &
            '    subroutine sized(f, ok)'//nl// &
            '        real, intent(out) :: f(:)'//nl// &
            '        logical, intent(out) :: ok'//nl// &
            '        ok = size(f) > 0'//nl// &
            '    end subroutine sized'//nl// &
            '    subroutine check(f, ok)'//nl// &
            '        real, intent(in) :: f(:)'//nl// &
            '        logical, intent(out) :: ok'//nl// &
            '        ok = size(f) > 0'//nl// &
            '    end subroutine check'//nl// &
            '    subroutine total(f, t)'//nl// &
            '        real, intent(in) :: f(:)'//nl// &
            '        real, intent(out) :: t'//nl// &
            '        t = sum(f)'//nl// &
            '    end subroutine total'//nl// &
            '    subroutine user()'//nl// &
            '        real :: x(2), w(4), g(3), t'//nl// &
            '        integer :: info'//nl// &
            '        logical :: ok'//nl// &
            '        x = 1'//nl// &
            '        call step((x), x)'//nl// &
            '        call step( ( x ), x)'//nl// &
            '        call solve(x, w, info)'//nl// &
            '        call check(g, ok)'//nl// &
            '        g = 1'//nl// &
            '        call step(x, x)'//nl// &
            '        call total(w, t)'//nl// &
            '        print *, x, g, t, info'//nl// &
            '    end subroutine user'//nl// &
            'end module prec'//nl
        call safety_check_source(source, 'prec.f90', '', r)
        call expect(r, SAFETY_ALIAS_DEFINITE, 41, 'x is passed to both', 'plain actuals')
        call expect(r, SAFETY_UNDEF_MAYBE, 16, 'intent(out) f of sized is never', &
            'inquired output')
        call expect(r, SAFETY_UNDEF_DEFINITE, 42, 'w is used before', &
            'read of the unused workspace')
        call expect_count(r, 3, 'copies, workspace and shape inquiry are clean')
        source = &
            'module vectors'//nl// &
            '    implicit none'//nl// &
            'contains'//nl// &
            '    subroutine left_right(side, vl, vr)'//nl// &
            '        character, intent(in) :: side'//nl// &
            '        real, intent(inout) :: vl(2), vr(2)'//nl// &
            '        if (side /= "B") return'//nl// &
            '        vl = 1'//nl// &
            '        vr = vl'//nl// &
            '    end subroutine left_right'//nl// &
            '    subroutine both(vl, vr)'//nl// &
            '        real, intent(inout) :: vl(2), vr(2)'//nl// &
            '        vl = 1'//nl// &
            '        vr = 2'//nl// &
            '    end subroutine both'//nl// &
            '    subroutine user()'//nl// &
            '        real :: z(2)'//nl// &
            '        z = 0'//nl// &
            '        call left_right("X", z, z)'//nl// &
            '        call both(z, z)'//nl// &
            '    end subroutine user'//nl// &
            'end module vectors'//nl
        call safety_check_source(source, 'vectors.f90', '', r)
        call expect(r, SAFETY_ALIAS_MAYBE, 19, 'z is passed to both', &
            'writes after an early return')
        call expect(r, SAFETY_ALIAS_DEFINITE, 20, 'z is passed to both', &
            'writes on every execution')
        call expect_count(r, 2, 'one possible and one definite aliasing')
        source = &
            'module bits'//nl// &
            '    implicit none'//nl// &
            'contains'//nl// &
            '    real function from_bits(raw) result(x)'//nl// &
            '        integer, intent(in) :: raw'//nl// &
            '        character(len=4) :: d'//nl// &
            '        x = transfer(raw, x)'//nl// &
            '        d = transfer(raw, d(:3))'//nl// &
            '    end function from_bits'//nl// &
            '    real function bad_bits(raw) result(x)'//nl// &
            '        integer, intent(in) :: raw'//nl// &
            '        real :: y'//nl// &
            '        x = transfer(y, x)'//nl// &
            '    end function bad_bits'//nl// &
            '    subroutine none_used()'//nl// &
            '        integer :: empty(0), missing(2)'//nl// &
            '        print *, size(empty), sum(empty), sum(missing)'//nl// &
            '    end subroutine none_used'//nl// &
            'end module bits'//nl
        call safety_check_source(source, 'bits.f90', '', r)
        call expect(r, SAFETY_UNDEF_DEFINITE, 13, 'y is used', 'TRANSFER reads its source')
        call expect(r, SAFETY_UNDEF_DEFINITE, 17, 'missing is used', &
            'an array of two undefined elements')
        call expect_count(r, 2, 'MOLD and zero-size arrays are not read')
        source = &
            'module outs'//nl// &
            '    implicit none'//nl// &
            'contains'//nl// &
            '    subroutine pick(mode, sel, n)'//nl// &
            '        character, intent(in) :: mode'//nl// &
            '        logical, intent(in) :: sel(:)'//nl// &
            '        integer, intent(out) :: n'//nl// &
            '        n = 0'//nl// &
            '        if (mode == "S") n = count(sel)'//nl// &
            '    end subroutine pick'//nl// &
            '    subroutine solve(x, mu)'//nl// &
            '        real, intent(out) :: x, mu'//nl// &
            '        x = 1'//nl// &
            '        mu = 2'//nl// &
            '    end subroutine solve'//nl// &
            'end module outs'//nl// &
            'program main'//nl// &
            '    use outs, only: pick'//nl// &
            '    implicit none'//nl// &
            '    real :: re(4, 2), x, mu'//nl// &
            '    logical :: present_files(2), sel(1)'//nl// &
            '    character(len=8) :: path(2), on(2)'//nl// &
            '    integer :: k, n'//nl// &
            '    call random_number(re(1:4, 1:2))'//nl// &
            '    do k = 1, 2'//nl// &
            '        call get_command_argument(k, path(k))'//nl// &
            '        inquire (file=path(k), exist=present_files(k))'//nl// &
            '        write (on(k), "(i0)") k'//nl// &
            '    end do'//nl// &
            '    print *, sum(re), all(present_files), path, on'//nl// &
            '    call pick("B", sel, n)'//nl// &
            '    call run()'//nl// &
            'contains'//nl// &
            '    subroutine run()'//nl// &
            '        use outs, only: solve'//nl// &
            '        call solve(x, mu)'//nl// &
            '        print *, x, mu, n'//nl// &
            '    end subroutine run'//nl// &
            '    subroutine solve(a, b, c)'//nl// &
            '        real, intent(in) :: a, b, c'//nl// &
            '        print *, a, b, c'//nl// &
            '    end subroutine solve'//nl// &
            'end program main'//nl
        call safety_check_source(source, 'outs.f90', '', r)
        call expect(r, SAFETY_UNDEF_MAYBE, 31, 'sel may be used', &
            'pick reads sel for one mode only')
        call expect_count(r, 1, 'elements defined by intrinsics and I/O; USE hides host')
    end subroutine test_definite_precision

    subroutine expect(r, code, line, text, what)
        type(safety_result_t), intent(in) :: r
        integer, intent(in) :: code, line
        character(len=*), intent(in) :: text, what
        integer :: k

        if (.not. r%parsed) then
            call fail(what//': not parsed: '//r%error)
            return
        end if
        do k = 1, size(r%diagnostics)
            if (r%diagnostics(k)%code /= code) cycle
            if (r%diagnostics(k)%span%start%line /= line) cycle
            if (index(r%diagnostics(k)%message, text) == 0) cycle
            return
        end do
        call fail(what//': no diagnostic with the expected code, line and text')
        call show(r)
    end subroutine expect

    subroutine expect_none(r, code, what)
        type(safety_result_t), intent(in) :: r
        integer, intent(in) :: code
        character(len=*), intent(in) :: what

        if (any(r%diagnostics%code == code)) then
            call fail(what)
            call show(r)
        end if
    end subroutine expect_none

    subroutine expect_count(r, n, what)
        type(safety_result_t), intent(in) :: r
        integer, intent(in) :: n
        character(len=*), intent(in) :: what

        if (.not. r%parsed) then
            call fail(what//': not parsed: '//r%error)
        else if (size(r%diagnostics) /= n) then
            call fail(what//': unexpected number of diagnostics')
            call show(r)
        end if
    end subroutine expect_count

    subroutine show(r)
        type(safety_result_t), intent(in) :: r
        integer :: k

        do k = 1, size(r%diagnostics)
            print '(a,i0,a,i0,a,a)', '    ', r%diagnostics(k)%span%start%line, &
                ' [', r%diagnostics(k)%code, '] ', r%diagnostics(k)%message
        end do
    end subroutine show

    subroutine fail(message)
        character(len=*), intent(in) :: message

        print '(a)', 'FAIL: '//message
        all_passed = .false.
    end subroutine fail

end program test_safety_analysis
