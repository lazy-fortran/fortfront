module safety_state
    !! Variables, flow states and diagnostics of the safety analysis.
    !! A flow state holds, per variable, the allocation bits (safety_summary
    !! AL_*), the definiteness bits (DF_*), an integer interval, a symbolic
    !! upper bound and the array extents per dimension as affine forms
    !! `sym + off` with sym = 0 for a constant and NOSYM for unknown.
    use, intrinsic :: iso_fortran_env, only: int64
    use safety_summary, only: AL_T
    implicit none
    private

    integer, parameter, public :: NEG = -huge(0), POS = huge(0)
    integer, parameter, public :: NOSYM = -1, MAXDIM = 7
    integer, parameter, public :: DF_U = 1, DF_D = 2, DF_E = 4
    ! Pending error status per variable: 0 none, a source line while unread
    ! on all paths, minus the line while unread on some, PEND_CHECKED once read.
    integer, parameter, public :: PEND_CHECKED = POS

    integer, parameter, public :: VK_LOCAL = 1, VK_DUMMY = 2, VK_GLOBAL = 3
    integer, parameter, public :: VK_RESULT = 4, VK_HOST = 5, VK_ASSOC = 6

    ! Diagnostic codes: odd = definite (error), even = possible (warning).
    integer, parameter, public :: SAFETY_ALLOC_DEFINITE = 801
    integer, parameter, public :: SAFETY_ALLOC_MAYBE = 802
    integer, parameter, public :: SAFETY_UNDEF_DEFINITE = 803
    integer, parameter, public :: SAFETY_UNDEF_MAYBE = 804
    integer, parameter, public :: SAFETY_BOUNDS_DEFINITE = 805
    integer, parameter, public :: SAFETY_BOUNDS_MAYBE = 806
    integer, parameter, public :: SAFETY_STATUS_DEFINITE = 807
    integer, parameter, public :: SAFETY_STATUS_MAYBE = 808
    integer, parameter, public :: SAFETY_ALIAS_DEFINITE = 809
    integer, parameter, public :: SAFETY_ALIAS_MAYBE = 810
    integer, parameter, public :: SAFETY_RACE_DEFINITE = 811
    integer, parameter, public :: SAFETY_RACE_MAYBE = 812
    integer, parameter, public :: SAFETY_OVERFLOW_DEFINITE = 813
    integer, parameter, public :: SAFETY_OVERFLOW_MAYBE = 814
    integer, parameter, public :: SAFETY_LIFETIME_DEFINITE = 815
    integer, parameter, public :: SAFETY_LIFETIME_MAYBE = 816
    integer, parameter, public :: SAFETY_CONTRACT_DEFINITE = 817
    integer, parameter, public :: SAFETY_CONTRACT_MAYBE = 818
    integer, parameter, public :: SAFETY_UNSAFE_DIRECTIVE = 821
    ! Pointer validity bits: the target may have been freed, or is alive.
    integer, parameter, public :: PT_DANGLING = 1, PT_VALID = 2

    type, public :: var_t
        character(len=:), allocatable :: name, key, type_name, intent
        integer :: kind = VK_LOCAL, rank = 0, arg_pos = 0
        logical :: is_alloc = .false., is_ptr = .false., is_target = .false.
        logical :: is_param = .false., is_save = .false., is_optional = .false.
        logical :: is_value = .false., is_int = .false., is_default_int = .false.
        ! Scalar logical: tracked as an interval over 0 (false) and 1 (true).
        logical :: is_bool = .false.
        ! Source line of the declaration of a BLOCK-local variable, else 0.
        integer :: block_line = 0
        logical :: track_def = .false., ambiguous = .false.
        logical :: is_threadprivate = .false., is_derived = .false.
        logical :: has_value = .false.
        integer :: value = 0
        integer :: init_al = AL_T, init_df = DF_D
        integer :: dlb(MAXDIM) = NOSYM, dlo(MAXDIM) = 0
        integer :: dub(MAXDIM) = NOSYM, duo(MAXDIM) = 0
        ! Declared upper-bound expression per dimension of an explicit-shape
        ! array with lower bound 1 (0 for none), and assumed-shape dimensions.
        integer :: dubx(MAXDIM) = 0
        logical :: colon(MAXDIM) = .false.
        integer :: reads = 0, access = 0
        ! Accesses made on every execution of the procedure.
        integer :: must = 0
        logical :: reads_entry = .false., reported_alloc = .false.
        logical :: reported_def = .false.
    end type var_t

    type, public :: fstate_t
        logical :: live = .false.
        ! A call that may change any module variable happened on some path;
        ! module variables added to the table later start unknown.
        logical :: havoc = .false.
        integer :: n = 0
        integer, allocatable :: al(:), df(:), lo(:), hi(:), pend(:)
        integer, allocatable :: sub(:), suo(:)
        integer, allocatable :: elb(:, :), elo(:, :), eub(:, :), euo(:, :)
        ! Correlation with a status variable: when variable cw(v) equals
        ! cval(v), v has allocation bits cain(v) and definiteness cdin(v),
        ! otherwise caout(v) and cdout(v). cw(v) = 0 for none.
        integer, allocatable :: cw(:), cval(:), cain(:), caout(:), cdin(:), cdout(:)
        ! Pointers: the variable they point to (0 unknown) and PT_* bits.
        integer, allocatable :: pt(:), pdg(:)
        ! Trip guard: the variable is defined whenever a counted loop from
        ! tg(1:2) to tg(3:4) (affine forms sym + off) runs, as after a loop
        ! that defines it but may run zero times. tg(1) = NOSYM for none.
        integer, allocatable :: tg(:, :)
    end type fstate_t

    type, public :: safety_diag_t
        integer :: code = 0
        integer :: line = 0, column = 0
        logical :: definite = .false.
        character(len=:), allocatable :: message
    end type safety_diag_t

    public :: state_init, state_ensure, state_join, state_equal, state_dead
    public :: var_init_into, diag_add, sat_add, sat_mul, stateful

contains

    pure logical function stateful(v)
        !! Variables with an allocation or association state: allocatables
        !! and data pointers.
        type(var_t), intent(in) :: v

        stateful = v%is_alloc .or. (v%is_ptr .and. index(v%type_name, 'procedure') /= 1)
    end function stateful

    subroutine var_init_into(v, s, i)
        type(var_t), intent(in) :: v
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: i

        s%al(i) = v%init_al
        s%df(i) = v%init_df
        s%lo(i) = NEG
        s%hi(i) = POS
        if (v%has_value) then
            s%lo(i) = v%value
            s%hi(i) = v%value
        end if
        s%pend(i) = 0
        s%sub(i) = NOSYM
        s%suo(i) = 0
        s%elb(:, i) = v%dlb
        s%elo(:, i) = v%dlo
        s%eub(:, i) = v%dub
        s%euo(:, i) = v%duo
        s%cw(i) = 0
        s%cval(i) = 0
        s%cain(i) = 0
        s%caout(i) = 0
        s%cdin(i) = 0
        s%cdout(i) = 0
        s%pt(i) = 0
        s%pdg(i) = 0
        s%tg(:, i) = [NOSYM, 0, NOSYM, 0]
    end subroutine var_init_into

    subroutine state_init(s, vars, n, capacity)
        type(fstate_t), intent(out) :: s
        type(var_t), intent(in) :: vars(:)
        integer, intent(in) :: n
        integer, intent(in), optional :: capacity
        integer :: i, cap

        cap = max(n, 8)
        if (present(capacity)) cap = max(cap, capacity)
        allocate (s%al(cap), s%df(cap), s%lo(cap), s%hi(cap), s%pend(cap))
        allocate (s%sub(cap), s%suo(cap))
        allocate (s%cw(cap), s%cval(cap), s%cain(cap), s%caout(cap), s%cdin(cap), &
            s%cdout(cap), s%pt(cap), s%pdg(cap))
        allocate (s%elb(MAXDIM, cap), s%elo(MAXDIM, cap), s%eub(MAXDIM, cap), &
            s%euo(MAXDIM, cap), s%tg(4, cap))
        s%n = n
        s%live = .true.
        do i = 1, n
            call var_init_into(vars(i), s, i)
        end do
    end subroutine state_init

    subroutine state_ensure(s, vars, n)
        !! Extend s with the entry values of variables added after it was made.
        type(fstate_t), intent(inout) :: s
        type(var_t), intent(in) :: vars(:)
        integer, intent(in) :: n
        type(fstate_t) :: grown
        integer :: i, old

        if (.not. allocated(s%al)) then
            call state_init(s, vars, n)
            s%live = .false.
            return
        end if
        if (s%n >= n) return
        old = s%n
        if (n > size(s%al)) then
            call state_init(grown, vars, old, max(n, 2*size(s%al)))
            grown%live = s%live
            grown%al(1:old) = s%al(1:old)
            grown%df(1:old) = s%df(1:old)
            grown%lo(1:old) = s%lo(1:old)
            grown%hi(1:old) = s%hi(1:old)
            grown%pend(1:old) = s%pend(1:old)
            grown%sub(1:old) = s%sub(1:old)
            grown%suo(1:old) = s%suo(1:old)
            grown%elb(:, 1:old) = s%elb(:, 1:old)
            grown%elo(:, 1:old) = s%elo(:, 1:old)
            grown%eub(:, 1:old) = s%eub(:, 1:old)
            grown%euo(:, 1:old) = s%euo(:, 1:old)
            grown%cw(1:old) = s%cw(1:old)
            grown%cval(1:old) = s%cval(1:old)
            grown%cain(1:old) = s%cain(1:old)
            grown%caout(1:old) = s%caout(1:old)
            grown%cdin(1:old) = s%cdin(1:old)
            grown%cdout(1:old) = s%cdout(1:old)
            grown%pt(1:old) = s%pt(1:old)
            grown%pdg(1:old) = s%pdg(1:old)
            grown%tg(:, 1:old) = s%tg(:, 1:old)
            call move_alloc(grown%al, s%al)
            call move_alloc(grown%df, s%df)
            call move_alloc(grown%lo, s%lo)
            call move_alloc(grown%hi, s%hi)
            call move_alloc(grown%pend, s%pend)
            call move_alloc(grown%sub, s%sub)
            call move_alloc(grown%suo, s%suo)
            call move_alloc(grown%elb, s%elb)
            call move_alloc(grown%elo, s%elo)
            call move_alloc(grown%eub, s%eub)
            call move_alloc(grown%euo, s%euo)
            call move_alloc(grown%cw, s%cw)
            call move_alloc(grown%cval, s%cval)
            call move_alloc(grown%cain, s%cain)
            call move_alloc(grown%caout, s%caout)
            call move_alloc(grown%cdin, s%cdin)
            call move_alloc(grown%cdout, s%cdout)
            call move_alloc(grown%pt, s%pt)
            call move_alloc(grown%pdg, s%pdg)
            call move_alloc(grown%tg, s%tg)
        end if
        do i = old + 1, n
            call var_init_into(vars(i), s, i)
            if (s%havoc .and. vars(i)%kind == VK_GLOBAL .and. vars(i)%is_alloc) &
                s%al(i) = AL_T
        end do
        s%n = n
    end subroutine state_ensure

    subroutine state_dead(s)
        type(fstate_t), intent(inout) :: s

        s%live = .false.
    end subroutine state_dead

    subroutine state_join(a, b, vars, n)
        !! a := a joined with b (least upper bound).
        type(fstate_t), intent(inout) :: a
        type(fstate_t), intent(in) :: b
        type(var_t), intent(in) :: vars(:)
        integer, intent(in) :: n
        type(fstate_t) :: bb
        integer :: i, d

        if (.not. allocated(b%al)) return
        if (.not. b%live) return
        bb = b
        call state_ensure(bb, vars, n)
        call state_ensure(a, vars, n)
        if (.not. a%live) then
            a = bb
            return
        end if
        a%havoc = a%havoc .or. bb%havoc
        do i = 1, n
            a%al(i) = ior(a%al(i), bb%al(i))
            ! Defined on one side, defined under a trip guard on the other:
            ! defined under that guard.
            if (iand(a%df(i), DF_U) == 0) then
                a%tg(:, i) = bb%tg(:, i)
            else if (iand(bb%df(i), DF_U) /= 0) then
                if (any(a%tg(:, i) /= bb%tg(:, i))) a%tg(1, i) = NOSYM
            end if
            a%df(i) = ior(a%df(i), bb%df(i))
            if (iand(a%df(i), DF_U) == 0) a%tg(1, i) = NOSYM
            a%lo(i) = min(a%lo(i), bb%lo(i))
            a%hi(i) = max(a%hi(i), bb%hi(i))
            a%pend(i) = join_pending(a%pend(i), bb%pend(i))
            if (a%sub(i) /= bb%sub(i) .or. a%suo(i) /= bb%suo(i)) a%sub(i) = NOSYM
            if (a%cw(i) /= bb%cw(i) .or. a%cval(i) /= bb%cval(i) .or. &
                a%cain(i) /= bb%cain(i) .or. a%caout(i) /= bb%caout(i) .or. &
                a%cdin(i) /= bb%cdin(i) .or. a%cdout(i) /= bb%cdout(i)) a%cw(i) = 0
            if (a%pt(i) /= bb%pt(i)) a%pt(i) = 0
            a%pdg(i) = ior(a%pdg(i), bb%pdg(i))
            do d = 1, MAXDIM
                if (a%elb(d, i) /= bb%elb(d, i) .or. a%elo(d, i) /= bb%elo(d, i)) &
                    a%elb(d, i) = NOSYM
                if (a%eub(d, i) /= bb%eub(d, i) .or. a%euo(d, i) /= bb%euo(d, i)) &
                    a%eub(d, i) = NOSYM
            end do
        end do
    end subroutine state_join

    pure integer function join_pending(x, y) result(z)
        !! Pending status lines: positive on all paths, negative on some.
        integer, intent(in) :: x, y

        if (x == 0) then
            z = y
        else if (y == 0) then
            z = x
        else if (x == PEND_CHECKED .and. y == PEND_CHECKED) then
            z = PEND_CHECKED
        else if (x == PEND_CHECKED) then
            z = -abs(y)
        else if (y == PEND_CHECKED) then
            z = -abs(x)
        else if (x > 0 .and. y > 0) then
            z = max(x, y)
        else
            z = -max(abs(x), abs(y))
        end if
    end function join_pending

    logical function state_equal(a, b)
        type(fstate_t), intent(in) :: a, b
        integer :: n

        state_equal = (a%live .eqv. b%live) .and. (a%havoc .eqv. b%havoc)
        if (.not. state_equal) return
        if (.not. a%live) return
        n = min(a%n, b%n)
        state_equal = a%n == b%n
        if (.not. state_equal) return
        state_equal = all(a%al(1:n) == b%al(1:n)) .and. &
            all(a%df(1:n) == b%df(1:n)) .and. all(a%lo(1:n) == b%lo(1:n)) .and. &
            all(a%hi(1:n) == b%hi(1:n)) .and. all(a%pend(1:n) == b%pend(1:n)) .and. &
            all(a%sub(1:n) == b%sub(1:n)) .and. all(a%suo(1:n) == b%suo(1:n)) .and. &
            all(a%cw(1:n) == b%cw(1:n)) .and. all(a%cval(1:n) == b%cval(1:n)) .and. &
            all(a%pt(1:n) == b%pt(1:n)) .and. all(a%pdg(1:n) == b%pdg(1:n)) .and. &
            all(a%elb(:, 1:n) == b%elb(:, 1:n)) .and. &
            all(a%eub(:, 1:n) == b%eub(:, 1:n)) .and. &
            all(a%elo(:, 1:n) == b%elo(:, 1:n)) .and. &
            all(a%euo(:, 1:n) == b%euo(:, 1:n)) .and. all(a%tg(:, 1:n) == b%tg(:, 1:n))
    end function state_equal

    subroutine diag_add(list, n, code, line, column, message)
        type(safety_diag_t), allocatable, intent(inout) :: list(:)
        integer, intent(inout) :: n
        integer, intent(in) :: code, line, column
        character(len=*), intent(in) :: message
        type(safety_diag_t), allocatable :: grown(:)
        integer :: i

        if (.not. allocated(list)) allocate (list(16))
        do i = 1, n
            if (list(i)%code == code .and. list(i)%line == line .and. &
                list(i)%message == message) return
        end do
        if (n == size(list)) then
            allocate (grown(2*size(list)))
            grown(1:n) = list(1:n)
            call move_alloc(grown, list)
        end if
        n = n + 1
        list(n)%code = code
        list(n)%line = line
        list(n)%column = column
        list(n)%definite = mod(code, 2) == 1
        list(n)%message = message
    end subroutine diag_add

    pure integer function sat_add(a, b) result(c)
        integer, intent(in) :: a, b

        if (a == NEG .or. b == NEG) then
            c = NEG
            if (a == POS .or. b == POS) c = NEG
        else if (a == POS .or. b == POS) then
            c = POS
        else if (b > 0 .and. a > POS - b) then
            c = POS
        else if (b < 0 .and. a < NEG - b) then
            c = NEG
        else
            c = a + b
        end if
    end function sat_add

    pure integer function sat_mul(a, b) result(c)
        integer, intent(in) :: a, b
        integer(int64) :: r

        if (a == NEG .or. a == POS .or. b == NEG .or. b == POS) then
            c = POS
            if (a == 0 .or. b == 0) c = 0
            return
        end if
        r = int(a, int64)*int(b, int64)
        if (r >= int(POS, int64)) then
            c = POS
        else if (r <= int(NEG, int64)) then
            c = NEG
        else
            c = int(r)
        end if
    end function sat_mul

end module safety_state
