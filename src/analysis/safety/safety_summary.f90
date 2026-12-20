module safety_summary
    !! Per-module interface and effect summaries shared by the safety
    !! analysis, fo's whole-program check and ffc's separate compilation.
    !! The text form is line oriented and versioned; see
    !! docs/architecture/SAFETY_ANALYSIS.md for the grammar.
    implicit none
    private

    character(len=*), parameter, public :: SUMMARY_MAGIC = 'fortfront-summary'
    integer, parameter, public :: SUMMARY_VERSION = 1

    ! Allocation-state bits: unallocated, allocated, as on entry, unknown.
    integer, parameter, public :: AL_U = 1, AL_A = 2, AL_E = 4, AL_T = 8
    ! Access bits for dummies and module variables.
    integer, parameter, public :: ACC_R = 1, ACC_W = 2

    character(len=*), parameter, public :: EXTERNAL_UNIT = '*external*'

    type, public :: sum_var_t
        character(len=:), allocatable :: name, type_name
        integer :: rank = 0
        logical :: is_alloc = .false., is_ptr = .false., is_param = .false.
        logical :: is_public = .true., is_threadprivate = .false.
        logical :: has_value = .false.
        integer :: value = 0
    end type sum_var_t

    type, public :: sum_arg_t
        character(len=:), allocatable :: name, type_name, intent
        integer :: rank = 0
        logical :: is_alloc = .false., is_optional = .false., is_value = .false.
        logical :: is_ptr = .false., is_target = .false.
        integer :: access = 0
        !! The accesses of access made on every execution.
        integer :: must = 0
        logical :: reads_entry = .false.
        !! An intent(out) dummy the procedure never defines.
        logical :: undefined = .false.
        !! A logical dummy that is true whenever the procedure returns, as
        !! for a helper that stops when its condition is false.
        logical :: asserts = .false.
    end type sum_arg_t

    type, public :: sum_fact_t
        !! key is a qualified variable `module::name` or a dummy `arg:i`.
        character(len=:), allocatable :: key
        integer :: bits = 0
        character(len=:), allocatable :: via, loc
        !! For requirements: the use happens on every execution.
        logical :: every_path = .false.
        !! For effects conditional on the status dummy: allocation bits and
        !! definiteness bits when the status has its success value (in) and
        !! otherwise (out).
        integer :: out_bits = 0, in_df = 0, out_df = 0
    end type sum_fact_t

    type, public :: sum_proc_t
        character(len=:), allocatable :: name, kind
        character(len=:), allocatable :: result_name, result_type
        integer :: result_rank = 0
        logical :: is_public = .true., sound = .true.
        type(sum_arg_t), allocatable :: args(:)
        integer :: nargs = 0
        type(sum_fact_t), allocatable :: effects(:), requires(:), access(:)
        integer :: neff = 0, nreq = 0, nacc = 0
        type(sum_fact_t), allocatable :: calls(:)
        integer :: ncall = 0
        character(len=64), allocatable :: must_use(:)
        integer :: nmust = 0
        character(len=:), allocatable :: unsafe_kinds
        !! returns is false when no path leaves the procedure normally.
        logical :: returns = .true.
        !! Dummy status_arg reports success with status_value; cond holds the
        !! effects that depend on it.
        integer :: status_arg = 0, status_value = 0
        type(sum_fact_t), allocatable :: cond(:)
        integer :: ncond = 0
        !! Pointer dummies (key arg:i) whose target the procedure leaves
        !! associated with a module pointer (via).
        type(sum_fact_t), allocatable :: stores(:)
        integer :: nstores = 0
        !! Contracts: key require or ensure, via the expression over the
        !! dummy names.
        type(sum_fact_t), allocatable :: contracts(:)
        integer :: ncontract = 0
    end type sum_proc_t

    type, public :: sum_generic_t
        character(len=:), allocatable :: name
        character(len=64), allocatable :: specifics(:)
        integer :: nspec = 0
    end type sum_generic_t

    type, public :: sum_module_t
        character(len=:), allocatable :: name
        character(len=64), allocatable :: uses(:)
        integer :: nuse = 0
        type(sum_var_t), allocatable :: vars(:)
        integer :: nvar = 0
        type(sum_proc_t), allocatable :: procs(:)
        integer :: nproc = 0
        type(sum_generic_t), allocatable :: generics(:)
        integer :: ngen = 0
        character(len=:), allocatable :: unsafe_kinds
        !! Allocatable components of derived types: ' type%comp:rank ...'.
        character(len=:), allocatable :: dtypes
    end type sum_module_t

    type, public :: summary_set_t
        type(sum_module_t), allocatable :: mods(:)
        integer :: nmod = 0
    end type summary_set_t

    public :: summary_add_module, summary_find_module, summary_find_proc
    public :: module_add_var, module_add_proc, module_add_generic, module_add_use
    public :: proc_add_arg, proc_add_fact, proc_add_must_use
    public :: summary_write, summary_read, summary_merge
    public :: bits_to_text, text_to_bits, lower

contains

    pure function lower(text) result(out)
        character(len=*), intent(in) :: text
        character(len=len(text)) :: out
        integer :: i, c

        out = text
        do i = 1, len(text)
            c = iachar(text(i:i))
            if (c >= iachar('A') .and. c <= iachar('Z')) out(i:i) = achar(c + 32)
        end do
    end function lower

    subroutine summary_add_module(set, name, index)
        type(summary_set_t), intent(inout) :: set
        character(len=*), intent(in) :: name
        integer, intent(out) :: index
        type(sum_module_t), allocatable :: grown(:)

        index = summary_find_module(set, name)
        if (index > 0) return
        if (.not. allocated(set%mods)) allocate (set%mods(8))
        if (set%nmod == size(set%mods)) then
            allocate (grown(2*size(set%mods)))
            grown(1:set%nmod) = set%mods(1:set%nmod)
            call move_alloc(grown, set%mods)
        end if
        set%nmod = set%nmod + 1
        index = set%nmod
        set%mods(index)%name = lower(trim(name))
        set%mods(index)%unsafe_kinds = ''
        set%mods(index)%dtypes = ' '
        allocate (set%mods(index)%vars(4), set%mods(index)%procs(4))
        allocate (set%mods(index)%generics(2), set%mods(index)%uses(4))
    end subroutine summary_add_module

    integer function summary_find_module(set, name) result(index)
        type(summary_set_t), intent(in) :: set
        character(len=*), intent(in) :: name
        integer :: i
        character(len=:), allocatable :: key

        index = 0
        key = lower(trim(name))
        do i = 1, set%nmod
            if (set%mods(i)%name == key) then
                index = i
                return
            end if
        end do
    end function summary_find_module

    integer function summary_find_proc(set, imod, name) result(index)
        type(summary_set_t), intent(in) :: set
        integer, intent(in) :: imod
        character(len=*), intent(in) :: name
        integer :: i

        index = 0
        if (imod < 1 .or. imod > set%nmod) return
        do i = 1, set%mods(imod)%nproc
            if (set%mods(imod)%procs(i)%name == lower(trim(name))) then
                index = i
                return
            end if
        end do
    end function summary_find_proc

    subroutine module_add_use(m, name)
        type(sum_module_t), intent(inout) :: m
        character(len=*), intent(in) :: name
        character(len=64), allocatable :: grown(:)
        integer :: i

        do i = 1, m%nuse
            if (m%uses(i) == lower(trim(name))) return
        end do
        if (m%nuse == size(m%uses)) then
            allocate (grown(2*size(m%uses)))
            grown(1:m%nuse) = m%uses(1:m%nuse)
            call move_alloc(grown, m%uses)
        end if
        m%nuse = m%nuse + 1
        m%uses(m%nuse) = lower(trim(name))
    end subroutine module_add_use

    subroutine module_add_var(m, v)
        type(sum_module_t), intent(inout) :: m
        type(sum_var_t), intent(in) :: v
        type(sum_var_t), allocatable :: grown(:)

        if (m%nvar == size(m%vars)) then
            allocate (grown(2*size(m%vars)))
            grown(1:m%nvar) = m%vars(1:m%nvar)
            call move_alloc(grown, m%vars)
        end if
        m%nvar = m%nvar + 1
        m%vars(m%nvar) = v
    end subroutine module_add_var

    subroutine module_add_proc(m, p, index)
        type(sum_module_t), intent(inout) :: m
        type(sum_proc_t), intent(in) :: p
        integer, intent(out) :: index
        type(sum_proc_t), allocatable :: grown(:)
        integer :: i

        do i = 1, m%nproc
            if (m%procs(i)%name == p%name) then
                m%procs(i) = p
                index = i
                return
            end if
        end do
        if (m%nproc == size(m%procs)) then
            allocate (grown(2*size(m%procs)))
            grown(1:m%nproc) = m%procs(1:m%nproc)
            call move_alloc(grown, m%procs)
        end if
        m%nproc = m%nproc + 1
        m%procs(m%nproc) = p
        index = m%nproc
    end subroutine module_add_proc

    subroutine module_add_generic(m, name, specific)
        type(sum_module_t), intent(inout) :: m
        character(len=*), intent(in) :: name, specific
        type(sum_generic_t), allocatable :: grown(:)
        character(len=64), allocatable :: more(:)
        integer :: i, g

        g = 0
        do i = 1, m%ngen
            if (m%generics(i)%name == lower(trim(name))) g = i
        end do
        if (g == 0) then
            if (m%ngen == size(m%generics)) then
                allocate (grown(2*size(m%generics)))
                grown(1:m%ngen) = m%generics(1:m%ngen)
                call move_alloc(grown, m%generics)
            end if
            m%ngen = m%ngen + 1
            g = m%ngen
            m%generics(g)%name = lower(trim(name))
            allocate (m%generics(g)%specifics(4))
            m%generics(g)%nspec = 0
        end if
        associate (gen => m%generics(g))
            do i = 1, gen%nspec
                if (gen%specifics(i) == lower(trim(specific))) return
            end do
            if (gen%nspec == size(gen%specifics)) then
                allocate (more(2*size(gen%specifics)))
                more(1:gen%nspec) = gen%specifics(1:gen%nspec)
                call move_alloc(more, gen%specifics)
            end if
            gen%nspec = gen%nspec + 1
            gen%specifics(gen%nspec) = lower(trim(specific))
        end associate
    end subroutine module_add_generic

    subroutine proc_add_arg(p, a)
        type(sum_proc_t), intent(inout) :: p
        type(sum_arg_t), intent(in) :: a
        type(sum_arg_t), allocatable :: grown(:)

        if (.not. allocated(p%args)) allocate (p%args(4))
        if (p%nargs == size(p%args)) then
            allocate (grown(2*size(p%args)))
            grown(1:p%nargs) = p%args(1:p%nargs)
            call move_alloc(grown, p%args)
        end if
        p%nargs = p%nargs + 1
        p%args(p%nargs) = a
    end subroutine proc_add_arg

    subroutine proc_add_fact(list, n, key, bits, via, loc, merge)
        !! Append a fact; with merge, OR the bits into an existing key.
        type(sum_fact_t), allocatable, intent(inout) :: list(:)
        integer, intent(inout) :: n
        character(len=*), intent(in) :: key
        integer, intent(in) :: bits
        character(len=*), intent(in), optional :: via, loc
        logical, intent(in), optional :: merge
        type(sum_fact_t), allocatable :: grown(:)
        integer :: i

        if (.not. allocated(list)) allocate (list(4))
        if (present(merge)) then
            if (merge) then
                do i = 1, n
                    if (list(i)%key == key) then
                        list(i)%bits = ior(list(i)%bits, bits)
                        return
                    end if
                end do
            end if
        end if
        if (n == size(list)) then
            allocate (grown(2*size(list)))
            grown(1:n) = list(1:n)
            call move_alloc(grown, list)
        end if
        n = n + 1
        list(n)%key = key
        list(n)%bits = bits
        list(n)%via = ''
        list(n)%loc = ''
        if (present(via)) list(n)%via = via
        if (present(loc)) list(n)%loc = loc
    end subroutine proc_add_fact

    subroutine proc_add_must_use(p, name)
        type(sum_proc_t), intent(inout) :: p
        character(len=*), intent(in) :: name
        character(len=64), allocatable :: grown(:)

        if (.not. allocated(p%must_use)) allocate (p%must_use(2))
        if (p%nmust == size(p%must_use)) then
            allocate (grown(2*size(p%must_use)))
            grown(1:p%nmust) = p%must_use(1:p%nmust)
            call move_alloc(grown, p%must_use)
        end if
        p%nmust = p%nmust + 1
        p%must_use(p%nmust) = lower(trim(name))
    end subroutine proc_add_must_use

    pure function bits_to_text(bits) result(text)
        integer, intent(in) :: bits
        character(len=:), allocatable :: text

        text = ''
        if (iand(bits, AL_U) /= 0) text = text//'U'
        if (iand(bits, AL_A) /= 0) text = text//'A'
        if (iand(bits, AL_E) /= 0) text = text//'E'
        if (iand(bits, AL_T) /= 0) text = text//'T'
        if (len(text) == 0) text = '-'
    end function bits_to_text

    pure integer function text_to_bits(text) result(bits)
        character(len=*), intent(in) :: text

        bits = 0
        if (index(text, 'U') > 0) bits = ior(bits, AL_U)
        if (index(text, 'A') > 0) bits = ior(bits, AL_A)
        if (index(text, 'E') > 0) bits = ior(bits, AL_E)
        if (index(text, 'T') > 0) bits = ior(bits, AL_T)
    end function text_to_bits

    pure function df_text(bits) result(text)
        !! Definiteness bits: u undefined, d defined, e entry value.
        integer, intent(in) :: bits
        character(len=:), allocatable :: text

        text = ''
        if (iand(bits, 1) /= 0) text = text//'u'
        if (iand(bits, 2) /= 0) text = text//'d'
        if (iand(bits, 4) /= 0) text = text//'e'
        if (len(text) == 0) text = '-'
    end function df_text

    pure integer function text_df(text) result(bits)
        character(len=*), intent(in) :: text

        bits = 0
        if (index(text, 'u') > 0) bits = ior(bits, 1)
        if (index(text, 'd') > 0) bits = ior(bits, 2)
        if (index(text, 'e') > 0) bits = ior(bits, 4)
    end function text_df

    pure function acc_text(bits) result(text)
        integer, intent(in) :: bits
        character(len=:), allocatable :: text

        text = ''
        if (iand(bits, ACC_R) /= 0) text = text//'R'
        if (iand(bits, ACC_W) /= 0) text = text//'W'
        if (len(text) == 0) text = '-'
    end function acc_text

    pure integer function text_acc(text) result(bits)
        character(len=*), intent(in) :: text

        bits = 0
        if (index(text, 'R') > 0) bits = ior(bits, ACC_R)
        if (index(text, 'W') > 0) bits = ior(bits, ACC_W)
    end function text_acc

    pure function flag(value) result(text)
        logical, intent(in) :: value
        character(len=1) :: text

        text = '0'
        if (value) text = '1'
    end function flag

    pure function itoa(value) result(text)
        integer, intent(in) :: value
        character(len=:), allocatable :: text
        character(len=24) :: buffer

        write (buffer, '(i0)') value
        text = trim(buffer)
    end function itoa

    pure function token(text) result(out)
        !! Summary tokens are space separated; spaces inside become %20.
        character(len=*), intent(in) :: text
        character(len=:), allocatable :: out
        integer :: i

        out = ''
        do i = 1, len_trim(text)
            if (text(i:i) == ' ') then
                out = out//'%20'
            else
                out = out//text(i:i)
            end if
        end do
        if (len(out) == 0) out = '-'
    end function token

    pure function untoken(text) result(out)
        character(len=*), intent(in) :: text
        character(len=:), allocatable :: out
        integer :: i

        out = ''
        if (text == '-') return
        i = 1
        do while (i <= len(text))
            if (i + 2 <= len(text)) then
                if (text(i:i + 2) == '%20') then
                    out = out//' '
                    i = i + 3
                    cycle
                end if
            end if
            out = out//text(i:i)
            i = i + 1
        end do
    end function untoken

    subroutine summary_write(set, text)
        type(summary_set_t), intent(in) :: set
        character(len=:), allocatable, intent(out) :: text
        character(len=1), parameter :: nl = new_line('a')
        integer :: i, j, k

        text = SUMMARY_MAGIC//' '//itoa(SUMMARY_VERSION)//nl
        do i = 1, set%nmod
            associate (m => set%mods(i))
                text = text//'module '//m%name//nl
                if (len(m%unsafe_kinds) > 0) text = text//'unsafe '// &
                    token(m%unsafe_kinds)//nl
                do j = 1, m%nuse
                    text = text//'use '//trim(m%uses(j))//nl
                end do
                do j = 1, m%nvar
                    associate (v => m%vars(j))
                        text = text//'var '//v%name//' type='//token(v%type_name)// &
                            ' rank='//itoa(v%rank)//' alloc='//flag(v%is_alloc)// &
                            ' ptr='//flag(v%is_ptr)//' param='//flag(v%is_param)// &
                            ' public='//flag(v%is_public)//' threadprivate='// &
                            flag(v%is_threadprivate)
                        if (v%has_value) text = text//' value='//itoa(v%value)
                        text = text//nl
                    end associate
                end do
                if (allocated(m%dtypes)) call write_dtypes(m%dtypes, text)
                do j = 1, m%ngen
                    text = text//'generic '//m%generics(j)%name
                    do k = 1, m%generics(j)%nspec
                        text = text//' '//trim(m%generics(j)%specifics(k))
                    end do
                    text = text//nl
                end do
                do j = 1, m%nproc
                    call write_proc(m%procs(j), text)
                end do
                text = text//'endmodule'//nl
            end associate
        end do
    end subroutine summary_write

    subroutine write_dtypes(list, text)
        !! Twenty entries per line keep records within the reader's limits.
        character(len=*), intent(in) :: list
        character(len=:), allocatable, intent(inout) :: text
        character(len=:), allocatable :: rest, line
        integer :: k, count

        rest = adjustl(list)
        line = ''
        count = 0
        do while (len_trim(rest) > 0)
            k = index(rest, ' ')
            line = line//' '//rest(1:k - 1)
            rest = adjustl(rest(k:))
            count = count + 1
            if (count == 20) then
                text = text//'dtypes'//line//new_line('a')
                line = ''
                count = 0
            end if
        end do
        if (count > 0) text = text//'dtypes'//line//new_line('a')
    end subroutine write_dtypes

    subroutine write_proc(p, text)
        type(sum_proc_t), intent(in) :: p
        character(len=:), allocatable, intent(inout) :: text
        character(len=1), parameter :: nl = new_line('a')
        integer :: k

        text = text//'proc '//p%name//' kind='//p%kind//' public='// &
            flag(p%is_public)//' sound='//flag(p%sound)//' returns='// &
            flag(p%returns)//nl
        if (p%status_arg > 0) text = text//'status arg:'//itoa(p%status_arg)// &
            ' eq='//itoa(p%status_value)//nl
        do k = 1, p%ncond
            text = text//'cond '//p%cond(k)%key//' al_in='// &
                bits_to_text(p%cond(k)%bits)//' al_out='// &
                bits_to_text(p%cond(k)%out_bits)//' df_in='// &
                df_text(p%cond(k)%in_df)//' df_out='//df_text(p%cond(k)%out_df)//nl
        end do
        if (allocated(p%unsafe_kinds)) then
            if (len(p%unsafe_kinds) > 0) text = text//'unsafe '// &
                token(p%unsafe_kinds)//nl
        end if
        do k = 1, p%nargs
            associate (a => p%args(k))
                text = text//'arg '//itoa(k)//' '//a%name//' type='// &
                    token(a%type_name)//' rank='//itoa(a%rank)//' intent='// &
                    token(a%intent)//' alloc='//flag(a%is_alloc)//' optional='// &
                    flag(a%is_optional)//' value='//flag(a%is_value)//' ptr='// &
                    flag(a%is_ptr)//' target='//flag(a%is_target)//' access='// &
                    acc_text(a%access)//' must='//acc_text(a%must)//' reads_entry='// &
                    flag(a%reads_entry)// &
                    ' undefined='//flag(a%undefined)//' asserts='//flag(a%asserts)//nl
            end associate
        end do
        if (allocated(p%result_name)) then
            if (len(p%result_name) > 0) text = text//'result '//p%result_name// &
                ' type='//token(p%result_type)//' rank='//itoa(p%result_rank)//nl
        end if
        do k = 1, p%nmust
            text = text//'must_use '//trim(p%must_use(k))//nl
        end do
        do k = 1, p%neff
            text = text//'effect '//p%effects(k)%key//' exit='// &
                bits_to_text(p%effects(k)%bits)//nl
        end do
        do k = 1, p%nreq
            text = text//'requires '//p%requires(k)%key//' state='// &
                bits_to_text(p%requires(k)%bits)//' via='// &
                token(p%requires(k)%via)//' path='// &
                merge('all ', 'some', p%requires(k)%every_path)//' loc='// &
                token(p%requires(k)%loc)//nl
        end do
        do k = 1, p%nstores
            text = text//'stores '//p%stores(k)%key//' into='//p%stores(k)%via//nl
        end do
        do k = 1, p%ncontract
            text = text//'contract '//p%contracts(k)%key//' '// &
                token(p%contracts(k)%via)//nl
        end do
        do k = 1, p%nacc
            text = text//'access '//p%access(k)%key//' '// &
                acc_text(p%access(k)%bits)//' via='//token(p%access(k)%via)//nl
        end do
        do k = 1, p%ncall
            text = text//'call '//p%calls(k)%key//' loc='//token(p%calls(k)%loc)//nl
        end do
        text = text//'endproc'//nl
    end subroutine write_proc

    subroutine summary_read(text, set, error)
        !! Parse summary text and add its modules to set. Unknown record kinds
        !! are skipped so newer writers stay readable.
        character(len=*), intent(in) :: text
        type(summary_set_t), intent(inout) :: set
        character(len=:), allocatable, intent(out) :: error
        character(len=:), allocatable :: line
        character(len=256) :: words(32)
        integer :: start, finish, nw, imod, ip, version, ios
        type(sum_proc_t) :: proc
        type(sum_var_t) :: var
        type(sum_arg_t) :: arg
        logical :: in_proc, seen_magic

        error = ''
        imod = 0
        in_proc = .false.
        seen_magic = .false.
        start = 1
        do while (start <= len(text))
            finish = index(text(start:), new_line('a'))
            if (finish == 0) then
                finish = len(text) + 1
            else
                finish = start + finish - 1
            end if
            line = text(start:finish - 1)
            start = finish + 1
            call split_words(line, words, nw)
            if (nw == 0) cycle
            if (.not. seen_magic) then
                if (trim(words(1)) /= SUMMARY_MAGIC .or. nw < 2) then
                    error = 'not a fortfront summary'
                    return
                end if
                read (words(2), *, iostat=ios) version
                if (ios /= 0 .or. version /= SUMMARY_VERSION) then
                    error = 'unsupported fortfront summary version'
                    return
                end if
                seen_magic = .true.
                cycle
            end if
            select case (trim(words(1)))
            case (SUMMARY_MAGIC)
                ! Concatenated summaries repeat the header.
                read (words(2), *, iostat=ios) version
                if (ios /= 0 .or. version /= SUMMARY_VERSION) then
                    error = 'unsupported fortfront summary version'
                    return
                end if
            case ('module')
                call summary_add_module(set, trim(words(2)), imod)
            case ('endmodule')
                imod = 0
            case ('unsafe')
                if (imod == 0) cycle
                if (in_proc) then
                    proc%unsafe_kinds = untoken(trim(words(2)))
                else
                    set%mods(imod)%unsafe_kinds = untoken(trim(words(2)))
                end if
            case ('use')
                if (imod > 0) call module_add_use(set%mods(imod), trim(words(2)))
            case ('var')
                if (imod == 0) cycle
                var = sum_var_t()
                var%name = trim(words(2))
                var%type_name = untoken(field(words, nw, 'type'))
                var%rank = ifield(words, nw, 'rank')
                var%is_alloc = field(words, nw, 'alloc') == '1'
                var%is_ptr = field(words, nw, 'ptr') == '1'
                var%is_param = field(words, nw, 'param') == '1'
                var%is_public = field(words, nw, 'public') == '1'
                var%is_threadprivate = field(words, nw, 'threadprivate') == '1'
                if (len(field(words, nw, 'value')) > 0) then
                    var%has_value = .true.
                    var%value = ifield(words, nw, 'value')
                end if
                call module_add_var(set%mods(imod), var)
            case ('dtypes')
                if (imod == 0) cycle
                do ip = 2, nw
                    set%mods(imod)%dtypes = set%mods(imod)%dtypes//trim(words(ip))//' '
                end do
            case ('generic')
                if (imod == 0) cycle
                do ip = 3, nw
                    call module_add_generic(set%mods(imod), trim(words(2)), &
                        trim(words(ip)))
                end do
            case ('proc')
                proc = sum_proc_t()
                proc%name = trim(words(2))
                proc%kind = field(words, nw, 'kind')
                proc%is_public = field(words, nw, 'public') == '1'
                proc%sound = field(words, nw, 'sound') == '1'
                proc%returns = field(words, nw, 'returns') /= '0'
                proc%result_name = ''
                proc%result_type = ''
                proc%unsafe_kinds = ''
                in_proc = .true.
            case ('arg')
                arg = sum_arg_t()
                arg%name = trim(words(3))
                arg%type_name = untoken(field(words, nw, 'type'))
                arg%rank = ifield(words, nw, 'rank')
                arg%intent = untoken(field(words, nw, 'intent'))
                arg%is_alloc = field(words, nw, 'alloc') == '1'
                arg%is_optional = field(words, nw, 'optional') == '1'
                arg%is_value = field(words, nw, 'value') == '1'
                arg%is_ptr = field(words, nw, 'ptr') == '1'
                arg%is_target = field(words, nw, 'target') == '1'
                arg%access = text_acc(field(words, nw, 'access'))
                arg%must = text_acc(field(words, nw, 'must'))
                arg%reads_entry = field(words, nw, 'reads_entry') == '1'
                arg%undefined = field(words, nw, 'undefined') == '1'
                arg%asserts = field(words, nw, 'asserts') == '1'
                call proc_add_arg(proc, arg)
            case ('result')
                proc%result_name = trim(words(2))
                proc%result_type = untoken(field(words, nw, 'type'))
                proc%result_rank = ifield(words, nw, 'rank')
            case ('must_use')
                call proc_add_must_use(proc, trim(words(2)))
            case ('status')
                read (words(2)(5:), *, iostat=ios) proc%status_arg
                if (ios /= 0) proc%status_arg = 0
                proc%status_value = ifield(words, nw, 'eq')
            case ('cond')
                call proc_add_fact(proc%cond, proc%ncond, trim(words(2)), &
                    text_to_bits(field(words, nw, 'al_in')))
                proc%cond(proc%ncond)%out_bits = text_to_bits(field(words, nw, 'al_out'))
                proc%cond(proc%ncond)%in_df = text_df(field(words, nw, 'df_in'))
                proc%cond(proc%ncond)%out_df = text_df(field(words, nw, 'df_out'))
            case ('effect')
                call proc_add_fact(proc%effects, proc%neff, trim(words(2)), &
                    text_to_bits(field(words, nw, 'exit')))
            case ('requires')
                call proc_add_fact(proc%requires, proc%nreq, trim(words(2)), &
                    text_to_bits(field(words, nw, 'state')), &
                    untoken(field(words, nw, 'via')), untoken(field(words, nw, 'loc')))
                proc%requires(proc%nreq)%every_path = field(words, nw, 'path') == 'all'
            case ('access')
                call proc_add_fact(proc%access, proc%nacc, trim(words(2)), &
                    text_acc(trim(words(3))), untoken(field(words, nw, 'via')))
            case ('contract')
                if (nw >= 3) call proc_add_fact(proc%contracts, proc%ncontract, &
                    trim(words(2)), 0, untoken(trim(words(3))))
            case ('stores')
                call proc_add_fact(proc%stores, proc%nstores, trim(words(2)), 0, &
                    field(words, nw, 'into'))
            case ('call')
                call proc_add_fact(proc%calls, proc%ncall, trim(words(2)), 0, &
                    loc=untoken(field(words, nw, 'loc')))
            case ('endproc')
                if (imod > 0) call module_add_proc(set%mods(imod), proc, ip)
                in_proc = .false.
            case default
                continue
            end select
        end do
        if (.not. seen_magic) error = 'empty fortfront summary'
    end subroutine summary_read

    subroutine summary_merge(into, from)
        !! Add every module of from that into does not define yet.
        type(summary_set_t), intent(inout) :: into
        type(summary_set_t), intent(in) :: from
        integer :: i, index

        do i = 1, from%nmod
            if (summary_find_module(into, from%mods(i)%name) > 0) cycle
            call summary_add_module(into, from%mods(i)%name, index)
            into%mods(index) = from%mods(i)
        end do
    end subroutine summary_merge

    subroutine split_words(line, words, nw)
        character(len=*), intent(in) :: line
        character(len=*), intent(out) :: words(:)
        integer, intent(out) :: nw
        integer :: i, start

        nw = 0
        i = 1
        do while (i <= len(line))
            if (line(i:i) == ' ') then
                i = i + 1
                cycle
            end if
            start = i
            do while (i <= len(line))
                if (line(i:i) == ' ') exit
                i = i + 1
            end do
            if (nw == size(words)) return
            nw = nw + 1
            words(nw) = line(start:i - 1)
        end do
    end subroutine split_words

    function field(words, nw, key) result(value)
        character(len=*), intent(in) :: words(:), key
        integer, intent(in) :: nw
        character(len=:), allocatable :: value
        integer :: i

        value = ''
        do i = 1, nw
            if (index(words(i), key//'=') == 1) then
                value = trim(words(i)(len(key) + 2:))
                return
            end if
        end do
    end function field

    integer function ifield(words, nw, key) result(value)
        character(len=*), intent(in) :: words(:), key
        integer, intent(in) :: nw
        character(len=:), allocatable :: text
        integer :: ios

        value = 0
        text = field(words, nw, key)
        if (len(text) == 0) return
        read (text, *, iostat=ios) value
        if (ios /= 0) value = 0
    end function ifield

end module safety_summary
