module safety_analysis
    !! Static safety analysis over the parsed AST of one file: definite
    !! allocation, definite initialisation, index bounds by value ranges,
    !! checked error status, no-alias at call sites, module state written in
    !! OpenMP parallel regions and provable default-integer overflow. Imported
    !! modules are known only through their summaries; the analysis writes a
    !! summary for every module the file defines. Design and limits:
    !! docs/architecture/SAFETY_ANALYSIS.md.
    use, intrinsic :: iso_fortran_env, only: int64
    use safety_summary
    use safety_state
    use safety_names
    use safety_contracts
    use string_types, only: string_t
    use ast_arena_modern, only: ast_arena_t
    use ast_base, only: ast_node
    use ast_nodes_core, only: program_node, assignment_node, &
        pointer_assignment_node, identifier_node, literal_node, binary_op_node, &
        call_or_subscript_node, array_literal_node, component_access_node, &
        range_subscript_node
    use ast_nodes_data, only: declaration_node, parameter_declaration_node, &
        module_node, multi_unit_container_node, derived_type_node
    use ast_nodes_procedure, only: function_def_node, subroutine_def_node, &
        subroutine_call_node
    use ast_nodes_misc, only: allocate_statement_node, deallocate_statement_node, &
        use_statement_node, comment_node, directive_node, interface_block_node, &
        module_procedure_node, namelist_statement_node, data_statement_node
    use ast_nodes_legacy, only: common_block_node
    use ast_nodes_conditional, only: if_node, select_case_node, case_block_node, &
        case_default_node, select_type_node, type_guard_block_node, &
        select_rank_node, rank_block_node
    use ast_nodes_loops, only: do_loop_node, do_while_node, forall_node
    use ast_nodes_array, only: where_node, where_stmt_node
    use ast_nodes_associate, only: associate_node, block_construct_node
    use ast_nodes_bounds, only: array_slice_node, range_expression_node, &
        array_bounds_node
    use ast_nodes_transfer, only: cycle_node, exit_node, stop_node, return_node, &
        error_stop_node, goto_node, entry_node, nullify_node
    use ast_nodes_io, only: read_statement_node, write_statement_node, &
        print_statement_node, open_statement_node, close_statement_node, &
        inquire_statement_node, io_implied_do_node, io_specifier_t
    implicit none
    private

    public :: safety_options_t, safety_analyze, safety_diag_t, obligation_t

    type :: safety_options_t
        !! closed_world: every procedure the program can call is summarized,
        !! so an unknown name is an external library that cannot reach module
        !! variables. library_roots: public module procedures are also roots
        !! whose module allocatables start unallocated.
        logical :: closed_world = .false.
        logical :: library_roots = .false.
    end type safety_options_t

    integer, parameter :: FORM_NONE = 0, FORM_WHOLE = 1, FORM_ELEMENT = 2
    integer, parameter :: FORM_SECTION = 3

    type :: obligation_t
        !! A contract the analysis could not decide, as an SMT-LIB script
        !! that is unsatisfiable exactly when the contract holds under the
        !! facts gathered for it.
        integer :: line = 0, column = 0
        character(len=:), allocatable :: message, smt
        !! The diagnostic the proof removes: 818 for contracts, 812 for
        !! element writes of parallel iterations.
        integer :: code = 818
    end type obligation_t

    integer, parameter :: TV_FALSE = 0, TV_TRUE = 1, TV_UNKNOWN = 2

    type :: binding_t
        !! Contract names bound to expressions of the caller.
        character(len=64), allocatable :: names(:)
        integer, allocatable :: nodes(:)
    end type binding_t

    type :: smt_t
        !! Symbols and facts collected while translating one contract.
        character(len=:), allocatable :: decls, facts
        character(len=64), allocatable :: keys(:)
        integer :: n = 0
    end type smt_t

    type :: unit_t
        integer :: node = 0, host = 0, state = 0
        character(len=:), allocatable :: name, module_name
        logical :: is_program = .false., is_function = .false.
        logical :: is_public = .true.
        integer :: first_line = 0, last_line = 0
    end type unit_t

    type :: scope_t
        character(len=:), allocatable :: local, module_name, remote
    end type scope_t

    type :: loop_t
        character(len=:), allocatable :: label
        type(fstate_t) :: brk, cont
    end type loop_t

    type :: file_ctx_t
        type(ast_arena_t), pointer :: arena => null()
        character(len=:), allocatable :: filename
        type(safety_options_t) :: options
        type(summary_set_t) :: set
        character(len=64), allocatable :: own(:)
        integer :: nown = 0
        type(unit_t), allocatable :: units(:)
        integer :: nunit = 0
        type(safety_diag_t), allocatable :: diags(:)
        integer :: ndiag = 0
        type(obligation_t), allocatable :: obligations(:)
        integer :: nobligation = 0
        type(string_t), allocatable :: lines(:), line_names(:)
        ! OpenMP regions by source line: inside a parallel region, inside a
        ! serialising construct, and the loop variable of a parallel DO.
        logical, allocatable :: par_line(:), prot_line(:), conc_line(:)
        type(string_t), allocatable :: par_var_line(:)
        ! Names private in the construct around each line (' * ' for a
        ! default that makes everything private) and names declared in a
        ! BLOCK inside a parallel region.
        type(string_t), allocatable :: priv_line(:)
        ! Private names holding a distinct value per thread of the region,
        ! such as `t = omp_get_thread_num() + 1`.
        type(string_t), allocatable :: thread_line(:)
        ! Source line of the DO statement of the parallel loop around each
        ! line and the number of loops its directive collapses.
        integer, allocatable :: par_do_line(:), par_collapse(:)
        ! Parallel region id per line and the names that its PRIVATE and
        ! FIRSTPRIVATE clauses copy, whose originals the region leaves alone.
        integer, allocatable :: region(:)
        type(string_t), allocatable :: copy_line(:)
    end type file_ctx_t

    type :: race_ctx_t
        !! Two iterations of a parallel loop for a disjointness proof: the
        !! loop lines, the collapsed loop nodes, the names the loop body
        !! defines and the scalar assignments in it.
        integer :: first = 0, last = 0, nloop = 0, fresh = 0, depth = 0
        integer :: loops(MAXDIM) = 0
        character(len=:), allocatable :: defined
        integer, allocatable :: assigns(:)
    end type race_ctx_t

    type :: proc_ctx_t
        integer :: unit = 0
        type(var_t), allocatable :: vars(:)
        integer :: nv = 0
        type(scope_t), allocatable :: scope(:)
        integer :: nscope = 0
        logical :: report = .true., sound = .true., root = .false.
        type(loop_t), allocatable :: loops(:)
        integer :: nloop = 0
        type(fstate_t) :: ret
        ! Every state that leaves the procedure normally, for status effects.
        type(fstate_t), allocatable :: exits(:)
        integer :: nexit = 0
        logical :: unsafe_race = .false.
        ! Nesting depth of conditionally executed code, and whether the
        ! procedure may already have returned: a use with cond == 0 and no
        ! earlier exit happens on every execution.
        integer :: cond = 0
        logical :: may_left = .false.
        ! Allocation states of PRIVATE copies made in a parallel region: the
        ! original gets its state back after the region's last line.
        integer :: nrest = 0
        integer, allocatable :: rest_v(:), rest_end(:), rest_al(:)
        type(contract_t), allocatable :: contracts(:)
        integer :: ncontract = 0
        type(sum_proc_t) :: summary
    end type proc_ctx_t

contains

    ! ------------------------------------------------------------------
    ! Driver
    ! ------------------------------------------------------------------

    subroutine safety_analyze(arena, root, filename, imported, options, own, &
            diags, ndiag, obligations, nobligation)
        type(ast_arena_t), intent(in), target :: arena
        integer, intent(in) :: root
        character(len=*), intent(in) :: filename
        type(summary_set_t), intent(in) :: imported
        type(safety_options_t), intent(in) :: options
        type(summary_set_t), intent(out) :: own
        type(safety_diag_t), allocatable, intent(out) :: diags(:)
        integer, intent(out) :: ndiag
        type(obligation_t), allocatable, intent(out), optional :: obligations(:)
        integer, intent(out), optional :: nobligation
        type(file_ctx_t) :: c
        integer :: i, index

        c%arena => arena
        c%filename = filename
        c%options = options
        c%set = imported
        allocate (c%own(8), c%units(16), c%diags(16), c%obligations(4))
        call split_source(c)
        call build_line_names(c)
        call scan_omp_regions(c)
        call collect_units(c, root, 0, '')
        call collect_modules(c, root)
        do i = 1, c%nunit
            call analyze_unit(c, i)
        end do
        if (options%library_roots) call library_root_check(c)
        do i = 1, c%nown
            index = summary_find_module(c%set, trim(c%own(i)))
            if (index == 0) cycle
            call summary_merge(own, single(c%set%mods(index)))
        end do
        ndiag = c%ndiag
        call move_alloc(c%diags, diags)
        if (present(nobligation)) nobligation = c%nobligation
        if (present(obligations)) call move_alloc(c%obligations, obligations)
    end subroutine safety_analyze

    function single(m) result(set)
        type(sum_module_t), intent(in) :: m
        type(summary_set_t) :: set

        allocate (set%mods(1))
        set%mods(1) = m
        set%nmod = 1
    end function single

    subroutine split_source(c)
        type(file_ctx_t), intent(inout) :: c
        integer :: start, finish, n, k

        if (.not. allocated(c%arena%source_text)) then
            allocate (c%lines(0))
            return
        end if
        n = 0
        do k = 1, len(c%arena%source_text)
            if (c%arena%source_text(k:k) == new_line('a')) n = n + 1
        end do
        allocate (c%lines(n + 1))
        n = 0
        start = 1
        do while (start <= len(c%arena%source_text))
            finish = index(c%arena%source_text(start:), new_line('a'))
            if (finish == 0) then
                finish = len(c%arena%source_text) + 1
            else
                finish = start + finish - 1
            end if
            n = n + 1
            c%lines(n)%s = c%arena%source_text(start:finish - 1)
            start = finish + 1
        end do
        c%lines = c%lines(1:n)
    end subroutine split_source

    integer function node_line(c, i)
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: i

        node_line = 0
        if (i < 1 .or. i > c%arena%entry_count) return
        if (.not. allocated(c%arena%entries(i)%node)) return
        node_line = c%arena%entries(i)%node%line
    end function node_line

    integer function node_col(c, i)
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: i

        node_col = 0
        if (i < 1 .or. i > c%arena%entry_count) return
        if (.not. allocated(c%arena%entries(i)%node)) return
        node_col = c%arena%entries(i)%node%column
    end function node_col

    logical function has(c, i)
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: i

        has = .false.
        if (i < 1 .or. i > c%arena%entry_count) return
        has = allocated(c%arena%entries(i)%node)
    end function has

    function loc_text(c, i) result(text)
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: i
        character(len=:), allocatable :: text
        character(len=16) :: buffer

        write (buffer, '(i0)') node_line(c, i)
        text = base_name(c%filename)//':'//trim(buffer)
    end function loc_text

    pure function base_name(path) result(name)
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: name
        integer :: k

        k = index(path, '/', back=.true.)
        name = path(k + 1:)
    end function base_name

    function itoa(value) result(text)
        integer, intent(in) :: value
        character(len=:), allocatable :: text
        character(len=24) :: buffer

        write (buffer, '(i0)') value
        text = trim(buffer)
    end function itoa

    subroutine report(c, p, code, at, message)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(in) :: p
        integer, intent(in) :: code, at
        character(len=*), intent(in) :: message
        integer :: effective

        if (.not. p%report) return
        effective = code
        if (p%unsafe_race .and. (code == SAFETY_RACE_DEFINITE)) &
            effective = SAFETY_RACE_MAYBE
        call diag_add(c%diags, c%ndiag, effective, node_line(c, at), &
            node_col(c, at), message)
    end subroutine report

    ! ------------------------------------------------------------------
    ! Units and modules of this file
    ! ------------------------------------------------------------------

    recursive subroutine collect_units(c, i, host, module_name)
        type(file_ctx_t), intent(inout) :: c
        integer, intent(in) :: i, host
        character(len=*), intent(in) :: module_name
        integer :: k, me

        if (.not. has(c, i)) return
        select type (n => c%arena%entries(i)%node)
        type is (multi_unit_container_node)
            if (allocated(n%body_indices)) then
                do k = 1, size(n%body_indices)
                    call collect_units(c, n%body_indices(k), 0, '')
                end do
            end if
        type is (module_node)
            if (allocated(n%procedure_indices)) then
                do k = 1, size(n%procedure_indices)
                    call collect_units(c, n%procedure_indices(k), 0, lower(n%name))
                end do
            end if
        type is (program_node)
            call add_unit(c, i, host, module_name, lower(n%name), me)
            c%units(me)%is_program = .true.
            if (allocated(n%body_indices)) call collect_internal(c, n%body_indices, &
                me, module_name)
        type is (subroutine_def_node)
            call add_unit(c, i, host, module_name, lower(n%name), me)
            if (allocated(n%body_indices)) call collect_internal(c, n%body_indices, &
                me, module_name)
        type is (function_def_node)
            call add_unit(c, i, host, module_name, lower(n%name), me)
            c%units(me)%is_function = .true.
            if (allocated(n%body_indices)) call collect_internal(c, n%body_indices, &
                me, module_name)
        class default
            continue
        end select
    end subroutine collect_units

    recursive subroutine collect_internal(c, body, host, module_name)
        type(file_ctx_t), intent(inout) :: c
        integer, intent(in) :: body(:), host
        character(len=*), intent(in) :: module_name
        integer :: k

        do k = 1, size(body)
            if (.not. has(c, body(k))) cycle
            select type (n => c%arena%entries(body(k))%node)
            type is (subroutine_def_node)
                call collect_units(c, body(k), host, module_name)
            type is (function_def_node)
                call collect_units(c, body(k), host, module_name)
            class default
                continue
            end select
        end do
    end subroutine collect_internal

    subroutine add_unit(c, i, host, module_name, name, me)
        type(file_ctx_t), intent(inout) :: c
        integer, intent(in) :: i, host
        character(len=*), intent(in) :: module_name, name
        integer, intent(out) :: me
        type(unit_t), allocatable :: grown(:)

        if (c%nunit == size(c%units)) then
            allocate (grown(2*size(c%units)))
            grown(1:c%nunit) = c%units(1:c%nunit)
            call move_alloc(grown, c%units)
        end if
        c%nunit = c%nunit + 1
        me = c%nunit
        c%units(me)%node = i
        c%units(me)%host = host
        c%units(me)%name = trim(name)
        c%units(me)%module_name = trim(module_name)
        c%units(me)%first_line = node_line(c, i)
    end subroutine add_unit

    function unit_module(c, u) result(name)
        !! Summary module that holds unit u.
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: u
        character(len=:), allocatable :: name

        if (len(c%units(u)%module_name) > 0) then
            name = c%units(u)%module_name
        else
            name = EXTERNAL_UNIT//lower(base_name(c%filename))
        end if
    end function unit_module

    subroutine collect_modules(c, root)
        type(file_ctx_t), intent(inout) :: c
        integer, intent(in) :: root
        integer :: k, imod
        integer, allocatable :: tops(:)

        call add_own(c, EXTERNAL_UNIT//lower(base_name(c%filename)), imod)
        if (.not. has(c, root)) return
        select type (n => c%arena%entries(root)%node)
        type is (multi_unit_container_node)
            if (allocated(n%body_indices)) tops = n%body_indices
        class default
            tops = [root]
        end select
        if (.not. allocated(tops)) return
        do k = 1, size(tops)
            if (.not. has(c, tops(k))) cycle
            select type (n => c%arena%entries(tops(k))%node)
            type is (module_node)
                call collect_module(c, n)
            class default
                continue
            end select
        end do
        call scan_source_directives(c)
        ! Types of procedures and programs go with the file's procedures.
        do k = 1, c%arena%entry_count
            if (.not. has(c, k)) cycle
            select type (n => c%arena%entries(k)%node)
            type is (derived_type_node)
                if (type_component_rank(c, lower(n%name), '') == -2) &
                    c%set%mods(imod)%dtypes = c%set%mods(imod)%dtypes// &
                    type_components(c, n)
            class default
                continue
            end select
        end do
    end subroutine collect_modules

    function type_components(c, n) result(list)
        !! ' type%comp:rank' for every allocatable component of n and
        !! ' type%comp=rank' for its other data components, followed by
        !! ' type%comp*' for a pointer component.
        type(file_ctx_t), intent(in) :: c
        type(derived_type_node), intent(in) :: n
        character(len=:), allocatable :: list
        character(len=:), allocatable :: names(:)
        integer :: k, j

        list = ''
        if (.not. allocated(n%component_indices)) return
        do k = 1, size(n%component_indices)
            if (.not. has(c, n%component_indices(k))) cycle
            select type (d => c%arena%entries(n%component_indices(k))%node)
            type is (declaration_node)
                if (index(decl_type(d), 'procedure') == 1) cycle
                call decl_names(d, names)
                do j = 1, size(names)
                    list = list//lower(trim(n%name))//'%'//lower(trim(names(j)))// &
                        merge(':', '=', d%is_allocatable)//itoa(decl_rank(d))//' '
                    if (d%is_pointer) list = list//lower(trim(n%name))//'%'// &
                        lower(trim(names(j)))//'* '
                end do
            class default
                continue
            end select
        end do
        if (len(list) == 0) list = lower(trim(n%name))//'%:0 '
    end function type_components

    recursive integer function comp_var(c, p, e) result(v)
        !! Tracked variable for the allocatable component designated by e, a
        !! `x%comp` reference or an element or section of one, where x is a
        !! scalar variable of a derived type of known components; else 0.
        type(file_ctx_t), intent(in) :: c
        type(proc_ctx_t), intent(inout) :: p
        integer, intent(in) :: e
        integer :: x
        character(len=:), allocatable :: comp

        v = 0
        x = 0
        comp = ''
        if (.not. has(c, e)) return
        select type (n => c%arena%entries(e)%node)
        type is (component_access_node)
            x = whole_var(c, p, n%base_expr_index)
            if (allocated(n%component_name)) comp = lower(trim(n%component_name))
        type is (call_or_subscript_node)
            if (n%base_expr_index <= 0) return
            if (.not. has(c, n%base_expr_index)) return
            select type (b => c%arena%entries(n%base_expr_index)%node)
            type is (component_access_node)
                x = whole_var(c, p, b%base_expr_index)
                comp = lower(trim(n%name))
            class default
                return
            end select
        type is (array_slice_node)
            v = comp_var(c, p, n%array_index)
            return
        class default
            return
        end select
        if (x == 0 .or. len(comp) == 0) return
        if (index(comp, '(') > 0) comp = comp(1:index(comp, '(') - 1)
        v = comp_var_named(c, p, x, comp)
    end function comp_var

    integer function comp_var_named(c, p, x, comp) result(v)
        type(file_ctx_t), intent(in) :: c
        type(proc_ctx_t), intent(inout) :: p
        integer, intent(in) :: x
        character(len=*), intent(in) :: comp
        integer :: rank, open_at, close_at
        character(len=:), allocatable :: type_name, key

        v = 0
        if (p%vars(x)%rank /= 0 .or. p%vars(x)%is_ptr) return
        type_name = p%vars(x)%type_name
        open_at = index(type_name, '(')
        close_at = index(type_name, ')', back=.true.)
        if (open_at == 0 .or. close_at <= open_at) return
        type_name = trim(adjustl(type_name(open_at + 1:close_at - 1)))
        rank = type_component_rank(c, type_name, comp)
        if (rank < 0) return
        key = p%vars(x)%key//'%'//comp
        v = lookup_key(p, key)
        if (v > 0) return
        call add_var(p, p%vars(x)%name//'%'//comp, key, VK_LOCAL, v)
        p%vars(v)%is_alloc = .true.
        p%vars(v)%rank = rank
        p%vars(v)%type_name = 'component'
        p%vars(v)%init_df = DF_D
        select case (p%vars(x)%kind)
        case (VK_GLOBAL)
            p%vars(v)%kind = VK_GLOBAL
            p%vars(v)%init_al = merge(AL_U, AL_E, p%root)
        case (VK_DUMMY)
            p%vars(v)%init_al = merge(AL_U, AL_E, p%vars(x)%intent == 'out')
        case (VK_LOCAL, VK_RESULT)
            p%vars(v)%init_al = merge(AL_E, AL_U, p%vars(x)%is_save)
        case default
            p%vars(v)%init_al = AL_E
        end select
        if (p%vars(x)%ambiguous) p%vars(v)%ambiguous = .true.
    end function comp_var_named

    subroutine component_vars(c, p)
        !! Variables for the allocatable components of every scalar variable
        !! of a derived type with known components, so that a whole write of
        !! the variable reaches them.
        type(file_ctx_t), intent(in) :: c
        type(proc_ctx_t), intent(inout) :: p
        integer :: x, n, m, at, finish, v, open_at, close_at
        character(len=:), allocatable :: type_name, list, entry, comp

        n = p%nv
        do x = 1, n
            if (.not. p%vars(x)%is_derived .or. p%vars(x)%rank /= 0) cycle
            if (p%vars(x)%is_ptr .or. p%vars(x)%kind == VK_ASSOC) cycle
            type_name = p%vars(x)%type_name
            open_at = index(type_name, '(')
            close_at = index(type_name, ')', back=.true.)
            if (open_at == 0 .or. close_at <= open_at) cycle
            type_name = trim(adjustl(type_name(open_at + 1:close_at - 1)))
            do m = 1, c%set%nmod
                if (.not. allocated(c%set%mods(m)%dtypes)) cycle
                list = c%set%mods(m)%dtypes
                at = index(list, ' '//type_name//'%')
                do while (at > 0)
                    finish = index(list(at + 1:), ' ')
                    entry = list(at + 1:at + finish - 1)
                    comp = entry(len(type_name) + 2:)
                    if (index(comp, ':') > 1) then
                        comp = comp(1:index(comp, ':') - 1)
                        v = comp_var_named(c, p, x, comp)
                    end if
                    list = list(at + finish:)
                    at = index(list, ' '//type_name//'%')
                end do
            end do
        end do
    end subroutine component_vars

    subroutine forget_components(p, s, x)
        !! x as a whole changed: its component states are unknown.
        type(proc_ctx_t), intent(in) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: x
        integer :: v, n

        n = len(p%vars(x)%key) + 1
        do v = 1, min(p%nv, s%n)
            if (len(p%vars(v)%key) <= n) cycle
            if (p%vars(v)%key(1:n) == p%vars(x)%key//'%') s%al(v) = AL_T
        end do
    end subroutine forget_components

    integer function type_component_rank(c, type_name, comp) result(rank)
        !! Rank of allocatable component comp of derived type type_name, -1
        !! when comp is not an allocatable component of a known type, -2 when
        !! the type is unknown.
        type(file_ctx_t), intent(in) :: c
        character(len=*), intent(in) :: type_name, comp
        integer :: m, at, colon, ios

        rank = -2
        do m = 1, c%set%nmod
            if (.not. allocated(c%set%mods(m)%dtypes)) cycle
            if (index(c%set%mods(m)%dtypes, ' '//type_name//'%') == 0) cycle
            rank = -1
            if (len(comp) == 0) return
            at = index(c%set%mods(m)%dtypes, ' '//type_name//'%'//comp//':')
            if (at == 0) cycle
            at = at + len(type_name) + len(comp) + 2
            colon = index(c%set%mods(m)%dtypes(at:), ' ')
            read (c%set%mods(m)%dtypes(at + 1:at + colon - 2), *, iostat=ios) rank
            if (ios /= 0) rank = 0
            return
        end do
    end function type_component_rank

    logical function data_component(c, p, e)
        !! e is `x%comp(...)` or `x(k)%comp(...)` where comp is a data
        !! component of the known type of x: an element or section, not a
        !! type-bound function reference.
        type(file_ctx_t), intent(in) :: c
        type(proc_ctx_t), intent(in) :: p
        integer, intent(in) :: e
        integer :: x, m, open_at, close_at
        character(len=:), allocatable :: comp, type_name

        data_component = .false.
        x = 0
        comp = ''
        select type (n => c%arena%entries(e)%node)
        type is (call_or_subscript_node)
            if (.not. has(c, n%base_expr_index)) return
            select type (b => c%arena%entries(n%base_expr_index)%node)
            type is (component_access_node)
                if (.not. has(c, b%base_expr_index)) return
                select type (o => c%arena%entries(b%base_expr_index)%node)
                type is (identifier_node)
                    x = tracked(p, lower(o%name))
                type is (call_or_subscript_node)
                    if (o%base_expr_index <= 0) x = tracked(p, lower(o%name))
                class default
                    return
                end select
                comp = lower(trim(n%name))
            class default
                return
            end select
        class default
            return
        end select
        if (x == 0 .or. len(comp) == 0) return
        type_name = p%vars(x)%type_name
        open_at = index(type_name, '(')
        close_at = index(type_name, ')', back=.true.)
        if (open_at == 0 .or. close_at <= open_at) return
        type_name = trim(adjustl(type_name(open_at + 1:close_at - 1)))
        do m = 1, c%set%nmod
            if (.not. allocated(c%set%mods(m)%dtypes)) cycle
            if (index(c%set%mods(m)%dtypes, ' '//type_name//'%'//comp//':') > 0 .or. &
                index(c%set%mods(m)%dtypes, ' '//type_name//'%'//comp//'=') > 0) then
                data_component = .true.
                return
            end if
        end do
    end function data_component

    subroutine add_own(c, name, imod)
        type(file_ctx_t), intent(inout) :: c
        character(len=*), intent(in) :: name
        integer, intent(out) :: imod
        character(len=64), allocatable :: grown(:)
        integer :: existing

        existing = summary_find_module(c%set, name)
        if (existing > 0) then
            ! A local definition replaces an imported summary of the same name.
            c%set%mods(existing)%nvar = 0
            c%set%mods(existing)%nproc = 0
            c%set%mods(existing)%ngen = 0
            c%set%mods(existing)%nuse = 0
        end if
        call summary_add_module(c%set, name, imod)
        if (c%nown == size(c%own)) then
            allocate (grown(2*size(c%own)))
            grown(1:c%nown) = c%own(1:c%nown)
            call move_alloc(grown, c%own)
        end if
        c%nown = c%nown + 1
        c%own(c%nown) = lower(name)
    end subroutine add_own

    subroutine collect_module(c, m)
        type(file_ctx_t), intent(inout) :: c
        type(module_node), intent(in) :: m
        integer :: k, imod, j
        logical :: default_private
        character(len=64), allocatable :: private_names(:), public_names(:)
        integer :: npriv, npub

        call add_own(c, lower(m%name), imod)
        default_private = .false.
        allocate (private_names(64), public_names(64))
        npriv = 0
        npub = 0
        if (.not. allocated(m%declaration_indices)) return
        call scan_visibility(c, m%declaration_indices, default_private, &
            private_names, npriv, public_names, npub)
        do k = 1, size(m%declaration_indices)
            j = m%declaration_indices(k)
            if (.not. has(c, j)) cycle
            select type (n => c%arena%entries(j)%node)
            type is (declaration_node)
                call module_vars_from_decl(c, n, imod, default_private, &
                    private_names(1:npriv), public_names(1:npub))
            type is (use_statement_node)
                if (allocated(n%module_name)) &
                    call module_add_use(c%set%mods(imod), lower(n%module_name))
            type is (interface_block_node)
                call collect_generic(c, n, imod)
            type is (derived_type_node)
                c%set%mods(imod)%dtypes = c%set%mods(imod)%dtypes//type_components(c, n)
            class default
                continue
            end select
        end do
        ! Module procedures are public unless listed private or default private.
        do k = 1, c%nunit
            if (c%units(k)%module_name /= lower(m%name)) cycle
            if (c%units(k)%host /= 0) cycle
            c%units(k)%is_public = .not. default_private
            if (any(private_names(1:npriv) == c%units(k)%name)) &
                c%units(k)%is_public = .false.
            if (any(public_names(1:npub) == c%units(k)%name)) &
                c%units(k)%is_public = .true.
        end do
    end subroutine collect_module

    subroutine scan_visibility(c, decls, default_private, private_names, npriv, &
            public_names, npub)
        use ast_nodes_misc, only: visibility_statement_node
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: decls(:)
        logical, intent(inout) :: default_private
        character(len=64), intent(inout) :: private_names(:), public_names(:)
        integer, intent(inout) :: npriv, npub
        integer :: k, j

        do k = 1, size(decls)
            if (.not. has(c, decls(k))) cycle
            select type (n => c%arena%entries(decls(k))%node)
            type is (visibility_statement_node)
                if (.not. n%has_list .or. .not. allocated(n%names)) then
                    if (n%is_private) default_private = .true.
                    cycle
                end if
                do j = 1, size(n%names)
                    if (n%is_private) then
                        if (npriv < size(private_names)) then
                            npriv = npriv + 1
                            private_names(npriv) = lower(n%names(j)%s)
                        end if
                    else if (npub < size(public_names)) then
                        npub = npub + 1
                        public_names(npub) = lower(n%names(j)%s)
                    end if
                end do
            class default
                continue
            end select
        end do
    end subroutine scan_visibility

    subroutine module_vars_from_decl(c, n, imod, default_private, &
            private_names, public_names)
        type(file_ctx_t), intent(inout) :: c
        type(declaration_node), intent(in) :: n
        integer, intent(in) :: imod
        logical, intent(in) :: default_private
        character(len=64), intent(in) :: private_names(:), public_names(:)
        type(sum_var_t) :: v
        integer :: k, value
        logical :: known
        character(len=:), allocatable :: names(:)

        call decl_names(n, names)
        do k = 1, size(names)
            v = sum_var_t()
            v%name = lower(trim(names(k)))
            v%type_name = decl_type(n)
            v%rank = decl_rank(n)
            v%is_alloc = n%is_allocatable
            v%is_ptr = n%is_pointer
            v%is_param = n%is_parameter
            v%is_public = .not. default_private
            if (allocated(n%accessibility)) &
                v%is_public = lower(n%accessibility) /= 'private'
            if (any(private_names == v%name)) v%is_public = .false.
            if (any(public_names == v%name)) v%is_public = .true.
            if (n%is_parameter .and. n%initializer_index > 0 .and. &
                lower(n%type_name) == 'integer' .and. v%rank == 0) then
                call const_value(c, n%initializer_index, imod, value, known)
                if (known) then
                    v%has_value = .true.
                    v%value = value
                end if
            end if
            call module_add_var(c%set%mods(imod), v)
        end do
    end subroutine module_vars_from_decl

    subroutine decl_names(n, names)
        type(declaration_node), intent(in) :: n
        character(len=:), allocatable, intent(out) :: names(:)

        if (n%is_multi_declaration .and. allocated(n%var_names)) then
            names = n%var_names
        else if (allocated(n%var_name)) then
            allocate (character(len=len(n%var_name)) :: names(1))
            names(1) = n%var_name
        else
            allocate (character(len=1) :: names(0))
        end if
    end subroutine decl_names

    function decl_type(n) result(text)
        type(declaration_node), intent(in) :: n
        character(len=:), allocatable :: text

        text = 'unknown'
        if (allocated(n%type_name)) text = lower(n%type_name)
        if (n%has_kind) text = text//'('//itoa(n%kind_value)//')'
    end function decl_type

    integer function decl_rank(n)
        type(declaration_node), intent(in) :: n

        decl_rank = 0
        if (n%is_array .and. allocated(n%dimension_indices)) &
            decl_rank = size(n%dimension_indices)
    end function decl_rank

    recursive subroutine const_value(c, e, imod, value, known)
        !! Fold an integer constant expression of literals and module
        !! parameters already recorded in summary module imod.
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: e, imod
        integer, intent(out) :: value
        logical, intent(out) :: known
        integer :: a, b, ios, k
        logical :: ka, kb

        value = 0
        known = .false.
        if (.not. has(c, e)) return
        select type (n => c%arena%entries(e)%node)
        type is (literal_node)
            if (.not. allocated(n%value)) return
            if (index(n%value, '_') > 0 .or. index(n%value, '.') > 0) return
            read (n%value, *, iostat=ios) value
            known = ios == 0
        type is (identifier_node)
            if (imod < 1) return
            do k = 1, c%set%mods(imod)%nvar
                if (c%set%mods(imod)%vars(k)%name == lower(n%name) .and. &
                    c%set%mods(imod)%vars(k)%has_value) then
                    value = c%set%mods(imod)%vars(k)%value
                    known = .true.
                    return
                end if
            end do
        type is (binary_op_node)
            if (.not. allocated(n%operator)) return
            call const_value(c, n%right_index, imod, b, kb)
            if (.not. kb) return
            if (n%left_index <= 0) then
                if (trim(n%operator) == '-') then
                    value = -b
                    known = .true.
                end if
                return
            end if
            call const_value(c, n%left_index, imod, a, ka)
            if (.not. ka) return
            select case (trim(n%operator))
            case ('+')
                value = sat_add(a, b)
            case ('-')
                value = sat_add(a, -b)
            case ('*')
                value = sat_mul(a, b)
            case ('/')
                if (b == 0) return
                value = a/b
            case default
                return
            end select
            known = value /= NEG .and. value /= POS
        class default
            return
        end select
    end subroutine const_value

    subroutine collect_generic(c, n, imod)
        type(file_ctx_t), intent(inout) :: c
        type(interface_block_node), intent(in) :: n
        integer, intent(in) :: imod
        integer :: k

        if (.not. allocated(n%name)) return
        if (len_trim(n%name) == 0) return
        if (.not. allocated(n%procedure_indices)) return
        do k = 1, size(n%procedure_indices)
            if (.not. has(c, n%procedure_indices(k))) cycle
            select type (q => c%arena%entries(n%procedure_indices(k))%node)
            type is (module_procedure_node)
                call add_specifics(c, imod, lower(n%name), q%procedure_names)
            type is (subroutine_def_node)
                call module_add_generic(c%set%mods(imod), lower(n%name), lower(q%name))
            type is (function_def_node)
                call module_add_generic(c%set%mods(imod), lower(n%name), lower(q%name))
            class default
                continue
            end select
        end do
    end subroutine collect_generic

    subroutine add_specifics(c, imod, name, names)
        type(file_ctx_t), intent(inout) :: c
        integer, intent(in) :: imod
        character(len=*), intent(in) :: name
        type(string_t), allocatable, intent(in) :: names(:)
        integer :: j

        if (.not. allocated(names)) return
        do j = 1, size(names)
            call module_add_generic(c%set%mods(imod), name, lower(names(j)%s))
        end do
    end subroutine add_specifics

    subroutine scan_source_directives(c)
        !! Module-level OpenMP and fo directives are not kept in the AST, so
        !! read them from the source text: `!$omp threadprivate(...)` and
        !! `!$fo unsafe(kind): reason`.
        type(file_ctx_t), intent(inout) :: c
        integer :: l, k, imod, open_at, close_at
        character(len=:), allocatable :: text, current, list, item
        logical :: in_module

        current = ''
        in_module = .false.
        do l = 1, size(c%lines)
            text = adjustl(lower(c%lines(l)%s))
            if (index(text, 'module ') == 1 .and. index(text, 'procedure') == 0) then
                current = trim(text(8:))
                k = index(current, ' ')
                if (k > 0) current = current(1:k - 1)
                k = index(current, '!')
                if (k > 0) current = current(1:k - 1)
                in_module = .true.
            else if (index(text, 'contains') == 1 .or. index(text, 'end module') == 1) &
                then
                in_module = .false.
            end if
            if (.not. in_module) cycle
            imod = summary_find_module(c%set, current)
            if (imod == 0) cycle
            if (index(text, '!$omp threadprivate') == 1) then
                open_at = index(text, '(')
                close_at = index(text, ')', back=.true.)
                if (open_at == 0 .or. close_at <= open_at) cycle
                list = text(open_at + 1:close_at - 1)//','
                do while (len(list) > 0)
                    k = index(list, ',')
                    item = trim(adjustl(list(1:k - 1)))
                    list = list(k + 1:)
                    do open_at = 1, c%set%mods(imod)%nvar
                        if (c%set%mods(imod)%vars(open_at)%name == item) &
                            c%set%mods(imod)%vars(open_at)%is_threadprivate = .true.
                    end do
                end do
            else if (index(text, '!$fo unsafe') == 1) then
                c%set%mods(imod)%unsafe_kinds = append_unsafe( &
                    c%set%mods(imod)%unsafe_kinds, unsafe_entry(c%lines(l)%s))
            end if
        end do
    end subroutine scan_source_directives

    function unsafe_entry(text) result(entry)
        !! `!$fo unsafe(kind): reason` -> `kind:reason`; reason may be empty.
        character(len=*), intent(in) :: text
        character(len=:), allocatable :: entry
        integer :: a, b, colon

        entry = ''
        a = index(text, '(')
        b = index(text, ')')
        if (a == 0 .or. b <= a) return
        entry = lower(trim(adjustl(text(a + 1:b - 1))))//':'
        colon = index(text(b:), ':')
        if (colon > 0) entry = entry//trim(adjustl(text(b + colon:)))
    end function unsafe_entry

    function append_unsafe(list, entry) result(out)
        character(len=*), intent(in) :: list, entry
        character(len=:), allocatable :: out

        if (len(entry) == 0) then
            out = list
        else if (len(list) == 0) then
            out = entry
        else
            out = list//';'//entry
        end if
    end function append_unsafe

    ! ------------------------------------------------------------------
    ! Procedure analysis
    ! ------------------------------------------------------------------

    recursive subroutine analyze_unit(c, u)
        type(file_ctx_t), intent(inout) :: c
        integer, intent(in) :: u
        type(proc_ctx_t) :: p
        type(fstate_t) :: s
        integer, allocatable :: body(:)
        integer :: imod, ip

        if (c%units(u)%state /= 0) return
        c%units(u)%state = 1
        p%unit = u
        p%root = c%units(u)%is_program
        allocate (p%vars(32), p%scope(32), p%loops(8), p%exits(4))
        call build_vars(c, p, u, body)
        call state_init(s, p%vars, p%nv)
        p%ret%live = .false.
        call assume_requires(c, p, s)
        call walk_block(c, p, s, body)
        if (s%live) call add_exit(p, s)
        call state_join(s, p%ret, p%vars, p%nv)
        call choose_status(p)
        call exit_checks(c, p, u, s)
        call finish_summary(c, p, u, s)
        if (.not. c%units(u)%is_program) then
            imod = summary_find_module(c%set, unit_module(c, u))
            if (imod > 0) then
                if (c%units(u)%host == 0) then
                    call module_add_proc(c%set%mods(imod), p%summary, ip)
                else
                    ! Internal procedures are reachable only through their host;
                    ! keep them under a host-qualified name.
                    p%summary%name = c%units(c%units(u)%host)%name//'%'//p%summary%name
                    p%summary%is_public = .false.
                    call module_add_proc(c%set%mods(imod), p%summary, ip)
                end if
            end if
        end if
        c%units(u)%state = 2
    end subroutine analyze_unit

    subroutine escape_checks(c, p, u, s)
        !! Pointers that survive the procedure must not be associated with
        !! its local variables; pointer dummies left associated with a module
        !! pointer are recorded for the callers.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        integer, intent(in) :: u
        type(fstate_t), intent(in) :: s
        integer :: q, t

        do q = 1, p%nv
            if (.not. p%vars(q)%is_ptr .or. p%vars(q)%ambiguous) cycle
            t = s%pt(q)
            if (t <= 0) cycle
            if (outlived_by(p, q, t)) then
                if (s%al(q) == AL_A .and. s%pdg(q) == PT_VALID) then
                    call report(c, p, SAFETY_LIFETIME_DEFINITE, c%units(u)%node, &
                        'pointer '//strip_at(p%vars(q)%name)//' is left associated &
                        &with '//p%vars(t)%name//', which ceases to exist when '// &
                        c%units(u)%name//' returns')
                else if (iand(s%al(q), AL_A) /= 0) then
                    call report(c, p, SAFETY_LIFETIME_MAYBE, c%units(u)%node, &
                        'pointer '//strip_at(p%vars(q)%name)//' may be left &
                        &associated with '//p%vars(t)%name//', which ceases to &
                        &exist when '//c%units(u)%name//' returns')
                end if
            else if (p%vars(t)%kind == VK_DUMMY .and. p%vars(q)%kind == VK_GLOBAL &
                .and. p%report) then
                call proc_add_fact(p%summary%stores, p%summary%nstores, &
                    'arg:'//itoa(p%vars(t)%arg_pos), 0, p%vars(q)%key)
            end if
        end do
    end subroutine escape_checks

    subroutine add_exit(p, s)
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(in) :: s
        type(fstate_t), allocatable :: grown(:)

        if (.not. s%live) return
        if (p%nexit == size(p%exits)) then
            allocate (grown(2*size(p%exits)))
            grown(1:p%nexit) = p%exits(1:p%nexit)
            call move_alloc(grown, p%exits)
        end if
        p%nexit = p%nexit + 1
        p%exits(p%nexit) = s
    end subroutine add_exit

    subroutine choose_status(p)
        !! A scalar integer or logical dummy that is constant on every exit
        !! and whose value separates the exits that allocate or define the
        !! outputs from those that do not reports success or failure. The
        !! effects that depend on it go to the summary as cond records.
        type(proc_ctx_t), intent(inout) :: p
        integer :: v, e, best_v, best_c, best_score, score, candidate
        logical :: constant

        best_score = 0
        best_v = 0
        best_c = 0
        if (p%nexit < 2 .or. .not. p%sound) return
        do e = 1, p%nexit
            call state_ensure(p%exits(e), p%vars, p%nv)
        end do
        do v = 1, p%nv
            associate (var => p%vars(v))
                if (var%kind /= VK_DUMMY .or. var%rank /= 0) cycle
                if (.not. (var%is_int .or. var%is_bool)) cycle
                if (var%intent /= 'out' .and. var%intent /= 'inout') cycle
                if (var%ambiguous) cycle
            end associate
            constant = .true.
            do e = 1, p%nexit
                if (p%exits(e)%lo(v) /= p%exits(e)%hi(v) .or. &
                    p%exits(e)%lo(v) == NEG .or. p%exits(e)%hi(v) == POS) &
                    constant = .false.
            end do
            if (.not. constant) cycle
            do e = 1, p%nexit
                candidate = p%exits(e)%lo(v)
                score = status_score(p, v, candidate)
                if (score > best_score) then
                    best_score = score
                    best_v = v
                    best_c = candidate
                end if
            end do
        end do
        if (best_v == 0) return
        p%summary%status_arg = p%vars(best_v)%arg_pos
        p%summary%status_value = best_c
        call status_conditions(p, best_v, best_c)
    end subroutine choose_status

    integer function status_score(p, w, value) result(score)
        !! Number of outputs that are complete when w == value and incomplete
        !! otherwise.
        type(proc_ctx_t), intent(in) :: p
        integer, intent(in) :: w, value
        integer :: x, al_in, al_out, df_in, df_out

        score = 0
        do x = 1, p%nv
            if (.not. is_output(p%vars(x))) cycle
            call outcome_bits(p, w, value, x, al_in, al_out, df_in, df_out)
            if (.not. p%vars(x)%is_alloc) then
                al_in = 0
                al_out = 0
            end if
            if ((al_in == AL_A .and. iand(al_out, AL_U) /= 0) .or. &
                (df_in == DF_D .and. iand(df_out, DF_U) /= 0)) score = score + 1
        end do
    end function status_score

    logical function is_output(var)
        type(var_t), intent(in) :: var

        is_output = .false.
        if (var%ambiguous) return
        if (var%kind == VK_GLOBAL .and. var%is_alloc) is_output = .true.
        if (var%kind == VK_DUMMY .and. (var%is_alloc .or. (var%track_def .and. &
            var%intent == 'out'))) is_output = .true.
    end function is_output

    subroutine outcome_bits(p, w, value, x, al_in, al_out, df_in, df_out)
        type(proc_ctx_t), intent(in) :: p
        integer, intent(in) :: w, value, x
        integer, intent(out) :: al_in, al_out, df_in, df_out
        integer :: e

        al_in = 0
        al_out = 0
        df_in = 0
        df_out = 0
        do e = 1, p%nexit
            if (p%exits(e)%lo(w) == value) then
                al_in = ior(al_in, p%exits(e)%al(x))
                df_in = ior(df_in, p%exits(e)%df(x))
            else
                al_out = ior(al_out, p%exits(e)%al(x))
                df_out = ior(df_out, p%exits(e)%df(x))
            end if
        end do
    end subroutine outcome_bits

    subroutine status_conditions(p, w, value)
        type(proc_ctx_t), intent(inout) :: p
        integer, intent(in) :: w, value
        integer :: x, al_in, al_out, df_in, df_out

        do x = 1, p%nv
            if (.not. is_output(p%vars(x))) cycle
            call outcome_bits(p, w, value, x, al_in, al_out, df_in, df_out)
            if (p%vars(x)%is_alloc .and. iand(ior(al_in, al_out), AL_T) /= 0) cycle
            if (.not. p%vars(x)%is_alloc) then
                al_in = 0
                al_out = 0
            end if
            if (.not. (p%vars(x)%track_def .and. p%vars(x)%kind == VK_DUMMY)) then
                df_in = 0
                df_out = 0
            end if
            if (al_in == al_out .and. df_in == df_out) cycle
            call proc_add_fact(p%summary%cond, p%summary%ncond, &
                summary_key(p%vars(x)), al_in)
            p%summary%cond(p%summary%ncond)%out_bits = al_out
            p%summary%cond(p%summary%ncond)%in_df = df_in
            p%summary%cond(p%summary%ncond)%out_df = df_out
        end do
    end subroutine status_conditions

    logical function defined_on_success(p, x)
        !! Output x is defined on every exit that reports success.
        type(proc_ctx_t), intent(in) :: p
        integer, intent(in) :: x
        integer :: k

        defined_on_success = .false.
        if (p%summary%status_arg == 0) return
        do k = 1, p%summary%ncond
            if (p%summary%cond(k)%key /= summary_key(p%vars(x))) cycle
            defined_on_success = p%summary%cond(k)%in_df == DF_D
        end do
    end function defined_on_success

    subroutine exit_checks(c, p, u, s)
        !! At the exit of the procedure: function results and intent(out)
        !! dummies must be defined, and every error status must have been read.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        integer, intent(in) :: u
        type(fstate_t), intent(inout) :: s
        integer :: v

        if (.not. s%live .or. .not. p%sound) return
        call state_ensure(s, p%vars, p%nv)
        call escape_checks(c, p, u, s)
        call check_ensures(c, p, u, s)
        do v = 1, p%nv
            associate (var => p%vars(v))
                if (var%ambiguous) cycle
                if (var%track_def .and. (var%kind == VK_RESULT .or. &
                    (var%kind == VK_DUMMY .and. var%intent == 'out'))) then
                    if (s%df(v) == DF_U .and. var%kind == VK_DUMMY) then
                        ! Nothing fails until the caller reads the actual, and
                        ! the summary reports that read. An unreferenced dummy
                        ! is unused workspace.
                        if (var%access /= 0) call report(c, p, SAFETY_UNDEF_MAYBE, &
                            c%units(u)%node, 'intent(out) '//var%name//' of '// &
                            c%units(u)%name//' is never defined')
                    else if (s%df(v) == DF_U) then
                        call report(c, p, SAFETY_UNDEF_DEFINITE, c%units(u)%node, &
                            trim(kind_word(var))//' '//var%name//' of '// &
                            c%units(u)%name//' is never defined')
                    else if (iand(s%df(v), DF_U) /= 0 .and. .not. (var%kind == &
                        VK_DUMMY .and. (has_status_dummy(p) .or. &
                        defined_on_success(p, v)))) then
                        ! Outputs may stay undefined on paths that report an
                        ! error through a status dummy.
                        call report(c, p, SAFETY_UNDEF_MAYBE, c%units(u)%node, &
                            trim(kind_word(var))//' '//var%name//' of '// &
                            c%units(u)%name//' is not defined on every path')
                    end if
                end if
                if (pending(s, v) .and. var%kind == VK_LOCAL) then
                    if (s%pend(v) > 0) then
                        call diag_at_line(c, p, SAFETY_STATUS_DEFINITE, s%pend(v), &
                            'error status '//var%name//' is never checked')
                    else
                        call diag_at_line(c, p, SAFETY_STATUS_MAYBE, -s%pend(v), &
                            'error status '//var%name// &
                            ' is not checked on every path')
                    end if
                end if
            end associate
        end do
    end subroutine exit_checks

    logical function must_listed(q, name)
        type(sum_proc_t), intent(in) :: q
        character(len=*), intent(in) :: name

        must_listed = .false.
        if (.not. allocated(q%must_use)) return
        must_listed = any(q%must_use(1:q%nmust) == name)
    end function must_listed

    logical function has_status_dummy(p)
        type(proc_ctx_t), intent(in) :: p
        integer :: v

        has_status_dummy = .false.
        do v = 1, p%nv
            if (p%vars(v)%kind == VK_DUMMY .and. p%vars(v)%intent /= 'in' .and. &
                (is_status_name(p%vars(v)%name) .or. &
                must_listed(p%summary, p%vars(v)%name))) &
                has_status_dummy = .true.
        end do
    end function has_status_dummy

    function kind_word(var) result(word)
        type(var_t), intent(in) :: var
        character(len=16) :: word

        if (var%kind == VK_RESULT) then
            word = 'result'
        else
            word = 'intent(out)'
        end if
    end function kind_word

    subroutine diag_at_line(c, p, code, line, message)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(in) :: p
        integer, intent(in) :: code, line
        character(len=*), intent(in) :: message

        if (.not. p%report) return
        call diag_add(c%diags, c%ndiag, code, line, 1, message)
    end subroutine diag_at_line

    subroutine finish_summary(c, p, u, s)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        integer, intent(in) :: u
        type(fstate_t), intent(inout) :: s
        type(sum_arg_t) :: a
        integer :: v, bits, k

        associate (q => p%summary)
            q%name = c%units(u)%name
            q%kind = 'subroutine'
            if (c%units(u)%is_function) q%kind = 'function'
            q%is_public = c%units(u)%is_public
            q%sound = p%sound
            q%returns = s%live .or. .not. p%sound
            if (.not. allocated(q%result_name)) q%result_name = ''
            if (.not. allocated(q%result_type)) q%result_type = ''
            if (.not. allocated(q%unsafe_kinds)) q%unsafe_kinds = ''
            call state_ensure(s, p%vars, p%nv)
            do k = 1, p%nv
                do v = 1, p%nv
                    if (p%vars(v)%kind == VK_DUMMY .and. p%vars(v)%arg_pos == k) exit
                end do
                if (v > p%nv) cycle
                a = sum_arg_t()
                a%name = p%vars(v)%name
                a%type_name = p%vars(v)%type_name
                a%rank = p%vars(v)%rank
                a%intent = p%vars(v)%intent
                a%is_alloc = p%vars(v)%is_alloc
                a%is_optional = p%vars(v)%is_optional
                a%is_value = p%vars(v)%is_value
                a%is_ptr = p%vars(v)%is_ptr
                a%is_target = p%vars(v)%is_target
                a%access = p%vars(v)%access
                a%must = iand(p%vars(v)%must, a%access)
                if (.not. p%sound .or. p%vars(v)%ambiguous) a%access = ior(ACC_R, ACC_W)
                if (.not. p%sound .or. p%vars(v)%ambiguous) a%must = 0
                ! The standard forbids defining an intent(in) or VALUE dummy
                ! through any path; a VALUE dummy is a copy anyway.
                if (a%intent == 'in' .or. a%is_value) a%access = iand(a%access, ACC_R)
                a%reads_entry = p%vars(v)%reads_entry .or. .not. p%sound .or. &
                    p%vars(v)%ambiguous .or. .not. p%vars(v)%track_def
                a%undefined = a%intent == 'out' .and. p%vars(v)%track_def .and. &
                    p%sound .and. s%live .and. .not. p%vars(v)%ambiguous
                if (a%undefined) a%undefined = s%df(v) == DF_U
                ! Every return leaves the logical dummy true.
                a%asserts = p%vars(v)%is_bool .and. p%sound .and. s%live .and. &
                    (a%intent == 'in' .or. a%is_value) .and. .not. p%vars(v)%ambiguous
                if (a%asserts) a%asserts = s%lo(v) == 1
                call proc_add_arg(q, a)
            end do
            do v = 1, p%nv
                associate (var => p%vars(v))
                    if (var%kind == VK_RESULT) then
                        q%result_name = var%name
                        q%result_type = var%type_name
                        q%result_rank = var%rank
                    end if
                    if (.not. (var%kind == VK_GLOBAL .or. var%kind == VK_HOST .or. &
                        (var%kind == VK_DUMMY .and. stateful(var)))) cycle
                    if (.not. stateful(var) .and. var%access == 0) cycle
                    if (var%ambiguous) var%access = ior(ACC_R, ACC_W)
                    if (stateful(var)) then
                        bits = AL_E
                        if (s%live) bits = s%al(v)
                        if (.not. p%sound .and. iand(var%access, ACC_W) /= 0) bits = AL_T
                        if (var%ambiguous) bits = AL_T
                        if (bits /= AL_E) call proc_add_fact(q%effects, q%neff, &
                            summary_key(var), bits)
                    end if
                    if (var%is_param) var%access = iand(var%access, ACC_R)
                    if (var%kind /= VK_DUMMY .and. var%access /= 0) &
                        call proc_add_fact(q%access, q%nacc, var%key, var%access, &
                            merge=.true.)
                end associate
            end do
            ! A call that may change any module variable: so may this one.
            if (s%havoc .or. .not. p%sound) call proc_add_fact(q%effects, q%neff, &
                '*', AL_T)
        end associate
    end subroutine finish_summary

    function summary_key(var) result(key)
        type(var_t), intent(in) :: var
        character(len=:), allocatable :: key

        if (var%kind == VK_DUMMY) then
            key = 'arg:'//itoa(var%arg_pos)
        else
            key = var%key
        end if
    end function summary_key

    subroutine library_root_check(c)
        !! Public module procedures as roots: a requirement that a module
        !! allocatable is allocated on entry fails when nothing allocated it.
        type(file_ctx_t), intent(inout) :: c
        integer :: i, j, k, bits

        do i = 1, c%nown
            j = summary_find_module(c%set, trim(c%own(i)))
            if (j == 0) cycle
            do k = 1, c%set%mods(j)%nproc
                associate (q => c%set%mods(j)%procs(k))
                    if (.not. q%is_public) cycle
                    do bits = 1, q%nreq
                        if (index(q%requires(bits)%key, 'arg:') == 1) cycle
                        if (iand(q%requires(bits)%bits, AL_E) == 0) cycle
                        call diag_add(c%diags, c%ndiag, merge(SAFETY_ALLOC_DEFINITE, &
                            SAFETY_ALLOC_MAYBE, q%requires(bits)%bits == AL_E .and. &
                            q%requires(bits)%every_path), &
                            line_of_loc(q%requires(bits)%loc), 1, &
                            trim(key_name(q%requires(bits)%key))// &
                            ' is used by public '//q%name// &
                            ' before any call allocates it (library root)')
                    end do
                end associate
            end do
        end do
    end subroutine library_root_check

    integer function line_of_loc(loc)
        character(len=*), intent(in) :: loc
        integer :: k, ios

        line_of_loc = 0
        k = index(loc, ':', back=.true.)
        if (k == 0) return
        read (loc(k + 1:), *, iostat=ios) line_of_loc
        if (ios /= 0) line_of_loc = 0
    end function line_of_loc

    pure function key_name(key) result(name)
        character(len=*), intent(in) :: key
        character(len=:), allocatable :: name
        integer :: k

        k = index(key, '::', back=.true.)
        name = key(k + 2:)
        if (k == 0) name = key
    end function key_name

    ! ------------------------------------------------------------------
    ! Variables and scopes
    ! ------------------------------------------------------------------

    recursive subroutine build_vars(c, p, u, body)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        integer, intent(in) :: u
        integer, allocatable, intent(out) :: body(:)
        integer, allocatable :: params(:)
        character(len=:), allocatable :: result_name, result_type, prefix
        character(len=64), allocatable :: header(:)
        integer :: k, h, imod
        logical :: all_save

        allocate (params(0))
        result_name = ''
        result_type = 'unknown'
        select type (n => c%arena%entries(c%units(u)%node)%node)
        type is (program_node)
            if (allocated(n%body_indices)) body = n%body_indices
        type is (subroutine_def_node)
            if (allocated(n%body_indices)) body = n%body_indices
            if (allocated(n%param_indices)) params = n%param_indices
        type is (function_def_node)
            if (allocated(n%body_indices)) body = n%body_indices
            if (allocated(n%param_indices)) params = n%param_indices
            result_name = lower(n%name)
            if (allocated(n%return_type)) then
                if (len_trim(n%return_type) > 0) result_type = lower(trim(n%return_type))
            end if
            if (allocated(n%result_variable)) then
                if (len_trim(n%result_variable) > 0) &
                    result_name = lower(trim(n%result_variable))
            end if
        class default
            continue
        end select
        if (.not. allocated(body)) allocate (body(0))
        prefix = '@'//c%units(u)%name//'::'

        ! Module variables of the enclosing module and of every used module.
        if (len(c%units(u)%module_name) > 0) then
            imod = summary_find_module(c%set, c%units(u)%module_name)
            if (imod > 0) then
                call import_module_all(c, p, imod, .true., 0)
                do k = 1, c%set%mods(imod)%nuse
                    call import_module_all(c, p, summary_find_module(c%set, &
                        trim(c%set%mods(imod)%uses(k))), .false., 1)
                end do
            end if
        end if
        ! Host-associated variables of the enclosing procedures.
        h = c%units(u)%host
        do while (h > 0)
            call host_vars(c, p, h)
            call use_statements(c, p, host_body(c, h))
            h = c%units(h)%host
        end do
        call use_statements(c, p, body)

        all_save = has_bare_save(c, body)
        header = header_dummies(c, u)
        if (size(header) > size(params)) then
            ! The parser drops dummies with keyword names; the header text
            ! keeps them.
            do k = 1, size(header)
                call add_named_dummy(p, trim(header(k)), k, prefix)
            end do
        else
            do k = 1, size(params)
                call add_dummy(c, p, params(k), k, prefix)
            end do
        end if
        call local_decls(c, p, body, prefix, result_name, all_save, .true.)
        if (len(result_name) > 0) then
            k = lookup(p, result_name)
            if (k == 0) then
                call add_var(p, result_name, prefix//result_name, VK_RESULT, k)
                p%vars(k)%type_name = result_type
                p%vars(k)%is_int = index(result_type, 'integer') == 1
                p%vars(k)%is_default_int = result_type == 'integer'
            end if
            p%vars(k)%kind = VK_RESULT
            p%vars(k)%init_df = DF_U
            p%vars(k)%track_def = is_intrinsic_type(p%vars(k)%type_name) .and. &
                .not. p%vars(k)%is_alloc .and. .not. p%vars(k)%is_ptr
            if (.not. p%vars(k)%track_def) p%vars(k)%init_df = DF_D
            if (p%vars(k)%is_alloc) p%vars(k)%init_al = AL_U
        end if
        call exclusions(c, p, body)
        call component_vars(c, p)
        call untrack_dropped_lines(c, p, body)
        call proc_directives(c, p, body)
        do k = 1, p%nv
            if (p%root .and. p%vars(k)%kind == VK_GLOBAL .and. stateful(p%vars(k))) &
                p%vars(k)%init_al = AL_U
        end do
    end subroutine build_vars

    function host_body(c, h) result(body)
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: h
        integer, allocatable :: body(:)

        allocate (body(0))
        select type (n => c%arena%entries(c%units(h)%node)%node)
        type is (program_node)
            if (allocated(n%body_indices)) body = n%body_indices
        type is (subroutine_def_node)
            if (allocated(n%body_indices)) body = n%body_indices
        type is (function_def_node)
            if (allocated(n%body_indices)) body = n%body_indices
        class default
            continue
        end select
    end function host_body

    recursive subroutine host_vars(c, p, h)
        !! Declarations of host procedure h become host variables keyed by the
        !! host, with unknown entry state.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        integer, intent(in) :: h
        type(proc_ctx_t) :: hp
        integer, allocatable :: body(:)
        integer :: k, v

        allocate (hp%vars(32), hp%scope(4), hp%loops(1))
        hp%unit = h
        body = host_body(c, h)
        select type (n => c%arena%entries(c%units(h)%node)%node)
        type is (subroutine_def_node)
            if (allocated(n%param_indices)) then
                do k = 1, size(n%param_indices)
                    call add_dummy(c, hp, n%param_indices(k), k, &
                        '@'//c%units(h)%name//'::')
                end do
            end if
        type is (function_def_node)
            if (allocated(n%param_indices)) then
                do k = 1, size(n%param_indices)
                    call add_dummy(c, hp, n%param_indices(k), k, &
                        '@'//c%units(h)%name//'::')
                end do
            end if
        class default
            continue
        end select
        call local_decls(c, hp, body, '@'//c%units(h)%name//'::', '', .false., .true.)
        do k = 1, hp%nv
            if (lookup(p, hp%vars(k)%name) /= 0) cycle
            call add_var(p, hp%vars(k)%name, hp%vars(k)%key, VK_HOST, v)
            p%vars(v) = hp%vars(k)
            p%vars(v)%kind = VK_HOST
            p%vars(v)%track_def = .false.
            p%vars(v)%init_df = DF_D
            p%vars(v)%init_al = AL_E
            p%vars(v)%reads = 0
            p%vars(v)%access = 0
            if (.not. p%vars(v)%is_alloc) p%vars(v)%init_al = AL_T
        end do
    end subroutine host_vars

    logical function has_bare_save(c, body)
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: body(:)
        integer :: k
        character(len=:), allocatable :: text

        has_bare_save = .false.
        do k = 1, size(body)
            if (node_line(c, body(k)) < 1) cycle
            if (node_line(c, body(k)) > size(c%lines)) cycle
            if (.not. has(c, body(k))) cycle
            select type (n => c%arena%entries(body(k))%node)
            type is (declaration_node)
                cycle
            class default
                text = trim(adjustl(lower(c%lines(node_line(c, body(k)))%s)))
                if (text == 'save') has_bare_save = .true.
            end select
        end do
    end function has_bare_save

    subroutine add_var(p, name, key, kind, index)
        type(proc_ctx_t), intent(inout) :: p
        character(len=*), intent(in) :: name, key
        integer, intent(in) :: kind
        integer, intent(out) :: index
        type(var_t), allocatable :: grown(:)

        if (p%nv == size(p%vars)) then
            allocate (grown(2*size(p%vars)))
            grown(1:p%nv) = p%vars(1:p%nv)
            call move_alloc(grown, p%vars)
        end if
        p%nv = p%nv + 1
        index = p%nv
        p%vars(index) = var_t()
        p%vars(index)%name = lower(trim(name))
        p%vars(index)%key = lower(trim(key))
        p%vars(index)%kind = kind
        p%vars(index)%type_name = 'unknown'
        p%vars(index)%intent = ''
    end subroutine add_var

    integer function lookup(p, name)
        type(proc_ctx_t), intent(in) :: p
        character(len=*), intent(in) :: name
        integer :: k
        character(len=:), allocatable :: key

        lookup = 0
        key = lower(trim(name))
        do k = p%nv, 1, -1
            if (p%vars(k)%name == key) then
                lookup = k
                return
            end if
        end do
    end function lookup

    integer function lookup_key(p, key)
        type(proc_ctx_t), intent(in) :: p
        character(len=*), intent(in) :: key
        integer :: k

        lookup_key = 0
        do k = 1, p%nv
            if (p%vars(k)%key == key) then
                lookup_key = k
                return
            end if
        end do
    end function lookup_key

    integer function tracked(p, name)
        !! Variable index for a name, or 0 when untracked or ambiguous.
        type(proc_ctx_t), intent(in) :: p
        character(len=*), intent(in) :: name

        tracked = lookup(p, name)
        if (tracked == 0) return
        if (p%vars(tracked)%ambiguous .or. p%vars(tracked)%kind == VK_ASSOC) &
            tracked = 0
    end function tracked

    recursive subroutine import_module_all(c, p, imod, own_module, depth, seen)
        !! Make the variables of summary module imod visible: all of them for
        !! the enclosing module, public ones for a used module. seen marks the
        !! modules already imported, so that each is read once however many
        !! paths of USE statements reach it.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        integer, intent(in) :: imod, depth
        logical, intent(in) :: own_module
        logical, intent(inout), optional :: seen(:)
        logical, allocatable :: mark(:)
        integer :: k

        if (imod < 1) return
        if (.not. present(seen)) then
            allocate (mark(c%set%nmod))
            mark = .false.
            call import_module_all(c, p, imod, own_module, depth, mark)
            return
        end if
        if (seen(imod)) return
        seen(imod) = .true.
        do k = 1, c%set%mods(imod)%nvar
            if (.not. own_module .and. .not. c%set%mods(imod)%vars(k)%is_public) cycle
            call import_var(p, c%set%mods(imod)%name, c%set%mods(imod)%vars(k), &
                c%set%mods(imod)%vars(k)%name)
        end do
        call add_scope(p, '*', c%set%mods(imod)%name, '*')
        do k = 1, c%set%mods(imod)%nuse
            call import_module_all(c, p, summary_find_module(c%set, &
                trim(c%set%mods(imod)%uses(k))), .false., depth + 1, seen)
        end do
    end subroutine import_module_all

    subroutine import_var(p, module_name, sv, local)
        type(proc_ctx_t), intent(inout) :: p
        character(len=*), intent(in) :: module_name, local
        type(sum_var_t), intent(in) :: sv
        integer :: v

        if (lookup_key(p, module_name//'::'//sv%name) > 0 .and. &
            lookup(p, local) > 0) return
        call add_var(p, local, module_name//'::'//sv%name, VK_GLOBAL, v)
        p%vars(v)%type_name = sv%type_name
        p%vars(v)%rank = sv%rank
        p%vars(v)%is_alloc = sv%is_alloc
        p%vars(v)%is_ptr = sv%is_ptr
        p%vars(v)%is_param = sv%is_param
        p%vars(v)%is_threadprivate = sv%is_threadprivate
        p%vars(v)%has_value = sv%has_value
        p%vars(v)%value = sv%value
        p%vars(v)%is_int = index(sv%type_name, 'integer') == 1 .and. sv%rank == 0
        p%vars(v)%is_bool = index(sv%type_name, 'logical') == 1 .and. sv%rank == 0
        p%vars(v)%is_derived = .not. is_intrinsic_type(sv%type_name)
        p%vars(v)%is_default_int = sv%type_name == 'integer'
        p%vars(v)%init_al = AL_T
        if (sv%is_alloc .or. sv%is_ptr) p%vars(v)%init_al = AL_E
        p%vars(v)%init_df = DF_D
    end subroutine import_var

    subroutine add_scope(p, local, module_name, remote)
        type(proc_ctx_t), intent(inout) :: p
        character(len=*), intent(in) :: local, module_name, remote
        type(scope_t), allocatable :: grown(:)

        if (p%nscope == size(p%scope)) then
            allocate (grown(2*size(p%scope)))
            grown(1:p%nscope) = p%scope(1:p%nscope)
            call move_alloc(grown, p%scope)
        end if
        p%nscope = p%nscope + 1
        p%scope(p%nscope)%local = lower(trim(local))
        p%scope(p%nscope)%module_name = lower(trim(module_name))
        p%scope(p%nscope)%remote = lower(trim(remote))
    end subroutine add_scope

    subroutine use_statements(c, p, body)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        integer, intent(in) :: body(:)
        integer :: k, j, imod, v
        character(len=:), allocatable :: local, remote

        do k = 1, size(body)
            if (.not. has(c, body(k))) cycle
            select type (n => c%arena%entries(body(k))%node)
            type is (use_statement_node)
                if (.not. allocated(n%module_name)) cycle
                imod = summary_find_module(c%set, lower(n%module_name))
                if (imod == 0) then
                    ! A module without summary may provide any procedure.
                    call unknown_module_scope(p, n)
                    cycle
                end if
                if (.not. n%has_only) then
                    call import_module_all(c, p, imod, .false., 0)
                    call use_renames(c, p, n, imod)
                    cycle
                end if
                if (allocated(n%only_list)) then
                    do j = 1, size(n%only_list)
                        local = lower(trim(n%only_list(j)%s))
                        remote = local
                        call rename_of(n, local, remote)
                        call add_scope(p, local, c%set%mods(imod)%name, remote)
                        do v = 1, c%set%mods(imod)%nvar
                            if (c%set%mods(imod)%vars(v)%name == remote) &
                                call import_var(p, c%set%mods(imod)%name, &
                                c%set%mods(imod)%vars(v), local)
                        end do
                    end do
                end if
            class default
                continue
            end select
        end do
    end subroutine use_statements

    subroutine unknown_module_scope(p, n)
        !! Names a module without summary provides are marked with a module
        !! name starting with '?', so calls through them stay open.
        type(proc_ctx_t), intent(inout) :: p
        type(use_statement_node), intent(in) :: n
        integer :: j
        character(len=:), allocatable :: local

        if (.not. n%has_only .or. .not. allocated(n%only_list)) then
            call add_scope(p, '*', '?'//lower(n%module_name), '*')
            return
        end if
        do j = 1, size(n%only_list)
            local = lower(trim(n%only_list(j)%s))
            if (index(local, '=>') > 0) local = trim(local(1:index(local, '=>') - 1))
            call add_scope(p, local, '?'//lower(n%module_name), local)
        end do
    end subroutine unknown_module_scope

    logical function from_unknown_module(p, name)
        type(proc_ctx_t), intent(in) :: p
        character(len=*), intent(in) :: name
        integer :: k

        from_unknown_module = .false.
        do k = 1, p%nscope
            if (index(p%scope(k)%module_name, '?') /= 1) cycle
            if (p%scope(k)%local == '*' .or. p%scope(k)%local == name) then
                from_unknown_module = .true.
                return
            end if
        end do
    end function from_unknown_module

    subroutine rename_of(n, local, remote)
        type(use_statement_node), intent(in) :: n
        character(len=*), intent(in) :: local
        character(len=:), allocatable, intent(inout) :: remote
        integer :: j

        if (.not. allocated(n%rename_list)) return
        do j = 1, size(n%rename_list) - 1, 2
            if (lower(trim(n%rename_list(j)%s)) == local) &
                remote = lower(trim(n%rename_list(j + 1)%s))
        end do
        ! An only-list entry `a => b` may be stored as the text itself.
        j = index(local, '=>')
        if (j > 0) remote = trim(adjustl(local(j + 2:)))
    end subroutine rename_of

    subroutine use_renames(c, p, n, imod)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(use_statement_node), intent(in) :: n
        integer, intent(in) :: imod
        integer :: j, v

        if (.not. allocated(n%rename_list)) return
        do j = 1, size(n%rename_list) - 1, 2
            call add_scope(p, lower(n%rename_list(j)%s), c%set%mods(imod)%name, &
                lower(n%rename_list(j + 1)%s))
            do v = 1, c%set%mods(imod)%nvar
                if (c%set%mods(imod)%vars(v)%name == lower(n%rename_list(j + 1)%s)) &
                    call import_var(p, c%set%mods(imod)%name, &
                    c%set%mods(imod)%vars(v), lower(n%rename_list(j)%s))
            end do
        end do
    end subroutine use_renames

    subroutine add_dummy(c, p, node, position, prefix)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        integer, intent(in) :: node, position
        character(len=*), intent(in) :: prefix
        integer :: v
        character(len=:), allocatable :: name

        name = ''
        if (.not. has(c, node)) return
        select type (n => c%arena%entries(node)%node)
        type is (parameter_declaration_node)
            if (allocated(n%name)) name = lower(n%name)
            if (n%is_alternate_return) then
                p%sound = .false.
                return
            end if
        type is (identifier_node)
            name = lower(n%name)
        type is (declaration_node)
            if (allocated(n%var_name)) name = lower(n%var_name)
        class default
            continue
        end select
        if (len(name) == 0 .or. name == '*') return
        call add_var(p, name, prefix//name, VK_DUMMY, v)
        p%vars(v)%arg_pos = position
        p%vars(v)%init_al = AL_E
        p%vars(v)%init_df = DF_E
    end subroutine add_dummy

    function header_dummies(c, u) result(names)
        !! Dummy names from the source text of the procedure header.
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: u
        character(len=64), allocatable :: names(:)
        character(len=:), allocatable :: text, list
        integer :: l, a, b, k

        allocate (names(0))
        l = c%units(u)%first_line
        if (l < 1 .or. l > size(c%lines)) return
        text = ''
        do while (l <= size(c%lines))
            list = strip_comment(c%lines(l)%s)
            k = len_trim(list)
            if (k > 0) then
                if (list(k:k) == '&') then
                    text = text//list(1:k - 1)
                    l = l + 1
                    cycle
                end if
            end if
            text = text//list
            exit
        end do
        text = lower(text)
        a = index(text, 'subroutine '//c%units(u)%name)
        if (a == 0) a = index(text, 'function '//c%units(u)%name)
        if (a == 0) return
        text = text(a:)
        a = index(text, '(')
        if (a == 0) return
        b = index(text(a:), ')')
        if (b == 0) return
        list = text(a + 1:a + b - 2)
        do while (len_trim(list) > 0)
            k = index(list, ',')
            if (k == 0) k = len(list) + 1
            names = [character(len=64) :: names, adjustl(list(1:k - 1))]
            if (k > len(list)) exit
            list = list(k + 1:)
        end do
        do k = 1, size(names)
            l = index(names(k), '&')
            if (l > 0) names(k) = adjustl(names(k)(l + 1:))
        end do
    end function header_dummies

    pure function strip_comment(line) result(out)
        character(len=*), intent(in) :: line
        character(len=:), allocatable :: out
        integer :: k
        character(len=1) :: quote

        quote = ' '
        do k = 1, len(line)
            if (quote /= ' ') then
                if (line(k:k) == quote) quote = ' '
            else if (line(k:k) == '"' .or. line(k:k) == "'") then
                quote = line(k:k)
            else if (line(k:k) == '!') then
                out = line(1:k - 1)
                return
            end if
        end do
        out = line
    end function strip_comment

    subroutine add_named_dummy(p, name, position, prefix)
        type(proc_ctx_t), intent(inout) :: p
        character(len=*), intent(in) :: name, prefix
        integer, intent(in) :: position
        integer :: v

        if (len_trim(name) == 0 .or. name == '*') then
            p%sound = .false.
            return
        end if
        call add_var(p, name, prefix//name, VK_DUMMY, v)
        p%vars(v)%arg_pos = position
        p%vars(v)%init_al = AL_E
        p%vars(v)%init_df = DF_E
    end subroutine add_named_dummy

    subroutine untrack_dropped_lines(c, p, body)
        !! A variable named in the source text of a statement but absent from
        !! the AST nodes of that line was dropped by the parser; such
        !! variables are not tracked.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        integer, intent(in) :: body(:)
        integer :: first, last, k, l, v, start
        character(len=:), allocatable :: text
        logical :: continued

        if (size(body) == 0 .or. size(c%lines) == 0) return
        first = c%units(p%unit)%first_line
        last = size(c%lines)
        do k = 1, c%nunit
            if (k == p%unit .or. c%units(k)%host == p%unit) cycle
            if (c%units(k)%first_line > first) last = min(last, &
                c%units(k)%first_line - 1)
        end do
        if (first < 1 .or. last <= first) return
        start = first
        continued = .false.
        do l = first + 1, last
            ! Names on continuation lines belong to the line that starts the
            ! statement.
            if (.not. continued) start = l
            text = strip_comment(c%lines(l)%s)
            if (len_trim(text) > 0) continued = text(len_trim(text):len_trim(text)) == '&'
            ! Text from an include file or behind a preprocessor condition is
            ! not in this AST as it will be compiled.
            text = adjustl(lower(c%lines(l)%s))
            if (index(text, '#') == 1 .or. index(text, 'include ') == 1 .or. &
                index(text, "include'") == 1 .or. index(text, 'include"') == 1) then
                p%sound = .false.
                return
            end if
            text = ' '//code_words(c%lines(l)%s)//' '
            if (len_trim(text) == 0) cycle
            if (index(text, ' end ') == 1 .or. index(text, ' contains ') == 1 .or. &
                index(text, ' procedure ') == 1 .or. index(text, ' module ') == 1 &
                .or. index(text, ' format ') == 1) cycle
            do v = 1, p%nv
                if (p%vars(v)%ambiguous .or. p%vars(v)%is_param) cycle
                if (p%vars(v)%kind == VK_GLOBAL) cycle
                if (index(text, ' '//p%vars(v)%name//' ') == 0) cycle
                if (index(c%line_names(l)%s, ' '//p%vars(v)%name//' ') > 0) cycle
                if (index(c%line_names(start)%s, ' '//p%vars(v)%name//' ') > 0) cycle
                p%vars(v)%ambiguous = .true.
            end do
        end do
    end subroutine untrack_dropped_lines

    function code_words(line) result(words)
        !! Lower-case names of a source line, without comments and strings,
        !! separated by single blanks.
        character(len=*), intent(in) :: line
        character(len=:), allocatable :: words
        character(len=1) :: quote, ch
        integer :: k
        logical :: in_word

        words = ''
        quote = ' '
        in_word = .false.
        do k = 1, len(line)
            ch = line(k:k)
            if (quote /= ' ') then
                if (ch == quote) quote = ' '
                cycle
            end if
            if (ch == '"' .or. ch == "'") then
                quote = ch
                in_word = .false.
                cycle
            end if
            if (ch == '!') exit
            if (ch >= 'A' .and. ch <= 'Z') ch = achar(iachar(ch) + 32)
            if (is_name_char(ch) .and. .not. (.not. in_word .and. &
                (ch >= '0' .and. ch <= '9'))) then
                if (.not. in_word .and. len(words) > 0) words = words//' '
                words = words//ch
                in_word = .true.
            else if (is_name_char(ch) .and. in_word) then
                words = words//ch
            else
                in_word = .false.
            end if
        end do
    end function code_words

    subroutine build_line_names(c)
        !! Names each source line contributes to the AST.
        type(file_ctx_t), intent(inout) :: c
        integer :: k, l, j

        allocate (c%line_names(size(c%lines)))
        do l = 1, size(c%lines)
            c%line_names(l)%s = ' '
        end do
        do k = 1, c%arena%entry_count
            l = node_line(c, k)
            if (l < 1 .or. l > size(c%lines)) cycle
            select type (n => c%arena%entries(k)%node)
            type is (identifier_node)
                if (allocated(n%name)) call add_name(l, n%name)
            type is (call_or_subscript_node)
                if (allocated(n%name)) call add_name(l, n%name)
            type is (subroutine_call_node)
                if (allocated(n%name)) call add_name(l, n%name)
            type is (do_loop_node)
                if (allocated(n%var_name)) call add_name(l, n%var_name)
            type is (io_implied_do_node)
                if (allocated(n%var_name)) call add_name(l, n%var_name)
            type is (declaration_node)
                if (allocated(n%var_name)) call add_name(l, n%var_name)
                if (allocated(n%var_names)) then
                    do j = 1, size(n%var_names)
                        call add_name(l, n%var_names(j))
                    end do
                end if
            type is (parameter_declaration_node)
                if (allocated(n%name)) call add_name(l, n%name)
            type is (associate_node)
                if (allocated(n%associations)) then
                    do j = 1, size(n%associations)
                        call add_name(l, n%associations(j)%name)
                    end do
                end if
            type is (forall_node)
                if (allocated(n%index_names)) then
                    do j = 1, size(n%index_names)
                        call add_name(l, n%index_names(j))
                    end do
                end if
            type is (namelist_statement_node)
                if (allocated(n%variable_names)) then
                    do j = 1, size(n%variable_names)
                        call add_name(l, n%variable_names(j)%s)
                    end do
                end if
            type is (common_block_node)
                if (allocated(n%member_names)) then
                    do j = 1, size(n%member_names)
                        call add_name(l, n%member_names(j)%s)
                    end do
                end if
            type is (write_statement_node)
                if (allocated(n%unit_spec)) call add_name(l, n%unit_spec)
            type is (read_statement_node)
                if (allocated(n%unit_spec)) call add_name(l, n%unit_spec)
            class default
                continue
            end select
        end do
    contains
        subroutine add_name(line, name)
            integer, intent(in) :: line
            character(len=*), intent(in) :: name

            if (len_trim(name) == 0) return
            c%line_names(line)%s = c%line_names(line)%s//lower(trim(name))//' '
        end subroutine add_name
    end subroutine build_line_names

    pure logical function names_word(text, word)
        character(len=*), intent(in) :: text, word
        integer :: k, at
        character(len=1) :: before, after

        names_word = .false.
        k = 1
        do
            at = index(text(k:), word)
            if (at == 0) return
            at = k + at - 1
            before = ' '
            after = ' '
            if (at > 1) before = text(at - 1:at - 1)
            if (at + len(word) <= len(text)) after = text(at + len(word):at + len(word))
            if (.not. is_name_char(before) .and. .not. is_name_char(after)) then
                names_word = .true.
                return
            end if
            k = at + 1
        end do
    end function names_word

    pure logical function is_name_char(ch)
        character(len=1), intent(in) :: ch

        is_name_char = (ch >= 'a' .and. ch <= 'z') .or. (ch >= '0' .and. ch <= '9') &
            .or. ch == '_'
    end function is_name_char

    recursive subroutine local_decls(c, p, body, prefix, result_name, all_save, top)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        integer, intent(in) :: body(:)
        character(len=*), intent(in) :: prefix, result_name
        logical, intent(in) :: all_save, top
        integer :: k, j, v
        character(len=:), allocatable :: names(:)

        do k = 1, size(body)
            if (.not. has(c, body(k))) cycle
            select type (n => c%arena%entries(body(k))%node)
            type is (declaration_node)
                call decl_names(n, names)
                do j = 1, size(names)
                    v = lookup(p, names(j))
                    if (v > 0) then
                        if (p%vars(v)%kind == VK_DUMMY .or. &
                            (top .and. p%vars(v)%kind /= VK_LOCAL)) then
                            ! Declaration of a dummy or a shadowing local.
                            if (p%vars(v)%kind /= VK_DUMMY) then
                                call add_var(p, names(j), prefix//lower(names(j)), &
                                    VK_LOCAL, v)
                            end if
                        else if (.not. top) then
                            p%vars(v)%ambiguous = .true.
                            cycle
                        end if
                    else
                        call add_var(p, names(j), prefix//lower(names(j)), VK_LOCAL, v)
                    end if
                    call apply_decl(c, p, v, n, all_save)
                    if (.not. top) p%vars(v)%block_line = n%line
                    if (lower(trim(names(j))) == result_name) p%vars(v)%kind = VK_RESULT
                end do
            type is (block_construct_node)
                if (allocated(n%body_indices)) call local_decls(c, p, n%body_indices, &
                    prefix, result_name, all_save, .false.)
            class default
                ! BLOCKs nested in loops and other constructs.
                call nested_blocks(body(k))
            end select
        end do
    contains
        recursive subroutine nested_blocks(i)
            integer, intent(in) :: i
            integer :: j2

            if (.not. allocated(c%arena%entries(i)%child_indices)) return
            do j2 = 1, min(c%arena%entries(i)%child_count, &
                size(c%arena%entries(i)%child_indices))
                if (.not. has(c, c%arena%entries(i)%child_indices(j2))) cycle
                select type (m => c%arena%entries(c%arena%entries(i)%child_indices(j2))%node)
                type is (block_construct_node)
                    if (allocated(m%body_indices)) call local_decls(c, p, m%body_indices, &
                        prefix, result_name, all_save, .false.)
                type is (declaration_node)
                    continue
                class default
                    call nested_blocks(c%arena%entries(i)%child_indices(j2))
                end select
            end do
        end subroutine nested_blocks
    end subroutine local_decls

    subroutine apply_decl(c, p, v, n, all_save)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        integer, intent(in) :: v
        type(declaration_node), intent(in) :: n
        logical, intent(in) :: all_save
        integer :: d, value, imod
        logical :: known

        associate (var => p%vars(v))
            var%type_name = decl_type(n)
            var%rank = decl_rank(n)
            var%is_alloc = n%is_allocatable
            var%is_ptr = n%is_pointer
            var%is_target = n%is_target
            var%is_param = n%is_parameter
            var%is_save = n%is_save .or. all_save .or. &
                (n%has_initializer .and. .not. n%is_parameter)
            var%is_optional = n%is_optional
            var%is_value = n%is_value
            var%is_derived = .not. is_intrinsic_type(var%type_name)
            var%is_int = index(var%type_name, 'integer') == 1 .and. var%rank == 0
            var%is_bool = index(var%type_name, 'logical') == 1 .and. var%rank == 0
            var%is_default_int = var%type_name == 'integer'
            if (allocated(n%intent)) var%intent = lower(trim(n%intent))
            if (n%is_parameter .and. var%is_int .and. n%initializer_index > 0) then
                imod = 0
                if (len(c%units(p%unit)%module_name) > 0) &
                    imod = summary_find_module(c%set, c%units(p%unit)%module_name)
                call const_value_local(c, p, n%initializer_index, value, known)
                if (known) then
                    var%has_value = .true.
                    var%value = value
                end if
            end if
            select case (var%kind)
            case (VK_DUMMY)
                var%init_al = AL_E
                var%init_df = DF_E
                if (var%intent == 'out') then
                    var%init_df = DF_U
                    if (stateful(var)) var%init_al = AL_U
                end if
                var%track_def = is_intrinsic_type(var%type_name) .and. &
                    .not. var%is_ptr .and. .not. var%is_alloc
                if (.not. var%track_def) var%init_df = DF_D
                if (.not. stateful(var)) var%init_al = AL_T
            case default
                var%init_al = AL_T
                if (stateful(var)) var%init_al = AL_U
                if (var%is_save .and. stateful(var)) var%init_al = AL_E
                var%track_def = is_intrinsic_type(var%type_name) .and. &
                    .not. (var%is_alloc .or. var%is_ptr .or. var%is_target .or. &
                    var%is_param .or. var%is_save)
                var%init_df = DF_D
                if (var%track_def) var%init_df = DF_U
            end select
            if (n%is_array .and. allocated(n%dimension_indices) .and. &
                .not. var%is_alloc .and. .not. var%is_ptr) then
                do d = 1, min(size(n%dimension_indices), MAXDIM)
                    call decl_extent(c, p, n%dimension_indices(d), var%dlb(d), &
                        var%dlo(d), var%dub(d), var%duo(d))
                    call decl_upper(c, n%dimension_indices(d), var%dubx(d), &
                        var%colon(d))
                    ! A zero-size array has no element left undefined.
                    if (var%dlb(d) == 0 .and. var%dub(d) == 0 .and. &
                        var%duo(d) < var%dlo(d) .and. var%kind /= VK_DUMMY) then
                        var%track_def = .false.
                        var%init_df = DF_D
                    end if
                end do
            end if
        end associate
    end subroutine apply_decl

    subroutine const_value_local(c, p, e, value, known)
        type(file_ctx_t), intent(in) :: c
        type(proc_ctx_t), intent(in) :: p
        integer, intent(in) :: e
        integer, intent(out) :: value
        logical, intent(out) :: known
        integer :: sym, off

        call aff_static(c, p, e, sym, off)
        known = sym == 0
        value = off
    end subroutine const_value_local

    recursive subroutine aff_static(c, p, e, sym, off)
        !! Affine form of a declaration-time expression: literals, named
        !! constants and dummies.
        type(file_ctx_t), intent(in) :: c
        type(proc_ctx_t), intent(in) :: p
        integer, intent(in) :: e
        integer, intent(out) :: sym, off
        integer :: v, s2, o2, ios

        sym = NOSYM
        off = 0
        if (.not. has(c, e)) return
        select type (n => c%arena%entries(e)%node)
        type is (literal_node)
            if (.not. allocated(n%value)) return
            if (scan(n%value, '._''"') > 0) return
            read (n%value, *, iostat=ios) off
            if (ios == 0) sym = 0
        type is (identifier_node)
            v = lookup(p, n%name)
            if (v == 0) return
            if (p%vars(v)%has_value) then
                sym = 0
                off = p%vars(v)%value
            else if (p%vars(v)%is_int) then
                sym = v
            end if
        type is (binary_op_node)
            if (.not. allocated(n%operator)) return
            if (n%left_index <= 0) return
            call aff_static(c, p, n%left_index, sym, off)
            if (sym == NOSYM) return
            call aff_static(c, p, n%right_index, s2, o2)
            if (s2 /= 0) then
                if (s2 /= NOSYM .and. sym == 0 .and. trim(n%operator) == '+') then
                    sym = s2
                    off = sat_add(off, o2)
                    return
                end if
                sym = NOSYM
                return
            end if
            select case (trim(n%operator))
            case ('+')
                off = sat_add(off, o2)
            case ('-')
                off = sat_add(off, -o2)
            case ('*')
                if (sym /= 0) then
                    sym = NOSYM
                    return
                end if
                off = sat_mul(off, o2)
            case default
                sym = NOSYM
            end select
            if (off == NEG .or. off == POS) sym = NOSYM
        class default
            return
        end select
    end subroutine aff_static

    subroutine decl_extent(c, p, d, lb, lbo, ub, ubo)
        type(file_ctx_t), intent(in) :: c
        type(proc_ctx_t), intent(in) :: p
        integer, intent(in) :: d
        integer, intent(out) :: lb, lbo, ub, ubo

        lb = 0
        lbo = 1
        ub = NOSYM
        ubo = 0
        if (.not. has(c, d)) then
            lb = NOSYM
            return
        end if
        select type (n => c%arena%entries(d)%node)
        type is (range_expression_node)
            if (n%start_index > 0) then
                call aff_static(c, p, n%start_index, lb, lbo)
            end if
            if (n%end_index > 0) then
                call aff_static(c, p, n%end_index, ub, ubo)
            else
                lb = NOSYM
            end if
        type is (array_bounds_node)
            if (n%lower_bound_index > 0) call aff_static(c, p, n%lower_bound_index, &
                lb, lbo)
            if (n%upper_bound_index > 0) call aff_static(c, p, n%upper_bound_index, &
                ub, ubo)
        type is (identifier_node)
            if (n%name == '*' .or. n%name == ':') then
                lb = NOSYM
                return
            end if
            call aff_static(c, p, d, ub, ubo)
        class default
            call aff_static(c, p, d, ub, ubo)
        end select
    end subroutine decl_extent

    subroutine decl_upper(c, d, upper, colon)
        !! Upper-bound expression of declared dimension d when its lower bound
        !! is 1 (implicit or the literal 1); colon for an assumed shape `:`.
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: d
        integer, intent(out) :: upper
        logical, intent(out) :: colon

        upper = 0
        colon = .false.
        if (.not. has(c, d)) return
        select type (n => c%arena%entries(d)%node)
        type is (range_expression_node)
            if (n%start_index > 0) then
                if (.not. literal_one(n%start_index)) return
            end if
            upper = max(n%end_index, 0)
            colon = upper == 0 .and. n%start_index <= 0
        type is (array_bounds_node)
            if (n%lower_bound_index > 0) then
                if (.not. literal_one(n%lower_bound_index)) return
            end if
            upper = max(n%upper_bound_index, 0)
            colon = upper == 0 .and. n%lower_bound_index <= 0 .and. &
                .not. (n%is_deferred_shape .or. n%is_assumed_size .or. n%is_assumed_rank)
        type is (identifier_node)
            if (n%name == ':') colon = .true.
            if (n%name == '*' .or. n%name == ':') return
            upper = d
        class default
            upper = d
        end select
    contains
        logical function literal_one(e)
            integer, intent(in) :: e

            literal_one = .false.
            if (.not. has(c, e)) return
            select type (l => c%arena%entries(e)%node)
            type is (literal_node)
                if (allocated(l%value)) literal_one = trim(l%value) == '1'
            class default
                continue
            end select
        end function literal_one
    end subroutine decl_upper

    pure logical function is_intrinsic_type(type_name)
        character(len=*), intent(in) :: type_name

        is_intrinsic_type = index(type_name, 'integer') == 1 .or. &
            index(type_name, 'real') == 1 .or. index(type_name, 'double') == 1 .or. &
            index(type_name, 'complex') == 1 .or. index(type_name, 'logical') == 1 .or. &
            index(type_name, 'character') == 1
    end function is_intrinsic_type

    recursive subroutine exclusions(c, p, body)
        !! Variables defined by storage association, DATA, NAMELIST input or
        !! EQUIVALENCE are not tracked for definiteness.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        integer, intent(in) :: body(:)
        integer :: k, j, v
        character(len=:), allocatable :: text

        do k = 1, size(body)
            if (.not. has(c, body(k))) cycle
            select type (n => c%arena%entries(body(k))%node)
            type is (common_block_node)
                if (.not. allocated(n%member_names)) cycle
                do j = 1, size(n%member_names)
                    call untrack(p, n%member_names(j)%s)
                end do
            type is (namelist_statement_node)
                if (.not. allocated(n%variable_names)) cycle
                do j = 1, size(n%variable_names)
                    call untrack(p, n%variable_names(j)%s)
                end do
            type is (data_statement_node)
                if (.not. allocated(n%object_indices)) cycle
                do j = 1, size(n%object_indices)
                    call untrack(p, base_name_of(c, n%object_indices(j)))
                end do
            type is (block_construct_node)
                if (allocated(n%body_indices)) call exclusions(c, p, n%body_indices)
            class default
                j = node_line(c, body(k))
                if (j < 1 .or. j > size(c%lines)) cycle
                text = adjustl(lower(c%lines(j)%s))
                if (index(text, 'equivalence') == 1 .or. index(text, 'volatile') == 1 &
                    .or. index(text, 'asynchronous') == 1) then
                    do v = 1, p%nv
                        if (index(text, p%vars(v)%name) > 0) p%vars(v)%track_def = .false.
                    end do
                    do v = 1, p%nv
                        if (.not. p%vars(v)%track_def) p%vars(v)%init_df = DF_D
                    end do
                end if
            end select
        end do
    end subroutine exclusions

    subroutine untrack(p, name)
        type(proc_ctx_t), intent(inout) :: p
        character(len=*), intent(in) :: name
        integer :: v

        v = lookup(p, name)
        if (v == 0) return
        p%vars(v)%track_def = .false.
        p%vars(v)%init_df = DF_D
    end subroutine untrack

    recursive function base_name_of(c, e) result(name)
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: e
        character(len=:), allocatable :: name

        name = ''
        if (.not. has(c, e)) return
        select type (n => c%arena%entries(e)%node)
        type is (identifier_node)
            name = lower(n%name)
        type is (call_or_subscript_node)
            if (n%base_expr_index > 0) then
                name = base_name_of(c, n%base_expr_index)
            else
                name = lower(n%name)
            end if
        type is (array_slice_node)
            name = base_name_of(c, n%array_index)
        type is (component_access_node)
            name = base_name_of(c, n%base_expr_index)
        type is (range_subscript_node)
            name = base_name_of(c, n%base_expr_index)
        class default
            continue
        end select
    end function base_name_of

    subroutine proc_directives(c, p, body)
        !! `!$fo must_use(name, ...)` and `!$fo unsafe(kind): reason` comments
        !! in the procedure body.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        integer, intent(in) :: body(:)
        integer :: k, a, b
        character(len=:), allocatable :: text, list, entry

        if (.not. allocated(p%summary%unsafe_kinds)) p%summary%unsafe_kinds = ''
        do k = 1, size(body)
            if (.not. has(c, body(k))) cycle
            text = ''
            select type (n => c%arena%entries(body(k))%node)
            type is (comment_node)
                if (allocated(n%text)) text = n%text
            type is (directive_node)
                if (allocated(n%text)) text = n%text
            class default
                cycle
            end select
            text = adjustl(text)
            block
                type(contract_t) :: ct
                logical :: found
                call contract_from_comment(text, ct, found)
                if (found) then
                    ct%line = node_line(c, body(k))
                    if (ct%kind == 'require' .or. ct%kind == 'ensure') then
                        call add_contract(p, ct)
                        call proc_add_fact(p%summary%contracts, p%summary%ncontract, &
                            ct%kind, 0, ct%source)
                    end if
                    cycle
                end if
            end block
            if (index(lower(text), '!$fo must_use') == 1) then
                a = index(text, '(')
                b = index(text, ')', back=.true.)
                if (a == 0 .or. b <= a) cycle
                list = text(a + 1:b - 1)//','
                do while (len(list) > 0)
                    a = index(list, ',')
                    call proc_add_must_use(p%summary, trim(adjustl(list(1:a - 1))))
                    list = list(a + 1:)
                end do
            else if (index(lower(text), '!$fo unsafe') == 1) then
                entry = unsafe_entry(text)
                if (len(entry) > 0) then
                    if (entry(len(entry):len(entry)) == ':') then
                        call diag_add(c%diags, c%ndiag, SAFETY_UNSAFE_DIRECTIVE, &
                            node_line(c, body(k)), 1, &
                            'unsafe directive needs a reason after the colon')
                    end if
                end if
                p%summary%unsafe_kinds = append_unsafe(p%summary%unsafe_kinds, entry)
                if (index(entry, 'global:') == 1 .or. index(entry, 'omp:') == 1) &
                    p%unsafe_race = .true.
            end if
        end do
    end subroutine proc_directives

    ! ------------------------------------------------------------------
    ! Statements
    ! ------------------------------------------------------------------

    recursive subroutine walk_block(c, p, s, body)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: body(:)
        integer :: k

        do k = 1, size(body)
            if (.not. has(c, body(k))) cycle
            if (.not. s%live) cycle
            call state_ensure(s, p%vars, p%nv)
            call walk_stmt(c, p, s, body(k))
        end do
    end subroutine walk_block

    subroutine scan_omp_regions(c)
        !! OpenMP directives inside constructs are not all kept in the AST,
        !! so regions are taken from the source text.
        type(file_ctx_t), intent(inout) :: c
        integer :: l, n, par, prot, k, eq
        integer :: loop_par_end, nreg
        character(len=:), allocatable :: t, var, clauses
        type(string_t), allocatable :: stack(:)
        logical :: atomic_next
        integer, allocatable :: reg(:)

        n = size(c%lines)
        allocate (c%par_line(n), c%prot_line(n), c%par_var_line(n))
        allocate (c%priv_line(n), c%conc_line(n), c%thread_line(n), reg(n))
        allocate (c%par_do_line(n), c%par_collapse(n), c%copy_line(n))
        c%par_do_line = 0
        c%par_collapse = 1
        reg = 0
        nreg = 0
        c%conc_line = .false.
        c%par_line = .false.
        c%prot_line = .false.
        do l = 1, n
            c%par_var_line(l)%s = ''
            c%priv_line(l)%s = ' '
            c%thread_line(l)%s = ' '
            c%copy_line(l)%s = ' '
        end do
        allocate (stack(0))
        par = 0
        prot = 0
        atomic_next = .false.
        l = 1
        do while (l <= n)
            t = trim(adjustl(lower(c%lines(l)%s)))
            if (index(t, '!$omp') == 1) then
                if (par > 0) reg(l) = nreg
                t = combined_head(trim(adjustl(t(6:))))
                clauses = directive_clauses(c, l)
                if (index(t, 'end ') == 1) then
                    t = combined_head(trim(adjustl(t(5:))))
                    if (index(t, 'parallel') == 1 .and. index(t, 'parallel do') /= 1) then
                        par = max(0, par - 1)
                        if (index(t, 'parallel workshare') == 1 .or. &
                            index(t, 'parallel sections') == 1) prot = max(0, prot - 1)
                        if (size(stack) > 0) stack = stack(1:size(stack) - 1)
                    else if (is_protecting(t)) then
                        prot = max(0, prot - 1)
                    end if
                else if (index(t, 'parallel do') == 1 .or. &
                    index(t, 'parallel loop') == 1) then
                    ! The region is the next DO construct.
                    call do_extent(c, l + 1, loop_par_end, var)
                    if (par == 0) nreg = nreg + 1
                    call mark_parallel_do(c, l, loop_par_end)
                    do k = l + 1, loop_par_end
                        reg(k) = nreg
                        c%par_line(k) = .true.
                        if (len(c%par_var_line(k)%s) == 0) c%par_var_line(k)%s = var
                        c%priv_line(k)%s = c%priv_line(k)%s//clauses
                    end do
                else if (index(t, 'parallel workshare') == 1 .or. &
                    index(t, 'parallel sections') == 1) then
                    ! Workshare divides the array statements among threads;
                    ! each section runs once, as with SECTIONS in a region.
                    if (par == 0) nreg = nreg + 1
                    par = par + 1
                    prot = prot + 1
                    stack = [stack, string_t(clauses)]
                else if (index(t, 'parallel') == 1) then
                    if (par == 0) nreg = nreg + 1
                    par = par + 1
                    stack = [stack, string_t(clauses)]
                else if (index(t, 'do') == 1 .and. par > 0) then
                    call do_extent(c, l + 1, k, var)
                    call mark_parallel_do(c, l, k)
                    do eq = l + 1, k
                        if (len(c%par_var_line(eq)%s) == 0) c%par_var_line(eq)%s = var
                        c%priv_line(eq)%s = c%priv_line(eq)%s//clauses
                    end do
                else if (index(t, 'atomic') == 1) then
                    atomic_next = .true.
                else if (is_protecting(t)) then
                    prot = prot + 1
                end if
                l = l + 1
                cycle
            end if
            if (index(' '//code_words(c%lines(l)%s)//' ', ' do concurrent ') > 0) &
                call concurrent_region(c, l)
            if (par > 0) c%par_line(l) = .true.
            if (par > 0) reg(l) = nreg
            if (prot > 0) c%prot_line(l) = .true.
            do k = 1, size(stack)
                c%priv_line(l)%s = c%priv_line(l)%s//stack(k)%s
            end do
            if (atomic_next .and. len(t) > 0 .and. index(t, '!') /= 1) then
                c%prot_line(l) = .true.
                atomic_next = .false.
            end if
            l = l + 1
        end do
        do k = 1, nreg
            call region_privates(c, reg, k)
        end do
        call move_alloc(reg, c%region)
        do l = 1, n
            t = trim(adjustl(lower(c%lines(l)%s)))
            if (index(t, '!$omp') /= 1) cycle
            if (index(t, '!$omp&') == 1 .or. index(t, '!$omp &') == 1) cycle
            clauses = directive_clauses(c, l, copies_only=.true.)
            if (len_trim(clauses) == 0) cycle
            do k = l + 1, n
                if (c%region(k) == 0) exit
                c%copy_line(k)%s = c%copy_line(k)%s//clauses//' '
            end do
        end do
    end subroutine scan_omp_regions

    pure function combined_head(t) result(head)
        !! The directive head t with the device and league levels of combined
        !! constructs removed: `target teams distribute parallel do` and
        !! `teams distribute` share loop iterations like `parallel do`, and
        !! `teams` alone runs its region on several threads like `parallel`.
        character(len=*), intent(in) :: t
        character(len=:), allocatable :: head
        logical :: teams

        head = t
        teams = .false.
        if (index(head, 'target ') == 1) head = trim(adjustl(head(8:)))
        if (index(head, 'teams ') == 1 .or. head == 'teams') then
            teams = .true.
            head = trim(adjustl(head(6:)))
        end if
        if (index(head, 'distribute ') == 1 .or. head == 'distribute') then
            head = trim(adjustl(head(11:)))
            if (index(head, 'parallel do') /= 1 .and. index(head, 'parallel loop') /= 1) &
                head = 'parallel do '//head
        else if (teams .and. index(head, 'parallel') /= 1) then
            head = 'parallel '//head
        end if
        if (len(head) == 0) head = t
    end function combined_head

    subroutine mark_parallel_do(c, l, last)
        !! The worksharing directive at line l applies to the DO statement
        !! that follows it and to as many nested loops as it collapses.
        type(file_ctx_t), intent(inout) :: c
        integer, intent(in) :: l, last
        character(len=:), allocatable :: text, part
        integer :: k, first, at, ios, n

        first = 0
        do k = l + 1, last
            if (len(do_variable(c%lines(k)%s)) > 0) then
                first = k
                exit
            end if
            if (index(adjustl(lower(c%lines(k)%s)), '!$') /= 1) exit
        end do
        if (first == 0) return
        text = ''
        k = l
        do while (k <= size(c%lines))
            part = trim(adjustl(lower(c%lines(k)%s)))
            if (k > l .and. index(part, '!$omp') /= 1) exit
            text = text//' '//part
            k = k + 1
        end do
        n = 1
        at = index(text, 'collapse(')
        if (at > 0) then
            part = text(at + 9:)
            if (index(part, ')') > 1) then
                read (part(1:index(part, ')') - 1), *, iostat=ios) n
                if (ios /= 0 .or. n < 1) n = 1
            end if
        end if
        do k = first, last
            if (c%par_do_line(k) /= 0) cycle
            c%par_do_line(k) = first
            c%par_collapse(k) = min(n, MAXDIM)
        end do
    end subroutine mark_parallel_do

    subroutine region_privates(c, reg, r)
        !! Names private throughout parallel region r (lines with reg == r):
        !! the index of every DO loop in it (OpenMP 5.2, 5.1.1: loop
        !! iteration variables inside a parallel construct are private), and
        !! private names set once from omp_get_thread_num, whose values
        !! differ between the threads of the region.
        type(file_ctx_t), intent(inout) :: c
        integer, intent(in) :: reg(:), r
        character(len=:), allocatable :: names, threads, var, text
        integer :: l, last, k, at

        names = ' '
        threads = ' '
        last = 0
        do l = 1, size(reg)
            if (reg(l) /= r) cycle
            last = l
            var = do_variable(c%lines(l)%s)
            if (len(var) > 0) names = names//var//' '
        end do
        do l = 1, size(reg)
            if (reg(l) /= r) cycle
            text = lower(trim(adjustl(c%lines(l)%s)))
            ! The OpenMP conditional-compilation sentinel `!$ ` is code.
            if (index(text, '!$ ') == 1) text = trim(adjustl(text(3:)))
            at = index(text, '=')
            if (at < 2) cycle
            if (.not. thread_number(text(at + 1:))) cycle
            var = trim(adjustl(text(1:at - 1)))
            if (len(var) == 0 .or. verify(var, 'abcdefghijklmnopqrstuvwxyz0123456789_') &
                /= 0) cycle
            if (assigned_after(c, reg, r, l, var)) cycle
            if (index(c%priv_line(l)%s, ' '//var//' ') == 0) cycle
            do k = l + 1, last
                if (reg(k) == r) c%thread_line(k)%s = c%thread_line(k)%s//var//' '
            end do
            threads = threads//var//' '
        end do
        if (len(names) == 1) return
        do l = 1, size(reg)
            if (reg(l) == r) c%priv_line(l)%s = c%priv_line(l)%s//names
        end do
    end subroutine region_privates

    function do_variable(line) result(var)
        !! Index of a counted DO statement on line, else ''.
        character(len=*), intent(in) :: line
        character(len=:), allocatable :: var, t, code
        integer :: at, k

        var = ''
        code = strip_comment(lower(line))
        if (index(code, '=') == 0) return
        t = ' '//code_words(line)//' '
        at = index(t, ' do ')
        if (at == 0) return
        if (at > 1) then
            ! Only a construct name may precede DO.
            if (index(adjustl(code), ':') == 0) return
            if (index(t(2:at), ' ') /= 0) return
        end if
        k = index(t(at + 4:), ' ')
        if (k <= 1) return
        var = t(at + 4:at + 2 + k)
        if (var == 'concurrent' .or. var == 'while' .or. &
            verify(var(1:1), 'abcdefghijklmnopqrstuvwxyz') /= 0) var = ''
    end function do_variable

    pure logical function thread_number(rhs)
        !! rhs is omp_get_thread_num() plus or minus an integer literal.
        character(len=*), intent(in) :: rhs
        character(len=len(rhs)) :: t
        integer :: k, n
        character(len=*), parameter :: call_text = 'omp_get_thread_num()'

        n = 0
        t = ''
        do k = 1, len(rhs)
            if (rhs(k:k) == ' ') cycle
            if (rhs(k:k) == '!') exit
            n = n + 1
            t(n:n) = rhs(k:k)
        end do
        thread_number = .false.
        if (n < len(call_text)) return
        if (t(1:len(call_text)) /= call_text) return
        if (n == len(call_text)) then
            thread_number = .true.
        else if (t(len(call_text) + 1:len(call_text) + 1) == '+' .or. &
            t(len(call_text) + 1:len(call_text) + 1) == '-') then
            thread_number = n > len(call_text) + 1 .and. &
                verify(t(len(call_text) + 2:n), '0123456789') == 0
        end if
    end function thread_number

    logical function assigned_after(c, reg, r, from, var)
        !! var is assigned, read in or used as a DO index on a line of region
        !! r after line from.
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: reg(:), r, from
        character(len=*), intent(in) :: var
        character(len=:), allocatable :: text
        integer :: l, at

        assigned_after = .false.
        do l = from + 1, size(reg)
            if (reg(l) /= r) cycle
            text = lower(trim(adjustl(c%lines(l)%s)))
            if (index(text, '!$ ') == 1) text = trim(adjustl(text(3:)))
            text = strip_comment(text)
            if (do_variable(text) == var) assigned_after = .true.
            if (index(' '//code_words(text)//' ', ' read ') > 0 .and. &
                names_word(text, var)) assigned_after = .true.
            if (assigned_after) return
            if (index(text, var) /= 1) cycle
            at = len(var) + 1
            text = adjustl(text(at:))
            if (len_trim(text) == 0) cycle
            if (text(1:1) == '=' .and. text(1:2) /= '==') assigned_after = .true.
            if (assigned_after) return
        end do
    end function assigned_after

    subroutine concurrent_region(c, l)
        !! DO CONCURRENT at line l: iterations may run in parallel; its
        !! indices and the names of local, local_init and reduce specs are
        !! private.
        type(file_ctx_t), intent(inout) :: c
        integer, intent(in) :: l
        character(len=:), allocatable :: text, names, var, part
        integer :: last, k, at, open_at, close_at, colon
        character(len=12), parameter :: keys(3) = [character(len=12) :: &
            'local(', 'local_init(', 'reduce(']

        text = lower(c%lines(l)%s)
        k = l
        do while (len_trim(text) > 0 .and. k < size(c%lines))
            if (text(len_trim(text):len_trim(text)) /= '&') exit
            k = k + 1
            text = text(1:len_trim(text) - 1)//lower(c%lines(k)%s)
        end do
        open_at = index(text, 'concurrent')
        open_at = open_at + index(text(open_at:), '(')
        names = ' '
        part = text(open_at:)
        ! Indices: names before '=' in the header.
        at = 1
        do
            k = index(part(at:), '=')
            if (k == 0) exit
            var = code_words(part(at:at + k - 2))
            k = index(var, ' ', back=.true.)
            names = names//trim(var(k + 1:))//' '
            at = at + index(part(at:), '=')
            close_at = index(part(at:), ',')
            if (close_at == 0) exit
            at = at + close_at
            if (index(part(at:), '=') == 0 .or. index(part(at:), ')') < &
                index(part(at:), '=')) exit
        end do
        do k = 1, size(keys)
            open_at = index(text, trim(keys(k)))
            if (open_at == 0) cycle
            open_at = open_at + len_trim(keys(k))
            close_at = index(text(open_at:), ')')
            if (close_at == 0) cycle
            part = text(open_at:open_at + close_at - 2)
            colon = index(part, ':')
            if (colon > 0) part = part(colon + 1:)
            names = names//code_words(part)//' '
        end do
        call do_extent(c, l, last, var)
        var = trim(adjustl(names))
        k = index(var, ' ')
        if (k > 0) var = var(1:k - 1)
        do k = l + 1, last
            c%par_line(k) = .true.
            c%conc_line(k) = .true.
            if (len(c%par_var_line(k)%s) == 0) c%par_var_line(k)%s = var
            c%priv_line(k)%s = c%priv_line(k)%s//names
        end do
    end subroutine concurrent_region

    function directive_clauses(c, l, copies_only) result(names)
        !! Names made private by the clauses of the directive at line l and
        !! its continuation lines: private, firstprivate, lastprivate, linear,
        !! reduction and copyin; ' * ' for default(private|firstprivate).
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: l
        logical, intent(in), optional :: copies_only
        character(len=:), allocatable :: names, text, part
        integer :: k, at, open_at, close_at, colon, nkeys
        character(len=16), parameter :: keys(6) = [character(len=16) :: &
            'private(', 'firstprivate(', 'lastprivate(', 'linear(', 'reduction(', &
            'copyin(']

        text = ''
        k = l
        do while (k <= size(c%lines))
            part = trim(adjustl(lower(c%lines(k)%s)))
            ! Continuation lines start with the sentinel again.
            if (k > l .and. index(part, '!$omp') /= 1) exit
            if (k > l) part = part(6:)
            text = text//' '//part
            if (len(part) == 0) exit
            if (part(len(part):len(part)) /= '&') exit
            text = text(1:len(text) - 1)
            k = k + 1
        end do
        text = ' '//text
        names = ''
        if (index(text, 'default(private)') > 0 .or. &
            index(text, 'default(firstprivate)') > 0) names = ' * '
        nkeys = size(keys)
        if (present(copies_only)) then
            ! private and firstprivate only, which come first in keys.
            if (copies_only) then
                nkeys = 2
                names = ''
            end if
        end if
        do k = 1, nkeys
            at = 1
            do
                open_at = index(text(at:), ' '//trim(keys(k)))
                if (open_at == 0) open_at = index(text(at:), ','//trim(keys(k)))
                if (open_at == 0) exit
                open_at = at + open_at + len_trim(keys(k))
                close_at = index(text(open_at:), ')')
                if (close_at == 0) exit
                part = text(open_at:open_at + close_at - 2)
                colon = index(part, ':')
                if (colon > 0) part = part(colon + 1:)
                names = names//' '//code_words(part)//' '
                at = open_at + close_at
            end do
        end do
    end function directive_clauses

    subroutine do_extent(c, from, last, var)
        !! Last source line of the DO construct starting at or after line
        !! from, and its loop variable.
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: from
        integer, intent(out) :: last
        character(len=:), allocatable, intent(out) :: var
        integer :: l, depth, eq, k
        character(len=:), allocatable :: t

        var = ''
        last = from
        depth = 0
        do l = from, size(c%lines)
            t = ' '//code_words(c%lines(l)%s)//' '
            if (index(t, ' do ') == 1 .or. index(t, ' do concurrent ') > 0 .or. &
                (index(t, ' do ') > 1 .and. index(adjustl(lower(c%lines(l)%s)), &
                ':') > 0 .and. index(t, ' do ') < 40)) then
                if (depth == 0 .and. len(var) == 0) then
                    eq = index(t, ' do ')
                    k = index(t(eq + 4:), ' ')
                    if (k > 1) var = t(eq + 4:eq + 2 + k)
                end if
                depth = depth + 1
            else if (index(t, ' end do') == 1 .or. index(t, ' enddo') == 1) then
                depth = depth - 1
                if (depth <= 0) then
                    last = l
                    return
                end if
            end if
            last = l
        end do
    end subroutine do_extent

    pure logical function is_protecting(t)
        character(len=*), intent(in) :: t

        ! Sections and tasks run their code on one thread at a time per
        ! section or task; races between them are not judged here.
        select case (first_word(t))
        case ('critical', 'single', 'master', 'masked', 'ordered', 'workshare', &
              'sections', 'task', 'taskloop')
            is_protecting = .true.
        case default
            is_protecting = .false.
        end select
    end function is_protecting

    pure function first_word(t) result(word)
        character(len=*), intent(in) :: t
        character(len=:), allocatable :: word
        integer :: k

        k = scan(t, ' (,')
        if (k == 0) then
            word = trim(t)
        else
            word = t(1:k - 1)
        end if
    end function first_word

    recursive subroutine walk_stmt(c, p, s, i)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: i

        if (allocated(c%arena%entries(i)%node%stmt_label)) then
            if (len_trim(c%arena%entries(i)%node%stmt_label) > 0) p%sound = .false.
        end if
        if (p%nrest > 0) call restore_originals(p, s, node_line(c, i))
        if (is_conditional(c, i)) p%cond = p%cond + 1
        select type (n => c%arena%entries(i)%node)
        type is (assignment_node)
            call stmt_assign(c, p, s, n, i)
        type is (pointer_assignment_node)
            call stmt_pointer_assign(c, p, s, n, i)
        type is (nullify_node)
            call stmt_nullify(c, p, s, n, i)
        type is (subroutine_call_node)
            call stmt_call(c, p, s, n, i)
        type is (allocate_statement_node)
            call stmt_allocate(c, p, s, n, i)
        type is (deallocate_statement_node)
            call stmt_deallocate(c, p, s, n, i)
        type is (if_node)
            call stmt_if(c, p, s, n)
        type is (select_case_node)
            call stmt_select_case(c, p, s, n)
        type is (select_type_node)
            call stmt_select_type(c, p, s, n)
        type is (select_rank_node)
            call stmt_select_rank(c, p, s, n)
        type is (do_loop_node)
            call stmt_do(c, p, s, n)
        type is (do_while_node)
            call stmt_do_while(c, p, s, n)
        type is (forall_node)
            call stmt_forall(c, p, s, n)
        type is (where_node)
            call stmt_where(c, p, s, n)
        type is (where_stmt_node)
            call walk_expr(c, p, s, n%mask_expr_index)
            call branch_stmt(c, p, s, n%assignment_index)
        type is (associate_node)
            call stmt_associate(c, p, s, n)
        type is (block_construct_node)
            if (allocated(n%body_indices)) call walk_block(c, p, s, n%body_indices)
        type is (exit_node)
            call stmt_exit(p, s, n%label, .true.)
        type is (cycle_node)
            call stmt_exit(p, s, n%label, .false.)
        type is (return_node)
            call state_join(p%ret, s, p%vars, p%nv)
            if (p%report) call add_exit(p, s)
            call state_dead(s)
            p%may_left = .true.
        type is (stop_node)
            if (n%stop_code_index > 0) call walk_expr(c, p, s, n%stop_code_index)
            call state_dead(s)
            p%may_left = .true.
        type is (error_stop_node)
            if (n%error_code_index > 0) call walk_expr(c, p, s, n%error_code_index)
            call state_dead(s)
            p%may_left = .true.
        type is (goto_node)
            p%sound = .false.
        type is (entry_node)
            p%sound = .false.
        type is (read_statement_node)
            call stmt_read(c, p, s, n, i)
        type is (write_statement_node)
            call stmt_write(c, p, s, n, i)
        type is (print_statement_node)
            call walk_list(c, p, s, n%expression_indices)
        type is (open_statement_node)
            call io_specifiers(c, p, s, n%specifiers, i, .false.)
        type is (close_statement_node)
            call io_specifiers(c, p, s, n%specifiers, i, .false.)
        type is (inquire_statement_node)
            call io_specifiers(c, p, s, n%specifiers, i, .true.)
        type is (declaration_node)
            continue
        type is (parameter_declaration_node)
            continue
        type is (use_statement_node)
            continue
        type is (comment_node)
            if (allocated(n%text)) call body_contract(c, p, s, n%text, i)
        type is (interface_block_node)
            continue
        type is (subroutine_def_node)
            continue
        type is (function_def_node)
            continue
        type is (common_block_node)
            continue
        type is (namelist_statement_node)
            continue
        type is (data_statement_node)
            continue
        class default
            call fallback_stmt(c, p, s, i)
        end select
        if (is_conditional(c, i)) p%cond = p%cond - 1
    end subroutine walk_stmt

    logical function is_conditional(c, i)
        !! Constructs whose bodies run on some executions only.
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: i

        is_conditional = .false.
        select type (n => c%arena%entries(i)%node)
        type is (if_node)
            is_conditional = .true.
        type is (select_case_node)
            is_conditional = .true.
        type is (select_type_node)
            is_conditional = .true.
        type is (select_rank_node)
            is_conditional = .true.
        type is (do_loop_node)
            is_conditional = .true.
        type is (do_while_node)
            is_conditional = .true.
        type is (forall_node)
            is_conditional = .true.
        type is (where_node)
            is_conditional = .true.
        type is (where_stmt_node)
            is_conditional = .true.
        class default
            continue
        end select
    end function is_conditional

    recursive subroutine fallback_stmt(c, p, s, i)
        !! A statement the analysis does not model: every tracked variable in
        !! it may be defined and every allocatable may change.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: i
        integer :: k, v

        if (.not. has(c, i)) return
        select type (n => c%arena%entries(i)%node)
        type is (identifier_node)
            v = tracked(p, n%name)
            if (v > 0) call clobber(p, s, v)
        type is (call_or_subscript_node)
            v = tracked(p, n%name)
            if (v > 0) call clobber(p, s, v)
        class default
            continue
        end select
        if (.not. allocated(c%arena%entries(i)%child_indices)) return
        do k = 1, min(c%arena%entries(i)%child_count, &
            size(c%arena%entries(i)%child_indices))
            call fallback_stmt(c, p, s, c%arena%entries(i)%child_indices(k))
        end do
    end subroutine fallback_stmt

    subroutine clobber(p, s, v)
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: v

        call state_ensure(s, p%vars, p%nv)
        s%df(v) = DF_D
        if (stateful(p%vars(v))) s%al(v) = AL_T
        if (p%vars(v)%is_derived) call forget_components(p, s, v)
        call mark_checked(s, v)
        s%lo(v) = NEG
        s%hi(v) = POS
        call invalidate(s, v)
        p%vars(v)%reads = p%vars(v)%reads + 1
        call touch(p, v, ior(ACC_R, ACC_W))
    end subroutine clobber

    subroutine invalidate(s, v)
        !! v changed: forget symbolic facts that mention it.
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: v
        integer :: k

        s%sub(v) = NOSYM
        s%cw(v) = 0
        do k = 1, s%n
            if (s%sub(k) == v) s%sub(k) = NOSYM
            if (s%cw(k) == v) s%cw(k) = 0
            if (s%tg(1, k) == v .or. s%tg(3, k) == v) s%tg(1, k) = NOSYM
        end do
        where (s%elb(:, 1:s%n) == v) s%elb(:, 1:s%n) = NOSYM
        where (s%eub(:, 1:s%n) == v) s%eub(:, 1:s%n) = NOSYM
    end subroutine invalidate

    recursive subroutine branch_stmt(c, p, s, i)
        !! A statement executed on some paths only (WHERE masks).
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: i
        type(fstate_t) :: taken

        if (.not. has(c, i)) return
        taken = s
        call walk_stmt(c, p, taken, i)
        call state_join(s, taken, p%vars, p%nv)
    end subroutine branch_stmt

    recursive subroutine walk_list(c, p, s, list)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, allocatable, intent(in) :: list(:)
        integer :: k

        if (.not. allocated(list)) return
        do k = 1, size(list)
            call walk_expr(c, p, s, list(k))
        end do
    end subroutine walk_list

    recursive subroutine stmt_assign(c, p, s, n, i)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(assignment_node), intent(in) :: n
        integer, intent(in) :: i
        integer :: lo, hi, sym, off, v

        call walk_expr(c, p, s, n%value_index)
        call interval(c, p, s, n%value_index, lo, hi)
        call affine(c, p, s, n%value_index, sym, off)
        call overflow_check(c, p, s, n%value_index, n%target_index, i)
        call write_target(c, p, s, n%target_index, i, &
            is_scalar_expr(c, p, n%value_index), n%value_index)
        if (.not. has(c, n%target_index)) return
        select type (t => c%arena%entries(n%target_index)%node)
        type is (identifier_node)
            v = tracked(p, t%name)
            if (v == 0) return
            if (.not. (p%vars(v)%is_int .or. p%vars(v)%is_bool)) return
            s%lo(v) = lo
            s%hi(v) = hi
            if (sym > 0 .and. sym /= v) then
                s%sub(v) = sym
                s%suo(v) = off
            end if
            if (p%vars(v)%is_int) call size_copy(v)
        class default
            continue
        end select
    contains
        subroutine size_copy(m)
            !! m = size(x) or size(x, k) for an assumed-shape dimension: the
            !! dimension runs from 1 to m until m changes.
            integer, intent(in) :: m
            integer :: x, k, dsym

            if (.not. has(c, n%value_index)) return
            select type (r => c%arena%entries(n%value_index)%node)
            type is (call_or_subscript_node)
                if (lower(trim(r%name)) /= 'size' .or. r%base_expr_index > 0) return
                if (.not. allocated(r%arg_indices)) return
                if (lookup(p, 'size') > 0 .or. resolve(c, p, 'size') > 0) return
                if (size(r%arg_indices) < 1 .or. size(r%arg_indices) > 2) return
                if (len(arg_keyword(c, r%arg_indices(1))) > 0) return
                x = whole_var(c, p, r%arg_indices(1))
                if (x == 0 .or. x == m) return
                if (p%vars(x)%is_alloc .or. p%vars(x)%is_ptr .or. &
                    p%vars(x)%ambiguous) return
                k = 1
                if (size(r%arg_indices) == 2) then
                    call aff_static(c, p, arg_value(c, r%arg_indices(2)), dsym, k)
                    if (dsym /= 0) return
                else if (p%vars(x)%rank /= 1) then
                    return
                end if
                if (k < 1 .or. k > min(p%vars(x)%rank, MAXDIM)) return
                if (.not. p%vars(x)%colon(k)) return
                call state_ensure(s, p%vars, p%nv)
                if (s%eub(k, x) /= NOSYM) return
                s%elb(k, x) = 0
                s%elo(k, x) = 1
                s%eub(k, x) = m
                s%euo(k, x) = 0
            class default
                continue
            end select
        end subroutine size_copy
    end subroutine stmt_assign

    recursive subroutine write_target(c, p, s, t, at, scalar_rhs, rhs)
        !! Definition of the variable designated by t. A whole allocatable
        !! array assigned from an expression that may be an array is
        !! (re)allocated; from a scalar it must already be allocated.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: t, at, rhs
        logical, intent(in) :: scalar_rhs
        integer :: v, k

        if (.not. has(c, t)) return
        select type (n => c%arena%entries(t)%node)
        type is (identifier_node)
            v = tracked(p, n%name)
            if (v == 0) return
            ! Assignment through a pointer defines its target.
            if (stateful(p%vars(v)) .and. p%vars(v)%is_ptr) &
                call alloc_use(c, p, s, v, at, 'assigned')
            if (p%vars(v)%is_derived) call forget_components(p, s, v)
            if (p%vars(v)%is_alloc) then
                if (p%vars(v)%rank > 0 .and. scalar_rhs) then
                    call alloc_use(c, p, s, v, at, 'assigned')
                else
                    s%al(v) = AL_A
                    s%elb(:, v) = NOSYM
                    s%eub(:, v) = NOSYM
                    call extents_from_rhs(c, p, s, v, rhs)
                end if
            end if
            call define(c, p, s, v, at)
        type is (call_or_subscript_node)
            v = tracked(p, n%name)
            if (v == 0 .and. n%base_expr_index <= 0) then
                ! Not a variable of this scope: the statement was not parsed
                ! as written, so nothing in it is trusted.
                call fallback_stmt(c, p, s, t)
                return
            end if
            if (allocated(n%arg_indices)) then
                do k = 1, size(n%arg_indices)
                    call walk_subscript(c, p, s, n%arg_indices(k))
                end do
            end if
            if (n%base_expr_index > 0) then
                v = comp_var(c, p, t)
                if (v > 0) call alloc_use(c, p, s, v, at, 'assigned')
                if (allocated(n%arg_indices)) then
                    call write_component(c, p, s, n%base_expr_index, at, n%arg_indices)
                else
                    call write_component(c, p, s, n%base_expr_index, at)
                end if
                return
            end if
            if (stateful(p%vars(v))) call alloc_use(c, p, s, v, at, 'assigned')
            if (allocated(n%arg_indices)) then
                call bounds_check(c, p, s, v, n%arg_indices, at)
                call define(c, p, s, v, at, n%arg_indices)
            else
                call define(c, p, s, v, at)
            end if
        type is (array_slice_node)
            v = comp_var(c, p, t)
            if (v > 0) call alloc_use(c, p, s, v, at, 'assigned')
            v = tracked(p, base_name_of(c, n%array_index))
            do k = 1, n%num_dimensions
                call walk_subscript(c, p, s, n%bounds_indices(k))
            end do
            if (v == 0) return
            if (stateful(p%vars(v))) call alloc_use(c, p, s, v, at, 'assigned')
            call define(c, p, s, v, at, n%bounds_indices(1:n%num_dimensions))
        type is (component_access_node)
            v = comp_var(c, p, t)
            if (v > 0) then
                call state_ensure(s, p%vars, p%nv)
                if (p%vars(v)%rank > 0 .and. scalar_rhs) then
                    call alloc_use(c, p, s, v, at, 'assigned')
                else
                    s%al(v) = AL_A
                end if
            end if
            call write_component(c, p, s, n%base_expr_index, at)
        type is (range_subscript_node)
            v = tracked(p, base_name_of(c, n%base_expr_index))
            if (n%start_index > 0) call walk_expr(c, p, s, n%start_index)
            if (n%end_index > 0) call walk_expr(c, p, s, n%end_index)
            if (v == 0) return
            call define(c, p, s, v, at)
        class default
            call fallback_stmt(c, p, s, t)
        end select
    end subroutine write_target

    recursive subroutine write_component(c, p, s, base, at, subs)
        !! Definition of a component of the object designated by base; subs
        !! are subscripts met on the way, which select one element.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: base, at
        integer, intent(in), optional :: subs(:)
        integer :: v, k
        integer, allocatable :: inner(:)

        if (.not. has(c, base)) return
        allocate (inner(0))
        if (present(subs)) inner = subs
        select type (n => c%arena%entries(base)%node)
        type is (identifier_node)
            v = tracked(p, n%name)
            if (v == 0) return
            if (stateful(p%vars(v))) call alloc_use(c, p, s, v, at, 'used')
            if (size(inner) > 0) then
                call define(c, p, s, v, at, subs=inner)
            else
                call define(c, p, s, v, at)
            end if
        type is (call_or_subscript_node)
            if (allocated(n%arg_indices)) then
                do k = 1, size(n%arg_indices)
                    call walk_subscript(c, p, s, n%arg_indices(k))
                end do
                inner = [inner, n%arg_indices]
            end if
            if (n%base_expr_index > 0) then
                call write_component(c, p, s, n%base_expr_index, at, inner)
                return
            end if
            v = tracked(p, n%name)
            if (v == 0) return
            if (stateful(p%vars(v))) call alloc_use(c, p, s, v, at, 'used')
            if (size(inner) > 0) then
                call define(c, p, s, v, at, subs=inner)
            else
                call define(c, p, s, v, at)
            end if
        type is (component_access_node)
            call write_component(c, p, s, n%base_expr_index, at, inner)
        class default
            call fallback_stmt(c, p, s, base)
        end select
    end subroutine write_component

    subroutine define(c, p, s, v, at, subs, maybe, loop_var)
        !! v is defined at node at; subs are the subscripts of an element
        !! definition, maybe marks a definition that may not happen and
        !! loop_var the index of a DO loop or implied DO.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: v, at
        integer, intent(in), optional :: subs(:)
        logical, intent(in), optional :: maybe, loop_var

        call state_ensure(s, p%vars, p%nv)
        if (pending(s, v)) call overwritten_status(c, p, s, v, at)
        s%df(v) = DF_D
        s%lo(v) = NEG
        s%hi(v) = POS
        call invalidate(s, v)
        if (present(maybe)) then
            if (maybe) then
                call touch(p, v, ACC_W, 0)
            else
                call touch(p, v, ACC_W)
            end if
        else
            call touch(p, v, ACC_W)
        end if
        if (present(loop_var)) then
            ! Loop indices inside a parallel construct are private.
            if (loop_var) return
        end if
        call race_write(c, p, s, v, at, subs, maybe)
    end subroutine define

    subroutine overwritten_status(c, p, s, v, at)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: v, at

        if (s%pend(v) > 0) then
            call report(c, p, SAFETY_STATUS_DEFINITE, at, 'error status '// &
                p%vars(v)%name//' from line '//itoa(s%pend(v))// &
                ' is overwritten before it is checked')
        else
            call report(c, p, SAFETY_STATUS_MAYBE, at, 'error status '// &
                p%vars(v)%name//' from line '//itoa(-s%pend(v))// &
                ' may be overwritten before it is checked')
        end if
        s%pend(v) = 0
    end subroutine overwritten_status

    logical function pending(s, v)
        type(fstate_t), intent(in) :: s
        integer, intent(in) :: v

        pending = s%pend(v) /= 0 .and. s%pend(v) /= PEND_CHECKED
    end function pending

    subroutine mark_checked(s, v)
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: v

        if (s%pend(v) /= 0) s%pend(v) = PEND_CHECKED
    end subroutine mark_checked

    subroutine status_set(c, p, s, v, at, heuristic, subs)
        !! v receives an error status at node at; subs select an element.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: v, at
        logical, intent(in) :: heuristic
        integer, intent(in), optional :: subs(:)

        if (v == 0) return
        if (present(subs)) then
            call define(c, p, s, v, at, subs=subs)
        else
            call define(c, p, s, v, at)
        end if
        if (p%vars(v)%kind /= VK_LOCAL .or. p%vars(v)%is_save) return
        s%pend(v) = node_line(c, at)
        if (heuristic) s%pend(v) = -node_line(c, at)
    end subroutine status_set

    subroutine race_write(c, p, s, v, at, subs, maybe)
        !! A write to shared module or SAVE data inside a parallel region. An
        !! element indexed by the parallel loop variable is distinct per
        !! iteration; other element writes and possible writes may race.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: v, at
        integer, intent(in), optional :: subs(:)
        logical, intent(in), optional :: maybe
        integer :: code, k
        character(len=:), allocatable :: what

        if (.not. in_parallel(c, at)) return
        if (p%vars(v)%is_threadprivate .or. p%vars(v)%is_param) return
        if (p%vars(v)%kind == VK_GLOBAL) then
            what = 'module variable '
        else if (p%vars(v)%kind == VK_LOCAL .and. p%vars(v)%is_save) then
            what = 'SAVE variable '
        else if (p%vars(v)%kind == VK_ASSOC) then
            return
        else if (p%vars(v)%kind == VK_DUMMY .and. p%vars(v)%intent == 'in') then
            ! No call may define an intent(in) dummy (F2018 8.5.10).
            return
        else
            ! A variable of the procedure is shared unless a clause of the
            ! enclosing construct makes it private, or it is declared inside.
            if (is_private_at(c, at, p%vars(v)%name)) return
            if (declared_inside(c, p, v)) return
            ! In DO CONCURRENT a scalar of unspecified locality may be
            ! defined and then referenced in each iteration.
            if (.not. present(subs) .and. in_concurrent(c, at)) return
            what = 'shared variable '
        end if
        code = SAFETY_RACE_DEFINITE
        if (present(maybe)) then
            if (maybe) code = SAFETY_RACE_MAYBE
        end if
        if (present(subs)) then
            if (len(c%par_var_line(node_line(c, at))%s) > 0) then
                ! An index injective in the parallel loop variable gives each
                ! iteration its own element.
                do k = 1, size(subs)
                    if (.not. injective_in(c, p, subs(k), &
                        c%par_var_line(node_line(c, at))%s)) cycle
                    ! Only if no other iteration reaches the element through
                    ! another subscript, as a(i - 1) does for a(i).
                    if (uniform_references(c, p, v, at, k, subs(k))) return
                end do
            end if
            ! An index injective in a per-thread value gives each thread its
            ! own element; iterations of one thread run in sequence.
            do k = 1, size(subs)
                if (.not. injective_in_any(c, p, subs(k:k), &
                    c%thread_line(node_line(c, at))%s)) cycle
                if (uniform_references(c, p, v, at, k, subs(k))) return
            end do
            code = SAFETY_RACE_MAYBE
        end if
        if (what == 'shared variable ') then
            call report(c, p, code, at, what//strip_at(p%vars(v)%name)// &
                ' is written by parallel iterations without a private, local or &
                &reduction clause')
            if (present(subs) .and. p%report) call race_obligation(c, p, s, v, subs, at, &
                what//strip_at(p%vars(v)%name)// &
                ' is written by parallel iterations without a private, local or &
                &reduction clause')
        else
            call report(c, p, code, at, what//strip_at(p%vars(v)%name)// &
                ' is written inside an OpenMP parallel region')
        end if
    end subroutine race_write

    subroutine race_obligation(c, p, s, v, subs, at, message)
        !! The element write of variable v with subscripts subs at node at,
        !! against every reference to v in another iteration of the parallel
        !! loop around it, as an SMT-LIB script that is unsatisfiable exactly
        !! when no other iteration reads or writes an element it writes.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: v, subs(:), at
        character(len=*), intent(in) :: message
        type(race_ctx_t) :: r
        type(smt_t) :: smt
        type(obligation_t), allocatable :: grown(:)
        character(len=:), allocatable :: differ, any_overlap, overlap, name
        character(len=:), allocatable :: l1, u1, l2, u2, var
        integer, allocatable :: refs(:), rsubs(:)
        integer :: line, m, k, j, copy, node
        logical :: whole

        line = node_line(c, at)
        if (line < 1 .or. line > size(c%par_do_line)) return
        if (c%par_do_line(line) == 0) return
        r%first = c%par_do_line(line)
        call do_extent(c, r%first, r%last, var)
        node = do_node_at(c, r%first)
        if (node == 0) return
        r%nloop = 1
        r%loops(1) = node
        do m = 2, c%par_collapse(line)
            node = inner_loop(c, r%loops(m - 1))
            if (node == 0) exit
            r%nloop = m
            r%loops(m) = node
        end do
        name = written_path(c, p, v, subs(1))
        call array_references(c, r, name, refs, whole)
        if (whole .or. size(refs) == 0) return
        call race_definitions(c, p, r)
        smt%decls = ''
        smt%facts = ''
        allocate (smt%keys(8))
        differ = ''
        do copy = 1, 2
            do m = 1, r%nloop
                call loop_range(c, p, s, r, r%loops(m), copy, line, smt)
                select type (n => c%arena%entries(r%loops(m))%node)
                type is (do_loop_node)
                    if (copy == 2) differ = differ//' (not (= '// &
                        race_name(n%var_name, 1)//' '//race_name(n%var_name, 2)//'))'
                class default
                    continue
                end select
            end do
        end do
        if (r%nloop == 1) then
            smt%facts = smt%facts//'(assert'//differ//')'//new_line('a')
        else
            smt%facts = smt%facts//'(assert (or'//differ//'))'//new_line('a')
        end if
        call order_facts(c, p, r, smt)
        any_overlap = ''
        do j = 1, size(refs)
            call reference_subscripts(c, refs(j), rsubs)
            if (size(rsubs) /= size(subs)) return
            overlap = ''
            do k = 1, size(subs)
                call subscript_range(c, p, s, r, subs(k), 1, line, smt, l1, u1)
                call subscript_range(c, p, s, r, rsubs(k), 2, node_line(c, refs(j)), &
                    smt, l2, u2)
                overlap = overlap//' (<= '//l1//' '//u1//') (<= '//l2//' '//u2// &
                    ') (<= '//l1//' '//u2//') (<= '//l2//' '//u1//')'
            end do
            any_overlap = any_overlap//' (and'//overlap//')'
        end do
        smt%facts = smt%facts//'(assert (or'//any_overlap//'))'//new_line('a')
        if (c%nobligation == size(c%obligations)) then
            allocate (grown(2*size(c%obligations)))
            grown(1:c%nobligation) = c%obligations(1:c%nobligation)
            call move_alloc(grown, c%obligations)
        end if
        c%nobligation = c%nobligation + 1
        c%obligations(c%nobligation)%line = line
        c%obligations(c%nobligation)%column = node_col(c, at)
        c%obligations(c%nobligation)%message = message
        c%obligations(c%nobligation)%code = SAFETY_RACE_MAYBE
        c%obligations(c%nobligation)%smt = smt%decls//smt%facts//'(check-sat)'// &
            new_line('a')
    end subroutine race_obligation

    logical function uniform_references(c, p, v, at, k, e)
        !! Every reference to v in the parallel loop around node at has the
        !! subscript e in dimension k. Without a parallel DO (DO CONCURRENT)
        !! there is nothing to compare.
        type(file_ctx_t), intent(in) :: c
        type(proc_ctx_t), intent(in) :: p
        integer, intent(in) :: v, at, k, e
        type(race_ctx_t) :: r
        integer, allocatable :: refs(:), rsubs(:), wsubs(:)
        character(len=:), allocatable :: var
        integer :: line, j, d
        logical :: whole

        uniform_references = .true.
        line = node_line(c, at)
        if (line < 1 .or. line > size(c%par_do_line)) return
        if (c%par_do_line(line) == 0) return
        uniform_references = .false.
        r%first = c%par_do_line(line)
        call do_extent(c, r%first, r%last, var)
        r%loops(1) = do_node_at(c, r%first)
        if (r%loops(1) == 0) return
        call array_references(c, r, written_path(c, p, v, e), refs, whole)
        if (whole) return
        j = at_ref()
        if (j > 0) then
            call reference_subscripts(c, j, wsubs)
        else
            allocate (wsubs(0))
        end if
        do j = 1, size(refs)
            call reference_subscripts(c, refs(j), rsubs)
            if (size(rsubs) < k) return
            if (same_expr(c, rsubs(k), e)) cycle
            ! Different constant subscripts elsewhere keep the elements apart.
            if (size(rsubs) /= size(wsubs)) return
            if (.not. any([(apart(rsubs(d), wsubs(d)), d = 1, size(rsubs))])) return
        end do
        uniform_references = .true.
    contains
        integer function at_ref()
            !! The reference among refs that holds the write's subscript e.
            integer :: jj, kk

            at_ref = 0
            do jj = 1, size(refs)
                call reference_subscripts(c, refs(jj), rsubs)
                do kk = 1, size(rsubs)
                    if (rsubs(kk) == e) at_ref = refs(jj)
                end do
            end do
        end function at_ref

        logical function apart(a, b)
            integer, intent(in) :: a, b
            integer :: va, vb, ios1, ios2

            apart = .false.
            if (.not. has(c, a) .or. .not. has(c, b)) return
            select type (x => c%arena%entries(a)%node)
            type is (literal_node)
                select type (y => c%arena%entries(b)%node)
                type is (literal_node)
                    if (.not. allocated(x%value) .or. .not. allocated(y%value)) return
                    if (verify(trim(x%value), '0123456789') /= 0) return
                    if (verify(trim(y%value), '0123456789') /= 0) return
                    read (x%value, *, iostat=ios1) va
                    read (y%value, *, iostat=ios2) vb
                    apart = ios1 == 0 .and. ios2 == 0 .and. va /= vb
                class default
                    continue
                end select
            class default
                continue
            end select
        end function apart
    end function uniform_references

    recursive logical function same_expr(c, a, b) result(same)
        !! a and b are the same expression: equal names, literals, operators
        !! and references.
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: a, b
        integer :: j

        same = .false.
        if (a == b) then
            same = .true.
            return
        end if
        if (.not. has(c, a) .or. .not. has(c, b)) return
        select type (x => c%arena%entries(a)%node)
        type is (identifier_node)
            select type (y => c%arena%entries(b)%node)
            type is (identifier_node)
                same = lower(x%name) == lower(y%name)
            class default
                continue
            end select
        type is (literal_node)
            select type (y => c%arena%entries(b)%node)
            type is (literal_node)
                if (allocated(x%value) .and. allocated(y%value)) &
                    same = trim(x%value) == trim(y%value)
            class default
                continue
            end select
        type is (binary_op_node)
            select type (y => c%arena%entries(b)%node)
            type is (binary_op_node)
                if (.not. allocated(x%operator) .or. .not. allocated(y%operator)) return
                if (trim(x%operator) /= trim(y%operator)) return
                if ((x%left_index > 0) .neqv. (y%left_index > 0)) return
                if (x%left_index > 0) then
                    if (.not. same_expr(c, x%left_index, y%left_index)) return
                end if
                same = same_expr(c, x%right_index, y%right_index)
            class default
                continue
            end select
        type is (call_or_subscript_node)
            select type (y => c%arena%entries(b)%node)
            type is (call_or_subscript_node)
                if (lower(x%name) /= lower(y%name)) return
                if (x%base_expr_index > 0 .or. y%base_expr_index > 0) return
                if (.not. allocated(x%arg_indices) .or. .not. allocated(y%arg_indices)) &
                    return
                if (size(x%arg_indices) /= size(y%arg_indices)) return
                do j = 1, size(x%arg_indices)
                    if (.not. same_expr(c, arg_value(c, x%arg_indices(j)), &
                        arg_value(c, y%arg_indices(j)))) return
                end do
                same = .true.
            class default
                continue
            end select
        class default
            continue
        end select
    end function same_expr

    subroutine array_references(c, r, name, refs, whole)
        !! Element and section references to array name inside the parallel
        !! loop; whole is set when the loop references it otherwise (whole,
        !! through a component, or passed as a whole).
        type(file_ctx_t), intent(in) :: c
        type(race_ctx_t), intent(in) :: r
        character(len=*), intent(in) :: name
        integer, allocatable, intent(out) :: refs(:)
        logical, intent(out) :: whole
        integer :: k, up

        allocate (refs(0))
        whole = .false.
        if (index(name, '%') > 0) then
            call component_references(c, r, name, refs, whole)
            return
        end if
        do k = 1, c%arena%entry_count
            if (.not. allocated(c%arena%entries(k)%node)) cycle
            if (c%arena%entries(k)%node%line < r%first .or. &
                c%arena%entries(k)%node%line > r%last) cycle
            if (.not. within(c, k, r%loops(1))) cycle
            up = c%arena%entries(k)%parent_index
            select type (n => c%arena%entries(k)%node)
            type is (call_or_subscript_node)
                if (n%base_expr_index > 0 .or. lower(n%name) /= name) cycle
                if (.not. allocated(n%arg_indices)) then
                    whole = .true.
                    cycle
                end if
                refs = [refs, k]
            type is (array_slice_node)
                if (base_name_of(c, n%array_index) /= name) cycle
                select type (b => c%arena%entries(n%array_index)%node)
                type is (identifier_node)
                    refs = [refs, k]
                class default
                    whole = .true.
                end select
            type is (identifier_node)
                if (lower(n%name) /= name) cycle
                if (inquired(up)) cycle
                if (has(c, up)) then
                    select type (q => c%arena%entries(up)%node)
                    type is (array_slice_node)
                        if (q%array_index == k) cycle
                    class default
                        continue
                    end select
                end if
                whole = .true.
            type is (component_access_node)
                if (base_name_of(c, k) == name) whole = .true.
            class default
                continue
            end select
        end do
    contains
        logical function inquired(parent)
            integer, intent(in) :: parent

            inquired = .false.
            if (.not. has(c, parent)) return
            select type (q => c%arena%entries(parent)%node)
            type is (call_or_subscript_node)
                select case (lower(q%name))
                case ('size', 'lbound', 'ubound', 'shape', 'allocated', 'present', &
                      'kind', 'len', 'rank')
                    inquired = .true.
                case default
                    continue
                end select
            class default
                continue
            end select
        end function inquired
    end subroutine array_references

    subroutine component_references(c, r, path, refs, whole)
        !! References to the component path (`x%a`) in the parallel loop:
        !! elements and sections of it in refs; whole when the loop references
        !! it, or an object holding it, otherwise. Other components of the same
        !! object do not overlap it.
        type(file_ctx_t), intent(in) :: c
        type(race_ctx_t), intent(in) :: r
        character(len=*), intent(in) :: path
        integer, allocatable, intent(inout) :: refs(:)
        logical, intent(inout) :: whole
        character(len=:), allocatable :: here, root
        integer :: k, up

        root = path(1:index(path, '%') - 1)
        do k = 1, c%arena%entry_count
            if (.not. allocated(c%arena%entries(k)%node)) cycle
            if (c%arena%entries(k)%node%line < r%first .or. &
                c%arena%entries(k)%node%line > r%last) cycle
            if (.not. within(c, k, r%loops(1))) cycle
            up = c%arena%entries(k)%parent_index
            select type (n => c%arena%entries(k)%node)
            type is (call_or_subscript_node)
                if (n%base_expr_index <= 0) cycle
                here = lower(designator_path(c, k))
                if (here == path) then
                    if (allocated(n%arg_indices)) then
                        refs = [refs, k]
                    else
                        whole = .true.
                    end if
                else if (holds(here)) then
                    whole = .true.
                end if
            type is (array_slice_node)
                here = lower(designator_path(c, n%array_index))
                if (here == path) then
                    refs = [refs, k]
                else if (holds(here)) then
                    whole = .true.
                end if
            type is (component_access_node)
                if (base_of(up, k)) cycle
                here = lower(designator_path(c, k))
                if (here == path .or. holds(here)) whole = .true.
            type is (identifier_node)
                if (lower(n%name) /= root) cycle
                if (base_of(up, k)) cycle
                whole = .true.
            class default
                continue
            end select
        end do
    contains
        logical function holds(other)
            !! other designates an object that contains path.
            character(len=*), intent(in) :: other

            holds = index(path, other//'%') == 1
        end function holds

        logical function base_of(parent, child)
            !! child is the base of the designator parent, not a reference.
            integer, intent(in) :: parent, child

            base_of = .false.
            if (.not. has(c, parent)) return
            select type (q => c%arena%entries(parent)%node)
            type is (component_access_node)
                base_of = q%base_expr_index == child
            type is (call_or_subscript_node)
                base_of = q%base_expr_index == child
            type is (array_slice_node)
                base_of = q%array_index == child
            class default
                continue
            end select
        end function base_of
    end subroutine component_references

    function written_path(c, p, v, e) result(path)
        !! `x%a` when the subscript e belongs to an element or section of a
        !! component, else the name of v.
        type(file_ctx_t), intent(in) :: c
        type(proc_ctx_t), intent(in) :: p
        integer, intent(in) :: v, e
        character(len=:), allocatable :: path
        integer :: up

        path = lower(strip_at(p%vars(v)%name))
        if (e < 1 .or. e > c%arena%entry_count) return
        up = c%arena%entries(e)%parent_index
        if (.not. has(c, up)) return
        select type (n => c%arena%entries(up)%node)
        type is (call_or_subscript_node)
            if (n%base_expr_index > 0) path = lower(designator_path(c, up))
        type is (array_slice_node)
            select type (b => c%arena%entries(n%array_index)%node)
            type is (identifier_node)
                continue
            class default
                path = lower(designator_path(c, n%array_index))
            end select
        class default
            continue
        end select
        if (len(path) == 0) path = lower(strip_at(p%vars(v)%name))
    end function written_path

    logical function within(c, k, top)
        !! Node k lies in the subtree of node top (orphan nodes do not).
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: k, top
        integer :: up, steps

        within = .false.
        up = k
        do steps = 1, 200
            if (up == top) then
                within = .true.
                return
            end if
            if (up < 1 .or. up > c%arena%entry_count) return
            up = c%arena%entries(up)%parent_index
            if (up == 0) return
        end do
    end function within

    subroutine reference_subscripts(c, k, list)
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: k
        integer, allocatable, intent(out) :: list(:)
        integer :: j

        allocate (list(0))
        select type (n => c%arena%entries(k)%node)
        type is (call_or_subscript_node)
            if (allocated(n%arg_indices)) then
                deallocate (list)
                allocate (list(size(n%arg_indices)))
                do j = 1, size(n%arg_indices)
                    list(j) = arg_value(c, n%arg_indices(j))
                end do
            end if
        type is (array_slice_node)
            list = n%bounds_indices(1:n%num_dimensions)
        class default
            continue
        end select
    end subroutine reference_subscripts

    subroutine order_facts(c, p, r, smt)
        !! Requirements `all(x(l+1:u) >= x(l:u-1))` of the procedure, or the
        !! same with <= and the sections swapped, state that x does not
        !! decrease on l..u, as the transitive axiom the solver needs.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(race_ctx_t), intent(inout) :: r
        type(smt_t), intent(inout) :: smt
        integer :: k

        do k = 1, p%ncontract
            if (p%contracts(k)%kind /= 'require' .or. p%contracts(k)%root == 0) cycle
            call conjuncts(p%contracts(k), p%contracts(k)%root)
        end do
    contains
        recursive subroutine conjuncts(ct, node)
            type(contract_t), intent(in) :: ct
            integer, intent(in) :: node
            character(len=:), allocatable :: low, high, fn
            integer :: cmp, a, b, la, lb, shift
            logical :: ok

            associate (nd => ct%nodes(node))
                if (nd%kind == CT_BIN .and. nd%text == '.and.') then
                    call conjuncts(ct, nd%left)
                    call conjuncts(ct, nd%right)
                    return
                end if
                if (nd%kind /= CT_CALL .or. nd%text /= 'all') return
                if (size(nd%args) /= 1) return
                cmp = nd%args(1)
            end associate
            associate (nc => ct%nodes(cmp))
                if (nc%kind /= CT_BIN) return
                a = nc%left
                b = nc%right
                select case (nc%text)
                case ('>=', '>')
                    continue
                case ('<=', '<')
                    a = nc%right
                    b = nc%left
                case default
                    return
                end select
            end associate
            ! Now all(x(a-section) >= x(b-section)) elementwise.
            if (ct%nodes(a)%kind /= CT_CALL .or. ct%nodes(b)%kind /= CT_CALL) return
            if (ct%nodes(a)%text /= ct%nodes(b)%text) return
            if (size(ct%nodes(a)%args) /= 1 .or. size(ct%nodes(b)%args) /= 1) return
            la = ct%nodes(a)%args(1)
            lb = ct%nodes(b)%args(1)
            if (ct%nodes(la)%kind /= CT_RANGE .or. ct%nodes(lb)%kind /= CT_RANGE) return
            if (.not. ct_shift(ct, ct%nodes(la)%left, ct%nodes(lb)%left, shift)) return
            if (shift /= 1) return
            if (definitions(r, root_of(ct%nodes(a)%text)) /= 0) return
            ok = .true.
            low = ct_smt(ct, ct%nodes(lb)%left, ok)
            high = ct_smt(ct, ct%nodes(la)%right, ok)
            if (.not. ok) return
            fn = 'a_'//trim(sanitize(ct%nodes(a)%text))//'_1'
            if (index(smt%decls, '(declare-fun '//fn//' ') == 0) smt%decls = &
                smt%decls//'(declare-fun '//fn//' (Int) Int)'//new_line('a')
            smt%facts = smt%facts//'(assert (forall ((p Int) (q Int)) (=> (and (<= '// &
                low//' p) (<= p q) (<= q '//high//')) (<= ('//fn//' p) ('//fn// &
                ' q)))))'//new_line('a')
        end subroutine conjuncts

        recursive function ct_smt(ct, node, ok) result(text)
            !! A loop-invariant contract term in the names of race_term.
            type(contract_t), intent(in) :: ct
            integer, intent(in) :: node
            logical, intent(inout) :: ok
            character(len=:), allocatable :: text

            text = '0'
            associate (nd => ct%nodes(node))
                select case (nd%kind)
                case (CT_NUM)
                    text = smt_int(nd%value)
                case (CT_NAME)
                    if (definitions(r, root_of(nd%text)) /= 0) ok = .false.
                    if (index(nd%text, '%') > 0) then
                        text = smt_symbol(smt, 'c_'//trim(sanitize(nd%text)), NEG, POS)
                    else
                        text = smt_symbol(smt, 'v_'//trim(sanitize(nd%text)), NEG, POS)
                    end if
                case (CT_NEG)
                    text = '(- '//ct_smt(ct, nd%left, ok)//')'
                case (CT_BIN)
                    select case (nd%text)
                    case ('+', '-', '*')
                        text = '('//nd%text//' '//ct_smt(ct, nd%left, ok)//' '// &
                            ct_smt(ct, nd%right, ok)//')'
                    case default
                        ok = .false.
                    end select
                case (CT_CALL)
                    if (nd%text == 'size' .and. size(nd%args) == 1) then
                        if (ct%nodes(nd%args(1))%kind == CT_NAME) then
                            text = smt_symbol(smt, 'size_'// &
                                trim(sanitize(ct%nodes(nd%args(1))%text)), 0, POS)
                            return
                        end if
                    end if
                    ok = .false.
                case default
                    ok = .false.
                end select
            end associate
        end function ct_smt
    end subroutine order_facts

    logical function ct_shift(ct, a, b, shift)
        !! a - b is the integer shift when both are name + constant or both
        !! constants.
        type(contract_t), intent(in) :: ct
        integer, intent(in) :: a, b
        integer, intent(out) :: shift
        character(len=:), allocatable :: na, nb
        integer :: oa, ob

        call ct_affine(ct, a, na, oa)
        call ct_affine(ct, b, nb, ob)
        ct_shift = na /= '?' .and. na == nb
        shift = oa - ob
    end function ct_shift

    recursive subroutine ct_affine(ct, k, name, off)
        !! Contract term k as name + off; name '' for a constant, '?' else.
        type(contract_t), intent(in) :: ct
        integer, intent(in) :: k
        character(len=:), allocatable, intent(out) :: name
        integer, intent(out) :: off
        character(len=:), allocatable :: n2
        integer :: o2

        name = '?'
        off = 0
        associate (nd => ct%nodes(k))
            select case (nd%kind)
            case (CT_NUM)
                name = ''
                off = nd%value
            case (CT_NAME)
                name = nd%text
            case (CT_BIN)
                if (nd%text /= '+' .and. nd%text /= '-') return
                call ct_affine(ct, nd%right, n2, o2)
                if (n2 /= '') return
                call ct_affine(ct, nd%left, name, off)
                if (nd%text == '+') then
                    off = off + o2
                else
                    off = off - o2
                end if
            case default
                continue
            end select
        end associate
    end subroutine ct_affine

    pure function root_of(path) result(name)
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: name

        name = path
        if (index(name, '%') > 0) name = name(1:index(name, '%') - 1)
    end function root_of

    integer function do_node_at(c, line) result(node)
        !! The counted DO loop whose statement is at source line line.
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: line
        integer :: k

        node = 0
        do k = 1, c%arena%entry_count
            if (.not. allocated(c%arena%entries(k)%node)) cycle
            if (c%arena%entries(k)%node%line /= line) cycle
            select type (n => c%arena%entries(k)%node)
            type is (do_loop_node)
                if (n%is_concurrent .or. .not. allocated(n%var_name)) cycle
                if (n%start_expr_index <= 0 .or. n%end_expr_index <= 0) cycle
                node = k
                return
            class default
                continue
            end select
        end do
    end function do_node_at

    integer function inner_loop(c, outer) result(node)
        !! The counted DO loop that is the first statement of loop outer.
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: outer

        node = 0
        select type (n => c%arena%entries(outer)%node)
        type is (do_loop_node)
            if (.not. allocated(n%body_indices)) return
            if (size(n%body_indices) == 0) return
            node = do_node_at(c, node_line(c, n%body_indices(1)))
        class default
            continue
        end select
    end function inner_loop

    subroutine race_definitions(c, p, r)
        !! Names the loop body defines, as ' name name ', and the scalar
        !! assignments in it. An actual counts as defined unless the summary
        !! of the procedure shows that it does not write the dummy.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(race_ctx_t), intent(inout) :: r
        integer :: k, line, j

        r%defined = ' '
        allocate (r%assigns(0))
        do k = 1, c%arena%entry_count
            if (.not. allocated(c%arena%entries(k)%node)) cycle
            line = c%arena%entries(k)%node%line
            if (line < r%first .or. line > r%last) cycle
            if (.not. within(c, k, r%loops(1))) cycle
            select type (n => c%arena%entries(k)%node)
            type is (assignment_node)
                call add_defined(base_name_of(c, n%target_index))
                if (has(c, n%target_index)) then
                    select type (t => c%arena%entries(n%target_index)%node)
                    type is (identifier_node)
                        r%assigns = [r%assigns, k]
                    class default
                        continue
                    end select
                end if
            type is (do_loop_node)
                if (allocated(n%var_name)) call add_defined(lower(n%var_name))
            type is (subroutine_call_node)
                if (.not. allocated(n%arg_indices)) cycle
                call add_actuals(lower(n%name), n%arg_indices)
            type is (call_or_subscript_node)
                ! A function reference may define its arguments.
                if (.not. allocated(n%arg_indices) .or. n%base_expr_index > 0) cycle
                if (lookup(p, lower(n%name)) > 0) cycle
                if (is_intrinsic_function(lower(n%name)) .and. &
                    resolve(c, p, lower(n%name)) == 0) cycle
                call add_actuals(lower(n%name), n%arg_indices)
            type is (read_statement_node)
                if (.not. allocated(n%var_indices)) cycle
                do j = 1, size(n%var_indices)
                    call add_defined(base_name_of(c, n%var_indices(j)))
                end do
            type is (pointer_assignment_node)
                call add_defined(base_name_of(c, n%pointer_index))
            class default
                continue
            end select
        end do
    contains
        subroutine add_defined(name)
            character(len=*), intent(in) :: name
            integer :: v

            if (len(name) == 0) return
            ! No statement may define a named constant or an intent(in) dummy.
            v = lookup(p, name)
            if (v > 0) then
                if (p%vars(v)%is_param) return
                if (p%vars(v)%kind == VK_DUMMY .and. p%vars(v)%intent == 'in') return
            end if
            r%defined = r%defined//name//' '
        end subroutine add_defined

        subroutine add_actuals(name, args)
            character(len=*), intent(in) :: name
            integer, intent(in) :: args(:)
            type(sum_proc_t) :: q
            logical :: found, generic_join
            integer :: j, d, e

            found = .false.
            generic_join = .false.
            if (index(name, '%') == 0) call find_summary(c, p, name, found, q, &
                generic_join)
            if (found .and. .not. generic_join) found = q%sound .and. q%nargs >= size(args)
            do j = 1, size(args)
                e = arg_value(c, args(j))
                if (.not. is_designator(c, e)) cycle
                if (found) then
                    d = dummy_for(c, q, args, j)
                    if (d >= 1 .and. d <= q%nargs) then
                        if (iand(q%args(d)%access, ACC_W) == 0) cycle
                    end if
                end if
                call add_defined(base_name_of(c, e))
            end do
        end subroutine add_actuals
    end subroutine race_definitions

    integer function definitions(r, name) result(n)
        type(race_ctx_t), intent(in) :: r
        character(len=*), intent(in) :: name
        integer :: at

        n = 0
        at = 1
        do
            if (at > len(r%defined)) return
            if (index(r%defined(at:), ' '//name//' ') == 0) return
            n = n + 1
            at = at + index(r%defined(at:), ' '//name//' ') + len(name)
        end do
    end function definitions

    function race_name(name, copy) result(text)
        character(len=*), intent(in) :: name
        integer, intent(in) :: copy
        character(len=:), allocatable :: text

        text = 'i'//achar(iachar('0') + copy)//'_'//trim(sanitize(lower(name)))
    end function race_name

    recursive subroutine loop_range(c, p, s, r, node, copy, line, smt)
        !! Range of the index of loop node in iteration copy.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(race_ctx_t), intent(inout) :: r
        integer, intent(in) :: node, copy, line
        type(smt_t), intent(inout) :: smt
        character(len=:), allocatable :: v, lo, hi
        integer :: value, sym

        select type (n => c%arena%entries(node)%node)
        type is (do_loop_node)
            v = smt_symbol(smt, race_name(n%var_name, copy), NEG, POS)
            lo = race_term(c, p, s, r, n%start_expr_index, copy, n%line, smt)
            hi = race_term(c, p, s, r, n%end_expr_index, copy, n%line, smt)
            value = 1
            sym = 0
            if (n%step_expr_index > 0) call aff_static(c, p, n%step_expr_index, sym, value)
            if (sym /= 0) then
                ! A step of unknown sign bounds the index by both ends.
                smt%facts = smt%facts//'(assert (or (and (<= '//lo//' '//v//') (<= '// &
                    v//' '//hi//')) (and (<= '//hi//' '//v//') (<= '//v//' '//lo// &
                    '))))'//new_line('a')
            else if (value > 0) then
                smt%facts = smt%facts//'(assert (and (<= '//lo//' '//v//') (<= '//v// &
                    ' '//hi//')))'//new_line('a')
                if (value > 1) smt%facts = smt%facts//'(assert (= (mod (- '//v//' '// &
                    lo//') '//itoa(value)//') 0))'//new_line('a')
            else if (value < 0) then
                smt%facts = smt%facts//'(assert (and (<= '//hi//' '//v//') (<= '//v// &
                    ' '//lo//')))'//new_line('a')
                if (value < -1) smt%facts = smt%facts//'(assert (= (mod (- '//lo//' '// &
                    v//') '//itoa(-value)//') 0))'//new_line('a')
            end if
        class default
            continue
        end select
    end subroutine loop_range

    recursive subroutine subscript_range(c, p, s, r, e, copy, line, smt, lo, hi)
        !! Lowest and highest index subscript e selects in iteration copy.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(race_ctx_t), intent(inout) :: r
        integer, intent(in) :: e, copy, line
        type(smt_t), intent(inout) :: smt
        character(len=:), allocatable, intent(out) :: lo, hi

        lo = ''
        hi = ''
        if (has(c, e)) then
            select type (n => c%arena%entries(e)%node)
            type is (range_expression_node)
                if (n%start_index > 0) lo = race_term(c, p, s, r, n%start_index, copy, &
                    line, smt)
                if (n%end_index > 0) hi = race_term(c, p, s, r, n%end_index, copy, &
                    line, smt)
            type is (array_bounds_node)
                if (n%lower_bound_index > 0) lo = race_term(c, p, s, r, &
                    n%lower_bound_index, copy, line, smt)
                if (n%upper_bound_index > 0) hi = race_term(c, p, s, r, &
                    n%upper_bound_index, copy, line, smt)
            class default
                lo = race_term(c, p, s, r, e, copy, line, smt)
                hi = lo
            end select
        end if
        ! An omitted bound is the same bound of the array in both iterations.
        if (len(lo) == 0) lo = smt_symbol(smt, 'lb'//itoa(e), NEG, POS)
        if (len(hi) == 0) hi = smt_symbol(smt, 'ub'//itoa(e), NEG, POS)
    end subroutine subscript_range

    recursive function race_term(c, p, s, r, e, copy, line, smt) result(text)
        !! Integer expression e evaluated at source line line in iteration
        !! copy: names the loop does not define are the same in both
        !! iterations, loop indices range over their loop, a private scalar
        !! assigned once before line is its assigned value, arrays the loop
        !! does not define are functions, and anything else is unknown.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(race_ctx_t), intent(inout) :: r
        integer, intent(in) :: e, copy, line
        type(smt_t), intent(inout) :: smt
        character(len=:), allocatable :: text, a, b, name
        integer :: value, k, ios

        r%depth = r%depth + 1
        text = unknown_term(r, smt)
        if (r%depth > 24 .or. .not. has(c, e)) then
            r%depth = r%depth - 1
            return
        end if
        select type (n => c%arena%entries(e)%node)
        type is (literal_node)
            if (allocated(n%value)) then
                if (verify(trim(n%value), '0123456789') == 0) then
                    read (n%value, *, iostat=ios) value
                    if (ios == 0) text = smt_int(value)
                end if
            end if
        type is (identifier_node)
            text = race_name_term(c, p, s, r, lower(n%name), copy, line, smt)
        type is (binary_op_node)
            if (allocated(n%operator)) then
                b = race_term(c, p, s, r, n%right_index, copy, line, smt)
                if (n%left_index <= 0) then
                    if (trim(n%operator) == '-') text = '(- '//b//')'
                    if (trim(n%operator) == '+') text = b
                else
                    a = race_term(c, p, s, r, n%left_index, copy, line, smt)
                    select case (trim(n%operator))
                    case ('+', '-', '*')
                        text = '('//trim(n%operator)//' '//a//' '//b//')'
                    case ('/')
                        text = fortran_div(a, b)
                    case default
                        continue
                    end select
                end if
            end if
        type is (call_or_subscript_node)
            name = lower(trim(n%name))
            if (n%base_expr_index > 0) then
                if (definitions(r, base_name_of(c, e)) == 0) &
                    text = array_term(designator_path(c, e), n%arg_indices)
            else if (tracked(p, name) > 0) then
                if (definitions(r, name) == 0) text = array_term(name, n%arg_indices)
            else if ((name == 'min' .or. name == 'max') .and. allocated(n%arg_indices)) then
                if (size(n%arg_indices) >= 2) then
                    text = race_term(c, p, s, r, arg_value(c, n%arg_indices(1)), copy, &
                        line, smt)
                    do k = 2, size(n%arg_indices)
                        b = race_term(c, p, s, r, arg_value(c, n%arg_indices(k)), copy, &
                            line, smt)
                        text = '(ite ('//merge('>=', '<=', name == 'max')//' '//text// &
                            ' '//b//') '//text//' '//b//')'
                    end do
                end if
            else if (name == 'mod' .and. allocated(n%arg_indices)) then
                if (size(n%arg_indices) == 2) then
                    a = race_term(c, p, s, r, arg_value(c, n%arg_indices(1)), copy, line, &
                        smt)
                    b = race_term(c, p, s, r, arg_value(c, n%arg_indices(2)), copy, line, &
                        smt)
                    text = '(- '//a//' (* '//b//' '//fortran_div(a, b)//'))'
                end if
            else if (name == 'size' .and. allocated(n%arg_indices)) then
                if (definitions(r, base_name_of(c, arg_value(c, n%arg_indices(1)))) &
                    == 0) then
                    a = 'size_'//trim(sanitize(designator_path(c, &
                        arg_value(c, n%arg_indices(1)))))
                    if (size(n%arg_indices) > 1) a = a//'_'// &
                        trim(sanitize(source_text_of(c, arg_value(c, n%arg_indices(2)))))
                    text = smt_symbol(smt, a, 0, POS)
                end if
            end if
        type is (component_access_node)
            if (definitions(r, base_name_of(c, e)) == 0) text = smt_symbol(smt, &
                'c_'//trim(sanitize(designator_path(c, e))), NEG, POS)
        class default
            continue
        end select
        r%depth = r%depth - 1
    contains
        function array_term(path, args) result(app)
            !! An array the loop does not define: a function of its subscripts.
            character(len=*), intent(in) :: path
            integer, allocatable, intent(in) :: args(:)
            character(len=:), allocatable :: app, fn, sig
            integer :: j

            app = unknown_term(r, smt)
            if (.not. allocated(args)) return
            if (size(args) == 0 .or. any_range(c, args)) return
            fn = 'a_'//trim(sanitize(path))//'_'//itoa(size(args))
            app = '('//fn
            sig = ''
            do j = 1, size(args)
                app = app//' '//race_term(c, p, s, r, arg_value(c, args(j)), copy, line, &
                    smt)
                sig = sig//' Int'
            end do
            app = app//')'
            if (index(smt%decls, '(declare-fun '//fn//' ') == 0) smt%decls = &
                smt%decls//'(declare-fun '//fn//' ('//trim(adjustl(sig))//') Int)'// &
                new_line('a')
        end function array_term
    end function race_term

    recursive function race_name_term(c, p, s, r, name, copy, line, smt) result(text)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(race_ctx_t), intent(inout) :: r
        character(len=*), intent(in) :: name
        integer, intent(in) :: copy, line
        type(smt_t), intent(inout) :: smt
        character(len=:), allocatable :: text
        integer :: v, k, node, last, m
        character(len=:), allocatable :: var

        text = unknown_term(r, smt)
        v = tracked(p, name)
        if (v > 0) then
            if (p%vars(v)%has_value) then
                text = smt_int(p%vars(v)%value)
                return
            end if
        end if
        do m = 1, r%nloop
            select type (n => c%arena%entries(r%loops(m))%node)
            type is (do_loop_node)
                if (lower(n%var_name) == name) then
                    text = race_name(name, copy)
                    return
                end if
            class default
                continue
            end select
        end do
        if (definitions(r, name) == 0) then
            ! The same value in both iterations.
            call state_ensure(s, p%vars, p%nv)
            if (v > 0) then
                text = smt_symbol(smt, 'v_'//trim(sanitize(name)), s%lo(v), s%hi(v))
            else
                text = smt_symbol(smt, 'v_'//trim(sanitize(name)), NEG, POS)
            end if
            return
        end if
        if (definitions(r, name) /= 1) return
        ! The index of the one inner loop that defines it, evaluated inside it.
        node = 0
        do k = 1, c%arena%entry_count
            if (.not. allocated(c%arena%entries(k)%node)) cycle
            if (c%arena%entries(k)%node%line < r%first .or. &
                c%arena%entries(k)%node%line > r%last) cycle
            select type (n => c%arena%entries(k)%node)
            type is (do_loop_node)
                if (allocated(n%var_name)) then
                    if (lower(n%var_name) == name) node = k
                end if
            class default
                continue
            end select
        end do
        if (node > 0) then
            call do_extent(c, node_line(c, node), last, var)
            if (line <= node_line(c, node) .or. line >= last) return
            text = smt_symbol(smt, race_name(name, copy), NEG, POS)
            if (index(smt%facts, '; range '//text//new_line('a')) == 0) then
                smt%facts = smt%facts//'; range '//text//new_line('a')
                call loop_range(c, p, s, r, node, copy, line, smt)
            end if
            return
        end if
        ! A private scalar assigned once, on every path to line.
        if (v == 0) return
        do k = 1, size(r%assigns)
            select type (n => c%arena%entries(r%assigns(k))%node)
            type is (assignment_node)
                if (base_name_of(c, n%target_index) /= name) cycle
                if (.not. private_line(c, node_line(c, r%assigns(k)), name)) return
                if (.not. dominates(c, node_line(c, r%assigns(k)), line)) return
                text = race_term(c, p, s, r, n%value_index, copy, &
                    node_line(c, r%assigns(k)), smt)
                return
            class default
                continue
            end select
        end do
    end function race_name_term

    logical function private_line(c, line, name)
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: line
        character(len=*), intent(in) :: name

        private_line = .false.
        if (line < 1 .or. line > size(c%priv_line)) return
        private_line = index(c%priv_line(line)%s, ' '//name//' ') > 0 .or. &
            index(c%priv_line(line)%s, ' * ') > 0
    end function private_line

    logical function dominates(c, from, to)
        !! The statement at line from runs before line to in every pass that
        !! reaches to: to follows from in the same block, and from is no
        !! single-line IF.
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: from, to
        character(len=:), allocatable :: t
        integer :: l, depth

        dominates = .false.
        if (from >= to .or. from < 1 .or. to > size(c%lines)) return
        t = ' '//code_words(c%lines(from)%s)//' '
        if (index(t, ' if ') == 1 .or. index(t, ' where ') == 1) return
        depth = 0
        do l = from + 1, to - 1
            t = ' '//code_words(c%lines(l)%s)//' '
            if (index(t, ' end ') == 1 .or. index(t, ' enddo ') == 1 .or. &
                index(t, ' endif ') == 1) then
                depth = depth - 1
                if (depth < 0) return
            else if (index(t, ' else ') == 1 .or. index(t, ' elseif ') == 1 .or. &
                index(t, ' case ') == 1 .or. index(t, ' elsewhere ') == 1 .or. &
                index(t, ' type is ') == 1 .or. index(t, ' class ') == 1 .or. &
                index(t, ' rank ') == 1) then
                if (depth == 0) return
            else if (len(do_variable(c%lines(l)%s)) > 0 .or. &
                index(t, ' do while ') == 1 .or. trim(t) == 'do' .or. &
                index(t, ' select ') == 1 .or. index(t, ' block ') == 1 .or. &
                index(t, ' associate ') == 1 .or. index(t, ' critical ') == 1 .or. &
                (index(t, ' if ') == 1 .and. index(t, ' then ') == len(t) - 5)) then
                depth = depth + 1
            end if
        end do
        dominates = depth >= 0
    end function dominates

    function unknown_term(r, smt) result(text)
        type(race_ctx_t), intent(inout) :: r
        type(smt_t), intent(inout) :: smt
        character(len=:), allocatable :: text

        r%fresh = r%fresh + 1
        text = smt_symbol(smt, 'u'//itoa(r%fresh), NEG, POS)
    end function unknown_term

    function fortran_div(a, b) result(text)
        !! Integer division truncating toward zero (F2018 10.1.5.2.2).
        character(len=*), intent(in) :: a, b
        character(len=:), allocatable :: text

        text = '(ite (>= (* '//a//' '//b//') 0) (div (abs '//a//') (abs '//b// &
            ')) (- (div (abs '//a//') (abs '//b//'))))'
    end function fortran_div

    recursive function designator_path(c, e) result(path)
        !! `op%rowptr` for op%rowptr(i), the name for a plain variable.
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: e
        character(len=:), allocatable :: path

        path = ''
        if (.not. has(c, e)) return
        select type (n => c%arena%entries(e)%node)
        type is (identifier_node)
            path = lower(n%name)
        type is (call_or_subscript_node)
            if (n%base_expr_index > 0) then
                path = designator_path(c, n%base_expr_index)
                select type (b => c%arena%entries(n%base_expr_index)%node)
                type is (component_access_node)
                    continue
                class default
                    path = path//'%'//lower(trim(n%name))
                end select
            else
                path = lower(n%name)
            end if
        type is (component_access_node)
            path = designator_path(c, n%base_expr_index)
            if (allocated(n%component_name)) path = path//'%'// &
                lower(trim(n%component_name))
        class default
            continue
        end select
    end function designator_path

    function source_text_of(c, e) result(text)
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: e
        character(len=:), allocatable :: text

        text = itoa(e)
        if (.not. has(c, e)) return
        select type (n => c%arena%entries(e)%node)
        type is (literal_node)
            if (allocated(n%value)) text = trim(n%value)
        type is (identifier_node)
            text = lower(n%name)
        class default
            continue
        end select
    end function source_text_of

    logical function in_concurrent(c, at)
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: at
        integer :: l

        in_concurrent = .false.
        l = node_line(c, at)
        if (l < 1 .or. l > size(c%conc_line)) return
        in_concurrent = c%conc_line(l)
    end function in_concurrent

    logical function is_private_at(c, at, name)
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: at
        character(len=*), intent(in) :: name
        integer :: l

        is_private_at = .false.
        l = node_line(c, at)
        if (l < 1 .or. l > size(c%priv_line)) return
        ! The index of the parallel loop is private as well.
        is_private_at = index(c%priv_line(l)%s, ' '//trim(name)//' ') > 0 .or. &
            index(c%priv_line(l)%s, ' * ') > 0 .or. c%par_var_line(l)%s == trim(name)
    end function is_private_at

    logical function declared_inside(c, p, v)
        !! A variable of a BLOCK inside the region is private to each thread.
        type(file_ctx_t), intent(in) :: c
        type(proc_ctx_t), intent(in) :: p
        integer, intent(in) :: v
        integer :: l

        declared_inside = .false.
        l = p%vars(v)%block_line
        if (l < 1 .or. l > size(c%par_line)) return
        declared_inside = c%par_line(l)
    end function declared_inside

    logical function in_parallel(c, at)
        !! Node at lies in an OpenMP parallel region outside any construct
        !! that serialises it.
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: at
        integer :: l

        in_parallel = .false.
        l = node_line(c, at)
        if (l < 1 .or. l > size(c%par_line)) return
        in_parallel = c%par_line(l) .and. .not. c%prot_line(l)
    end function in_parallel

    recursive logical function injective_in(c, p, e, name) result(yes)
        !! e is an injective function of variable name: name, +/- e, e +/- t
        !! and t * e with t free of name, t a nonzero constant for products.
        type(file_ctx_t), intent(in) :: c
        type(proc_ctx_t), intent(in) :: p
        integer, intent(in) :: e
        character(len=*), intent(in) :: name
        integer :: value, sym

        yes = .false.
        if (.not. has(c, e)) return
        select type (n => c%arena%entries(e)%node)
        type is (identifier_node)
            yes = lower(n%name) == name
        type is (binary_op_node)
            if (.not. allocated(n%operator)) return
            if (n%left_index <= 0) then
                yes = injective_in(c, p, n%right_index, name)
                return
            end if
            select case (trim(n%operator))
            case ('+', '-')
                yes = (injective_in(c, p, n%left_index, name) .and. &
                    .not. mentions(c, n%right_index, name)) .or. &
                    (injective_in(c, p, n%right_index, name) .and. &
                    .not. mentions(c, n%left_index, name))
            case ('*')
                call aff_static(c, p, n%left_index, sym, value)
                if (sym == 0 .and. value /= 0) then
                    yes = injective_in(c, p, n%right_index, name)
                    return
                end if
                call aff_static(c, p, n%right_index, sym, value)
                if (sym == 0 .and. value /= 0) yes = injective_in(c, p, n%left_index, &
                    name)
            case default
                return
            end select
        class default
            return
        end select
    end function injective_in

    logical function injective_in_any(c, p, subs, names) result(yes)
        !! Some subscript is injective in one of the blank-separated names.
        type(file_ctx_t), intent(in) :: c
        type(proc_ctx_t), intent(in) :: p
        integer, intent(in) :: subs(:)
        character(len=*), intent(in) :: names
        integer :: k, at, finish

        yes = .false.
        at = 1
        do while (at < len_trim(names))
            at = at + verify(names(at:), ' ') - 1
            finish = index(names(at:), ' ')
            if (finish == 0) finish = len(names) - at + 2
            do k = 1, size(subs)
                if (injective_in(c, p, subs(k), names(at:at + finish - 2))) then
                    yes = .true.
                    return
                end if
            end do
            at = at + finish
        end do
    end function injective_in_any

    recursive logical function mentions(c, e, name) result(yes)
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: e
        character(len=*), intent(in) :: name
        integer :: k

        yes = .false.
        if (.not. has(c, e)) return
        select type (n => c%arena%entries(e)%node)
        type is (identifier_node)
            yes = lower(n%name) == name
            return
        class default
            continue
        end select
        if (.not. allocated(c%arena%entries(e)%child_indices)) return
        do k = 1, min(c%arena%entries(e)%child_count, &
            size(c%arena%entries(e)%child_indices))
            if (mentions(c, c%arena%entries(e)%child_indices(k), name)) then
                yes = .true.
                return
            end if
        end do
    end function mentions

    recursive subroutine stmt_call(c, p, s, n, i)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(subroutine_call_node), intent(in) :: n
        integer, intent(in) :: i
        character(len=:), allocatable :: name
        integer, allocatable :: args(:)

        name = ''
        if (allocated(n%name)) name = lower(trim(n%name))
        if (allocated(n%arg_indices)) then
            args = n%arg_indices
        else
            allocate (args(0))
        end if
        if (name == 'move_alloc') then
            call call_move_alloc(c, p, s, args, i)
        else if (is_intrinsic_subroutine(name) .and. resolve(c, p, name) == 0) then
            call call_intrinsic_sub(c, p, s, name, args, i)
        else
            call call_procedure(c, p, s, name, args, i)
        end if
    end subroutine stmt_call

    recursive subroutine call_move_alloc(c, p, s, args, at)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: args(:), at
        integer :: from, to, k

        if (size(args) < 2) return
        ! Components moved between derived objects leave the objects alone.
        from = whole_var(c, p, arg_value(c, args(1)))
        to = whole_var(c, p, arg_value(c, args(2)))
        if (from == 0) call designator_subscripts(c, p, s, arg_value(c, args(1)))
        if (to == 0) call designator_subscripts(c, p, s, arg_value(c, args(2)))
        if (from > 0 .and. to > 0) then
            ! Pointers associated with from become associated with to.
            do k = 1, s%n
                if (s%pt(k) == from) s%pt(k) = to
            end do
            if (s%pt(to) /= 0) call target_freed(s, to, .true.)
            s%al(to) = s%al(from)
            s%elb(:, to) = s%elb(:, from)
            s%elo(:, to) = s%elo(:, from)
            s%eub(:, to) = s%eub(:, from)
            s%euo(:, to) = s%euo(:, from)
        else if (to > 0) then
            s%al(to) = AL_T
        end if
        if (from > 0) then
            s%al(from) = AL_U
            call touch(p, from, ACC_W)
            call race_write(c, p, s, from, at)
        end if
        if (to > 0) then
            s%df(to) = DF_D
            call touch(p, to, ACC_W)
            call race_write(c, p, s, to, at)
        end if
    end subroutine call_move_alloc

    integer function arg_value(c, a)
        !! The expression of an actual argument, without its keyword.
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: a

        arg_value = a
        if (.not. has(c, a)) return
        select type (n => c%arena%entries(a)%node)
        type is (assignment_node)
            ! An assignment in an argument list is a keyword argument.
            arg_value = n%value_index
        class default
            continue
        end select
    end function arg_value

    function arg_keyword(c, a) result(key)
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: a
        character(len=:), allocatable :: key

        key = ''
        if (.not. has(c, a)) return
        select type (n => c%arena%entries(a)%node)
        type is (assignment_node)
            if (.not. has(c, n%target_index)) return
            select type (t => c%arena%entries(n%target_index)%node)
            type is (identifier_node)
                key = lower(t%name)
            class default
                continue
            end select
        class default
            continue
        end select
    end function arg_keyword

    recursive subroutine call_intrinsic_sub(c, p, s, name, args, at)
        !! Intrinsic subroutines read expressions and define variables; their
        !! status arguments are error status.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        character(len=*), intent(in) :: name
        integer, intent(in) :: args(:), at
        integer :: k, e, v
        character(len=:), allocatable :: key

        do k = 1, size(args)
            e = arg_value(c, args(k))
            key = arg_keyword(c, args(k))
            v = whole_var(c, p, e)
            if (v > 0) then
                if (is_status_keyword(key) .or. (len(key) == 0 .and. &
                    intrinsic_status_position(name, k))) then
                    call status_set(c, p, s, v, at, .false.)
                else if (is_input_argument(name, k, key)) then
                    call walk_expr(c, p, s, e)
                else
                    call define(c, p, s, v, at)
                    ! c_f_pointer associates its pointer argument.
                    if (stateful(p%vars(v))) s%al(v) = AL_T
                end if
            else if (is_designator(c, e) .and. .not. is_input_argument(name, k, key) &
                .and. .not. is_status_keyword(key)) then
                ! An element or section the intrinsic defines.
                call define_designator(c, p, s, e, at)
            else
                call walk_expr(c, p, s, e)
            end if
        end do
    end subroutine call_intrinsic_sub

    subroutine define_designator(c, p, s, e, at)
        !! The variable, element or section designated by e is defined at at;
        !! subscripts are evaluated.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: e, at
        integer :: v
        integer, allocatable :: subs(:)

        v = whole_var(c, p, e)
        if (v > 0) then
            call define(c, p, s, v, at)
            return
        end if
        if (.not. is_designator(c, e)) return
        v = tracked(p, base_name_of(c, e))
        call designator_subscripts(c, p, s, e)
        if (v == 0) return
        call subscripts_of(c, e, subs)
        call define(c, p, s, v, at, subs=subs)
    end subroutine define_designator

    pure logical function is_input_argument(name, position, key)
        character(len=*), intent(in) :: name, key
        integer, intent(in) :: position

        select case (trim(name))
        case ('get_command_argument')
            is_input_argument = position == 1 .or. key == 'number'
        case ('get_environment_variable')
            is_input_argument = position == 1 .or. position == 5 .or. &
                key == 'name' .or. key == 'trim_name'
        case ('execute_command_line')
            is_input_argument = position == 1 .or. position == 2 .or. &
                key == 'command' .or. key == 'wait'
        case ('random_seed')
            is_input_argument = key == 'put'
        case ('c_f_pointer', 'c_f_procpointer')
            is_input_argument = position /= 2
            if (len(key) > 0) is_input_argument = key /= 'fptr'
        case ('mvbits')
            is_input_argument = position /= 4 .and. key /= 'to'
        case ('cpu_time', 'date_and_time', 'system_clock', 'random_number', &
              'get_command')
            is_input_argument = .false.
        case default
            is_input_argument = .true.
        end select
    end function is_input_argument

    integer function whole_var(c, p, e)
        type(file_ctx_t), intent(in) :: c
        type(proc_ctx_t), intent(in) :: p
        integer, intent(in) :: e

        whole_var = 0
        if (.not. has(c, e)) return
        select type (n => c%arena%entries(e)%node)
        type is (identifier_node)
            whole_var = tracked(p, n%name)
        class default
            continue
        end select
    end function whole_var

    recursive subroutine stmt_allocate(c, p, s, n, at)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(allocate_statement_node), intent(in) :: n
        integer, intent(in) :: at
        integer :: k, v, e

        if (n%source_expr_index > 0) call walk_expr(c, p, s, n%source_expr_index)
        if (n%mold_expr_index > 0) call walk_reference(c, p, s, n%mold_expr_index)
        if (.not. allocated(n%var_indices)) return
        do k = 1, size(n%var_indices)
            e = n%var_indices(k)
            call allocate_shape(c, p, s, e)
            v = comp_var(c, p, e)
            if (v > 0) then
                call alloc_component(c, p, s, e, at)
                call state_ensure(s, p%vars, p%nv)
                if (n%stat_var_index <= 0 .and. s%al(v) == AL_A) call report(c, p, &
                    SAFETY_ALLOC_DEFINITE, at, strip_at(p%vars(v)%name)// &
                    ' is already allocated here')
                s%al(v) = AL_A
                cycle
            end if
            v = tracked(p, base_name_of(c, e))
            if (v == 0) then
                call alloc_component(c, p, s, e, at)
                cycle
            end if
            if (.not. p%vars(v)%is_alloc .and. .not. p%vars(v)%is_ptr) cycle
            call private_copy(c, p, s, v, at)
            if (p%vars(v)%is_alloc .and. n%stat_var_index <= 0 .and. &
                is_component_free(c, e)) then
                if (s%al(v) == AL_A) then
                    call report(c, p, SAFETY_ALLOC_DEFINITE, at, p%vars(v)%name// &
                        ' is already allocated here')
                else if (iand(s%al(v), AL_A) /= 0 .and. &
                    iand(s%al(v), ior(AL_E, AL_T)) == 0) then
                    call report(c, p, SAFETY_ALLOC_MAYBE, at, p%vars(v)%name// &
                        ' may already be allocated here')
                end if
            end if
            if (.not. is_component_free(c, e)) cycle
            s%al(v) = AL_A
            if (p%vars(v)%is_ptr) then
                s%pt(v) = 0
                s%pdg(v) = 0
            end if
            call touch(p, v, ACC_W)
            call race_write(c, p, s, v, at)
            call set_extents(c, p, s, v, e)
            if (p%vars(v)%track_def) s%df(v) = DF_U
            s%tg(1, v) = NOSYM
        end do
        if (n%stat_var_index > 0) &
            call status_set(c, p, s, whole_var(c, p, n%stat_var_index), at, .false.)
        if (n%errmsg_var_index > 0) &
            call define_var(c, p, s, whole_var(c, p, n%errmsg_var_index), at)
    end subroutine stmt_allocate

    subroutine private_copy(c, p, s, v, at)
        !! v is allocated or freed at node at. In a parallel region whose
        !! PRIVATE or FIRSTPRIVATE clause names it, that is the thread's copy,
        !! and the original keeps its state after the region.
        type(file_ctx_t), intent(in) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: v, at
        integer :: line, last, k

        line = node_line(c, at)
        if (line < 1 .or. line > size(c%copy_line)) return
        if (c%region(line) == 0) return
        if (index(c%copy_line(line)%s, ' '//lower(strip_at(p%vars(v)%name))//' ') == 0) &
            return
        last = line
        do k = line + 1, size(c%region)
            if (c%region(k) /= c%region(line)) exit
            last = k
        end do
        if (.not. allocated(p%rest_v)) allocate (p%rest_v(0), p%rest_end(0), p%rest_al(0))
        do k = 1, p%nrest
            if (p%rest_v(k) == v .and. p%rest_end(k) == last) return
        end do
        call state_ensure(s, p%vars, p%nv)
        p%rest_v = [p%rest_v(1:p%nrest), v]
        p%rest_end = [p%rest_end(1:p%nrest), last]
        p%rest_al = [p%rest_al(1:p%nrest), s%al(v)]
        p%nrest = p%nrest + 1
    end subroutine private_copy

    subroutine restore_originals(p, s, line)
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: line
        integer :: k, keep

        if (line < 1) return
        if (.not. s%live) return
        call state_ensure(s, p%vars, p%nv)
        keep = 0
        do k = 1, p%nrest
            if (line > p%rest_end(k)) then
                s%al(p%rest_v(k)) = p%rest_al(k)
            else
                keep = keep + 1
                p%rest_v(keep) = p%rest_v(k)
                p%rest_end(keep) = p%rest_end(k)
                p%rest_al(keep) = p%rest_al(k)
            end if
        end do
        p%nrest = keep
    end subroutine restore_originals

    recursive subroutine alloc_component(c, p, s, e, at)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: e, at

        if (.not. has(c, e)) return
        select type (n => c%arena%entries(e)%node)
        type is (component_access_node)
            call write_component(c, p, s, n%base_expr_index, at)
        type is (call_or_subscript_node)
            if (n%base_expr_index > 0) then
                if (allocated(n%arg_indices)) then
                    call write_component(c, p, s, n%base_expr_index, at, n%arg_indices)
                else
                    call write_component(c, p, s, n%base_expr_index, at)
                end if
            end if
        class default
            continue
        end select
    end subroutine alloc_component

    recursive logical function is_component_free(c, e) result(free)
        !! The designator names a whole variable or its elements, not a
        !! component.
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: e

        free = .true.
        if (.not. has(c, e)) return
        select type (n => c%arena%entries(e)%node)
        type is (component_access_node)
            free = .false.
        type is (call_or_subscript_node)
            free = n%base_expr_index <= 0
        type is (array_slice_node)
            free = is_component_free(c, n%array_index)
        type is (range_subscript_node)
            free = is_component_free(c, n%base_expr_index)
        class default
            continue
        end select
    end function is_component_free

    subroutine define_var(c, p, s, v, at)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: v, at

        if (v > 0) call define(c, p, s, v, at)
    end subroutine define_var

    recursive subroutine allocate_shape(c, p, s, e)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: e
        integer :: k

        if (.not. has(c, e)) return
        select type (n => c%arena%entries(e)%node)
        type is (call_or_subscript_node)
            if (allocated(n%arg_indices)) then
                do k = 1, size(n%arg_indices)
                    call walk_subscript(c, p, s, n%arg_indices(k))
                end do
            end if
        type is (array_slice_node)
            do k = 1, n%num_dimensions
                call walk_subscript(c, p, s, n%bounds_indices(k))
            end do
        type is (component_access_node)
            call allocate_shape(c, p, s, n%base_expr_index)
        class default
            continue
        end select
    end subroutine allocate_shape

    subroutine set_extents(c, p, s, v, e)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: v, e
        integer :: k

        s%elb(:, v) = NOSYM
        s%eub(:, v) = NOSYM
        if (.not. has(c, e)) return
        select type (n => c%arena%entries(e)%node)
        type is (call_or_subscript_node)
            if (.not. allocated(n%arg_indices)) return
            do k = 1, min(size(n%arg_indices), MAXDIM)
                call dim_extent(c, p, s, n%arg_indices(k), s%elb(k, v), s%elo(k, v), &
                    s%eub(k, v), s%euo(k, v))
            end do
        type is (array_slice_node)
            do k = 1, min(n%num_dimensions, MAXDIM)
                call dim_extent(c, p, s, n%bounds_indices(k), s%elb(k, v), &
                    s%elo(k, v), s%eub(k, v), s%euo(k, v))
            end do
        class default
            continue
        end select
    end subroutine set_extents

    subroutine dim_extent(c, p, s, d, lb, lbo, ub, ubo)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: d
        integer, intent(out) :: lb, lbo, ub, ubo

        lb = 0
        lbo = 1
        ub = NOSYM
        ubo = 0
        if (.not. has(c, d)) then
            lb = NOSYM
            return
        end if
        select type (n => c%arena%entries(d)%node)
        type is (range_expression_node)
            if (n%start_index > 0) call affine(c, p, s, n%start_index, lb, lbo)
            if (n%end_index > 0) then
                call affine(c, p, s, n%end_index, ub, ubo)
            else
                lb = NOSYM
            end if
        type is (array_bounds_node)
            if (n%lower_bound_index > 0) call affine(c, p, s, n%lower_bound_index, &
                lb, lbo)
            if (n%upper_bound_index > 0) call affine(c, p, s, n%upper_bound_index, &
                ub, ubo)
        type is (assignment_node)
            lb = NOSYM
        class default
            call affine(c, p, s, d, ub, ubo)
        end select
    end subroutine dim_extent

    recursive subroutine extents_from_rhs(c, p, s, v, rhs)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: v, rhs
        integer :: w

        w = whole_var(c, p, rhs)
        if (w == 0 .or. w == v) return
        if (p%vars(w)%rank /= p%vars(v)%rank) return
        s%elb(:, v) = s%elb(:, w)
        s%elo(:, v) = s%elo(:, w)
        s%eub(:, v) = s%eub(:, w)
        s%euo(:, v) = s%euo(:, w)
    end subroutine extents_from_rhs

    recursive subroutine stmt_deallocate(c, p, s, n, at)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(deallocate_statement_node), intent(in) :: n
        integer, intent(in) :: at
        integer :: k, v

        if (.not. allocated(n%var_indices)) return
        do k = 1, size(n%var_indices)
            if (.not. is_component_free(c, n%var_indices(k))) then
                call alloc_component(c, p, s, n%var_indices(k), at)
                v = comp_var(c, p, n%var_indices(k))
                if (v > 0) then
                    call state_ensure(s, p%vars, p%nv)
                    if (n%stat_var_index <= 0 .and. s%al(v) == AL_U) call report(c, p, &
                        SAFETY_ALLOC_DEFINITE, at, strip_at(p%vars(v)%name)// &
                        ' is deallocated but not allocated')
                    s%al(v) = AL_U
                end if
                cycle
            end if
            v = tracked(p, base_name_of(c, n%var_indices(k)))
            if (v == 0) cycle
            if (.not. stateful(p%vars(v))) cycle
            if (p%vars(v)%is_ptr) then
                call deallocate_pointer(c, p, s, v, at, n%stat_var_index > 0)
                cycle
            end if
            call private_copy(c, p, s, v, at)
            call target_freed(s, v, .true.)
            if (n%stat_var_index <= 0) then
                if (s%al(v) == AL_U) then
                    call report(c, p, SAFETY_ALLOC_DEFINITE, at, p%vars(v)%name// &
                        ' is deallocated but not allocated')
                else if (iand(s%al(v), AL_U) /= 0 .and. iand(s%al(v), AL_T) == 0) then
                    call report(c, p, SAFETY_ALLOC_MAYBE, at, p%vars(v)%name// &
                        ' is deallocated but may not be allocated')
                end if
            end if
            s%al(v) = AL_U
            call touch(p, v, ACC_W)
            call race_write(c, p, s, v, at)
        end do
        if (n%stat_var_index > 0) &
            call status_set(c, p, s, whole_var(c, p, n%stat_var_index), at, .false.)
    end subroutine stmt_deallocate

    subroutine deallocate_pointer(c, p, s, v, at, has_stat)
        !! DEALLOCATE of a pointer frees its target, which must have been
        !! allocated through a pointer; other pointers to it dangle.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: v, at
        logical, intent(in) :: has_stat
        integer :: q

        if (.not. has_stat .and. p%sound) then
            if (s%al(v) == AL_U) then
                call report(c, p, SAFETY_LIFETIME_DEFINITE, at, 'pointer '// &
                    p%vars(v)%name//' is deallocated but not associated')
            else if (s%pt(v) > 0 .and. s%pdg(v) == PT_VALID) then
                if (.not. p%vars(s%pt(v))%is_ptr) call report(c, p, &
                    SAFETY_LIFETIME_DEFINITE, at, 'pointer '//p%vars(v)%name// &
                    ' is deallocated but points to '//p%vars(s%pt(v))%name// &
                    ', which was not allocated through a pointer')
            end if
        end if
        do q = 1, s%n
            if (q == v) cycle
            if (s%pt(q) /= 0 .and. s%pt(q) == s%pt(v)) s%pdg(q) = PT_DANGLING
        end do
        call target_freed(s, v, .true.)
        s%al(v) = AL_U
        s%pt(v) = 0
        s%pdg(v) = 0
        call touch(p, v, ACC_W)
        call race_write(c, p, s, v, at)
    end subroutine deallocate_pointer

    ! ------------------------------------------------------------------
    ! Control flow
    ! ------------------------------------------------------------------

    recursive subroutine stmt_if(c, p, s, n)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(if_node), intent(in) :: n
        type(fstate_t) :: rest, branch, joined
        integer :: k

        call walk_expr(c, p, s, n%condition_index)
        branch = s
        call refine(c, p, branch, n%condition_index, .true.)
        if (allocated(n%then_body_indices)) call walk_block(c, p, branch, &
            n%then_body_indices)
        joined = branch
        rest = s
        call refine(c, p, rest, n%condition_index, .false.)
        if (allocated(n%elseif_blocks)) then
            do k = 1, size(n%elseif_blocks)
                if (.not. rest%live) exit
                call walk_expr(c, p, rest, n%elseif_blocks(k)%condition_index)
                branch = rest
                call refine(c, p, branch, n%elseif_blocks(k)%condition_index, .true.)
                if (allocated(n%elseif_blocks(k)%body_indices)) call walk_block(c, p, &
                    branch, n%elseif_blocks(k)%body_indices)
                call state_join(joined, branch, p%vars, p%nv)
                call refine(c, p, rest, n%elseif_blocks(k)%condition_index, .false.)
            end do
        end if
        if (allocated(n%else_body_indices)) then
            if (rest%live) call walk_block(c, p, rest, n%else_body_indices)
        end if
        call state_join(joined, rest, p%vars, p%nv)
        s = joined
    end subroutine stmt_if

    recursive subroutine stmt_select_case(c, p, s, n)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(select_case_node), intent(in) :: n
        type(fstate_t) :: joined, branch
        integer :: k
        logical :: has_default

        call walk_expr(c, p, s, n%selector_index)
        joined%live = .false.
        has_default = .false.
        if (allocated(n%case_indices)) then
            do k = 1, size(n%case_indices)
                branch = s
                if (.not. has(c, n%case_indices(k))) cycle
                select type (b => c%arena%entries(n%case_indices(k))%node)
                type is (case_block_node)
                    if (allocated(b%body_indices)) call walk_block(c, p, branch, &
                        b%body_indices)
                type is (case_default_node)
                    has_default = .true.
                    if (allocated(b%body_indices)) call walk_block(c, p, branch, &
                        b%body_indices)
                class default
                    continue
                end select
                call state_join(joined, branch, p%vars, p%nv)
            end do
        end if
        if (n%default_index > 0 .and. has(c, n%default_index)) then
            branch = s
            select type (b => c%arena%entries(n%default_index)%node)
            type is (case_default_node)
                has_default = .true.
                if (allocated(b%body_indices)) call walk_block(c, p, branch, &
                    b%body_indices)
            class default
                continue
            end select
            call state_join(joined, branch, p%vars, p%nv)
        end if
        if (.not. has_default) call state_join(joined, s, p%vars, p%nv)
        s = joined
    end subroutine stmt_select_case

    recursive subroutine stmt_select_type(c, p, s, n)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(select_type_node), intent(in) :: n
        type(fstate_t) :: joined, branch
        integer :: k

        call walk_reference(c, p, s, n%selector_index)
        joined = s
        if (allocated(n%guard_indices)) then
            do k = 1, size(n%guard_indices)
                branch = s
                if (.not. has(c, n%guard_indices(k))) cycle
                select type (b => c%arena%entries(n%guard_indices(k))%node)
                type is (type_guard_block_node)
                    if (allocated(b%body_indices)) call walk_block(c, p, branch, &
                        b%body_indices)
                class default
                    continue
                end select
                call state_join(joined, branch, p%vars, p%nv)
            end do
        end if
        if (n%default_index > 0 .and. has(c, n%default_index)) then
            branch = s
            select type (b => c%arena%entries(n%default_index)%node)
            type is (type_guard_block_node)
                if (allocated(b%body_indices)) call walk_block(c, p, branch, &
                    b%body_indices)
            class default
                continue
            end select
            call state_join(joined, branch, p%vars, p%nv)
        end if
        s = joined
    end subroutine stmt_select_type

    recursive subroutine stmt_select_rank(c, p, s, n)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(select_rank_node), intent(in) :: n
        type(fstate_t) :: joined, branch
        integer :: k

        call walk_reference(c, p, s, n%selector_index)
        joined = s
        if (allocated(n%rank_indices)) then
            do k = 1, size(n%rank_indices)
                branch = s
                if (.not. has(c, n%rank_indices(k))) cycle
                select type (b => c%arena%entries(n%rank_indices(k))%node)
                type is (rank_block_node)
                    if (allocated(b%body_indices)) call walk_block(c, p, branch, &
                        b%body_indices)
                class default
                    continue
                end select
                call state_join(joined, branch, p%vars, p%nv)
            end do
        end if
        s = joined
    end subroutine stmt_select_rank

    subroutine push_loop(p, label)
        type(proc_ctx_t), intent(inout) :: p
        character(len=*), intent(in) :: label
        type(loop_t), allocatable :: grown(:)

        if (p%nloop == size(p%loops)) then
            allocate (grown(2*size(p%loops)))
            grown(1:p%nloop) = p%loops(1:p%nloop)
            call move_alloc(grown, p%loops)
        end if
        p%nloop = p%nloop + 1
        p%loops(p%nloop)%label = lower(trim(label))
        p%loops(p%nloop)%brk%live = .false.
        p%loops(p%nloop)%cont%live = .false.
    end subroutine push_loop

    subroutine stmt_exit(p, s, label, is_exit)
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        character(len=:), allocatable, intent(in) :: label
        logical, intent(in) :: is_exit
        integer :: k, target

        target = p%nloop
        if (allocated(label)) then
            if (len_trim(label) > 0) then
                do k = p%nloop, 1, -1
                    if (p%loops(k)%label == lower(trim(label))) then
                        target = k
                        exit
                    end if
                end do
            end if
        end if
        if (target < 1) then
            ! EXIT from a named non-loop construct: continue conservatively.
            return
        end if
        if (is_exit) then
            call state_join(p%loops(target)%brk, s, p%vars, p%nv)
        else
            call state_join(p%loops(target)%cont, s, p%vars, p%nv)
        end if
        call state_dead(s)
    end subroutine stmt_exit

    function construct_label(c, i) result(label)
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: i
        character(len=:), allocatable :: label

        label = ''
        if (allocated(c%arena%entries(i)%node%construct_name)) &
            label = c%arena%entries(i)%node%construct_name
    end function construct_label

    recursive subroutine loop_body(c, p, s, body, head, after_cond, label, entry_fix, &
            empty, trip)
        !! Fixed point of a loop body: s is the state before the loop; on
        !! return s is the state after it. head refines the state at the top
        !! of each iteration (loop variable ranges, DO WHILE condition);
        !! after_cond adds the exit through a false DO WHILE condition.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: body(:)
        integer, intent(in) :: head, after_cond
        character(len=*), intent(in) :: label
        type(fstate_t), intent(in) :: entry_fix
        integer, intent(in), optional :: empty(:)
        !! Bounds of a counted loop as affine forms, for trip guards.
        integer, intent(in), optional :: trip(4)
        type(fstate_t) :: top, iter, previous, out, zero, ran
        logical :: saved
        integer :: round, k

        saved = p%report
        p%report = .false.
        top = entry_fix
        call widen_assigned(c, p, top, body)
        do round = 1, 6
            previous = top
            iter = top
            call push_loop(p, label)
            call walk_block(c, p, iter, body)
            call state_join(iter, p%loops(p%nloop)%cont, p%vars, p%nv)
            p%nloop = p%nloop - 1
            call loop_head(c, p, iter, head, entry_fix)
            call state_join(top, iter, p%vars, p%nv)
            if (state_equal(top, previous)) exit
            if (round == 5) then
                do k = 1, top%n
                    top%al(k) = ior(top%al(k), AL_T)
                end do
            end if
        end do
        p%report = saved
        iter = top
        call push_loop(p, label)
        call walk_block(c, p, iter, body)
        call state_join(iter, p%loops(p%nloop)%cont, p%vars, p%nv)
        out = p%loops(p%nloop)%brk
        p%nloop = p%nloop - 1
        zero = s
        if (present(empty)) then
            ! Zero trips over the extent of an array: the array is empty and
            ! so has nothing left undefined.
            if (zero%live) then
                call state_ensure(zero, p%vars, p%nv)
                do k = 1, size(empty)
                    zero%df(empty(k)) = DF_D
                end do
            end if
        end if
        if (after_cond > 0) then
            ! DO WHILE: leaves when the condition is false at any head.
            call state_join(zero, iter, p%vars, p%nv)
            call refine(c, p, zero, after_cond, .false.)
            call state_join(out, zero, p%vars, p%nv)
        else if (after_cond == 0) then
            ! Counted DO: zero trips or completion of the last iteration.
            ran = out
            call state_join(ran, iter, p%vars, p%nv)
            call state_join(zero, iter, p%vars, p%nv)
            call state_join(out, zero, p%vars, p%nv)
            if (present(trip)) call guard_trips(out, ran, s, trip)
        else if (after_cond == -2) then
            ! Counted DO with at least one trip.
            call state_join(out, iter, p%vars, p%nv)
        end if
        s = out
    end subroutine loop_body

    subroutine guard_trips(out, ran, before, trip)
        !! Variables defined on every path through a loop that runs but not
        !! before it are defined whenever a loop with the same bounds runs.
        type(fstate_t), intent(inout) :: out
        type(fstate_t), intent(in) :: ran, before
        integer, intent(in) :: trip(4)
        integer :: k

        if (trip(1) == NOSYM .or. .not. out%live .or. .not. ran%live) return
        do k = 1, min(out%n, ran%n, before%n)
            if (iand(out%df(k), DF_U) == 0) cycle
            if (iand(ran%df(k), DF_U) /= 0) cycle
            if (out%tg(1, k) /= NOSYM) cycle
            out%tg(:, k) = trip
        end do
    end subroutine guard_trips

    subroutine loop_head(c, p, s, head, entry_fix)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: head
        type(fstate_t), intent(in) :: entry_fix

        if (.not. s%live) return
        if (head > 0) then
            s%lo(head) = entry_fix%lo(head)
            s%hi(head) = entry_fix%hi(head)
            s%sub(head) = entry_fix%sub(head)
            s%suo(head) = entry_fix%suo(head)
        else if (head < 0) then
            call refine(c, p, s, -head, .true.)
        end if
    end subroutine loop_head

    recursive subroutine widen_assigned(c, p, s, body)
        !! Integer variables assigned in a loop body lose their range at the
        !! loop head, so the fixed point needs no interval widening.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: body(:)
        integer :: k, v

        do k = 1, size(body)
            if (.not. has(c, body(k))) cycle
            select type (n => c%arena%entries(body(k))%node)
            type is (assignment_node)
                v = tracked(p, base_name_of(c, n%target_index))
                if (v > 0) then
                    s%lo(v) = NEG
                    s%hi(v) = POS
                    call invalidate(s, v)
                end if
            class default
                call widen_children(c, p, s, body(k))
            end select
        end do
    end subroutine widen_assigned

    recursive subroutine widen_children(c, p, s, i)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: i
        integer :: k, v

        if (.not. has(c, i)) return
        select type (n => c%arena%entries(i)%node)
        type is (assignment_node)
            v = tracked(p, base_name_of(c, n%target_index))
            if (v > 0) then
                s%lo(v) = NEG
                s%hi(v) = POS
                call invalidate(s, v)
            end if
            return
        type is (do_loop_node)
            v = tracked(p, n%var_name)
            if (v > 0) then
                s%lo(v) = NEG
                s%hi(v) = POS
                call invalidate(s, v)
            end if
        type is (read_statement_node)
            call widen_reads(c, p, s, n%var_indices)
        type is (subroutine_call_node)
            call widen_reads(c, p, s, n%arg_indices)
        class default
            continue
        end select
        if (.not. allocated(c%arena%entries(i)%child_indices)) return
        do k = 1, min(c%arena%entries(i)%child_count, &
            size(c%arena%entries(i)%child_indices))
            call widen_children(c, p, s, c%arena%entries(i)%child_indices(k))
        end do
    end subroutine widen_children

    subroutine widen_reads(c, p, s, list)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, allocatable, intent(in) :: list(:)
        integer :: k, v

        if (.not. allocated(list)) return
        do k = 1, size(list)
            v = tracked(p, base_name_of(c, arg_value(c, list(k))))
            if (v > 0) then
                s%lo(v) = NEG
                s%hi(v) = POS
                call invalidate(s, v)
            end if
        end do
    end subroutine widen_reads

    recursive subroutine stmt_do(c, p, s, n)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(do_loop_node), intent(in) :: n
        type(fstate_t) :: entry, probe
        integer :: v, lo1, hi1, lo2, hi2, sym, off, step, hstep, k
        integer :: trip(4)
        integer, allocatable :: body(:)
        logical :: infinite, runs

        if (allocated(n%body_indices)) then
            body = n%body_indices
        else
            allocate (body(0))
        end if
        infinite = n%start_expr_index <= 0 .and. n%end_expr_index <= 0
        trip(1) = NOSYM
        runs = .false.
        v = 0
        if (allocated(n%var_name)) v = tracked(p, n%var_name)
        if (.not. infinite) then
            call walk_expr(c, p, s, n%start_expr_index)
            call walk_expr(c, p, s, n%end_expr_index)
            if (n%step_expr_index > 0) call walk_expr(c, p, s, n%step_expr_index)
        end if
        entry = s
        if (v > 0) then
            call define(c, p, entry, v, n%start_expr_index, loop_var=.true.)
            step = 1
            hstep = 1
            if (n%step_expr_index > 0) call interval(c, p, s, n%step_expr_index, &
                step, hstep)
            call interval(c, p, s, n%start_expr_index, lo1, hi1)
            call interval(c, p, s, n%end_expr_index, lo2, hi2)
            if (step >= 1 .and. step /= NEG) then
                runs = hi1 /= POS .and. lo2 /= NEG .and. hi1 <= lo2
                ! The loop runs exactly when start <= end; variables a loop
                ! with the same bounds defined are defined in its body.
                call affine(c, p, s, n%start_expr_index, trip(1), trip(2))
                call affine(c, p, s, n%end_expr_index, trip(3), trip(4))
                if (trip(3) == NOSYM) trip(1) = NOSYM
                if (trip(1) /= NOSYM) then
                    ! Bounds whose variables the body assigns hold only at entry.
                    probe = s
                    call state_ensure(probe, p%vars, p%nv)
                    if (trip(1) > 0) probe%lo(trip(1)) = 0
                    if (trip(3) > 0) probe%lo(trip(3)) = 0
                    call widen_assigned(c, p, probe, body)
                    if (trip(1) > 0) then
                        if (probe%lo(trip(1)) /= 0) trip(1) = NOSYM
                    end if
                    if (trip(3) > 0) then
                        if (probe%lo(trip(3)) /= 0) trip(1) = NOSYM
                    end if
                end if
                if (trip(1) /= NOSYM) then
                    call state_ensure(entry, p%vars, p%nv)
                    do k = 1, entry%n
                        if (iand(entry%df(k), DF_U) == 0) cycle
                        if (any(entry%tg(:, k) /= trip)) cycle
                        entry%df(k) = iand(entry%df(k), not(DF_U))
                        if (entry%df(k) == 0) entry%df(k) = DF_D
                    end do
                end if
                entry%lo(v) = lo1
                entry%hi(v) = hi2
                call affine(c, p, s, n%end_expr_index, sym, off)
                if (sym > 0) then
                    entry%sub(v) = sym
                    entry%suo(v) = off
                    ! A trip happens only when the bound reaches the start.
                    if (sym /= v .and. lo1 /= NEG) entry%lo(sym) = &
                        max(entry%lo(sym), sat_add(lo1, -off))
                end if
                if (entry%lo(v) > entry%hi(v)) call state_dead(entry)
            else if (hstep <= -1 .and. hstep /= POS) then
                entry%lo(v) = lo2
                entry%hi(v) = hi1
            end if
        end if
        if (infinite) then
            call loop_body(c, p, s, body, v, -1, construct_label(c, i_of(n)), entry)
        else if (runs) then
            call loop_body(c, p, s, body, v, -2, construct_label(c, i_of(n)), entry)
        else
            call loop_body(c, p, s, body, v, 0, construct_label(c, i_of(n)), entry, &
                empty_over(c, p, s, n), trip)
        end if
        if (v > 0 .and. s%live) then
            s%lo(v) = NEG
            s%hi(v) = POS
            call invalidate(s, v)
        end if
    contains
        integer function i_of(node)
            type(do_loop_node), intent(in) :: node

            i_of = node_index(c, node%line, node%column)
        end function i_of
    end subroutine stmt_do

    function empty_over(c, p, s, n) result(list)
        !! Arrays whose extent the counted loop runs over: `do i = 1, size(x)`
        !! or bounds equal to an extent of the array. Zero trips mean they are
        !! empty.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(do_loop_node), intent(in) :: n
        integer, allocatable :: list(:)
        integer :: s1, o1, s2, o2, d, v, x

        allocate (list(0))
        ! With a positive step the loop runs zero times exactly when
        ! start > end, as with step 1.
        if (n%step_expr_index > 0) then
            call aff_static(c, p, n%step_expr_index, s1, o1)
            if (s1 /= 0 .or. o1 < 1) return
        end if
        if (.not. has(c, n%end_expr_index)) return
        call affine(c, p, s, n%start_expr_index, s1, o1)
        select type (e => c%arena%entries(n%end_expr_index)%node)
        type is (call_or_subscript_node)
            if (lower(e%name) == 'size' .and. allocated(e%arg_indices)) then
                if (size(e%arg_indices) <= 2) then
                    if (.not. (s1 == 0 .and. o1 == 1)) return
                    x = whole_var(c, p, arg_value(c, e%arg_indices(1)))
                    if (x > 0) then
                        if (p%vars(x)%rank > 0) list = [x]
                    end if
                end if
            end if
        class default
            continue
        end select
        call affine(c, p, s, n%end_expr_index, s2, o2)
        if (s2 == NOSYM .and. s1 == 0 .and. o1 == 1) then
            call declared_over(n%end_expr_index)
            return
        end if
        if (s1 == NOSYM .or. s2 == NOSYM .or. s2 == 0) return
        call state_ensure(s, p%vars, p%nv)
        do v = 1, p%nv
            if (p%vars(v)%rank == 0) cycle
            if (any(list == v)) cycle
            do d = 1, min(p%vars(v)%rank, MAXDIM)
                if (s%eub(d, v) == s2 .and. s%euo(d, v) == o2 .and. &
                    s%elb(d, v) == s1 .and. s%elo(d, v) == o1) then
                    list = [list, v]
                    exit
                end if
            end do
        end do
    contains
        subroutine declared_over(last)
            !! Explicit-shape arrays declared with lower bound 1 and an upper
            !! bound that is the same entry-invariant expression as last.
            integer, intent(in) :: last
            character(len=:), allocatable :: text

            if (.not. invariant(c, p, last)) return
            text = canon(c, p, last)
            do v = 1, p%nv
                if (p%vars(v)%rank == 0 .or. any(list == v)) cycle
                do d = 1, min(p%vars(v)%rank, MAXDIM)
                    if (p%vars(v)%dubx(d) <= 0) cycle
                    if (.not. invariant(c, p, p%vars(v)%dubx(d))) cycle
                    if (canon(c, p, p%vars(v)%dubx(d)) /= text) cycle
                    list = [list, v]
                    exit
                end do
            end do
        end subroutine declared_over
    end function empty_over

    recursive logical function invariant(c, p, e) result(yes)
        !! e has the same value throughout the procedure: built from integer
        !! literals, named constants, non-pointer intent(in) scalars and their
        !! non-pointer components, and shape inquiries of arrays whose shape
        !! is fixed, by + - * / min and max.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        integer, intent(in) :: e
        integer :: v, k
        character(len=:), allocatable :: name, path

        yes = .false.
        if (.not. has(c, e)) return
        select type (n => c%arena%entries(e)%node)
        type is (literal_node)
            if (allocated(n%value)) yes = verify(trim(n%value), '0123456789') == 0
        type is (identifier_node)
            v = lookup(p, n%name)
            if (v == 0) return
            yes = fixed_scalar(v)
        type is (binary_op_node)
            if (.not. allocated(n%operator) .or. n%left_index <= 0) return
            select case (trim(n%operator))
            case ('+', '-', '*', '/')
                yes = invariant(c, p, n%left_index)
                if (yes) yes = invariant(c, p, n%right_index)
            case default
                continue
            end select
        type is (call_or_subscript_node)
            if (n%base_expr_index > 0 .or. .not. allocated(n%arg_indices)) return
            name = lower(trim(n%name))
            if (lookup(p, name) > 0 .or. .not. is_intrinsic_function(name)) return
            if (resolve(c, p, name) > 0 .or. size(n%arg_indices) == 0) return
            select case (name)
            case ('min', 'max')
                do k = 1, size(n%arg_indices)
                    if (.not. invariant(c, p, arg_value(c, n%arg_indices(k)))) return
                end do
                yes = .true.
            case ('size', 'lbound', 'ubound')
                if (size(n%arg_indices) > 2) return
                if (len(arg_keyword(c, n%arg_indices(1))) > 0) return
                v = whole_var(c, p, n%arg_indices(1))
                if (v == 0) return
                if (p%vars(v)%rank == 0 .or. p%vars(v)%is_alloc .or. &
                    p%vars(v)%is_ptr .or. p%vars(v)%ambiguous) return
                yes = .true.
                if (size(n%arg_indices) == 2) &
                    yes = invariant(c, p, arg_value(c, n%arg_indices(2)))
            case default
                continue
            end select
        type is (component_access_node)
            path = designator_path(c, e)
            if (index(path, '%') == 0) return
            if (index(path, '%') /= index(path, '%', back=.true.)) return
            if (.not. has(c, n%base_expr_index)) return
            select type (b => c%arena%entries(n%base_expr_index)%node)
            type is (identifier_node)
                v = lookup(p, b%name)
            class default
                return
            end select
            if (v == 0) return
            if (.not. fixed_scalar(v)) return
            yes = component_kind(c, p%vars(v)%type_name, path(index(path, '%') + 1:)) &
                == 0
        class default
            continue
        end select
    contains
        logical function fixed_scalar(w)
            integer, intent(in) :: w

            fixed_scalar = .false.
            if (p%vars(w)%rank /= 0 .or. p%vars(w)%ambiguous) return
            if (p%vars(w)%is_param .or. p%vars(w)%has_value) then
                fixed_scalar = .true.
                return
            end if
            if (p%vars(w)%kind /= VK_DUMMY .or. p%vars(w)%is_ptr) return
            if (.not. allocated(p%vars(w)%intent)) return
            fixed_scalar = p%vars(w)%intent == 'in'
        end function fixed_scalar
    end function invariant

    recursive function canon(c, p, e) result(text)
        !! Text of an invariant expression for comparing two of them; size of
        !! a rank-1 array names its dimension.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        integer, intent(in) :: e
        character(len=:), allocatable :: text
        integer :: k, v

        text = '?'//itoa(e)
        if (.not. has(c, e)) return
        select type (n => c%arena%entries(e)%node)
        type is (literal_node)
            text = trim(n%value)
        type is (identifier_node)
            text = lower(trim(n%name))
        type is (binary_op_node)
            text = '('//canon(c, p, n%left_index)//trim(n%operator)// &
                canon(c, p, n%right_index)//')'
        type is (call_or_subscript_node)
            text = lower(trim(n%name))//'('
            do k = 1, size(n%arg_indices)
                if (k > 1) text = text//','
                text = text//canon(c, p, arg_value(c, n%arg_indices(k)))
            end do
            if (size(n%arg_indices) == 1 .and. text /= 'min(' .and. text /= 'max(') then
                v = whole_var(c, p, n%arg_indices(1))
                if (v > 0) then
                    if (p%vars(v)%rank == 1) text = text//',1'
                end if
            end if
            text = text//')'
        type is (component_access_node)
            text = designator_path(c, e)
        class default
            continue
        end select
    end function canon

    integer function node_index(c, line, column)
        !! Arena index of the DO node at a source position (for its label).
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: line, column
        integer :: k

        node_index = 1
        do k = 1, c%arena%entry_count
            if (.not. allocated(c%arena%entries(k)%node)) cycle
            if (c%arena%entries(k)%node%line /= line) cycle
            if (c%arena%entries(k)%node%column /= column) cycle
            select type (n => c%arena%entries(k)%node)
            type is (do_loop_node)
                node_index = k
                return
            type is (do_while_node)
                node_index = k
                return
            class default
                continue
            end select
        end do
    end function node_index

    recursive subroutine stmt_do_while(c, p, s, n)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(do_while_node), intent(in) :: n
        type(fstate_t) :: entry
        integer, allocatable :: body(:)

        if (allocated(n%body_indices)) then
            body = n%body_indices
        else
            allocate (body(0))
        end if
        call walk_expr(c, p, s, n%condition_index)
        entry = s
        call refine(c, p, entry, n%condition_index, .true.)
        call loop_body(c, p, s, body, -n%condition_index, n%condition_index, &
            construct_label(c, node_index(c, n%line, n%column)), entry)
    end subroutine stmt_do_while

    recursive subroutine stmt_forall(c, p, s, n)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(forall_node), intent(in) :: n
        type(fstate_t) :: taken
        integer :: k

        if (allocated(n%lower_bound_indices)) call walk_list(c, p, s, &
            n%lower_bound_indices)
        if (allocated(n%upper_bound_indices)) call walk_list(c, p, s, &
            n%upper_bound_indices)
        if (allocated(n%index_names)) then
            do k = 1, size(n%index_names)
                if (tracked(p, n%index_names(k)) > 0) &
                    call define(c, p, s, tracked(p, n%index_names(k)), 0, &
                        loop_var=.true.)
            end do
        end if
        if (n%has_mask) call walk_expr(c, p, s, n%mask_expr_index)
        taken = s
        if (allocated(n%body_indices)) call walk_block(c, p, taken, n%body_indices)
        call state_join(s, taken, p%vars, p%nv)
    end subroutine stmt_forall

    recursive subroutine stmt_where(c, p, s, n)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(where_node), intent(in) :: n
        type(fstate_t) :: taken
        integer :: k

        call walk_expr(c, p, s, n%mask_expr_index)
        taken = s
        if (allocated(n%where_body_indices)) call walk_block(c, p, taken, &
            n%where_body_indices)
        call state_join(s, taken, p%vars, p%nv)
        if (.not. allocated(n%elsewhere_clauses)) return
        do k = 1, size(n%elsewhere_clauses)
            if (n%elsewhere_clauses(k)%mask_index > 0) &
                call walk_expr(c, p, s, n%elsewhere_clauses(k)%mask_index)
            taken = s
            if (allocated(n%elsewhere_clauses(k)%body_indices)) call walk_block(c, p, &
                taken, n%elsewhere_clauses(k)%body_indices)
            call state_join(s, taken, p%vars, p%nv)
        end do
    end subroutine stmt_where

    recursive subroutine stmt_associate(c, p, s, n)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(associate_node), intent(in) :: n
        integer :: k, v, saved
        integer, allocatable :: subs(:)

        saved = p%nv
        if (allocated(n%associations)) then
            do k = 1, size(n%associations)
                call walk_reference(c, p, s, n%associations(k)%expr_index)
                v = tracked(p, base_name_of(c, n%associations(k)%expr_index))
                if (v > 0) then
                    if (stateful(p%vars(v))) call alloc_use(c, p, s, v, &
                        n%associations(k)%expr_index, 'associated')
                    ! The associate name may define the selector.
                    call subscripts_of(c, n%associations(k)%expr_index, subs)
                    if (size(subs) > 0) then
                        call define(c, p, s, v, n%associations(k)%expr_index, &
                            subs=subs, maybe=.true.)
                    else
                        call define(c, p, s, v, n%associations(k)%expr_index, &
                            maybe=.true.)
                    end if
                end if
                call add_var(p, n%associations(k)%name, '@assoc::'// &
                    n%associations(k)%name, VK_ASSOC, v)
            end do
        end if
        call state_ensure(s, p%vars, p%nv)
        if (allocated(n%body_indices)) call walk_block(c, p, s, n%body_indices)
        ! Associate names go out of scope; keep their slots but hide them.
        do k = saved + 1, p%nv
            p%vars(k)%name = '@'//p%vars(k)%name
        end do
    end subroutine stmt_associate

    ! ------------------------------------------------------------------
    ! I/O
    ! ------------------------------------------------------------------

    recursive subroutine stmt_read(c, p, s, n, at)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(read_statement_node), intent(in) :: n
        integer, intent(in) :: at
        integer :: k

        if (n%format_expr_index > 0) call walk_expr(c, p, s, n%format_expr_index)
        call io_specifiers(c, p, s, n%specifiers, at, .false.)
        if (allocated(n%var_indices)) then
            do k = 1, size(n%var_indices)
                call read_item(c, p, s, n%var_indices(k), at)
            end do
        end if
        if (n%iostat_var_index > 0 .and. .not. allocated(n%specifiers)) &
            call status_set(c, p, s, whole_var(c, p, n%iostat_var_index), at, .false.)
    end subroutine stmt_read

    recursive subroutine read_item(c, p, s, e, at)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: e, at
        integer :: k, v

        if (.not. has(c, e)) return
        select type (n => c%arena%entries(e)%node)
        type is (io_implied_do_node)
            v = 0
            if (allocated(n%var_name)) v = tracked(p, n%var_name)
            call walk_expr(c, p, s, n%start_expr_index)
            call walk_expr(c, p, s, n%end_expr_index)
            if (v > 0) call define(c, p, s, v, at, loop_var=.true.)
            if (allocated(n%object_indices)) then
                do k = 1, size(n%object_indices)
                    call read_item(c, p, s, n%object_indices(k), at)
                end do
            end if
        class default
            call write_target(c, p, s, e, at, .true., 0)
        end select
    end subroutine read_item

    recursive subroutine stmt_write(c, p, s, n, at)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(write_statement_node), intent(in) :: n
        integer, intent(in) :: at
        integer :: v

        if (n%format_expr_index > 0) call walk_expr(c, p, s, n%format_expr_index)
        call walk_list(c, p, s, n%arg_indices)
        call io_specifiers(c, p, s, n%specifiers, at, .false.)
        if (n%iostat_var_index > 0 .and. .not. allocated(n%specifiers)) &
            call status_set(c, p, s, whole_var(c, p, n%iostat_var_index), at, .false.)
        if (allocated(n%unit_spec)) then
            v = tracked(p, n%unit_spec)
            if (v > 0) call define(c, p, s, v, at)
        end if
    end subroutine stmt_write

    recursive subroutine io_specifiers(c, p, s, specs, at, inquire)
        !! IOSTAT is error status; IOMSG, NEWUNIT, SIZE and every INQUIRE
        !! result define their variable; the others are read.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(io_specifier_t), allocatable, intent(in) :: specs(:)
        integer, intent(in) :: at
        logical, intent(in) :: inquire
        integer :: k, v
        character(len=:), allocatable :: name

        if (.not. allocated(specs)) return
        do k = 1, size(specs)
            if (specs(k)%value_node_index <= 0) cycle
            name = ''
            if (allocated(specs(k)%name)) name = lower(trim(specs(k)%name))
            v = whole_var(c, p, specs(k)%value_node_index)
            if (name == 'iostat') then
                call status_set(c, p, s, v, at, .false.)
            else if (name == 'iomsg' .or. name == 'newunit' .or. name == 'size' .or. &
                (inquire .and. name /= 'unit' .and. name /= 'file' .and. &
                name /= 'id' .and. name /= 'err' .and. len(name) > 0)) then
                call define_designator(c, p, s, specs(k)%value_node_index, at)
            else if (name == 'err' .or. name == 'end' .or. name == 'eor') then
                ! Branches to labels make the flow unmodelled.
                p%sound = .false.
            else if (name == 'unit' .and. internal_unit(p, v)) then
                ! Internal file unit of an internal WRITE: defined.
                call define(c, p, s, v, at)
            else if (name == 'unit' .and. v == 0 .and. &
                internal_unit(p, tracked(p, base_name_of(c, specs(k)%value_node_index)))) then
                ! An element of a character array as internal unit.
                call define_designator(c, p, s, specs(k)%value_node_index, at)
            else
                call walk_expr(c, p, s, specs(k)%value_node_index)
            end if
        end do
    end subroutine io_specifiers

    logical function internal_unit(p, v)
        type(proc_ctx_t), intent(in) :: p
        integer, intent(in) :: v

        internal_unit = .false.
        if (v > 0) internal_unit = .not. p%vars(v)%is_int
    end function internal_unit

    ! ------------------------------------------------------------------
    ! Expressions
    ! ------------------------------------------------------------------

    recursive subroutine walk_expr(c, p, s, e)
        !! Evaluate expression e: every variable read must be allocated and
        !! defined, and every element index within bounds.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: e
        integer :: v, k

        if (.not. has(c, e)) return
        if (.not. s%live) return
        call state_ensure(s, p%vars, p%nv)
        select type (n => c%arena%entries(e)%node)
        type is (identifier_node)
            v = tracked(p, n%name)
            if (v > 0) call read_var(c, p, s, v, e, .true.)
        type is (literal_node)
            continue
        type is (binary_op_node)
            if (n%left_index > 0) call walk_expr(c, p, s, n%left_index)
            if (n%right_index > 0) call walk_expr(c, p, s, n%right_index)
        type is (call_or_subscript_node)
            call walk_call_or_subscript(c, p, s, n, e)
        type is (array_literal_node)
            call walk_list(c, p, s, n%element_indices)
        type is (component_access_node)
            v = comp_var(c, p, e)
            if (v > 0) call alloc_use(c, p, s, v, e, 'used')
            call walk_reference(c, p, s, n%base_expr_index)
        type is (array_slice_node)
            v = comp_var(c, p, e)
            if (v > 0) call alloc_use(c, p, s, v, e, 'used')
            v = tracked(p, base_name_of(c, n%array_index))
            if (v > 0) call read_var(c, p, s, v, e, .true.)
            do k = 1, n%num_dimensions
                call walk_subscript(c, p, s, n%bounds_indices(k))
            end do
        type is (range_subscript_node)
            v = tracked(p, base_name_of(c, n%base_expr_index))
            if (v > 0) call read_var(c, p, s, v, e, .true.)
            if (n%start_index > 0) call walk_expr(c, p, s, n%start_index)
            if (n%end_index > 0) call walk_expr(c, p, s, n%end_index)
        type is (range_expression_node)
            call walk_subscript(c, p, s, e)
        type is (array_bounds_node)
            call walk_subscript(c, p, s, e)
        type is (assignment_node)
            call walk_expr(c, p, s, n%value_index)
        type is (io_implied_do_node)
            call walk_expr(c, p, s, n%start_expr_index)
            call walk_expr(c, p, s, n%end_expr_index)
            v = 0
            if (allocated(n%var_name)) v = tracked(p, n%var_name)
            if (v > 0) call define(c, p, s, v, e, loop_var=.true.)
            call walk_list(c, p, s, n%object_indices)
        type is (do_loop_node)
            ! Implied DO of an array constructor.
            call walk_expr(c, p, s, n%start_expr_index)
            call walk_expr(c, p, s, n%end_expr_index)
            if (n%step_expr_index > 0) call walk_expr(c, p, s, n%step_expr_index)
            v = 0
            if (allocated(n%var_name)) v = tracked(p, n%var_name)
            if (v > 0) call define(c, p, s, v, e, loop_var=.true.)
            call walk_list(c, p, s, n%body_indices)
        class default
            call walk_children(c, p, s, e)
        end select
    end subroutine walk_expr

    recursive subroutine walk_children(c, p, s, e)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: e
        integer :: k

        if (.not. allocated(c%arena%entries(e)%child_indices)) return
        do k = 1, min(c%arena%entries(e)%child_count, &
            size(c%arena%entries(e)%child_indices))
            call walk_expr(c, p, s, c%arena%entries(e)%child_indices(k))
        end do
    end subroutine walk_children

    recursive subroutine walk_subscript(c, p, s, e)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: e

        if (.not. has(c, e)) return
        select type (n => c%arena%entries(e)%node)
        type is (range_expression_node)
            if (n%start_index > 0) call walk_expr(c, p, s, n%start_index)
            if (n%end_index > 0) call walk_expr(c, p, s, n%end_index)
            if (n%stride_index > 0) call walk_expr(c, p, s, n%stride_index)
        type is (array_bounds_node)
            if (n%lower_bound_index > 0) call walk_expr(c, p, s, n%lower_bound_index)
            if (n%upper_bound_index > 0) call walk_expr(c, p, s, n%upper_bound_index)
            if (n%stride_index > 0) call walk_expr(c, p, s, n%stride_index)
        class default
            call walk_expr(c, p, s, e)
        end select
    end subroutine walk_subscript

    recursive subroutine walk_reference(c, p, s, e)
        !! A designator whose value is not read (pointer target, associate
        !! selector, component base): subscripts are evaluated only.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: e
        integer :: k, v

        if (.not. has(c, e)) return
        select type (n => c%arena%entries(e)%node)
        type is (identifier_node)
            v = tracked(p, n%name)
            if (v > 0) call touch(p, v, ACC_R)
            if (v > 0) p%vars(v)%reads = p%vars(v)%reads + 1
            if (v > 0) call entry_use(p, s, v)
        type is (call_or_subscript_node)
            if (n%base_expr_index > 0) then
                call walk_reference(c, p, s, n%base_expr_index)
                if (allocated(n%arg_indices)) then
                    do k = 1, size(n%arg_indices)
                        call walk_subscript(c, p, s, n%arg_indices(k))
                    end do
                end if
                return
            end if
            v = tracked(p, n%name)
            if (v > 0 .and. allocated(n%arg_indices)) then
                call touch(p, v, ACC_R)
                call entry_use(p, s, v)
                if (stateful(p%vars(v))) call alloc_use(c, p, s, v, e, 'used')
                do k = 1, size(n%arg_indices)
                    call walk_subscript(c, p, s, n%arg_indices(k))
                end do
                call bounds_check(c, p, s, v, n%arg_indices, e)
            else
                call walk_expr(c, p, s, e)
            end if
        type is (component_access_node)
            call walk_reference(c, p, s, n%base_expr_index)
        type is (array_slice_node)
            do k = 1, n%num_dimensions
                call walk_subscript(c, p, s, n%bounds_indices(k))
            end do
        class default
            call walk_expr(c, p, s, e)
        end select
    end subroutine walk_reference

    recursive subroutine walk_call_or_subscript(c, p, s, n, e)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(call_or_subscript_node), intent(in) :: n
        integer, intent(in) :: e
        integer :: v, k, first
        character(len=:), allocatable :: name
        integer, allocatable :: args(:)

        name = lower(trim(n%name))
        if (allocated(n%arg_indices)) then
            args = n%arg_indices
        else
            allocate (args(0))
        end if
        if (n%base_expr_index > 0) then
            ! Component element or type-bound function of a derived object:
            ! a function may define its arguments and change the object.
            v = comp_var(c, p, e)
            if (v > 0) call alloc_use(c, p, s, v, e, 'used')
            call walk_reference(c, p, s, n%base_expr_index)
            if (data_component(c, p, e)) then
                do k = 1, size(args)
                    call walk_subscript(c, p, s, args(k))
                end do
                return
            end if
            k = tracked(p, base_name_of(c, n%base_expr_index))
            if (k > 0) call clobber(p, s, k)
            call unknown_call(c, p, s, name//'%', args, e, keep_globals=.true.)
            return
        end if
        v = tracked(p, name)
        if (v > 0) then
            ! Array element or substring.
            call read_var(c, p, s, v, e, .true.)
            do k = 1, size(args)
                call walk_subscript(c, p, s, args(k))
            end do
            if (p%vars(v)%rank > 0) call bounds_check(c, p, s, v, args, e)
            return
        end if
        if (lookup(p, name) > 0) then
            ! Associate name or ambiguous variable: subscripts only.
            do k = 1, size(args)
                call walk_subscript(c, p, s, args(k))
            end do
            return
        end if
        if (is_intrinsic_function(name) .and. resolve(c, p, name) == 0) then
            if (is_inquiry_function(name) .and. size(args) > 0) then
                first = arg_value(c, args(1))
                v = whole_var(c, p, first)
                if (v > 0) then
                    if (needs_allocation_only(name) .and. stateful(p%vars(v))) &
                        call alloc_use(c, p, s, v, e, 'inquired by '//name)
                    call touch(p, v, ACC_R)
                    p%vars(v)%reads = p%vars(v)%reads + 1
                    call mark_checked(s, v)
                else
                    v = comp_var(c, p, first)
                    if (v > 0 .and. needs_allocation_only(name)) &
                        call alloc_use(c, p, s, v, e, 'inquired by '//name)
                    call walk_reference(c, p, s, first)
                end if
                do k = 2, size(args)
                    call walk_expr(c, p, s, arg_value(c, args(k)))
                end do
            else
                do k = 1, size(args)
                    ! The MOLD of TRANSFER supplies only its type and shape.
                    if (name == 'transfer' .and. (k == 2 .or. &
                        arg_keyword(c, args(k)) == 'mold')) then
                        v = whole_var(c, p, arg_value(c, args(k)))
                        if (v > 0) then
                            call touch(p, v, ACC_R)
                            p%vars(v)%reads = p%vars(v)%reads + 1
                            cycle
                        end if
                        if (is_designator(c, arg_value(c, args(k)))) then
                            ! An element or section as MOLD: subscripts only.
                            call designator_subscripts(c, p, s, arg_value(c, args(k)))
                            cycle
                        end if
                    end if
                    call walk_expr(c, p, s, arg_value(c, args(k)))
                end do
            end if
            return
        end if
        call call_procedure(c, p, s, name, args, e)
    end subroutine walk_call_or_subscript

    subroutine read_var(c, p, s, v, at, whole, weak)
        !! Read of the value of variable v at node at; weak reads report at
        !! most the possible-use severity.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: v, at
        logical, intent(in) :: whole
        logical, intent(in), optional :: weak

        call state_ensure(s, p%vars, p%nv)
        call touch(p, v, ACC_R)
        p%vars(v)%reads = p%vars(v)%reads + 1
        call mark_checked(s, v)
        if (stateful(p%vars(v))) call alloc_use(c, p, s, v, at, 'used')
        if (.not. p%vars(v)%track_def .or. .not. whole) return
        if (iand(s%df(v), DF_E) /= 0 .and. p%report) p%vars(v)%reads_entry = .true.
        if (iand(s%df(v), DF_U) == 0) return
        if (.not. p%sound) return
        if (p%vars(v)%reported_def) return
        if (s%df(v) == DF_U .and. .not. present(weak)) then
            call report(c, p, SAFETY_UNDEF_DEFINITE, at, p%vars(v)%name// &
                ' is used before it is defined')
        else
            call report(c, p, SAFETY_UNDEF_MAYBE, at, p%vars(v)%name// &
                ' may be used before it is defined')
        end if
        if (p%report) p%vars(v)%reported_def = .true.
        s%df(v) = DF_D
    end subroutine read_var

    subroutine entry_use(p, s, v)
        !! v may be read later through another name (associate, pointer,
        !! component, a procedure without summary): its entry value counts
        !! as read for the summary.
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: v

        call state_ensure(s, p%vars, p%nv)
        if (iand(s%df(v), DF_E) /= 0 .and. p%report) p%vars(v)%reads_entry = .true.
    end subroutine entry_use

    subroutine alloc_use(c, p, s, v, at, what)
        !! v must be allocated at node at.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: v, at
        character(len=*), intent(in) :: what
        integer :: bits

        call state_ensure(s, p%vars, p%nv)
        bits = s%al(v)
        if (iand(bits, AL_T) /= 0) then
            s%al(v) = AL_A
            return
        end if
        if (iand(bits, AL_E) /= 0 .and. p%report .and. p%sound .and. &
            p%vars(v)%kind /= VK_LOCAL .and. p%vars(v)%is_alloc) then
            call proc_add_fact(p%summary%requires, p%summary%nreq, &
                summary_key(p%vars(v)), bits, '', loc_text(c, at))
            p%summary%requires(p%summary%nreq)%every_path = every_path(p)
        end if
        if (p%vars(v)%is_ptr) then
            call pointer_use(c, p, s, v, at, what)
            return
        end if
        if (iand(bits, AL_U) /= 0 .and. p%sound .and. .not. p%vars(v)%reported_alloc) &
            then
            if (bits == AL_U) then
                call report(c, p, SAFETY_ALLOC_DEFINITE, at, p%vars(v)%name// &
                    ' is '//what//' but not allocated')
            else
                call report(c, p, SAFETY_ALLOC_MAYBE, at, p%vars(v)%name// &
                    ' is '//what//' but may not be allocated')
            end if
            if (p%report) p%vars(v)%reported_alloc = .true.
        end if
        s%al(v) = AL_A
    end subroutine alloc_use

    subroutine touch(p, v, bits, sure)
        !! Variable v is accessed (bits ACC_R, ACC_W); the accesses sure
        !! (default bits) happen whenever this statement runs. Accesses on
        !! every execution of the procedure are kept for definite findings.
        type(proc_ctx_t), intent(inout) :: p
        integer, intent(in) :: v, bits
        integer, intent(in), optional :: sure

        if (.not. p%report) return
        p%vars(v)%access = ior(p%vars(v)%access, bits)
        if (.not. every_path(p)) return
        if (present(sure)) then
            p%vars(v)%must = ior(p%vars(v)%must, iand(sure, bits))
        else
            p%vars(v)%must = ior(p%vars(v)%must, bits)
        end if
    end subroutine touch

    logical function every_path(p)
        type(proc_ctx_t), intent(in) :: p

        every_path = p%cond == 0 .and. .not. p%may_left
    end function every_path

    subroutine pointer_use(c, p, s, v, at, what)
        !! Pointer v must be associated, with a target that still exists.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: v, at
        character(len=*), intent(in) :: what
        integer :: bits

        bits = s%al(v)
        if (iand(bits, AL_U) /= 0 .and. iand(bits, AL_T) == 0 .and. p%sound .and. &
            .not. p%vars(v)%reported_alloc) then
            if (bits == AL_U) then
                call report(c, p, SAFETY_LIFETIME_DEFINITE, at, 'pointer '// &
                    p%vars(v)%name//' is '//what//' but not associated')
            else
                call report(c, p, SAFETY_LIFETIME_MAYBE, at, 'pointer '// &
                    p%vars(v)%name//' is '//what//' but may not be associated')
            end if
            if (p%report) p%vars(v)%reported_alloc = .true.
        else if (iand(s%pdg(v), PT_DANGLING) /= 0 .and. p%sound .and. &
            .not. p%vars(v)%reported_alloc) then
            if (s%pdg(v) == PT_DANGLING) then
                call report(c, p, SAFETY_LIFETIME_DEFINITE, at, 'pointer '// &
                    p%vars(v)%name//' is '//what//' after its target was deallocated')
            else
                call report(c, p, SAFETY_LIFETIME_MAYBE, at, 'pointer '// &
                    p%vars(v)%name//' is '//what// &
                    ' but its target may have been deallocated')
            end if
            if (p%report) p%vars(v)%reported_alloc = .true.
        end if
        s%al(v) = AL_A
        if (s%pdg(v) /= 0) s%pdg(v) = PT_VALID
    end subroutine pointer_use

    subroutine target_freed(s, x, certain)
        !! Storage of x goes away: pointers associated with it dangle.
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: x
        logical, intent(in) :: certain
        integer :: q

        do q = 1, s%n
            if (q == x) cycle
            if (s%pt(q) /= x) cycle
            if (certain) then
                s%pdg(q) = PT_DANGLING
            else
                s%pdg(q) = ior(s%pdg(q), PT_DANGLING)
            end if
        end do
    end subroutine target_freed

    subroutine stmt_nullify(c, p, s, n, at)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(nullify_node), intent(in) :: n
        integer, intent(in) :: at
        integer :: k, v

        if (.not. allocated(n%pointer_indices)) return
        call state_ensure(s, p%vars, p%nv)
        do k = 1, size(n%pointer_indices)
            v = whole_var(c, p, n%pointer_indices(k))
            if (v == 0) then
                call write_target(c, p, s, n%pointer_indices(k), at, .false., 0)
                cycle
            end if
            s%al(v) = AL_U
            s%pt(v) = 0
            s%pdg(v) = 0
            s%df(v) = DF_D
            call touch(p, v, ACC_W)
            call race_write(c, p, s, v, at)
        end do
    end subroutine stmt_nullify

    recursive subroutine stmt_pointer_assign(c, p, s, n, at)
        !! p => t: association with t, or disassociation for null().
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(pointer_assignment_node), intent(in) :: n
        integer, intent(in) :: at
        integer :: v, t

        call walk_reference(c, p, s, n%target_index)
        v = whole_var(c, p, n%pointer_index)
        if (v == 0) then
            call write_target(c, p, s, n%pointer_index, at, .false., 0)
            return
        end if
        call state_ensure(s, p%vars, p%nv)
        call touch(p, v, ACC_W)
        s%df(v) = DF_D
        call race_write(c, p, s, v, at)
        if (is_null_call(c, n%target_index)) then
            s%al(v) = AL_U
            s%pt(v) = 0
            s%pdg(v) = 0
            return
        end if
        s%al(v) = AL_A
        s%pt(v) = 0
        s%pdg(v) = 0
        t = tracked(p, base_name_of(c, n%target_index))
        if (t == 0 .or. t == v) return
        if (p%vars(t)%is_ptr) then
            ! Association with the target of another pointer.
            s%pt(v) = s%pt(t)
            s%pdg(v) = s%pdg(t)
            if (s%pt(v) == 0 .and. p%vars(t)%kind /= VK_LOCAL) s%pt(v) = 0
            return
        end if
        s%pt(v) = t
        s%pdg(v) = PT_VALID
    end subroutine stmt_pointer_assign

    logical function is_null_call(c, e)
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: e

        is_null_call = .false.
        if (.not. has(c, e)) return
        select type (n => c%arena%entries(e)%node)
        type is (call_or_subscript_node)
            is_null_call = lower(n%name) == 'null' .and. n%base_expr_index <= 0
        type is (identifier_node)
            is_null_call = lower(n%name) == 'null'
        class default
            continue
        end select
    end function is_null_call

    logical function outlived_by(p, q, t)
        !! Target t ceases to exist when the procedure returns while pointer
        !! q survives it.
        type(proc_ctx_t), intent(in) :: p
        integer, intent(in) :: q, t

        outlived_by = .false.
        if (t <= 0) return
        if (p%root) return
        if (p%vars(t)%kind /= VK_LOCAL .or. p%vars(t)%is_save) return
        if (p%vars(t)%block_line > 0) return
        select case (p%vars(q)%kind)
        case (VK_GLOBAL, VK_RESULT, VK_HOST)
            outlived_by = .true.
        case (VK_DUMMY)
            outlived_by = p%vars(q)%intent /= 'in'
        case (VK_LOCAL)
            outlived_by = p%vars(q)%is_save
        end select
    end function outlived_by

    ! ------------------------------------------------------------------
    ! Contracts
    ! ------------------------------------------------------------------

    subroutine add_contract(p, ct)
        type(proc_ctx_t), intent(inout) :: p
        type(contract_t), intent(in) :: ct
        type(contract_t), allocatable :: grown(:)

        if (.not. allocated(p%contracts)) allocate (p%contracts(4))
        if (p%ncontract == size(p%contracts)) then
            allocate (grown(2*size(p%contracts)))
            grown(1:p%ncontract) = p%contracts(1:p%ncontract)
            call move_alloc(grown, p%contracts)
        end if
        p%ncontract = p%ncontract + 1
        p%contracts(p%ncontract) = ct
    end subroutine add_contract

    subroutine assume_requires(c, p, s)
        !! Inside the procedure its requirements hold on entry.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(binding_t) :: none
        integer :: k

        allocate (none%names(0), none%nodes(0))
        do k = 1, p%ncontract
            if (p%contracts(k)%kind /= 'require' .or. p%contracts(k)%root == 0) cycle
            call refine_contract(c, p, s, p%contracts(k), p%contracts(k)%root, &
                .true., none)
        end do
    end subroutine assume_requires

    subroutine check_ensures(c, p, u, s)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        integer, intent(in) :: u
        type(fstate_t), intent(inout) :: s
        type(binding_t) :: none
        integer :: k

        allocate (none%names(0), none%nodes(0))
        do k = 1, p%ncontract
            if (p%contracts(k)%kind /= 'ensure') cycle
            call judge_contract(c, p, s, p%contracts(k), none, c%units(u)%node, &
                'ensure('//p%contracts(k)%source//') of '//c%units(u)%name)
        end do
    end subroutine check_ensures

    subroutine body_contract(c, p, s, text, at)
        !! `!$fo assume(e)` restricts the state; `!$fo invariant(e)` must hold.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        character(len=*), intent(in) :: text
        integer, intent(in) :: at
        type(contract_t) :: ct
        type(binding_t) :: none
        logical :: found

        call contract_from_comment(text, ct, found)
        if (.not. found) return
        allocate (none%names(0), none%nodes(0))
        if (ct%root == 0) then
            call report(c, p, SAFETY_CONTRACT_MAYBE, at, ct%kind//'('//ct%source// &
                ') is not an expression the analysis understands')
            return
        end if
        select case (ct%kind)
        case ('assume')
            call refine_contract(c, p, s, ct, ct%root, .true., none)
        case ('invariant')
            call judge_contract(c, p, s, ct, none, at, 'invariant('//ct%source//')')
            call refine_contract(c, p, s, ct, ct%root, .true., none)
        case default
            continue
        end select
    end subroutine body_contract

    subroutine judge_contract(c, p, s, ct, b, at, what)
        !! A contract that is false is violated (817); one the analysis cannot
        !! decide is an obligation for a solver (818).
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(contract_t), intent(in) :: ct
        type(binding_t), intent(in) :: b
        integer, intent(in) :: at
        character(len=*), intent(in) :: what
        type(smt_t) :: smt
        character(len=:), allocatable :: goal, message
        type(obligation_t), allocatable :: grown(:)
        integer :: verdict

        if (.not. s%live .or. .not. p%sound) return
        if (ct%root == 0) then
            call report(c, p, SAFETY_CONTRACT_MAYBE, at, what// &
                ' is not an expression the analysis understands')
            return
        end if
        verdict = eval_pred(c, p, s, ct, ct%root, b)
        if (verdict == TV_TRUE) return
        if (verdict == TV_FALSE) then
            call report(c, p, SAFETY_CONTRACT_DEFINITE, at, what//' does not hold')
            return
        end if
        message = what//' is not proven'
        call report(c, p, SAFETY_CONTRACT_MAYBE, at, message)
        if (.not. p%report) return
        smt%decls = ''
        smt%facts = ''
        allocate (smt%keys(8))
        goal = smt_expr(c, p, s, ct, ct%root, b, smt)
        if (c%nobligation == size(c%obligations)) then
            allocate (grown(2*size(c%obligations)))
            grown(1:c%nobligation) = c%obligations(1:c%nobligation)
            call move_alloc(grown, c%obligations)
        end if
        c%nobligation = c%nobligation + 1
        c%obligations(c%nobligation)%line = node_line(c, at)
        c%obligations(c%nobligation)%column = node_col(c, at)
        c%obligations(c%nobligation)%message = message
        c%obligations(c%nobligation)%smt = smt%decls//smt%facts// &
            '(assert (not '//goal//'))'//new_line('a')//'(check-sat)'//new_line('a')
    end subroutine judge_contract

    recursive integer function eval_pred(c, p, s, ct, k, b) result(tv)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(contract_t), intent(in) :: ct
        integer, intent(in) :: k
        type(binding_t), intent(in) :: b
        integer :: l, r, la, ha, sa, oa, lb, hb, sb, ob
        logical :: oka, okb

        tv = TV_UNKNOWN
        if (k <= 0) return
        associate (nd => ct%nodes(k))
            select case (nd%kind)
            case (CT_NOT)
                l = eval_pred(c, p, s, ct, nd%left, b)
                if (l /= TV_UNKNOWN) tv = 1 - l
            case (CT_BIN)
                select case (nd%text)
                case ('.and.')
                    l = eval_pred(c, p, s, ct, nd%left, b)
                    r = eval_pred(c, p, s, ct, nd%right, b)
                    if (l == TV_FALSE .or. r == TV_FALSE) then
                        tv = TV_FALSE
                    else if (l == TV_TRUE .and. r == TV_TRUE) then
                        tv = TV_TRUE
                    end if
                case ('.or.')
                    l = eval_pred(c, p, s, ct, nd%left, b)
                    r = eval_pred(c, p, s, ct, nd%right, b)
                    if (l == TV_TRUE .or. r == TV_TRUE) then
                        tv = TV_TRUE
                    else if (l == TV_FALSE .and. r == TV_FALSE) then
                        tv = TV_FALSE
                    end if
                case ('<', '<=', '>', '>=', '==', '/=')
                    call term(c, p, s, ct, nd%left, b, la, ha, sa, oa, oka)
                    call term(c, p, s, ct, nd%right, b, lb, hb, sb, ob, okb)
                    if (.not. (oka .and. okb)) return
                    tv = compare(nd%text, la, ha, sa, oa, lb, hb, sb, ob)
                    if (tv == TV_UNKNOWN .and. sa > 0 .and. sb > 0) &
                        tv = compare_related(s, nd%text, sa, oa, sb, ob)
                case default
                    continue
                end select
            case default
                continue
            end select
        end associate
    end function eval_pred

    integer function compare_related(s, op, sa, oa, sb, ob) result(tv)
        !! a = x + oa, b = y + ob with a known bound x <= y + c (loop
        !! indices are bounded by their end value).
        type(fstate_t), intent(in) :: s
        character(len=*), intent(in) :: op
        integer, intent(in) :: sa, oa, sb, ob
        integer :: lo, hi

        lo = NEG
        hi = POS
        if (s%sub(sa) == sb) hi = sat_add(sat_add(s%suo(sa), oa), -ob)
        if (s%sub(sb) == sa) lo = sat_add(sat_add(-s%suo(sb), oa), -ob)
        tv = decide(op, lo, hi)
    end function compare_related

    pure integer function decide(op, lo, hi) result(tv)
        !! Three-valued d op 0 for lo <= d <= hi.
        character(len=*), intent(in) :: op
        integer, intent(in) :: lo, hi

        tv = TV_UNKNOWN
        select case (op)
        case ('<')
            if (hi /= POS .and. hi < 0) tv = TV_TRUE
            if (lo /= NEG .and. lo >= 0) tv = TV_FALSE
        case ('<=')
            if (hi /= POS .and. hi <= 0) tv = TV_TRUE
            if (lo /= NEG .and. lo > 0) tv = TV_FALSE
        case ('>')
            if (lo /= NEG .and. lo > 0) tv = TV_TRUE
            if (hi /= POS .and. hi <= 0) tv = TV_FALSE
        case ('>=')
            if (lo /= NEG .and. lo >= 0) tv = TV_TRUE
            if (hi /= POS .and. hi < 0) tv = TV_FALSE
        case ('==')
            if (lo == 0 .and. hi == 0) tv = TV_TRUE
            if ((lo /= NEG .and. lo > 0) .or. (hi /= POS .and. hi < 0)) tv = TV_FALSE
        case ('/=')
            if ((lo /= NEG .and. lo > 0) .or. (hi /= POS .and. hi < 0)) tv = TV_TRUE
            if (lo == 0 .and. hi == 0) tv = TV_FALSE
        end select
    end function decide

    pure integer function compare(op, la, ha, sa, oa, lb, hb, sb, ob) result(tv)
        !! Three-valued a op b from intervals and, when both sides are the
        !! same symbol plus constants, exactly.
        character(len=*), intent(in) :: op
        integer, intent(in) :: la, ha, sa, oa, lb, hb, sb, ob
        integer :: lo, hi

        tv = TV_UNKNOWN
        if (sa /= NOSYM .and. sa == sb) then
            lo = oa - ob
            hi = lo
        else
            if (la == NEG .or. hb == POS) then
                lo = NEG
            else
                lo = sat_add(la, -hb)
            end if
            if (ha == POS .or. lb == NEG) then
                hi = POS
            else
                hi = sat_add(ha, -lb)
            end if
        end if
        ! lo <= a - b <= hi
        tv = decide(op, lo, hi)
    end function compare

    recursive subroutine term(c, p, s, ct, k, b, lo, hi, sym, off, ok)
        !! Value range and affine form of an integer contract term.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(contract_t), intent(in) :: ct
        integer, intent(in) :: k
        type(binding_t), intent(in) :: b
        integer, intent(out) :: lo, hi, sym, off
        logical, intent(out) :: ok
        integer :: l1, h1, s1, o1, l2, h2, s2, o2, node, v, w
        logical :: ok1, ok2

        lo = NEG
        hi = POS
        sym = NOSYM
        off = 0
        ok = .true.
        if (k <= 0) then
            ok = .false.
            return
        end if
        associate (nd => ct%nodes(k))
            select case (nd%kind)
            case (CT_NUM)
                lo = nd%value
                hi = lo
                sym = 0
                off = lo
            case (CT_NAME)
                node = bound_node(b, nd%text)
                if (node > 0) then
                    call interval(c, p, s, node, lo, hi)
                    call affine(c, p, s, node, sym, off)
                    return
                end if
                v = lookup(p, nd%text)
                if (v == 0) return
                if (p%vars(v)%has_value) then
                    lo = p%vars(v)%value
                    hi = lo
                    sym = 0
                    off = lo
                else if (p%vars(v)%is_int .and. .not. p%vars(v)%ambiguous) then
                    call state_ensure(s, p%vars, p%nv)
                    lo = s%lo(v)
                    hi = s%hi(v)
                    sym = v
                end if
            case (CT_NEG)
                call term(c, p, s, ct, nd%left, b, l1, h1, s1, o1, ok)
                lo = negate(h1)
                hi = negate(l1)
                if (s1 == 0) then
                    sym = 0
                    off = -o1
                end if
            case (CT_BIN)
                call term(c, p, s, ct, nd%left, b, l1, h1, s1, o1, ok1)
                call term(c, p, s, ct, nd%right, b, l2, h2, s2, o2, ok2)
                ok = ok1 .and. ok2
                if (.not. ok) return
                select case (nd%text)
                case ('+')
                    lo = sat_add(l1, l2)
                    hi = sat_add(h1, h2)
                    if (s1 == 0 .and. s2 /= NOSYM) then
                        sym = s2
                        off = sat_add(o1, o2)
                    else if (s2 == 0 .and. s1 /= NOSYM) then
                        sym = s1
                        off = sat_add(o1, o2)
                    end if
                case ('-')
                    lo = sat_add(l1, negate(h2))
                    hi = sat_add(h1, negate(l2))
                    if (s2 == 0 .and. s1 /= NOSYM) then
                        sym = s1
                        off = sat_add(o1, -o2)
                    end if
                case ('*')
                    if (any([l1, h1, l2, h2] == NEG) .or. any([l1, h1, l2, h2] == POS)) &
                        return
                    lo = min(sat_mul(l1, l2), sat_mul(l1, h2), sat_mul(h1, l2), &
                        sat_mul(h1, h2))
                    hi = max(sat_mul(l1, l2), sat_mul(l1, h2), sat_mul(h1, l2), &
                        sat_mul(h1, h2))
                    if (s1 == 0 .and. s2 == 0) then
                        sym = 0
                        off = lo
                    end if
                case default
                    ok = .false.
                end select
            case (CT_CALL)
                select case (nd%text)
                case ('max', 'min')
                    if (size(nd%args) < 2) then
                        ok = .false.
                        return
                    end if
                    call term(c, p, s, ct, nd%args(1), b, l1, h1, s1, o1, ok1)
                    call term(c, p, s, ct, nd%args(2), b, l2, h2, s2, o2, ok2)
                    ok = ok1 .and. ok2
                    if (nd%text == 'max') then
                        lo = max(l1, l2)
                        hi = max(h1, h2)
                    else
                        lo = min(l1, l2)
                        hi = min(h1, h2)
                    end if
                    if (lo == hi .and. lo /= NEG .and. lo /= POS) then
                        sym = 0
                        off = lo
                    end if
                case ('size')
                    if (size(nd%args) /= 1) return
                    if (ct%nodes(nd%args(1))%kind /= CT_NAME) return
                    node = bound_node(b, ct%nodes(nd%args(1))%text)
                    if (node > 0) then
                        w = whole_var(c, p, node)
                    else
                        w = tracked(p, ct%nodes(nd%args(1))%text)
                    end if
                    if (w == 0) return
                    if (p%vars(w)%rank /= 1) return
                    call state_ensure(s, p%vars, p%nv)
                    lo = 0
                    if (s%elb(1, w) == 0 .and. s%eub(1, w) == 0) then
                        lo = max(0, s%euo(1, w) - s%elo(1, w) + 1)
                        hi = lo
                        sym = 0
                        off = lo
                    else if (s%elb(1, w) == 0 .and. s%elo(1, w) == 1 .and. &
                        s%eub(1, w) > 0) then
                        sym = s%eub(1, w)
                        off = s%euo(1, w)
                        lo = max(0, sat_add(s%lo(sym), off))
                        hi = sat_add(s%hi(sym), off)
                    end if
                case default
                    continue
                end select
            case default
                ok = .false.
            end select
        end associate
    end subroutine term

    integer function bound_node(b, name)
        type(binding_t), intent(in) :: b
        character(len=*), intent(in) :: name
        integer :: k

        bound_node = 0
        if (.not. allocated(b%names)) return
        do k = 1, size(b%names)
            if (trim(b%names(k)) == name) then
                bound_node = b%nodes(k)
                return
            end if
        end do
    end function bound_node

    recursive subroutine refine_contract(c, p, s, ct, k, truth, b)
        !! Restrict s to the states where contract node k has value truth.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(contract_t), intent(in) :: ct
        integer, intent(in) :: k
        logical, intent(in) :: truth
        type(binding_t), intent(in) :: b
        integer :: la, ha, sa, oa, lb, hb, sb, ob
        logical :: oka, okb
        character(len=2) :: rel

        if (k <= 0 .or. .not. s%live) return
        associate (nd => ct%nodes(k))
            select case (nd%kind)
            case (CT_NOT)
                call refine_contract(c, p, s, ct, nd%left, .not. truth, b)
            case (CT_BIN)
                select case (nd%text)
                case ('.and.')
                    if (.not. truth) return
                    call refine_contract(c, p, s, ct, nd%left, .true., b)
                    call refine_contract(c, p, s, ct, nd%right, .true., b)
                case ('<', '<=', '>', '>=', '==', '/=')
                    rel = nd%text
                    if (.not. truth) rel = inverse(rel)
                    call term(c, p, s, ct, nd%left, b, la, ha, sa, oa, oka)
                    call term(c, p, s, ct, nd%right, b, lb, hb, sb, ob, okb)
                    if (.not. (oka .and. okb)) return
                    if (sa > 0 .and. sb == 0) then
                        call bound_var(p, s, sa, rel, sat_add(ob, -oa))
                    else if (sb > 0 .and. sa == 0) then
                        call bound_var(p, s, sb, mirror(rel), sat_add(oa, -ob))
                    end if
                case default
                    continue
                end select
            case default
                continue
            end select
        end associate
    end subroutine refine_contract

    recursive function smt_expr(c, p, s, ct, k, b, smt) result(text)
        !! SMT-LIB term for contract node k; leaves become integer symbols
        !! with the facts the analysis knows about them.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(contract_t), intent(in) :: ct
        integer, intent(in) :: k
        type(binding_t), intent(in) :: b
        type(smt_t), intent(inout) :: smt
        character(len=:), allocatable :: text, a, r
        integer :: lo, hi, sym, off, j
        logical :: ok

        text = 'true'
        if (k <= 0) return
        associate (nd => ct%nodes(k))
            select case (nd%kind)
            case (CT_NUM)
                text = smt_int(nd%value)
            case (CT_NOT)
                text = '(not '//smt_expr(c, p, s, ct, nd%left, b, smt)//')'
            case (CT_NEG)
                text = '(- '//smt_expr(c, p, s, ct, nd%left, b, smt)//')'
            case (CT_BIN)
                a = smt_expr(c, p, s, ct, nd%left, b, smt)
                r = smt_expr(c, p, s, ct, nd%right, b, smt)
                select case (nd%text)
                case ('.and.')
                    text = '(and '//a//' '//r//')'
                case ('.or.')
                    text = '(or '//a//' '//r//')'
                case ('==')
                    text = '(= '//a//' '//r//')'
                case ('/=')
                    text = '(not (= '//a//' '//r//'))'
                case ('/')
                    text = '(div '//a//' '//r//')'
                case default
                    text = '('//nd%text//' '//a//' '//r//')'
                end select
            case (CT_CALL)
                if (nd%text == 'all' .or. nd%text == 'any') then
                    ! A predicate over array contents: unknown truth value.
                    text = 'b_'//itoa(k)//'_'//itoa(c%nobligation)
                    if (index(smt%decls, '(declare-const '//text//' Bool)') == 0) &
                        smt%decls = smt%decls//'(declare-const '//text//' Bool)'// &
                        new_line('a')
                else if ((nd%text == 'max' .or. nd%text == 'min') .and. &
                    size(nd%args) >= 2) then
                    a = smt_expr(c, p, s, ct, nd%args(1), b, smt)
                    r = smt_expr(c, p, s, ct, nd%args(2), b, smt)
                    do j = 3, size(nd%args)
                        r = '(ite ('//merge('>=', '<=', nd%text == 'max')//' '//r//' '// &
                            smt_expr(c, p, s, ct, nd%args(j), b, smt)//') '//r//' '// &
                            smt_expr(c, p, s, ct, nd%args(j), b, smt)//')'
                    end do
                    text = '(ite ('//merge('>=', '<=', nd%text == 'max')//' '//a//' '// &
                        r//') '//a//' '//r//')'
                else
                    call term(c, p, s, ct, k, b, lo, hi, sym, off, ok)
                    text = smt_leaf(p, s, 'call'//itoa(k)//'_'//itoa(c%nobligation), &
                        lo, hi, sym, off, smt)
                end if
            case (CT_NAME)
                call term(c, p, s, ct, k, b, lo, hi, sym, off, ok)
                text = smt_leaf(p, s, nd%text, lo, hi, sym, off, smt)
            case default
                continue
            end select
        end associate
    end function smt_expr

    function smt_leaf(p, s, key, lo, hi, sym, off, smt) result(text)
        !! A leaf known as variable sym plus off shares that variable's
        !! symbol; others get their own symbol bounded by their range.
        type(proc_ctx_t), intent(in) :: p
        type(fstate_t), intent(in) :: s
        character(len=*), intent(in) :: key
        integer, intent(in) :: lo, hi, sym, off
        type(smt_t), intent(inout) :: smt
        character(len=:), allocatable :: text, name

        if (sym == 0) then
            text = smt_int(off)
            return
        end if
        if (sym > 0) then
            name = smt_symbol(smt, 'v_'//sanitize(p%vars(sym)%name), s%lo(sym), &
                s%hi(sym))
            if (off == 0) then
                text = name
            else
                text = '(+ '//name//' '//smt_int(off)//')'
            end if
            return
        end if
        text = smt_symbol(smt, 'k_'//sanitize(key), lo, hi)
    end function smt_leaf

    function smt_symbol(smt, name, lo, hi) result(text)
        type(smt_t), intent(inout) :: smt
        character(len=*), intent(in) :: name
        integer, intent(in) :: lo, hi
        character(len=:), allocatable :: text
        character(len=64), allocatable :: grown(:)
        integer :: k

        text = trim(name)
        do k = 1, smt%n
            if (smt%keys(k) == name) return
        end do
        if (smt%n == size(smt%keys)) then
            allocate (grown(2*size(smt%keys)))
            grown(1:smt%n) = smt%keys(1:smt%n)
            call move_alloc(grown, smt%keys)
        end if
        smt%n = smt%n + 1
        smt%keys(smt%n) = name
        smt%decls = smt%decls//'(declare-const '//text//' Int)'//new_line('a')
        if (lo /= NEG) smt%facts = smt%facts//'(assert (>= '//text//' '// &
            smt_int(lo)//'))'//new_line('a')
        if (hi /= POS) smt%facts = smt%facts//'(assert (<= '//text//' '// &
            smt_int(hi)//'))'//new_line('a')
    end function smt_symbol

    function smt_int(value) result(text)
        integer, intent(in) :: value
        character(len=:), allocatable :: text

        if (value < 0) then
            text = '(- '//itoa(-value)//')'
        else
            text = itoa(value)
        end if
    end function smt_int

    pure function sanitize(name) result(out)
        character(len=*), intent(in) :: name
        character(len=len(name)) :: out
        integer :: k

        out = name
        do k = 1, len(out)
            if (index('abcdefghijklmnopqrstuvwxyz0123456789_', out(k:k)) == 0) &
                out(k:k) = '_'
        end do
    end function sanitize

    ! ------------------------------------------------------------------
    ! Calls
    ! ------------------------------------------------------------------

    recursive integer function resolve(c, p, name) result(u)
        !! Unit of this file that a call of name reaches, or 0.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(in) :: p
        character(len=*), intent(in) :: name
        integer :: k, h

        u = 0
        ! Internal procedures of this unit and of its hosts.
        h = p%unit
        do while (h > 0)
            do k = 1, c%nunit
                if (c%units(k)%host == h .and. c%units(k)%name == name) then
                    u = k
                    return
                end if
            end do
            h = c%units(h)%host
        end do
        ! Procedures of the same module, then external procedures of the file.
        do k = 1, c%nunit
            if (c%units(k)%host /= 0 .or. c%units(k)%is_program) cycle
            if (c%units(k)%name /= name) cycle
            if (c%units(k)%module_name == c%units(p%unit)%module_name) then
                u = k
                return
            end if
        end do
        ! Through USE of a module of this file.
        do k = 1, p%nscope
            if (p%scope(k)%local /= name .and. p%scope(k)%local /= '*') cycle
            do h = 1, c%nunit
                if (c%units(h)%host /= 0 .or. c%units(h)%is_program) cycle
                if (c%units(h)%module_name /= p%scope(k)%module_name) cycle
                if (p%scope(k)%local == '*') then
                    if (c%units(h)%name == name .and. c%units(h)%is_public) then
                        u = h
                        return
                    end if
                else if (c%units(h)%name == p%scope(k)%remote) then
                    u = h
                    return
                end if
            end do
        end do
        do k = 1, c%nunit
            if (c%units(k)%host /= 0 .or. c%units(k)%is_program) cycle
            if (len(c%units(k)%module_name) == 0 .and. c%units(k)%name == name) then
                u = k
                return
            end if
        end do
    end function resolve

    logical function imported_by_name(p, name)
        type(proc_ctx_t), intent(in) :: p
        character(len=*), intent(in) :: name
        integer :: k

        imported_by_name = .false.
        do k = 1, p%nscope
            if (p%scope(k)%local == name) then
                imported_by_name = .true.
                return
            end if
        end do
    end function imported_by_name

    recursive subroutine find_summary(c, p, name, found, q, generic_join)
        !! Summary of the procedure a call of name reaches; generic names give
        !! the join of their specifics.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(in) :: p
        character(len=*), intent(in) :: name
        logical, intent(out) :: found, generic_join
        type(sum_proc_t), intent(out) :: q
        integer :: u, imod, ip, k, g

        found = .false.
        generic_join = .false.
        ! A name a USE statement imports explicitly hides host procedures of
        ! that name (F2018 19.5.1.4).
        u = 0
        if (.not. imported_by_name(p, name)) u = resolve(c, p, name)
        if (u > 0) then
            if (c%units(u)%state == 1) return
            call analyze_unit(c, u)
            imod = summary_find_module(c%set, unit_module(c, u))
            if (c%units(u)%host /= 0) then
                ip = summary_find_proc(c%set, imod, &
                    c%units(c%units(u)%host)%name//'%'//name)
            else
                ip = summary_find_proc(c%set, imod, name)
            end if
            if (ip == 0) return
            q = c%set%mods(imod)%procs(ip)
            found = .true.
            return
        end if
        ! Imported modules visible through USE.
        do k = 1, p%nscope
            if (p%scope(k)%local /= name .and. p%scope(k)%local /= '*') cycle
            imod = summary_find_module(c%set, p%scope(k)%module_name)
            if (imod == 0) cycle
            if (p%scope(k)%local == '*') then
                ip = summary_find_proc(c%set, imod, name)
                if (ip > 0) then
                    if (c%set%mods(imod)%procs(ip)%is_public) then
                        q = c%set%mods(imod)%procs(ip)
                        found = .true.
                        return
                    end if
                end if
                do g = 1, c%set%mods(imod)%ngen
                    if (c%set%mods(imod)%generics(g)%name == name) then
                        call join_generic(c, imod, g, q, found)
                        generic_join = found
                        return
                    end if
                end do
            else
                ip = summary_find_proc(c%set, imod, p%scope(k)%remote)
                if (ip > 0) then
                    q = c%set%mods(imod)%procs(ip)
                    found = .true.
                    return
                end if
                do g = 1, c%set%mods(imod)%ngen
                    if (c%set%mods(imod)%generics(g)%name == p%scope(k)%remote) then
                        call join_generic(c, imod, g, q, found)
                        generic_join = found
                        return
                    end if
                end do
            end if
        end do
        ! Generics of the enclosing module.
        if (len(c%units(p%unit)%module_name) > 0) then
            imod = summary_find_module(c%set, c%units(p%unit)%module_name)
            if (imod > 0) then
                do g = 1, c%set%mods(imod)%ngen
                    if (c%set%mods(imod)%generics(g)%name == name) then
                        do k = 1, c%set%mods(imod)%generics(g)%nspec
                            u = resolve(c, p, trim(c%set%mods(imod)%generics(g)% &
                                specifics(k)))
                            if (u > 0) call analyze_unit(c, u)
                        end do
                        call join_generic(c, imod, g, q, found)
                        generic_join = found
                        return
                    end if
                end do
            end if
        end if
        ! External procedures summarized from other files.
        do imod = 1, c%set%nmod
            if (index(c%set%mods(imod)%name, EXTERNAL_UNIT) /= 1) cycle
            ip = summary_find_proc(c%set, imod, name)
            if (ip > 0) then
                q = c%set%mods(imod)%procs(ip)
                found = .true.
                return
            end if
        end do
    end subroutine find_summary

    subroutine join_generic(c, imod, g, q, found)
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: imod, g
        type(sum_proc_t), intent(out) :: q
        logical, intent(out) :: found
        integer :: k, ip, j, n

        found = .false.
        n = 0
        q%name = c%set%mods(imod)%generics(g)%name
        q%kind = 'generic'
        do k = 1, c%set%mods(imod)%generics(g)%nspec
            ip = summary_find_proc(c%set, imod, &
                trim(c%set%mods(imod)%generics(g)%specifics(k)))
            if (ip == 0) then
                found = .false.
                return
            end if
            n = n + 1
            associate (sp => c%set%mods(imod)%procs(ip))
                if (.not. sp%sound) q%sound = .false.
                do j = 1, sp%neff
                    if (index(sp%effects(j)%key, 'arg:') == 1) cycle
                    call proc_add_fact(q%effects, q%neff, sp%effects(j)%key, &
                        sp%effects(j)%bits, merge=.true.)
                end do
                do j = 1, sp%nreq
                    if (index(sp%requires(j)%key, 'arg:') == 1) cycle
                    call proc_add_fact(q%requires, q%nreq, sp%requires(j)%key, &
                        sp%requires(j)%bits, sp%name, sp%requires(j)%loc)
                end do
                do j = 1, sp%nacc
                    call proc_add_fact(q%access, q%nacc, sp%access(j)%key, &
                        sp%access(j)%bits, sp%name, merge=.true.)
                end do
            end associate
        end do
        ! A global a specific leaves alone keeps its entry state there.
        do j = 1, q%neff
            if (n > 0) q%effects(j)%bits = ior(q%effects(j)%bits, AL_E)
        end do
        found = n > 0
    end subroutine join_generic

    recursive subroutine call_procedure(c, p, s, name, args, at)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        character(len=*), intent(in) :: name
        integer, intent(in) :: args(:), at
        type(sum_proc_t) :: q
        logical :: found, generic_join
        integer :: k

        found = .false.
        generic_join = .false.
        if (index(name, '%') > 1) then
            ! Type-bound call: the passed object may change.
            k = tracked(p, name(1:index(name, '%') - 1))
            if (k > 0) call clobber(p, s, k)
        end if
        if (index(name, '%') == 0 .and. lookup(p, name) == 0) &
            call find_summary(c, p, name, found, q, generic_join)
        if (p%report) call proc_add_fact(p%summary%calls, p%summary%ncall, &
            name, 0, loc=loc_text(c, at))
        if (.not. found .or. generic_join) then
            call unknown_call(c, p, s, name, args, at)
            if (generic_join) call apply_globals(c, p, s, q, name, at)
            return
        end if
        if (q%nargs < size(args)) then
            call unknown_call(c, p, s, name, args, at)
            return
        end if
        call known_call(c, p, s, q, args, at)
    end subroutine call_procedure

    recursive subroutine unknown_call(c, p, s, name, args, at, keep_globals)
        !! A procedure without a summary may define its arguments and, unless
        !! the program is closed, change any module allocatable.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        character(len=*), intent(in) :: name
        integer, intent(in) :: args(:), at
        logical, intent(in), optional :: keep_globals
        integer :: k, v, e, k2
        integer, allocatable :: subs(:)
        logical :: closed

        do k = 1, size(args)
            e = arg_value(c, args(k))
            v = tracked(p, base_name_of(c, e))
            if (v > 0 .and. is_designator(c, e)) then
                call designator_subscripts(c, p, s, e)
                k2 = comp_var(c, p, e)
                if (k2 > 0) then
                    call state_ensure(s, p%vars, p%nv)
                    s%al(k2) = AL_T
                end if
                call entry_use(p, s, v)
                call clobber(p, s, v)
                call subscripts_of(c, e, subs)
                call race_write(c, p, s, v, at, subs=subs, maybe=.true.)
                if (is_status_name(arg_keyword(c, args(k))) .or. &
                    is_status_name(p%vars(v)%name)) then
                    ! Status from a procedure we cannot see: keep it pending
                    ! at the weaker severity.
                    if (p%vars(v)%kind == VK_LOCAL .and. p%vars(v)%is_int .and. &
                        .not. p%vars(v)%is_save) s%pend(v) = -node_line(c, at)
                end if
            else
                call walk_expr(c, p, s, e)
            end if
        end do
        closed = c%options%closed_world .and. index(name, '%') == 0 .and. &
            lookup(p, name) == 0
        if (closed) closed = .not. from_unknown_module(p, name)
        if (present(keep_globals)) closed = closed .or. keep_globals
        if (closed) return
        s%havoc = .true.
        do v = 1, p%nv
            if ((p%vars(v)%kind == VK_GLOBAL .or. p%vars(v)%kind == VK_HOST .or. &
                p%vars(v)%is_save) .and. stateful(p%vars(v))) s%al(v) = AL_T
        end do
    end subroutine unknown_call

    logical function is_designator(c, e)
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: e

        is_designator = .false.
        if (.not. has(c, e)) return
        select type (n => c%arena%entries(e)%node)
        type is (identifier_node)
            is_designator = .true.
        type is (call_or_subscript_node)
            is_designator = .true.
        type is (array_slice_node)
            is_designator = .true.
        type is (component_access_node)
            is_designator = .true.
        type is (range_subscript_node)
            is_designator = .true.
        class default
            continue
        end select
    end function is_designator

    recursive subroutine designator_subscripts(c, p, s, e)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: e
        integer :: k

        if (.not. has(c, e)) return
        select type (n => c%arena%entries(e)%node)
        type is (call_or_subscript_node)
            if (allocated(n%arg_indices)) then
                do k = 1, size(n%arg_indices)
                    call walk_subscript(c, p, s, n%arg_indices(k))
                end do
            end if
        type is (array_slice_node)
            do k = 1, n%num_dimensions
                call walk_subscript(c, p, s, n%bounds_indices(k))
            end do
        type is (component_access_node)
            call designator_subscripts(c, p, s, n%base_expr_index)
        type is (range_subscript_node)
            if (n%start_index > 0) call walk_expr(c, p, s, n%start_index)
            if (n%end_index > 0) call walk_expr(c, p, s, n%end_index)
        class default
            continue
        end select
    end subroutine designator_subscripts

    integer function dummy_for(c, q, args, k)
        !! Dummy position of actual argument k.
        type(file_ctx_t), intent(in) :: c
        type(sum_proc_t), intent(in) :: q
        integer, intent(in) :: args(:), k
        character(len=:), allocatable :: key
        integer :: j

        dummy_for = k
        key = arg_keyword(c, args(k))
        if (len(key) == 0) return
        dummy_for = 0
        do j = 1, q%nargs
            if (q%args(j)%name == key) then
                dummy_for = j
                return
            end if
        end do
    end function dummy_for

    integer function arg_form(c, e)
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: e

        arg_form = FORM_NONE
        if (.not. has(c, e)) return
        if (parenthesized(c, e)) return
        select type (n => c%arena%entries(e)%node)
        type is (identifier_node)
            arg_form = FORM_WHOLE
        type is (call_or_subscript_node)
            if (n%base_expr_index > 0) return
            arg_form = FORM_ELEMENT
            if (allocated(n%arg_indices)) then
                if (any_range(c, n%arg_indices)) arg_form = FORM_SECTION
            end if
        type is (array_slice_node)
            arg_form = FORM_SECTION
        type is (range_subscript_node)
            arg_form = FORM_SECTION
        class default
            continue
        end select
    end function arg_form

    logical function parenthesized(c, e)
        !! Actual e is enclosed in parentheses of its own, as in `f((x))`: an
        !! expression, not the variable (F2018 R1524). The AST drops the
        !! parentheses, the source keeps them.
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: e
        integer :: l, col
        character(len=1) :: ch

        parenthesized = .false.
        l = node_line(c, e)
        col = node_col(c, e)
        call previous_char(c, l, col, ch)
        if (ch /= '(') return
        call previous_char(c, l, col, ch)
        parenthesized = ch /= ' ' .and. .not. is_name_char(lower(ch))
    end function parenthesized

    subroutine previous_char(c, l, col, ch)
        !! Last nonblank source character before column col of line l, across
        !! continuation lines; l and col move to it, ch is blank at the start.
        type(file_ctx_t), intent(in) :: c
        integer, intent(inout) :: l, col
        character(len=1), intent(out) :: ch
        character(len=:), allocatable :: text

        ch = ' '
        if (l < 1 .or. l > size(c%lines)) return
        text = c%lines(l)%s
        do
            col = col - 1
            if (col < 1) then
                if (l <= 1) return
                l = l - 1
                text = strip_comment(c%lines(l)%s)
                col = len_trim(text)
                if (col < 1) return
                if (text(col:col) /= '&') return
                cycle
            end if
            if (col > len(text)) cycle
            ch = text(col:col)
            if (ch == ' ') cycle
            if (ch == '&' .and. len_trim(text(1:col - 1)) == 0) then
                col = 1
                ch = ' '
                cycle
            end if
            return
        end do
    end subroutine previous_char

    logical function any_range(c, list)
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: list(:)
        integer :: k

        any_range = .false.
        do k = 1, size(list)
            if (.not. has(c, list(k))) cycle
            select type (n => c%arena%entries(list(k))%node)
            type is (range_expression_node)
                any_range = .true.
            type is (array_bounds_node)
                any_range = .true.
            class default
                continue
            end select
        end do
    end function any_range

    recursive subroutine known_call(c, p, s, q, args, at)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(sum_proc_t), intent(in) :: q
        integer, intent(in) :: args(:), at
        integer, allocatable :: actual_var(:), actual_form(:), dummy(:), subs(:)
        integer :: k, d, v, e, cv
        logical :: status_arg

        allocate (actual_var(size(args)), actual_form(size(args)), dummy(size(args)))
        do k = 1, size(args)
            e = arg_value(c, args(k))
            dummy(k) = dummy_for(c, q, args, k)
            actual_form(k) = arg_form(c, e)
            actual_var(k) = 0
            if (actual_form(k) /= FORM_NONE) actual_var(k) = tracked(p, base_name_of(c, e))
        end do
        call alias_check(c, p, s, q, args, dummy, actual_var, actual_form, at)
        call call_contracts(c, p, s, q, args, dummy, at, .false.)
        do k = 1, size(args)
            e = arg_value(c, args(k))
            d = dummy(k)
            v = actual_var(k)
            if (d < 1 .or. d > q%nargs) then
                call walk_expr(c, p, s, e)
                cycle
            end if
            associate (dm => q%args(d))
                status_arg = must_listed(q, dm%name) .or. &
                    (dm%intent == 'out' .and. index(dm%type_name, 'integer') == 1 &
                    .and. dm%rank == 0 .and. is_status_name(dm%name))
                cv = 0
                if (v == 0) cv = comp_var(c, p, e)
                if (cv > 0) then
                    call component_actual(c, p, s, q, d, cv, e, at)
                else if (v == 0) then
                    call walk_expr(c, p, s, e)
                else if (dm%is_alloc .or. dm%is_ptr) then
                    call designator_subscripts(c, p, s, e)
                    call touch(p, v, dm%access, dm%must)
                    if (iand(dm%access, ACC_W) /= 0) then
                        s%df(v) = DF_D
                        call race_write(c, p, s, v, at, maybe=.true.)
                    end if
                else
                    if (stateful(p%vars(v)) .and. .not. dm%is_optional) &
                        call alloc_use(c, p, s, v, at, 'passed to '//q%name)
                    call designator_subscripts(c, p, s, e)
                    if (actual_form(k) == FORM_ELEMENT) then
                        call element_bounds(c, p, s, v, e)
                    end if
                    if (dm%intent == 'in' .and. .not. dm%reads_entry .and. q%sound) then
                        ! The callee only inquires shape, bounds or presence,
                        ! which an undefined actual admits.
                        call touch(p, v, ACC_R)
                        p%vars(v)%reads = p%vars(v)%reads + 1
                        call entry_use(p, s, v)
                    else if (dm%intent == 'in' .or. dm%is_value .or. &
                        (dm%intent == '' .and. iand(dm%access, ACC_W) == 0)) then
                        ! Definite only if the callee reads it on every execution.
                        if (iand(dm%must, ACC_R) /= 0 .or. dm%is_value) then
                            call read_var(c, p, s, v, e, .true.)
                        else
                            call read_var(c, p, s, v, e, .true., weak=.true.)
                        end if
                    else if (dm%intent == 'out') then
                        call subscripts_of(c, e, subs)
                        if (status_arg .and. actual_form(k) == FORM_WHOLE) then
                            call status_set(c, p, s, v, at, &
                                .not. must_listed(q, dm%name))
                        else if (status_arg) then
                            call status_set(c, p, s, v, at, &
                                .not. must_listed(q, dm%name), subs)
                        else if (actual_form(k) == FORM_WHOLE) then
                            call define(c, p, s, v, at)
                            if (p%vars(v)%is_derived) call forget_components(p, s, v)
                            if (dm%undefined .and. p%vars(v)%track_def) s%df(v) = DF_U
                            s%tg(1, v) = NOSYM
                        else
                            call define(c, p, s, v, at, subs=subs)
                        end if
                    else
                        if (dm%reads_entry .and. dm%rank > 0) then
                            ! Element reads of an array dummy may follow its
                            ! own element writes.
                            call read_var(c, p, s, v, e, .true., weak=.true.)
                        else if (dm%reads_entry .and. iand(dm%must, ACC_R) /= 0) then
                            call read_var(c, p, s, v, e, .true.)
                        else if (dm%reads_entry) then
                            call read_var(c, p, s, v, e, .true., weak=.true.)
                        else if (dm%access /= 0 .or. .not. q%sound) then
                            call touch(p, v, ACC_R)
                            p%vars(v)%reads = p%vars(v)%reads + 1
                            call mark_checked(s, v)
                        end if
                        if (iand(dm%access, ACC_W) /= 0 .or. .not. q%sound) then
                            call subscripts_of(c, e, subs)
                            call define(c, p, s, v, at, subs=subs, maybe=.true.)
                            if (p%vars(v)%is_derived) call forget_components(p, s, v)
                        end if
                        if (status_arg) call status_set(c, p, s, v, at, .true.)
                    end if
                end if
            end associate
        end do
        call apply_requires(c, p, s, q, args, dummy, actual_var, actual_form, at)
        call apply_effects(p, s, q, dummy, actual_var, actual_form, args)
        call apply_globals(c, p, s, q, q%name, at)
        call apply_status_conditions(p, s, q, dummy, actual_var, actual_form, args)
        call apply_stores(p, s, q, dummy, actual_var, actual_form, args)
        if (s%live) call call_contracts(c, p, s, q, args, dummy, at, .true.)
        ! A helper that returns only when its condition holds.
        do k = 1, size(args)
            if (.not. s%live) exit
            d = dummy(k)
            if (d < 1 .or. d > q%nargs) cycle
            if (q%args(d)%asserts) call refine(c, p, s, arg_value(c, args(k)), .true.)
        end do
        if (.not. q%returns) call state_dead(s)
    end subroutine known_call

    subroutine component_actual(c, p, s, q, d, cv, e, at)
        !! An allocatable component cv passed as actual e to dummy d of q.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(sum_proc_t), intent(in) :: q
        integer, intent(in) :: d, cv, e, at
        integer :: k, bits

        call designator_subscripts(c, p, s, e)
        call state_ensure(s, p%vars, p%nv)
        if (iand(q%args(d)%access, ACC_W) /= 0) then
            ! Writing a component writes the object that holds it.
            k = tracked(p, base_name_of(c, e))
            if (k > 0) then
                call define(c, p, s, k, at, maybe=.true.)
            end if
        end if
        if (q%args(d)%is_alloc .or. q%args(d)%is_ptr) then
            if (iand(q%args(d)%access, ACC_W) == 0) return
            bits = AL_T
            do k = 1, q%neff
                if (q%effects(k)%key /= 'arg:'//itoa(d)) cycle
                bits = iand(q%effects(k)%bits, not(AL_E))
                if (iand(q%effects(k)%bits, AL_E) /= 0) bits = ior(bits, s%al(cv))
            end do
            if (bits /= 0) s%al(cv) = bits
        else
            if (.not. q%args(d)%is_optional) call alloc_use(c, p, s, cv, at, &
                'passed to '//q%name)
        end if
    end subroutine component_actual

    subroutine apply_stores(p, s, q, dummy, actual_var, actual_form, args)
        !! The callee left a module pointer associated with an actual.
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(sum_proc_t), intent(in) :: q
        integer, intent(in) :: dummy(:), actual_var(:), actual_form(:), args(:)
        integer :: k, x, g, none(0)

        do k = 1, q%nstores
            x = caller_var(p, q%stores(k)%key, args, dummy, actual_var, actual_form)
            if (x == 0) cycle
            if (p%vars(x)%is_ptr) cycle
            g = caller_var(p, q%stores(k)%via, none, none, none, none)
            if (g == 0) cycle
            p%vars(g)%is_ptr = .true.
            call state_ensure(s, p%vars, p%nv)
            s%al(g) = AL_A
            s%pt(g) = x
            s%pdg(g) = PT_VALID
        end do
    end subroutine apply_stores

    subroutine apply_status_conditions(p, s, q, dummy, actual_var, actual_form, args)
        !! Outputs of the callee that depend on its status: correlate them
        !! with the caller variable that receives the status.
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(sum_proc_t), intent(in) :: q
        integer, intent(in) :: dummy(:), actual_var(:), actual_form(:), args(:)
        integer :: k, w, x, none(0)

        if (q%status_arg == 0 .or. q%ncond == 0) return
        w = 0
        do k = 1, size(args)
            if (dummy(k) == q%status_arg .and. actual_form(k) == FORM_WHOLE) &
                w = actual_var(k)
        end do
        if (w == 0) return
        if (p%vars(w)%kind == VK_GLOBAL .or. .not. (p%vars(w)%is_int .or. &
            p%vars(w)%is_bool)) return
        call state_ensure(s, p%vars, p%nv)
        do k = 1, q%ncond
            if (iand(ior(q%cond(k)%bits, q%cond(k)%out_bits), ior(AL_E, AL_T)) /= 0) &
                cycle
            if (iand(ior(q%cond(k)%in_df, q%cond(k)%out_df), DF_E) /= 0) cycle
            if (index(q%cond(k)%key, 'arg:') == 1) then
                x = caller_var(p, q%cond(k)%key, args, dummy, actual_var, actual_form)
            else
                x = caller_var(p, q%cond(k)%key, none, none, none, none)
            end if
            if (x == 0 .or. x == w) cycle
            if (p%vars(x)%ambiguous) cycle
            call state_ensure(s, p%vars, p%nv)
            if (q%cond(k)%bits /= 0 .and. p%vars(x)%is_alloc) &
                s%al(x) = ior(q%cond(k)%bits, q%cond(k)%out_bits)
            if (q%cond(k)%in_df /= 0 .and. p%vars(x)%track_def) &
                s%df(x) = ior(q%cond(k)%in_df, q%cond(k)%out_df)
                s%tg(1, x) = NOSYM
            s%cw(x) = w
            s%cval(x) = q%status_value
            s%cain(x) = 0
            s%caout(x) = 0
            s%cdin(x) = 0
            s%cdout(x) = 0
            if (p%vars(x)%is_alloc) then
                s%cain(x) = q%cond(k)%bits
                s%caout(x) = q%cond(k)%out_bits
            end if
            if (p%vars(x)%track_def) then
                s%cdin(x) = q%cond(k)%in_df
                s%cdout(x) = q%cond(k)%out_df
            end if
        end do
    end subroutine apply_status_conditions

    recursive subroutine call_contracts(c, p, s, q, args, dummy, at, after)
        !! Before the call the callee's requirements must hold for the
        !! actual arguments; after it its guarantees are facts.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(sum_proc_t), intent(in) :: q
        integer, intent(in) :: args(:), dummy(:), at
        logical, intent(in) :: after
        type(binding_t) :: b
        type(contract_t) :: ct
        integer :: k, j

        if (q%ncontract == 0) return
        allocate (b%names(size(args)), b%nodes(size(args)))
        b%names = ''
        b%nodes = 0
        do j = 1, size(args)
            if (dummy(j) < 1 .or. dummy(j) > q%nargs) cycle
            b%names(j) = q%args(dummy(j))%name
            b%nodes(j) = arg_value(c, args(j))
        end do
        do k = 1, q%ncontract
            if (after .neqv. (q%contracts(k)%key == 'ensure')) cycle
            ct%kind = q%contracts(k)%key
            ct%source = q%contracts(k)%via
            if (allocated(ct%nodes)) deallocate (ct%nodes)
            call contract_parse(ct)
            if (ct%root == 0) cycle
            if (after) then
                call refine_contract(c, p, s, ct, ct%root, .true., b)
            else
                call judge_contract(c, p, s, ct, b, at, 'require('//ct%source// &
                    ') of '//q%name)
            end if
        end do
    end subroutine call_contracts

    subroutine element_bounds(c, p, s, v, e)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: v, e

        if (.not. has(c, e)) return
        select type (n => c%arena%entries(e)%node)
        type is (call_or_subscript_node)
            if (allocated(n%arg_indices) .and. p%vars(v)%rank > 0) &
                call bounds_check(c, p, s, v, n%arg_indices, e)
        class default
            continue
        end select
    end subroutine element_bounds

    integer function caller_var(p, key, args, dummy, actual_var, actual_form)
        !! Caller variable for a summary key; module keys are added on demand.
        type(proc_ctx_t), intent(inout) :: p
        character(len=*), intent(in) :: key
        integer, intent(in) :: args(:), dummy(:), actual_var(:), actual_form(:)
        integer :: k, position, ios

        caller_var = 0
        if (index(key, 'arg:') == 1) then
            read (key(5:), *, iostat=ios) position
            if (ios /= 0) return
            do k = 1, size(args)
                if (dummy(k) == position .and. actual_form(k) == FORM_WHOLE) &
                    caller_var = actual_var(k)
            end do
            return
        end if
        caller_var = lookup_key(p, key)
        if (caller_var > 0) return
        call add_var(p, key_name(key), key, VK_GLOBAL, caller_var)
        p%vars(caller_var)%name = '@'//key
        p%vars(caller_var)%is_alloc = .true.
        p%vars(caller_var)%init_al = AL_E
        if (p%root) p%vars(caller_var)%init_al = AL_U
        p%vars(caller_var)%init_df = DF_D
    end function caller_var

    recursive subroutine apply_requires(c, p, s, q, args, dummy, actual_var, &
            actual_form, at)
        !! The callee uses variables that must be allocated on entry.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(sum_proc_t), intent(in) :: q
        integer, intent(in) :: args(:), dummy(:), actual_var(:), actual_form(:), at
        integer :: k, v, bits
        character(len=:), allocatable :: chain, where_used

        do k = 1, q%nreq
            if (iand(q%requires(k)%bits, AL_E) == 0) cycle
            v = caller_var(p, q%requires(k)%key, args, dummy, actual_var, &
                actual_form)
            if (v == 0) cycle
            if (p%vars(v)%ambiguous) cycle
            call state_ensure(s, p%vars, p%nv)
            bits = ior(iand(q%requires(k)%bits, not(AL_E)), s%al(v))
            if (iand(bits, AL_T) /= 0) cycle
            chain = q%name
            if (len(q%requires(k)%via) > 0) chain = chain//' > '//q%requires(k)%via
            where_used = q%requires(k)%loc
            if (iand(bits, AL_E) /= 0 .and. p%report .and. p%sound .and. &
                p%vars(v)%kind /= VK_LOCAL) then
                call proc_add_fact(p%summary%requires, p%summary%nreq, &
                    summary_key(p%vars(v)), bits, chain, where_used)
                p%summary%requires(p%summary%nreq)%every_path = &
                    every_path(p) .and. q%requires(k)%every_path
            end if
            if (iand(bits, AL_U) == 0 .or. .not. p%sound) cycle
            if (bits == AL_U .and. q%requires(k)%every_path) then
                call report(c, p, SAFETY_ALLOC_DEFINITE, at, trim(key_name( &
                    q%requires(k)%key))//' is not allocated when '//q%name// &
                    ' uses it at '//where_used//' (call chain '// &
                    c%units(p%unit)%name//' > '//chain//')')
            else
                call report(c, p, SAFETY_ALLOC_MAYBE, at, trim(key_name( &
                    q%requires(k)%key))//' may not be allocated when '//q%name// &
                    ' uses it at '//where_used//' (call chain '// &
                    c%units(p%unit)%name//' > '//chain//')')
            end if
        end do
    end subroutine apply_requires

    subroutine apply_effects(p, s, q, dummy, actual_var, actual_form, args)
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(sum_proc_t), intent(in) :: q
        integer, intent(in) :: dummy(:), actual_var(:), actual_form(:), args(:)
        integer :: k, v, bits

        do k = 1, q%neff
            if (index(q%effects(k)%key, 'arg:') /= 1) cycle
            v = caller_var(p, q%effects(k)%key, args, dummy, actual_var, &
                actual_form)
            if (v == 0) cycle
            call state_ensure(s, p%vars, p%nv)
            bits = iand(q%effects(k)%bits, not(AL_E))
            if (iand(q%effects(k)%bits, AL_E) /= 0) bits = ior(bits, s%al(v))
            if (bits /= 0) s%al(v) = bits
            s%elb(:, v) = NOSYM
            s%eub(:, v) = NOSYM
        end do
    end subroutine apply_effects

    recursive subroutine apply_globals(c, p, s, q, name, at)
        !! Module-variable effects and accesses of the callee.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(sum_proc_t), intent(in) :: q
        character(len=*), intent(in) :: name
        integer, intent(in) :: at
        integer :: k, v, bits
        integer :: none(0)

        do k = 1, q%neff
            if (index(q%effects(k)%key, 'arg:') == 1) cycle
            if (q%effects(k)%key == '*') then
                call state_ensure(s, p%vars, p%nv)
                do v = 1, p%nv
                    if ((p%vars(v)%kind == VK_GLOBAL .or. p%vars(v)%kind == VK_HOST) &
                        .and. stateful(p%vars(v))) s%al(v) = AL_T
                end do
                s%havoc = .true.
                cycle
            end if
            v = caller_var(p, q%effects(k)%key, none, none, none, none)
            if (v == 0) cycle
            call state_ensure(s, p%vars, p%nv)
            bits = iand(q%effects(k)%bits, not(AL_E))
            if (iand(q%effects(k)%bits, AL_E) /= 0) bits = ior(bits, s%al(v))
            if (bits /= 0) s%al(v) = bits
            s%elb(:, v) = NOSYM
            s%eub(:, v) = NOSYM
        end do
        do k = 1, q%nacc
            v = lookup_key(p, q%access(k)%key)
            if (v == 0) cycle
            if (p%report) then
                p%vars(v)%access = ior(p%vars(v)%access, q%access(k)%bits)
            end if
            if (iand(q%access(k)%bits, ACC_W) /= 0) then
                ! Host variables an internal procedure assigns become defined.
                call state_ensure(s, p%vars, p%nv)
                s%df(v) = DF_D
                call mark_checked(s, v)
                s%lo(v) = NEG
                s%hi(v) = POS
                call invalidate(s, v)
            end if
            if (iand(q%access(k)%bits, ACC_W) /= 0) call race_call(c, p, v, name, at)
        end do
        ! Accesses to module variables the caller cannot name still belong to
        ! its summary, for races and aliasing further up.
        if (p%report) then
            do k = 1, q%nacc
                if (lookup_key(p, q%access(k)%key) > 0) cycle
                if (index(q%access(k)%key, '@') == 1) cycle
                call proc_add_fact(p%summary%access, p%summary%nacc, &
                    q%access(k)%key, q%access(k)%bits, name, merge=.true.)
                if (iand(q%access(k)%bits, ACC_W) /= 0 .and. in_parallel(c, at) &
                    .and. .not. threadprivate_key(c, q%access(k)%key)) &
                    call report(c, p, SAFETY_RACE_MAYBE, at, name// &
                    ' writes module variable '//key_name(q%access(k)%key)// &
                    ' and is called inside an OpenMP parallel region')
            end do
        end if
    end subroutine apply_globals

    logical function threadprivate_key(c, key)
        type(file_ctx_t), intent(in) :: c
        character(len=*), intent(in) :: key
        integer :: imod, k, sep

        threadprivate_key = .false.
        sep = index(key, '::')
        if (sep == 0) return
        imod = summary_find_module(c%set, key(1:sep - 1))
        if (imod == 0) return
        do k = 1, c%set%mods(imod)%nvar
            if (c%set%mods(imod)%vars(k)%name == key(sep + 2:)) &
                threadprivate_key = c%set%mods(imod)%vars(k)%is_threadprivate
        end do
    end function threadprivate_key

    subroutine race_call(c, p, v, name, at)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        integer, intent(in) :: v, at
        character(len=*), intent(in) :: name

        if (.not. in_parallel(c, at)) return
        if (p%vars(v)%is_threadprivate .or. p%vars(v)%is_param) return
        if (p%vars(v)%kind /= VK_GLOBAL .and. .not. p%vars(v)%is_save) return
        call report(c, p, SAFETY_RACE_MAYBE, at, name//' writes module variable '// &
            trim(adjustl(strip_at(p%vars(v)%name)))// &
            ' and is called inside an OpenMP parallel region')
    end subroutine race_call

    pure function strip_at(name) result(out)
        character(len=*), intent(in) :: name
        character(len=:), allocatable :: out
        integer :: k

        out = name
        if (index(out, '@') == 1) out = out(2:)
        k = index(out, '::', back=.true.)
        if (k > 0) out = out(k + 2:)
    end function strip_at

    recursive subroutine alias_check(c, p, s, q, args, dummy, actual_var, &
            actual_form, at)
        !! Fortran forbids modifying an entity through one dummy while it is
        !! accessed through another dummy or through module data.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(sum_proc_t), intent(in) :: q
        integer, intent(in) :: args(:), dummy(:), actual_var(:), actual_form(:), at
        integer :: i, j, di, dj, overlap, k, acc

        do i = 1, size(args)
            if (actual_var(i) == 0) cycle
            di = dummy(i)
            if (di < 1 .or. di > q%nargs) cycle
            if (exempt(q%args(di), p%vars(actual_var(i)))) cycle
            ! A named constant has no storage to alias.
            if (p%vars(actual_var(i))%is_param) cycle
            do j = i + 1, size(args)
                if (actual_var(j) /= actual_var(i)) cycle
                dj = dummy(j)
                if (dj < 1 .or. dj > q%nargs) cycle
                if (exempt(q%args(dj), p%vars(actual_var(j)))) cycle
                if (.not. conflicting(q%args(di)%access, q%args(dj)%access)) cycle
                overlap = overlaps(c, p, s, arg_value(c, args(i)), &
                    arg_value(c, args(j)))
                if (overlap == 0) cycle
                ! Every execution violates the rule only when the callee
                ! makes both accesses on every execution.
                if (overlap == 2 .and. .not. conflicting(q%args(di)%must, &
                    q%args(dj)%must)) overlap = 1
                call report(c, p, merge(SAFETY_ALIAS_DEFINITE, SAFETY_ALIAS_MAYBE, &
                    overlap == 2), at, p%vars(actual_var(i))%name// &
                    ' is passed to both '//q%args(di)%name//' and '// &
                    q%args(dj)%name//' of '//q%name//', which modifies one of them')
            end do
            ! Module variable passed while the callee also accesses it.
            if (p%vars(actual_var(i))%kind /= VK_GLOBAL .and. &
                p%vars(actual_var(i))%kind /= VK_HOST) cycle
            do k = 1, q%nacc
                if (q%access(k)%key /= p%vars(actual_var(i))%key) cycle
                acc = q%access(k)%bits
                if (.not. conflicting(q%args(di)%access, acc)) cycle
                call report(c, p, merge(SAFETY_ALIAS_DEFINITE, SAFETY_ALIAS_MAYBE, &
                    actual_form(i) == FORM_WHOLE), at, &
                    strip_at(p%vars(actual_var(i))%name)//' is passed to '// &
                    q%args(di)%name//' of '//q%name// &
                    ', which also accesses it as a module variable')
            end do
        end do
    end subroutine alias_check

    pure logical function conflicting(a, b)
        integer, intent(in) :: a, b

        conflicting = (iand(a, ACC_W) /= 0 .and. b /= 0) .or. &
            (iand(b, ACC_W) /= 0 .and. a /= 0)
    end function conflicting

    pure logical function exempt(dm, var)
        !! VALUE dummies get a copy; POINTER or TARGET dummies with a TARGET
        !! actual may alias by the standard.
        type(sum_arg_t), intent(in) :: dm
        type(var_t), intent(in) :: var

        exempt = dm%is_value .or. dm%is_ptr .or. var%is_ptr .or. &
            (dm%is_target .and. var%is_target)
    end function exempt

    integer function overlaps(c, p, s, a, b)
        !! 2 when two designators of one variable certainly overlap, 1 when
        !! they may, 0 when they are provably disjoint.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: a, b
        integer :: la(MAXDIM), ha(MAXDIM), lb(MAXDIM), hb(MAXDIM), na, nb, d
        logical :: ka, kb

        overlaps = component_overlap(c, p, a, b)
        if (overlaps < 2) return
        overlaps = 1
        call const_ranges(c, p, s, a, la, ha, na, ka)
        call const_ranges(c, p, s, b, lb, hb, nb, kb)
        if (na == 0 .or. nb == 0) then
            overlaps = 2
            return
        end if
        if (symbolic_disjoint(c, p, s, a, b)) then
            overlaps = 0
            return
        end if
        if (.not. (ka .and. kb) .or. na /= nb) then
            do d = 1, min(na, nb)
                if (la(d) /= NEG .and. hb(d) /= POS .and. la(d) > hb(d)) overlaps = 0
                if (lb(d) /= NEG .and. ha(d) /= POS .and. lb(d) > ha(d)) overlaps = 0
            end do
            return
        end if
        overlaps = 2
        do d = 1, na
            if (ha(d) < lb(d) .or. hb(d) < la(d)) then
                overlaps = 0
                return
            end if
        end do
        ! Components of x(j) and x(k) overlap only when j == k.
        if (index(designator_path(c, base_of_section(a)), '%') > 0) then
            d = tracked(p, base_name_of(c, a))
            if (d > 0) then
                if (p%vars(d)%rank > 0) overlaps = 1
            end if
        end if
    contains
        integer function base_of_section(e)
            integer, intent(in) :: e

            base_of_section = e
            select type (n => c%arena%entries(e)%node)
            type is (array_slice_node)
                base_of_section = n%array_index
            class default
                continue
            end select
        end function base_of_section
    end function overlaps

    integer function component_overlap(c, p, a, b) result(verdict)
        !! For designators `x%u...` and `x%w...` of one variable: 0 when u and
        !! w are distinct non-pointer data components of the known type of x
        !! (disjoint storage whatever the subscripts), 1 when u or w is a
        !! pointer component (its target is unknown), else 2 (no verdict).
        type(file_ctx_t), intent(in) :: c
        type(proc_ctx_t), intent(inout) :: p
        integer, intent(in) :: a, b
        character(len=:), allocatable :: pa, pb, ua, ub
        integer :: x, ka, kb

        verdict = 2
        pa = component_path(a)
        pb = component_path(b)
        if (index(pa, '%') == 0 .or. index(pb, '%') == 0) return
        if (pa(1:index(pa, '%')) /= pb(1:index(pb, '%'))) return
        x = tracked(p, base_name_of(c, a))
        if (x == 0) return
        if (x /= tracked(p, base_name_of(c, b))) return
        ua = first_component(pa)
        ub = first_component(pb)
        ka = component_kind(c, p%vars(x)%type_name, ua)
        kb = component_kind(c, p%vars(x)%type_name, ub)
        if (ka == 1 .or. kb == 1) then
            verdict = 1
        else if (ua /= ub .and. ka == 0 .and. kb == 0) then
            ! Pointer components further down could reach one target from
            ! both sides.
            if (index(pa, '%', back=.true.) == index(pa, '%') .and. &
                index(pb, '%', back=.true.) == index(pb, '%')) verdict = 0
        end if
    contains
        function component_path(e) result(path)
            integer, intent(in) :: e
            character(len=:), allocatable :: path

            path = ''
            if (.not. has(c, e)) return
            select type (n => c%arena%entries(e)%node)
            type is (array_slice_node)
                path = designator_path(c, n%array_index)
            type is (call_or_subscript_node)
                ! Without a base it may be a function reference.
                if (n%base_expr_index > 0) path = designator_path(c, e)
            type is (component_access_node)
                path = designator_path(c, e)
            class default
                continue
            end select
        end function component_path

        function first_component(path) result(comp)
            character(len=*), intent(in) :: path
            character(len=:), allocatable :: comp

            comp = path(index(path, '%') + 1:)
            if (index(comp, '%') > 0) comp = comp(1:index(comp, '%') - 1)
        end function first_component

    end function component_overlap

    integer function component_kind(c, declared, comp) result(kind)
        !! 0 when comp is a known non-pointer data component of the derived
        !! type declared as `type(t)` or `class(t)`, 1 for a pointer
        !! component, 2 when unknown.
        type(file_ctx_t), intent(in) :: c
        character(len=*), intent(in) :: declared, comp
        character(len=:), allocatable :: key
        integer :: m, open_at, close_at

        kind = 2
        open_at = index(declared, '(')
        close_at = index(declared, ')', back=.true.)
        if (open_at == 0 .or. close_at <= open_at) return
        key = ' '//lower(trim(adjustl(declared(open_at + 1:close_at - 1))))//'%'//comp
        do m = 1, c%set%nmod
            if (.not. allocated(c%set%mods(m)%dtypes)) cycle
            if (index(c%set%mods(m)%dtypes, key//'*') > 0) then
                kind = 1
                return
            end if
            if (index(c%set%mods(m)%dtypes, key//':') > 0 .or. &
                index(c%set%mods(m)%dtypes, key//'=') > 0) kind = 0
        end do
    end function component_kind

    logical function symbolic_disjoint(c, p, s, a, b)
        !! Some dimension indexes the designators with ranges sym + [a1, a2]
        !! and sym + [b1, b2] over one symbol that do not intersect.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: a, b
        integer, allocatable :: sa(:), sb(:)
        integer :: d, sym1, lo1, hi1, sym2, lo2, hi2

        symbolic_disjoint = .false.
        call subscripts_of(c, a, sa)
        call subscripts_of(c, b, sb)
        if (size(sa) == 0 .or. size(sa) /= size(sb)) return
        do d = 1, size(sa)
            call affine_range(c, p, s, sa(d), sym1, lo1, hi1)
            call affine_range(c, p, s, sb(d), sym2, lo2, hi2)
            if (sym1 == NOSYM .or. sym1 /= sym2) cycle
            if (hi1 < lo2 .or. hi2 < lo1) then
                symbolic_disjoint = .true.
                return
            end if
        end do
    end function symbolic_disjoint

    subroutine affine_range(c, p, s, e, sym, lo, hi)
        !! Subscript e covers sym + [lo, hi]; sym = NOSYM when unknown.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: e
        integer, intent(out) :: sym, lo, hi
        integer :: s2

        sym = NOSYM
        lo = 0
        hi = 0
        if (.not. has(c, e)) return
        select type (n => c%arena%entries(e)%node)
        type is (range_expression_node)
            if (n%start_index <= 0 .or. n%end_index <= 0 .or. n%stride_index > 0) return
            call affine(c, p, s, n%start_index, sym, lo)
            call affine(c, p, s, n%end_index, s2, hi)
            if (s2 /= sym) sym = NOSYM
        type is (array_bounds_node)
            if (n%lower_bound_index <= 0 .or. n%upper_bound_index <= 0 .or. &
                n%stride_index > 0) return
            call affine(c, p, s, n%lower_bound_index, sym, lo)
            call affine(c, p, s, n%upper_bound_index, s2, hi)
            if (s2 /= sym) sym = NOSYM
        class default
            call affine(c, p, s, e, sym, lo)
            hi = lo
        end select
    end subroutine affine_range

    subroutine subscripts_of(c, e, list)
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: e
        integer, allocatable, intent(out) :: list(:)

        allocate (list(0))
        if (.not. has(c, e)) return
        select type (n => c%arena%entries(e)%node)
        type is (call_or_subscript_node)
            if (allocated(n%arg_indices)) list = n%arg_indices
        type is (array_slice_node)
            list = n%bounds_indices(1:n%num_dimensions)
        class default
            continue
        end select
    end subroutine subscripts_of

    subroutine const_ranges(c, p, s, e, lo, hi, n, known)
        !! Index ranges of a designator per dimension; n = 0 for the whole
        !! variable. known when every range is a constant interval.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: e
        integer, intent(out) :: lo(MAXDIM), hi(MAXDIM), n
        logical, intent(out) :: known
        integer :: k, l1, h1, l2, h2

        n = 0
        known = .true.
        lo = NEG
        hi = POS
        if (.not. has(c, e)) return
        select type (x => c%arena%entries(e)%node)
        type is (call_or_subscript_node)
            if (.not. allocated(x%arg_indices)) return
            n = min(size(x%arg_indices), MAXDIM)
            do k = 1, n
                if (.not. has(c, x%arg_indices(k))) cycle
                select type (r => c%arena%entries(x%arg_indices(k))%node)
                type is (range_expression_node)
                    if (r%start_index > 0) then
                        call interval(c, p, s, r%start_index, l1, h1)
                        lo(k) = l1
                    end if
                    if (r%end_index > 0) then
                        call interval(c, p, s, r%end_index, l2, h2)
                        hi(k) = h2
                    end if
                class default
                    call interval(c, p, s, x%arg_indices(k), l1, h1)
                    lo(k) = l1
                    hi(k) = h1
                    if (l1 /= h1) known = .false.
                end select
                if (lo(k) == NEG .or. hi(k) == POS) known = .false.
            end do
        type is (array_slice_node)
            n = min(x%num_dimensions, MAXDIM)
            do k = 1, n
                if (.not. has(c, x%bounds_indices(k))) cycle
                select type (r => c%arena%entries(x%bounds_indices(k))%node)
                type is (range_expression_node)
                    if (r%start_index > 0) then
                        call interval(c, p, s, r%start_index, l1, h1)
                        lo(k) = l1
                    end if
                    if (r%end_index > 0) then
                        call interval(c, p, s, r%end_index, l2, h2)
                        hi(k) = h2
                    end if
                type is (array_bounds_node)
                    if (r%lower_bound_index > 0) then
                        call interval(c, p, s, r%lower_bound_index, l1, h1)
                        lo(k) = l1
                    end if
                    if (r%upper_bound_index > 0) then
                        call interval(c, p, s, r%upper_bound_index, l2, h2)
                        hi(k) = h2
                    end if
                class default
                    call interval(c, p, s, x%bounds_indices(k), l1, h1)
                    lo(k) = l1
                    hi(k) = h1
                end select
                if (lo(k) == NEG .or. hi(k) == POS) known = .false.
            end do
        class default
            continue
        end select
    end subroutine const_ranges

    ! ------------------------------------------------------------------
    ! Bounds and value ranges
    ! ------------------------------------------------------------------

    subroutine bounds_check(c, p, s, v, args, at)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: v, args(:), at
        integer :: d, e, lo, hi, sym, off, lbv, ubv

        if (p%vars(v)%rank == 0 .or. size(args) /= p%vars(v)%rank) return
        do d = 1, min(size(args), MAXDIM)
            e = args(d)
            if (.not. has(c, e)) cycle
            select type (n => c%arena%entries(e)%node)
            type is (range_expression_node)
                cycle
            type is (array_bounds_node)
                cycle
            class default
                continue
            end select
            if (s%elb(d, v) == NOSYM .and. s%eub(d, v) == NOSYM) cycle
            call interval(c, p, s, e, lo, hi)
            call affine(c, p, s, e, sym, off)
            lbv = NEG
            ubv = POS
            if (s%elb(d, v) == 0) lbv = s%elo(d, v)
            if (s%eub(d, v) == 0) ubv = s%euo(d, v)
            if (s%eub(d, v) > 0) then
                if (s%hi(s%eub(d, v)) /= POS) ubv = sat_add(s%hi(s%eub(d, v)), &
                    s%euo(d, v))
            end if
            ! Index provably below the lower or above the upper bound.
            if (lbv /= NEG .and. hi /= POS .and. hi < lbv) then
                call report(c, p, SAFETY_BOUNDS_DEFINITE, at, 'index '// &
                    range_text(lo, hi)//' of '//p%vars(v)%name//' is below its lower &
                    &bound '//itoa(lbv)//zero_size_note(s, v, d, sym, off))
                cycle
            end if
            if (s%eub(d, v) == 0 .and. lo /= NEG .and. lo > s%euo(d, v)) then
                call report(c, p, SAFETY_BOUNDS_DEFINITE, at, 'index '// &
                    range_text(lo, hi)//' of '//p%vars(v)%name// &
                    ' is above its upper bound '//itoa(s%euo(d, v)))
                cycle
            end if
            if (sym > 0 .and. sym == s%eub(d, v) .and. off > s%euo(d, v)) then
                call report(c, p, SAFETY_BOUNDS_DEFINITE, at, 'index of '// &
                    p%vars(v)%name//' exceeds its upper bound by '// &
                    itoa(off - s%euo(d, v)))
                cycle
            end if
            if (sym > 0 .and. sym == s%elb(d, v) .and. off < s%elo(d, v)) then
                call report(c, p, SAFETY_BOUNDS_DEFINITE, at, 'index of '// &
                    p%vars(v)%name//' is below its lower bound by '// &
                    itoa(s%elo(d, v) - off))
                cycle
            end if
            ! Last element of an extent that may be zero.
            if (sym > 0 .and. sym == s%eub(d, v) .and. off == s%euo(d, v) .and. &
                lbv /= NEG .and. lo < lbv) then
                call report(c, p, SAFETY_BOUNDS_MAYBE, at, p%vars(v)%name// &
                    ' may have zero size here: index '//var_label(p, sym, off)// &
                    ' is not known to be at least '//itoa(lbv))
                cycle
            end if
            ! Loop index running past the extent on its last iteration.
            if (sym > 0 .and. s%eub(d, v) > 0) then
                if (s%sub(sym) == s%eub(d, v) .and. sat_add(s%suo(sym), off) > &
                    s%euo(d, v)) then
                    call report(c, p, SAFETY_BOUNDS_MAYBE, at, 'index of '// &
                        p%vars(v)%name//' may exceed its upper bound by '// &
                        itoa(sat_add(s%suo(sym), off) - s%euo(d, v)))
                    cycle
                end if
            end if
            ! Finite index range partly outside constant bounds.
            if (lo /= NEG .and. hi /= POS .and. lbv /= NEG .and. lo < lbv) then
                call report(c, p, SAFETY_BOUNDS_MAYBE, at, 'index '// &
                    range_text(lo, hi)//' of '//p%vars(v)%name// &
                    ' may be below its lower bound '//itoa(lbv))
            else if (lo /= NEG .and. hi /= POS .and. ubv /= POS .and. hi > ubv .and. &
                s%eub(d, v) == 0) then
                call report(c, p, SAFETY_BOUNDS_MAYBE, at, 'index '// &
                    range_text(lo, hi)//' of '//p%vars(v)%name// &
                    ' may be above its upper bound '//itoa(ubv))
            end if
        end do
    end subroutine bounds_check

    function zero_size_note(s, v, d, sym, off) result(text)
        type(fstate_t), intent(in) :: s
        integer, intent(in) :: v, d, sym, off
        character(len=:), allocatable :: text

        text = ''
        if (sym > 0 .and. sym == s%eub(d, v) .and. off == s%euo(d, v)) &
            text = ' (the array has zero size)'
    end function zero_size_note

    function var_label(p, sym, off) result(text)
        type(proc_ctx_t), intent(in) :: p
        integer, intent(in) :: sym, off
        character(len=:), allocatable :: text

        text = p%vars(sym)%name
        if (off > 0) text = text//'+'//itoa(off)
        if (off < 0) text = text//itoa(off)
    end function var_label

    function range_text(lo, hi) result(text)
        integer, intent(in) :: lo, hi
        character(len=:), allocatable :: text

        if (lo == hi) then
            text = itoa(lo)
        else
            text = 'in ['
            if (lo == NEG) then
                text = text//'-inf'
            else
                text = text//itoa(lo)
            end if
            text = text//', '
            if (hi == POS) then
                text = text//'inf]'
            else
                text = text//itoa(hi)//']'
            end if
        end if
    end function range_text

    recursive subroutine interval(c, p, s, e, lo, hi)
        !! Integer value range of expression e.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: e
        integer, intent(out) :: lo, hi
        integer :: l1, h1, l2, h2, v, ios, value, w, d

        lo = NEG
        hi = POS
        if (.not. has(c, e)) return
        select type (n => c%arena%entries(e)%node)
        type is (literal_node)
            if (.not. allocated(n%value)) return
            if (index(lower(n%value), '.true.') == 1) then
                lo = 1
                hi = 1
                return
            else if (index(lower(n%value), '.false.') == 1) then
                lo = 0
                hi = 0
                return
            end if
            if (scan(n%value, '._''"eEdD') > 0 .and. .not. is_int_literal(n%value)) &
                return
            if (.not. is_int_literal(n%value)) return
            read (n%value, *, iostat=ios) value
            if (ios /= 0) return
            lo = value
            hi = value
        type is (identifier_node)
            v = lookup(p, n%name)
            if (v == 0) return
            if (p%vars(v)%has_value) then
                lo = p%vars(v)%value
                hi = lo
                return
            end if
            if (p%vars(v)%ambiguous .or. .not. (p%vars(v)%is_int .or. &
                p%vars(v)%is_bool)) return
            call state_ensure(s, p%vars, p%nv)
            lo = s%lo(v)
            hi = s%hi(v)
        type is (binary_op_node)
            if (.not. allocated(n%operator)) return
            call interval(c, p, s, n%right_index, l2, h2)
            if (n%left_index <= 0) then
                if (trim(n%operator) == '-') then
                    lo = negate(h2)
                    hi = negate(l2)
                end if
                return
            end if
            call interval(c, p, s, n%left_index, l1, h1)
            select case (trim(n%operator))
            case ('+')
                lo = sat_add(l1, l2)
                hi = sat_add(h1, h2)
            case ('-')
                lo = sat_add(l1, negate(h2))
                hi = sat_add(h1, negate(l2))
            case ('*')
                if (any([l1, h1, l2, h2] == NEG) .or. any([l1, h1, l2, h2] == POS)) &
                    return
                lo = min(sat_mul(l1, l2), sat_mul(l1, h2), sat_mul(h1, l2), &
                    sat_mul(h1, h2))
                hi = max(sat_mul(l1, l2), sat_mul(l1, h2), sat_mul(h1, l2), &
                    sat_mul(h1, h2))
            case ('/')
                if (l2 >= 1 .and. l1 >= 0 .and. h1 /= POS .and. h2 /= POS) then
                    lo = l1/h2
                    hi = h1/l2
                end if
            case default
                return
            end select
        type is (call_or_subscript_node)
            if (lower(n%name) /= 'size' .or. .not. allocated(n%arg_indices)) return
            if (lookup(p, n%name) > 0) return
            lo = 0
            if (size(n%arg_indices) /= 1) return
            w = whole_var(c, p, arg_value(c, n%arg_indices(1)))
            if (w == 0) return
            if (p%vars(w)%rank /= 1) return
            call state_ensure(s, p%vars, p%nv)
            d = 1
            if (s%elb(d, w) == 0 .and. s%eub(d, w) == 0) then
                lo = max(0, s%euo(d, w) - s%elo(d, w) + 1)
                hi = lo
            else if (s%elb(d, w) == 0 .and. s%elo(d, w) == 1 .and. s%eub(d, w) > 0) then
                lo = max(0, sat_add(s%lo(s%eub(d, w)), s%euo(d, w)))
                hi = sat_add(s%hi(s%eub(d, w)), s%euo(d, w))
                if (hi /= POS) hi = max(hi, 0)
            end if
        class default
            return
        end select
    end subroutine interval

    pure logical function is_int_literal(text)
        character(len=*), intent(in) :: text
        integer :: k

        is_int_literal = len_trim(text) > 0
        do k = 1, len_trim(text)
            if (index('0123456789', text(k:k)) == 0) then
                if (k == 1 .and. (text(k:k) == '-' .or. text(k:k) == '+')) cycle
                is_int_literal = .false.
                return
            end if
        end do
    end function is_int_literal

    pure integer function negate(x)
        integer, intent(in) :: x

        if (x == NEG) then
            negate = POS
        else if (x == POS) then
            negate = NEG
        else
            negate = -x
        end if
    end function negate

    recursive subroutine affine(c, p, s, e, sym, off)
        !! e = var(sym) + off with sym = 0 for a constant, NOSYM if neither.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: e
        integer, intent(out) :: sym, off
        integer :: s2, o2, lo, hi, v, w

        sym = NOSYM
        off = 0
        if (.not. has(c, e)) return
        call interval(c, p, s, e, lo, hi)
        if (lo == hi .and. lo /= NEG .and. lo /= POS) then
            sym = 0
            off = lo
            return
        end if
        select type (n => c%arena%entries(e)%node)
        type is (identifier_node)
            v = lookup(p, n%name)
            if (v == 0) return
            if (p%vars(v)%ambiguous .or. .not. p%vars(v)%is_int) return
            sym = v
        type is (binary_op_node)
            if (.not. allocated(n%operator) .or. n%left_index <= 0) return
            select case (trim(n%operator))
            case ('+', '-')
                call affine(c, p, s, n%left_index, sym, off)
                call affine(c, p, s, n%right_index, s2, o2)
                if (sym == NOSYM .or. s2 == NOSYM) then
                    sym = NOSYM
                    return
                end if
                if (trim(n%operator) == '-') then
                    if (s2 /= 0) then
                        sym = NOSYM
                        return
                    end if
                    o2 = -o2
                end if
                if (sym /= 0 .and. s2 /= 0) then
                    sym = NOSYM
                    return
                end if
                if (sym == 0) sym = s2
                off = sat_add(off, o2)
            case default
                return
            end select
        type is (call_or_subscript_node)
            ! size(a) of a rank-1 array with lower bound 1 is its upper bound.
            if (lower(n%name) /= 'size' .or. .not. allocated(n%arg_indices)) return
            if (lookup(p, n%name) > 0 .or. size(n%arg_indices) /= 1) return
            w = whole_var(c, p, arg_value(c, n%arg_indices(1)))
            if (w == 0) return
            if (p%vars(w)%rank /= 1) return
            if (s%elb(1, w) == 0 .and. s%elo(1, w) == 1 .and. s%eub(1, w) > 0) then
                sym = s%eub(1, w)
                off = s%euo(1, w)
            end if
        class default
            return
        end select
    end subroutine affine

    recursive subroutine refine(c, p, s, cond, truth)
        !! Restrict s to the paths where cond has value truth.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: cond
        logical, intent(in) :: truth
        type(fstate_t) :: other
        character(len=:), allocatable :: op
        integer :: v, operand

        if (.not. has(c, cond) .or. .not. s%live) return
        select type (n => c%arena%entries(cond)%node)
        type is (literal_node)
            if (.not. allocated(n%value)) return
            if ((lower(n%value) == '.false.' .and. truth) .or. &
                (lower(n%value) == '.true.' .and. .not. truth)) call state_dead(s)
        type is (identifier_node)
            v = tracked(p, n%name)
            if (v == 0) return
            if (.not. p%vars(v)%is_bool) return
            call bound_var(p, s, v, '==', merge(1, 0, truth))
        type is (binary_op_node)
            if (.not. allocated(n%operator)) return
            op = lower(trim(n%operator))
            if (op == '.not.') then
                operand = n%right_index
                if (operand <= 0) operand = n%left_index
                call refine(c, p, s, operand, .not. truth)
            else if ((op == '.and.' .and. truth) .or. (op == '.or.' .and. &
                .not. truth)) then
                call refine(c, p, s, n%left_index, truth)
                call refine(c, p, s, n%right_index, truth)
            else if (op == '.and.' .or. op == '.or.') then
                other = s
                call refine(c, p, s, n%left_index, truth)
                call refine(c, p, other, n%right_index, truth)
                call state_join(s, other, p%vars, p%nv)
            else
                call refine_compare(c, p, s, n, op, truth)
            end if
        type is (call_or_subscript_node)
            if (lower(n%name) == 'present' .and. .not. truth .and. &
                allocated(n%arg_indices)) then
                ! An absent optional dummy has nothing to define or allocate.
                if (size(n%arg_indices) /= 1) return
                v = whole_var(c, p, arg_value(c, n%arg_indices(1)))
                if (v == 0) return
                call state_ensure(s, p%vars, p%nv)
                s%df(v) = DF_D
                if (stateful(p%vars(v))) s%al(v) = AL_T
                return
            end if
            if (lower(n%name) /= 'allocated' .and. lower(n%name) /= 'associated') &
                return
            if (.not. allocated(n%arg_indices)) return
            if (size(n%arg_indices) /= 1) return
            v = whole_var(c, p, arg_value(c, n%arg_indices(1)))
            if (v == 0) v = comp_var(c, p, arg_value(c, n%arg_indices(1)))
            if (v == 0) return
            if (.not. stateful(p%vars(v))) return
            call state_ensure(s, p%vars, p%nv)
            if (truth) then
                if (s%al(v) == AL_U) then
                    call state_dead(s)
                    return
                end if
                s%al(v) = AL_A
            else
                if (s%al(v) == AL_A) then
                    call state_dead(s)
                    return
                end if
                s%al(v) = AL_U
            end if
        class default
            return
        end select
    end subroutine refine

    recursive subroutine refine_compare(c, p, s, n, op, truth)
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        type(binary_op_node), intent(in) :: n
        character(len=*), intent(in) :: op
        logical, intent(in) :: truth
        character(len=2) :: rel
        integer :: ls, lo_, rs, ro, l, h

        rel = relation(op)
        if (rel == '') return
        if (.not. truth) rel = inverse(rel)
        call affine(c, p, s, n%left_index, ls, lo_)
        call affine(c, p, s, n%right_index, rs, ro)
        if (ls > 0 .and. rs == 0) then
            ! x + a rel c  ->  x rel c - a
            call bound_var(p, s, ls, rel, sat_add(ro, -lo_))
        else if (rs > 0 .and. ls == 0) then
            call bound_var(p, s, rs, mirror(rel), sat_add(lo_, -ro))
        else if (ls > 0 .and. rs > 0 .and. ls /= rs) then
            ! x + a rel y + b: a symbolic upper bound of x or of y.
            select case (rel)
            case ('<')
                call relate_below(s, ls, rs, sat_add(sat_add(ro, -lo_), -1))
            case ('<=')
                call relate_below(s, ls, rs, sat_add(ro, -lo_))
            case ('>')
                call relate_below(s, rs, ls, sat_add(sat_add(lo_, -ro), -1))
            case ('>=')
                call relate_below(s, rs, ls, sat_add(lo_, -ro))
            case ('==')
                call relate_below(s, ls, rs, sat_add(ro, -lo_))
                call relate_below(s, rs, ls, sat_add(lo_, -ro))
            case default
                continue
            end select
        else if (ls > 0 .and. rs == NOSYM) then
            call interval(c, p, s, n%right_index, l, h)
            if (rel == '>' .or. rel == '>=') then
                if (l /= NEG) call bound_var(p, s, ls, rel, sat_add(l, -lo_))
            else if (rel == '<' .or. rel == '<=') then
                if (h /= POS) call bound_var(p, s, ls, rel, sat_add(h, -lo_))
            end if
        end if
    end subroutine refine_compare

    subroutine relate_below(s, x, y, k)
        !! x <= y + k holds: keep it as the symbolic upper bound of x unless x
        !! already has a tighter one against y.
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: x, y, k

        if (x > s%n .or. y > s%n) return
        if (s%sub(x) == y) then
            s%suo(x) = min(s%suo(x), k)
        else
            s%sub(x) = y
            s%suo(x) = k
        end if
    end subroutine relate_below

    subroutine bound_var(p, s, v, rel, k)
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: v, k
        character(len=2), intent(in) :: rel

        call state_ensure(s, p%vars, p%nv)
        if (p%vars(v)%has_value) then
            if (.not. holds(p%vars(v)%value, rel, k)) call state_dead(s)
            return
        end if
        select case (rel)
        case ('>')
            s%lo(v) = max(s%lo(v), sat_add(k, 1))
        case ('>=')
            s%lo(v) = max(s%lo(v), k)
        case ('<')
            s%hi(v) = min(s%hi(v), sat_add(k, -1))
        case ('<=')
            s%hi(v) = min(s%hi(v), k)
        case ('==')
            s%lo(v) = max(s%lo(v), k)
            s%hi(v) = min(s%hi(v), k)
        case ('/=')
            if (s%lo(v) == k) s%lo(v) = sat_add(k, 1)
            if (s%hi(v) == k) s%hi(v) = sat_add(k, -1)
        case default
            return
        end select
        if (s%lo(v) > s%hi(v)) then
            call state_dead(s)
            return
        end if
        call apply_correlations(s, v, rel, k)
    end subroutine bound_var

    subroutine apply_correlations(s, w, rel, k)
        !! Variables whose state depends on status variable w take the state
        !! of the outcome that the refined value of w selects.
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: w, k
        character(len=2), intent(in) :: rel
        integer :: x
        logical :: success, failure

        do x = 1, s%n
            if (s%cw(x) /= w) cycle
            success = s%lo(w) == s%cval(x) .and. s%hi(w) == s%cval(x)
            failure = s%cval(x) < s%lo(w) .or. s%cval(x) > s%hi(w) .or. &
                (rel == '/=' .and. k == s%cval(x))
            if (success) then
                if (s%cain(x) /= 0) s%al(x) = s%cain(x)
                if (s%cdin(x) /= 0) s%df(x) = s%cdin(x)
                s%tg(1, x) = NOSYM
                s%cw(x) = 0
            else if (failure) then
                if (s%caout(x) /= 0) s%al(x) = s%caout(x)
                if (s%cdout(x) /= 0) s%df(x) = s%cdout(x)
                s%tg(1, x) = NOSYM
                s%cw(x) = 0
            end if
        end do
    end subroutine apply_correlations

    pure logical function holds(x, rel, k)
        integer, intent(in) :: x, k
        character(len=2), intent(in) :: rel

        select case (rel)
        case ('>')
            holds = x > k
        case ('>=')
            holds = x >= k
        case ('<')
            holds = x < k
        case ('<=')
            holds = x <= k
        case ('==')
            holds = x == k
        case ('/=')
            holds = x /= k
        case default
            holds = .true.
        end select
    end function holds

    pure function relation(op) result(rel)
        character(len=*), intent(in) :: op
        character(len=2) :: rel

        select case (op)
        case ('>', '.gt.')
            rel = '>'
        case ('>=', '.ge.')
            rel = '>='
        case ('<', '.lt.')
            rel = '<'
        case ('<=', '.le.')
            rel = '<='
        case ('==', '.eq.')
            rel = '=='
        case ('/=', '.ne.')
            rel = '/='
        case default
            rel = ''
        end select
    end function relation

    pure function inverse(rel) result(out)
        character(len=2), intent(in) :: rel
        character(len=2) :: out

        select case (rel)
        case ('>')
            out = '<='
        case ('>=')
            out = '<'
        case ('<')
            out = '>='
        case ('<=')
            out = '>'
        case ('==')
            out = '/='
        case default
            out = '=='
        end select
    end function inverse

    pure function mirror(rel) result(out)
        character(len=2), intent(in) :: rel
        character(len=2) :: out

        select case (rel)
        case ('>')
            out = '<'
        case ('>=')
            out = '<='
        case ('<')
            out = '>'
        case ('<=')
            out = '>='
        case default
            out = rel
        end select
    end function mirror

    recursive logical function is_scalar_expr(c, p, e) result(scalar)
        !! True only when e certainly has rank 0: literals, rank-0 variables,
        !! elements with scalar subscripts and operations on these.
        type(file_ctx_t), intent(in) :: c
        type(proc_ctx_t), intent(in) :: p
        integer, intent(in) :: e
        integer :: v, k

        scalar = .false.
        if (.not. has(c, e)) return
        select type (n => c%arena%entries(e)%node)
        type is (literal_node)
            scalar = .true.
        type is (identifier_node)
            v = tracked(p, n%name)
            if (v == 0) return
            scalar = p%vars(v)%rank == 0 .and. p%vars(v)%type_name /= 'unknown' &
                .and. .not. p%vars(v)%is_derived
        type is (binary_op_node)
            scalar = .true.
            if (n%left_index > 0) scalar = is_scalar_expr(c, p, n%left_index)
            if (scalar .and. n%right_index > 0) scalar = is_scalar_expr(c, p, &
                n%right_index)
        type is (call_or_subscript_node)
            v = tracked(p, n%name)
            if (v == 0) return
            if (p%vars(v)%rank == 0 .or. p%vars(v)%is_derived) return
            if (.not. allocated(n%arg_indices)) return
            if (size(n%arg_indices) /= p%vars(v)%rank) return
            if (any_range(c, n%arg_indices)) return
            scalar = .true.
            do k = 1, size(n%arg_indices)
                if (.not. is_scalar_expr(c, p, n%arg_indices(k))) scalar = .false.
            end do
        class default
            return
        end select
    end function is_scalar_expr

    subroutine overflow_check(c, p, s, e, t, at)
        !! A default-integer target receiving a value proven outside the
        !! 32-bit range overflows.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: e, t, at
        integer :: v
        integer(int64) :: lo, hi
        logical :: known
        integer(int64), parameter :: I32 = 2147483647_int64

        v = whole_var(c, p, t)
        if (v == 0) return
        if (.not. p%vars(v)%is_default_int) return
        if (.not. product_of_default(c, p, e)) return
        call interval64(c, p, s, e, lo, hi, known)
        if (known .and. (lo > I32 .or. hi < -I32 - 1)) then
            call report(c, p, SAFETY_OVERFLOW_DEFINITE, at, 'default integer '// &
                p%vars(v)%name//' receives a value beyond the 32-bit range')
        else if (known .and. (hi > I32 .or. lo < -I32 - 1)) then
            call report(c, p, SAFETY_OVERFLOW_MAYBE, at, 'default integer '// &
                p%vars(v)%name//' may receive a value beyond the 32-bit range')
        else if (size_product(c, e)) then
            call report(c, p, SAFETY_OVERFLOW_MAYBE, at, 'product of sizes in &
                &default integer '//p%vars(v)%name//' overflows above 2**31-1')
        end if
    end subroutine overflow_check

    recursive subroutine interval64(c, p, s, e, lo, hi, known)
        !! Exact 64-bit range of default-integer arithmetic on bounded operands.
        type(file_ctx_t), intent(inout) :: c
        type(proc_ctx_t), intent(inout) :: p
        type(fstate_t), intent(inout) :: s
        integer, intent(in) :: e
        integer(int64), intent(out) :: lo, hi
        logical, intent(out) :: known
        integer(int64) :: l1, h1, l2, h2, cand(4)
        integer :: a, b
        logical :: k1, k2

        known = .false.
        lo = 0
        hi = 0
        if (.not. has(c, e)) return
        select type (n => c%arena%entries(e)%node)
        type is (binary_op_node)
            if (.not. allocated(n%operator) .or. n%left_index <= 0) return
            call interval64(c, p, s, n%left_index, l1, h1, k1)
            call interval64(c, p, s, n%right_index, l2, h2, k2)
            if (.not. (k1 .and. k2)) return
            select case (trim(n%operator))
            case ('+')
                lo = l1 + l2
                hi = h1 + h2
            case ('-')
                lo = l1 - h2
                hi = h1 - l2
            case ('*')
                if (max(abs(l1), abs(h1)) > 3037000499_int64 .or. &
                    max(abs(l2), abs(h2)) > 3037000499_int64) return
                cand = [l1*l2, l1*h2, h1*l2, h1*h2]
                lo = minval(cand)
                hi = maxval(cand)
            case default
                return
            end select
            known = .true.
        class default
            call interval(c, p, s, e, a, b)
            if (a == NEG .or. b == POS) return
            lo = int(a, int64)
            hi = int(b, int64)
            known = .true.
        end select
    end subroutine interval64

    recursive logical function product_of_default(c, p, e) result(yes)
        !! e is integer arithmetic on default-kind operands.
        type(file_ctx_t), intent(in) :: c
        type(proc_ctx_t), intent(in) :: p
        integer, intent(in) :: e
        integer :: v

        yes = .false.
        if (.not. has(c, e)) return
        select type (n => c%arena%entries(e)%node)
        type is (literal_node)
            if (allocated(n%value)) yes = is_int_literal(n%value)
        type is (identifier_node)
            v = lookup(p, n%name)
            if (v > 0) yes = p%vars(v)%is_default_int
        type is (binary_op_node)
            yes = .true.
            if (n%left_index > 0) yes = product_of_default(c, p, n%left_index)
            if (yes) yes = product_of_default(c, p, n%right_index)
        type is (call_or_subscript_node)
            yes = lower(n%name) == 'size' .and. allocated(n%arg_indices)
            if (yes) yes = size(n%arg_indices) <= 2
        class default
            return
        end select
    end function product_of_default

    logical function size_product(c, e)
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: e

        size_product = .false.
        if (.not. has(c, e)) return
        select type (n => c%arena%entries(e)%node)
        type is (binary_op_node)
            if (.not. allocated(n%operator)) return
            if (trim(n%operator) /= '*') return
            size_product = is_size_call(c, n%left_index) .and. &
                is_size_call(c, n%right_index)
        class default
            return
        end select
    end function size_product

    logical function is_size_call(c, e)
        type(file_ctx_t), intent(in) :: c
        integer, intent(in) :: e

        is_size_call = .false.
        if (.not. has(c, e)) return
        select type (n => c%arena%entries(e)%node)
        type is (call_or_subscript_node)
            is_size_call = lower(n%name) == 'size'
        class default
            return
        end select
    end function is_size_call

end module safety_analysis
