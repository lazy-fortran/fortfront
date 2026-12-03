module semantic_implicit_typing
    ! Implicit typing of standard Fortran (F2023 8.7): a name without a type
    ! declaration takes the type its first letter maps to in the scoping
    ! unit. The map starts with I-N integer and the other letters real, a
    ! contained scoping unit starts from its host's map, and IMPLICIT
    ! statements of a unit change it.
    use ast_arena_modern, only: ast_arena_t
    use ast_nodes_core, only: program_node
    use ast_nodes_data, only: declaration_node, module_node, submodule_node, &
                              parameter_declaration_node
    use ast_nodes_procedure, only: function_def_node, subroutine_def_node
    use ast_nodes_misc, only: implicit_statement_node, use_statement_node
    use ast_nodes_legacy, only: enum_node
    use type_system_unified, only: mono_type_t, create_mono_type, TINT, TREAL, &
                                   TCHAR, TLOGICAL, TCOMPLEX, TDOUBLE
    use string_utils_mod, only: to_lower
    use semantic_literal_form_validation, only: is_iso_fortran_env_entity
    implicit none
    private

    public :: implicit_type_of, type_implicit_entities

    integer, parameter :: MAX_UNITS = 16

contains

    ! Implicit type of name in the scoping unit containing node_index. False
    ! when the name has no implicit type there (IMPLICIT NONE, an unsupported
    ! type kind), is declared in an enclosing unit, or may come from a module.
    logical function implicit_type_of(arena, node_index, name, typ, &
                                      result_of_unit) result(found)
        type(ast_arena_t), intent(in) :: arena
        integer, intent(in) :: node_index
        character(len=*), intent(in) :: name
        type(mono_type_t), intent(out) :: typ
        ! The name is the result of the innermost unit, whose header has no
        ! type for it.
        logical, intent(in), optional :: result_of_unit
        integer :: units(MAX_UNITS), n, u, i, letter
        integer :: kinds(26), lengths(26)
        integer, allocatable :: body(:)
        character :: first

        found = .false.
        if (len_trim(name) == 0) return
        first = to_lower(name(1:1))
        if (first < 'a' .or. first > 'z') return
        letter = iachar(first) - iachar('a') + 1

        call enclosing_units(arena, node_index, units, n)
        if (n == 0) return

        kinds = TREAL
        kinds(9:14) = TINT
        lengths = 0
        do u = n, 1, -1
            if (.not. (u == 1 .and. present(result_of_unit))) then
                if (typed_by_unit(arena, units(u), name)) return
            end if
            call unit_body(arena, units(u), body)
            do i = 1, size(body)
                if (.not. arena%has_node_at(body(i))) cycle
                select type (stmt => arena%entries(body(i))%node)
                type is (implicit_statement_node)
                    call apply_implicit(stmt, kinds, lengths)
                type is (declaration_node)
                    if (declares(stmt, name)) return
                type is (use_statement_node)
                    if (may_import(arena, stmt, name)) return
                type is (enum_node)
                    if (enumerates(stmt, name)) return
                end select
            end do
        end do

        if (kinds(letter) == 0) return
        if (kinds(letter) == TCHAR) then
            typ = create_mono_type(TCHAR, char_size=lengths(letter))
        else
            typ = create_mono_type(kinds(letter))
        end if
        found = .true.
    end function implicit_type_of

    ! Scoping units around node_index, innermost first.
    subroutine enclosing_units(arena, node_index, units, n)
        type(ast_arena_t), intent(in) :: arena
        integer, intent(in) :: node_index
        integer, intent(out) :: units(:)
        integer, intent(out) :: n
        integer :: idx, steps

        n = 0
        idx = node_index
        steps = 0
        do while (idx > 0 .and. idx <= arena%size .and. steps < arena%size)
            steps = steps + 1
            if (arena%has_node_at(idx)) then
                select type (node => arena%entries(idx)%node)
                type is (program_node)
                    call push(idx)
                type is (function_def_node)
                    call push(idx)
                type is (subroutine_def_node)
                    call push(idx)
                type is (module_node)
                    call push(idx)
                type is (submodule_node)
                    call push(idx)
                end select
            end if
            idx = arena%entries(idx)%parent_index
        end do
    contains
        subroutine push(unit)
            integer, intent(in) :: unit
            if (n == size(units)) return
            n = n + 1
            units(n) = unit
        end subroutine push
    end subroutine enclosing_units

    ! True when the unit header types name: a function result, or a dummy
    ! argument whose declaration was merged into the argument list.
    logical function typed_by_unit(arena, unit, name) result(typed)
        type(ast_arena_t), intent(in) :: arena
        integer, intent(in) :: unit
        character(len=*), intent(in) :: name
        integer, allocatable :: params(:)
        integer :: i

        typed = .false.
        select type (node => arena%entries(unit)%node)
        type is (function_def_node)
            if (allocated(node%name)) typed = same_name(node%name, name)
            if (allocated(node%result_variable)) typed = typed .or. &
                                                   same_name(node%result_variable, name)
            if (allocated(node%param_indices)) params = node%param_indices
        type is (subroutine_def_node)
            if (allocated(node%param_indices)) params = node%param_indices
        end select
        if (typed .or. .not. allocated(params)) return
        do i = 1, size(params)
            if (.not. arena%has_node_at(params(i))) cycle
            select type (param => arena%entries(params(i))%node)
            type is (parameter_declaration_node)
                if (.not. allocated(param%name)) cycle
                if (.not. same_name(param%name, name)) cycle
                if (allocated(param%type_name)) typed = len_trim(param%type_name) > 0
            end select
        end do
    end function typed_by_unit

    subroutine unit_body(arena, unit, body)
        type(ast_arena_t), intent(in) :: arena
        integer, intent(in) :: unit
        integer, allocatable, intent(out) :: body(:)

        select type (node => arena%entries(unit)%node)
        type is (program_node)
            if (allocated(node%body_indices)) body = node%body_indices
        type is (function_def_node)
            if (allocated(node%body_indices)) body = node%body_indices
        type is (subroutine_def_node)
            if (allocated(node%body_indices)) body = node%body_indices
        type is (module_node)
            if (allocated(node%declaration_indices)) body = node%declaration_indices
        type is (submodule_node)
            if (allocated(node%declaration_indices)) body = node%declaration_indices
        end select
        if (.not. allocated(body)) allocate (body(0))
    end subroutine unit_body

    subroutine apply_implicit(stmt, kinds, lengths)
        type(implicit_statement_node), intent(in) :: stmt
        integer, intent(inout) :: kinds(26), lengths(26)
        integer :: i, a, b, kind_code

        if (stmt%is_none) then
            if (allocated(stmt%none_spec)) then
                if (index(to_lower(stmt%none_spec), 'type') == 0) return
            end if
            kinds = 0
            return
        end if
        if (.not. allocated(stmt%letter_specs)) return
        kind_code = spec_kind(stmt)
        do i = 1, size(stmt%letter_specs)
            a = iachar(to_lower(stmt%letter_specs(i)%start_letter)) - iachar('a') + 1
            b = iachar(to_lower(stmt%letter_specs(i)%end_letter)) - iachar('a') + 1
            if (b < a) b = a
            if (a < 1 .or. b > 26) cycle
            kinds(a:b) = kind_code
            lengths(a:b) = 1
            if (stmt%type_spec%has_length) lengths(a:b) = stmt%type_spec%length_value
        end do
    end subroutine apply_implicit

    ! Type code of an IMPLICIT type spec, 0 for kinds without a type code.
    integer function spec_kind(stmt) result(code)
        type(implicit_statement_node), intent(in) :: stmt
        character(len=:), allocatable :: type_name
        integer :: kind_value

        code = 0
        if (.not. allocated(stmt%type_spec%type_name)) return
        type_name = to_lower(trim(stmt%type_spec%type_name))
        kind_value = 0
        if (stmt%type_spec%has_kind) kind_value = stmt%type_spec%kind_value
        select case (type_name)
        case ('integer')
            if (kind_value == 0 .or. kind_value == 4) code = TINT
        case ('real')
            if (kind_value == 0 .or. kind_value == 4) code = TREAL
            if (kind_value == 8) code = TDOUBLE
        case ('double', 'doubleprecision', 'double precision')
            code = TDOUBLE
        case ('logical')
            if (kind_value == 0 .or. kind_value == 4) code = TLOGICAL
        case ('complex')
            if (kind_value == 0 .or. kind_value == 4) code = TCOMPLEX
        case ('character')
            if (stmt%type_spec%length_value >= 0) code = TCHAR
        end select
    end function spec_kind

    logical function declares(decl, name)
        type(declaration_node), intent(in) :: decl
        character(len=*), intent(in) :: name
        integer :: i

        declares = .false.
        if (untyped(decl) .and. .not. decl%is_external) return
        if (allocated(decl%var_name)) declares = same_name(decl%var_name, name)
        if (declares) return
        if (.not. allocated(decl%var_names)) return
        do i = 1, size(decl%var_names)
            if (same_name(decl%var_names(i), name)) declares = .true.
        end do
    end function declares

    logical function enumerates(enum, name)
        type(enum_node), intent(in) :: enum
        character(len=*), intent(in) :: name
        integer :: i

        enumerates = .false.
        if (.not. allocated(enum%enumerator_names)) return
        do i = 1, size(enum%enumerator_names)
            if (same_name(enum%enumerator_names(i)%s, name)) enumerates = .true.
        end do
    end function enumerates

    logical function untyped(decl)
        type(declaration_node), intent(in) :: decl

        untyped = .true.
        if (allocated(decl%type_name)) untyped = len_trim(decl%type_name) == 0
    end function untyped

    ! Entities that have no type yet take their implicit type: arrays
    ! declared only by a DIMENSION statement, dummy arguments and function
    ! results without a type declaration.
    subroutine type_implicit_entities(arena)
        type(ast_arena_t), intent(inout) :: arena
        type(mono_type_t) :: typ
        character(len=:), allocatable :: result_name
        integer :: i

        do i = 1, arena%size
            if (.not. arena%has_node_at(i)) cycle
            select type (node => arena%entries(i)%node)
            type is (declaration_node)
                if (.not. node%is_array .or. .not. untyped(node)) cycle
                if (.not. allocated(node%var_name)) cycle
                if (node%is_external) cycle
                if (.not. implicit_type_of(arena, i, node%var_name, typ)) cycle
                if (typ%kind == TCHAR) cycle
                node%type_name = type_name_of(typ)
            type is (parameter_declaration_node)
                if (.not. allocated(node%name)) cycle
                if (allocated(node%type_name)) then
                    if (len_trim(node%type_name) > 0) cycle
                end if
                if (.not. implicit_type_of(arena, i, node%name, typ)) cycle
                if (typ%kind == TCHAR) cycle
                node%type_name = type_name_of(typ)
            type is (function_def_node)
                if (allocated(node%return_type)) then
                    if (len_trim(node%return_type) > 0) cycle
                end if
                if (.not. allocated(node%name)) cycle
                result_name = node%name
                if (allocated(node%result_variable)) then
                    if (len_trim(node%result_variable) > 0) &
                        result_name = node%result_variable
                end if
                if (.not. implicit_type_of(arena, i, result_name, typ, &
                                           result_of_unit=.true.)) cycle
                if (typ%kind == TCHAR) cycle
                node%return_type = type_name_of(typ)
            end select
        end do
    end subroutine type_implicit_entities

    function type_name_of(typ) result(name)
        type(mono_type_t), intent(in) :: typ
        character(len=:), allocatable :: name

        select case (typ%kind)
        case (TINT)
            name = 'integer'
        case (TDOUBLE)
            name = 'double precision'
        case (TLOGICAL)
            name = 'logical'
        case (TCOMPLEX)
            name = 'complex'
        case default
            name = 'real'
        end select
    end function type_name_of

    ! True unless name is known not to come from the module: an intrinsic
    ! module that does not export it, an ONLY list without it, or a module
    ! of this source that neither declares it nor uses another module.
    logical function may_import(arena, stmt, name)
        type(ast_arena_t), intent(in) :: arena
        type(use_statement_node), intent(in) :: stmt
        character(len=*), intent(in) :: name
        character(len=:), allocatable :: module_name
        integer :: i

        may_import = .false.
        if (stmt%has_only) then
            if (allocated(stmt%only_list)) then
                do i = 1, size(stmt%only_list)
                    if (same_name(stmt%only_list(i)%s, name)) may_import = .true.
                end do
            end if
            if (allocated(stmt%rename_list)) then
                do i = 1, size(stmt%rename_list), 2
                    if (same_name(stmt%rename_list(i)%s, name)) may_import = .true.
                end do
            end if
            return
        end if
        may_import = .true.
        if (.not. allocated(stmt%module_name)) return
        module_name = to_lower(trim(stmt%module_name))
        ! Intrinsic modules export only the entities of F2023 16.10 and 17.
        select case (module_name)
        case ('iso_c_binding')
            may_import = index(to_lower(adjustl(name)), 'c_') == 1
            return
        case ('iso_fortran_env')
            may_import = is_iso_fortran_env_entity(name)
            return
        case ('ieee_arithmetic', 'ieee_exceptions', 'ieee_features')
            may_import = index(to_lower(adjustl(name)), 'ieee_') == 1
            return
        end select
        if (stmt%is_intrinsic) return
        do i = 1, arena%size
            if (.not. arena%has_node_at(i)) cycle
            select type (node => arena%entries(i)%node)
            type is (module_node)
                if (.not. allocated(node%name)) cycle
                if (.not. same_name(node%name, module_name)) cycle
                may_import = module_may_export(arena, node, name)
                return
            end select
        end do
    end function may_import

    logical function module_may_export(arena, module, name) result(may)
        type(ast_arena_t), intent(in) :: arena
        type(module_node), intent(in) :: module
        character(len=*), intent(in) :: name
        integer :: i

        may = .true.
        if (.not. allocated(module%declaration_indices)) return
        do i = 1, size(module%declaration_indices)
            if (.not. arena%has_node_at(module%declaration_indices(i))) cycle
            select type (stmt => arena%entries(module%declaration_indices(i))%node)
            type is (declaration_node)
                if (declares(stmt, name)) return
            type is (use_statement_node)
                return
            end select
        end do
        may = .false.
    end function module_may_export

    logical function same_name(a, b)
        character(len=*), intent(in) :: a, b
        same_name = to_lower(trim(adjustl(a))) == to_lower(trim(adjustl(b)))
    end function same_name

end module semantic_implicit_typing
