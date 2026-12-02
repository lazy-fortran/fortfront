module parser_entity_split_module
    ! Attribute statements (PARAMETER, DIMENSION, ALLOCATABLE) may name one
    ! entity of a type declaration that declares several. That entity needs
    ! its own declaration node. The scoping unit that lists the declaration
    ! is built only after its body is parsed, so the node holding the other
    ! entities is placed into it once the whole source is parsed.
    use lexer_core, only: to_lower
    use ast_arena_modern, only: ast_arena_t, link_children_to_parent
    use ast_nodes_core, only: program_node
    use ast_nodes_data, only: declaration_node, module_node, submodule_node
    use ast_nodes_procedure, only: function_def_node, subroutine_def_node
    use ast_nodes_associate, only: block_construct_node
    use parser_type_hooks_module, only: register_type_annotation, &
                                        update_type_annotation_entry
    implicit none
    private

    public :: find_declaration_of, split_declared_entity, reset_entity_splits, &
              place_entity_splits

    ! Pairs (declaration that kept the named entity, node with the others)
    integer, allocatable :: anchors(:), remainders(:)

contains

    ! Latest declaration node that declares target, or 0.
    integer function find_declaration_of(arena, target) result(found)
        type(ast_arena_t), intent(in) :: arena
        character(len=*), intent(in) :: target
        integer :: idx

        found = 0
        do idx = arena%size, 1, -1
            if (.not. allocated(arena%entries(idx)%node)) cycle
            select type (decl => arena%entries(idx)%node)
            type is (declaration_node)
                if (declares(decl, target)) then
                    found = idx
                    return
                end if
            end select
        end do
    end function find_declaration_of

    logical function declares(decl, target)
        type(declaration_node), intent(in) :: decl
        character(len=*), intent(in) :: target
        integer :: i

        declares = .false.
        if (decl%is_multi_declaration .and. allocated(decl%var_names)) then
            do i = 1, size(decl%var_names)
                if (same_name(decl%var_names(i), target)) declares = .true.
            end do
        else if (allocated(decl%var_name)) then
            declares = same_name(decl%var_name, target)
        end if
    end function declares

    logical function same_name(a, b)
        character(len=*), intent(in) :: a, b
        same_name = to_lower(trim(adjustl(a))) == to_lower(trim(adjustl(b)))
    end function same_name

    subroutine reset_entity_splits()
        if (allocated(anchors)) deallocate (anchors)
        if (allocated(remainders)) deallocate (remainders)
        allocate (anchors(0), remainders(0))
    end subroutine reset_entity_splits

    ! Narrow the declaration at decl_index to the entity target. The other
    ! entities move to a new declaration node with the same attributes.
    subroutine split_declared_entity(arena, decl_index, target)
        type(ast_arena_t), intent(inout) :: arena
        integer, intent(in) :: decl_index
        character(len=*), intent(in) :: target
        type(declaration_node) :: kept, others
        character(len=:), allocatable :: names(:)
        integer :: i, n, width

        select type (decl => arena%entries(decl_index)%node)
        type is (declaration_node)
            kept = decl
        class default
            return
        end select
        if (.not. kept%is_multi_declaration) return
        if (.not. allocated(kept%var_names)) return

        width = max(1, maxval(len_trim(kept%var_names)))
        allocate (character(len=width) :: names(size(kept%var_names) - 1))
        n = 0
        do i = 1, size(kept%var_names)
            if (same_name(kept%var_names(i), target)) cycle
            if (n == size(names)) return
            n = n + 1
            names(n) = adjustl(kept%var_names(i))
        end do
        if (n /= size(names)) return

        others = kept
        deallocate (others%var_names)
        others%var_name = trim(names(1))
        others%is_multi_declaration = n > 1
        if (n > 1) others%var_names = names
        call arena%push(others, "declaration", 0)
        call register_type_annotation(arena%size, others%type_name, names, &
                               has_kind=others%has_kind, kind_value=others%kind_value, &
                     is_unsigned=others%is_unsigned, is_parameter=others%is_parameter, &
                     is_allocatable=others%is_allocatable, is_pointer=others%is_pointer)
        anchors = [anchors, decl_index]
        remainders = [remainders, arena%size]

        kept%var_name = trim(target)
        kept%is_multi_declaration = .false.
        deallocate (kept%var_names)
        arena%entries(decl_index)%node = kept
        call update_type_annotation_entry(decl_index, [target])
    end subroutine split_declared_entity

    ! Insert each remainder after its anchor in the scoping unit listing it.
    subroutine place_entity_splits(arena)
        type(ast_arena_t), intent(inout) :: arena
        integer :: k, i

        if (.not. allocated(anchors)) return
        do k = 1, size(anchors)
            do i = 1, arena%size
                if (.not. allocated(arena%entries(i)%node)) cycle
                if (insert_into_unit(arena, i, anchors(k), remainders(k))) exit
            end do
        end do
        call reset_entity_splits()
    end subroutine place_entity_splits

    logical function insert_into_unit(arena, unit, anchor, remainder) result(done)
        type(ast_arena_t), intent(inout) :: arena
        integer, intent(in) :: unit, anchor, remainder

        done = .false.
        select type (node => arena%entries(unit)%node)
        type is (program_node)
            call insert_after(node%body_indices, anchor, remainder, done)
        type is (function_def_node)
            call insert_after(node%body_indices, anchor, remainder, done)
        type is (subroutine_def_node)
            call insert_after(node%body_indices, anchor, remainder, done)
        type is (block_construct_node)
            call insert_after(node%body_indices, anchor, remainder, done)
        type is (module_node)
            call insert_after(node%declaration_indices, anchor, remainder, done)
        type is (submodule_node)
            call insert_after(node%declaration_indices, anchor, remainder, done)
        end select
        if (done) call link_children_to_parent(arena, unit, [remainder])
    end function insert_into_unit

    subroutine insert_after(list, anchor, item, done)
        integer, allocatable, intent(inout) :: list(:)
        integer, intent(in) :: anchor, item
        logical, intent(out) :: done
        integer :: p

        done = .false.
        if (.not. allocated(list)) return
        p = findloc(list, anchor, dim=1)
        if (p == 0) return
        list = [list(:p), item, list(p + 1:)]
        done = .true.
    end subroutine insert_after

end module parser_entity_split_module
