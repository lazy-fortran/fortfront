module ast_nodes_bounds
    use ast_base
    use ast_arena_modern, only: ast_arena_t
    implicit none
    private

    public :: array_bounds_node, array_slice_node, range_expression_node, &
        array_operation_node
    public :: array_bounds_t, array_spec_t
    ! Constructors migrated from ast_core

    ! Node type constants
    integer, parameter, public :: NODE_ARRAY_BOUNDS = 50
    integer, parameter, public :: NODE_ARRAY_SLICE = 51
    integer, parameter, public :: NODE_RANGE_EXPRESSION = 52
    integer, parameter, public :: NODE_ARRAY_OPERATION = 53

    ! Type to represent bounds for a single dimension
    type :: array_bounds_t
        integer :: lower_bound_expr = -1 ! Expression index for lower bound
        integer :: upper_bound_expr = -1 ! Expression index for upper bound
        integer :: stride_expr = -1 ! Expression index for stride
        logical :: is_constant_lower = .false.
        logical :: is_constant_upper = .false.
        logical :: is_constant_stride = .false.
        integer :: const_lower = 1 ! Constant value if is_constant_lower
        integer :: const_upper = 1 ! Constant value if is_constant_upper
        integer :: const_stride = 1 ! Constant value if is_constant_stride
        logical :: is_assumed = .false. ! True for assumed shape (:)
        logical :: is_deferred = .false. ! True for deferred shape (:)
        logical :: is_assumed_size = .false. ! True for assumed size (*)
    end type array_bounds_t

    ! Type to represent complete array specification
    type :: array_spec_t
        integer :: rank = 0 ! Number of dimensions
        type(array_bounds_t), allocatable :: bounds(:) ! Bounds for each dimension
        logical :: is_allocatable = .false.
        logical :: is_pointer = .false.
        logical :: is_fixed_size = .true. ! True if all bounds are constant
    end type array_spec_t

    ! Represents array bounds information (lower:upper:stride)
    type, extends(ast_node) :: array_bounds_node
        integer :: node_type = NODE_ARRAY_BOUNDS
        integer :: lower_bound_index = -1 ! Index to lower bound expression
        ! (-1 if implicit)
        integer :: upper_bound_index = -1 ! Index to upper bound expression
        ! (-1 if implicit)
        integer :: stride_index = -1 ! Index to stride expression
        ! (-1 if no stride)
        logical :: is_assumed_shape = .false. ! True for (:) bounds
        logical :: is_deferred_shape = .false. ! True for allocatable/pointer arrays
        logical :: is_assumed_size = .false. ! True for (*) last dimension
        logical :: is_assumed_rank = .false. ! True for (..) assumed-rank arrays
    contains
        procedure :: accept => array_bounds_accept
    end type array_bounds_node

    ! Represents array slice operation arr(bounds1, bounds2, ...)
    ! Note: For single-dimension slices on character types, this could represent
    ! a character substring operation rather than array slicing
    type, extends(ast_node) :: array_slice_node
        integer :: node_type = NODE_ARRAY_SLICE
        integer :: array_index ! Index to array expression being sliced
        integer :: bounds_indices(10) ! Indices to array_bounds_node
        ! for each dimension
        integer :: num_dimensions = 0 ! Number of dimensions in slice
        ! Resolution flag (set during semantic analysis)
        logical :: is_character_substring = .false. ! true if substring
    contains
        procedure :: accept => array_slice_accept
    end type array_slice_node

    ! Represents range expression start:end or start:end:stride
    type, extends(ast_node) :: range_expression_node
        integer :: node_type = NODE_RANGE_EXPRESSION
        integer :: start_index = -1 ! Index to start expression (-1 if implicit)
        integer :: end_index = -1 ! Index to end expression (-1 if implicit)
        integer :: stride_index = -1 ! Index to stride expression (-1 if no stride)
    contains
        procedure :: accept => range_expression_accept
    end type range_expression_node

    ! Represents array operations (assignment, arithmetic, etc.) with bounds info
    type, extends(ast_node) :: array_operation_node
        integer :: node_type = NODE_ARRAY_OPERATION
        character(len=32) :: operation = "" ! Operation type (=, +, -, *, etc.)
        integer :: left_operand_index = -1 ! Left operand (array)
        integer :: right_operand_index = -1 ! Right operand (array or scalar)
        type(array_spec_t) :: array_spec ! Array specification with bounds
        type(array_spec_t) :: result_spec ! Result specification
        logical :: bounds_checked = .false. ! Whether bounds have been validated
        logical :: shape_conformant = .false. ! Whether operands are conformant
    contains
        procedure :: accept => array_operation_accept
    end type array_operation_node

contains

    ! Visitor pattern implementations
    subroutine array_bounds_accept(this, visitor)
        class(array_bounds_node), intent(in) :: this
        class(ast_visitor_base_t), intent(inout) :: visitor

        ! Bounds nodes do not have a visit hook on ast_visitor_t; the
        ! deferred accept on ast_node is satisfied by this no-op.
    end subroutine array_bounds_accept

    subroutine array_slice_accept(this, visitor)
        class(array_slice_node), intent(in) :: this
        class(ast_visitor_base_t), intent(inout) :: visitor

        ! Bounds nodes do not have a visit hook on ast_visitor_t; the
        ! deferred accept on ast_node is satisfied by this no-op.
    end subroutine array_slice_accept

    subroutine range_expression_accept(this, visitor)
        class(range_expression_node), intent(in) :: this
        class(ast_visitor_base_t), intent(inout) :: visitor

        ! Bounds nodes do not have a visit hook on ast_visitor_t; the
        ! deferred accept on ast_node is satisfied by this no-op.
    end subroutine range_expression_accept

    subroutine array_operation_accept(this, visitor)
        class(array_operation_node), intent(in) :: this
        class(ast_visitor_base_t), intent(inout) :: visitor

        ! Bounds nodes do not have a visit hook on ast_visitor_t; the
        ! deferred accept on ast_node is satisfied by this no-op.
    end subroutine array_operation_accept

end module ast_nodes_bounds
