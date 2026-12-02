module ast_traversal
    use ast_traversal_core, only: traverse_ast, traverse_preorder, traverse_postorder
    use ast_traversal_predicates, only: is_program_node, is_declaration_node, &
               is_if_node, is_print_statement_node, is_derived_type_node, is_module_node
    use ast_traversal_visit, only: visit_node
    implicit none
    private

    public :: traverse_ast, traverse_preorder, traverse_postorder
    public :: visit_node
    public :: is_program_node
    public :: is_declaration_node
    public :: is_if_node
    public :: is_print_statement_node
    public :: is_derived_type_node
    public :: is_module_node

end module ast_traversal
