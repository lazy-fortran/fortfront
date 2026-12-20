module parser_directive_nodes_module
    !! Directive nodes for `!$omp` and `!$acc` comment tokens found inside
    !! construct bodies, which the body parsers otherwise skip as trivia.
    use lexer_core, only: token_t
    use string_utils_mod, only: to_lower
    use ast_arena_modern, only: ast_arena_t
    use ast_nodes_misc, only: directive_node, comment_node
    use uid_generator, only: generate_uid
    implicit none
    private

    public :: push_body_directive

contains

    integer function push_body_directive(arena, tok) result(node_index)
        !! Directive node for a `!$omp` or `!$acc` comment token, comment node
        !! for a `!$fo` contract or marker, else 0.
        type(ast_arena_t), intent(inout) :: arena
        type(token_t), intent(in) :: tok
        type(directive_node) :: directive
        type(comment_node) :: comment
        character(len=:), allocatable :: lowered

        node_index = 0
        if (.not. allocated(tok%text)) return
        lowered = to_lower(adjustl(tok%text))
        if (len(lowered) < 4) return
        if (lowered(1:4) == "!$fo") then
            comment%uid = generate_uid()
            comment%line = tok%line
            comment%column = tok%column
            comment%text = tok%text
            call arena%push(comment, "comment")
            node_index = arena%size
            return
        end if
        if (len(lowered) < 5) return
        if (lowered(1:5) /= "!$omp" .and. lowered(1:5) /= "!$acc") return
        directive%uid = generate_uid()
        directive%line = tok%line
        directive%column = tok%column
        directive%text = tok%text
        directive%is_openmp = lowered(1:5) == "!$omp"
        directive%is_openacc = lowered(1:5) == "!$acc"
        call arena%push(directive, "directive")
        node_index = arena%size
    end function push_body_directive

end module parser_directive_nodes_module
