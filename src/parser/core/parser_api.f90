module parser_api
    ! Public parser API for library consumers
    ! Provides parsing functionality to convert tokens into AST
    use frontend_parsing, only: parse_tokens, find_program_unit_boundary, &
                                is_function_start, parse_program_unit, is_end_select
    use ast_arena_modern, only: ast_arena_t

    implicit none
    private

    ! Core types
    public :: ast_arena_t

    ! Main parsing functions
    public :: parse_tokens

    ! Parsing utilities for program structure analysis
    public :: find_program_unit_boundary
    public :: is_function_start
    public :: parse_program_unit

    ! Control flow detection helpers
    public :: is_end_select

end module parser_api
