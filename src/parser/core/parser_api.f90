module parser_api
    ! Public parser API for library consumers
    ! Provides parsing functionality to convert tokens into AST
    use frontend_parsing, only: parse_tokens, find_program_unit_boundary, &
                                is_function_start, parse_program_unit, is_end_select
    use ast_arena_modern, only: ast_arena_t
    use compiler_arena, only: compiler_arena_t, create_compiler_arena, &
        destroy_compiler_arena

    implicit none
    private

    ! Core types
    public :: ast_arena_t
    public :: compiler_arena_t

    ! Main parsing functions
    public :: parse_tokens

    ! Arena management
    public :: create_compiler_arena
    public :: destroy_compiler_arena

    ! Parsing utilities for program structure analysis
    public :: find_program_unit_boundary
    public :: is_function_start
    public :: parse_program_unit

    ! Control flow detection helpers
    public :: is_end_select

end module parser_api
