program test_type_binding_generic_spec
    use lexer_api, only: lex_source
    use parser_api, only: parse_tokens
    use ast_arena_modern, only: ast_arena_t, create_ast_arena
    use ast_nodes_data, only: type_binding_node
    use lexer_core, only: token_t
    implicit none

    character(len=*), parameter :: source = &
                                   "type :: vec"//new_line('A')// &
                                   "   real :: x"//new_line('A')// &
                                   "contains"//new_line('A')// &
                    "   procedure :: add, eq, neg, from_int, dot, wf"//new_line('A')// &
                                   "   generic :: operator(+) => add"//new_line('A')// &
                                 "   generic :: operator(.EQ.) => eq"//new_line('A')// &
                                   "   generic :: operator(-) => neg"//new_line('A')// &
                            "   generic :: assignment(=) => from_int"//new_line('A')// &
                               "   generic :: operator(.dot.) => dot"//new_line('A')// &
                               "   generic :: write(formatted) => wf"//new_line('A')// &
                                   "end type vec"
    character(len=16), parameter :: expected(6) = [character(len=16) :: &
                        "operator(+)", "operator(==)", "operator(-)", "assignment(=)", &
                                                  "operator(.dot.)", "write(formatted)"]
    character(len=16), parameter :: targets(6) = [character(len=16) :: &
                                            "add", "eq", "neg", "from_int", "dot", "wf"]

    type(token_t), allocatable :: tokens(:)
    type(ast_arena_t) :: arena
    integer :: mod_index, i, found
    character(len=:), allocatable :: error_msg

    call lex_source(source, tokens, error_msg)
    if (len_trim(error_msg) > 0) then
        print *, "FAIL: lexer error:", trim(error_msg)
        stop 1
    end if
    arena = create_ast_arena()
    call parse_tokens(tokens, arena, mod_index, error_msg)
    if (len_trim(error_msg) > 0) then
        print *, "FAIL: parse error:", trim(error_msg)
        stop 1
    end if

    found = 0
    do i = 1, arena%size
        if (.not. allocated(arena%entries(i)%node)) cycle
        select type (node => arena%entries(i)%node)
        type is (type_binding_node)
            if (.not. node%is_generic) cycle
            found = found + 1
            if (found > size(expected)) exit
            if (node%binding_name /= trim(expected(found))) then
                print *, "FAIL: expected binding ", trim(expected(found)), &
                    ", got ", node%binding_name
                stop 1
            end if
            if (size(node%generic_list) /= 1) then
                print *, "FAIL: ", trim(expected(found)), " has no target"
                stop 1
            end if
            if (node%generic_list(1)%s /= trim(targets(found))) then
                print *, "FAIL: ", trim(expected(found)), " targets ", &
                    node%generic_list(1)%s
                stop 1
            end if
        end select
    end do
    if (found /= size(expected)) then
        print *, "FAIL: expected 6 generic bindings, got ", found
        stop 1
    end if

    print *, "PASS: generic-spec bindings keep their operator or assignment"
end program test_type_binding_generic_spec
