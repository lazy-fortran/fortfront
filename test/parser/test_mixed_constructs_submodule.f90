program test_mixed_constructs_submodule
    ! A submodule is one explicit program unit. The detector did not know the
    ! keyword, so a derived type in the submodule's specification part looked
    ! like a top-level declaration, the file was parsed as mixed constructs and
    ! every procedure after one with internal procedures was reported as a
    ! nested internal procedure.
    use lexer_core, only: token_t, tokenize_core
    use mixed_construct_detector, only: mixed_construct_result_t, &
                                        detect_mixed_constructs
    use frontend_compiler_api, only: compiler_frontend_options_t, &
                                compiler_frontend_result_t, compile_frontend_from_string
    use semantic_input_mode, only: INPUT_MODE_STANDARD
    implicit none

    character(len=*), parameter :: nl = new_line('a')
    character(len=*), parameter :: source = &
                                   'submodule (p) s'//nl// &
                                   '    implicit none'//nl// &
                                   '    type :: t'//nl// &
                                   '        integer :: k = 0'//nl// &
                                   '    end type t'//nl// &
                                   'contains'//nl// &
                                   '    module procedure f'//nl// &
                                   '        f = 0'//nl// &
                                   '    end procedure f'//nl// &
                                   '    subroutine host()'//nl// &
                                   '    contains'//nl// &
                                   '        subroutine inner()'//nl// &
                                   '        end subroutine inner'//nl// &
                                   '    end subroutine host'//nl// &
                                   '    subroutine after()'//nl// &
                                   '    end subroutine after'//nl// &
                                   'end submodule s'//nl
    type(token_t), allocatable :: tokens(:)
    type(mixed_construct_result_t) :: ranges
    type(compiler_frontend_options_t) :: options
    type(compiler_frontend_result_t) :: result
    logical :: ok

    ok = .true.
    call tokenize_core(source, tokens)
    call detect_mixed_constructs(tokens, ranges)
    if (ranges%has_mixed_constructs .or. ranges%num_explicit_ranges /= 1) then
        print *, 'FAIL: submodule split into', ranges%num_explicit_ranges, &
            'explicit and', ranges%num_implicit_ranges, 'implicit ranges'
        ok = .false.
    end if

    options = compiler_frontend_options_t()
    options%input_mode = INPUT_MODE_STANDARD
    options%run_semantics = .false.
    call compile_frontend_from_string(source, result, options)
    if (.not. result%parse_ok) then
        print *, 'FAIL: submodule with internal procedures did not parse'
        ok = .false.
    end if

    if (.not. ok) stop 1
    print *, 'PASS: a submodule is one program unit'
end program test_mixed_constructs_submodule
