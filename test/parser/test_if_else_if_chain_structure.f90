program test_if_else_if_chain_structure
    ! ELSEIF and ELSE IF, in any letter case, in procedure bodies and in loops,
    ! give the IF/ELSE IF/ELSE branches of the source, as seen through the
    ! parse-only compiler frontend that AD tools use. Branch orders the parser
    ! cannot represent are rejected with their line.
    use fortfront_ast, only: if_node, assignment_node, literal_node
    use fortfront_compiler, only: compile_frontend_from_string, &
                                 compiler_frontend_options_t, compiler_frontend_result_t
    implicit none

    character(len=*), parameter :: nl = new_line('a')
    logical :: ok

    ok = .true.
    call expect_structure("one-word elseif in a subroutine", &
                          unit("    if (x > 1.0d0) then"//nl// &
                               "        y = 1"//nl// &
                               "    elseif (x > 0.0d0) then"//nl// &
                               "        y = 2"//nl// &
                               "    else"//nl// &
                               "        y = 3"//nl// &
                               "    end if"), &
                          "then{1}elseif{2}else{3}", ok)

    call expect_structure("two-word else if in a subroutine", &
                          unit("    if (x > 1.0d0) then"//nl// &
                               "        y = 1"//nl// &
                               "    else if (x > 0.0d0) then"//nl// &
                               "        y = 2"//nl// &
                               "    else"//nl// &
                               "        y = 3"//nl// &
                               "    end if"), &
                          "then{1}elseif{2}else{3}", ok)

    call expect_structure("three conditions, mixed case, nested IF", &
                          unit("    IF (x > 2.0d0) THEN"//nl// &
                               "        y = 1"//nl// &
                               "    ELSE IF (x > 1.0d0) THEN"//nl// &
                               "        if (x > 1.5d0) then"//nl// &
                               "            y = 5"//nl// &
                               "        elseif (x > 1.2d0) then"//nl// &
                               "            y = 6"//nl// &
                               "        else"//nl// &
                               "            y = 7"//nl// &
                               "        endif"//nl// &
                               "    ELSEIF (x > 0.0d0) THEN"//nl// &
                               "        y = 2"//nl// &
                               "    Else If(x > -1.0d0)Then"//nl// &
                               "        y = 4"//nl// &
                               "    ELSE"//nl// &
                               "        y = 3"//nl// &
                               "    END IF"), &
                "then{1}elseif{if(then{5}elseif{6}else{7})}elseif{2}elseif{4}else{3}", &
                          ok)

    call expect_structure("nested IF in the THEN branch", &
                          unit("    if (x > 0.0d0) then"//nl// &
                               "        if (x > 1.0d0) then"//nl// &
                               "            y = 1"//nl// &
                               "        else if (x > 0.5d0) then"//nl// &
                               "            y = 2"//nl// &
                               "        end if"//nl// &
                               "    elseif (x > -1.0d0) then"//nl// &
                               "        y = 3"//nl// &
                               "    end if"), &
                          "then{if(then{1}elseif{2})}elseif{3}", ok)

    call expect_structure("both spellings in a DO loop", &
                          unit("    do i = 1, 3"//nl// &
                               "        if (x > 1.0d0) then"//nl// &
                               "            y = 1"//nl// &
                               "        elseif (x > 0.0d0) then"//nl// &
                               "            y = 2"//nl// &
                               "        else if (x > -1.0d0) then"//nl// &
                               "            y = 4"//nl// &
                               "        else"//nl// &
                               "            y = 3"//nl// &
                               "        end if"//nl// &
                               "    end do"), &
                          "then{1}elseif{2}elseif{4}else{3}", ok)

    call expect_structure("nested IF in a DO WHILE loop", &
                          unit("    do while (x > 5.0d0)"//nl// &
                               "        IF (x > 1.0d0) THEN"//nl// &
                               "            y = 1"//nl// &
                               "        ELSE"//nl// &
                               "            if (x > 0.0d0) then"//nl// &
                               "                y = 2"//nl// &
                               "            ELSEIF (x > -1.0d0) then"//nl// &
                               "                y = 4"//nl// &
                               "            end if"//nl// &
                               "        ENDIF"//nl// &
                               "    end do"), &
                          "then{1}else{if(then{2}elseif{4})}", ok)

    call expect_rejected("ELSE IF after ELSE", &
                         unit("    if (x > 1.0d0) then"//nl// &
                              "        y = 1"//nl// &
                              "    else"//nl// &
                              "        y = 3"//nl// &
                              "    else if (x > 0.0d0) then"//nl// &
                              "        y = 2"//nl// &
                              "    end if"), "line 9", ok)

    call expect_rejected("ELSEIF after ELSE in a loop", &
                         unit("    do i = 1, 3"//nl// &
                              "        if (x > 1.0d0) then"//nl// &
                              "            y = 1"//nl// &
                              "        else"//nl// &
                              "            y = 3"//nl// &
                              "        elseif (x > 0.0d0) then"//nl// &
                              "            y = 2"//nl// &
                              "        end if"//nl// &
                              "    end do"), "line 10", ok)

    call expect_rejected("second ELSE", &
                         unit("    if (x > 1.0d0) then"//nl// &
                              "        y = 1"//nl// &
                              "    else"//nl// &
                              "        y = 3"//nl// &
                              "    else"//nl// &
                              "        y = 4"//nl// &
                              "    end if"), "line 9", ok)

    call expect_rejected("ELSE IF without THEN", &
                         unit("    if (x > 1.0d0) then"//nl// &
                              "        y = 1"//nl// &
                              "    else if (x > 0.0d0)"//nl// &
                              "        y = 2"//nl// &
                              "    end if"), "line 7", ok)

    if (.not. ok) error stop 1
    print *, "PASS: ELSE IF chains keep their branch structure"

contains

    function unit(body) result(src)
        character(len=*), intent(in) :: body
        character(len=:), allocatable :: src

        src = "subroutine s(x, y)"//nl// &
              "    real(8), intent(in) :: x"//nl// &
              "    integer, intent(out) :: y"//nl// &
              "    integer :: i"//nl// &
              body//nl// &
              "end subroutine s"//nl
    end function unit

    subroutine parse(src, res)
        character(len=*), intent(in) :: src
        type(compiler_frontend_result_t), intent(out) :: res
        type(compiler_frontend_options_t) :: opts

        opts%run_semantics = .false.
        opts%standardize = .false.
        call compile_frontend_from_string(src, res, opts)
    end subroutine parse

    subroutine expect_structure(label, src, expected, ok)
        character(len=*), intent(in) :: label, src, expected
        logical, intent(inout) :: ok
        type(compiler_frontend_result_t) :: res
        character(len=:), allocatable :: got
        integer :: first

        call parse(src, res)
        if (.not. res%parse_ok) then
            print *, "FAIL[", label, "]: rejected: ", res%error_msg
            ok = .false.
            return
        end if
        first = first_if(res)
        if (first == 0) then
            print *, "FAIL[", label, "]: no IF construct"
            ok = .false.
            return
        end if
        got = describe_if(res, first)
        if (got /= expected) then
            print *, "FAIL[", label, "]: got ", got, " expected ", expected
            ok = .false.
        end if
    end subroutine expect_structure

    subroutine expect_rejected(label, src, location, ok)
        character(len=*), intent(in) :: label, src, location
        logical, intent(inout) :: ok
        type(compiler_frontend_result_t) :: res

        call parse(src, res)
        if (res%parse_ok) then
            print *, "FAIL[", label, "]: accepted"
            ok = .false.
            return
        end if
        if (index(res%error_msg, location) == 0) then
            print *, "FAIL[", label, "]: diagnostic lacks ", location, ": ", &
                res%error_msg
            ok = .false.
        end if
    end subroutine expect_rejected

    ! The IF construct that starts on the lowest source line.
    integer function first_if(res) result(first)
        type(compiler_frontend_result_t), intent(in) :: res
        integer :: i, best_line

        first = 0
        best_line = huge(1)
        do i = 1, res%arena%size
            if (.not. allocated(res%arena%entries(i)%node)) cycle
            select type (n => res%arena%entries(i)%node)
            type is (if_node)
                if (n%line < best_line) then
                    best_line = n%line
                    first = i
                end if
            end select
        end do
    end function first_if

    recursive function describe_if(res, idx) result(text)
        type(compiler_frontend_result_t), intent(in) :: res
        integer, intent(in) :: idx
        character(len=:), allocatable :: text
        integer :: k

        text = ""
        select type (n => res%arena%entries(idx)%node)
        type is (if_node)
            text = "then{"//describe_body(res, n%then_body_indices)//"}"
            if (allocated(n%elseif_blocks)) then
                do k = 1, size(n%elseif_blocks)
                    text = text//"elseif{"// &
                           describe_body(res, n%elseif_blocks(k)%body_indices)//"}"
                end do
            end if
            if (allocated(n%else_body_indices)) then
                if (size(n%else_body_indices) > 0) text = text//"else{"// &
                                            describe_body(res, n%else_body_indices)//"}"
            end if
        end select
    end function describe_if

    ! Assignments show their integer literal, IF constructs their branches,
    ! and anything else a question mark.
    recursive function describe_body(res, body) result(text)
        type(compiler_frontend_result_t), intent(in) :: res
        integer, allocatable, intent(in) :: body(:)
        character(len=:), allocatable :: text
        integer :: i

        text = ""
        if (.not. allocated(body)) return
        do i = 1, size(body)
            if (i > 1) text = text//","
            select type (n => res%arena%entries(body(i))%node)
            type is (if_node)
                text = text//"if("//describe_if(res, body(i))//")"
            type is (assignment_node)
                text = text//literal_text(res, n%value_index)
            class default
                text = text//"?"
            end select
        end do
    end function describe_body

    function literal_text(res, idx) result(text)
        type(compiler_frontend_result_t), intent(in) :: res
        integer, intent(in) :: idx
        character(len=:), allocatable :: text

        text = "?"
        select type (n => res%arena%entries(idx)%node)
        type is (literal_node)
            text = trim(n%value)
        end select
    end function literal_text

end program test_if_else_if_chain_structure
