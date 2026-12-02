module frontend_nonblock_do
    ! A labeled DO (`do 10 i = 1, n` ... `10 continue`) ends at the statement
    ! carrying its label, and several DOs may share that statement. Rewriting
    ! each one into a block DO closed by END DO right after its terminal
    ! statement lets every later stage see only block DO constructs, while the
    ! terminal statement keeps its label for GOTO and stays inside the loop.
    use lexer_core, only: token_t, TK_EOF, TK_KEYWORD, TK_NEWLINE, &
                     TK_OPERATOR, TK_WHITESPACE, TK_COMMENT, TK_IDENTIFIER, TK_NUMBER, &
                          to_lower

    implicit none
    private

    public :: rewrite_nonblock_do

contains

    subroutine rewrite_nonblock_do(tokens)
        type(token_t), allocatable, intent(inout) :: tokens(:)

        type(token_t), allocatable :: output(:)
        character(len=16), allocatable :: open_labels(:)
        logical, allocatable :: drop(:)
        integer :: n_out, n_open, i, first, stmt_end, close_count, k
        character(len=:), allocatable :: stmt_label

        if (.not. needs_rewrite(tokens)) return

        allocate (output(size(tokens) + 64))
        allocate (open_labels(16))
        allocate (drop(size(tokens)))
        drop = .false.
        n_out = 0
        n_open = 0
        i = 1
        do while (i <= size(tokens))
            first = next_significant(tokens, i)
            if (first == 0) then
                call append_range(i, size(tokens))
                exit
            end if
            stmt_end = statement_end(tokens, first)
            call scan_statement(tokens, first, stmt_end, stmt_label, &
                                open_labels, n_open, drop)

            close_count = 0
            if (len(stmt_label) > 0) then
                do while (n_open > 0)
                    if (trim(open_labels(n_open)) /= stmt_label) exit
                    n_open = n_open - 1
                    close_count = close_count + 1
                end do
                ! Construct bodies look for an unlabeled END DO, so a labeled
                ! one becomes a labeled CONTINUE that keeps the GOTO target,
                ! followed by the END DO.
                if (relabel_end_do(tokens, first, drop)) &
                    close_count = max(close_count, 1)
            end if
            call append_range(i, stmt_end - 1)
            do k = 1, close_count
                call append_end_do(last_significant(tokens, first, stmt_end - 1))
            end do

            if (stmt_end > size(tokens)) exit
            call append_range(stmt_end, stmt_end)
            i = stmt_end + 1
        end do

        call move_alloc(output, tokens)
        tokens = tokens(1:n_out)

    contains

        subroutine append_range(from, to)
            integer, intent(in) :: from, to
            integer :: j

            do j = from, to
                if (drop(j)) cycle
                call push(tokens(j))
            end do
        end subroutine append_range

        subroutine append_end_do(anchor)
            integer, intent(in) :: anchor
            type(token_t) :: tok

            tok%line = tokens(anchor)%line
            tok%column = tokens(anchor)%column + len(tokens(anchor)%text)
            tok%kind = TK_OPERATOR
            tok%text = ";"
            call push(tok)
            tok%kind = TK_KEYWORD
            tok%text = "end"
            call push(tok)
            tok%text = "do"
            call push(tok)
        end subroutine append_end_do

        subroutine push(tok)
            type(token_t), intent(in) :: tok
            type(token_t), allocatable :: grown(:)

            if (n_out == size(output)) then
                allocate (grown(2 * size(output)))
                grown(1:n_out) = output(1:n_out)
                call move_alloc(grown, output)
            end if
            n_out = n_out + 1
            output(n_out) = tok
        end subroutine push

    end subroutine rewrite_nonblock_do

    ! Record the statement label and, for a labeled DO statement, push its
    ! terminal label and mark the label (and an optional comma) for removal.
    subroutine scan_statement(tokens, first, stmt_end, stmt_label, &
                              open_labels, n_open, drop)
        type(token_t), intent(in) :: tokens(:)
        integer, intent(in) :: first, stmt_end
        character(len=:), allocatable, intent(out) :: stmt_label
        character(len=16), allocatable, intent(inout) :: open_labels(:)
        integer, intent(inout) :: n_open
        logical, intent(inout) :: drop(:)
        character(len=16), allocatable :: grown(:)
        integer :: j, k

        stmt_label = ""
        j = first
        if (tokens(j)%kind == TK_NUMBER) then
            stmt_label = trim(adjustl(tokens(j)%text))
            j = next_significant(tokens, j + 1)
            if (j == 0 .or. j >= stmt_end) return
        end if
        if (tokens(j)%kind == TK_IDENTIFIER) then
            k = next_significant(tokens, j + 1)
            if (k > 0 .and. k < stmt_end) then
                if (is_operator(tokens(k), ":")) then
                    j = next_significant(tokens, k + 1)
                    if (j == 0 .or. j >= stmt_end) return
                end if
            end if
        end if
        if (tokens(j)%kind /= TK_KEYWORD) return
        if (to_lower(trim(tokens(j)%text)) /= "do") return
        k = next_significant(tokens, j + 1)
        if (k == 0 .or. k >= stmt_end) return
        if (tokens(k)%kind /= TK_NUMBER) return

        if (n_open == size(open_labels)) then
            allocate (grown(2 * n_open))
            grown(1:n_open) = open_labels(1:n_open)
            call move_alloc(grown, open_labels)
        end if
        n_open = n_open + 1
        open_labels(n_open) = trim(adjustl(tokens(k)%text))
        drop(k) = .true.
        j = next_significant(tokens, k + 1)
        if (j > 0 .and. j < stmt_end) then
            if (is_operator(tokens(j), ",")) drop(j) = .true.
        end if
    end subroutine scan_statement

    logical function needs_rewrite(tokens) result(found)
        type(token_t), intent(in) :: tokens(:)
        integer :: i, k
        character(len=:), allocatable :: word

        found = .true.
        do i = 1, size(tokens)
            if (tokens(i)%kind /= TK_KEYWORD) cycle
            word = to_lower(trim(tokens(i)%text))
            if (word == "do") then
                k = next_significant(tokens, i + 1)
                if (k == 0) cycle
                if (tokens(k)%kind == TK_NUMBER) return
            else if (word == "end" .or. word == "enddo") then
                if (i == 1) cycle
                k = i - 1
                do while (k > 1)
                    if (tokens(k)%kind /= TK_WHITESPACE) exit
                    k = k - 1
                end do
                if (tokens(k)%kind == TK_NUMBER) return
            end if
        end do
        found = .false.
    end function needs_rewrite

    ! Turn `10 end do` into `10 continue`; the caller appends the END DO.
    logical function relabel_end_do(tokens, first, drop) result(relabeled)
        type(token_t), intent(inout) :: tokens(:)
        integer, intent(in) :: first
        logical, intent(inout) :: drop(:)
        integer :: j, k

        relabeled = .false.
        j = next_significant(tokens, first + 1)
        if (j == 0) return
        if (tokens(j)%kind /= TK_KEYWORD) return
        select case (to_lower(trim(tokens(j)%text)))
        case ("enddo")
            relabeled = .true.
        case ("end")
            k = next_significant(tokens, j + 1)
            if (k == 0) return
            if (tokens(k)%kind /= TK_KEYWORD) return
            if (to_lower(trim(tokens(k)%text)) /= "do") return
            if (tokens(k)%line /= tokens(j)%line) return
            drop(k) = .true.
            relabeled = .true.
        end select
        if (relabeled) tokens(j)%text = "continue"
    end function relabel_end_do

    ! Index of the token that ends the statement starting at `first`: a
    ! newline that is not a continuation, a semicolon, or EOF. Returns
    ! size(tokens) + 1 when the stream ends first.
    integer function statement_end(tokens, first) result(stmt_end)
        type(token_t), intent(in) :: tokens(:)
        integer, intent(in) :: first
        integer :: j, prev

        prev = 0
        do j = first, size(tokens)
            select case (tokens(j)%kind)
            case (TK_EOF)
                stmt_end = j
                return
            case (TK_NEWLINE)
                if (prev > 0) then
                    if (is_operator(tokens(prev), "&")) cycle
                end if
                stmt_end = j
                return
            case (TK_OPERATOR)
                if (tokens(j)%text == ";") then
                    stmt_end = j
                    return
                end if
                prev = j
            case (TK_WHITESPACE, TK_COMMENT)
                cycle
            case default
                prev = j
            end select
        end do
        stmt_end = size(tokens) + 1
    end function statement_end

    integer function next_significant(tokens, start) result(k)
        type(token_t), intent(in) :: tokens(:)
        integer, intent(in) :: start

        do k = max(start, 1), size(tokens)
            select case (tokens(k)%kind)
            case (TK_WHITESPACE, TK_COMMENT, TK_NEWLINE)
                cycle
            case default
                return
            end select
        end do
        k = 0
    end function next_significant

    integer function last_significant(tokens, first, last) result(k)
        type(token_t), intent(in) :: tokens(:)
        integer, intent(in) :: first, last

        do k = last, first, -1
            select case (tokens(k)%kind)
            case (TK_WHITESPACE, TK_COMMENT, TK_NEWLINE)
                cycle
            case default
                return
            end select
        end do
        k = first
    end function last_significant

    logical function is_operator(tok, text) result(matches)
        type(token_t), intent(in) :: tok
        character(len=*), intent(in) :: text

        matches = tok%kind == TK_OPERATOR .and. trim(tok%text) == text
    end function is_operator

end module frontend_nonblock_do
