module safety_contracts
    !! Contract expressions of `!$fo require(expr)`, `!$fo ensure(expr)`,
    !! `!$fo assume(expr)` and `!$fo invariant(expr)`: integer arithmetic
    !! over names, literals, size(), max() and min(), comparisons and
    !! .and./.or./.not., and elementwise comparisons of array sections under
    !! all(), parsed into a small tree.
    implicit none
    private

    integer, parameter, public :: CT_NUM = 1, CT_NAME = 2, CT_CALL = 3
    integer, parameter, public :: CT_BIN = 4, CT_NOT = 5, CT_NEG = 6
    ! A section subscript lo:hi of an array argument, as in all(x(2:n) >= x(1:n-1)).
    integer, parameter, public :: CT_RANGE = 7

    type, public :: contract_node_t
        integer :: kind = 0
        integer :: value = 0
        character(len=:), allocatable :: text
        integer :: left = 0, right = 0
        integer, allocatable :: args(:)
    end type contract_node_t

    type, public :: contract_t
        !! kind: require, ensure, assume or invariant; source the expression
        !! text; nodes(root) the parsed expression, root = 0 if it did not
        !! parse.
        character(len=:), allocatable :: kind, source
        type(contract_node_t), allocatable :: nodes(:)
        integer :: n = 0, root = 0
        integer :: line = 0
    end type contract_t

    public :: contract_from_comment, contract_parse

    type :: lexer_t
        character(len=:), allocatable :: text
        integer :: pos = 1
    end type lexer_t

contains

    subroutine contract_from_comment(comment, ct, found)
        !! `!$fo KIND(expr)` -> contract; found is false for other comments.
        character(len=*), intent(in) :: comment
        type(contract_t), intent(out) :: ct
        logical, intent(out) :: found
        character(len=:), allocatable :: t
        character(len=16), parameter :: kinds(4) = [character(len=16) :: &
            'require', 'ensure', 'assume', 'invariant']
        integer :: k, open_at, close_at

        found = .false.
        t = adjustl(comment)
        if (len(t) < 5) return
        if (lowercase(t(1:4)) /= '!$fo') return
        t = adjustl(t(5:))
        do k = 1, size(kinds)
            if (index(lowercase(t), trim(kinds(k))//'(') /= 1) cycle
            open_at = len_trim(kinds(k)) + 1
            close_at = index(t, ')', back=.true.)
            if (close_at <= open_at) return
            ct%kind = trim(kinds(k))
            ct%source = trim(adjustl(t(open_at + 1:close_at - 1)))
            call contract_parse(ct)
            found = .true.
            return
        end do
    end subroutine contract_from_comment

    subroutine contract_parse(ct)
        type(contract_t), intent(inout) :: ct
        type(lexer_t) :: lx
        logical :: ok

        allocate (ct%nodes(16))
        ct%n = 0
        lx%text = lowercase(ct%source)//' '
        lx%pos = 1
        ok = .true.
        ct%root = parse_or(ct, lx, ok)
        call skip_blanks(lx)
        if (.not. ok .or. lx%pos <= len_trim(lx%text)) ct%root = 0
    end subroutine contract_parse

    recursive integer function parse_or(ct, lx, ok) result(node)
        type(contract_t), intent(inout) :: ct
        type(lexer_t), intent(inout) :: lx
        logical, intent(inout) :: ok
        integer :: right

        node = parse_and(ct, lx, ok)
        do while (ok .and. accept(lx, '.or.'))
            right = parse_and(ct, lx, ok)
            node = add_node(ct, CT_BIN, text='.or.', left=node, right=right)
        end do
    end function parse_or

    recursive integer function parse_and(ct, lx, ok) result(node)
        type(contract_t), intent(inout) :: ct
        type(lexer_t), intent(inout) :: lx
        logical, intent(inout) :: ok
        integer :: right

        node = parse_not(ct, lx, ok)
        do while (ok .and. accept(lx, '.and.'))
            right = parse_not(ct, lx, ok)
            node = add_node(ct, CT_BIN, text='.and.', left=node, right=right)
        end do
    end function parse_and

    recursive integer function parse_not(ct, lx, ok) result(node)
        type(contract_t), intent(inout) :: ct
        type(lexer_t), intent(inout) :: lx
        logical, intent(inout) :: ok
        integer :: inner

        if (accept(lx, '.not.')) then
            inner = parse_not(ct, lx, ok)
            node = add_node(ct, CT_NOT, left=inner)
            return
        end if
        node = parse_compare(ct, lx, ok)
    end function parse_not

    recursive integer function parse_compare(ct, lx, ok) result(node)
        type(contract_t), intent(inout) :: ct
        type(lexer_t), intent(inout) :: lx
        logical, intent(inout) :: ok
        character(len=4), parameter :: ops(12) = [character(len=4) :: '<=', '>=', &
            '==', '/=', '<', '>', '.le.', '.ge.', '.eq.', '.ne.', '.lt.', '.gt.']
        character(len=2), parameter :: canon(12) = [character(len=2) :: '<=', '>=', &
            '==', '/=', '<', '>', '<=', '>=', '==', '/=', '<', '>']
        integer :: k, right

        node = parse_sum(ct, lx, ok)
        if (.not. ok) return
        do k = 1, size(ops)
            if (accept(lx, trim(ops(k)))) then
                right = parse_sum(ct, lx, ok)
                node = add_node(ct, CT_BIN, text=trim(canon(k)), left=node, right=right)
                return
            end if
        end do
    end function parse_compare

    recursive integer function parse_sum(ct, lx, ok) result(node)
        type(contract_t), intent(inout) :: ct
        type(lexer_t), intent(inout) :: lx
        logical, intent(inout) :: ok
        integer :: right
        character(len=1) :: op

        node = parse_product(ct, lx, ok)
        do while (ok)
            call skip_blanks(lx)
            op = lx%text(lx%pos:lx%pos)
            if (op /= '+' .and. op /= '-') exit
            lx%pos = lx%pos + 1
            right = parse_product(ct, lx, ok)
            node = add_node(ct, CT_BIN, text=op, left=node, right=right)
        end do
    end function parse_sum

    recursive integer function parse_product(ct, lx, ok) result(node)
        type(contract_t), intent(inout) :: ct
        type(lexer_t), intent(inout) :: lx
        logical, intent(inout) :: ok
        integer :: right
        character(len=1) :: op

        node = parse_unary(ct, lx, ok)
        do while (ok)
            call skip_blanks(lx)
            op = lx%text(lx%pos:lx%pos)
            if (op /= '*' .and. op /= '/') exit
            lx%pos = lx%pos + 1
            right = parse_unary(ct, lx, ok)
            node = add_node(ct, CT_BIN, text=op, left=node, right=right)
        end do
    end function parse_product

    recursive integer function parse_unary(ct, lx, ok) result(node)
        type(contract_t), intent(inout) :: ct
        type(lexer_t), intent(inout) :: lx
        logical, intent(inout) :: ok
        integer :: inner

        call skip_blanks(lx)
        if (lx%text(lx%pos:lx%pos) == '-') then
            lx%pos = lx%pos + 1
            inner = parse_unary(ct, lx, ok)
            node = add_node(ct, CT_NEG, left=inner)
            return
        end if
        node = parse_primary(ct, lx, ok)
    end function parse_unary

    recursive integer function parse_primary(ct, lx, ok) result(node)
        type(contract_t), intent(inout) :: ct
        type(lexer_t), intent(inout) :: lx
        logical, intent(inout) :: ok
        character(len=:), allocatable :: name
        integer :: start, value, ios, arg, upper
        integer, allocatable :: args(:)

        node = 0
        call skip_blanks(lx)
        if (lx%pos > len(lx%text)) then
            ok = .false.
            return
        end if
        if (lx%text(lx%pos:lx%pos) == '(') then
            lx%pos = lx%pos + 1
            node = parse_or(ct, lx, ok)
            if (.not. accept(lx, ')')) ok = .false.
            return
        end if
        start = lx%pos
        if (index('0123456789', lx%text(lx%pos:lx%pos)) > 0) then
            do while (lx%pos <= len(lx%text))
                if (index('0123456789', lx%text(lx%pos:lx%pos)) == 0) exit
                lx%pos = lx%pos + 1
            end do
            read (lx%text(start:lx%pos - 1), *, iostat=ios) value
            if (ios /= 0) then
                ok = .false.
                return
            end if
            node = add_node(ct, CT_NUM, value=value)
            return
        end if
        do while (lx%pos <= len(lx%text))
            if (index('abcdefghijklmnopqrstuvwxyz0123456789_%', &
                lx%text(lx%pos:lx%pos)) == 0) exit
            lx%pos = lx%pos + 1
        end do
        if (lx%pos == start) then
            ok = .false.
            return
        end if
        name = lx%text(start:lx%pos - 1)
        call skip_blanks(lx)
        if (lx%text(lx%pos:lx%pos) /= '(') then
            node = add_node(ct, CT_NAME, text=name)
            return
        end if
        lx%pos = lx%pos + 1
        allocate (args(0))
        do
            arg = parse_or(ct, lx, ok)
            if (.not. ok) return
            if (accept(lx, ':')) then
                upper = parse_sum(ct, lx, ok)
                if (.not. ok) return
                arg = add_node(ct, CT_RANGE, left=arg, right=upper)
            end if
            args = [args, arg]
            if (accept(lx, ',')) cycle
            if (accept(lx, ')')) exit
            ok = .false.
            return
        end do
        node = add_node(ct, CT_CALL, text=name, args=args)
    end function parse_primary

    integer function add_node(ct, kind, value, text, left, right, args) result(node)
        type(contract_t), intent(inout) :: ct
        integer, intent(in) :: kind
        integer, intent(in), optional :: value, left, right
        character(len=*), intent(in), optional :: text
        integer, intent(in), optional :: args(:)
        type(contract_node_t), allocatable :: grown(:)

        if (ct%n == size(ct%nodes)) then
            allocate (grown(2*size(ct%nodes)))
            grown(1:ct%n) = ct%nodes(1:ct%n)
            call move_alloc(grown, ct%nodes)
        end if
        ct%n = ct%n + 1
        node = ct%n
        ct%nodes(node)%kind = kind
        ct%nodes(node)%text = ''
        allocate (ct%nodes(node)%args(0))
        if (present(value)) ct%nodes(node)%value = value
        if (present(text)) ct%nodes(node)%text = text
        if (present(left)) ct%nodes(node)%left = left
        if (present(right)) ct%nodes(node)%right = right
        if (present(args)) ct%nodes(node)%args = args
    end function add_node

    logical function accept(lx, token)
        type(lexer_t), intent(inout) :: lx
        character(len=*), intent(in) :: token

        call skip_blanks(lx)
        accept = .false.
        if (lx%pos + len(token) - 1 > len(lx%text)) return
        if (lx%text(lx%pos:lx%pos + len(token) - 1) /= token) return
        ! `<` must not take the first character of `<=`.
        if (len(token) == 1 .and. (token == '<' .or. token == '>')) then
            if (lx%text(lx%pos + 1:lx%pos + 1) == '=') return
        end if
        lx%pos = lx%pos + len(token)
        accept = .true.
    end function accept

    subroutine skip_blanks(lx)
        type(lexer_t), intent(inout) :: lx

        do while (lx%pos <= len(lx%text))
            if (lx%text(lx%pos:lx%pos) /= ' ') exit
            lx%pos = lx%pos + 1
        end do
    end subroutine skip_blanks

    pure function lowercase(text) result(out)
        character(len=*), intent(in) :: text
        character(len=len(text)) :: out
        integer :: i, c

        out = text
        do i = 1, len(text)
            c = iachar(text(i:i))
            if (c >= iachar('A') .and. c <= iachar('Z')) out(i:i) = achar(c + 32)
        end do
    end function lowercase

end module safety_contracts
