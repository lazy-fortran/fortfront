!> Writes the table of the parser, src/syntax_rules.f90: the ways to read each rule in the editions of
!> Fortran and in the languages derived from them, each with the set of languages that have it. With the
!> argument `languages` it writes src/languages.f90, the numbers of the languages and what their
!> expressions have, which expressions.f90 asks for, and with `gnu` src/gnu_procedures.f90, the intrinsic
!> procedures of this dialect. `rules/write_rules.sh` runs all three.
program write_syntax_rules
    use fortgram, only: grammar, new_grammar, used, without_missing, next_part, base_rule, &
        operator(+), operator(-), operator(.only.)
    use fortran_languages, only: fortran, gnu, lfortran_infer
    use gnu_intrinsics, only: gnu_procedures
    implicit none

    integer, parameter :: W = 100                ! longest line of a change
    integer, parameter :: LINE = 95              ! longest text on one line of the table
    integer, parameter :: LANGUAGES(13) = [2023, 2028, 2018, 2008, 2003, 1995, 1990, 1, 1977, 1966, 1958, 1956, 2]
    character(len=*), parameter :: LANGUAGE_NAMES(13) = [character(len=12) :: 'fortran_2023', 'fortran_2028', 'fortran_2018', &
        'fortran_2008', 'fortran_2003', 'fortran_1995', 'fortran_1990', 'lfortran', 'fortran_1977', 'fortran_1966', &
        'fortran_1958', 'fortran_1956', 'gnu']
    !> What only some languages have in expressions: a name for expressions.f90 and the rule, word or sign that stands for it.
    character(len=*), parameter :: FEATURES(2, 25) = reshape([character(len=26) :: &
        'alternate', 'alt-return-spec', &
        'array_section', 'subscript-triplet', &
        'boz', 'boz-literal-constant', &
        'bracket', 'ac-spec', &              ! [ ] and the type in front of the values came together
        'choice', 'conditional-expr', &
        'complex', 'complex-literal-constant', &
        'defined_operator', 'defined-binary-op', &
        'dotted_relation', '.EQ.', &
        'equivalence', '.EQV.', &
        'hollerith', 'hollerith-constant', &
        'image', 'image-selector', &
        'instance', 'inline-instantiation', &
        'join', 'concat-op', &
        'keyword', 'keyword', &
        'kind', 'kind-param', &
        'logic', '.AND.', &
        'member', '%', &
        'old_bracket', '(/', &
        'passing', 'VAL', &                  ! %val(x)
        'power', 'power-op', &
        'quote', '"', &
        'real', 'real-literal-constant', &
        'relation', '==', &
        'substring', 'substring', &
        'text', 'char-literal-constant'], [2, 25])
    !> Rules that are not in Fortran 2023 have numbers from here on.
    integer, parameter :: FIRST_OTHER_RULE = 1650

    !> Directives of OpenMP and OpenACC can stand in each of the languages, all bits of LANGUAGES. fortran_tokens makes
    !> the words with $ of them. directive_constructs makes constructs, clauses and private variables, which nothing reads.
    integer, parameter :: DIRECTIVES = 1901
    character(len=*), parameter :: DIRECTIVE_NAMES(5) = [character(len=26) :: 'directive-stmt', 'directive-declaration-stmt', &
        'directive-construct', 'directive-clause', 'directive-private']
    integer, parameter :: DIRECTIVE_NUMBERS(10) = [1901, 1901, 1902, 1902, 1903, 1904, 1905, 507, 510, 514]
    character(len=*), parameter :: DIRECTIVE_RULES(10) = [character(len=W) :: &
        'directive-stmt = OMP$DIRECTIVE rest-of-statement', &
        'directive-stmt = ACC$DIRECTIVE rest-of-statement', &
        'directive-declaration-stmt = OMP$DECLARATION rest-of-statement', &
        'directive-declaration-stmt = ACC$DECLARATION rest-of-statement', &
        'directive-construct = block', &
        'directive-clause = name', &
        'directive-private = name', &
        'declaration-construct = directive-declaration-stmt', &
        'execution-part-construct = directive-declaration-stmt', &
        'executable-construct = directive-stmt']
    !> They also stand in front of USE and IMPLICIT.
    character(len=*), parameter :: DECLARATIONS = 'specification-part = [ use-stmt ] ... [ import-stmt ] ... [ implicit-part'

    type(grammar) :: table                       ! with the set of languages in `since`
    type(grammar) :: standard                    ! Fortran 2023, whose numbers the rules have
    character(len=:), allocatable :: others      ! names of the other rules, in the order of their numbers
    type(grammar) :: g
    integer :: i, k
    character(len=9) :: wanted
    integer :: languages_with(size(FEATURES, 2)) = 0

    call get_command_argument(1, wanted)
    if (wanted == 'gnu') then
        call write_gnu_procedures()
        stop
    end if
    standard = for_parser(fortran(2023))
    table = new_grammar('program')
    others = ' '
    do k = 1, size(LANGUAGES)
        g = language(LANGUAGES(k))
        languages_with = languages_with + merge(2**(k - 1), 0, [(g%has(trim(FEATURES(2, i))), i=1, size(FEATURES, 2))])
        g = for_parser(g)
        call add_language(g, 2**(k - 1))
    end do
    if (wanted == 'languages') then
        call write_languages()
    else
        call write_modules()
    end if

contains

    function language(code) result(g)
        integer, intent(in) :: code
        type(grammar) :: g
        select case (code)
        case (1)
            g = lfortran_infer()
        case (2)
            g = gnu()
        case default
            g = fortran(code)
        end select
    end function language

    !> What only names and types can tell apart is one thing for the parser: an expression, or a variable.
    function for_parser(g) result(r)
        type(grammar), intent(in) :: g
        type(grammar) :: r
        character(len=:), allocatable :: block_of_label
        block_of_label = 'closed-block'
        if (g%has_rule('nonblock-do-construct')) block_of_label = 'labelled-block'
        ! the end of a unit is not an action, or the block in front of it would take it
        r = without_ends(g) .only. fitting([character(len=W) :: &
            'allocation = allocate-object-variable', &
            'allocate-object = allocate-object-variable', &
            'pointer-assignment-stmt = data-pointer-object-variable => data-target-expr', &
            'selector = expr', &
            'equivalence-object = object-variable', &
            'input-item = expr', &
            'output-item = expr', &
            'call-stmt = CALL procedure-designator-variable', &
            'io-unit = expr', &
            'io-unit = *', &
            'format = expr', &
            'format = *', &
            'stop-code = expr', &
            'data-i-do-object = variable', &
            'data-i-do-object = data-implied-do', &
            'team-value = expr', &
            'initialization = = expr', &
            'initialization = => expr', &
            'component-initialization = = expr', &
            'component-initialization = => expr', &
            'proc-pointer-init = expr', &
            'null-init = expr', &
            'reduce-operation = operator-symbol', &
            'reduce-operation = function-reduction-name', &
            ! a constant in front of / ends there
            'data-stmt-value = data-value [ * data-value ]', &
            ! operators are tokens
            'generic-spec = generic-name', &
            'generic-spec = OPERATOR ( operator-symbol )', &
            'generic-spec = ASSIGNMENT ( = )', &
            'generic-spec = defined-io-generic-spec', &
            'generic-spec = dtio-generic-spec', &
            'rename = local-name => use-name', &
            'rename = OPERATOR ( operator-symbol ) => OPERATOR ( operator-symbol )', &
            'access-id = access-name', &
            'access-id = generic-spec', &
            'letter-spec = letter-name [ - letter-name ]', &
            ! the repetition would take the last statement too
            'implicit-part = implicit-part-stmt [ implicit-part-stmt ] ...', &
            'block-specification-part = [ use-stmt ] ... [ import-stmt ] ... [ declaration-construct ] ...', &
            ! the comma belongs to a declaration without :: only
            'length-selector = ( [ LEN = ] type-param-value )', &
            'length-selector = ( [ LEN = ] char-len-param-value )', &
            'length-selector = * char-length', &
            ! a loop with a label ends with the statement that has it. Up to Fortran 2008 loops can share it, and it
            ! can be any statement
            'do-construct = nonlabel-do-stmt block end-do-stmt', &
            'do-construct = label-do-stmt '//block_of_label], g)
        r = r + with_known_rules([character(len=W) :: &
            ! two words
            'endfile-stmt = END FILE file-unit-expr', &
            'endfile-stmt = END FILE ( position-spec-list )', &
            'intent-spec = IN OUT', &
            'elsewhere-stmt = ELSE WHERE [ where-construct-name ]', &
            'masked-elsewhere-stmt = ELSE WHERE ( mask-expr ) [ where-construct-name ]', &
            ! a line that the standard describes in the text only
            'other-specification-stmt = include-stmt', &
            'specification-stmt = include-stmt', &
            'action-stmt = include-stmt', &
            'program-unit = include-stmt', &
            ! the letters in ( a-z ) look like a kind, so the types without one are ways of their own
            'implicit-spec = INTEGER ( letter-spec-list )', &
            'implicit-spec = REAL ( letter-spec-list )', &
            'implicit-spec = COMPLEX ( letter-spec-list )', &
            'implicit-spec = LOGICAL ( letter-spec-list )', &
            'implicit-spec = CHARACTER ( letter-spec-list )', &
            'implicit-spec = TYPE ( type-name ) ( letter-spec-list )', &
            'type-declaration-stmt = CHARACTER * char-length , entity-decl-list'], g)
        ! a rule of its own since Fortran 2018
        if (.not. g%has_rule('integer-type-spec') .and. g%has_rule('intrinsic-type-spec')) r = r &
            + [character(len=W) :: 'intrinsic-type-spec = integer-type-spec', 'integer-type-spec = INTEGER [ kind-selector ]'] &
            - ['intrinsic-type-spec = INTEGER [ kind-selector ]']
        if (r%start /= 'program') r = r + ['program = '//r%start]
        r%start = 'program'
        r = used(without_units(r) + [character(len=W) :: &
            'include-stmt = INCLUDE file-constant', &
            'data-value = constant', &
            'data-value = - constant', &
            'data-value = + constant'])
    end function for_parser

    function without_ends(g) result(r)
        type(grammar), intent(in) :: g
        type(grammar) :: r
        integer :: i
        r = new_grammar(g%start)
        do i = 1, g%count
            associate (w => g%ways(i))
                if (w%rule == 'action-stmt' .and. index(w%text, 'end-') == 1) cycle
                call r%add(w%rule//' = '//w%text, w%number)
            end associate
        end do
    end function without_ends

    !> The changes that say something that this language has too: all words and signs of a change stand in its rule.
    function fitting(lines, g) result(r)
        character(len=*), intent(in) :: lines(:)
        type(grammar), intent(in) :: g
        character(len=len(lines)), allocatable :: r(:)
        character(len=:), allocatable :: signs, part
        logical :: fits(size(lines))
        integer :: i, j, at
        r = with_known_rules(lines, g)
        fits = .true.
        do i = 1, size(r)
            signs = ' '
            do j = 1, g%count
                if (index(r(i), g%ways(j)%rule//' = ') == 1) signs = signs//g%ways(j)%text//' '
            end do
            at = index(r(i), ' = ') + 3
            do while (next_part(r(i), at, part))
                if (part(1:1) >= 'a' .and. part(1:1) <= 'z') cycle
                if (index(signs, ' '//part//' ') == 0) fits(i) = .false.
            end do
        end do
        r = pack(r, fits(:size(r)))
    end function fitting

    !> The changes of rules that this language has, if they need no rule that it has not.
    function with_known_rules(lines, g) result(r)
        character(len=*), intent(in) :: lines(:)
        type(grammar), intent(in) :: g
        character(len=len(lines)), allocatable :: r(:)
        character(len=:), allocatable :: part
        logical :: is_known(size(lines))
        integer :: i, at
        r = without_missing(lines, g)
        is_known = .true.
        do i = 1, size(r)
            at = index(r(i), ' = ') + 3
            do while (next_part(r(i), at, part))
                part = base_rule(part)
                if (part == '' .or. is_unit(part) .or. g%has_rule(part)) cycle
                if (index(' data-value include-stmt operator-symbol labelled-block closed-block ', ' '//part//' ') == 0) is_known(i) = .false.
            end do
        end do
        r = pack(r, is_known(:size(r)))
    end function with_known_rules

    !> Without the rules for what syntax.f90 reads as a unit: names, labels, formats, expressions and variables.
    function without_units(g) result(r)
        type(grammar), intent(in) :: g
        type(grammar) :: r
        integer :: i
        r = new_grammar(g%start)
        do i = 1, g%count
            associate (w => g%ways(i))
                if (is_unit(w%rule)) cycle
                call r%add(w%rule//' = '//w%text, w%number)
            end associate
        end do
    end function without_units

    pure logical function is_unit(rule)
        character(len=*), intent(in) :: rule
        is_unit = ends_with(rule, 'expr') .or. ends_with(rule, 'variable') .or. ends_with(rule, 'constant') .or. &
            ends_with(rule, '-name') .or. rule == 'name' .or. ends_with(rule, 'label') .or. &
            ends_with(rule, 'format-specification') .or. ends_with(rule, 'bracket')
    end function is_unit

    pure logical function ends_with(text, ending)
        character(len=*), intent(in) :: text, ending
        ends_with = .false.
        if (len(text) >= len(ending)) ends_with = text(len(text) - len(ending) + 1:) == ending
    end function ends_with

    subroutine add_language(g, bit)
        type(grammar), intent(in) :: g
        integer, intent(in) :: bit
        character(len=:), allocatable :: text
        integer :: i, j
        do i = 1, g%count
            text = for_table(g%ways(i)%text)
            do j = 1, table%count
                if (table%ways(j)%rule == g%ways(i)%rule .and. table%ways(j)%text == text) exit
            end do
            if (j > table%count) call table%add(g%ways(i)%rule//' = '//text, number_of(g%ways(i)%rule), since=0)
            table%ways(j)%since = ior(table%ways(j)%since, bit)
        end do
    end subroutine add_language

    !> `{ }` are the brackets of an array for the parser, because `[ ]` belongs to the notation, and
    !> `(/ /)` is the same token. `{{ }}` are braces.
    function for_table(text) result(r)
        character(len=*), intent(in) :: text
        character(len=:), allocatable :: r, part
        integer :: at
        r = ''
        at = 1
        do while (next_part(text, at, part))
            select case (part)
            case ('{')
                part = '{{'
            case ('}')
                part = '}}'
            case ('lbracket', 'left-square-bracket', '(/')
                part = '{'
            case ('rbracket', 'right-square-bracket', '/)')
                part = '}'
            end select
            r = r//' '//part
        end do
        r = r(2:)
    end function for_table

    integer function number_of(rule)
        character(len=*), intent(in) :: rule
        integer :: i, at
        character(len=:), allocatable :: name
        do i = 1, standard%count
            number_of = standard%ways(i)%number
            if (standard%ways(i)%rule == rule .and. number_of > 0) return
        end do
        number_of = FIRST_OTHER_RULE
        if (index(others, ' '//rule//' ') == 0) others = others//rule//' '
        at = 1
        do while (next_part(others, at, name))
            if (name == rule) return
            number_of = number_of + 1
        end do
    end function number_of

    subroutine write_languages()
        integer :: k
        print '(a)', '! Made by rules/app/write_syntax_rules.f90 from the rules of the standard. Do not change it.'
        print '(a)', '!'
        print '(a)', '! Each language is a bit, and what only some of them have in expressions is the sum of these.'
        print '(a)', 'module languages'
        print '(a)', '  implicit none'
        print '(a)', '  public'
        print '(a)', ''
        do k = 1, size(LANGUAGES)
            print '(3a,i0)', '  integer, parameter :: ', trim(LANGUAGE_NAMES(k)), ' = ', 2**(k - 1)
        end do
        print '(a,i0)', '  integer, parameter :: all_languages = ', 2**size(LANGUAGES) - 1
        print '(a)', ''
        do k = 1, size(FEATURES, 2)
            print '(3a,i0)', '  integer, parameter :: with_', trim(FEATURES(1, k)), ' = ', languages_with(k)
        end do
        print '(a)', ''
        print '(a)', 'end module languages'
    end subroutine write_languages

    subroutine write_gnu_procedures()
        character(len=80), allocatable :: rows(:)
        character(len=:), allocatable :: name, form, result, arguments, class, number
        integer :: i, at
        rows = gnu_procedures()
        print '(a)', '! Made by rules/app/write_syntax_rules.f90 from the dialect gnu of the standard. Do not change it.'
        print '(a)', 'module gnu_procedures'
        print '(a)', '  use intrinsics, only: add, add_statement, other, i_c_sizeof, i_iand, i_ior, i_ieor, i_len_trim, i_shiftl, &'
        print '(a)', '                        i_shifta, i_int, i_bessel, c_elemental, c_inquiry, c_impure, c_special, x_first, x_part, &'
        print '(a)', '                        x_integer, x_unsigned, x_short, x_long, i_selected_unsigned, &'
        print '(a)', '                        x_special, x_real, x_double, x_complex, x_double_complex, x_logical, x_text'
        print '(a)', '  implicit none'
        print '(a)', '  private'
        print '(a)', '  public :: enter_gnu_procedures'
        print '(a)', ''
        print '(a)', 'contains'
        print '(a)', ''
        print '(a)', '  subroutine enter_gnu_procedures()                  ! into the current scope'
        do i = 1, size(rows)
            at = 1
            if (.not. next_part(rows(i), at, name)) error stop 'no name'
            if (.not. next_part(rows(i), at, form)) error stop 'no form'
            if (.not. next_part(rows(i), at, result)) error stop 'no result'
            arguments = with_plain_complex(trim(adjustl(rows(i)(at:))))
            if (form == 'subroutine') then
                print '(7a)', "    call add_statement('", name, "', 'call_", name, "', '", arguments, "')"
                cycle
            end if
            class = 'c_impure'
            if (form == 'elemental') class = 'c_elemental'
            if (name == 'sizeof' .or. name == 'loc') class = 'c_inquiry'
            select case (name)                   ! what a standard procedure does under another name
            case ('sizeof')
                number = 'i_c_sizeof'
            case ('and')
                number = 'i_iand'
            case ('or')
                number = 'i_ior'
            case ('xor')
                number = 'i_ieor'
            case ('lshift')
                number = 'i_shiftl'
            case ('lnblnk')
                number = 'i_len_trim'
            case ('rshift')
                number = 'i_shifta'
            case ('selected_unsigned_kind')
                number = 'i_selected_unsigned'
                class = 'c_inquiry'
            case ('int2', 'int8', 'uint')
                number = 'i_int'
            case ('besjn', 'besyn', 'dbesjn', 'dbesyn')
                number = 'i_bessel'
                class = 'c_special'
                result = 'special'
            case default
                number = 'other'
            end select
            print '(11a)', "    call add('", name, "', ", number, ', ', class, ', x_', with_underscores(result), ", '", arguments, "')"
        end do
        print '(a)', '  end subroutine enter_gnu_procedures'
        print '(a)', ''
        print '(a)', 'end module gnu_procedures'
    end subroutine write_gnu_procedures

    !> The parser does not check kinds: z:z becomes z:c, x:d x:r
    pure function with_plain_complex(text) result(r)
        character(len=*), intent(in) :: text
        character(len=len(text)) :: r
        integer :: i
        r = text
        do i = 2, len(text)
            if (text(i - 1:i) == ':z') r(i:i) = 'c'
            if (text(i - 1:i) == ':d') r(i:i) = 'r'
        end do
    end function with_plain_complex

    subroutine write_modules()
        integer :: i, j, k, n
        print '(a)', '! Made by rules/app/write_syntax_rules.f90 from the rules of the standard. Do not change it.'
        print '(a)', 'module rule_numbers'
        print '(a)', '  implicit none'
        print '(a)', '  public'
        do n = 1, FIRST_OTHER_RULE + 400
            do i = 1, table%count
                if (table%ways(i)%number == n) exit
            end do
            if (i > table%count) cycle
            print '(3a,i0)', '  integer, parameter :: r_', with_underscores(table%ways(i)%rule), ' = ', n
        end do
        do i = 1, size(DIRECTIVE_NAMES)
            print '(3a,i0)', '  integer, parameter :: r_', with_underscores(trim(DIRECTIVE_NAMES(i))), ' = ', DIRECTIVES + i - 1
        end do
        print '(a)', 'end module rule_numbers'
        print '(a)', ''
        print '(a)', 'module syntax_rules'
        print '(a)', '  use syntax, only: add_part, add_rule'
        print '(a)', '  implicit none'
        print '(a)', '  private'
        print '(a)', '  public :: add_all_rules'
        print '(a)', ''
        print '(a)', 'contains'
        print '(a)', ''
        print '(a)', '  subroutine add_all_rules()'
        do n = 1, FIRST_OTHER_RULE + 400
            do j = 1, table%count
                if (table%ways(j)%number == n) call write_way(j)
            end do
        end do
        do i = 1, size(DIRECTIVE_RULES)
            print '(a,i0,a,i0,3a)', '    call add_rule(', DIRECTIVE_NUMBERS(i), ', ', 2**size(LANGUAGES) - 1, ", '", &
                trim(DIRECTIVE_RULES(i)), "')"
        end do
        print '(a)', '  end subroutine add_all_rules'
        print '(a)', ''
        print '(a)', 'end module syntax_rules'
    end subroutine write_modules

    subroutine write_way(i)
        integer, intent(in) :: i
        character(len=:), allocatable :: text
        integer :: first, last
        text = table%ways(i)%rule//' = '//table%ways(i)%text
        if (index(text, DECLARATIONS) == 1) text = 'specification-part = [ directive-declaration-stmt ] ... '// &
            '[ use-stmt ] ... [ directive-declaration-stmt ] ... [ import-stmt ] ... [ directive-declaration-stmt ] ... '// &
            text(index(text, '[ implicit-part'):)
        first = 1
        do while (len(text) - first >= LINE)
            last = first + index(text(first:first + LINE - 1), ' ', back=.true.) - 1
            print '(3a)', "    call add_part('", quoted(text(first:last)), "')"
            first = last + 1
        end do
        print '(a,i0,a,i0,3a)', '    call add_rule(', table%ways(i)%number, ', ', table%ways(i)%since, ", '", &
            quoted(text(first:)), "')"
    end subroutine write_way

    pure function quoted(text) result(r)
        character(len=*), intent(in) :: text
        character(len=:), allocatable :: r
        integer :: i
        r = ''
        do i = 1, len(text)
            r = r//text(i:i)
            if (text(i:i) == "'") r = r//"'"
        end do
    end function quoted

    pure function with_underscores(name) result(r)
        character(len=*), intent(in) :: name
        character(len=len(name)) :: r
        integer :: i
        do i = 1, len(name)
            r(i:i) = merge('_', name(i:i), name(i:i) == '-')
        end do
    end function with_underscores

end program write_syntax_rules
