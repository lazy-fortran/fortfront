module front_end_tests
    !! What test_front_end does. Many programs are read at the same time, so most tests are a loop over items and a check of one item.
    use fortstd_string, only: string_list_t, split, starts_with
    use test_tools, only: begin, finish, fail, argument_path, argument_count, read_file, write_file, make_folder, files_in, run, run_t, &
        for_all, number, read_blocks, block_t, work
    implicit none
    private
    public :: test_all

    character(*), parameter :: LINE_END = new_line('a')
    integer, parameter :: UNARY = 3003, BINARY = 3004, PARENTHESES = 3017      ! kinds of nodes in trees
    character(*), parameter :: LANGUAGES(13) = [character(len=8) :: '1956', '1958', '1966', '1977', '1990', '1995', '2003', '2008', &
        '2018', '2023', '2028', 'lfortran', 'gnu']
    integer, parameter :: FUNCTIONS = 1000

    type :: text_t
        character(len=:), allocatable :: s
    end type text_t

    character(len=:), allocatable :: tests, build, chain
    ! of the test that is running
    type(block_t), allocatable :: blocks(:)
    type(text_t), allocatable :: messages(:)     ! of the items that are not as expected
    type(string_list_t) :: paths
    logical, allocatable :: is_valid(:), is_read(:)
    character(len=:), allocatable :: reader, folder, many, first_line, options

contains

    subroutine test_all()
        integer :: i
        call begin()
        tests = argument_path(1)
        build = argument_path(2)
        chain = argument_path(3)
        call test_trees()
        call test_programs('programs.txt', 'fortran_to_tree')
        call test_programs('meaning.txt', 'check_fortran')
        call test_programs('types.txt', 'check_fortran')
        call test_programs('contracts.txt', 'check_fortran')
        call test_programs('openmp.txt', 'check_fortran', '!$fo directives(openmp) language(gnu)' // LINE_END, '-fopenmp -fopenmp-allocators ')
        call test_programs('openacc.txt', 'check_fortran', '!$fo directives(openacc) language(gnu)' // LINE_END, '-fopenacc ')
        call test_languages()
        call test_places()
        call test_many_names()
        call test_collection()
        call test_own_source()
        do i = 4, argument_count()
            call test_folder(argument_path(i))
        end do
        call finish('front end as expected')
    end subroutine test_all

    recursive subroutine read_source(program, source, accepted, text)
        !! What both builds of a program write: the tree or the message.
        character(*), intent(in) :: program, source
        logical, intent(out) :: accepted
        character(len=:), allocatable, intent(out) :: text
        type(run_t) :: ours, host
        ours = run(chain // '/starter ' // build // '/' // program, source)
        host = run(build // '/host-' // program, source)
        if (starts_with(host%error(max(1, len(host%error) - 6):), 'STOP 1')) host%error = host%error(:len(host%error) - 7)
        if (ours%status /= host%status .or. ours%status > 1 .or. ours%output /= host%output .or. ours%error /= host%error) &
            call fail('the two programs differ or fail: ' // number(ours%status) // ' ' // beginning(ours%error) // ', ' // &
            number(host%status) // ' ' // beginning(host%error) // LINE_END // beginning(source))
        accepted = ours%status == 0
        if (accepted) then
            text = ours%output
        else
            text = ours%error
        end if
    end subroutine read_source

    pure function beginning(text) result(part)
        character(*), intent(in) :: text
        character(len=min(len(text), 300)) :: part
        part = text
    end function beginning

    ! trees

    subroutine test_trees()
        character(len=:), allocatable :: text, tree, found
        type(string_list_t) :: cases, parts, lines
        logical :: accepted
        integer :: i, at, start, count
        call read_file(tests // '/trees.txt', text)
        cases = split(text, LINE_END)
        count = 0
        do i = 1, cases%n
            if (len(cases%items(i)%s) == 0) cycle
            if (cases%items(i)%s(1:1) == '!') cycle
            parts = split(cases%items(i)%s, ' => ')
            call read_source('fortran_to_tree', trim(parts%items(1)%s) // LINE_END // 'end' // LINE_END, accepted, tree)
            lines = split(tree, LINE_END)
            start = 0
            do at = lines%n, 1, -1
                if (index(lines%items(at)%s, 'assignment-stmt') > 0) start = at
            end do
            if (.not. accepted .or. start == 0) call fail('not read: ' // cases%items(i)%s // LINE_END // tree)
            at = start + 2
            call read_expression(lines, at, depth_of(lines%items(start)%s) + 1, found)
            if (found /= trim(adjustl(parts%items(2)%s))) call fail(cases%items(i)%s // ', found ' // found)
            count = count + 1
        end do
        if (count == 0) call fail('no expressions in trees.txt')
        print '(a)', number(count) // ' expressions have the right tree'
    end subroutine test_trees

    pure integer function depth_of(line)
        character(*), intent(in) :: line
        depth_of = verify(line, ' ') - 1
    end function depth_of

    recursive subroutine read_expression(lines, at, depth, text)
        !! The node in line `at` in the notation of trees.txt. `at` is then the line behind it.
        type(string_list_t), intent(in) :: lines
        integer, intent(inout) :: at
        integer, intent(in) :: depth
        character(len=:), allocatable, intent(out) :: text
        character(len=:), allocatable :: node, parts, part
        integer :: kind, blank
        node = adjustl(lines%items(at)%s)
        blank = index(node, ' ')
        read (node(:blank), *) kind
        text = trim(node(blank + 1:))
        at = at + 1
        parts = ''
        do while (at <= lines%n)
            if (depth_of(lines%items(at)%s) <= depth) exit
            call read_expression(lines, at, depth + 1, part)
            parts = parts // ' ' // part
        end do
        if (kind == UNARY .or. kind == BINARY) text = '(' // text // parts // ')'
        if (kind == PARENTHESES) text = '(' // parts(2:) // ')'
    end subroutine read_expression

    ! programs with the answer of gfortran

    subroutine test_programs(name, program, first, option)
        !! Blocks behind --- valid: TITLE, --- open: TITLE, --- invalid: TITLE, --- invalid LINE: TITLE or --- broken LINE: TITLE.
        !! An open program is valid, but uses files that are not there, or gfortran 14 rejects it, so that gfortran cannot judge it.
        !! The mistake of a broken one stands in a comment, which gfortran does not read.
        !! --- newer LINE: TITLE is invalid, but gfortran 14, which runs in CI, does not find the mistake, or finds it only in the code
        !! `first` stands before each program for the front end only and is no line of it.
        character(*), intent(in) :: name, program
        character(*), intent(in), optional :: first, option
        integer :: i, valid
        first_line = ''
        options = ''
        if (present(first)) first_line = first // '# 1 "program.f90"' // LINE_END
        if (present(option)) options = option
        call read_blocks(tests // '/' // name, blocks)
        reader = program
        folder = work // '/' // name
        call for_all(size(blocks), test_program)
        valid = 0
        do i = 1, size(blocks)
            if (starts_with(blocks(i)%title, 'valid') .or. starts_with(blocks(i)%title, 'open')) valid = valid + 1
        end do
        if (valid == 0 .or. valid == size(blocks)) call fail(name // ' needs valid and invalid programs')
        print '(a)', name // ': ' // number(valid) // ' valid programs accepted, ' // number(size(blocks) - valid) // ' invalid ones rejected'
    end subroutine test_programs

    recursive subroutine test_program(item)
        integer, intent(in) :: item
        character(len=:), allocatable :: text, place
        type(string_list_t) :: words
        logical :: accepted, is_right
        associate (title => blocks(item)%title, source => blocks(item)%text)
            words = split(title(:index(title, ':') - 1), ' ')
            associate (kind => words%items(1)%s)
                if (.not. any(kind == [character(len=7) :: 'valid', 'open', 'invalid', 'broken', 'newer'])) call fail('no kind: ' // title)
                if (kind /= 'open' .and. kind /= 'newer') then
                    place = folder // '/' // number(item)
                    call make_folder(place)
                    call write_file(place // '/program.f90', source // LINE_END)
                    if (is_valid_by_gfortran(place // '/program.f90', place, standard_of(source)) .neqv. kind /= 'invalid') &
                        call fail('gfortran disagrees: ' // title)
                end if
                call read_source(reader, first_line // source // LINE_END, accepted, text)
                is_right = accepted .eqv. (kind == 'valid' .or. kind == 'open')
            end associate
            if (words%n > 1 .and. first_line == '') is_right = is_right .and. starts_with(text, 'line ' // words%items(2)%s // ':')
            if (words%n > 1 .and. first_line /= '') &
                is_right = is_right .and. starts_with(text, 'program.f90:' // words%items(2)%s // ':')
            if (.not. is_right) call fail(title // ': ' // beginning(text))
        end associate
    end subroutine test_program

    recursive function standard_of(source) result(standard)
        !! As gfortran names the language of the first line.
        character(*), intent(in) :: source
        character(len=:), allocatable :: standard
        character(4), parameter :: YEARS(*) = [character(4) :: '2003', '2008', '2018', '2023']
        integer :: i
        standard = 'gnu'
        if (starts_with(source, '!$fo language(1995)')) standard = 'f95'
        do i = 1, size(YEARS)
            if (starts_with(source, '!$fo language(' // YEARS(i) // ')')) standard = 'f' // YEARS(i)
        end do
    end function standard_of

    recursive logical function is_valid_by_gfortran(path, modules, standard) result(answer)
        character(*), intent(in) :: path, modules, standard
        type(run_t) :: done
        done = run('gfortran -fsyntax-only ' // options // &
            '-w -fcoarray=single -std=' // standard // ' -J ' // modules // ' -I ' // &
            path(:index(path, '/', back=.true.) - 1) // ' ' // path)
        answer = done%status /= 124 .and. index(done%error, 'Error') == 0
    end function is_valid_by_gfortran

    ! languages

    subroutine test_languages()
        !! Blocks behind --- LANGUAGE...: TITLE. The other languages have to reject the program.
        character(len=:), allocatable :: text
        logical :: accepted
        call read_blocks(tests // '/languages.txt', blocks)
        call for_all(size(blocks) * size(LANGUAGES), test_language)
        call read_source('fortran_to_tree', '!$fo language(1967)' // LINE_END // 'end' // LINE_END, accepted, text)
        if (accepted) call fail('a language that does not exist was accepted')
        print '(a)', number(size(blocks)) // ' programs read in ' // number(size(LANGUAGES)) // ' languages'
    end subroutine test_languages

    recursive subroutine test_language(item)
        integer, intent(in) :: item
        character(len=:), allocatable :: text, first
        logical :: accepted
        associate (part => blocks((item - 1) / size(LANGUAGES) + 1), language => LANGUAGES(mod(item - 1, size(LANGUAGES)) + 1))
            first = '!$fo language(' // trim(language) // ')'
            if (starts_with(part%title, 'fixed')) first = first // ' form(fixed)'
            call read_source('fortran_to_tree', first // LINE_END // part%text // LINE_END, accepted, text)
            if (accepted .neqv. index(' ' // part%title(:index(part%title, ':') - 1) // ' ', ' ' // trim(language) // ' ') > 0) &
                call fail(part%title // ': language ' // trim(language) // ': ' // beginning(text))
        end associate
    end subroutine test_language

    ! places

    subroutine test_places()
        !! A line # NUMBER "FILE" says where the next line comes from.
        call expect('the types do not fit together in an included file', &
            'c.f90:1:3: the types do not fit together (integer(4) to logical(4)): a = 1', &
            [character(len=60) :: 'program p', '  implicit none', '# 7 "folder/b.f90"', '  logical :: a', '  real :: b', '# 1 "c.f90" 1', &
            '  a = 1', '  b = 2', 'end program p'])
        call expect('declared twice in a file', 'folder/b.f90:8:14: declared twice', &
            [character(len=60) :: 'program p', '  implicit none', '# 7 "folder/b.f90"', '  logical :: a', '  real :: b, b', &
            '# 1 "c.f90" 1', '  a = .true.', '  b = 2', 'end program p'])
        call expect('fixed form', 'a.f:6:', &
            [character(len=60) :: '!$fo language(1977)', '# 1 "a.f"', '      I = 1 +', '# 5 "a.f"', '     1 2', '      I = J%K', '      END'])
        call expect('two programs with a procedure of the same name', '', [unit('a.f90'), unit('b.f90')])
        call expect('a procedure twice in one file', 'a.f90:1:1: declared twice', &
            [unit('a.f90', '# 5 "a.f90"'), unit('a.f90')])
        call expect('a procedure twice in a file behind others', 'c.f90:4:12: declared twice', &
            [unit('a.f90'), unit('b.f90'), [character(len=60) :: '# 1 "c.f90"', 'subroutine s()', '  call help', 'end subroutine s', &
            'subroutine s()', 'end subroutine s']])
        call expect('two files with a procedure of the same name', '', &
            [part('a.f90', 'i', 1, '1'), part('b.f90', 'i, k', 2, '1, 2')])
        call expect('a call of the other procedure with the same name', 'b.f90:5:12: argument missing', &
            [part('a.f90', 'i', 1, '1'), part('b.f90', 'i, k', 2, '1')])
        call expect('files in several languages', '', [old_file('I = 1 +'), new_file('integer, intent(in) :: i')])
        call expect('a mistake in the last of several files', 'b.f90:3:7: unexpected (''%''): %', &
            [old_file('I = 1 +'), new_file('  a = %')])
        call expect('a new feature in an old file', 'a.f:3:', [old_file('X = [1'), new_file('integer, intent(in) :: i')])
        print '(a)', 'places in files as expected'
        call expect('the type of an argument', 'b.f90:3:8: argument has the wrong type (type(t) instead of real(8)): v, 1)', &
            called('call s(v, 1)'))
        call expect('the rank of an argument', 'b.f90:3:15: argument has the wrong rank (0 instead of 1): 1)', &
            called('call s(1.0d0, 1)'))
        call expect('a missing argument', 'b.f90:3:7: argument missing (k): (1.0d0)', called('call s(1.0d0)'))
        call expect('a statement that ends too early', 'b.f90:3:4: the statement is not complete', called('n ='))
        call expect('Fortran 95 has the types of today', '', [character(len=60) :: '!$fo language(1995)', 'module m', '  type t', &
            '    real :: x', '  end type t', '  integer, dimension(3) :: a', '  character(3) :: c', '  type(t) :: v', 'end module m'])
        print '(a)', 'messages with types and names as expected'
    end subroutine test_places

    pure function called(statement) result(lines)
        !! A program with this `statement` in line 3.
        character(*), intent(in) :: statement
        character(len=60) :: lines(15)
        lines = [character(len=60) :: '# 1 "a.f90"', 'program p', '  type :: t', '    integer :: i', '  end type t', '  type(t) :: v', &
            '# 3 "b.f90"', statement, 'contains', '  subroutine s(x, k)', '    real(8) :: x', '    integer :: k(:)', &
            '  end subroutine s', 'end program p', '']
    end function called

    pure function old_file(statement) result(lines)
        !! A program in fixed form whose `statement` goes on in the next line with a 2.
        character(*), intent(in) :: statement
        character(len=60) :: lines(7)
        lines = [character(len=60) :: '!$fo language(1977) form(fixed)', '# 1 "a.f"', '      PROGRAM P', '      CALL S(1)', &
            '      ' // statement, '     1 2', '      END']
    end function old_file

    pure function new_file(statement) result(lines)
        character(*), intent(in) :: statement
        character(len=60) :: lines(6)
        lines = [character(len=60) :: '!$fo language(2023)', '# 1 "b.f90"', 'subroutine s(i)', '  implicit none', statement, &
            'end subroutine s']
    end function new_file

    pure function unit(name, line) result(lines)
        !! A program and an external procedure, with `line` between them.
        character(*), intent(in) :: name
        character(*), intent(in), optional :: line
        character(len=60) :: lines(8)
        lines = [character(len=60) :: '# 1 "' // name // '"', 'program p', '  call help(1)', 'end program p', '', 'subroutine help(i)', &
            '  integer, intent(in) :: i', 'end subroutine help']
        if (present(line)) lines(5) = line
    end function unit

    pure function part(name, arguments, i, values) result(lines)
        !! The procedures help and `use` with the number `i`, which calls it.
        character(*), intent(in) :: name, arguments, values
        integer, intent(in) :: i
        character(len=60) :: lines(7)
        lines = [character(len=60) :: '# 1 "' // name // '"', 'subroutine help(' // arguments // ')', '  integer, intent(in) :: ' // arguments, &
            'end subroutine help', 'subroutine use' // number(i) // '()', '  call help(' // values // ')', 'end subroutine use' // number(i)]
    end function part

    subroutine expect(what, message, lines)
        !! The beginning of the message, or none for a valid program.
        character(*), intent(in) :: what, message, lines(:)
        character(len=:), allocatable :: source, text
        logical :: accepted
        integer :: i
        source = ''
        do i = 1, size(lines)
            source = source // trim(lines(i)) // LINE_END
        end do
        call read_source('check_fortran', source, accepted, text)
        if (accepted .neqv. len(message) == 0) call fail(what // ': ' // beginning(text))
        if (.not. starts_with(text, message)) call fail(what // ': ' // beginning(text))
    end subroutine expect

    ! many names

    subroutine test_many_names()
        !! The table of the symbols grows while each of the names of a function is entered in one of these programs.
        integer :: i
        many = ''
        do i = 1, FUNCTIONS
            many = many // '  function f' // number(i) // '(a, b, c, d, e, g, h, o, p, q)' // LINE_END // '    f' // number(i) // ' = a' // &
                LINE_END // '  end function' // LINE_END
        end do
        call for_all(24, test_number_of_names)
        print '(a)', number(FUNCTIONS) // ' functions accepted with 1 to 24 variables'
    end subroutine test_many_names

    recursive subroutine test_number_of_names(item)
        integer, intent(in) :: item
        character(len=:), allocatable :: names, text
        logical :: accepted
        integer :: i
        names = 'w'
        do i = 2, item
            names = names // ', w' // number(i)
        end do
        call read_source('check_fortran', 'module m' // LINE_END // '  integer :: ' // names // LINE_END // 'contains' // LINE_END // &
            many // 'end module m' // LINE_END, accepted, text)
        if (.not. accepted) call fail(number(FUNCTIONS) // ' functions and ' // number(item) // ' variables: ' // beginning(text))
    end subroutine test_number_of_names

    ! the collection

    subroutine test_collection()
        !! Every program in programs/ is valid Fortran 2023 and has to be accepted with all its names and types.
        type(string_list_t) :: names, known
        type(block_t), allocatable :: more(:)
        character(len=:), allocatable :: text
        integer :: i, k
        call files_in(tests // '/programs', '.txt', names)
        deallocate (blocks)
        allocate (blocks(0))
        do i = 1, names%n
            call read_blocks(tests // '/programs/' // names%items(i)%s, more)
            do k = 1, size(more)
                more(k)%title = names%items(i)%s // ': ' // more(k)%title(index(more(k)%title, ': ') + 2:)
            end do
            blocks = [blocks, more]
        end do
        allocate (messages(size(blocks)))
        call for_all(size(blocks), test_program_of_collection)
        call read_file(tests // '/unread.txt', text)
        known = split(text, LINE_END)
        do i = 1, size(blocks)
            if (.not. allocated(messages(i)%s)) cycle
            associate (title => blocks(i)%title)
                if (.not. is_known(title(index(title, ': ') + 2:), known, .false.)) call fail(title // ': ' // messages(i)%s)
            end associate
        end do
        if (size(blocks) == 0) call fail('no programs in the collection')
        print '(a)', number(size(blocks)) // ' programs of the collection accepted'
        deallocate (messages)
    end subroutine test_collection

    recursive subroutine test_program_of_collection(item)
        integer, intent(in) :: item
        character(len=:), allocatable :: text
        logical :: accepted
        call read_source('check_fortran', blocks(item)%text // LINE_END, accepted, text)
        if (.not. accepted) messages(item)%s = text
    end subroutine test_program_of_collection

    logical function is_known(name, known, is_file)
        !! A line of unread.txt has the name of a file and the reason behind it, or the title of a program and ! and the reason.
        character(*), intent(in) :: name
        type(string_list_t), intent(in) :: known
        logical, intent(in) :: is_file
        integer :: i, last
        is_known = .true.
        do i = 1, known%n
            associate (line => known%items(i)%s)
                last = scan(line // '!', merge(' !', '!!', is_file)) - 1
                if (last > 0) then
                    if (line(:last) == name) return
                end if
            end associate
        end do
        is_known = .false.
    end function is_known

    ! whole files

    subroutine test_own_source()
        integer :: i
        call files_in(build, '.f90', paths)
        if (paths%n == 0) call fail('no source in ' // build)
        do i = 1, paths%n
            paths%items(i)%s = build // '/' // paths%items(i)%s
        end do
        call for_all(paths%n, test_own_file)
        print '(a)', number(paths%n) // ' own sources accepted as Fortran 2008'
    end subroutine test_own_source

    recursive subroutine test_own_file(item)
        integer, intent(in) :: item
        character(len=:), allocatable :: source, text
        logical :: accepted
        call read_file(paths%items(item)%s, source)
        call read_source('check_fortran', '!$fo language(2008)' // LINE_END // source, accepted, text)
        if (.not. accepted) call fail(paths%items(item)%s // ': ' // text)
    end subroutine test_own_file

    subroutine test_folder(name)
        character(*), intent(in) :: name
        type(string_list_t) :: known
        character(len=:), allocatable :: text, new
        integer :: i
        folder = name
        call files_in(folder, '.f90', paths, with_folders=.true.)
        allocate (messages(paths%n), is_valid(paths%n), is_read(paths%n))
        call for_all(paths%n, test_file)
        call read_file(tests // '/unread.txt', text)
        known = split(text, LINE_END)
        print '(a)', folder // ': ' // number(count(is_valid .and. is_read)) // ' of ' // number(count(is_valid)) // ' valid programs read, ' // &
            number(count(.not. (is_valid .or. is_read))) // ' of ' // number(count(.not. is_valid)) // ' others rejected by syntax alone'
        new = ''
        do i = 1, paths%n
            associate (path => paths%items(i)%s)
                if (is_valid(i) .and. .not. is_read(i)) then
                    if (.not. is_known(path(index(path, '/', back=.true.) + 1:), known, .true.)) new = new // path // ': ' // messages(i)%s
                end if
            end associate
        end do
        if (len(new) > 0) call fail(new)
        deallocate (messages, is_valid, is_read)
    end subroutine test_folder

    recursive subroutine test_file(item)
        integer, intent(in) :: item
        character(len=:), allocatable :: source, place
        place = work // '/file' // number(item)
        call make_folder(place)
        is_valid(item) = is_valid_by_gfortran(folder // '/' // paths%items(item)%s, place, 'f2023')
        call read_file(folder // '/' // paths%items(item)%s, source)
        call read_source('fortran_to_tree', source, is_read(item), messages(item)%s)
    end subroutine test_file

end module front_end_tests
