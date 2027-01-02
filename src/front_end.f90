! From the bytes of the input to the tree of the program. Node 1 is the program.
module front_end
  use loose_statements, only: tidy_statements
  use unit_order, only: put_modules_first
  use, intrinsic :: iso_fortran_env, only: int64
  use messages, only: needs_types
  use messages, only: allows_recursion
  use buffers, only: buffer, open_buffer, put_byte_to
  use names, only: open_names
  use fortran_tokens, only: statement, statements, statement_of, source_text, token, tokens, spelling, read_tokens, open_tokens, &
                            read_part, k_end, reads_openmp, reads_openacc, reads_structures, joins_words, joins_lines, &
                            takes_any_boz, converts_texts, add_gap, takes_dollar
  use old_structures, only: rewrite_structures
  use chosen_directives, only: choose_directives
  use construct_ends, only: find_wrong_end
  use messages, only: most_elements, reject, complain, reject_place, forget_places, is_extended, has_escapes, has_old_formats, &
                      is_linked, is_repeated, add_detail, detail, &
    default_integer, default_real, default_double, real_of_4, real_of_8, wraps_numbers, add_file, file_limit, &
    rule_shapes, rule_bounds, &
    rule_loops, rule_pointers, rule_recursion, rule_locals, rule_unset, rule_kinds, &
    rule_elsewhere, makes_objects, makes_functions, runs_on_avx2, runs_on_fma, runs_on_arm64, runs_on_macos, has_one_thread, &
    lacks_real_10, keeps_sums, has_free_terms, lacks_signed_zeros, has_free_products, has_free_quotients, keeps_products, &
    has_wide_functions, has_exact_functions, keeps_file_calls, shares_no_loops, &
    keeps_shapes, checks_bounds, checks_loops, checks_pointers, checks_recursion, packs_commons, &
    keeps_locals, unset_integer, unset_real, &
    unset_logical, unset_text, fills_integers, fills_types, turns_bytes, has_unsigned_zeros, newest_standard, hides_names, &
        takes_mismatches, accepts_all
  use tree, only: open_tree, node, nodes, new_node, set_end
  use expressions, only: open_expressions
  use syntax, only: fits_alone, add_rule, open_syntax, close_syntax, read_rule, farthest, program_rule
  use syntax_rules, only: add_all_rules
  use rule_numbers, only: r_main_program, r_execution_part_construct
  use directive_constructs, only: open_directives, group_directives, has_directives
  use languages, only: fortran_2028, fortran_2023, fortran_2018, fortran_2008, fortran_2003, fortran_1995, fortran_1990, &
                       fortran_1977, fortran_1966, fortran_1958, fortran_1956, lfortran, gnu
  use fixed_form, only: make_free_form, forget_moves, shift_moves, notes_moves, keeps_openmp, keeps_openacc, has_long_lines
  implicit none
  private
  public :: open_front_end, read_program

  integer :: parts, part_language(file_limit), part_end(file_limit)            ! last place in source_text
  integer, parameter :: line_limit = 132
  logical :: part_short(file_limit)                  ! its lines are not longer
  logical :: part_openmp(file_limit), part_openacc(file_limit)
  type(buffer) :: part, whole

contains

  subroutine open_front_end()
    call open_names(spelling)
    call open_buffer(detail, 100)
    call open_directives()
  end subroutine open_front_end

  ! A line such as !$fo language(1977) form(fixed) in front of a file says how to read it. Another file with its own line can follow
  subroutine read_program()
    external :: get_byte
    integer :: byte, i, k, first, language, wanted, old_nodes, old_tokens, old_statements
    call open_buffer(source_text, 1000000)
    call forget_places()
    call get_byte(byte)
    do while (byte > 0)                              ! behind a byte 0 stands something else than Fortran
      call put_byte_to(source_text, byte)
      call get_byte(byte)
    end do
    call put_byte_to(source_text, 10)
    call put_byte_to(source_text, 10)
    call divide_source()
    call open_tokens(source_text)
    call open_tree(source_text%length/4)
    if (parts > 1) call new_node(program_rule, 1, k)
    language = 0
    first = 1
    do k = 1, parts
      wanted = part_language(k)
      if (wanted >= fortran_2008 .and. wanted <= fortran_1990) then ! rules with other names, later steps know those of gnu
        joins_words = wanted >= fortran_2003 .and. wanted <= fortran_1990
        call use_language(wanted, language)
        old_nodes = nodes
        old_tokens = tokens
        old_statements = statements
        call open_buffer(part, part_end(k) - first + 2)
        do i = first, part_end(k)
          call put_byte_to(part, ichar(source_text%c(i)))
        end do
        call read_units(first, part_end(k), .false.)
        do i = first, part_end(k)                    ! words that go on in the next line are joined there
          source_text%c(i) = part%c(i - first + 1)
        end do
        nodes = old_nodes
        tokens = old_tokens
        statements = old_statements
        wanted = gnu
      else
        joins_words = wanted == gnu
      end if
      call use_language(wanted, language)
      reads_openmp = part_openmp(k)
      reads_openacc = part_openacc(k)
      call read_units(first, part_end(k), parts > 1)
      first = part_end(k) + 1
    end do
    if (accepts_all) call put_modules_first(1)
    call check_lines()
    if (has_directives(1, nodes)) call group_directives(1)
  end subroutine read_program

  !> In free form a line had at most 132 characters until Fortran 2023. Comments are not looked at
  subroutine check_lines()
    integer :: t, k, i, last
    last = 0                                         ! where the last line with a message ends
    k = 1
    do t = 1, tokens
      if (token(t)%kind == k_end .or. token(t)%place > source_text%length) cycle
      do while (k < parts .and. token(t)%place > part_end(k))
        k = k + 1
      end do
      if (token(t)%place > part_end(k) .or. .not. part_short(k) .or. token(t)%place <= last) cycle
      i = token(t)%place + token(t)%length - 1
      do while (i > max(1, token(t)%place + token(t)%length - 1 - line_limit))
        if (source_text%c(i) == achar(10)) exit
        i = i - 1
      end do
      if (token(t)%place + token(t)%length - 1 - i < line_limit .or. source_text%c(i) == achar(10)) cycle
      last = token(t)%place
      do while (last < source_text%length .and. source_text%c(last) /= achar(10))
        last = last + 1
      end do
      call complain(t, 'the line has more than 132 characters')
    end do
  end subroutine check_lines

  subroutine use_language(wanted, language)          ! language: the one of the rules until now
    integer, intent(in) :: wanted
    integer, intent(inout) :: language
    if (wanted == language) return
    language = wanted
    call open_expressions(language)
    call open_syntax(language)
    call add_all_rules()
    if (accepts_all) call add_rule(r_execution_part_construct, language, 'execution-part-construct = namelist-stmt')
    call close_syntax()
  end subroutine use_language

  subroutine divide_source()                         ! the parts of source_text in free form, with their languages
    integer :: first, last, language, i
    logical :: is_fixed
    parts = 0
    first = 1
    do while (first <= source_text%length)
      last = first
      do while (last < source_text%length)
        if (source_text%c(last) == achar(10) .and. source_text%c(last + 1) == '!') then
          if (names_language(last + 1)) exit
        end if
        last = last + 1
      end do
      call find_language(first, language)
      is_fixed = is_fixed_form(first, language)
      if (parts == file_limit) then
        call read_tokens(source_text)
        call reject(1, 'too many files')
      end if
      parts = parts + 1
      part_language(parts) = language
      part_openmp(parts) = .false.
      part_openacc(parts) = .false.
      if (names_language(first)) then
        part_openmp(parts) = line_has(first, 'directives(openmp)')
        part_openacc(parts) = line_has(first, 'openacc)')
        if (.not. part_openmp(parts)) part_openmp(parts) = line_has(first, 'directives(openmp,openacc)')
      end if
      part_short(parts) = .not. is_fixed .and. names_language(first) .and. year_of(language) < 2023
      if (part_short(parts)) part_short(parts) = .not. line_has(first, 'lines(any)')
      keeps_openmp = part_openmp(parts)
      keeps_openacc = part_openacc(parts)
      if (parts == 1) call forget_moves()
      has_long_lines = names_language(first)
      if (has_long_lines) has_long_lines = line_has(first, 'columns(any)')
      if (parts == 1 .and. last == source_text%length) then
        notes_moves = .true.
        if (is_fixed) call make_free_form(source_text)
        notes_moves = .false.
        part_end(1) = source_text%length
        call add_file(source_text%length, rules_of(first), year_of(language))
        return
      end if
      if (parts == 1) call open_buffer(whole, source_text%length + 1000)
      call open_buffer(part, last - first + 100)
      do i = first, last
        call put_byte_to(part, ichar(source_text%c(i)))
      end do
      if (is_fixed) then
        call put_byte_to(part, 10)
        notes_moves = .true.
        call make_free_form(part)
        notes_moves = .false.
        call shift_moves(whole%length)
      end if
      do i = 1, part%length
        call put_byte_to(whole, ichar(part%c(i)))
      end do
      part_end(parts) = whole%length
      call add_file(whole%length, rules_of(first), year_of(language))
      first = last + 1
    end do
    source_text%length = 0
    do i = 1, whole%length
      call put_byte_to(source_text, ichar(whole%c(i)))
    end do
  end subroutine divide_source

  subroutine read_units(first, last, is_part)        ! a part, as units of node 1
    integer, intent(in) :: first, last               ! places
    logical, intent(in) :: is_part
    integer :: behind, start, n, place, last_fitting
    logical :: fits
    start = tokens + 1
    n = statements + 1
    call read_part(source_text, first, last)
    if (reads_openmp) call choose_directives(start, n)
    if (accepts_all) call tidy_statements(start, n)
    if (reads_structures) call rewrite_structures(start, n)
    if (parts > 1 .and. token(start)%kind == k_end) return       ! nothing but comments
    farthest = 0
    n = nodes + 1
    call read_rule(program_rule, start, behind)
    do while (behind > 0 .and. behind <= tokens)
      if (token(behind)%kind /= k_end) exit
      behind = behind + 1
    end do
    if (behind > tokens) then
      if (is_part) call add_units(n)
      return
    end if
    behind = min(max(behind, farthest), tokens)
    call find_misfit(statement_of(start), statement_of(behind), n)
    last_fitting = statement_of(behind)
    if (n > 0) last_fitting = n - 1
    call find_wrong_end(statement_of(start), last_fitting, place)
    if (place > 0) call reject_place(statement(place)%first, 'this does not fit to what is open here')
    if (n > 0) call reject_place(statement(n)%first, 'this statement is not possible here')
    if (token(behind)%place >= last) call reject(behind, 'the program ends too early')
    place = statement(statement_of(behind))%first
    call fits_alone(place, fits)
    if (fits) call reject_place(place, 'this statement is not possible here')
    call reject_unread(behind)
  end subroutine read_units

  ! Behind a statement that nobody can read its construct has no end, or the end found belongs to another one. The first such
  ! statement is the mistake. n = 0: there is none before the last one
  subroutine find_misfit(first, last, n)
    integer, intent(in) :: first, last
    integer, intent(out) :: n
    integer :: i
    logical :: fits
    n = 0
    do i = first, last - 1
      call fits_alone((statement(i)%first), fits)
      if (.not. fits) then
        n = i
        return
      end if
    end do
  end subroutine find_misfit

  subroutine reject_unread(t)
    integer, intent(in) :: t
    integer :: i
    if (token(t)%kind == k_end) call reject(t, 'the statement is not complete')
    call add_detail("'")
    do i = token(t)%place, token(t)%place + min(token(t)%length, 40) - 1
      call put_byte_to(detail, ichar(source_text%c(i)))
    end do
    call add_detail("'")
    call reject(t, 'unexpected')
  end subroutine reject_unread

  subroutine add_units(n)
    integer, intent(in) :: n
    integer :: first, last
    first = n                                        ! of a language that knows only one unit
    last = n
    if (node(n)%kind /= r_main_program) then
      first = node(n)%child
      last = node(n)%last
    end if
    if (node(1)%last == 0) then
      node(1)%child = first
    else
      node(node(1)%last)%next = first
    end if
    node(1)%last = last
    call set_end(1, tokens + 1)
  end subroutine add_units

  ! Fortran 2023, or the language that the first line names: !$fo language(2008) or !$fo language(1990) form(fixed).
  ! With escapes(backslash) texts can have \n, \x41, \u20ac and the like as in C.
  ! With directives(openmp), directives(openacc) or directives(openmp,openacc) lines such as !$omp parallel are statements.
  ! With kind4(8) and kind8(10) real numbers of these kinds are others, with overflow(wrap) constants can be too large.
  ! With checks(bounds), checks(do), checks(pointer) and checks(recursion) the running program looks for these mistakes.
  ! With shapes(kept) assignments do not allocate arrays again.
  ! With locals(saved) variables of procedures keep their values, with unset_integers(5), unset_reals(nan), unset_logicals(true),
  ! unset_texts(32) and unset_types(filled) they begin with these values. With zeros(unsigned) the sign of zero does not count.
  ! With bytes(turned) files without formats have the highest byte of a number first.
  ! With texts(numbers) 'abcd' can be assigned to a number, with its bytes.
  ! With boz(any) constants such as z'ff' can stand where a number can, with intrinsics(all) the procedures of later standards are
  ! known, too.
  ! With arguments(any) external procedures of the same file can be called with other arguments than they have.
  ! With mistakes(...) a message says where it is and what the next run has to leave out, see is_repeated in messages.f90.
  ! With calls(recursive) a procedure can call itself without RECURSIVE, also in language(gnu).
  ! With implicit(none) no name has a type of its own, as if each program unit said so.
  ! With names(private) the names of a module are private unless it says public.
  ! With columns(any) lines in fixed form do not end at column 72.
  ! With links(c) external procedures come from libraries of C and gfortran. integers(8), reals(8) and doubles(16) are the kinds
  ! of numbers and logical values whose kind is not given, in all parts
  ! With output(object) each file becomes an object file of its own. In files with modules(elsewhere) the modules are interfaces
  subroutine find_language(first, language)
    integer, intent(in) :: first
    integer, intent(out) :: language
    language = fortran_2023
    if (.not. names_language(first)) return
    language = 0
    if (line_has(first, 'language(2028)')) language = fortran_2028
    if (line_has(first, 'language(2023)')) language = fortran_2023
    if (line_has(first, 'language(2018)')) language = fortran_2018
    if (line_has(first, 'language(2008)')) language = fortran_2008
    if (line_has(first, 'language(2003)')) language = fortran_2003
    if (line_has(first, 'language(1995)')) language = fortran_1995
    if (line_has(first, 'language(1990)')) language = fortran_1990
    if (line_has(first, 'language(1977)')) language = fortran_1977
    if (line_has(first, 'language(1966)')) language = fortran_1966
    if (line_has(first, 'language(1958)')) language = fortran_1958
    if (line_has(first, 'language(1956)')) language = fortran_1956
    if (line_has(first, 'language(lfortran)')) language = lfortran
    if (line_has(first, 'language(gnu)')) then
      language = gnu
      is_extended = .true.
    end if
    if (language == fortran_2018) newest_standard = 2018
    if (language == fortran_2008) newest_standard = 2008
    if (language == fortran_2003) newest_standard = 2003
    if (language == fortran_1995 .or. language == fortran_1990) newest_standard = 1995
    if (line_has(first, 'intrinsics(all)')) newest_standard = 10000
    if (line_has(first, 'mistakes(')) call find_gaps(first)
    if (line_has(first, 'extensions(all)')) accepts_all = .true.
    takes_dollar = accepts_all
    joins_lines = accepts_all
    if (line_has(first, 'boz(any)')) takes_any_boz = .true.
    if (line_has(first, 'arguments(any)')) takes_mismatches = .true.
    if (line_has(first, 'texts(numbers)')) converts_texts = .true.
    if (line_has(first, 'names(private)')) hides_names = .true.
    if (line_has(first, 'calls(recursive)')) allows_recursion = .true.
    if (line_has(first, 'implicit(none)')) needs_types = .true.
    if (line_has(first, 'escapes(backslash)')) has_escapes = .true.
    if (line_has(first, 'formats(old)')) has_old_formats = .true.
    if (line_has(first, 'structures(dec)')) reads_structures = .true.
    if (line_has(first, 'links(c)')) is_linked = .true.
    if (line_has(first, 'output(object)')) makes_objects = .true.
    if (line_has(first, 'output(functions)')) makes_functions = .true.
    if (line_has(first, 'has(avx2)')) runs_on_avx2 = .true.
    if (line_has(first, 'has(fma)')) runs_on_fma = .true.
    if (line_has(first, 'processor(aarch64)')) runs_on_arm64 = .true.
    if (line_has(first, 'system(macos)')) runs_on_macos = .true.
    if (line_has(first, 'threads(one)')) has_one_thread = .true.
    if (line_has(first, 'calls(files)')) keeps_file_calls = .true.
    if (line_has(first, 'loops(one)')) shares_no_loops = .true.
    if (line_has(first, 'lacks(real10)')) lacks_real_10 = .true.
    if (line_has(first, 'sums(ordered)')) keeps_sums = .true.
    if (line_has(first, 'zeros(free)')) lacks_signed_zeros = .true.
    if (line_has(first, 'terms(free)')) has_free_terms = .true.
    if (line_has(first, 'parentheses(free)')) has_free_products = .true.
    if (line_has(first, 'quotients(free)')) has_free_quotients = .true.
    if (line_has(first, 'products(rounded)')) keeps_products = .true.
    if (line_has(first, 'functions(lanes)')) has_wide_functions = .true.
    if (line_has(first, 'functions(exact)')) has_exact_functions = .true.
    if (line_has(first, 'integers(8)')) default_integer = 8
    if (line_has(first, 'reals(8)')) default_real = 8
    if (line_has(first, 'reals(10)')) default_real = 10
    if (line_has(first, 'reals(16)')) default_real = 16
    if (line_has(first, 'doubles(16)')) default_double = 16
    call find_real_kinds(first)
    if (line_has(first, 'overflow(wrap)')) wraps_numbers = .true.
    if (line_has(first, 'shapes(kept)')) keeps_shapes = .true.
    if (line_has(first, 'checks(bounds)')) checks_bounds = .true.
    if (line_has(first, 'checks(do)')) checks_loops = .true.
    if (line_has(first, 'checks(pointer)')) checks_pointers = .true.
    if (line_has(first, 'checks(recursion)')) checks_recursion = .true.
    call find_unset_values(first)
    if (line_has(first, 'elements(')) call find_number(first, 'elements(', most_elements)
    if (language > 0) return
    call read_tokens(source_text)
    call reject(1, 'unknown language in the first line')
  end subroutine find_language

  subroutine find_unset_values(first)
    integer, intent(in) :: first
    if (line_has(first, 'locals(saved)')) keeps_locals = .true.
    if (line_has(first, 'commons(packed)')) packs_commons = .true.
    if (line_has(first, 'bytes(turned)')) turns_bytes = .true.
    if (line_has(first, 'zeros(unsigned)')) has_unsigned_zeros = .true.
    if (line_has(first, 'unset_types(filled)')) fills_types = .true.
    if (line_has(first, 'unset_integers(')) then
      fills_integers = .true.
      call read_number_behind(first, 'unset_integers(', unset_integer)
    end if
    if (line_has(first, 'unset_texts(')) call read_number_behind(first, 'unset_texts(', unset_text)
    if (line_has(first, 'unset_logicals(false)')) unset_logical = 1
    if (line_has(first, 'unset_logicals(true)')) unset_logical = 2
    if (line_has(first, 'unset_reals(zero)')) unset_real = 1
    if (line_has(first, 'unset_reals(inf)')) unset_real = 2
    if (line_has(first, 'unset_reals(-inf)')) unset_real = 3
    if (line_has(first, 'unset_reals(nan)')) unset_real = 4
    if (line_has(first, 'unset_reals(snan)')) unset_real = 5
  end subroutine find_unset_values

  subroutine read_number_behind(first, text, value)
    integer, intent(in) :: first
    character(len=*), intent(in) :: text
    integer, intent(out) :: value
    integer :: i, k
    logical :: is_negative
    value = 0
    i = first
    k = 0
    do while (k < len(text))
      if (source_text%c(i) == text(k + 1:k + 1)) then
        k = k + 1
      else
        k = 0
      end if
      i = i + 1
    end do
    is_negative = source_text%c(i) == '-'
    if (is_negative) i = i + 1
    do while (source_text%c(i) >= '0' .and. source_text%c(i) <= '9')
      value = 10*value + ichar(source_text%c(i)) - ichar('0')
      i = i + 1
    end do
    if (is_negative) value = -value
  end subroutine read_number_behind

  subroutine find_gaps(first)                        ! mistakes(1 200 4 312 ): kind and place of each known one, see fortran_tokens
    integer, intent(in) :: first
    integer :: i, number, kind, digit
    is_repeated = .true.
    i = first + 1
    do while (.not. (source_text%c(i) == '(' .and. source_text%c(i - 1) == 's'))
      i = i + 1
    end do
    number = 0
    kind = 0
    i = i + 1
    do while (source_text%c(i) /= ')')
      digit = ichar(source_text%c(i)) - 48
      if (digit >= 0) then
        number = 10*number + digit
      else if (number > 0) then
        if (kind > 0) call add_gap(kind, number)
        if (kind == 0) then
          kind = number
        else
          kind = 0
        end if
        number = 0
      end if
      i = i + 1
    end do
  end subroutine find_gaps

  subroutine find_real_kinds(first)                  ! what a program calls kind 4 can be kind 8
    integer, intent(in) :: first
    if (line_has(first, 'kind4(8)')) real_of_4 = 8
    if (line_has(first, 'kind4(10)')) real_of_4 = 10
    if (line_has(first, 'kind4(16)')) real_of_4 = 16
    if (line_has(first, 'kind8(4)')) real_of_8 = 4
    if (line_has(first, 'kind8(10)')) real_of_8 = 10
    if (line_has(first, 'kind8(16)')) real_of_8 = 16
    if (real_of_4 /= 4) default_real = real_of_4
    if (real_of_8 /= 8) default_double = real_of_8
  end subroutine find_real_kinds

  function rules_of(first) result(rules)             ! of a file, as add_file needs them
    integer, intent(in) :: first
    integer :: rules
    rules = 0
    if (.not. names_language(first)) return
    if (line_has(first, 'shapes(kept)')) rules = rules + rule_shapes
    if (line_has(first, 'checks(bounds)')) rules = rules + rule_bounds
    if (line_has(first, 'checks(do)')) rules = rules + rule_loops
    if (line_has(first, 'checks(pointer)')) rules = rules + rule_pointers
    if (line_has(first, 'checks(recursion)')) rules = rules + rule_recursion
    if (line_has(first, 'locals(')) rules = rules + rule_locals
    if (line_has(first, 'unset_')) rules = rules + rule_unset
    if (line_has(first, 'kind4(') .or. line_has(first, 'kind8(')) rules = rules + rule_kinds
    if (line_has(first, 'modules(elsewhere)')) rules = rules + rule_elsewhere
  end function rules_of

  function year_of(language) result(year)            ! 9999: more than one standard
    integer, intent(in) :: language
    integer :: year
    year = 9999
    if (language == fortran_2023) year = 2023
    if (language == fortran_2018) year = 2018
    if (language == fortran_2008) year = 2008
    if (language == fortran_2003) year = 2003
    if (language == fortran_1995 .or. language == fortran_1990) year = 1995
  end function year_of

  function names_language(first) result(r)           ! the line that begins there
    integer, intent(in) :: first
    logical :: r
    r = line_has(first, '!$fo')
    if (r) r = line_has(first, 'language(')
  end function names_language

  function is_fixed_form(first, language) result(r)  ! Fortran had nothing else before 1990
    integer, intent(in) :: first, language
    logical :: r
    r = (language >= fortran_1977 .and. language <= fortran_1956) .or. (names_language(first) .and. line_has(first, 'form(fixed)'))
  end function is_fixed_form

  function line_has(first, text) result(r)
    integer, intent(in) :: first
    character(len=*), intent(in) :: text
    logical :: r
    r = end_of(first, text) > 0
  end function line_has

  subroutine find_number(first, text, value)         ! elements(65535)
    integer, intent(in) :: first
    character(len=*), intent(in) :: text
    integer(int64), intent(out) :: value
    integer :: i, digit
    value = 0
    i = end_of(first, text)
    do
      i = i + 1
      digit = index('0123456789', source_text%c(i)) - 1
      if (digit < 0 .or. value > 1000000000000_int64) return
      value = 10*value + digit
    end do
  end subroutine find_number

  function end_of(first, text) result(i)             ! place of its last character in the first line, 0: not there
    integer, intent(in) :: first
    character(len=*), intent(in) :: text
    integer :: i, n
    i = first
    n = 0                                            ! characters of text that fit
    do while (source_text%c(i) /= achar(10))
      if (source_text%c(i) == text(n + 1:n + 1)) then
        n = n + 1
      else
        n = 0
        if (source_text%c(i) == text(1:1)) n = 1
      end if
      if (n == len(text)) return
      i = i + 1
    end do
    i = 0
  end function end_of

end module front_end
