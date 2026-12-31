! Tokens and statements of Fortran in free form (J3/24-007, clause 6). A token is known by its number.
module fortran_tokens
  use buffers, only: buffer, put_text
  use names, only: name_table, enter_name, enter_text
  implicit none
  private
  public :: hint, hints, source_text, token, tokens, statement, statements, spelling, read_tokens, open_tokens, read_part, &
               read_more_tokens, add_name, copy_token, &
            symbol_code, ends_line, skip_continuation, begins_with, reads_openmp, reads_openacc
  public :: source_token, put_token, add_text, begin_statement, remove_tokens, reads_structures, &
            joins_lines, joins_words, takes_any_boz, converts_texts
  public :: statement_of, add_gap, is_gap, gaps, has_lost_names, is_lost, lose_name
  public :: gap_statement, gap_declaration, gap_values, gap_name, gap_checked
  public :: w_omp_directive, w_omp_declaration, w_acc_directive, w_acc_declaration
  public :: k_name, k_integer, k_real, k_text, k_boz, k_symbol, k_dotted, k_format, k_end, k_hollerith

  integer, parameter :: k_name = 1, k_integer = 2, k_real = 3, k_text = 4, k_boz = 5
  integer, parameter :: k_symbol = 6                 ! value = symbol_code
  integer, parameter :: k_dotted = 7                 ! .and., .my_operator.: value = name between the dots
  integer, parameter :: k_format = 8                 ! everything behind the word format
  integer, parameter :: k_end = 9                    ! end of a statement

  integer, parameter :: k_hollerith = 10             ! 5hhello

  type :: source_token
    integer :: kind, value
    integer :: place, length                         ! in the source
    integer :: suffix                                ! name or digits behind _ or in front of a text, 0: none
  end type source_token
  type :: source_statement
    integer :: first                                 ! token
    integer :: label                                 ! its value, 0: none
  end type source_statement

  type(buffer) :: source_text
  type(source_token), allocatable :: token(:)
  type(source_statement), allocatable :: statement(:)
  integer :: tokens, statements
  type(name_table) :: spelling
  logical :: at_start                                ! of a statement
  integer :: label                                   ! in front of the next statement, 0: none
  integer :: w_common, w_format, w_operator, w_stop
  logical :: joins_lines = .false.                    ! a word goes on in the first column of the next line, also without &
  logical :: joins_words = .false.                    ! stop1 is stop 1, as until Fortran 2003
  logical :: converts_texts = .false.                ! 'abcd' can become a number as 4habcd does
  logical :: takes_any_boz = .false.                 ! 'ff'z is z'ff', and such a constant can stand where a number can

  ! Lines such as !$omp parallel are statements, if this is wished. They begin with a word of their own
  logical :: reads_openmp = .false., reads_openacc = .false.
  ! -fdec-structure: a.b is a%b, unless b is an operator
  logical :: reads_structures = .false.
  integer, parameter :: operator_limit = 200
  integer :: own_operator(operator_limit), own_operators = 0
  character(len=5) :: sentinel = ' '                 ! of the directive that is being read, blank: none
  integer :: constructors = 0                        ! that are open in this directive
  logical :: is_joined = .false.                     ! the text goes on at once behind it, in the middle of a word
  integer :: w_omp_directive, w_omp_declaration, w_acc_directive, w_acc_declaration
  integer, parameter :: hint_limit = 20000
  integer :: hint(hint_limit), hints = 0             ! places behind !gcc$ and the like
  integer, parameter :: pair_limit = 40
  integer :: w_module, w_interface, w_procedure
  integer :: pair(pair_limit), first_word(pair_limit), second_word(pair_limit), pairs        ! enddo is end do
  integer :: start_pairs                             ! the first ones are such only at the beginning of a statement

  ! What an earlier run has rejected, so that this one finds the next mistake. A statement is known by the place of its first token
  integer, parameter :: gap_statement = 1            ! the statement is left out
  integer, parameter :: gap_declaration = 2          ! too, and names that are not declared are no mistake any more
  integer, parameter :: gap_values = 3               ! the statement begins a construct: its expressions have no known type
  integer, parameter :: gap_name = 4                 ! the place is that of a name that counts as declared
  integer, parameter :: gap_checked = 5              ! a mistake that disturbs nothing else is known at this place
  integer, parameter :: gap_limit = 200
  integer :: gap_kind(gap_limit), gap_place(gap_limit)
  integer :: gaps = 0
  logical :: has_lost_names = .false.                ! a declaration was left out
  integer :: lost(gap_limit)                         ! the names in it
  integer :: losses = 0                              ! more than gap_limit: any name can be lost

  logical, public :: takes_dollar = .false.          ! as the first letter of a name

contains

  subroutine add_gap(kind, place)
    integer, intent(in) :: kind, place
    if (gaps == gap_limit) return
    gaps = gaps + 1
    gap_kind(gaps) = kind
    gap_place(gaps) = place
    if (kind == gap_declaration) has_lost_names = .true.
  end subroutine add_gap

  function is_gap(kind, place) result(answer)
    integer, intent(in) :: kind, place
    logical :: answer
    integer :: i
    answer = .false.
    do i = 1, gaps
      if (gap_kind(i) == kind .and. gap_place(i) == place) answer = .true.
    end do
  end function is_gap

  subroutine lose_names(first)                       ! of the last statement
    integer, intent(in) :: first
    integer :: i, w_use
    call enter_text(spelling, 'use', w_use)
    if (token(first)%value == w_use) losses = gap_limit + 1
    do i = first, tokens
      if (token(i)%kind == k_name) call lose_name(token(i)%value)
    end do
  end subroutine lose_names

  subroutine lose_name(name)
    integer, intent(in) :: name
    losses = min(losses + 1, gap_limit + 1)
    if (losses <= gap_limit) lost(losses) = name
  end subroutine lose_name

  function is_lost(name) result(answer)
    integer, intent(in) :: name
    logical :: answer
    integer :: i
    answer = losses > gap_limit
    do i = 1, min(losses, gap_limit)
      if (lost(i) == name) answer = .true.
    end do
  end function is_lost

  function statement_of(t) result(low)               ! statement with this token
    integer, intent(in) :: t
    integer :: low, high, middle
    low = 1
    high = statements
    do while (low < high)
      middle = (low + high + 1)/2
      if (statement(middle)%first <= t) then
        low = middle
      else
        high = middle - 1
      end if
    end do
  end function statement_of

  function symbol_code(a, b) result(r)
    character(len=1), intent(in) :: a, b             ! b = ' ' for one character
    integer :: r
    r = ichar(a) + 256*ichar(b)
  end function symbol_code

  subroutine add_token(kind, value, place, length)
    integer, intent(in) :: kind, value, place, length
    type(source_token), allocatable :: larger(:)
    integer :: i
    if (tokens == size(token)) then
      allocate (larger(2*tokens))
      do i = 1, tokens
        larger(i) = token(i)
      end do
      call move_alloc(larger, token)
    end if
    tokens = tokens + 1
    token(tokens)%kind = kind
    token(tokens)%value = value
    token(tokens)%place = place
    token(tokens)%length = length
    token(tokens)%suffix = 0
    if (at_start) call add_statement()
  end subroutine add_token

  subroutine add_name(name, t, new)                  ! a token with another name than t, at the same place
    integer, intent(in) :: name, t
    integer, intent(out) :: new
    at_start = .false.
    call add_token(k_name, name, token(t)%place, token(t)%length)
    new = tokens
  end subroutine add_name

  subroutine copy_token(t)                           ! behind all others
    integer, intent(in) :: t
    at_start = .false.
    call add_token((token(t)%kind), (token(t)%value), (token(t)%place), (token(t)%length))
    token(tokens)%suffix = token(t)%suffix
  end subroutine copy_token

  subroutine add_text(text, new)                     ! a token with a text that does not stand in the source, in quotes
    character(len=*), intent(in) :: text
    integer, intent(out) :: new
    integer :: place
    place = source_text%length + 1
    call put_text(source_text, text)
    at_start = .false.
    call add_token(k_text, 0, place, len(text))
    new = tokens
  end subroutine add_text

  subroutine put_token(t)                            ! behind all others
    type(source_token), intent(in) :: t
    call add_token(t%kind, t%value, t%place, t%length)
    token(tokens)%suffix = t%suffix
  end subroutine put_token

  subroutine begin_statement(number)                 ! with the next token
    integer, intent(in) :: number                    ! its label
    label = number
    at_start = .true.
  end subroutine begin_statement

  subroutine remove_tokens(last, last_statement)     ! behind these
    integer, intent(in) :: last, last_statement
    tokens = last
    statements = last_statement
  end subroutine remove_tokens

  subroutine add_statement()
    type(source_statement), allocatable :: larger(:)
    integer :: i
    if (statements == size(statement)) then
      allocate (larger(2*statements))
      do i = 1, statements
        larger(i) = statement(i)
      end do
      call move_alloc(larger, statement)
    end if
    statements = statements + 1
    statement(statements)%first = tokens
    statement(statements)%label = label
    label = 0
    at_start = .false.
  end subroutine add_statement

  subroutine end_statement(place)
    integer, intent(in) :: place
    integer :: first
    if (.not. at_start) call add_token(k_end, 0, place, 0)
    at_start = .true.
    sentinel = ' '
    constructors = 0
    if (gaps == 0 .or. statements == 0) return
    first = statement(statements)%first
    if (is_gap(gap_declaration, token(first)%place)) then
      call lose_names(first)
    else if (.not. is_gap(gap_statement, token(first)%place)) then
      return
    end if
    tokens = first - 1
    statements = statements - 1
  end subroutine end_statement

  ! Words that may be written together (table 6.2)
  subroutine enter_pairs()
    pairs = 0
    call enter_text(spelling, 'module', w_module)
    call enter_text(spelling, 'interface', w_interface)
    call enter_text(spelling, 'procedure', w_procedure)
    call enter_pair('else', 'if')
    call enter_pair('end', 'associate')
    call enter_pair('end', 'block')
    call enter_pair('end', 'critical')
    call enter_pair('end', 'do')
    call enter_pair('end', 'enum')
    call enter_pair('end', 'forall')
    call enter_pair('end', 'function')
    call enter_pair('end', 'if')
    call enter_pair('end', 'interface')
    call enter_pair('end', 'module')
    call enter_pair('end', 'procedure')
    call enter_pair('end', 'program')
    call enter_pair('end', 'select')
    call enter_pair('end', 'submodule')
    call enter_pair('end', 'subroutine')
    call enter_pair('end', 'team')
    call enter_pair('end', 'type')
    call enter_pair('end', 'where')
    start_pairs = pairs
    call enter_pair('block', 'data')
    call enter_pair('double', 'precision')
    call enter_pair('double', 'complex')
    call enter_pair('go', 'to')
    call enter_pair('select', 'case')
    call enter_pair('select', 'rank')
    call enter_pair('select', 'type')
    call enter_text(spelling, 'omp$directive', w_omp_directive)
    call enter_text(spelling, 'omp$declaration', w_omp_declaration)
    call enter_text(spelling, 'acc$directive', w_acc_directive)
    call enter_text(spelling, 'acc$declaration', w_acc_declaration)
    call enter_text(spelling, 'common', w_common)
    call enter_text(spelling, 'format', w_format)
    call enter_text(spelling, 'stop', w_stop)
  end subroutine enter_pairs

  subroutine enter_pair(first, second)
    character(len=*), intent(in) :: first, second
    integer :: ignored
    character(len=1) :: both(30)
    integer :: i
    pairs = pairs + 1
    call enter_text(spelling, first, first_word(pairs))
    call enter_text(spelling, second, second_word(pairs))
    do i = 1, len(first)
      both(i) = first(i:i)
    end do
    do i = 1, len(second)
      both(len(first) + i) = second(i:i)
    end do
    call enter_name(spelling, both(1:len(first) + len(second)), ignored)
    pair(pairs) = ignored
  end subroutine enter_pair

  subroutine separate_words(source, behind)          ! of the last token
    type(buffer), intent(in) :: source
    integer, intent(in) :: behind
    integer :: p, i, length
    p = 0
    do i = 1, pairs
      if (pair(i) == token(tokens)%value) p = i
    end do
    if (p == 0) return
    if (statement(statements)%first /= tokens) then
      if (p <= start_pairs) return
      if (p == start_pairs + 1) then                 ! blockdata is a name, but not in: end blockdata
        if (token(tokens - 1)%value /= first_word(2)) return
      end if
    end if
    i = behind
    do while (source%c(i) == ' ')
      i = i + 1
    end do
    if (source%c(i) == '&') call skip_continuation(source, i)
    do while (source%c(i) == ' ')
      i = i + 1
    end do
    if (source%c(i) == '%' .or. (source%c(i) == ':' .and. source%c(i + 1) /= ':')) return   ! a variable or construct with this name
    if (source%c(i) == '=' .and. source%c(i + 1) /= '=') return
    if (p >= start_pairs + 4 .and. .not. is_letter(source%c(i)) .and. .not. is_digit(source%c(i)) .and. source%c(i) /= '(') return
    length = spelling%first(first_word(p) + 1) - spelling%first(first_word(p))
    i = token(tokens)%length
    token(tokens)%value = first_word(p)
    token(tokens)%length = length
    call add_token(k_name, second_word(p), token(tokens)%place + length, i - length)
  end subroutine separate_words

  subroutine read_tokens(source)                     ! the source ends with a line end
    type(buffer), intent(inout) :: source
    call open_tokens(source)
    call read_part(source, 1, source%length)
  end subroutine read_tokens

  subroutine open_tokens(source)
    type(buffer), intent(in) :: source
    call enter_pairs()
    if (reads_structures) call enter_operators()
    if (allocated(token)) deallocate (token, statement)        ! a program can read one source after the other
    allocate (token(source%length/4 + 100), statement(source%length/20 + 100))
    tokens = 0
    hints = 0
    statements = 0
  end subroutine open_tokens

  subroutine read_part(source, first, last)          ! its tokens stand behind those of the parts in front of it
    type(buffer), intent(inout) :: source
    integer, intent(in) :: first, last               ! places. The last one is a line end
    integer :: i, n
    at_start = .true.
    label = 0
    i = first
    call read_until(source, i, last)
    call end_statement(i)
    call add_token(k_end, 0, i, 0)                   ! an empty statement stands at the end
    if (gaps == 0) return
    do n = tokens + 1, size(token)                   ! what was left out
      token(n)%kind = k_end
      token(n)%place = i
    end do
  end subroutine read_part

  subroutine read_more_tokens(source, first, last)   ! what stands in a comment, as statements behind those of the program
    type(buffer), intent(inout) :: source
    integer, intent(in) :: first, last               ! places. The last one is a line end
    integer :: i
    i = first
    call read_until(source, i, last)
  end subroutine read_more_tokens

  subroutine read_until(source, i, last)
    type(buffer), intent(inout) :: source
    integer, intent(inout) :: i
    integer, intent(in) :: last
    integer :: first
    character(len=1) :: c
    do while (i <= last)
      c = source%c(i)
      if (c == ' ' .or. c == achar(9) .or. c == achar(12) .or. c == achar(13)) then       ! 12: a new page of old listings
        i = i + 1
      else if (is_letter(c)) then
        call read_name(source, i)
      else if (is_digit(c)) then
        if (at_start .and. label == 0) then
          first = i
          do while (is_digit(source%c(i)))
            label = mod(10*label, 1000000) + ichar(source%c(i)) - ichar('0')
            i = i + 1
          end do
          if (i > first + 5) call add_token(k_symbol, 0, first, i - first)   ! no label has so many digits
          cycle
        end if
        call read_number(source, i)
      else if (c == ';' .and. sentinel /= ' ') then  ! between the allocators of uses_allocators
        call read_symbol(source, i)
      else if (c == achar(10) .or. c == ';') then
        if (at_start .and. label > 0) call add_token(k_symbol, 0, i, 0)        ! a label alone, not allowed
        call end_statement(i)
        i = i + 1
      else
        select case (c)
        case ('!')
          if (at_start .and. (reads_openmp .or. reads_openacc)) call begin_directive(source, i)
          if (source%c(i) == '!') then
            if (at_start) call note_hint(source, i)
            call skip_line(source, i)
          end if
        case ('''', '"')
          call read_text(source, i)
          if (takes_any_boz) call note_letter_behind(source, i)
        case ('&')
          call skip_continuation(source, i)
          if (tokens > 0) call join_word(source, i)
        case ('#')
          if (at_start) then
            call skip_line(source, i)
          else
            call read_symbol(source, i)
          end if
        case default
          if (at_start .and. ichar(c) == 239 .and. ichar(source%c(i + 1)) == 187) then
            i = i + 3                                ! mark of UTF-8 at the start of a file
          else
            call read_symbol(source, i)
          end if
        end select
      end if
    end do
  end subroutine read_until

  subroutine note_hint(source, i)                    ! !gcc$, !dir$ and !dec$ can say something about arguments
    type(buffer), intent(in) :: source
    integer, intent(in) :: i
    if (i + 4 > source%length) return
    if (source%c(i + 4) /= '$') return
    if (hints == size(hint)) return
    hints = hints + 1
    hint(hints) = i + 5
  end subroutine note_hint

  subroutine begin_directive(source, i)              ! i: behind !$omp if one stands there
    type(buffer), intent(in) :: source
    integer, intent(inout) :: i
    integer :: word
    word = 0
    if (reads_openmp) then
      if (begins_with(source, i, '!$omp')) then
        word = w_omp_directive
        if (is_declaration(source, i + 5)) word = w_omp_declaration
        sentinel = '!$omp'
      end if
    end if
    if (reads_openacc) then
      if (begins_with(source, i, '!$acc')) then
        word = w_acc_directive
        if (is_declaration(source, i + 5)) word = w_acc_declaration
        sentinel = '!$acc'
      end if
    end if
    if (word == 0) return
    call add_token(k_name, word, i, 5)
    i = i + 5
    do while (source%c(i) == ' ' .or. source%c(i) == achar(9))
      i = i + 1
    end do
  end subroutine begin_directive

  function begins_with(source, start, word) result(answer)       ! in any case of the letters, and no letter follows
    type(buffer), intent(in) :: source
    integer, intent(in) :: start
    character(len=*), intent(in) :: word             ! small letters
    logical :: answer
    integer :: i, byte
    character(len=1) :: c
    answer = .false.
    if (start + len(word) > source%length) return
    do i = 1, len(word)
      byte = ichar(source%c(start + i - 1))
      if (byte >= ichar('A') .and. byte <= ichar('Z')) byte = byte + ichar('a') - ichar('A')
      if (byte /= ichar(word(i:i))) return
    end do
    c = source%c(start + len(word))
    answer = c == ' ' .or. c == achar(9) .or. c == '&' .or. c == achar(10) .or. c == achar(13) .or. c == '('
  end function begins_with

  ! Directives that can stand among declarations. The others are statements
  function is_declaration(source, start) result(answer)
    type(buffer), intent(in) :: source
    integer, intent(in) :: start
    logical :: answer
    integer :: i
    i = start
    do while (source%c(i) == ' ' .or. source%c(i) == achar(9))
      i = i + 1
    end do
    answer = begins_with(source, i, 'declare') .or. begins_with(source, i, 'threadprivate') .or. &
             begins_with(source, i, 'requires') .or. begins_with(source, i, 'routine') .or. &
             begins_with(source, i, 'groupprivate') .or. begins_with(source, i, 'assumes')
    if (answer) return
    if (begins_with(source, i, 'begin') .or. begins_with(source, i, 'end')) then
      do while (source%c(i) /= ' ' .and. source%c(i) /= achar(10))
        i = i + 1
      end do
      do while (source%c(i) == ' ')
        i = i + 1
      end do
      answer = begins_with(source, i, 'declare') .or. begins_with(source, i, 'assumes')
    end if
  end function is_declaration

  subroutine skip_line(source, i)                    ! i = place of the line end
    type(buffer), intent(in) :: source
    integer, intent(inout) :: i
    do while (source%c(i) /= achar(10))
      i = i + 1
    end do
  end subroutine skip_line

  subroutine skip_continuation(source, i)            ! from & to the text of the next line that is not empty or a comment
    type(buffer), intent(in) :: source
    integer, intent(inout) :: i
    logical :: goes_on
    integer :: first
    is_joined = .false.
    goes_on = .false.
    first = i
    call skip_line(source, i)
    do while (i <= source%length)
      if (source%c(i) == '!' .and. sentinel /= ' ') then
        is_joined = begins_joined(source, i)         ! !$ompprivate behind first&
        goes_on = is_joined .or. begins_with(source, i, sentinel)
        if (goes_on) then                            ! the next line of the directive
          i = i + 5
          do while (source%c(i) == ' ' .or. source%c(i) == achar(9))
            i = i + 1
          end do
          exit
        end if
      end if
      if (source%c(i) == '!') call skip_line(source, i)
      if (source%c(i) == '#' .and. source%c(max(i - 1, 1)) == achar(10)) call skip_line(source, i)
      if (source%c(i) /= ' ' .and. source%c(i) /= achar(9) .and. source%c(i) /= achar(10) .and. source%c(i) /= achar(13)) exit
      i = i + 1
    end do
    if (sentinel /= ' ' .and. .not. goes_on) call add_token(k_symbol, 0, first, 1)           ! the next line is none of the directive
    if (i <= source%length) then
      if (joins_lines .and. sentinel == ' ') is_joined = source%c(max(i - 1, 1)) == achar(10)        ! as flang does
      if (source%c(i) == '&') i = i + 1
    end if
  end subroutine skip_continuation

  function begins_joined(source, i) result(answer)   ! the sentinel in small letters, and a letter follows at once
    type(buffer), intent(in) :: source
    integer, intent(in) :: i
    logical :: answer
    integer :: k
    answer = .false.
    if (i + 5 > source%length) return
    do k = 1, 5
      if (source%c(i + k - 1) /= sentinel(k:k)) return
    end do
    answer = is_letter(source%c(i + 5))
  end function begins_joined

  ! A word can go on behind the & of the next line. Its first part is copied there and read again
  subroutine join_word(source, i)
    type(buffer), intent(inout) :: source
    integer, intent(inout) :: i
    integer :: n, first, length
    if (i > source%length) return
    if (.not. (is_letter(source%c(i)) .or. is_digit(source%c(i)))) return
    if (source%c(i - 1) /= '&' .and. .not. is_joined) return
    first = token(tokens)%place
    length = token(tokens)%length
    if (token(tokens)%kind /= k_name .and. token(tokens)%kind /= k_integer .and. token(tokens)%kind /= k_real) return
    if (token(tokens)%kind /= k_name .and. source%c(first + length) == '_') length = word_end(source, first + length) - first
    if (source%c(first + length) /= '&') return
    do n = length, 1, -1                             ! the places can overlap
      source%c(i - length + n - 1) = source%c(first + n - 1)
    end do
    if (statement(statements)%first == tokens) then
      label = statement(statements)%label
      statements = statements - 1
      at_start = .true.
    end if
    tokens = tokens - 1
    i = i - length
    if (tokens == 0) return
    if (token(tokens)%value /= w_omp_directive .or. token(tokens)%kind /= k_name) return
    if (is_declaration(source, i)) token(tokens)%value = w_omp_declaration       ! threadpri&, and vate in the next line
  end subroutine join_word

  ! .and. and the like can go on in the next line, too: all of it is copied in front of its last point
  subroutine join_operator(source, i)
    type(buffer), intent(inout) :: source
    integer, intent(inout) :: i
    character(len=1) :: word(100)
    integer :: n, k, letters
    logical :: goes_on
    n = i + 1
    letters = 0
    goes_on = .false.
    do while (letters < 100)
      if (is_letter(source%c(n))) then
        letters = letters + 1
        word(letters) = source%c(n)
        n = n + 1
      else if (source%c(n) == '&') then
        goes_on = .true.
        call skip_continuation(source, n)
        if (n > source%length) return
      else
        exit
      end if
    end do
    if (.not. goes_on .or. letters == 0 .or. source%c(n) /= '.') return
    do k = 1, letters
      source%c(n - letters + k - 1) = word(k)
    end do
    i = n - letters - 1
    source%c(i) = '.'
  end subroutine join_operator

  function is_letter(c) result(r)
    character(len=1), intent(in) :: c
    logical :: r
    r = (c >= 'a' .and. c <= 'z') .or. (c >= 'A' .and. c <= 'Z') .or. c == '_' .or. c == '$' .and. takes_dollar
  end function is_letter

  function is_digit(c) result(r)
    character(len=1), intent(in) :: c
    logical :: r
    r = c >= '0' .and. c <= '9'
  end function is_digit

  function word_end(source, i) result(r)             ! behind the letters and digits
    type(buffer), intent(in) :: source
    integer, intent(in) :: i
    integer :: r
    r = i
    do while (is_letter(source%c(r)) .or. is_digit(source%c(r)) .or. source%c(r) == '$')
      r = r + 1
    end do
  end function word_end

  subroutine enter_word(source, first, behind, n)    ! in lower case
    type(buffer), intent(in) :: source
    integer, intent(in) :: first, behind
    integer, intent(out) :: n
    character(len=1) :: word(256)
    integer :: i, length
    length = min(behind - first, 256)
    do i = 1, length
      word(i) = source%c(first + i - 1)
      if (word(i) >= 'A' .and. word(i) <= 'Z') word(i) = achar(ichar(word(i)) + 32)
    end do
    call enter_name(spelling, word(1:length), n)
  end subroutine enter_word

  subroutine read_name(source, i)
    type(buffer), intent(in) :: source
    integer, intent(inout) :: i
    integer :: behind, n, kind, length
    character(len=1) :: next
    behind = word_end(source, i)
    next = source%c(behind)
    if (next == '''' .or. next == '"') then
      if (behind - i == 1 .and. index('bozxBOZX', source%c(i)) > 0) then
        kind = tokens + 1
        n = i
        i = behind
        call read_text(source, i)
        token(kind)%kind = k_boz
        token(kind)%value = ichar(source%c(n))
        return
      else if (source%c(behind - 1) == '_') then     ! kind of a text
        call enter_word(source, i, behind - 1, n)
        kind = tokens + 1
        i = behind
        call read_text(source, i)
        token(kind)%suffix = n
        return
      end if
    end if
    call enter_word(source, i, behind, n)
    if (joins_words .and. tokens > 0) then
      length = joined_length(source, i, behind)
      if (length > 0) then
        call enter_word(source, i, i + length, n)
        behind = i + length
      end if
    end if
    call add_token(k_name, n, i, behind - i)
    i = behind
    if (n == w_format) then
      if (statement(statements)%first == tokens) call read_format(source, i)
    else if (behind - token(tokens)%place > 3) then
      call separate_words(source, behind)
    end if
  end subroutine read_name

  subroutine note_letter_behind(source, i)           ! 'ff'z
    type(buffer), intent(in) :: source
    integer, intent(inout) :: i
    if (index('bozxBOZX', source%c(i)) == 0 .or. token(tokens)%kind /= k_text) return
    if (word_end(source, i) /= i + 1) return
    token(tokens)%kind = k_boz
    token(tokens)%value = ichar(source%c(i))
    token(tokens)%length = token(tokens)%length + 1
    i = i + 1
  end subroutine note_letter_behind

  function joined_length(source, i, behind) result(length)       ! of the keyword that begins a word, as in goto10. 0: none
    type(buffer), intent(in) :: source
    integer, intent(in) :: i, behind
    integer :: length, k
    length = 0
    k = behind
    if (.not. at_start) then                         ! if (...) goto10
      if ((token(tokens)%value /= symbol_code(')', ' ') .or. token(tokens)%kind /= k_symbol) .and. &
          .not. (token(tokens)%value == w_module .and. token(tokens)%kind == k_name)) return
      k = statement(statements)%first
      if (k == tokens .and. token(k)%value == w_module .and. follows_interface()) &
        call note_joined(source, i, behind, 'procedure', length)
      if (length > 0) then                           ! module procedurep
        k = behind
        do while (source%c(k) == ' ')
          k = k + 1
        end do
        if (source%c(k) /= '!' .and. source%c(k) /= achar(10) .and. source%c(k) /= achar(13)) length = 0
        return
      end if
      if (token(k)%value /= first_word(1) .and. token(k)%value /= second_word(1)) return
      k = behind
      call note_joined(source, i, behind, 'then', length)
    else
      call note_joined(source, i, behind, 'else', length)
      call note_joined(source, i, behind, 'external', length)
      call note_joined(source, i, behind, 'intrinsic', length)
      call note_joined(source, i, behind, 'module', length)
      call note_joined(source, i, behind, 'optional', length)
      call note_joined(source, i, behind, 'procedure', length)
      call note_joined(source, i, behind, 'save', length)
      call note_joined(source, i, behind, 'target', length)
      if (length == 0) then
        call note_joined(source, i, behind, 'allocatable', length)
        call note_joined(source, i, behind, 'dimension', length)
        if (length > 0 .and. source%c(k) == '(') k = index_behind_brackets(source, k)
      end if
    end if
    call note_joined(source, i, behind, 'stop', length)
    if (length == 0) then
      call note_joined(source, i, behind, 'goto', length)
      call note_joined(source, i, behind, 'rewind', length)
      if (length > 0) then
        if (.not. is_digit(source%c(i + length))) length = 0
      end if
    end if
    do while (source%c(k) == ' ')
      k = k + 1
    end do
    if (source%c(k) /= ';' .and. source%c(k) /= '!' .and. source%c(k) /= achar(10) .and. source%c(k) /= achar(13)) length = 0
  end function joined_length

  function follows_interface() result(answer)        ! the statement before is interface or module procedure
    logical :: answer
    integer :: t
    answer = .false.
    if (statements < 2) return
    t = statement(statements - 1)%first
    if (token(t)%kind /= k_name) return
    answer = token(t)%value == w_interface .or. token(t)%value == w_module .and. token(t + 1)%value == w_procedure
  end function follows_interface

  subroutine note_joined(source, i, behind, word, length)        ! the word at i begins with this one
    type(buffer), intent(in) :: source
    integer, intent(in) :: i, behind
    character(len=*), intent(in) :: word
    integer, intent(inout) :: length
    integer :: k, code
    if (behind <= i + len(word)) return
    do k = 1, len(word)
      code = ichar(source%c(i + k - 1))
      if (code >= 65 .and. code <= 90) code = code + 32
      if (code /= ichar(word(k:k))) return
    end do
    length = len(word)
  end subroutine note_joined

  function index_behind_brackets(source, i) result(k)            ! i: the ( of a list in one line
    type(buffer), intent(in) :: source
    integer, intent(in) :: i
    integer :: k, depth
    k = i
    depth = 0
    do while (source%c(k) /= achar(10))
      if (source%c(k) == '(') depth = depth + 1
      if (source%c(k) == ')') depth = depth - 1
      k = k + 1
      if (depth == 0) return
    end do
  end function index_behind_brackets

  subroutine read_format(source, i)                  ! a format is not made of tokens: 1pe10.3, 3habc
    type(buffer), intent(in) :: source
    integer, intent(inout) :: i
    integer :: n, start, depth, behind
    character(len=1) :: quote
    start = i
    do while (source%c(start) == ' ' .or. source%c(start) == achar(9))
      start = start + 1
    end do
    if (source%c(start) /= '(') return
    n = start
    depth = 0
    quote = ' '
    do while (n < source%length)
      if (source%c(n) == '&' .and. (quote == ' ' .or. ends_line(source, n + 1))) call skip_continuation(source, n)
      if (quote /= ' ') then
        if (source%c(n) == quote) quote = ' '
        if (source%c(n) == achar(10)) return
      else if (source%c(n) == '''' .or. source%c(n) == '"') then
        quote = source%c(n)
      else if (is_digit(source%c(n))) then
        call find_hollerith_end(source, n, behind)
        if (behind == 0) call skip_digits(source, n)
        n = max(n, behind) - 1
      else if (source%c(n) == '(') then
        depth = depth + 1
      else if (source%c(n) == ')') then
        depth = depth - 1
        if (depth == 0) exit
      else if (source%c(n) == achar(10)) then
        return
      end if
      n = n + 1
    end do
    depth = n + 1                                    ! nothing may follow, otherwise format is a variable
    do while (source%c(depth) == ' ' .or. source%c(depth) == achar(9))
      depth = depth + 1
    end do
    if (source%c(depth) /= '!' .and. source%c(depth) /= ';' .and. source%c(depth) /= achar(10) .and. &
        source%c(depth) /= achar(13)) return
    call add_token(k_format, 0, start, n + 1 - start)
    i = n + 1
  end subroutine read_format

  subroutine read_number(source, i)
    type(buffer), intent(inout) :: source
    integer, intent(inout) :: i
    integer :: start, kind, next, n, behind
    start = i
    kind = k_integer
    call skip_digits(source, i)
    if (index('hH', source%c(i)) > 0) then
      call find_hollerith_end(source, start, n)
      if (n > 0) then
        call add_token(k_hollerith, 0, start, n - start)
        i = n
        return
      end if
    end if
    behind = i
    if (source%c(i) == '.') call join_operator(source, behind)
    if (behind > i) then                             ! 1.a&, and nd. in the next line
      n = 0
      do next = start, min(i - 1, start + 8)
        n = 10*n + ichar(source%c(next)) - ichar('0')
      end do
      call add_token(k_integer, n, start, i - start)
      i = behind
      return
    end if
    if (source%c(i) == '.' .and. .not. operator_follows(source, i)) then
      kind = k_real
      i = i + 1
      call skip_digits(source, i)
    end if
    if (index('eEdDqQ', source%c(i)) > 0) then
      next = i + 1
      if (source%c(next) == '+' .or. source%c(next) == '-') next = next + 1
      if (is_digit(source%c(next))) then
        kind = k_real
        i = next
        call skip_digits(source, i)
      else if (reads_structures .and. word_end(source, i) == i + 1) then      ! 8e is 8e0 for DEC
        kind = k_real
        i = i + 1
      end if
    end if
    n = 0
    if (kind == k_integer .and. i - start <= 9) then
      do next = start, i - 1
        n = 10*n + ichar(source%c(next)) - ichar('0')
      end do
    end if
    if (kind == k_integer .and. ior(ichar(source%c(i)), 32) == ichar('u')) then     ! 1u, 1u_8, language gnu
      if (source%c(i + 1) == '_' .or. word_end(source, i) == i + 1) i = i + 1
    end if
    call add_token(kind, n, start, i - start)         ! the value of short integers, also used for labels
    if (source%c(i) == '_') then
      if (source%c(i + 1) == '''' .or. source%c(i + 1) == '"') then        ! 1_'text'
        call enter_word(source, start, i, n)
        tokens = tokens - 1
        i = i + 1
        next = tokens + 1
        if (statement(statements)%first == next) statements = statements - 1
        call read_text(source, i)
        token(next)%suffix = n
        return
      end if
      next = word_end(source, i)
      call enter_word(source, i + 1, next, n)
      token(tokens)%suffix = n
      i = next
    end if
  end subroutine read_number

  ! nH and the n characters behind it, which can be blanks, quotes and brackets. behind = 0: something else, or the line is too short
  subroutine find_hollerith_end(source, first, behind)
    type(buffer), intent(in) :: source
    integer, intent(in) :: first
    integer, intent(out) :: behind
    integer :: i, n
    behind = 0
    n = 0
    i = first
    do while (is_digit(source%c(i)) .and. n < 1000)
      n = 10*n + ichar(source%c(i)) - ichar('0')
      i = i + 1
    end do
    if (n == 0 .or. index('hH', source%c(i)) == 0 .or. i + n >= source%length) return
    behind = i + n + 1
    do i = first, behind - 1
      if (source%c(i) == achar(10)) behind = 0
    end do
  end subroutine find_hollerith_end

  subroutine skip_digits(source, i)
    type(buffer), intent(in) :: source
    integer, intent(inout) :: i
    do while (is_digit(source%c(i)))
      i = i + 1
    end do
  end subroutine skip_digits

  function operator_follows(source, i) result(r)     ! 1.eq.2 is no real number, 1.e2 and 1.d0 are
    type(buffer), intent(in) :: source
    integer, intent(in) :: i
    logical :: r
    integer :: n
    n = i + 1
    do while (is_letter(source%c(n)))
      n = n + 1
    end do
    r = n > i + 1 .and. source%c(n) == '.'
  end function operator_follows

  subroutine read_text(source, i)
    type(buffer), intent(in) :: source
    integer, intent(inout) :: i
    integer :: start, behind
    character(len=1) :: quote
    start = i
    quote = source%c(i)
    i = i + 1
    do while (i <= source%length)
      if (source%c(i) == quote) then
        i = i + 1
        if (source%c(i) == quote) then
          i = i + 1
          cycle
        end if
        behind = i                                   ! 'it' and & here, &'s' in the next line: a quote in the text
        if (source%c(i) /= '&') exit
        if (.not. ends_line(source, i + 1)) exit
        call skip_continuation(source, i)
        if (source%c(i) == quote .and. source%c(max(i - 1, 1)) == '&') then
          i = i + 1
          cycle
        end if
        i = behind
        exit
      else if (source%c(i) == '&') then
        if (ends_line(source, i + 1)) then
          call skip_continuation(source, i)
          i = i - 1
        end if
      else if (source%c(i) == achar(10)) then
        call add_token(k_symbol, 0, start, i - start) ! a text without end
        return
      end if
      i = i + 1
    end do
    call add_token(k_text, 0, start, i - start)
  end subroutine read_text

  function ends_line(source, i) result(r)            ! nothing but blanks from here
    type(buffer), intent(in) :: source
    integer, intent(in) :: i
    logical :: r
    integer :: n
    n = i
    do while (source%c(n) == ' ' .or. source%c(n) == achar(13))
      n = n + 1
    end do
    r = source%c(n) == achar(10)
  end function ends_line

  !> The point at i stands between an object and its component: directly behind a name or an array element
  function selects(source, i, behind) result(answer)
    type(buffer), intent(in) :: source
    integer, intent(in) :: i, behind                 ! behind: behind the word
    logical :: answer
    integer :: word, n
    answer = .false.
    if (.not. reads_structures .or. at_start .or. tokens == 0) return
    answer = token(tokens)%place + token(tokens)%length == i
    if (answer .and. token(tokens)%kind /= k_name) &
      answer = token(tokens)%kind == k_symbol .and. token(tokens)%value == symbol_code(')', ' ')
    if (.not. answer .or. source%c(behind) /= '.') return
    call enter_word(source, i + 1, behind, word)
    do n = 1, own_operators
      if (own_operator(n) == word) answer = .false.
    end do
  end function selects

  !> The operators that a.b.c can have: those of the language, and own ones once their interface has been read
  subroutine note_operator()                         ! the last token
    integer :: i
    if (tokens < 3) return
    if (token(tokens - 1)%kind /= k_symbol .or. token(tokens - 2)%kind /= k_name) return
    if (token(tokens - 1)%value /= symbol_code('(', ' ') .or. token(tokens - 2)%value /= w_operator) return
    do i = 1, own_operators
      if (own_operator(i) == token(tokens)%value) return
    end do
    if (own_operators == operator_limit) return
    own_operators = own_operators + 1
    own_operator(own_operators) = token(tokens)%value
  end subroutine note_operator

  subroutine enter_operators()
    character(len=5), parameter :: words(14) = ['eq   ', 'ne   ', 'lt   ', 'le   ', 'gt   ', 'ge   ', 'and  ', 'or   ', 'not  ', &
                                                'xor  ', 'eqv  ', 'neqv ', 'true ', 'false']
    integer, parameter :: letters(14) = [2, 2, 2, 2, 2, 2, 3, 2, 3, 3, 3, 4, 4, 5]
    integer :: i
    call enter_text(spelling, 'operator', w_operator)
    do i = 1, 14
      call enter_text(spelling, words(i)(1:letters(i)), own_operator(i))
    end do
    own_operators = 14
  end subroutine enter_operators

  subroutine read_symbol(source, i)
    type(buffer), intent(inout) :: source
    integer, intent(inout) :: i
    character(len=1) :: a, b
    integer :: n, length, code
    a = source%c(i)
    b = source%c(i + 1)
    length = 1
    if (sentinel /= ' ' .and. a == '(' .and. b == '/') then      ! copyin (/block/) or if (all(a == (/1, 2/)))
      if (names_block(source, i + 2)) b = ' '
      if (b == '/') constructors = constructors + 1
    else if (sentinel /= ' ' .and. a == '/' .and. b == ')') then
      if (constructors == 0) b = ' '
      if (b == ')') constructors = constructors - 1
    end if
    if (a == '.') then
      if (is_digit(b)) then
        call read_fraction(source, i)
        return
      end if
      call join_operator(source, i)
      n = i + 1
      do while (is_letter(source%c(n)))
        n = n + 1
      end do
      if (n > i + 1) then
        if (selects(source, i, word_end(source, i + 1))) then
          call add_token(k_symbol, symbol_code('%', ' '), i, 1)
          i = i + 1
          return
        end if
      end if
      if (n > i + 1 .and. source%c(n) == '.') then
        call enter_word(source, i + 1, n, code)
        call add_token(k_dotted, code, i, n + 1 - i)
        if (reads_structures) call note_operator()
        i = n + 1
        if (source%c(i) == '_') then                 ! .true._kind
          n = word_end(source, i)
          call enter_word(source, i + 1, n, code)
          token(tokens)%suffix = code
          i = n
        end if
        return
      end if
    end if
    select case (a)
    case ('*', '/', '=', ':')
      if (a == b) length = 2
      if ((a == '=' .and. b == '>') .or. (a == '/' .and. b == '=') .or. (a == ':' .and. b == '=')) length = 2
      if (a == '/' .and. b == ')') then
        if (.not. (token(tokens)%kind == k_symbol .and. token(tokens)%value == symbol_code('(', ' '))) length = 2
      end if
    case ('.')
      if (b == '.') length = 2
    case ('<', '>')
      if (b == '=') length = 2
    case ('(')
      if (b == '/' .and. .not. closes(source, i + 2)) length = 2
    end select
    code = symbol_code(a, ' ')
    if (length == 2) code = symbol_code(a, b)
    if (code == symbol_code('/', '/') .and. .not. at_start) then
      if (token(statement(statements)%first)%value == w_common) then       ! two slashes around a missing name
        code = symbol_code('/', ' ')
        length = 1
      end if
    end if
    if (a == '{' .or. a == '}') code = symbol_code(a, a)       ! the single ones stand for [ and ] in the rules
    if (a == '[' .or. (a == '(' .and. length == 2)) code = symbol_code('{', ' ')
    if (a == ']' .or. (a == '/' .and. b == ')' .and. length == 2)) code = symbol_code('}', ' ')
    call add_token(k_symbol, code, i, length)
    i = i + length
  end subroutine read_symbol

  function names_block(source, i) result(answer)     ! i: behind (/
    type(buffer), intent(in) :: source
    integer, intent(in) :: i
    logical :: answer
    integer :: k
    k = i
    do while (source%c(k) == ' ')
      k = k + 1
    end do
    answer = is_letter(source%c(k)) .or. source%c(k) == '&'
    if (.not. answer) return
    k = word_end(source, k)
    do while (source%c(k) == ' ')
      k = k + 1
    end do
    answer = source%c(k) == '/' .or. source%c(k) == '&'
  end function names_block

  function closes(source, i) result(r)               ! operator (/), (/=) and (//)
    type(buffer), intent(in) :: source
    integer, intent(in) :: i
    logical :: r
    r = source%c(i) == ')' .or. ((source%c(i) == '=' .or. source%c(i) == '/') .and. source%c(i + 1) == ')')
  end function closes

  subroutine read_fraction(source, i)                ! .5
    type(buffer), intent(inout) :: source
    integer, intent(inout) :: i
    integer :: start
    start = i
    i = i + 1
    call read_number(source, i)
    token(tokens)%kind = k_real
    token(tokens)%length = token(tokens)%length + token(tokens)%place - start
    token(tokens)%place = start
  end subroutine read_fraction

end module fortran_tokens
