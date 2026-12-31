! Fixed form becomes free form before anything is read: columns 1 to 5 have the label, a character in column 6 continues the statement and
! blanks mean nothing, so DO10I=1,5 becomes DO 10 I=1,5. A statement stays on its first line. For messages find_move tells from which
! line a part of it came.
module fixed_form
  use buffers, only: buffer, open_buffer, put_byte_to, put_text
  implicit none
  private
  public :: make_free_form, has_long_lines, keeps_openmp, keeps_openacc, notes_moves, find_move, forget_moves, shift_moves

  type(buffer) :: free                               ! the result
  integer :: free_line
  type(buffer) :: s                                  ! the statement without blanks
  logical, allocatable :: in_text(:)                 ! characters of s that belong to a text
  type(buffer) :: label
  integer :: first_line                              ! of the statement
  character(len=1) :: quote                          ! of the text that is being read, ' ': none
  logical :: just_ended                              ! a text, and the same quote as the next character belongs to it
  integer :: hollerith                               ! characters that still belong to a text such as 5HHELLO
  type(buffer) :: marks                              ! lines such as # 12 "file" behind the start of the statement
  integer :: mark_count
  integer, allocatable :: mark_line(:)               ! their lines in the source
  integer :: word_place                              ! in s, behind the words that were recognised
  logical :: keeps_openmp = .false., keeps_openacc = .false.     ! lines such as C$OMP PARALLEL become !$omp PARALLEL
  logical :: has_long_lines = .false.                ! no end at column 72
  type(buffer) :: directive                          ! such a statement, with its next lines
  integer :: directive_line
  ! The lines with which statements go on
  logical :: notes_moves = .false.                   ! only for the main source
  integer, parameter :: move_limit = 20000
  integer :: moves = 0, written_moves = 0            ! those that stand in the result already
  integer :: shifted_moves = 0                       ! those of the parts before
  integer :: move_in_s(move_limit)                   ! first character in the statement
  integer :: move_place(move_limit)                  ! and in the result, 0: none
  integer :: move_by(move_limit)                     ! lines behind the first one of the statement

contains

  subroutine make_free_form(source)
    type(buffer), intent(inout) :: source
    integer :: at, line, lines, i, behind, hint
    lines = 0
    do i = 1, source%length
      if (source%c(i) == achar(10)) lines = lines + 1
    end do
    call open_buffer(free, 2*source%length + 1000)
    call open_buffer(s, 1000)
    call open_buffer(label, 100)
    call open_buffer(marks, 1000)
    call open_buffer(directive, 1000)
    mark_count = 0
    if (allocated(mark_line)) deallocate (mark_line)
    allocate (mark_line(lines + 1))
    if (allocated(in_text)) deallocate (in_text)
    allocate (in_text(source%length + 80*lines))     ! texts are filled up to column 72
    free_line = 1
    call begin_statement(1)
    at = 1
    line = 1
    do while (at <= source%length)
      if (ichar(source%c(at)) == 239 .and. source%length > at + 3) then
        if (ichar(source%c(at + 1)) == 187) at = at + 3        ! mark of UTF-8 at the start of a file
      end if
      behind = at
      do while (source%c(behind) /= achar(10))
        behind = behind + 1
      end do
      if (source%c(at) == '#') then
        call keep_mark(source, at, behind, line)
      else if (is_directive(source, at)) then
        call read_directive(source, at, behind, line)
      else if (is_later_hint(source, at, behind)) then
        hint = first_character(source, at)
        call read_directive(source, hint, behind, line)
      else if (.not. is_comment(source, at, behind)) then
        call read_line(source, at, behind, line)
      end if
      at = behind + 1
      line = line + 1
    end do
    call end_statement()
    call put_byte_to(free, 10)
    call put_byte_to(free, 10)
    source%length = 0
    do i = 1, free%length
      call put_byte_to(source, ichar(free%c(i)))
    end do
  end subroutine make_free_form

  ! ------ Lines

  function is_comment(source, first, behind) result(r)
    type(buffer), intent(in) :: source
    integer, intent(in) :: first, behind
    logical :: r
    integer :: i
    r = .true.
    if (index('Cc*!', source%c(first)) > 0) return
    i = first_character(source, first)
    if (i >= behind) return
    r = source%c(i) == '!' .and. i - first /= 5
  end function is_comment

  function first_character(source, first) result(i)  ! that is not blank
    type(buffer), intent(in) :: source
    integer, intent(in) :: first
    integer :: i
    i = first
    do while (is_blank(source%c(i)))
      i = i + 1
    end do
  end function first_character

  function is_later_hint(source, first, behind) result(r)        ! !DIR$ ignore_tkr behind column 1, or what follows a hint with &
    type(buffer), intent(in) :: source
    integer, intent(in) :: first, behind
    logical :: r
    integer :: i
    r = .false.
    i = first_character(source, first)
    if (i + 5 >= behind .or. i - first == 5) return
    if (source%c(i) /= '!' .or. source%c(i + 4) /= '$') return
    r = goes_on()
    if (.not. r) r = is_hint(source, i)
  end function is_later_hint

  function goes_on() result(r)                       ! the hint ends with &
    logical :: r
    integer :: i
    r = .false.
    i = directive%length
    do while (i > 0)
      if (directive%c(i) /= ' ') then
        r = directive%c(i) == '&'
        return
      end if
      i = i - 1
    end do
  end function goes_on

  function is_directive(source, first) result(r)     ! C$OMP, !$OMP or *$OMP in the first columns
    type(buffer), intent(in) :: source
    integer, intent(in) :: first
    logical :: r
    character(len=1) :: c
    integer :: i, k, fits
    r = .false.
    if (index('Cc*!', source%c(first)) == 0) return
    r = is_hint(source, first)
    if (r .or. .not. keeps_openmp .and. .not. keeps_openacc) return
    if (source%c(first + 1) /= '$') return
    do k = 0, 1
      fits = 0
      do i = 1, 3
        c = source%c(first + 1 + i)
        if (k == 0 .and. (index('OMP', c) == i .or. index('omp', c) == i)) fits = fits + 1
        if (k == 1 .and. (index('ACC', c) == min(i, 2) .or. index('acc', c) == min(i, 2))) fits = fits + 1
      end do
      if (fits == 3 .and. k == 0) r = keeps_openmp
      if (fits == 3 .and. k == 1) r = keeps_openacc
    end do
  end function is_directive

  function is_hint(source, first) result(r)          ! cGCC$ attributes and cDIR$ ignore_tkr, or a next line with & in column 6
    type(buffer), intent(in) :: source
    integer, intent(in) :: first
    logical :: r
    integer :: i
    r = .false.
    do i = first, first + 6
      if (source%c(i) == achar(10)) return
    end do
    if (source%c(first + 4) /= '$') return
    if (source%c(first + 5) == '&') then
      r = directive%length > 0
      return
    end if
    i = first + 5
    do while (is_blank(source%c(i)))
      i = i + 1
    end do
    r = index('AaIi', source%c(i)) > 0 .and. index('TtGg', source%c(i + 1)) > 0
  end function is_hint

  subroutine read_directive(source, first, behind, line)
    type(buffer), intent(in) :: source
    integer, intent(in) :: first, behind, line
    integer :: i
    character(len=1) :: column
    logical :: is_start
    column = ' '
    if (first + 5 < behind) column = source%c(first + 5)
    if ((is_blank(column) .or. column == '0') .and. .not. goes_on()) then
      call end_statement()
      directive_line = line
      call put_text(directive, '!')
      call put_byte_to(directive, ichar(source%c(first + 1)))
      call put_byte_to(directive, ichar(source%c(first + 2)))
      call put_byte_to(directive, ichar(source%c(first + 3)))
      call put_byte_to(directive, ichar(source%c(first + 4)))
    end if
    if (.not. breaks_word() .or. index('omOM', source%c(first + 2)) == 0) call put_text(directive, ' ')
    is_start = .true.
    do i = first + 6, min(behind - 1, first + 71)
      if (source%c(i) == '!') return
      if (is_start .and. is_blank(source%c(i))) cycle
      is_start = .false.
      call put_byte_to(directive, ichar(source%c(i)))
    end do
  end subroutine read_directive

  function small(c) result(r)                        ! the number of the small letter
    character(len=1), intent(in) :: c
    integer :: r
    r = ichar(c)
    if (c >= 'A' .and. c <= 'Z') r = r + 32
  end function small

  function is_word_of(list, first, last) result(r)   ! list: words, a blank behind each. first, last: in the directive
    character(len=*), intent(in) :: list
    integer, intent(in) :: first, last
    logical :: r
    integer :: start, k, i, place
    logical :: fits
    r = .false.
    start = 1
    do k = 1, len(list)
      if (list(k:k) /= ' ') cycle
      if (k - start == last - first + 1) then
        fits = .true.
        do i = 0, k - start - 1
          place = start + i
          if (small(directive%c(first + i)) /= ichar(list(place:place))) fits = .false.
        end do
        if (fits) r = .true.
      end if
      start = k + 1
    end do
  end function is_word_of

  !> Whether the directive ends within a word, as THREAD with PRIVATE in the next line. PARALLEL and NOWAIT are complete
  function breaks_word() result(r)
    logical :: r
    integer :: i, first, last
    r = .false.
    last = directive%length
    do while (last > 5)                              ! behind !$omp
      if (.not. is_blank(directive%c(last))) exit
      last = last - 1
    end do
    first = last + 1
    do while (first > 6)
      if (is_blank(directive%c(first - 1))) exit
      if (index('()=:,*+-/%.&', directive%c(first - 1)) > 0) exit
      first = first - 1
    end do
    if (first > last) return
    do i = 6, first - 1                              ! only the name of the directive
      if (index('(,', directive%c(i)) > 0) return
    end do
    r = .true.
    if (is_word_of('parallel do end sections section single master masked critical atomic ordered workshare task ', &
      first, last)) r = .false.
    if (is_word_of('taskgroup taskloop taskwait taskyield simd target teams distribute loop scope data update enter ', &
      first, last)) r = .false.
    if (is_word_of('exit declare allocate allocators dispatch interop metadirective begin assume assumes requires ', &
      first, last)) r = .false.
    if (is_word_of('scan depobj error nothing cancel cancellation point tile unroll barrier flush threadprivate ', &
      first, last)) r = .false.
    if (is_word_of('reduction mapper variant nowait untied mergeable nogroup threads read write capture compare ', &
      first, last)) r = .false.
  end function breaks_word

  function is_blank(c) result(r)
    character(len=1), intent(in) :: c
    logical :: r
    r = c == ' ' .or. c == achar(9) .or. c == achar(12) .or. c == achar(13)
  end function is_blank

  function is_digit(c) result(r)
    character(len=1), intent(in) :: c
    logical :: r
    r = c >= '0' .and. c <= '9'
  end function is_digit

  subroutine read_line(source, first, behind, line)
    type(buffer), intent(in) :: source
    integer, intent(in) :: first, behind, line
    integer :: i, column, last
    logical :: is_continued
    column = 1
    i = first
    do while (i < behind .and. column < 6)           ! a tab ends the columns of the label
      if (source%c(i) == achar(9)) exit
      i = i + 1
      column = column + 1
    end do
    is_continued = .false.
    if (source%c(i) == achar(9)) then
      is_continued = source%c(i + 1) >= '1' .and. source%c(i + 1) <= '9'
      i = i + 1
      if (is_continued) i = i + 1
      last = behind - 1
      if (.not. has_long_lines) last = min(i + 65, last)         ! the tab reaches column 7
      column = 7
    else if (i < behind) then
      is_continued = source%c(i) /= ' ' .and. source%c(i) /= '0'
      i = i + 1
      last = behind - 1
      if (.not. has_long_lines) last = min(first + 71, last)
      column = 7
    else
      last = behind - 1
    end if
    if (.not. is_continued) then
      call end_statement()
      call begin_statement(line)
    else if (directive%length > 0 .and. s%length == 0) then      ! a hint for arguments can go on so
      call put_text(directive, ' ')
      do while (i <= last)
        call put_byte_to(directive, ichar(source%c(i)))
        i = i + 1
      end do
      return
    else
      if (s%length == 0 .and. label%length == 0) then          ! the first line of a program can be one
        call end_statement()
        call begin_statement(line)
      end if
      if (has_label(source, first)) call put_text(label, '? ')
    end if
    if (.not. is_continued) call read_label(source, first, min(first + 4, behind - 1))
    if (is_continued .and. notes_moves .and. moves < move_limit) then
      moves = moves + 1
      move_in_s(moves) = s%length + 1
      move_place(moves) = 0
      move_by(moves) = line - first_line
    end if
    call read_columns(source, i, last, line)
    if (column + last - i + 1 <= 72 .and. .not. has_long_lines) call fill_text(72 - (column + last - i))
  end subroutine read_line

  function has_label(source, first) result(r)        ! in front of a tab or in the first five columns
    type(buffer), intent(in) :: source
    integer, intent(in) :: first
    logical :: r
    integer :: i
    r = .false.
    do i = first, first + 4
      if (source%c(i) == achar(9)) return
      if (source%c(i) /= ' ') r = .true.
    end do
  end function has_label

  subroutine read_label(source, first, last)
    type(buffer), intent(in) :: source
    integer, intent(in) :: first, last
    integer :: i
    do i = first, last
      if (source%c(i) == achar(9)) return
      if (is_blank(source%c(i))) cycle
      if (is_digit(source%c(i))) then
        call put_byte_to(label, ichar(source%c(i)))
      else
        call put_text(label, '? ')                   ! no label: the parser rejects it here
        return
      end if
    end do
  end subroutine read_label

  subroutine read_columns(source, first, last, line)
    type(buffer), intent(in) :: source
    integer, intent(in) :: first, last, line
    integer :: i
    character(len=1) :: c
    do i = first, last
      c = source%c(i)
      if (c == achar(13)) return
      if (hollerith > 0) then
        call add(c, .true.)
        hollerith = hollerith - 1
      else if (quote /= ' ') then
        call add(c, .true.)
        just_ended = c == quote
        if (just_ended) quote = ' '
      else if (c == '!') then
        just_ended = .false.
        return
      else if (c == ';') then
        call end_statement()
        call begin_statement(line)
      else if (c == '''' .or. c == '"') then
        quote = c
        if (s%length > 0 .and. .not. just_ended) then
          if (s%c(s%length) == c .and. in_text(s%length)) call add(' ', .false.)        ! two texts: 'a' 'b'
        end if
        call add(c, .true.)
      else if (is_blank(c)) then
        just_ended = .false.
      else
        if (c == 'H' .or. c == 'h') call begin_hollerith()
        call add(c, .false.)
      end if
    end do
  end subroutine read_columns

  subroutine fill_text(count)
    integer, intent(in) :: count
    integer :: i
    just_ended = just_ended .and. count == 0
    do i = 1, count
      if (quote == ' ' .and. hollerith == 0) return
      call add(' ', .true.)
      if (hollerith > 0) hollerith = hollerith - 1
    end do
  end subroutine fill_text

  subroutine add(c, is_text)
    character(len=1), intent(in) :: c
    logical, intent(in) :: is_text
    call put_byte_to(s, ichar(c))
    in_text(s%length) = is_text
  end subroutine add

  ! The H behind a number begins a text, unless the number is part of a name or a length: REAL*8 H
  subroutine begin_hollerith()
    integer :: i, first
    logical :: is_format
    first = s%length + 1
    do while (first > 1)
      if (.not. is_digit(s%c(first - 1)) .or. in_text(first - 1)) exit
      first = first - 1
    end do
    if (first > s%length .or. first < 2 .or. s%length - first > 5) return
    is_format = begins(1, 'FORMAT') .and. first > 7
    if (.not. (is_format .or. index('(,/=', s%c(first - 1)) > 0 .or. (s%c(first - 1) == '*' .and. begins(1, 'DATA')))) return
    hollerith = 0
    do i = first, s%length
      hollerith = 10*hollerith + ichar(s%c(i)) - ichar('0')
    end do
  end subroutine begin_hollerith

  ! ------ Statements

  subroutine begin_statement(line)
    integer, intent(in) :: line
    s%length = 0
    label%length = 0
    first_line = line
    quote = ' '
    just_ended = .false.
    hollerith = 0
  end subroutine begin_statement

  subroutine end_statement()
    integer :: i
    if (s%length > 0 .or. label%length > 0) call write_whole_statement()
    s%length = 0
    label%length = 0
    if (directive%length > 0) then
      call go_to_line(directive_line)
      do i = 1, directive%length
        call put_byte_to(free, ichar(directive%c(i)))
      end do
      directive%length = 0
    end if
    call write_marks()
  end subroutine end_statement

  ! The preprocessor can put a mark between the lines of one statement
  subroutine keep_mark(source, first, behind, line)
    type(buffer), intent(in) :: source
    integer, intent(in) :: first, behind, line
    integer :: i
    mark_count = mark_count + 1
    mark_line(mark_count) = line
    do i = first, behind
      call put_byte_to(marks, ichar(source%c(i)))
    end do
  end subroutine keep_mark

  subroutine write_marks()
    integer :: i, k
    i = 1
    do k = 1, mark_count
      call go_to_line(mark_line(k))
      do while (marks%c(i) /= achar(10))
        call put_byte_to(free, ichar(marks%c(i)))
        i = i + 1
      end do
      i = i + 1
    end do
    marks%length = 0
    mark_count = 0
  end subroutine write_marks

  subroutine go_to_line(line)
    integer, intent(in) :: line
    do while (free_line < line)
      call put_byte_to(free, 10)
      free_line = free_line + 1
    end do
  end subroutine go_to_line

  subroutine write_whole_statement()
    integer :: i
    if (first_line == free_line .and. free%length > 0) call put_text(free, ';')
    call go_to_line(first_line)
    do i = 1, label%length
      call put_byte_to(free, ichar(label%c(i)))
    end do
    call put_text(free, ' ')
    call put_byte_to(s, 10)                          ! may be looked at behind the end
    in_text(s%length) = .false.
    s%length = s%length - 1
    call write_statement(1)
    if (notes_moves) written_moves = moves           ! what has not been written stays without a place
  end subroutine write_whole_statement

  subroutine write_part(first, last)
    integer, intent(in) :: first, last
    integer :: i
    do i = first, last
      if (written_moves < moves .and. notes_moves) call note_move(i)
      call put_byte_to(free, ichar(s%c(i)))
    end do
  end subroutine write_part

  subroutine forget_moves()                          ! before a source is read
    moves = 0
    written_moves = 0
    shifted_moves = 0
  end subroutine forget_moves

  subroutine shift_moves(by)                         ! the result stands behind so many characters
    integer, intent(in) :: by
    do while (shifted_moves < moves)
      shifted_moves = shifted_moves + 1
      if (move_place(shifted_moves) > 0) move_place(shifted_moves) = move_place(shifted_moves) + by
    end do
  end subroutine shift_moves

  subroutine note_move(i)                            ! i: the next character of s
    integer, intent(in) :: i
    do while (written_moves < moves)
      if (move_in_s(written_moves + 1) > i) return
      written_moves = written_moves + 1
      move_place(written_moves) = free%length + 1
    end do
  end subroutine note_move

  ! The character at this place of a line that begins at start came from a line behind it. first: the first character from there
  subroutine find_move(place, start, by, first)
    integer, intent(in) :: place, start
    integer, intent(out) :: by, first
    integer :: k
    by = 0
    first = start
    do k = 1, moves
      if (move_place(k) <= place .and. move_place(k) >= start .and. move_place(k) > 0) then
        by = move_by(k)
        first = move_place(k)
      end if
    end do
  end subroutine find_move

  function lower(c) result(r)                        ! code of the letter in lower case
    character(len=1), intent(in) :: c
    integer :: r
    r = ichar(c)
    if (c >= 'A' .and. c <= 'Z') r = r + 32
  end function lower

  function begins(first, words) result(r)            ! whether s has these words there, without their blanks
    integer, intent(in) :: first
    character(len=*), intent(in) :: words
    logical :: r
    r = behind_words(first, words) > 0
  end function begins

  function behind_words(first, words) result(at)     ! 0 if s has not these words there
    integer, intent(in) :: first
    character(len=*), intent(in) :: words
    integer :: at
    integer :: i
    at = first
    do i = 1, len(words)
      if (words(i:i) == ' ') cycle
      if (at > s%length) then
        at = 0
        return
      end if
      if (in_text(at) .or. lower(s%c(at)) /= lower(words(i:i))) then
        at = 0
        return
      end if
      at = at + 1
    end do
  end function behind_words

  function closing(first) result(at)                 ! place of the ) for the ( at first, 0: none
    integer, intent(in) :: first
    integer :: at
    integer :: depth
    depth = 0
    at = first
    do while (at <= s%length)
      if (.not. in_text(at)) then
        if (s%c(at) == '(') depth = depth + 1
        if (s%c(at) == ')') depth = depth - 1
        if (depth == 0) return
      end if
      at = at + 1
    end do
    at = 0
  end function closing

  function is_assignment(first) result(r)            ! a = outside of brackets, and no comma or :: there
    integer, intent(in) :: first
    logical :: r
    integer :: i, depth
    r = .false.
    depth = 0
    i = first
    do while (i <= s%length)
      if (.not. in_text(i)) then
        if (s%c(i) == '(') depth = depth + 1
        if (s%c(i) == ')') depth = depth - 1
        if (depth == 0 .and. s%c(i) == '=') r = .true.
        if (depth == 0 .and. (s%c(i) == ',' .or. (s%c(i) == ':' .and. s%c(i + 1) == ':'))) then
          r = .false.
          return
        end if
      end if
      i = i + 1
    end do
  end function is_assignment

  function is_part_of_name(c) result(r)
    character(len=1), intent(in) :: c
    logical :: r
    r = is_digit(c) .or. c == '_' .or. (lower(c) >= ichar('a') .and. lower(c) <= ichar('z'))
  end function is_part_of_name

  function name_end(first) result(at)                ! behind the letters and digits
    integer, intent(in) :: first
    integer :: at
    at = first
    do while (at <= s%length)
      if (in_text(at) .or. .not. is_part_of_name(s%c(at))) return
      at = at + 1
    end do
  end function name_end

  function digits_end(first) result(at)
    integer, intent(in) :: first
    integer :: at
    at = first
    do while (at <= s%length)
      if (.not. is_digit(s%c(at))) return
      at = at + 1
    end do
  end function digits_end

  recursive subroutine write_statement(first)
    integer, intent(in) :: first
    integer :: at
    at = name_end(first)
    if (at > first .and. at + 1 < s%length) then     ! OUTER: DO
      if (s%c(at) == ':' .and. s%c(at + 1) /= ':') then
        call write_part(first, at)
        call write_statement(at + 1)
        return
      end if
    end if
    at = behind_words(first, 'IF(')
    if (at > 0) then
      at = closing(at - 1)
      if (at > 0 .and. at < s%length) then
        if (s%c(at + 1) /= '=') then
          call write_condition(first, at)
          return
        end if
      end if
    end if
    if (is_assignment(first)) then
      call write_part(first, s%length)
      return
    end if
    at = behind_words(first, 'ELSEIF(')
    if (at > 0) at = closing(at - 1)
    if (at > 0) then
      call put_text(free, 'ELSE ')
      call write_condition(first + 4, at)
      return
    end if
    call write_words(first)
    if (word_place == 0) then
      call write_part(first, s%length)
    else if (begins(first, 'DO') .and. .not. begins(first, 'DOUBLE')) then
      at = digits_end(word_place)
      call write_part(word_place, at - 1)
      call put_text(free, ' ')
      call write_part(at, s%length)
    else if (begins(first, 'ASSIGN')) then
      at = digits_end(word_place)
      call write_part(word_place, at - 1)
      call put_text(free, ' ')
      if (begins(at, 'TO')) then
        call put_text(free, 'TO ')
        at = at + 2
      end if
      call write_part(at, s%length)
    else if (begins(first, 'RECURSIVE') .or. begins(first, 'PURE') .or. begins(first, 'ELEMENTAL')) then
      at = word_place                                ! which write_statement changes
      call write_statement(at)
    else if (is_type(first)) then
      call write_behind_type(word_place)
    else
      call write_part(word_place, s%length)
    end if
  end subroutine write_statement

  recursive subroutine write_condition(first, last)  ! IF (...) and its statement, its labels or THEN
    integer, intent(in) :: first, last
    integer :: at
    at = behind_words(first, 'IF(SENSELIGHT')
    if (at == 0) at = behind_words(first, 'IF(SENSESWITCH')
    if (at > 0 .and. name_end(max(at, 1)) == last .and. is_digit(s%c(last + 1))) then
      call write_part(first, first + 2)
      call write_words(first + 3)
      call write_part(word_place, last)
    else
      call write_part(first, last)
    end if
    call put_text(free, ' ')
    at = behind_words(last + 1, 'THEN')
    if (is_digit(s%c(last + 1)) .or. at == s%length + 1) then
      call write_part(last + 1, s%length)
    else if (at > 0 .and. name_end(max(at, 1)) == s%length + 1) then
      call write_part(last + 1, at - 1)
      call put_text(free, ' ')                       ! the name of the construct
      call write_part(at, s%length)
    else
      call write_statement(last + 1)
    end if
  end subroutine write_condition

  function is_type(first) result(r)
    integer, intent(in) :: first
    logical :: r
    r = begins(first, 'INTEGER') .or. begins(first, 'REAL') .or. begins(first, 'DOUBLEPRECISION') .or. begins(first, 'COMPLEX') &
        .or. begins(first, 'DOUBLECOMPLEX') .or. begins(first, 'LOGICAL') .or. begins(first, 'CHARACTER') &
        .or. begins(first, 'TYPE(') .or. begins(first, 'CLASS(') .or. begins(first, 'BYTE')
  end function is_type

  function is_function(first) result(r)              ! FUNCTION F(X), and not the variable FUNCTIONX(3)
    integer, intent(in) :: first
    logical :: r
    integer :: at
    r = .false.
    at = behind_words(first, 'FUNCTION')
    if (at == 0) return
    if (is_digit(s%c(at))) return
    at = name_end(at)
    if (s%c(at) == '*') at = digits_end(at + 1)
    if (s%c(at) == '(') r = .not. is_digit(s%c(at + 1))
  end function is_function

  subroutine write_behind_type(first)                ! *8 X, (KIND=4) X, FUNCTION F(X)
    integer, intent(in) :: first
    integer :: at, start
    logical :: is_known                              ! that it is a function: FUNCTION FUNCTIONX(N)
    at = first
    if (s%c(at) == '*') then
      at = max(at + 1, digits_end(at + 1))
      call write_part(first, at - 1)
    end if
    start = at
    if (s%c(at) == '(') at = closing(at) + 1
    call write_part(start, at - 1)
    call put_text(free, ' ')
    if (is_function(at) .or. begins(at, 'RECURSIVE') .or. begins(at, 'PURE') .or. begins(at, 'ELEMENTAL')) then
      is_known = is_function(at)
      call write_words(at)
      at = word_place
      if (is_function(at) .and. .not. is_known) then
        call write_words(at)
        at = word_place
      end if
    end if
    call write_part(at, s%length)
  end subroutine write_behind_type

  ! ------ The words that statements begin with. The first match counts, so BLOCK DATA stands in front of BLOCK

  subroutine try(first, words)
    integer, intent(in) :: first
    character(len=*), intent(in) :: words
    integer :: at
    if (word_place > 0) return
    at = behind_words(first, words)
    if (at == 0) return
    word_place = at
    call put_text(free, words)
    call put_text(free, ' ')
  end subroutine try

  subroutine write_words(first)                      ! sets word_place, 0: none of them
    integer, intent(in) :: first
    word_place = 0
    call try(first, 'ABSTRACT INTERFACE')
    call try(first, 'ALLOCATABLE')
    call try(first, 'ALLOCATE')
    call try(first, 'ASSIGN')
    call try(first, 'ASSOCIATE')
    call try(first, 'ASYNCHRONOUS')
    call try(first, 'BACKSPACE')
    call try(first, 'BLOCK DATA')
    call try(first, 'BLOCK')
    call try(first, 'BYTE')
    call try(first, 'CALL')
    call try(first, 'CASE DEFAULT')
    call try(first, 'CASE')
    call try(first, 'CHARACTER')
    call try(first, 'CHANGE TEAM')
    call try(first, 'CLASS DEFAULT')
    call try(first, 'CLASS')
    call try(first, 'CLOSE')
    call try(first, 'CODIMENSION')
    call try(first, 'COMMON')
    call try(first, 'COMPLEX')
    call try(first, 'CONTAINS')
    call try(first, 'CONTIGUOUS')
    call try(first, 'CONTINUE')
    call try(first, 'CRITICAL')
    call try(first, 'CYCLE')
    call try(first, 'DATA')
    call try(first, 'DEALLOCATE')
    call try(first, 'DIMENSION')
    call try(first, 'DOUBLE COMPLEX')
    call try(first, 'DOUBLE PRECISION')
    call try(first, 'DO WHILE')
    call try(first, 'DO CONCURRENT')
    call try(first, 'DO')
    call try(first, 'ELEMENTAL')
    call try(first, 'ELSE WHERE')
    call try(first, 'ELSE')
    call write_end_words(first)
    call try(first, 'ENTRY')
    call try(first, 'ENUMERATOR')
    call try(first, 'ENUM')
    call try(first, 'EQUIVALENCE')
    call try(first, 'ERROR STOP')
    call try(first, 'EVENT POST')
    call try(first, 'EVENT WAIT')
    call try(first, 'EXIT')
    call try(first, 'EXTERNAL')
    call try(first, 'FLUSH')
    call try(first, 'FORALL')
    call try(first, 'FORMAT')
    call try(first, 'FREQUENCY')
    call try(first, 'FORM TEAM')
    if (is_function(first)) call try(first, 'FUNCTION')
    call try(first, 'GO TO')
    call try(first, 'GENERIC')
    call try(first, 'IF ACCUMULATOR OVERFLOW')
    call try(first, 'IF QUOTIENT OVERFLOW')
    call try(first, 'IF DIVIDE CHECK')
    call try(first, 'IMPLICIT NONE')
    call try(first, 'IMPLICIT')
    call try(first, 'IMPORT')
    call try(first, 'INCLUDE')
    call try(first, 'INQUIRE')
    call try(first, 'INTEGER')
    call try(first, 'INTENT')
    call try(first, 'INTERFACE')
    call try(first, 'INTRINSIC')
    call try(first, 'LOCK')
    call try(first, 'LOGICAL')
    call try(first, 'MODULE PROCEDURE')
    call try(first, 'MODULE')
    call try(first, 'NAMELIST')
    call try(first, 'NULLIFY')
    call try(first, 'OPEN')
    call try(first, 'OPTIONAL')
    call try(first, 'PARAMETER')
    call try(first, 'PAUSE')
    call try(first, 'POINTER')
    call try(first, 'PRINT')
    call try(first, 'PRIVATE')
    call try(first, 'PROCEDURE')
    call try(first, 'PROGRAM')
    call try(first, 'PROTECTED')
    call try(first, 'PUBLIC')
    call try(first, 'PUNCH')
    call try(first, 'PURE')
    call try(first, 'RANK DEFAULT')
    call try(first, 'RANK')
    call try(first, 'READ INPUT TAPE')
    call try(first, 'READ TAPE')
    call try(first, 'READ DRUM')
    call try(first, 'READ')
    call try(first, 'REAL')
    call try(first, 'RECURSIVE')
    call try(first, 'RETURN')
    call try(first, 'REWIND')
    call try(first, 'SAVE')
    call try(first, 'SELECT CASE')
    call try(first, 'SELECT RANK')
    call try(first, 'SELECT TYPE')
    call try(first, 'SENSE LIGHT')
    call try(first, 'SENSE SWITCH')
    call try(first, 'SEQUENCE')
    call try(first, 'STOP')
    call try(first, 'SUBMODULE')
    call try(first, 'SUBROUTINE')
    call try(first, 'SYNC ALL')
    call try(first, 'SYNC IMAGES')
    call try(first, 'SYNC MEMORY')
    call try(first, 'TARGET')
    call try(first, 'TYPE IS')
    call try(first, 'TYPE')
    call try(first, 'UNLOCK')
    call try(first, 'USE')
    call try(first, 'VALUE')
    call try(first, 'VOLATILE')
    call try(first, 'WAIT')
    call try(first, 'WHERE')
    call try(first, 'WRITE OUTPUT TAPE')
    call try(first, 'WRITE TAPE')
    call try(first, 'WRITE DRUM')
    call try(first, 'WRITE')
  end subroutine write_words

  subroutine write_end_words(first)
    integer, intent(in) :: first
    call try(first, 'END ASSOCIATE')
    call try(first, 'END BLOCK DATA')
    call try(first, 'END BLOCK')
    call try(first, 'END DO')
    call try(first, 'END ENUM')
    call try(first, 'END FILE')
    call try(first, 'END CRITICAL')
    call try(first, 'END FORALL')
    call try(first, 'END FUNCTION')
    call try(first, 'END IF')
    call try(first, 'END INTERFACE')
    call try(first, 'END MODULE')
    call try(first, 'END PROCEDURE')
    call try(first, 'END PROGRAM')
    call try(first, 'END SELECT')
    call try(first, 'END SUBMODULE')
    call try(first, 'END SUBROUTINE')
    call try(first, 'END TEAM')
    call try(first, 'END TYPE')
    call try(first, 'END WHERE')
    call try(first, 'END')
  end subroutine write_end_words

end module fixed_form
