! What is wrong in a program: the line, the reason and the text at this place.
module messages
  use, intrinsic :: iso_fortran_env, only: int64
  use buffers, only: buffer, open_buffer, put_byte_to, put_decimal, put_text
  use fortran_tokens, only: source_text, token, tokens, statement, statement_of, spelling, symbol_code, is_gap, &
                            gap_name, gap_checked, k_name, k_symbol, k_end
  use names, only: enter_text
  use fixed_form, only: find_move
  implicit none
  private
  public :: keeps_shapes, checks_bounds, checks_loops, checks_pointers, checks_recursion, put_origin
  public :: accepts_all, object_to, packs_commons, newest_standard, takes_mismatches
  public :: turns_bytes, hides_names, allows_recursion, needs_types
  public :: keeps_locals, unset_integer, unset_real, unset_logical, unset_text, fills_integers, fills_types, has_unsigned_zeros
  public :: forget_places, find_file, is_same_file, note, advise
  public :: most_elements
  public :: default_integer, default_real, default_double, real_of_4, real_of_8, wraps_numbers
  public :: need_standard, need_extension, year_at
  public :: add_file, has_rule, file_limit, rule_shapes, rule_bounds, rule_loops, rule_pointers, rule_recursion, rule_locals, &
               rule_unset, rule_kinds, rule_elsewhere
  public :: makes_objects, makes_functions, runs_on_avx2, runs_on_fma, runs_on_arm64, runs_on_macos, has_one_thread, &
            lacks_real_10, keeps_sums, has_free_terms, lacks_signed_zeros, has_free_products, has_free_quotients, keeps_products, &
            has_wide_functions, has_exact_functions, keeps_file_calls, shares_no_loops
  public :: reject, reject_name, reject_place, reject_end, complain, is_extended, has_escapes, has_old_formats, &
               is_linked, is_repeated, &
               first_action, &
               last_action, add_detail, detail

  type(buffer) :: message
  type(buffer) :: detail                             ! of the next message, in brackets behind the reason
  logical :: has_escapes = .false.                   ! \n in a text is a line feed
  logical :: has_old_formats = .false.               ! formats without commas and widths are right
  logical :: is_linked = .false.                     ! external procedures are those of libraries of C
  logical :: makes_functions = .false.               ! only the functions that the library takes from C
  logical :: makes_objects = .false.                 ! each file becomes an object file of its own
  logical :: runs_on_avx2 = .false., runs_on_fma = .false.      ! what the processor of the program has besides that of every PC
  logical :: runs_on_arm64 = .false.                 ! instead of x86-64
  logical :: lacks_real_10 = .false.                 ! no question for a kind answers with 10, as with gfortran on ARM64
  logical :: runs_on_macos = .false.                 ! instead of Linux: C has other kinds of numbers there
  logical :: keeps_file_calls = .false.              ! a procedure of another file is called, never put in place of its call
  logical :: shares_no_loops = .false.               ! do concurrent runs in one thread
  logical :: has_one_thread = .false.                ! for ever, so a threadprivate variable is like all others
  logical :: lacks_signed_zeros = .false.            ! +0 and -0 are the same number
  logical :: keeps_sums = .false.                    ! sum, dot_product and matmul add from the first element to the last
  logical :: has_free_terms = .false.                ! in any order, also in the sums of the program
  logical :: has_free_products = .false.             ! one in parentheses can get one rounding with a sum
  logical :: has_free_quotients = .false.            ! x/y is x*(1/y), and complex ones may overflow
  logical :: keeps_products = .false.                ! a product gets its rounding also in front of a sum
  logical :: has_exact_functions = .false.           ! sin, exp and others are the numbers next to the exact values
  logical :: has_wide_functions = .false.            ! real32 functions for more numbers at once that are less exact
  integer(int64) :: most_elements = 0                ! of a constant array, 0: any number
  integer :: default_integer = 4                     ! kind of numbers and logical values without a kind
  integer :: default_real = 4
  integer :: default_double = 8                      ! of double precision and 1.0d0
  integer :: real_of_4 = 4, real_of_8 = 8            ! what the kinds 4 and 8 of real and complex numbers mean
  ! Which of the options below count in which file: those that its first line names. The library has none
  integer, parameter :: rule_shapes = 1, rule_bounds = 2, rule_loops = 4, rule_pointers = 8, rule_recursion = 16, rule_locals = 32
  integer, parameter :: rule_unset = 64, rule_kinds = 128
  integer, parameter :: rule_elsewhere = 256         ! only interfaces of modules whose object file has the variables
  integer, parameter :: file_limit = 20000
  integer :: files = 0, file_end(file_limit), file_rules(file_limit)         ! file_end: last place in source_text
  integer :: file_year(file_limit)                   ! of the standard that the file keeps to, 9999: the dialect gnu
  logical :: keeps_shapes = .false.                  ! allocatable arrays never get another shape by an assignment
  logical :: packs_commons = .false.                 ! no space between the variables of a common block
  logical :: keeps_locals = .false.                  ! as if each procedure had the statement save
  logical :: turns_bytes = .false.                   ! files without formats begin numbers with the highest byte
  logical :: has_unsigned_zeros = .false.            ! sign(1.0, -0.0) is 1.0
  ! Values of variables that the program does not give any. 0 or -1: none
  logical :: fills_integers = .false., fills_types = .false.                 ! fills_types: their components too
  integer :: unset_integer = 0, unset_real = 0, unset_logical = 0, unset_text = -1     ! unset_real: 0, inf, -inf, nan, snan. logical: f, t
  logical :: checks_bounds = .false.                 ! the running program looks for mistakes as with -fcheck=bounds of gfortran
  logical :: checks_loops = .false., checks_pointers = .false., checks_recursion = .false.
  logical :: wraps_numbers = .false.                 ! integer constants that are too large lose their upper bits
  integer :: newest_standard = 9999                  ! its year: intrinsic procedures of later ones have no meaning
  logical :: needs_types = .false.                   ! as with implicit none in each program unit
  logical :: allows_recursion = .false.              ! a procedure can call itself without RECURSIVE
  logical :: hides_names = .false.                   ! names of a module are private if it does not say anything else
  logical :: accepts_all = .false.                     ! what any other compiler takes
  logical :: takes_mismatches = .false.              ! calls of external procedures with other arguments than these have
  logical :: is_extended = .false.                   ! the dialect gnu: what is not standard, but usual

  ! For a program that starts the front end again after a mistake: a line in front of the message has what add_gap needs, the place of the
  ! statement, the place of the token and one letter. s: no statement of the language, m: a statement that is not possible here, n: a name
  ! without a declaration, c: all else can still be checked, e: the same for the end of
  ! a construct, a: a statement of an execution part, d: another one, v: found by a program that uses this front end
  logical :: is_repeated = .false.
  integer :: first_action = 0                        ! tokens of the execution part. It begins after the syntax was read
  integer :: last_action = -1

  ! Where the last message has counted the lines to. The next one goes on from there
  integer :: counted_line = 1
  integer :: counted_start = 1                       ! of the line
  integer :: counted_marker = 0                      ! the last line # 12 "file" in front of it

contains

  subroutine add_file(last, rules, year)
    integer, intent(in) :: last, rules, year         ! rules: sum of the numbers above
    files = files + 1
    file_end(files) = last
    file_rules(files) = rules
    file_year(files) = year
  end subroutine add_file

  function file_at(place) result(low)                ! its number
    integer, intent(in) :: place
    integer :: low, high, middle
    low = 1
    high = files
    do while (low < high)
      middle = (low + high)/2
      if (file_end(middle) < place) then
        low = middle + 1
      else
        high = middle
      end if
    end do
  end function file_at

  function has_rule(place, rule) result(answer)
    integer, intent(in) :: place, rule
    logical :: answer
    answer = files > 0
    if (answer) answer = iand(file_rules(file_at(place)), rule) /= 0
  end function has_rule

  function year_at(t) result(year)                   ! of the standard for a token
    integer, intent(in) :: t
    integer :: year
    year = 9999
    if (files > 0 .and. t > 0) year = file_year(file_at((token(t)%place)))
  end function year_at

  subroutine need_standard(t, year, reason)          ! for something that came with the standard of this year
    integer, intent(in) :: t, year
    character(len=*), intent(in) :: reason
    if (year_at(t) >= year) return
    detail%length = 0
    call add_detail('Fortran ')
    call put_decimal(detail, int(year, int64))
    call reject(t, reason)
  end subroutine need_standard

  subroutine need_extension(t, reason)               ! for something that no standard has
    integer, intent(in) :: t
    character(len=*), intent(in) :: reason
    if (year_at(t) < 9999) call reject(t, reason)
  end subroutine need_extension

  subroutine reject(t, reason)                       ! ends the program
    integer, intent(in) :: t
    character(len=*), intent(in) :: reason
    if (first_action == 0) call stop_with(t, reason, 's')
    if (t >= first_action .and. t <= last_action) call stop_with(t, reason, 'a')
    call stop_with(t, reason, 'd')
  end subroutine reject

  subroutine reject_place(t, reason)                 ! of a statement
    integer, intent(in) :: t
    character(len=*), intent(in) :: reason
    call stop_with(t, reason, 'm')
  end subroutine reject_place

  subroutine reject_name(t, reason)                  ! unless a former run has done it
    integer, intent(in) :: t
    character(len=*), intent(in) :: reason
    if (.not. is_gap(gap_name, token(t)%place)) call stop_with(t, reason, 'n')
  end subroutine reject_name

  subroutine complain(t, reason)                     ! the same for a mistake that disturbs nothing else
    integer, intent(in) :: t
    character(len=*), intent(in) :: reason
    if (.not. is_gap(gap_checked, token(t)%place)) call stop_with(t, reason, 'c')
  end subroutine complain

  subroutine object_to(t, reason)                    ! a mistake with which other compilers know what to do
    integer, intent(in) :: t
    character(len=*), intent(in) :: reason
    if (.not. accepts_all) call complain(t, reason)
  end subroutine object_to

  subroutine reject_end(t, reason)
    integer, intent(in) :: t
    character(len=*), intent(in) :: reason
    if (.not. is_gap(gap_checked, token(t)%place)) call stop_with(t, reason, 'e')
  end subroutine reject_end

  subroutine stop_with(t, reason, kind)
    integer, intent(in) :: t
    character(len=*), intent(in) :: reason
    character(len=1), intent(in) :: kind
    call write_message(t, reason, kind)
    stop 1
  end subroutine stop_with

  subroutine note(t, reason)                         ! a mistake that a program which reads the tree has found. Goes on
    integer, intent(in) :: t
    character(len=*), intent(in) :: reason
    call write_message(t, reason, 'v')
  end subroutine note

  subroutine advise(t, reason)                       ! no mistake, but better changed. Goes on
    integer, intent(in) :: t
    character(len=*), intent(in) :: reason
    call write_message(t, reason, 'u')
  end subroutine advise

  subroutine write_message(t, reason, kind)
    integer, intent(in) :: t
    character(len=*), intent(in) :: reason
    character(len=1), intent(in) :: kind
    integer :: i
    call open_buffer(message, 200)
    if (t == 0) then                                 ! about something of an intrinsic module
      call put_text(message, reason)
      call end_message()
      return
    end if
    if (is_repeated) call put_places(t, kind)
    call put_line(token(t)%place)
    call put_text(message, ': ')
    call put_text(message, reason)
    if (detail%length > 0) then
      call put_text(message, ' (')
      do i = 1, detail%length
        call put_byte_to(message, ichar(detail%c(i)))
      end do
      call put_text(message, ')')
      detail%length = 0
    end if
    if (token(t)%place <= source_text%length) then
      call put_text(message, ': ')
      i = token(t)%place
      do while (source_text%c(i) /= achar(10) .and. source_text%c(i) /= achar(13))
        call put_byte_to(message, ichar(source_text%c(i)))
        i = i + 1
      end do
    end if
    call end_message()
  end subroutine write_message

  subroutine add_detail(text)
    character(len=*), intent(in) :: text
    if (detail%length == 0) call open_buffer(detail, 100)
    call put_text(detail, text)
  end subroutine add_detail

  subroutine end_message()
    external :: put_error_byte
    integer :: i
    call put_byte_to(message, 10)
    do i = 1, message%length
      call put_error_byte(ichar(message%c(i)))
    end do
  end subroutine end_message

  subroutine put_places(t, kind)
    integer, intent(in) :: t
    character(len=1), intent(in) :: kind
    call put_text(message, kind)
    call put_text(message, ' ')
    call put_decimal(message, int(token(statement(statement_of(t))%first)%place, int64))
    call put_text(message, ' ')
    call put_decimal(message, int(token(t)%place, int64))
    if (may_declare(statement_of(t))) call put_text(message, ' 1')
    if (.not. may_declare(statement_of(t))) call put_text(message, ' 0')
    call put_byte_to(message, 10)
  end subroutine put_places

  function may_declare(s) result(answer)             ! whether a statement that nobody can read declares a name. In doubt it does
    integer, intent(in) :: s
    logical :: answer
    integer, parameter :: words = 12
    character(len=10), parameter :: word(words) = &
      ['allocate  ', 'call      ', 'close     ', 'deallocate', 'do        ', 'else      ', 'end       ', 'if        ', &
       'open      ', 'print     ', 'read      ', 'write     ']
    integer :: i, n, name, t
    answer = .true.
    t = statement(s)%first
    if (t >= tokens) return
    do i = 1, words
      n = 10
      do while (word(i)(n:n) == ' ')
        n = n - 1
      end do
      call enter_text(spelling, word(i)(1:n), name)
      if (token(t)%kind == k_name .and. token(t)%value == name) answer = .false.
    end do
    if (token(t + 1)%kind == k_symbol .and. token(t + 1)%value == symbol_code('=', ' ')) answer = .false.
    do while (token(t)%kind /= k_end .and. t < tokens)
      if (token(t)%kind == k_symbol .and. token(t)%value == symbol_code(':', ':')) answer = .true.
      t = t + 1
    end do
  end function may_declare

  ! file:line:column after a line such as # 12 "file", which says where the next line comes from. Without one: line N
  subroutine forget_places()                         ! before another source is read
    counted_line = 1
    counted_start = 1
    counted_marker = 0
  end subroutine forget_places

  subroutine put_line(place)
    integer, intent(in) :: place
    integer :: line, start, marker, by, first
    call count_lines(place, line, start, marker)
    call find_move(place, start, by, first)
    if (by > 0) then                                 ! a next line in fixed form, whose text begins in column 7
      line = line + by
      start = first - 6
    end if
    if (marker == 0) then
      call put_text(message, 'line ')
    else
      call put_file(message, marker)
      call put_text(message, ':')
    end if
    call put_decimal(message, int(line, int64))
    if (marker == 0) return
    call put_text(message, ':')
    call put_decimal(message, int(max(place - start, 0) + 1, int64))
  end subroutine put_line

  subroutine put_origin(b, place)                    ! At line 12 of file x.f90, for a message of the running program
    type(buffer), intent(inout) :: b
    integer, intent(in) :: place
    integer :: line, start, marker
    call count_lines(place, line, start, marker)
    call put_text(b, 'At line ')
    call put_decimal(b, int(line, int64))
    if (marker == 0) return
    call put_text(b, ' of file ')
    call put_file(b, marker)
  end subroutine put_origin

  subroutine put_file(b, marker)
    type(buffer), intent(inout) :: b
    integer, intent(in) :: marker
    integer :: i
    i = marker
    do while (source_text%c(i) /= '"')
      i = i + 1
    end do
    i = i + 1
    do while (source_text%c(i) /= '"' .and. source_text%c(i) /= achar(10))
      call put_byte_to(b, ichar(source_text%c(i)))
      i = i + 1
    end do
  end subroutine put_file

  subroutine count_lines(place, line, start, marker) ! start: of the line. marker: of the line # 12 "file" before it, 0: none
    integer, intent(in) :: place
    integer, intent(out) :: line, start, marker
    integer :: i
    if (place < counted_start) call forget_places()
    line = counted_line
    start = counted_start
    marker = counted_marker
    do i = start, min(place - 1, source_text%length)
      if (source_text%c(i) == achar(10)) then
        line = line + 1
        if (is_marker(start)) then
          marker = start
          line = marked_line(start)
        end if
        start = i + 1
      end if
    end do
    counted_line = line
    counted_start = start
    counted_marker = marker
  end subroutine count_lines

  ! The last line # 12 "file" between two places, 0: none
  subroutine find_file(first, last, mark)
    integer, intent(in) :: first, last
    integer, intent(out) :: mark
    integer :: i
    logical :: is_start                              ! of a line
    mark = 0
    is_start = first == 1
    do i = first, last
      if (is_start) then
        if (is_marker(i)) mark = i
      end if
      is_start = source_text%c(i) == achar(10)
    end do
  end subroutine find_file

  function is_same_file(one, two) result(answer)     ! two such lines
    integer, intent(in) :: one, two
    logical :: answer
    integer :: i, k
    i = one
    k = two
    do while (source_text%c(i) /= '"')
      i = i + 1
    end do
    do while (source_text%c(k) /= '"')
      k = k + 1
    end do
    do while (source_text%c(i) == source_text%c(k) .and. source_text%c(i) /= achar(10))
      i = i + 1
      k = k + 1
      if (source_text%c(i) == '"' .and. source_text%c(k) == '"') exit
    end do
    answer = source_text%c(i) == source_text%c(k)
  end function is_same_file

  function is_marker(start) result(answer)           ! # 12 "file"
    integer, intent(in) :: start
    logical :: answer
    integer :: i
    answer = .false.
    if (source_text%c(start) /= '#' .or. source_text%c(start + 1) /= ' ') return
    i = start + 2
    do while (source_text%c(i) >= '0' .and. source_text%c(i) <= '9')
      i = i + 1
    end do
    answer = i > start + 2 .and. source_text%c(i) == ' ' .and. source_text%c(i + 1) == '"'
  end function is_marker

  function marked_line(start) result(line)
    integer, intent(in) :: start
    integer :: line, i
    line = 0
    i = start + 2
    do while (source_text%c(i) /= ' ')
      line = 10*line + ichar(source_text%c(i)) - ichar('0')
      i = i + 1
    end do
  end function marked_line

end module messages
