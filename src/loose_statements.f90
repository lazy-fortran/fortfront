!> Statements as other compilers take them beside the rules: typeis (x), doi = 1, 3, integer*8, a, character c*(3)(2), ( /1, 2/ ) and
!> a <> b. The tokens are written anew between their reading and the syntax, as type is (x), do i = 1, 3 and so on.
module loose_statements
  use names, only: enter_text, enter_name
  use fortran_tokens, only: source_token, token, tokens, statement, statements, spelling, symbol_code, put_token, begin_statement, &
                            w_omp_directive, w_omp_declaration, w_acc_directive, w_acc_declaration, &
                            remove_tokens, k_name, k_integer, k_symbol, k_end
  implicit none
  private
  public :: tidy_statements

  type(source_token), allocatable :: old(:)
  integer, allocatable :: first(:), label(:)         ! of the statements. An entry behind the last one is their end
  integer :: old_statements
  integer :: comma, colons, colon, equals, arrow, star, slash, open_paren, close_paren, open_bracket, close_bracket, &
             less, greater, &
             different, percent
  integer :: w_end, w_else, w_if, w_do, w_operator, w_double, w_type, w_class, w_module, w_pure, w_elemental, &
    w_recursive, w_function
  integer :: best                                    ! letters of the longest word at the start of a name
  character(len=30) :: best_words                    ! and what it means

contains

  !> From this token and statement on
  subroutine tidy_statements(start, start_statement)
    integer, intent(in) :: start, start_statement
    integer :: i, k, last
    call enter_words()
    last = tokens
    old_statements = statements - start_statement + 1
    allocate (old(last - start + 1), first(old_statements + 1), label(old_statements))
    do i = start, last
      old(i - start + 1) = token(i)
    end do
    do k = 1, old_statements
      first(k) = statement(start_statement + k - 1)%first - start + 1
      label(k) = statement(start_statement + k - 1)%label
    end do
    first(old_statements + 1) = last - start + 2
    call remove_tokens(start - 1, start_statement - 1)
    do k = 1, old_statements
      call begin_statement((label(k)))
      call write_statement(k)
    end do
    deallocate (old, first, label)
  end subroutine tidy_statements

  subroutine enter_words()
    comma = symbol_code(',', ' ')
    colons = symbol_code(':', ':')
    colon = symbol_code(':', ' ')
    equals = symbol_code('=', ' ')
    arrow = symbol_code('=', '>')
    star = symbol_code('*', ' ')
    slash = symbol_code('/', ' ')
    open_paren = symbol_code('(', ' ')
    close_paren = symbol_code(')', ' ')
    open_bracket = symbol_code('{', ' ')
    close_bracket = symbol_code('}', ' ')
    less = symbol_code('<', ' ')
    greater = symbol_code('>', ' ')
    different = symbol_code('/', '=')
    percent = symbol_code('%', ' ')
    call enter_text(spelling, 'end', w_end)
    call enter_text(spelling, 'else', w_else)
    call enter_text(spelling, 'if', w_if)
    call enter_text(spelling, 'do', w_do)
    call enter_text(spelling, 'operator', w_operator)
    call enter_text(spelling, 'double', w_double)
    call enter_text(spelling, 'type', w_type)
    call enter_text(spelling, 'class', w_class)
    call enter_text(spelling, 'module', w_module)
    call enter_text(spelling, 'pure', w_pure)
    call enter_text(spelling, 'elemental', w_elemental)
    call enter_text(spelling, 'recursive', w_recursive)
    call enter_text(spelling, 'function', w_function)
  end subroutine enter_words

  function is_word(t, word) result(answer)
    integer, intent(in) :: t, word
    logical :: answer
    answer = t >= 1 .and. t <= size(old)
    if (answer) answer = old(t)%kind == k_name .and. old(t)%value == word
  end function is_word

  function is_symbol(t, code) result(answer)
    integer, intent(in) :: t, code
    logical :: answer
    answer = t >= 1 .and. t <= size(old)
    if (answer) answer = old(t)%kind == k_symbol .and. old(t)%value == code
  end function is_symbol

  function is_last(t) result(answer)
    integer, intent(in) :: t
    logical :: answer
    answer = t > size(old)
    if (.not. answer) answer = old(t)%kind == k_end
  end function is_last

  function closing_of(t) result(c)                   ! the ) of the ( at t
    integer, intent(in) :: t
    integer :: c, depth
    depth = 0
    c = t
    do while (.not. is_last(c))
      if (is_symbol(c, open_paren)) depth = depth + 1
      if (is_symbol(c, close_paren)) depth = depth - 1
      if (depth == 0) return
      c = c + 1
    end do
  end function closing_of

  subroutine write_statement(k)
    integer, intent(in) :: k
    integer :: t, c, behind
    logical :: is_declaration
    t = first(k)
    if (is_last(t)) then
      if (t <= size(old)) call put_token(old(t))
      return
    end if
    if (is_word(t, w_omp_directive) .or. is_word(t, w_omp_declaration) .or. is_word(t, w_acc_directive) .or. &
        is_word(t, w_acc_declaration)) then
      do t = first(k), min(first(k + 1) - 1, size(old))            ! shared(/block/)
        best = 0
        if (old(t)%kind == k_name .and. is_symbol(t + 1, open_paren)) call try((old(t)%value), 'docollapse', 'do collapse')
        if (best > 0) then
          call put_words(t, 0, 'do collapse ')
        else
          call put_token(old(t))
        end if
      end do
      return
    end if
    call write_start(t)
    if (is_prefix(t)) then                           ! module proceduresub, pure functionf
      do while (is_prefix(t))
        call put_token(old(t))
        t = t + 1
      end do
      if (.not. is_last(t)) call write_start(t)
    end if
    if (is_word(t - 1, w_if) .and. is_symbol(t, open_paren)) then
      c = closing_of(t)                              ! if (l) goto10
      call write_rest(t, c, .false.)
      if (.not. is_last(t)) call write_start(t)
    end if
    is_declaration = begins_with_type(first(k), behind)
    if (is_declaration) then
      if (is_symbol(behind, comma) .and. .not. has_colons(behind) .and. behind >= t) then
        do while (t < behind)
          call put_token(old(t))
          t = t + 1
        end do
        t = t + 1                                    ! integer*8, a
      end if
    end if
    call write_rest(t, first(k + 1) - 1, is_declaration)
    if (.not. is_word(first(k), w_end)) call add_brackets()
  end subroutine write_statement

  function is_prefix(t) result(answer)               ! and another word follows
    integer, intent(in) :: t
    logical :: answer
    answer = is_word(t, w_module) .or. is_word(t, w_pure) .or. is_word(t, w_elemental) .or. is_word(t, w_recursive)
    if (answer) answer = .not. is_last(t + 1)
    if (answer) answer = old(t + 1)%kind == k_name
    if (.not. answer .or. old(t)%value /= w_module) return
    call find_word((old(t + 1)%value), 0)            ! and not module type_mod
    answer = belongs_to_module(best_words) .and. best > 0
  end function is_prefix

  function belongs_to_module(words) result(answer)
    character(len=*), intent(in) :: words
    logical :: answer
    answer = words == 'procedure' .or. words == 'subroutine' .or. words == 'function' .or. words == 'pure' .or. &
             words == 'elemental' .or. words == 'recursive' .or. words == 'impure'
  end function belongs_to_module

  subroutine add_brackets()                          ! function f
    integer :: t
    type(source_token) :: new
    t = tokens
    if (token(t)%kind /= k_end .or. t < statement(statements)%first + 2) return
    if (token(t - 1)%kind /= k_name .or. token(t - 2)%kind /= k_name .or. token(t - 2)%value /= w_function) return
    if (token(statement(statements)%first)%value == w_end) return
    new = token(t)
    call remove_tokens(t - 1, statements)
    call put_bracket(open_paren, new)
    call put_bracket(close_paren, new)
    call put_token(new)
  end subroutine add_brackets

  subroutine put_bracket(code, near)
    integer, intent(in) :: code
    type(source_token), intent(in) :: near
    type(source_token) :: new
    new = near
    new%kind = k_symbol
    new%value = code
    call put_token(new)
  end subroutine put_bracket

  subroutine write_rest(t, last, is_declaration)     ! afterwards t is behind the last one
    integer, intent(inout) :: t
    integer, intent(in) :: last
    logical, intent(in) :: is_declaration
    integer :: start, brackets
    start = t
    brackets = 0
    do while (t <= size(old) .and. t <= last)
      if (is_symbol(t, open_paren) .and. is_symbol(t + 1, slash) .and. .not. is_word(t - 1, w_operator)) then
        call put_symbol(open_bracket, t)
        brackets = brackets + 1
        t = t + 2
      else if (brackets > 0 .and. is_symbol(t, slash) .and. is_symbol(t + 1, close_paren)) then
        call put_symbol(close_bracket, t)
        brackets = brackets - 1
        t = t + 2
      else if (is_symbol(t, less) .and. is_symbol(t + 1, greater)) then
        call put_symbol(different, t)
        t = t + 2
      else if (is_declaration .and. t > start .and. is_symbol(t, star)) then
        call write_length(t)
      else
        call put_token(old(t))
        t = t + 1
      end if
    end do
  end subroutine write_rest

  !> c*(3)(2) becomes c(2)*(3). t: the star, afterwards behind all of it
  subroutine write_length(t)
    integer, intent(inout) :: t
    integer :: behind, i, c
    behind = 0
    if (old(t - 1)%kind == k_name) then
      if (is_symbol(t + 1, open_paren)) behind = closing_of(t + 1) + 1
      if (.not. is_last(t + 1)) then
        if (old(t + 1)%kind == k_integer) behind = t + 2
      end if
    end if
    if (behind > 0) then
      if (.not. is_symbol(behind, open_paren)) behind = 0
    end if
    if (behind == 0) then
      call put_token(old(t))
      t = t + 1
      return
    end if
    c = closing_of(behind)
    do i = behind, c
      call put_token(old(i))
    end do
    do i = t, behind - 1
      call put_token(old(i))
    end do
    t = c + 1
  end subroutine write_length

  function has_colons(t) result(answer)              ! outside of brackets, up to the end of the statement
    integer, intent(in) :: t
    logical :: answer
    integer :: i, depth
    answer = .false.
    depth = 0
    i = t
    do while (.not. is_last(i))
      if (is_symbol(i, open_paren)) depth = depth + 1
      if (is_symbol(i, close_paren)) depth = depth - 1
      if (depth == 0 .and. is_symbol(i, colons)) answer = .true.
      i = i + 1
    end do
  end function has_colons

  function begins_with_type(t, behind) result(answer)            ! integer*8, character(3), type(t), double precision
    integer, intent(in) :: t
    integer, intent(out) :: behind
    logical :: answer
    behind = t + 1
    answer = is_word(t, w_double)
    if (answer) then
      behind = t + 2
      return
    end if
    answer = is_word(t, w_type) .and. is_symbol(t + 1, open_paren) .or. is_word(t, w_class) .and. is_symbol(t + 1, open_paren)
    if (.not. answer) then
      if (old(t)%kind /= k_name) return
      best = 0
      call try((old(t)%value), 'integer', ' ')
      call try((old(t)%value), 'real', ' ')
      call try((old(t)%value), 'complex', ' ')
      call try((old(t)%value), 'logical', ' ')
      call try((old(t)%value), 'character', ' ')
      call try((old(t)%value), 'byte', ' ')
      if (best == 0 .or. best /= length_of((old(t)%value))) return
      if (is_symbol(t + 1, equals) .or. is_symbol(t + 1, percent)) return
      answer = .true.
    end if
    if (is_symbol(behind, star)) behind = behind + 1
    if (is_symbol(behind, open_paren)) then
      behind = closing_of(behind) + 1
    else if (is_symbol(behind - 1, star)) then
      behind = behind + 1
    end if
    if (is_symbol(behind, equals)) answer = .false.  ! real (3) = 1
  end function begins_with_type

  ! ------ Words written together

  !> The first word at t. Afterwards t is behind it
  subroutine write_start(t)
    integer, intent(inout) :: t
    logical :: is_glued, assigns, loops
    if (old(t)%kind /= k_name) return
    if (is_symbol(t + 1, colon) .or. is_symbol(t + 1, percent)) return
    if (is_word(t, w_end) .or. is_word(t, w_else)) then
      call put_token(old(t))
      t = t + 1
      if (is_last(t)) return
      if (old(t)%kind /= k_name .or. .not. is_last(t + 1)) return
      if (is_known((old(t)%value))) return
      call find_end_word((old(t)%value), 0)
      if (is_word(t - 1, w_else) .and. best_words /= 'where') return
      if (best == 0) return
      call put_words(t, 0, best_words)
      call put_rest(t, best)
      t = t + 1
      return
    end if
    call find_sort(t, assigns, loops)
    if (assigns) return
    call write_glued_prefix(t)
    if (is_last(t + 1)) then                         ! endsubroutines
      best = 0
      call try((old(t)%value), 'end', 'end')
      if (best > 0) then
        call find_end_word((old(t)%value), 3)
        if (best == 0) return
        call put_words(t, 0, 'end ')
        call put_words(t, 3, best_words)
        call put_rest(t, best + 3)
        t = t + 1
        return
      end if
    end if
    is_glued = .false.
    if (loops) then                                  ! doi = 1, 10
      best = 0
      call try((old(t)%value), 'do', 'do')
      is_glued = best > 0
    else if (.not. is_known((old(t)%value))) then
      call find_word((old(t)%value), 0)
      is_glued = best > 0
      if (.not. is_glued .and. length_of((old(t)%value)) > 2) then           ! do10while (l)
        call try((old(t)%value), 'do', 'do')
        if (best > 0) is_glued = index('0123456789', spelling%text%c(spelling%first(old(t)%value) + 2)) > 0
      end if
    end if
    if (.not. is_glued) then
      if (is_word(t, w_if)) then
        call put_token(old(t))
        t = t + 1
      end if
      return
    end if
    call write_glued(t, loops)
    t = t + 1
  end subroutine write_start

  !> integer(4)function f(), integer*4recursivefunction f(): the type first, then t is the word behind it
  subroutine write_glued_prefix(t)
    integer, intent(inout) :: t
    integer :: behind
    if (.not. begins_with_type(t, behind)) return
    if (behind <= t + 1 .or. is_last(behind)) return
    if (old(behind)%kind /= k_name) return
    if (is_symbol(behind + 1, comma) .or. is_last(behind + 1) .or. is_symbol(behind + 1, equals)) return
    call find_word((old(behind)%value), 0)
    if (best == 0) return
    if (best_words /= 'function' .and. best_words /= 'recursive' .and. best_words /= 'pure' .and. best_words /= 'elemental') return
    do while (t < behind)
      call put_token(old(t))
      t = t + 1
    end do
  end subroutine write_glued_prefix

  subroutine write_glued(t, loops)
    integer, intent(in) :: t
    logical, intent(in) :: loops
    integer :: at
    logical :: goes_on, is_module
    at = 0
    goes_on = .true.
    do while (goes_on)
      call put_words(t, at, best_words)
      at = at + best
      goes_on = .false.
      if (loops .or. at >= length_of((old(t)%value))) exit
      if (best_words /= 'elemental' .and. best_words /= 'pure' .and. best_words /= 'impure' .and. best_words /= 'recursive' .and. &
          best_words /= 'module' .and. .not. names_type(best_words)) exit
      is_module = best_words == 'module'
      call find_word((old(t)%value), at)
      goes_on = best > 0
      if (is_module) goes_on = goes_on .and. belongs_to_module(best_words)
    end do
    call put_rest(t, at)
  end subroutine write_glued

  function names_type(words) result(answer)
    character(len=*), intent(in) :: words
    logical :: answer
    answer = words == 'integer' .or. words == 'real' .or. words == 'complex' .or. words == 'logical' .or. &
             words == 'character' .or. words == 'double precision'
  end function names_type

  subroutine find_sort(t, assigns, loops)            ! a = b, and do i = 1, 3
    integer, intent(in) :: t
    logical, intent(out) :: assigns, loops
    integer :: i, depth
    assigns = .false.
    loops = .false.
    depth = 0
    i = t
    do while (.not. is_last(i))
      if (is_symbol(i, open_paren) .or. is_symbol(i, open_bracket)) depth = depth + 1
      if (is_symbol(i, close_paren) .or. is_symbol(i, close_bracket)) depth = depth - 1
      if (depth == 0) then
        if (is_symbol(i, equals) .or. is_symbol(i, arrow)) assigns = .true.
        if (is_symbol(i, comma) .and. assigns) loops = .true.
        if (is_symbol(i, colons) .or. is_symbol(i, comma) .and. .not. assigns) return
      end if
      i = i + 1
    end do
    if (loops) assigns = .false.
  end subroutine find_sort

  function length_of(name) result(length)
    integer, intent(in) :: name
    integer :: length
    length = spelling%first(name + 1) - spelling%first(name)
  end function length_of

  subroutine try_at(name, at, word, words)           ! the name has this word behind at letters. The longest one counts
    integer, intent(in) :: name, at
    character(len=*), intent(in) :: word, words
    integer :: i, start
    if (len(word) <= best .or. length_of(name) - at < len(word)) return
    start = spelling%first(name) + at - 1
    do i = 1, len(word)
      if (spelling%text%c(start + i) /= word(i:i)) return
    end do
    best = len(word)
    best_words = words
  end subroutine try_at

  subroutine try(name, word, words)
    integer, intent(in) :: name
    character(len=*), intent(in) :: word, words
    call try_at(name, 0, word, words)
  end subroutine try

  subroutine find_word(name, at)                     ! at the start of a statement
    integer, intent(in) :: name, at
    best = 0
    call try_at(name, at, 'typeis', 'type is')
    call try_at(name, at, 'classis', 'class is')
    call try_at(name, at, 'classdefault', 'class default')
    call try_at(name, at, 'casedefault', 'case default')
    call try_at(name, at, 'case', 'case')
    call try_at(name, at, 'implicitnone', 'implicit none')
    call try_at(name, at, 'implicit', 'implicit')
    call try_at(name, at, 'moduleprocedure', 'module procedure')
    call try_at(name, at, 'module', 'module')
    call try_at(name, at, 'submodule', 'submodule')
    call try_at(name, at, 'subroutine', 'subroutine')
    call try_at(name, at, 'function', 'function')
    call try_at(name, at, 'procedure', 'procedure')
    call try_at(name, at, 'elemental', 'elemental')
    call try_at(name, at, 'pure', 'pure')
    call try_at(name, at, 'impure', 'impure')
    call try_at(name, at, 'recursive', 'recursive')
    call try_at(name, at, 'program', 'program')
    call try_at(name, at, 'blockdata', 'block data')
    call try_at(name, at, 'interface', 'interface')
    call try_at(name, at, 'abstractinterface', 'abstract interface')
    call try_at(name, at, 'errorstop', 'error stop')
    call try_at(name, at, 'stop', 'stop')
    call try_at(name, at, 'privateassignment', 'private assignment')
    call try_at(name, at, 'publicassignment', 'public assignment')
    call try_at(name, at, 'privateoperator', 'private operator')
    call try_at(name, at, 'publicoperator', 'public operator')
    call try_at(name, at, 'private', 'private')
    call try_at(name, at, 'public', 'public')
    call try_at(name, at, 'structure', 'structure')
    call try_at(name, at, 'type', 'type')
    call try_at(name, at, 'enumerator', 'enumerator')
    call try_at(name, at, 'use', 'use')
    call try_at(name, at, 'call', 'call')
    call try_at(name, at, 'goto', 'go to')
    call try_at(name, at, 'assign', 'assign')
    call try_at(name, at, 'read', 'read')
    call try_at(name, at, 'print', 'print')
    call try_at(name, at, 'entry', 'entry')
    call try_at(name, at, 'external', 'external')
    call try_at(name, at, 'intrinsic', 'intrinsic')
    call try_at(name, at, 'dimension', 'dimension')
    call try_at(name, at, 'allocatable', 'allocatable')
    call try_at(name, at, 'pointer', 'pointer')
    call try_at(name, at, 'target', 'target')
    call try_at(name, at, 'optional', 'optional')
    call try_at(name, at, 'volatile', 'volatile')
    call try_at(name, at, 'asynchronous', 'asynchronous')
    call try_at(name, at, 'protected', 'protected')
    call try_at(name, at, 'save', 'save')
    call try_at(name, at, 'value', 'value')
    call try_at(name, at, 'data', 'data')
    call try_at(name, at, 'cycle', 'cycle')
    call try_at(name, at, 'return', 'return')
    call try_at(name, at, 'common', 'common')
    call try_at(name, at, 'namelist', 'namelist')
    call try_at(name, at, 'elsewhere', 'elsewhere')
    call try_at(name, at, 'integer', 'integer')
    call try_at(name, at, 'real', 'real')
    call try_at(name, at, 'complex', 'complex')
    call try_at(name, at, 'logical', 'logical')
    call try_at(name, at, 'character', 'character')
    call try_at(name, at, 'doubleprecision', 'double precision')
    call try_at(name, at, 'exit', 'exit')
    call try_at(name, at, 'dowhile', 'do while')
    call try_at(name, at, 'doconcurrent', 'do concurrent')
  end subroutine find_word

  subroutine find_end_word(name, at)                 ! end ifname
    integer, intent(in) :: name, at
    best = 0
    call try_at(name, at, 'associate', 'associate')
    call try_at(name, at, 'block', 'block')
    call try_at(name, at, 'critical', 'critical')
    call try_at(name, at, 'do', 'do')
    call try_at(name, at, 'enum', 'enum')
    call try_at(name, at, 'forall', 'forall')
    call try_at(name, at, 'function', 'function')
    call try_at(name, at, 'if', 'if')
    call try_at(name, at, 'interface', 'interface')
    call try_at(name, at, 'module', 'module')
    call try_at(name, at, 'procedure', 'procedure')
    call try_at(name, at, 'program', 'program')
    call try_at(name, at, 'select', 'select')
    call try_at(name, at, 'submodule', 'submodule')
    call try_at(name, at, 'subroutine', 'subroutine')
    call try_at(name, at, 'type', 'type')
    call try_at(name, at, 'where', 'where')
    call try_at(name, at, 'structure', 'structure')
  end subroutine find_end_word

  function is_known(name) result(answer)             ! a word at the start of a statement that begins with one of those above
    integer, intent(in) :: name
    logical :: answer
    integer :: length
    length = length_of(name)
    call find_word(name, 0)
    answer = best == length
    if (answer) answer = index(best_words(1:len_trim(best_words)), ' ') == 0           ! goto becomes go to
    if (best == length) return
    call find_end_word(name, 0)
    answer = best == length
    best = 0
    call try_at(name, 0, 'do', ' ')
    call try_at(name, 0, 'double', ' ')
    call try_at(name, 0, 'doubleprecision', ' ')
    call try_at(name, 0, 'doublecomplex', ' ')
    answer = answer .or. best == length
  end function is_known

  ! ------ Output

  subroutine put_symbol(code, t)
    integer, intent(in) :: code, t
    type(source_token) :: new
    new = old(t)
    new%kind = k_symbol
    new%value = code
    if (code == open_bracket .or. code == close_bracket) new%length = 2          ! as (/ and /) have
    new%suffix = 0
    call put_token(new)
  end subroutine put_symbol

  subroutine put_words(t, at, words)                 ! one or two words behind so many letters of the token t
    integer, intent(in) :: t, at
    character(len=*), intent(in) :: words
    character(len=1) :: letters(30)
    integer :: i, count, place
    type(source_token) :: new
    count = 0
    place = at
    do i = 1, len(words)
      if (words(i:i) /= ' ') then
        count = count + 1
        letters(count) = words(i:i)
      else if (count > 0) then
        new = old(t)
        call enter_name(spelling, letters(1:count), new%value)
        new%place = old(t)%place + place
        new%length = count
        new%suffix = 0
        call put_token(new)
        place = place + count
        count = 0
      end if
    end do
  end subroutine put_words

  subroutine put_rest(t, at)                         ! of the name t behind so many letters: 10i is a label and a name
    integer, intent(in) :: t, at
    character(len=1) :: letters(100)
    integer :: i, count, place, digit, start
    type(source_token) :: new
    new = old(t)
    start = spelling%first(old(t)%value) - 1
    place = at
    digit = 0
    new%value = 0
    do while (place < length_of((old(t)%value)))
      digit = index('0123456789', spelling%text%c(start + place + 1)) - 1
      if (digit < 0 .or. new%value > 99999) exit
      new%value = 10*new%value + digit
      place = place + 1
    end do
    new%suffix = 0
    if (place > at) then
      new%kind = k_integer
      new%place = old(t)%place + at
      new%length = place - at
      call put_token(new)
    end if
    count = 0
    do i = start + place + 1, start + length_of((old(t)%value))
      if (count == 100) exit
      count = count + 1
      letters(count) = spelling%text%c(i)
    end do
    if (count == 0) return
    new%kind = k_name
    call enter_name(spelling, letters(1:count), new%value)
    new%place = old(t)%place + place
    new%length = count
    call put_token(new)
  end subroutine put_rest

end module loose_statements
