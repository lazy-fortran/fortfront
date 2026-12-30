! The first END statement that does not fit to what is open, or has another name. The syntax only finds that some statement is not
! possible, often far behind it. This is called for programs that are wrong, and in doubt it finds nothing.
module construct_ends
  use names, only: enter_text
  use fortran_tokens, only: token, tokens, statement, spelling, symbol_code, k_name, k_integer, k_symbol, k_end
  use messages, only: newest_standard
  implicit none
  private
  public :: find_wrong_end

  integer, parameter :: c_do = 1, c_if = 2, c_select = 3, c_where = 4, c_forall = 5, c_block = 6, c_associate = 7, c_critical = 8, &
                        c_team = 9, c_interface = 10, c_type = 11, c_enum = 12, c_program = 13, c_module = 14, c_submodule = 15, &
                        c_subroutine = 16, c_function = 17, c_procedure = 18, kinds = 18
  character(len=10), parameter :: text(kinds) = &
    ['do        ', 'if        ', 'select    ', 'where     ', 'forall    ', 'block     ', 'associate ', 'critical  ', &
     'team      ', 'interface ', 'type      ', 'enum      ', 'program   ', 'module    ', 'submodule ', 'subroutine', &
     'function  ', 'procedure ']
  character(len=13), parameter :: end_text(kinds) = &
    ['enddo        ', 'endif        ', 'endselect    ', 'endwhere     ', 'endforall    ', 'endblock     ', 'endassociate ', &
     'endcritical  ', 'endteam      ', 'endinterface ', 'endtype      ', 'endenum      ', 'endprogram   ', 'endmodule    ', &
     'endsubmodule ', 'endsubroutine', 'endfunction  ', 'endprocedure ']
  integer :: word(kinds), joined(kinds)              ! do and enddo
  integer :: w_end, w_then, w_change, w_abstract, w_contains, w_data, w_is, w_case, w_type, w_rank
  integer :: colon, comma, equals, colons, open_paren, close_paren
  integer, parameter :: depth_limit = 200
  integer :: open_kind(depth_limit), open_name(depth_limit), open_label(depth_limit), depth

contains

  subroutine find_wrong_end(first, last, n)          ! statements. n = 0: there is none
    integer, intent(in) :: first, last
    integer, intent(out) :: n
    integer :: i, kind, name, label
    logical :: fits
    call enter_words()
    depth = 0
    n = 0
    do i = first, last
      call read_end((statement(i)%first), kind, name)
      if (kind >= 0) then
        call close_one(kind, name, fits)
        if (.not. fits) n = i
      else if (is_word((statement(i)%first), w_contains) .and. newest_standard < 2008 .and. i < last) then
        call read_end((statement(i + 1)%first), kind, name)
        if (kind >= 0 .and. is_last(statement(i)%first + 1)) n = i
        if (n > 0 .and. kind == c_type) n = i + 1
      else
        call read_begin((statement(i)%first), kind, name, label)
        if (kind > 0) then
          if (depth == depth_limit) return
          depth = depth + 1
          open_kind(depth) = kind
          open_name(depth) = name
          open_label(depth) = label
        end if
      end if
      if (n > 0) return
      call close_labelled((statement(i)%label))
    end do
  end subroutine find_wrong_end

  subroutine enter_words()
    integer :: i, k
    do k = 1, kinds
      i = 10
      do while (text(k)(i:i) == ' ')
        i = i - 1
      end do
      call enter_text(spelling, text(k)(1:i), word(k))
      call enter_text(spelling, end_text(k)(1:i + 3), joined(k))
    end do
    call enter_text(spelling, 'end', w_end)
    call enter_text(spelling, 'then', w_then)
    call enter_text(spelling, 'change', w_change)
    call enter_text(spelling, 'abstract', w_abstract)
    call enter_text(spelling, 'contains', w_contains)
    call enter_text(spelling, 'data', w_data)
    call enter_text(spelling, 'is', w_is)
    call enter_text(spelling, 'case', w_case)
    call enter_text(spelling, 'type', w_type)
    call enter_text(spelling, 'rank', w_rank)
    colon = symbol_code(':', ' ')
    comma = symbol_code(',', ' ')
    equals = symbol_code('=', ' ')
    colons = symbol_code(':', ':')
    open_paren = symbol_code('(', ' ')
    close_paren = symbol_code(')', ' ')
  end subroutine enter_words

  function is_word(t, w) result(answer)
    integer, intent(in) :: t, w
    logical :: answer
    answer = .false.
    if (t <= tokens) answer = token(t)%kind == k_name .and. token(t)%value == w
  end function is_word

  function is_symbol(t, code) result(answer)
    integer, intent(in) :: t, code
    logical :: answer
    answer = .false.
    if (t <= tokens) answer = token(t)%kind == k_symbol .and. token(t)%value == code
  end function is_symbol

  function is_last(t) result(answer)
    integer, intent(in) :: t
    logical :: answer
    answer = t > tokens
    if (.not. answer) answer = token(t)%kind == k_end
  end function is_last

  function behind_parentheses(t) result(b)           ! t: the first one
    integer, intent(in) :: t
    integer :: b, level
    level = 0
    b = t
    do while (.not. is_last(b))
      if (is_symbol(b, open_paren)) level = level + 1
      if (is_symbol(b, close_paren)) level = level - 1
      b = b + 1
      if (level == 0) return
    end do
  end function behind_parentheses

  ! kind = -1: another statement, 0: only END. name = 0: none, -1: not known
  subroutine read_end(t, kind, name)
    integer, intent(in) :: t
    integer, intent(out) :: kind, name
    integer :: i, k
    kind = -1
    name = 0
    if (is_word(t, w_end) .and. is_last(t + 1)) kind = 0
    if (kind == 0) return
    i = t + 1
    do k = 1, kinds
      if (is_word(t, joined(k))) kind = k
      if (is_word(t, w_end) .and. is_word(t + 1, word(k))) then
        kind = k
        i = t + 2
      end if
    end do
    if (kind < 0) return
    if (is_symbol(i, equals) .or. is_symbol(t + 1, open_paren) .and. kind /= c_team) kind = -1
    if (kind == c_block .and. is_word(i, w_data)) kind = -1
    if (kind == c_interface) name = -1
    if (kind < 0 .or. name < 0) return
    if (kind == c_team .and. is_symbol(i, open_paren)) i = behind_parentheses(i)
    if (is_last(i)) return
    if (token(i)%kind == k_name .and. is_last(i + 1)) then
      name = token(i)%value
    else
      name = -1
    end if
  end subroutine read_end

  subroutine read_begin(start, kind, name, label)    ! kind = 0: nothing begins
    integer, intent(in) :: start
    integer, intent(out) :: kind, name, label
    integer :: t, i, k, b
    kind = 0
    name = 0
    label = 0
    t = start
    if (is_last(t) .or. is_symbol(t + 1, equals)) return
    if (token(t)%kind == k_name .and. is_symbol(t + 1, colon)) then
      name = token(t)%value
      t = t + 2
    end if
    do k = 1, c_associate
      if (is_word(t, word(k))) kind = k
    end do
    if (is_word(t, word(c_critical))) kind = c_critical
    b = t + 1
    if (is_symbol(b, open_paren)) b = behind_parentheses(b)
    select case (kind)
    case (c_do)
      if (is_last(t + 1)) return
      if (token(t + 1)%kind == k_integer) then
        label = statement_label(t + 1)
      end if
      return
    case (c_if)
      if (.not. (is_word(b, w_then) .and. is_last(b + 1))) kind = 0
      return
    case (c_select)
      if (.not. (is_word(t + 1, w_case) .or. is_word(t + 1, w_type) .or. is_word(t + 1, w_rank))) kind = 0
      return
    case (c_where, c_forall, c_associate)
      if (.not. (is_symbol(t + 1, open_paren) .and. is_last(b))) kind = 0
      return
    case (c_block, c_critical)
      if (.not. is_last(b)) kind = 0
      return
    end select
    if (is_word(t, w_change) .and. is_word(t + 1, word(c_team))) kind = c_team
    if (kind > 0 .or. name > 0) return
    if (is_word(t, word(c_interface)) .or. is_word(t, w_abstract) .and. is_word(t + 1, word(c_interface))) kind = c_interface
    if (is_word(t, word(c_enum)) .and. is_symbol(t + 1, comma)) kind = c_enum
    if (kind > 0) return
    i = t + 1
    if (is_word(t, word(c_type)) .and. .not. (is_symbol(i, open_paren) .or. is_word(i, w_is))) then
      kind = c_type
      do while (.not. (is_last(i) .or. is_symbol(i, colons)))
        i = i + 1
      end do
      if (is_last(i)) i = t
      if (.not. is_last(i + 1)) name = token(i + 1)%value
      return
    end if
    if (is_word(t, word(c_program)) .or. is_word(t, word(c_module)) .or. is_word(t, word(c_submodule))) then
      if (is_word(t, word(c_module)) .and. is_word(t + 1, word(c_procedure))) then
        if (depth > 0) then
          if (open_kind(depth) == c_interface) return
        end if
        kind = c_procedure
        i = t + 2
      else
        if (is_word(t, word(c_program))) kind = c_program
        if (is_word(t, word(c_module))) kind = c_module
        if (is_word(t, word(c_submodule))) then
          kind = c_submodule
          i = b
        end if
      end if
      if (is_last(i + 1) .and. .not. is_last(i)) name = token(i)%value
      if (name > 0) return
      kind = 0                                       ! module subroutine s(...)
    end if
    i = t
    do while (.not. is_last(i))                      ! prefixes such as pure real(8) function f(x)
      if (is_symbol(i, open_paren)) then
        i = behind_parentheses(i)
        cycle
      end if
      if (is_symbol(i, equals) .or. is_symbol(i, comma) .or. is_symbol(i, colons)) return
      if ((is_word(i, word(c_subroutine)) .or. is_word(i, word(c_function))) .and. .not. is_last(i + 1)) then
        if (token(i + 1)%kind == k_name .and. (is_last(i + 2) .or. is_symbol(i + 2, open_paren))) then
          kind = c_function
          if (is_word(i, word(c_subroutine))) kind = c_subroutine
          name = token(i + 1)%value
          return
        end if
      end if
      i = i + 1
    end do
  end subroutine read_begin

  function statement_label(t) result(label)
    integer, intent(in) :: t
    integer :: label
    label = int(token(t)%value)
  end function statement_label

  subroutine close_one(kind, name, fits)
    integer, intent(in) :: kind, name
    logical, intent(out) :: fits
    fits = .true.
    if (depth == 0) return                           ! a main program without PROGRAM
    if (kind == 0) then
      fits = open_kind(depth) >= c_program
      if (newest_standard < 2008 .and. depth > 1 .and. open_kind(depth) >= c_subroutine) then
        if (open_kind(depth - 1) >= c_program) fits = .false.                ! that of an inner procedure says what it ends
      end if
    else
      fits = kind == open_kind(depth)
      if (fits .and. name >= 0) then
        if (kind < c_interface) fits = name == open_name(depth)
        if (kind > c_interface .and. name > 0) fits = name == open_name(depth)
      end if
    end if
    depth = depth - 1
  end subroutine close_one

  subroutine close_labelled(label)                   ! DO 10 ends with statement 10, which can be CONTINUE
    integer, intent(in) :: label
    if (label == 0) return
    do while (depth > 0)
      if (open_kind(depth) /= c_do .or. open_label(depth) /= label) return
      depth = depth - 1
    end do
  end subroutine close_labelled

end module construct_ends
