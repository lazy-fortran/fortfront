! STRUCTURE, RECORD, UNION and MAP of DEC Fortran as derived types: the statements are written anew between their reading and the
! syntax. What stands in the same memory is known by marks between the components.
module old_structures
  use names, only: enter_text
  use fortran_tokens, only: source_token, token, tokens, statement, statements, spelling, symbol_code, put_token, begin_statement, &
                            remove_tokens, k_name, k_integer, k_text, k_symbol, k_end
  use messages, only: reject, accepts_all
  implicit none
  private
  public :: rewrite_structures, marks, mark_kind, mark_token, mark_owner
  public :: m_union, m_map, m_end_map, m_end_union

  integer, parameter :: m_union = 1, m_map = 2, m_end_map = 3, m_end_union = 4, m_structure = 5, m_end_structure = 6, m_record = 7
  integer, parameter :: mark_limit = 2000
  integer :: marks = 0
  integer :: mark_kind(mark_limit)
  integer :: mark_token(mark_limit)                  ! the next component has a later one
  integer :: mark_owner(mark_limit)                  ! the name of the type

  type(source_token), allocatable :: old(:)
  integer, allocatable :: first(:), label(:)         ! of the statements. An entry behind the last one is their end
  integer :: old_statements
  integer :: w_structure, w_endstructure, w_end, w_union, w_endunion, w_map, w_endmap, w_record, w_fill, w_type, w_sequence, &
             w_dimension, w_double, w_integer, w_print, w_character, w_if, w_namelist, w_reshape, w_endtype, w_contains, &
             w_is, w_rank
  integer :: colon, plus, minus, colons, comma, slash, open_paren, close_paren, equals, star, percent, open_bracket, close_bracket
  integer :: fillers = 0
  integer, parameter :: structure_limit = 2000
  integer :: structures = 0, structure(structure_limit), structure_type(structure_limit)

contains

  !> From this token and statement on
  subroutine rewrite_structures(start, start_statement)
    integer, intent(in) :: start, start_statement
    integer :: i, k, last
    logical :: is_in_type
    call enter_words()
    is_in_type = .false.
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
    call note_structures()
    call remove_tokens(start - 1, start_statement - 1)
    k = 1
    do while (k <= old_statements)
      i = meaning(k)
      if (i == m_structure) then
        call write_type(k)
        k = end_of(k)
      else if (i == m_record) then
        call write_record(k)
      else if (is_in_type .and. has_values(k)) then
        call write_component(k)
      else
        if (accepts_all) call note_type(k, is_in_type)
        call copy_statement(k)
      end if
      k = k + 1
    end do
    deallocate (old, first, label)
  end subroutine rewrite_structures

  subroutine note_type(k, is_in_type)                ! integer a(3) /3*1/ in TYPE is an extension of its own
    integer, intent(in) :: k
    logical, intent(inout) :: is_in_type
    integer :: t
    t = first(k)
    if (is_word(t, w_end) .or. is_word(t, w_endtype) .or. is_word(t, w_contains)) is_in_type = .false.
    if (is_word(t, w_type) .and. .not. is_symbol(t + 1, open_paren) .and. .not. is_word(t + 1, w_is)) is_in_type = .true.
  end subroutine note_type

  function has_values(k) result(answer)
    integer, intent(in) :: k
    logical :: answer
    integer :: t, depth
    answer = .false.
    depth = 0
    do t = first(k), first(k + 1) - 1
      if (is_symbol(t, open_paren)) depth = depth + 1
      if (is_symbol(t, close_paren)) depth = depth - 1
      if (depth == 0 .and. is_symbol(t, slash)) answer = .true.
      if (is_symbol(t, equals)) return
    end do
  end function has_values

  subroutine enter_words()
    call enter_text(spelling, 'structure', w_structure)
    call enter_text(spelling, 'endstructure', w_endstructure)
    call enter_text(spelling, 'end', w_end)
    call enter_text(spelling, 'union', w_union)
    call enter_text(spelling, 'endunion', w_endunion)
    call enter_text(spelling, 'map', w_map)
    call enter_text(spelling, 'endmap', w_endmap)
    call enter_text(spelling, 'record', w_record)
    call enter_text(spelling, 'fill', w_fill)
    call enter_text(spelling, 'type', w_type)
    call enter_text(spelling, 'endtype', w_endtype)
    call enter_text(spelling, 'contains', w_contains)
    call enter_text(spelling, 'is', w_is)
    call enter_text(spelling, 'rank', w_rank)
    colon = symbol_code(':', ' ')
    plus = symbol_code('+', ' ')
    minus = symbol_code('-', ' ')
    call enter_text(spelling, 'sequence', w_sequence)
    call enter_text(spelling, 'dimension', w_dimension)
    call enter_text(spelling, 'double', w_double)
    call enter_text(spelling, 'integer', w_integer)
    call enter_text(spelling, 'print', w_print)
    call enter_text(spelling, 'if', w_if)
    call enter_text(spelling, 'character', w_character)
    call enter_text(spelling, 'namelist', w_namelist)
    call enter_text(spelling, 'reshape', w_reshape)
    colons = symbol_code(':', ':')
    comma = symbol_code(',', ' ')
    slash = symbol_code('/', ' ')
    open_paren = symbol_code('(', ' ')
    close_paren = symbol_code(')', ' ')
    equals = symbol_code('=', ' ')
    star = symbol_code('*', ' ')
    percent = symbol_code('%', ' ')
    open_bracket = symbol_code('{', ' ')
    close_bracket = symbol_code('}', ' ')
  end subroutine enter_words

  function is_word(t, word) result(answer)
    integer, intent(in) :: t, word
    logical :: answer
    answer = t <= size(old)
    if (answer) answer = old(t)%kind == k_name .and. old(t)%value == word
  end function is_word

  function is_symbol(t, code) result(answer)
    integer, intent(in) :: t, code
    logical :: answer
    answer = t <= size(old)
    if (answer) answer = old(t)%kind == k_symbol .and. old(t)%value == code
  end function is_symbol

  function is_last(t) result(answer)
    integer, intent(in) :: t
    logical :: answer
    answer = t > size(old)
    if (.not. answer) answer = old(t)%kind == k_end
  end function is_last

  function meaning(k) result(m)                      ! of a statement, 0: another one
    integer, intent(in) :: k
    integer :: m, t
    m = 0
    t = first(k)
    if (t > size(old)) return
    if (is_word(t, w_structure) .and. (is_symbol(t + 1, slash) .or. is_nameless(k))) m = m_structure
    if (is_word(t, w_record) .and. is_symbol(t + 1, slash)) m = m_record
    if (is_word(t, w_union) .and. is_last(t + 1)) m = m_union
    if (is_word(t, w_map) .and. is_last(t + 1)) m = m_map
    if (is_word(t, w_endstructure) .and. is_last(t + 1)) m = m_end_structure
    if (is_word(t, w_endunion) .and. is_last(t + 1)) m = m_end_union
    if (is_word(t, w_endmap) .and. is_last(t + 1)) m = m_end_map
    if (.not. is_word(t, w_end)) return
    if (is_word(t + 1, w_structure) .and. is_last(t + 2)) m = m_end_structure
    if (is_word(t + 1, w_union) .and. is_last(t + 2)) m = m_end_union
    if (is_word(t + 1, w_map) .and. is_last(t + 2)) m = m_end_map
  end function meaning

  function is_nameless(k) result(answer)             ! structure a, b inside another one
    integer, intent(in) :: k
    logical :: answer
    answer = first(k) < size(old)
    if (answer) answer = old(first(k) + 1)%kind == k_name
    if (answer) answer = is_last(first(k) + 2) .or. is_symbol(first(k) + 2, comma) .or. is_symbol(first(k) + 2, open_paren)
  end function is_nameless

  function end_of(k) result(e)                       ! the statement END STRUCTURE
    integer, intent(in) :: k
    integer :: e, depth, m
    depth = 1
    e = k
    do while (depth > 0 .and. e < old_statements)
      e = e + 1
      m = meaning(e)
      if (m == m_structure) depth = depth + 1
      if (m == m_end_structure) depth = depth - 1
    end do
  end function end_of

  ! ------ Output

  subroutine put_name(name, t)                       ! at the place of token t
    integer, intent(in) :: name, t
    type(source_token) :: new
    new = old(t)
    new%kind = k_name
    new%value = name
    new%suffix = 0
    call put_token(new)
  end subroutine put_name

  subroutine put_symbol(code, t)
    integer, intent(in) :: code, t
    type(source_token) :: new
    new = old(t)
    new%kind = k_symbol
    new%value = code
    new%suffix = 0
    call put_token(new)
  end subroutine put_symbol

  subroutine end_here(t)
    integer, intent(in) :: t
    type(source_token) :: new
    new = old(t)
    new%kind = k_end
    new%value = 0
    new%length = 0
    new%suffix = 0
    call put_token(new)
  end subroutine end_here

  !> TYPE as an old word for PRINT: type *, a, type 10, a, type form, a and type group, also behind IF
  function prints(start, t) result(answer)
    integer, intent(in) :: start, t                  ! start: of the statement
    logical :: answer
    integer :: i
    answer = .false.
    if (.not. is_word(t, w_type) .or. is_last(t + 1)) return
    if (t > start) then
      if (.not. is_word(start, w_if) .or. .not. is_symbol(t - 1, close_paren)) return
    end if
    answer = old(t + 1)%kind == k_text .or. old(t + 1)%kind == k_integer .or. is_symbol(t + 1, star)
    if (answer .or. old(t + 1)%kind /= k_name) return
    answer = is_symbol(t + 2, comma)
    if (answer .or. .not. is_last(t + 2)) return
    do i = 1, old_statements                         ! the name of a namelist group
      if (is_word(first(i), w_namelist) .and. is_symbol(first(i) + 1, slash)) then
        if (old(first(i) + 2)%value == old(t + 1)%value) answer = .true.
      end if
    end do
  end function prints

  subroutine copy_statement(k)
    integer, intent(in) :: k
    integer :: t
    call begin_statement((label(k)))
    do t = first(k), first(k + 1) - 1
      if (prints(first(k), t)) then
        call put_name(w_print, t)
        cycle
      end if
      call copy_token(t)
    end do
  end subroutine copy_statement

  !> The types get names of their own, because variables can have those of the structures
  subroutine note_structures()
    integer :: k, name
    do k = 1, old_statements
      if (meaning(k) /= m_structure .or. structures == structure_limit) cycle
      if (.not. is_symbol(first(k) + 1, slash)) cycle
      if (old(first(k) + 2)%kind /= k_name) cycle      ! refused later
      name = old(first(k) + 2)%value
      structures = structures + 1
      structure(structures) = name
      call joined_name('structure$', name, structure_type(structures))
      if (has_union(k)) call joined_name('union$', name, structure_type(structures))
    end do
  end subroutine note_structures

  function has_union(k) result(answer)               ! not in the structures inside
    integer, intent(in) :: k
    logical :: answer
    integer :: i, last
    answer = .false.
    last = end_of(k)
    i = k + 1
    do while (i < last)
      if (meaning(i) == m_union) answer = .true.
      if (meaning(i) == m_structure) i = end_of(i)
      i = i + 1
    end do
  end function has_union

  subroutine find_type(name, type)                   ! of a structure, which can come from a module in another file
    integer, intent(in) :: name
    integer, intent(out) :: type
    integer :: i
    do i = structures, 1, -1
      if (structure(i) == name) then
        type = structure_type(i)
        return
      end if
    end do
    call joined_name('structure$', name, type)
  end subroutine find_type

  subroutine joined_name(text, name, new)
    character(len=*), intent(in) :: text
    integer, intent(in) :: name
    integer, intent(out) :: new
    character(len=300) :: words
    integer :: i, n
    words = text
    n = len(text)
    do i = spelling%first(name), spelling%first(name + 1) - 1
      n = n + 1
      words(n:n) = spelling%text%c(i)
    end do
    call enter_text(spelling, words(1:n), new)
  end subroutine joined_name

  subroutine copy_token(t)                           ! type(s) can stand for record /s/
    integer, intent(in) :: t
    integer :: i
    if (t > 2 .and. old(t)%kind == k_name .and. is_symbol(t + 1, close_paren)) then
      if (is_symbol(t - 1, open_paren) .and. is_word(t - 2, w_type)) then
        do i = structures, 1, -1
          if (structure(i) == old(t)%value) then
            if (defines_type(old(t)%value)) exit
            call put_name(structure_type(i), t)
            return
          end if
        end do
      end if
    end if
    call put_token(old(t))
  end subroutine copy_token

  function defines_type(name) result(answer)         ! as another file can, where a structure of this name is not meant
    integer, intent(in) :: name
    logical :: answer
    integer :: k, t
    answer = .false.
    do k = 1, old_statements
      if (.not. is_word(first(k), w_type)) cycle
      t = first(k) + 1
      if (is_symbol(t, open_paren)) cycle
      do while (.not. (is_last(t) .or. is_symbol(t, colons)))
        t = t + 1
      end do
      if (is_last(t)) t = first(k)
      if (is_word(t + 1, name)) answer = .true.
    end do
  end function defines_type

  subroutine type_name(k, name)                      ! of STRUCTURE
    integer, intent(in) :: k
    integer, intent(out) :: name
    if (is_symbol(first(k) + 1, slash)) then
      call find_type(old(first(k) + 2)%value, name)
    else
      call own_name('structure$at$', first(k), name)
      if (has_union(k)) call own_name('union$at$', first(k), name)
    end if
  end subroutine type_name

  subroutine own_name(text, number, name)            ! that no program has
    character(len=*), intent(in) :: text
    integer, intent(in) :: number
    integer, intent(out) :: name
    character(len=30) :: words
    integer :: n, i, digits
    words = text
    n = number
    digits = 1
    do while (n > 9)
      n = n/10
      digits = digits + 1
    end do
    n = number
    do i = len(text) + digits, len(text) + 1, -1
      words(i:i) = achar(48 + mod(n, 10))
      n = n/10
    end do
    call enter_text(spelling, words(1:len(text) + digits), name)
  end subroutine own_name

  !> The type of STRUCTURE. The types of the structures in it stand in front of it
  recursive subroutine write_type(k)
    integer, intent(in) :: k
    integer :: last, i, m, t, name, owner
    last = end_of(k)
    t = first(k)
    if (is_symbol(t + 1, slash)) then
      if (old(t + 2)%kind /= k_name .or. .not. is_symbol(t + 3, slash)) then
        call copy_statement(k)                       ! the syntax reports it
        return
      end if
    end if
    i = k + 1
    do while (i < last)
      if (meaning(i) == m_structure) then
        call write_type(i)
        i = end_of(i)
      end if
      i = i + 1
    end do
    call type_name(k, name)
    call begin_statement(0)
    call put_name(w_type, t)
    call put_symbol(colons, t)
    call put_name(name, t)
    owner = tokens
    call end_here(t)
    call begin_statement(0)
    call put_name(w_sequence, t)
    call end_here(t)
    i = k + 1
    do while (i < last)
      m = meaning(i)
      select case (m)
      case (m_structure)
        call type_name(i, name)
        t = first(i) + 1
        if (is_symbol(t, slash)) t = t + 3
        call write_objects(name, t, first(i))
        i = end_of(i)
      case (m_record)
        call write_record(i)
      case (m_union, m_map, m_end_map, m_end_union)
        call add_mark(m, owner, first(i))
      case default
        call write_component(i)
      end select
      i = i + 1
    end do
    t = first(last)
    call begin_statement(0)
    call put_name(w_end, t)
    call put_name(w_type, t)
    call end_here(t)
  end subroutine write_type

  subroutine add_mark(kind, owner, t)
    integer, intent(in) :: kind, owner, t
    if (marks == mark_limit) then
      call begin_statement(0)
      call put_token(old(t))
      call reject(tokens, 'too many parts of unions')
    end if
    marks = marks + 1
    mark_kind(marks) = kind
    mark_token(marks) = tokens
    mark_owner(marks) = owner
  end subroutine add_mark

  subroutine write_record(k)                         ! record /s/ a, b(3), /t/ c
    integer, intent(in) :: k
    integer :: t, start, name
    t = first(k) + 1
    do while (is_symbol(t, slash))
      start = t
      if (old(t + 1)%kind /= k_name .or. .not. is_symbol(t + 2, slash)) then
        call copy_statement(k)
        return
      end if
      call find_type(old(t + 1)%value, name)
      t = t + 3
      call write_objects(name, t, start)
      do while (.not. is_last(t) .and. .not. is_symbol(t, slash))
        t = t + 1
      end do
    end do
  end subroutine write_record

  subroutine write_objects(name, from, t)            ! type(name) :: what stands from here on, up to a slash
    integer, intent(in) :: name, from, t
    integer :: i
    call begin_statement(0)
    call put_name(w_type, t)
    call put_symbol(open_paren, t)
    call put_name(name, t)
    call put_symbol(close_paren, t)
    call put_symbol(colons, t)
    i = from
    do while (.not. is_last(i) .and. .not. is_symbol(i, slash))
      if (.not. (is_symbol(i, comma) .and. is_symbol(i + 1, slash))) call put_token(old(i))
      i = i + 1
    end do
    call end_here(t)
  end subroutine write_objects

  subroutine write_component(k)                      ! integer a(3) /1, 2*5/, %fill
    integer, intent(in) :: k
    integer :: t, last, depth, value, name, type_end
    logical :: has_colons, is_array, has_value
    call begin_statement((label(k)))
    last = first(k + 1) - 1
    has_colons = .false.
    is_array = .false.
    type_end = 0
    depth = 0
    do t = first(k), last
      if (is_symbol(t, open_paren)) depth = depth + 1
      if (is_symbol(t, close_paren)) depth = depth - 1
      if (depth == 0 .and. type_end == 0 .and. (is_symbol(t, colons) .or. is_symbol(t, comma))) type_end = t - 1
      if (is_symbol(t, colons) .and. depth == 0) has_colons = .true.
      if (is_word(t, w_dimension)) is_array = .true.
    end do
    is_array = is_array .and. has_colons
    t = first(k)
    if (.not. has_colons) then
      call copy_type(t)
      type_end = t - 1
      call put_symbol(colons, t)
    end if
    if (is_word(first(k), w_character)) type_end = 0 ! character*8 cannot stand in [ ]
    has_value = .false.
    do while (t <= last)
      if (is_symbol(t, open_paren)) depth = depth + 1
      if (is_symbol(t, close_paren)) depth = depth - 1
      if (depth == 0 .and. is_symbol(t, comma)) has_value = .false.
      if (is_symbol(t, equals)) has_value = .true.
      if (is_symbol(t, percent) .and. is_word(t + 1, w_fill) .and. .not. has_value) then
        fillers = fillers + 1
        call own_name('fill$', fillers, name)
        call put_name(name, t)
        t = t + 2
      else if (depth == 0 .and. is_symbol(t, slash) .and. .not. has_value) then
        value = t + 1
        t = value
        do while (t < last .and. .not. is_symbol(t, slash))
          t = t + 1
        end do
        call write_values(first(k), type_end, value, t - 1, is_array .or. is_symbol(value - 2, close_paren))
        t = t + 1
      else
        call put_token(old(t))
        t = t + 1
      end if
    end do
  end subroutine write_component

  subroutine copy_type(t)                            ! t: behind it
    integer, intent(inout) :: t
    integer :: depth
    if (is_word(t, w_double)) then
      call put_token(old(t))
      t = t + 1
    end if
    call put_token(old(t))
    t = t + 1
    if (is_symbol(t, star)) then
      call put_token(old(t))
      t = t + 1
      if (.not. is_symbol(t, open_paren)) then
        call put_token(old(t))
        t = t + 1
        if (is_symbol(t, comma)) t = t + 1           ! character*8, a
        return
      end if
    end if
    if (.not. is_symbol(t, open_paren)) return
    depth = 0
    do while (.not. is_last(t))
      if (is_symbol(t, open_paren)) depth = depth + 1
      if (is_symbol(t, close_paren)) depth = depth - 1
      call put_token(old(t))
      t = t + 1
      if (depth == 0) return
    end do
  end subroutine copy_type

  !> The bounds in front of the values: a(2, 3) /6*0/
  subroutine find_dimensions(last, start, dimensions)
    integer, intent(in) :: last                      ! the token )
    integer, intent(out) :: start, dimensions        ! start: the token (
    integer :: depth
    dimensions = 0
    start = last
    if (.not. is_symbol(last, close_paren)) return
    dimensions = 1
    depth = 1
    do while (depth > 0 .and. start > 1)
      start = start - 1
      if (is_symbol(start, close_paren)) depth = depth + 1
      if (is_symbol(start, open_paren)) depth = depth - 1
      if (depth == 1 .and. is_symbol(start, comma)) dimensions = dimensions + 1
    end do
  end subroutine find_dimensions

  !> The texts between two slashes. 3*0 is 0, 0, 0. Array values begin with the type, whose last token is type_end
  subroutine write_values(type_start, type_end, from, to, is_array)
    integer, intent(in) :: type_start, type_end, from, to
    logical, intent(in) :: is_array
    integer :: t, behind, depth, count, i, j, repeats, start, dimensions
    call put_symbol(equals, from - 1)
    call find_dimensions(from - 2, start, dimensions)
    if (dimensions > 1) then
      call put_name(w_reshape, from - 1)
      call put_symbol(open_paren, from - 1)
    end if
    if (is_array) call put_symbol(open_bracket, from - 1)
    if (is_array .and. type_end > 0) then
      do t = type_start, type_end
        call put_token(old(t))
      end do
      call put_symbol(colons, from - 1)
    end if
    t = from
    do while (t <= to)
      count = 1
      if (old(t)%kind == k_integer .and. is_symbol(t + 1, star) .and. t + 1 < to) then
        count = old(t)%value
        t = t + 2
      end if
      repeats = 0                                    ! n*0 with a named constant is (0, integer :: i=1, n)
      if (old(t)%kind == k_name .and. is_symbol(t + 1, star) .and. t + 1 < to) then
        repeats = t
        t = t + 2
        call put_symbol(open_paren, t)
      end if
      behind = t
      depth = 0
      do while (behind <= to)
        if (is_symbol(behind, open_paren)) depth = depth + 1
        if (is_symbol(behind, close_paren)) depth = depth - 1
        if (depth == 0 .and. is_symbol(behind, comma)) exit
        behind = behind + 1
      end do
      do i = 1, count
        if (i > 1) call put_symbol(comma, t)
        do j = t, behind - 1
          call put_token(old(j))
        end do
      end do
      if (repeats > 0) call end_repeats(repeats)
      if (behind <= to) call put_token(old(behind))
      t = behind + 1
    end do
    if (is_array) call put_symbol(close_bracket, from - 1)
    if (dimensions < 2) return
    call put_symbol(comma, from - 1)
    call put_symbol(open_bracket, from - 1)
    t = start + 1
    do while (t <= from - 3)
      call write_size(t)
    end do
    call put_symbol(close_bracket, from - 1)
    call put_symbol(close_paren, from - 1)
  end subroutine write_values

  subroutine write_size(t)                           ! 0:12 is (12) - (0) + rank([12]). Afterwards t is behind it
    integer, intent(inout) :: t
    integer :: i, behind, middle, depth
    behind = t
    middle = 0
    depth = 0
    do while (.not. is_last(behind))
      if (is_symbol(behind, open_paren)) depth = depth + 1
      if (is_symbol(behind, close_paren)) depth = depth - 1
      if (depth < 0 .or. depth == 0 .and. is_symbol(behind, comma)) exit
      if (depth == 0 .and. is_symbol(behind, colon)) middle = behind
      behind = behind + 1
    end do
    if (middle > 0) call put_symbol(open_paren, t)
    do i = max(t, middle + 1), behind - 1
      call put_token(old(i))
    end do
    if (middle > 0) then
      call put_symbol(close_paren, t)
      call put_symbol(minus, t)
      call put_symbol(open_paren, t)
      do i = t, middle - 1
        call put_token(old(i))
      end do
      call put_symbol(close_paren, t)
      call put_symbol(plus, t)
      call put_name(w_rank, t)                       ! 1. A number needs its digits in the source
      call put_symbol(open_paren, t)
      call put_symbol(open_bracket, t)
      do i = middle + 1, behind - 1
        call put_token(old(i))
      end do
      call put_symbol(close_bracket, t)
      call put_symbol(close_paren, t)
    end if
    if (is_symbol(behind, comma)) call put_symbol(comma, t)
    t = behind + 1
  end subroutine write_size

  subroutine end_repeats(t)                          ! t: the name with the number of values
    integer, intent(in) :: t
    integer :: name
    call put_symbol(comma, t)
    call put_name(w_integer, t)
    call put_symbol(colons, t)
    call own_name('repeat$', t, name)
    call put_name(name, t)
    call put_symbol(equals, t)
    call put_token(old(t))                           ! n/n is 1
    call put_symbol(slash, t)
    call put_token(old(t))
    call put_symbol(comma, t)
    call put_token(old(t))
    call put_symbol(close_paren, t)
  end subroutine end_repeats

end module old_structures
