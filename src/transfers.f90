! The statements for input and output: the types of their specifiers, and what can be read or written.
module transfers
  use, intrinsic :: iso_fortran_env, only: int64
  use loop_calls, only: note_change
  use tree, only: e_intrinsic
  use array_sizes, only: count_elements
  use fortran_tokens, only: spelling, token, k_integer, k_name, k_symbol, symbol_code, reads_structures, takes_any_boz
  use names, only: enter_text
  use messages, only: object_to, reject, need_standard, need_extension, is_extended, default_integer
  use tree, only: new_node, e_parentheses, node, e_name, e_literal, e_implied_do, e_element
  use rule_numbers, only: r_io_control_spec, r_input_item, r_output_item, r_io_unit, r_format, r_file_unit_number, &
    r_inquire_stmt, r_read_stmt, &
                          r_open_stmt, &
                          r_write_stmt
  use symbols, only: symbol, types, entry, scope, current_scope, find, s_group, s_component, b_integer, &
                     b_character, b_logical, b_derived, &
                     get_type, b_any, b_nothing, b_procedure, b_typeless, sees_unknown, a_assumed
  use part_checks, only: check_whole
  use references, only: is_variable, is_in_pure, find_component, is_hidden, is_unknown
  use expression_types, only: find_types, find_items
  use labels, only: use_label, wait_for_labels
  use transfer_checks, only: check_transfer, names_variable
  implicit none
  private
  public :: open_transfers, find_transfer, is_given

  integer, parameter :: specifiers = 60
  integer :: word(specifiers), base(specifiers), defined
  logical :: is_result(specifiers)                   ! it is given a value
  integer :: defined_transfer(4)
  logical :: is_reading = .false.
  integer :: w_id, w_carriagecontrol, w_share, w_shared, w_noshared, w_readonly

contains

  subroutine open_transfers()                        ! before the tokens are read
    defined = 0
    call add('iostat', b_integer, .true.)
    call add('size', b_integer, .true.)
    call add('newunit', b_integer, .true.)
    call add('number', b_integer, .true.)
    call add('nextrec', b_integer, .true.)
    call add('exist', b_logical, .true.)
    call add('named', b_logical, .true.)
    call add('opened', b_logical, .true.)
    call add('pending', b_logical, .true.)
    call add('iomsg', b_character, .true.)
    call add('unit', b_integer, .false.)
    call add('id', b_integer, .false.)
    w_id = word(defined)
    call add('file', b_character, .false.)
    call add('rec', b_integer, .false.)
    call add('recl', b_integer, .false.)
    call add('pos', b_integer, .false.)
    call add('access', b_character, .false.)
    call add('action', b_character, .false.)
    call add('advance', b_character, .false.)
    call add('asynchronous', b_character, .false.)
    call add('blank', b_character, .false.)
    call add('decimal', b_character, .false.)
    call add('delim', b_character, .false.)
    call add('direct', b_character, .false.)
    call add('encoding', b_character, .false.)
    call add('form', b_character, .false.)
    call add('formatted', b_character, .false.)
    call add('leading_zero', b_character, .false.)
    call add('name', b_character, .false.)
    call add('pad', b_character, .false.)
    call add('position', b_character, .false.)
    call add('read', b_character, .false.)
    call add('readwrite', b_character, .false.)
    call add('round', b_character, .false.)
    call add('sequential', b_character, .false.)
    call add('sign', b_character, .false.)
    call add('status', b_character, .false.)
    call add('stream', b_character, .false.)
    call add('unformatted', b_character, .false.)
    call add('write', b_character, .false.)
    call add('convert', b_character, .false.)
    call add('carriagecontrol', b_character, .false.)
    w_carriagecontrol = word(defined)
    call add('share', b_character, .false.)
    w_share = word(defined)
    call enter_text(spelling, 'shared', w_shared)
    call enter_text(spelling, 'noshared', w_noshared)
    call enter_text(spelling, 'readonly', w_readonly)
    call enter_text(spelling, 'read(formatted)', defined_transfer(1))
    call enter_text(spelling, 'read(unformatted)', defined_transfer(2))
    call enter_text(spelling, 'write(formatted)', defined_transfer(3))
    call enter_text(spelling, 'write(unformatted)', defined_transfer(4))
  end subroutine open_transfers

  subroutine add(text, type, result)
    character(len=*), intent(in) :: text
    integer, intent(in) :: type
    logical, intent(in) :: result
    defined = defined + 1
    call enter_text(spelling, text, word(defined))
    base(defined) = type
    is_result(defined) = result
  end subroutine add

  subroutine find_transfer(n)
    integer, intent(in) :: n
    integer :: child, i
    logical :: is_internal, has_unit
    is_internal = .false.
    has_unit = .false.
    is_reading = node(n)%kind == r_read_stmt
    child = node(n)%child
    if (is_reading .and. is_extended .and. child > 0) then
      if (is_unit_alone(child)) then                 ! read (5), x
        call new_node(r_io_control_spec, node(child)%token, i)
        node(i)%child = child
        node(i)%next = node(child)%next
        node(child)%next = 0
        node(child)%kind = r_io_unit
        node(child)%child = node(node(child)%child)%child
        node(n)%child = i
        child = i
      end if
    end if
    if (child > 0) call check_specifiers(n)
    do while (child > 0)
      if (node(child)%kind == r_input_item .or. node(child)%kind == r_output_item) then
        call find_item((node(child)%child), node(child)%kind == r_input_item)
      else if (node(child)%kind == r_format) then    ! print
        call find_format(child)
      else if (node(child)%kind == r_io_unit .or. node(child)%kind == r_file_unit_number) then
        call find_unit(child, is_internal)
      else if (node(child)%kind >= e_name) then
        call find_types(child)
        call need(child, b_integer)
        if (node(n)%kind == r_inquire_stmt .and. types(node(child)%type)%kind /= default_integer) &
          call need_standard(node(child)%token, 2003, 'a length had the usual kind')
      else
        if (node(child)%child > 0) then
          if (node(node(child)%child)%kind == r_io_unit) then
            if (has_unit) node(node(child)%child)%kind = r_format        ! the second specifier without a name
            has_unit = .true.
          end if
        end if
        call find_specifier(child, (node(n)%kind), is_internal)
      end if
      child = node(child)%next
    end do
    call check_transfer(n)
    if (is_in_pure(0) .and. .not. is_internal) call reject(node(n)%token, 'no input and output in a pure procedure')
  end subroutine find_transfer

  function is_unit_alone(n) result(answer)           ! the format is an integer in parentheses
    integer, intent(in) :: n
    logical :: answer
    integer :: e
    answer = .false.
    if (node(n)%kind /= r_format .or. node(n)%child == 0) return
    e = node(n)%child
    if (node(e)%kind /= e_parentheses) return
    call find_types(e)
    answer = types(node(e)%type)%base == b_integer .and. node(e)%rank == 0
  end function is_unit_alone

  !> No specifier twice. readonly, shared and noshared of DEC stand alone, and look like the number of a file
  subroutine check_specifiers(n)
    integer, intent(in) :: n
    integer :: child, other, name
    child = node(n)%child
    do while (child > 0)
      if (node(child)%kind == r_input_item .or. node(child)%kind == r_output_item) return
      name = specifier_name(child, node(n)%kind == r_open_stmt)
      if (name == w_share .or. name == w_carriagecontrol .or. name == w_readonly) then
        if (.not. reads_structures) call reject(node(child)%token, 'an extension of DEC')
        if (.not. is_named(node(child)%token)) node(child)%child = 0
      end if
      other = node(n)%child
      do while (other /= child .and. name > 0)
        if (specifier_name(other, node(n)%kind == r_open_stmt) == name) call reject(node(child)%token, 'given twice')
        other = node(other)%next
      end do
      child = node(child)%next
    end do
  end subroutine check_specifiers

  function specifier_name(n, is_open) result(name)   ! 0: a value without a name
    integer, intent(in) :: n
    logical, intent(in) :: is_open
    integer :: name
    name = token(node(n)%token)%value
    if (is_named(node(n)%token)) return
    if (token(node(n)%token)%kind /= k_name) name = 0          ! the value of a number could be the code of such a word
    if (is_open .and. (name == w_shared .or. name == w_noshared)) name = w_share
    if (.not. is_open .or. (name /= w_share .and. name /= w_readonly)) name = 0
  end function specifier_name

  function is_named(t) result(answer)
    integer, intent(in) :: t
    logical :: answer
    answer = token(t + 1)%value == symbol_code('=', ' ') .and. token(t + 1)%kind == k_symbol
  end function is_named

  subroutine need(n, wanted)                         ! one value of a type
    integer, intent(in) :: n, wanted
    if (is_unknown(n)) return
    if (types(node(n)%type)%base /= wanted) then
      if (wanted == b_integer) call reject(node(n)%token, 'needs an integer')
      if (wanted == b_logical) call reject(node(n)%token, 'needs a logical value')
      call reject(node(n)%token, 'needs a text')
    end if
    if (node(n)%rank > 0) call reject(node(n)%token, 'needs one value')
    if (wanted == b_character .and. types(node(n)%type)%kind > 1) call reject(node(n)%token, 'needs a text of the usual kind')
  end subroutine need

  subroutine find_specifier(n, statement_kind, is_internal)
    integer, intent(in) :: n, statement_kind
    logical, intent(inout) :: is_internal
    integer :: child, i, name
    child = node(n)%child
    if (child == 0) return
    if (node(child)%kind == r_io_unit .or. node(child)%kind == r_file_unit_number) then
      call find_unit(child, is_internal)
    else if (node(child)%kind == r_format) then
      call find_format(child)
    else if (node(child)%kind == 0) then             ! err=10, nml=group
      if (token(node(child)%token)%kind == k_integer) then
        call use_label(node(child)%token)
      else
        call find_group(child)
      end if
    else if (node(child)%kind >= e_name) then
      call find_types(child)
      name = token(node(n)%token)%value
      do i = 1, defined
        if (word(i) == name) then
          call need(child, base(i))
          if (is_given(name, statement_kind) .and. node(child)%kind == e_name) call note_change(node(child)%symbol)
          if (is_given(name, statement_kind) .and. .not. is_variable(child)) call reject(node(child)%token, 'cannot be changed')
        end if
      end do
    end if
  end subroutine find_specifier

  function is_given(name, statement_kind) result(answer)         ! whether a specifier gives its variable a value
    integer, intent(in) :: name, statement_kind
    logical :: answer
    integer :: i
    answer = name == w_id .and. (statement_kind == r_read_stmt .or. statement_kind == r_write_stmt)
    do i = 1, defined
      if (word(i) == name) answer = answer .or. is_result(i) .or. (statement_kind == r_inquire_stmt .and. i > 13)
    end do
  end function is_given

  subroutine find_unit(n, is_internal)               ! a number, or a text as an internal file
    integer, intent(in) :: n
    logical, intent(inout) :: is_internal
    integer :: child
    child = node(n)%child
    if (child == 0) return
    if (is_group(child)) return
    call find_types(child)
    if (types(node(child)%type)%base == b_character .and. node(n)%kind == r_io_unit) then
      is_internal = .true.
      return
    end if
    call need(child, b_integer)
  end subroutine find_unit

  subroutine find_format(n)
    integer, intent(in) :: n
    integer(int64) :: elements
    integer :: child
    child = node(n)%child
    if (child == 0) return
    if (is_group(child)) return
    if (node(child)%kind == e_literal) then
      if (token(node(child)%token)%kind == k_integer) then
        call use_label(node(child)%token)
        return
      end if
    end if
    call find_types(child)
    if (is_unknown(child)) return
    if (is_extended .and. types(node(child)%type)%base == b_integer .and. node(child)%rank == 0) then
      if (.not. is_variable(child)) call reject(node(child)%token, 'needs a text')
      call check_elements_behind(child)
      call wait_for_labels(n)                        ! assign 10 to i
      return
    end if
    if (is_extended .and. types(node(child)%type)%base <= b_logical .and. &
        (node(child)%rank > 0 .or. node(child)%kind == e_element)) then                      ! 4habcd in numbers
      if (node(child)%kind == e_intrinsic) call reject(node(child)%token, 'needs a text')
      call check_elements_behind(child)
      return
    end if
    if (types(node(child)%type)%base /= b_character) call reject(node(child)%token, 'needs a text')
    if (types(node(child)%type)%kind > 1) call reject(node(child)%token, 'needs a text of the usual kind')
    if (node(child)%rank <= 0) return
    call count_elements(child, elements)
    if (elements == 0) call reject(node(child)%token, 'the array has no text')
  end subroutine find_format

  subroutine check_elements_behind(n)                ! a(1) with 4habcd in it as a format goes on in the next elements
    integer, intent(in) :: n
    if (node(n)%kind /= e_element) return
    if (symbol(node(node(n)%child)%symbol)%shape == a_assumed .or. symbol(node(node(n)%child)%symbol)%is_pointer) &
      call reject(node(n)%token, 'the elements behind this one can stand elsewhere')
  end subroutine check_elements_behind

  subroutine find_group(n)                           ! nml=group
    integer, intent(in) :: n
    integer :: s
    s = find(token(node(n)%token)%value)
    if (s == 0) return
    if (symbol(s)%kind /= s_group) return
    call set_group(n, s)
  end subroutine find_group

  function is_group(n) result(answer)                ! read (5, group)
    integer, intent(in) :: n
    logical :: answer
    integer :: s
    answer = .false.
    if (node(n)%kind /= e_name) return
    s = find(token(node(n)%token)%value)
    if (s > 0) answer = symbol(s)%kind == s_group
    if (answer) call set_group(n, s)
  end function is_group

  subroutine set_group(n, s)
    integer, intent(in) :: n, s
    node(n)%symbol = s
    node(n)%rank = current_scope                     ! its variables can have copies of their own in a directive
    call check_group_types(s, node(n)%token)
  end subroutine set_group

  subroutine check_group_types(s, t)                 ! an object of the namelist s, which is used at t, can need a procedure
    integer, intent(in) :: s, t
    integer :: i, first
    logical :: is_found
    if (symbol(s)%address == 0 .or. sees_unknown()) return
    first = 3
    if (is_reading) first = 1
    is_found = .false.
    do i = first, first + 1
      if (find_component(types(symbol(s)%address)%symbol, defined_transfer(i)) > 0) is_found = .true.
      if (find(defined_transfer(i)) > 0) is_found = .true.
    end do
    if (.not. is_found) call reject(t, 'an object of the namelist needs a procedure for input and output')
  end subroutine check_group_types

  ! ------ What is read or written

  subroutine find_item(n, is_input)
    integer, intent(in) :: n
    logical, intent(in) :: is_input
    integer :: type
    if (node(n)%kind == e_implied_do) then
      call find_items(n, .true.)
      return
    end if
    call find_types(n)
    if (is_input .and. node(n)%kind == e_name) call note_change(node(n)%symbol)
    if (is_input .and. .not. is_variable(n)) call reject(node(n)%token, 'cannot be changed')
    call check_whole(n)
    type = node(n)%type
    if (types(type)%base == b_procedure .or. types(type)%base == b_nothing) call reject(node(n)%token, 'no value')
    if (types(type)%base == b_typeless) then
      if (.not. takes_any_boz) call reject(node(n)%token, 'has no type')
      call get_type(b_integer, 16, 0, 0, node(n)%type)
    end if
    if (types(type)%base /= b_derived .and. types(type)%base /= b_any) return
    if (types(type)%base == b_derived) then
      if (has_defined_transfer(types(type)%symbol)) return
    end if
    if (types(type)%is_class) call reject(node(n)%token, 'class needs a procedure for input and output')
    if (types(type)%base == b_derived) then
      if (symbol(types(type)%symbol)%token == 0) &
        call need_extension(node(n)%token, 'an address of C has private parts')
    end if
    if (types(type)%base == b_derived) call check_parts(types(type)%symbol, node(n)%token)
  end subroutine find_item

  function has_defined_transfer(type) result(answer)
    integer, intent(in) :: type
    logical :: answer
    integer :: i
    answer = sees_unknown()
    do i = 1, size(defined_transfer)
      if (find_component(type, defined_transfer(i)) > 0 .or. find(defined_transfer(i)) > 0) answer = .true.
    end do
  end function has_defined_transfer

  recursive subroutine check_parts(type, t)          ! components that cannot be read or written on their own
    integer, intent(in) :: type, t
    integer :: e, c
    if (symbol(type)%inner == 0) return
    if (symbol(type)%parent > 0) call check_parts(symbol(type)%parent, t)
    e = scope(symbol(type)%inner)%first
    do while (e > 0)
      c = entry(e)%symbol
      if (symbol(c)%kind == s_component .and. symbol(c)%parent == 0) then
        if (symbol(c)%is_procedure .or. symbol(c)%is_pointer .or. symbol(c)%is_allocatable) &
          call reject(t, 'a pointer or allocatable component needs a procedure for input and output')
        if (is_hidden(type, symbol(c)%name)) call object_to(t, 'a private component needs a procedure for input and output')
        if (types(symbol(c)%type)%base == b_derived) then
          if (.not. has_defined_transfer(types(symbol(c)%type)%symbol)) call check_parts(types(symbol(c)%type)%symbol, t)
        end if
      end if
      e = entry(e)%next
    end do
  end subroutine check_parts

end module transfers
