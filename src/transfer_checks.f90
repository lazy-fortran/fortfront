! What the specifiers of a statement for input and output allow together, and the values that a constant one can have.
module transfer_checks
  use, intrinsic :: iso_fortran_env, only: int64
  use fortran_tokens, only: spelling, token
  use names, only: enter_text
  use messages, only: reject, need_standard, need_extension, accepts_all
  use tree, only: node, e_name, e_element, e_part, e_section, e_member, e_substring
  use rule_numbers, only: r_input_item, r_output_item, r_io_unit, r_format, r_file_unit_number, r_inquire_stmt, r_read_stmt, &
                          r_write_stmt, r_open_stmt, r_close_stmt, r_print_stmt, r_wait_stmt
  use symbols, only: symbol, types, b_character, b_integer, b_logical, s_group, s_variable, sees_unknown
  use constant_values, only: find_value, filled_length, find_character, is_constant_expression
  use references, only: is_variable, is_unknown, is_protected
  implicit none
  private
  public :: open_transfer_checks, check_transfer, names_variable

  integer, parameter :: s_unit = 1, s_format = 2, s_group_name = 3, s_newunit = 4, s_file = 5, s_status = 6, s_access = 7, &
                        s_action = 8, s_advance = 9, s_asynchronous = 10, s_blank = 11, s_decimal = 12, s_delim = 13, &
                        s_encoding = 14, s_form = 15, s_pad = 16, s_position = 17, s_round = 18, s_sign = 19, s_recl = 20, &
                        s_rec = 21, s_pos = 22, s_size = 23, s_id = 24, s_end = 25, s_eor = 26, s_iostat = 27, &
                        s_number = 28, s_nextrec = 29, s_exist = 30, s_opened = 31, s_named = 32, s_pending = 33, &
                        s_iolength = 34, s_err = 35, slots = 35
  integer :: word(slots)
  integer :: given(slots)                            ! the node of each specifier in the present statement, 0: missing
  integer :: value(slots)                            ! its value, 0: * or a label

contains

  subroutine open_transfer_checks()                  ! before the tokens are read
    call enter(s_unit, 'unit')
    call enter(s_format, 'fmt')
    call enter(s_group_name, 'nml')
    call enter(s_newunit, 'newunit')
    call enter(s_file, 'file')
    call enter(s_status, 'status')
    call enter(s_access, 'access')
    call enter(s_action, 'action')
    call enter(s_advance, 'advance')
    call enter(s_asynchronous, 'asynchronous')
    call enter(s_blank, 'blank')
    call enter(s_decimal, 'decimal')
    call enter(s_delim, 'delim')
    call enter(s_encoding, 'encoding')
    call enter(s_form, 'form')
    call enter(s_pad, 'pad')
    call enter(s_position, 'position')
    call enter(s_round, 'round')
    call enter(s_sign, 'sign')
    call enter(s_recl, 'recl')
    call enter(s_rec, 'rec')
    call enter(s_pos, 'pos')
    call enter(s_size, 'size')
    call enter(s_id, 'id')
    call enter(s_end, 'end')
    call enter(s_eor, 'eor')
    call enter(s_iostat, 'iostat')
    call enter(s_number, 'number')
    call enter(s_nextrec, 'nextrec')
    call enter(s_exist, 'exist')
    call enter(s_opened, 'opened')
    call enter(s_named, 'named')
    call enter(s_pending, 'pending')
    call enter(s_iolength, 'iolength')
    call enter(s_err, 'err')
  end subroutine open_transfer_checks

  subroutine enter(slot, text)
    integer, intent(in) :: slot
    character(len=*), intent(in) :: text
    call enter_text(spelling, text, word(slot))
  end subroutine enter

  subroutine check_transfer(n)                       ! a statement whose types are known
    integer, intent(in) :: n
    logical :: is_short
    call collect(n, is_short)
    if (is_short .and. node(n)%kind == r_print_stmt) call check_print(node(n)%child)
    if (is_short) return
    call check_kinds()
    if (node(n)%kind == r_inquire_stmt) then
      call check_inquire(n)
      return
    end if
    if (node(n)%kind == r_open_stmt) then
      call check_open(n)
      return
    end if
    if (given(s_unit) == 0) call reject(node(n)%token, 'the unit is missing')
    if (node(n)%kind /= r_wait_stmt) call check_number(s_unit, 0_int64, 'the number of a unit cannot be negative')
    if (node(n)%kind == r_close_stmt) call check_choice(s_status, 'keep delete')
    if (node(n)%kind == r_read_stmt .or. node(n)%kind == r_write_stmt) call check_data_transfer(n, node(n)%kind == r_read_stmt)
  end subroutine check_transfer

  subroutine check_print(n)                          ! print group
    integer, intent(in) :: n
    integer :: a
    if (n == 0) return
    a = node(n)%child
    if (a == 0) return
    if (node(a)%kind /= e_name .or. node(a)%symbol == 0) return
    if (symbol(node(a)%symbol)%kind == s_group) call need_extension(node(a)%token, 'print has no namelist')
  end subroutine check_print

  subroutine collect(n, is_short)                    ! is_short: print and read without a unit
    integer, intent(in) :: n
    logical, intent(out) :: is_short
    integer :: child, inner, i
    do i = 1, slots
      given(i) = 0
      value(i) = 0
    end do
    is_short = node(n)%kind == r_print_stmt
    child = node(n)%child
    do while (child > 0 .and. .not. is_short)
      if (node(child)%kind == r_input_item .or. node(child)%kind == r_output_item) return
      is_short = node(child)%kind == r_format
      inner = node(child)%child
      if (node(child)%kind == r_io_unit .or. node(child)%kind == r_file_unit_number) then
        call set(s_unit, child, inner)
      else if (node(child)%kind >= e_name) then
        call set(s_unit, child, child)
      else
        call collect_named(child, inner)
      end if
      child = node(child)%next
    end do
  end subroutine collect

  subroutine collect_named(n, inner)                 ! rec = 3
    integer, intent(in) :: n, inner
    integer :: i
    if (inner > 0) then
      if (node(inner)%kind == r_io_unit .or. node(inner)%kind == r_file_unit_number) then
        call set(s_unit, inner, node(inner)%child)
        return
      end if
      if (node(inner)%kind == r_format) then
        call set(s_format, inner, node(inner)%child)
        if (value(s_format) == 0) return
        if (node(value(s_format))%kind /= e_name) return
        if (node(value(s_format))%symbol == 0) return
        if (symbol(node(value(s_format))%symbol)%kind /= s_group) return
        call set(s_group_name, inner, value(s_format))
        given(s_format) = 0
        return
      end if
    end if
    do i = 1, slots
      if (word(i) == token(node(n)%token)%value) call set(i, n, inner)
    end do
  end subroutine collect_named

  subroutine set(slot, n, inner)
    integer, intent(in) :: slot, n, inner
    given(slot) = n
    value(slot) = inner
  end subroutine set

  function has(slot) result(answer)
    integer, intent(in) :: slot
    logical :: answer
    answer = given(slot) > 0
  end function has

  function catches_errors() result(answer)           ! then gfortran leaves wrong values to the running program
    logical :: answer
    answer = has(s_iostat) .or. has(s_err)
  end function catches_errors

  subroutine refuse(slot, reason)                    ! a specifier that is there
    integer, intent(in) :: slot
    character(len=*), intent(in) :: reason
    if (given(slot) == 0) return
    if (value(slot) > 0) call reject(node(value(slot))%token, reason)
    call reject(node(given(slot))%token, reason)
  end subroutine refuse

  ! ------ One specifier

  subroutine check_kinds()                           ! the usual kinds, until later standards allowed the others
    integer :: i
    do i = 1, slots
      if (value(i) == 0) cycle
      select case (i)
      case (s_iostat, s_size, s_number, s_recl, s_nextrec, s_iolength)
        if (i /= s_recl .or. is_variable(value(i))) call check_kind(value(i), b_integer, 2003)
      case (s_exist, s_opened, s_named, s_pending)
        call check_kind(value(i), b_logical, 2008)
      end select
    end do
  end subroutine check_kinds

  subroutine check_kind(n, base, year)
    integer, intent(in) :: n, base, year
    if (is_unknown(n)) return
    if (types(node(n)%type)%base /= base .or. types(node(n)%type)%kind == 4) return
    call need_standard(node(n)%token, year, 'needs the usual kind')
  end subroutine check_kind

  subroutine check_number(slot, least, reason)
    integer, intent(in) :: slot
    integer(int64), intent(in) :: least
    character(len=*), intent(in) :: reason
    integer(int64) :: number
    logical :: is_known
    if (value(slot) == 0) return
    if (is_unknown(value(slot))) return
    if (types(node(value(slot))%type)%base /= b_integer) return
    call find_value(value(slot), number, is_known)
    if (is_known .and. number < least .and. .not. (accepts_all .and. slot == s_unit)) call refuse(slot, reason)
  end subroutine check_number

  subroutine check_choice(slot, choices)             ! a constant text has to be one of these words
    integer, intent(in) :: slot
    character(len=*), intent(in) :: choices
    if (catches_errors() .and. slot /= s_advance) return
    if (choice(slot, choices) < 0) call refuse(slot, 'this specifier has no such value')
  end subroutine check_choice

  function choice(slot, choices) result(number)      ! which of the words, -1: another text, 0: not constant or not there
    integer, intent(in) :: slot
    character(len=*), intent(in) :: choices
    integer :: number
    integer :: length, i, place, count
    logical :: is_same
    number = 0
    if (value(slot) == 0) return
    if (is_unknown(value(slot))) return
    if (types(node(value(slot))%type)%base /= b_character) return
    length = filled_length(value(slot))
    if (length < 0) return
    number = -1
    count = 1
    place = 0
    is_same = .true.
    do i = 1, len(choices)
      if (choices(i:i) == ' ') then
        if (is_same .and. place == length .and. number < 0) number = count
        count = count + 1
        place = 0
        is_same = .true.
      else
        place = place + 1
        if (is_same .and. place <= length) is_same = small_letter(value(slot), place) == ichar(choices(i:i))
      end if
    end do
    if (is_same .and. place == length .and. number < 0) number = count
  end function choice

  function small_letter(n, place) result(code)
    integer, intent(in) :: n, place
    integer :: code
    call find_character(n, place, code)
    if (code >= ichar('A') .and. code <= ichar('Z')) code = code + 32
  end function small_letter

  ! ------ open and inquire

  subroutine check_open(n)
    integer, intent(in) :: n
    integer :: status, access
    if (has(s_newunit)) then
      if (has(s_unit)) call refuse(s_newunit, 'the unit has a number already')
      if (.not. has(s_file) .and. .not. has(s_status)) call refuse(s_newunit, 'a new unit needs a file or the status scratch')
    else if (.not. has(s_unit)) then
      call reject(node(n)%token, 'the unit is missing')
    end if
    status = choice(s_status, 'scratch new replace old unknown')
    if (has(s_newunit) .and. .not. has(s_file) .and. status > 1) &
      call refuse(s_newunit, 'a new unit needs a file or the status scratch')
    if (catches_errors()) return
    call check_choice(s_status, 'old new scratch replace unknown')
    call check_choice(s_access, 'sequential direct stream append')
    call check_choice(s_action, 'read write readwrite')
    call check_choice(s_asynchronous, 'yes no')
    call check_choice(s_blank, 'null zero')
    call check_choice(s_decimal, 'point comma')
    call check_choice(s_delim, 'apostrophe quote none')
    call check_choice(s_encoding, 'default utf-8')
    if (accepts_all) then
      call check_choice(s_form, 'formatted unformatted binary')
    else
      call check_choice(s_form, 'formatted unformatted')
    end if
    call check_choice(s_pad, 'yes no')
    call check_choice(s_position, 'asis rewind append')
    call check_choice(s_round, 'up down zero nearest compatible processor_defined')
    call check_choice(s_sign, 'plus suppress processor_defined')
    call check_number(s_recl, 1_int64, 'a record needs a length above zero')
    access = choice(s_access, 'stream direct append')
    if (.not. has(s_file)) then
      if (status == 2 .or. status == 3) call refuse(s_status, 'needs the name of the file')
    else if (status == 1) then
      call refuse(s_file, 'a scratch file has no name')
    end if
    if (access == 1) then
      call need_standard(node(value(s_access))%token, 2003, 'needs Fortran 2003')
      call refuse(s_recl, 'a stream has no records')
    end if
    if (access == 2) call refuse(s_position, 'not for direct access')
    if (access == 3) call need_extension(node(value(s_access))%token, 'an extension')
    if (choice(s_form, 'unformatted') /= 1) return
    call refuse(s_blank, 'only for a formatted file')
    call refuse(s_decimal, 'only for a formatted file')
    call refuse(s_delim, 'only for a formatted file')
    call refuse(s_encoding, 'only for a formatted file')
    call refuse(s_pad, 'only for a formatted file')
    call refuse(s_round, 'only for a formatted file')
    if (accepts_all) call drop_sign(n)
    if (.not. accepts_all) call refuse(s_sign, 'only for a formatted file')
  end subroutine check_open

  subroutine drop_sign(n)                            ! sign= has no meaning for an unformatted file
    integer, intent(in) :: n
    integer :: child, before, w_sign
    if (value(s_sign) == 0) return
    call enter_text(spelling, 'sign', w_sign)
    before = 0
    child = node(n)%child
    do while (child > 0)
      if (token(node(child)%token)%value == w_sign .and. before > 0) then
        node(before)%next = node(child)%next
        return
      end if
      before = child
      child = node(child)%next
    end do
  end subroutine drop_sign

  subroutine check_inquire(n)
    integer, intent(in) :: n
    integer(int64) :: number
    logical :: is_known
    if (has(s_iolength)) return
    if (has(s_unit) .and. has(s_file)) call refuse(s_file, 'either a unit or a file')
    if (.not. has(s_unit) .and. .not. has(s_file)) call reject(node(n)%token, 'needs a unit or a file')
    if (has(s_id) .and. .not. has(s_pending)) call refuse(s_id, 'only together with pending')
    if (value(s_unit) == 0) return
    if (is_unknown(value(s_unit))) return
    call find_value(value(s_unit), number, is_known)
    if (is_known .and. (number == -1 .or. number == -2)) call refuse(s_unit, 'no unit has this number')
  end subroutine check_inquire

  ! ------ read and write

  subroutine check_data_transfer(n, is_read)
    integer, intent(in) :: n
    logical, intent(in) :: is_read
    logical :: is_internal, is_free, is_formatted
    integer :: advance
    is_internal = .false.
    if (value(s_unit) > 0) then
      if (is_unknown(value(s_unit))) return
      is_internal = types(node(value(s_unit))%type)%base == b_character
    end if
    is_free = has(s_group_name)                      ! nml = group or fmt = *
    if (has(s_format)) is_free = is_free .or. value(s_format) == 0
    is_formatted = has(s_format) .or. has(s_group_name)
    if (has(s_group_name)) call check_group(n, is_read)
    if (is_internal) call check_internal(n, is_formatted, is_read)
    call check_choice(s_advance, 'yes no')
    advance = choice(s_advance, 'yes no')
    if (.not. is_formatted .or. is_free) call refuse(s_advance, 'needs a format')
    if (is_read) then
      call refuse(s_sign, 'only for output')
      call refuse(s_delim, 'only for output')
      if (has(s_eor) .and. (.not. has(s_advance) .or. advance == 1)) call refuse(s_eor, 'needs advance=''no''')
      if (has(s_size) .and. (.not. has(s_advance) .or. advance == 1)) call refuse(s_size, 'needs advance=''no''')
    else
      call refuse(s_end, 'only for input')
      call refuse(s_eor, 'only for input')
      call refuse(s_size, 'only for input')
      call refuse(s_blank, 'only for input')
      call refuse(s_pad, 'only for input')
      if (.not. is_free) call refuse(s_delim, 'only for list-directed output and groups')
    end if
    if (has(s_rec)) then
      if (has(s_pos)) call refuse(s_pos, 'either a record or a position')
      call refuse(s_end, 'direct access has no end')
      if (is_free) call refuse(s_rec, 'direct access needs an own format')
    end if
    call check_modes(is_formatted)
  end subroutine check_data_transfer

  subroutine check_modes(is_formatted)
    logical, intent(in) :: is_formatted
    call check_choice(s_blank, 'null zero')
    call check_choice(s_decimal, 'point comma')
    call check_choice(s_delim, 'apostrophe quote none')
    call check_choice(s_pad, 'yes no')
    call check_choice(s_round, 'up down zero nearest compatible processor_defined')
    call check_choice(s_sign, 'plus suppress processor_defined')
    if (.not. is_formatted) then
      call refuse(s_blank, 'needs a format')
      call refuse(s_decimal, 'needs a format')
      call refuse(s_pad, 'needs a format')
      call refuse(s_sign, 'needs a format')
    end if
    call check_choice(s_asynchronous, 'yes no')
    if (value(s_asynchronous) > 0) then
      if (.not. is_unknown(value(s_asynchronous)) .and. .not. is_constant_expression(value(s_asynchronous))) &
        call refuse(s_asynchronous, 'has to be constant')
    end if
    if (has(s_id) .and. (.not. has(s_asynchronous) .or. choice(s_asynchronous, 'yes no') == 2)) &
      call refuse(s_id, 'needs asynchronous=''yes''')
  end subroutine check_modes

  subroutine check_group(n, is_read)                 ! nml = group
    integer, intent(in) :: n
    logical, intent(in) :: is_read
    integer :: s
    s = node(value(s_group_name))%symbol
    if (s > 0) then
      if (symbol(s)%kind == s_group .and. (symbol(s)%is_fixed .or. is_protected(s)) .and. is_read) &
        call reject(node(n)%token, 'an object of the namelist cannot be changed')
      if (symbol(s)%kind == s_group) return
    end if
    if (.not. sees_unknown()) call refuse(s_group_name, 'no namelist has this name')
  end subroutine check_group

  recursive function names_variable(n) result(answer)          ! also one that cannot change
    integer, intent(in) :: n
    logical :: answer
    answer = .false.
    if (node(n)%kind == e_name) then
      if (node(n)%symbol > 0) answer = symbol(node(n)%symbol)%kind == s_variable
    else if (node(n)%kind == e_member .or. node(n)%kind == e_element .or. node(n)%kind == e_part .or. &
             node(n)%kind == e_substring) then
      answer = names_variable(node(n)%child)
    end if
  end function names_variable

  subroutine check_internal(n, is_formatted, is_read)          ! a text variable as a file
    integer, intent(in) :: n
    logical, intent(in) :: is_formatted, is_read
    logical :: is_right
    integer :: a, i
    is_right = is_variable(value(s_unit))
    if (is_read .and. .not. is_right) is_right = names_variable(value(s_unit))
    if (.not. is_right) call refuse(s_unit, 'an internal file has to be a variable')
    if (.not. is_formatted) call reject(node(n)%token, 'an internal file needs a format')
    call refuse(s_rec, 'not for an internal file')
    call refuse(s_pos, 'not for an internal file')
    a = value(s_unit)
    do while (a > 0)
      if (node(a)%kind == e_element .or. node(a)%kind == e_part) then
        i = node(node(a)%child)%next
        do while (i > 0)
          if (node(i)%kind /= e_section .and. node(i)%rank > 0) &
            call refuse(s_unit, 'an internal file cannot have a vector as an index')
          i = node(i)%next
        end do
      end if
      a = node(a)%child
    end do
  end subroutine check_internal

end module transfer_checks
