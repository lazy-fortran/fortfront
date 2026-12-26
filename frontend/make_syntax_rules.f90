! Writes the modules syntax_rules and rule_numbers. Input: the syntax rules of the standard, 'R1134 end-do-stmt = END DO [ do-construct-name ]', and behind them
! the changes for the parser. A change takes the place of all ways to read the rule with its name, + adds one, ! begins a comment.
program make_syntax_rules
  use, intrinsic :: iso_fortran_env, only: int64
  use buffers, only: buffer, open_buffer, put_byte_to, put_decimal, put_text
  use names, only: open_names, enter_name
  use fortran_tokens, only: spelling
  use syntax, only: open_syntax, add_rule, close_syntax, is_used
  implicit none
  external :: get_byte, put_byte, put_error_byte

  type :: rule_way
    integer :: rule
    integer :: first, last                           ! place of 'name = ...' in the input
    logical :: is_change, is_replaced
  end type rule_way
  integer, parameter :: way_limit = 3000, name_limit = 3000, first_new_rule = 1600, last_rule = 2000, line_width = 95
  type(rule_way) :: way(way_limit)
  integer :: ways
  integer :: rule_of(name_limit), new_rules          ! number of the rule with a name, 0: none
  type(buffer) :: input, output

  call open_names(spelling)
  call read_input()
  call read_ways()
  call check_ways()
  call open_buffer(output, 100000)
  call write_module()
  call write_output()

contains

  subroutine read_input()
    integer :: byte
    call open_buffer(input, 200000)
    call get_byte(byte)
    do while (byte >= 0)
      call put_byte_to(input, byte)
      call get_byte(byte)
    end do
  end subroutine read_input

  subroutine read_ways()
    integer :: first, last, i
    do i = 1, name_limit
      rule_of(i) = 0
    end do
    ways = 0
    new_rules = 0
    first = 1
    do while (first <= input%length)
      last = first
      do while (input%c(last) /= achar(10))
        last = last + 1
      end do
      if (last > first .and. input%c(first) /= '!') call read_way(first, last - 1)
      first = last + 1
    end do
  end subroutine read_ways

  subroutine read_way(first, last)
    integer, intent(in) :: first, last
    integer :: at, behind, number, name, i
    logical :: is_addition
    at = first
    number = 0
    is_addition = input%c(at) == '+'
    if (is_addition) at = at + 2
    if (input%c(at) == 'R') then
      at = at + 1
      do while (input%c(at) /= ' ')
        number = 10*number + ichar(input%c(at)) - 48
        at = at + 1
      end do
      at = at + 1
    end if
    behind = at
    do while (input%c(behind) /= ' ')
      behind = behind + 1
    end do
    call enter_name(spelling, input%c(at:behind - 1), name)
    ways = ways + 1
    way(ways)%first = at
    way(ways)%last = last
    way(ways)%is_change = number == 0
    way(ways)%is_replaced = .false.
    if (rule_of(name) == 0) then
      if (number == 0) then
        number = first_new_rule + new_rules
        new_rules = new_rules + 1
      end if
      rule_of(name) = number
    end if
    way(ways)%rule = rule_of(name)
    if (.not. way(ways)%is_change .or. is_addition) return
    do i = 1, ways - 1
      if (way(i)%rule == way(ways)%rule .and. .not. way(i)%is_change) way(i)%is_replaced = .true.
    end do
  end subroutine read_way

  ! The parser reads the rules here already: it stops if one is missing, and it knows which are used
  subroutine check_ways()
    character(len=600) :: text
    integer :: w, length
    call open_syntax()
    do w = 1, ways
      if (way(w)%is_replaced) cycle
      call copy_way(w, text, length)
      call add_rule(way(w)%rule, text(1:length))
    end do
    call close_syntax()
    do w = 1, ways
      if (way(w)%is_change .and. .not. is_used(way(w)%rule)) call reject(w)
    end do
  end subroutine check_ways

  subroutine copy_way(w, text, length)               ! without the ends of lines, which are ; in the rules of constructs
    integer, intent(in) :: w
    character(len=600), intent(out) :: text
    integer, intent(out) :: length
    integer :: i
    length = 0
    do i = way(w)%first, way(w)%last
      if (input%c(i) == ';') then
        length = length - 1
      else
        length = length + 1
        text(length:length) = input%c(i)
      end if
    end do
  end subroutine copy_way

  subroutine reject(w)
    integer, intent(in) :: w
    integer :: i
    do i = way(w)%first, way(w)%last + 1
      call put_error_byte(ichar(input%c(i)))
    end do
    stop 1
  end subroutine reject

  subroutine write_module()
    integer :: r, w
    call put_line('! Made by make_syntax_rules from the rules of the standard and syntax_changes.txt. Do not change it.')
    call put_line('module rule_numbers')
    call put_line('  implicit none')
    call put_line('  public')
    do r = 1, last_rule
      if (is_used(r)) call write_number(r)
    end do
    call put_line('end module rule_numbers')
    call put_line('')
    call put_line('module syntax_rules')
    call put_line('  use syntax, only: add_part, add_rule')
    call put_line('  implicit none')
    call put_line('  private')
    call put_line('  public :: add_all_rules')
    call put_line('')
    call put_line('contains')
    call put_line('')
    call put_line('  subroutine add_all_rules()')
    do r = 1, last_rule
      if (.not. is_used(r)) cycle
      do w = 1, ways
        if (way(w)%rule == r .and. .not. way(w)%is_replaced) call write_way(w)
      end do
    end do
    call put_line('  end subroutine add_all_rules')
    call put_line('')
    call put_line('end module syntax_rules')
  end subroutine write_module

  subroutine write_number(r)                         ! r_end_do_stmt = 1134
    integer, intent(in) :: r
    integer :: w, i
    w = 1
    do while (way(w)%rule /= r)
      w = w + 1
    end do
    call put_text(output, '  integer, parameter :: r_')
    i = way(w)%first
    do while (input%c(i) /= ' ')
      if (input%c(i) == '-') then
        call put_byte_to(output, ichar('_'))
      else
        call put_byte_to(output, ichar(input%c(i)))
      end if
      i = i + 1
    end do
    call put_text(output, ' = ')
    call put_decimal(output, int(r, int64))
    call put_byte_to(output, 10)
  end subroutine write_number

  subroutine write_way(w)
    integer, intent(in) :: w
    character(len=600) :: text
    integer :: first, last, length
    call copy_way(w, text, length)
    first = 1
    do while (length - first >= line_width)
      last = first + line_width - 1
      do while (text(last:last) /= ' ')
        last = last - 1
      end do
      call put_text(output, '    call add_part(')
      call put_constant(text(first:last))
      first = last + 1
    end do
    call put_text(output, '    call add_rule(')
    call put_decimal(output, int(way(w)%rule, int64))
    call put_text(output, ', ')
    call put_constant(text(first:length))
  end subroutine write_way

  subroutine put_constant(text)                      ! and the end of the call
    character(len=*), intent(in) :: text
    integer :: i
    call put_byte_to(output, 39)
    do i = 1, len(text)
      if (ichar(text(i:i)) == 39) call put_byte_to(output, 39)
      call put_byte_to(output, ichar(text(i:i)))
    end do
    call put_byte_to(output, 39)
    call put_line(')')
  end subroutine put_constant

  subroutine put_line(text)
    character(len=*), intent(in) :: text
    call put_text(output, text)
    call put_byte_to(output, 10)
  end subroutine put_line

  subroutine write_output()
    integer :: i
    do i = 1, output%length
      call put_byte(ichar(output%c(i)))
    end do
  end subroutine write_output

end program make_syntax_rules
