! Reads a Fortran program and writes its tree, one node per line: depth, kind, first token. For the tests of the front end.
program fortran_to_tree
  use, intrinsic :: iso_fortran_env, only: int64
  use buffers, only: buffer, open_buffer, put_byte_to, put_decimal, put_name_of => put_text
  use names, only: open_names, put_name
  use fortran_tokens, only: token, tokens, spelling, read_tokens, k_end
  use tree, only: node, open_tree
  use expressions, only: open_expressions
  use syntax, only: open_syntax, close_syntax, read_rule, rule_name, farthest, program_rule
  use syntax_rules, only: add_all_rules
  implicit none
  external :: get_byte, put_byte, put_error_byte
  integer, parameter :: last_rule = 2000
  type(buffer) :: source, output
  integer :: behind, byte

  call open_names(spelling)
  call open_expressions()
  call open_syntax()
  call add_all_rules()
  call close_syntax()
  call open_buffer(source, 1000000)
  call get_byte(byte)
  do while (byte >= 0)
    call put_byte_to(source, byte)
    call get_byte(byte)
  end do
  call put_byte_to(source, 10)
  call put_byte_to(source, 10)
  call read_tokens(source)
  call open_tree(2*tokens)
  farthest = 0
  call read_rule(program_rule, 1, behind)
  do while (behind > 0 .and. behind <= tokens)
    if (token(behind)%kind /= k_end) exit
    behind = behind + 1
  end do
  call open_buffer(output, 1000000)
  if (behind <= tokens) call report(max(behind, farthest))
  call write_node(1, 0)
  call write_output()

contains

  recursive subroutine write_node(n, depth)
    integer, intent(in) :: n, depth
    integer :: i, child
    do i = 1, depth
      call put_byte_to(output, 32)
    end do
    if (node(n)%kind > 0 .and. node(n)%kind <= last_rule) then
      call put_name(output, spelling, rule_name(node(n)%kind))
    else
      call put_decimal(output, int(node(n)%kind, int64))
    end if
    call put_byte_to(output, 32)
    do i = token(node(n)%token)%place, token(node(n)%token)%place + token(node(n)%token)%length - 1
      call put_byte_to(output, ichar(source%c(i)))
    end do
    call put_byte_to(output, 10)
    child = node(n)%child
    do while (child > 0)
      call write_node(child, depth + 1)
      child = node(child)%next
    end do
  end subroutine write_node

  subroutine write_output()
    integer :: i
    do i = 1, output%length
      call put_byte(ichar(output%c(i)))
    end do
  end subroutine write_output

  subroutine report(t)                               ! the line and what is left of it
    integer, intent(in) :: t
    integer :: i, line
    if (token(t)%place > source%length) then
      call put_name_of(output, 'the program ends too early')
      call put_byte_to(output, 10)
      call write_error()
    end if
    line = 1
    do i = 1, token(t)%place - 1
      if (source%c(i) == achar(10)) line = line + 1
    end do
    call put_name_of(output, 'line ')
    call put_decimal(output, int(line, int64))
    call put_name_of(output, ' does not fit from here: ')
    i = token(t)%place
    do while (source%c(i) /= achar(10))
      call put_byte_to(output, ichar(source%c(i)))
      i = i + 1
    end do
    call put_byte_to(output, 10)
    call write_error()
  end subroutine report

  subroutine write_error()
    integer :: i
    do i = 1, output%length
      call put_error_byte(ichar(output%c(i)))
    end do
    stop 1
  end subroutine write_error

end program fortran_to_tree
