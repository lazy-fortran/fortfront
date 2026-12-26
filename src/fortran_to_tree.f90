! Reads a Fortran program and writes its tree, one node per line: depth, kind, first token. For the tests of the front end.
program fortran_to_tree
  use, intrinsic :: iso_fortran_env, only: int64
  use buffers, only: buffer, open_buffer, put_byte_to, put_decimal
  use names, only: put_name
  use fortran_tokens, only: source_text, token, spelling
  use tree, only: node
  use syntax, only: rule_name
  use front_end, only: open_front_end, read_program
  implicit none
  external :: put_byte
  integer, parameter :: last_rule = 2000
  type(buffer) :: output

  call open_front_end()
  call read_program()
  call open_buffer(output, 1000000)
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
      call put_byte_to(output, ichar(source_text%c(i)))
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

end program fortran_to_tree
