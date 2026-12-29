! The interfaces of all modules of a program
program write_module_interfaces
  use buffers, only: buffer, open_buffer
  use front_end, only: open_front_end, read_program
  use omp_directives, only: find_directives
  use module_interfaces, only: open_module_interfaces, write_module_interface
  use tree, only: node
  use rule_numbers, only: r_module
  implicit none
  external :: put_byte
  type(buffer) :: output
  integer :: n, i
  call open_front_end()
  call read_program()
  call find_directives()
  call open_module_interfaces(.true.)
  call open_buffer(output, 100000)
  n = node(1)%child
  do while (n > 0)
    if (node(n)%kind == r_module) call write_module_interface(n, output)
    n = node(n)%next
  end do
  do i = 1, output%length
    call put_byte(ichar(output%c(i)))
  end do
end program write_module_interfaces
