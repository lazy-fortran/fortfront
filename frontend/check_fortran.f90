! Reads a Fortran program and says what is wrong with it. For the tests of the front end.
program check_fortran
  use front_end, only: open_front_end, read_program
  use program_units, only: open_meaning, find_meaning
  implicit none
  call open_front_end()
  call open_meaning()
  call read_program()
  call find_meaning(1)
end program check_fortran
