! Reads a Fortran program and says what is wrong with it. For the tests of the front end.
program check_fortran
  use front_end, only: open_front_end, read_program
  use messages, only: is_limited
  use program_units, only: open_meaning, find_meaning
  use contracts, only: find_contracts
  use omp_directives, only: find_directives
  implicit none
  is_limited = .false.
  call open_front_end()
  call open_meaning()
  call read_program()
  call find_meaning(1)
  call find_contracts()
  call find_directives()
end program check_fortran
