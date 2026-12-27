! Made by rules/app/write_syntax_rules.f90 from the rules of the standard. Do not change it.
!
! Each language is a bit, and what only some of them have in expressions is the sum of these.
module languages
  implicit none
  public

  integer, parameter :: fortran_2023 = 1
  integer, parameter :: fortran_2028 = 2
  integer, parameter :: fortran_2018 = 4
  integer, parameter :: fortran_2008 = 8
  integer, parameter :: fortran_2003 = 16
  integer, parameter :: fortran_1995 = 32
  integer, parameter :: fortran_1990 = 64
  integer, parameter :: core = 128
  integer, parameter :: lfortran = 256
  integer, parameter :: fortran_1977 = 512
  integer, parameter :: fortran_1966 = 1024
  integer, parameter :: fortran_1958 = 2048
  integer, parameter :: fortran_1956 = 4096
  integer, parameter :: gnu = 8192
  integer, parameter :: all_languages = 16383

  integer, parameter :: with_alternate = 9087
  integer, parameter :: with_array_section = 8703
  integer, parameter :: with_boz = 8575
  integer, parameter :: with_bracket = 8607
  integer, parameter :: with_choice = 8451
  integer, parameter :: with_complex = 10111
  integer, parameter :: with_defined_operator = 8575
  integer, parameter :: with_dotted_relation = 10239
  integer, parameter :: with_equivalence = 9215
  integer, parameter :: with_hollerith = 3072
  integer, parameter :: with_image = 8463
  integer, parameter :: with_join = 9087
  integer, parameter :: with_keyword = 8575
  integer, parameter :: with_kind = 8703
  integer, parameter :: with_logic = 10239
  integer, parameter :: with_member = 8703
  integer, parameter :: with_old_bracket = 8575
  integer, parameter :: with_power = 16255
  integer, parameter :: with_quote = 8703
  integer, parameter :: with_real = 16255
  integer, parameter :: with_relation = 8703
  integer, parameter :: with_substring = 9215
  integer, parameter :: with_text = 9215

end module languages
