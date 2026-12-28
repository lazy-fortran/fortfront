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
  integer, parameter :: lfortran = 128
  integer, parameter :: fortran_1977 = 256
  integer, parameter :: fortran_1966 = 512
  integer, parameter :: fortran_1958 = 1024
  integer, parameter :: fortran_1956 = 2048
  integer, parameter :: gnu = 4096
  integer, parameter :: all_languages = 8191

  integer, parameter :: with_alternate = 4607
  integer, parameter :: with_array_section = 4351
  integer, parameter :: with_boz = 4351
  integer, parameter :: with_bracket = 4255
  integer, parameter :: with_choice = 4227
  integer, parameter :: with_complex = 5119
  integer, parameter :: with_defined_operator = 4351
  integer, parameter :: with_dotted_relation = 5119
  integer, parameter :: with_equivalence = 4607
  integer, parameter :: with_hollerith = 5632
  integer, parameter :: with_image = 4239
  integer, parameter :: with_instance = 130
  integer, parameter :: with_join = 4607
  integer, parameter :: with_keyword = 4351
  integer, parameter :: with_kind = 4351
  integer, parameter :: with_logic = 5119
  integer, parameter :: with_member = 4351
  integer, parameter :: with_old_bracket = 4351
  integer, parameter :: with_passing = 4096
  integer, parameter :: with_power = 8191
  integer, parameter :: with_quote = 4351
  integer, parameter :: with_real = 8191
  integer, parameter :: with_relation = 4351
  integer, parameter :: with_substring = 4607
  integer, parameter :: with_text = 4607

end module languages
