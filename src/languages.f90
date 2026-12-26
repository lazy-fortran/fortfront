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
  integer, parameter :: all_languages = 8191

  integer, parameter :: with_alternate = 895
  integer, parameter :: with_array_section = 511
  integer, parameter :: with_boz = 383
  integer, parameter :: with_bracket = 415
  integer, parameter :: with_choice = 259
  integer, parameter :: with_complex = 1919
  integer, parameter :: with_defined_operator = 383
  integer, parameter :: with_dotted_relation = 2047
  integer, parameter :: with_equivalence = 1023
  integer, parameter :: with_hollerith = 3072
  integer, parameter :: with_image = 271
  integer, parameter :: with_join = 895
  integer, parameter :: with_keyword = 383
  integer, parameter :: with_kind = 511
  integer, parameter :: with_logic = 2047
  integer, parameter :: with_member = 511
  integer, parameter :: with_old_bracket = 383
  integer, parameter :: with_power = 8063
  integer, parameter :: with_quote = 511
  integer, parameter :: with_real = 8063
  integer, parameter :: with_relation = 511
  integer, parameter :: with_substring = 1023
  integer, parameter :: with_text = 1023

end module languages
