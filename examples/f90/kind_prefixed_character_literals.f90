program kind_prefixed_character_literals
    use, intrinsic :: iso_c_binding, only: c_char
    implicit none
    integer, parameter :: ascii = selected_char_kind('ascii')
    character(kind=c_char, len=2) :: a
    character(kind=ascii, len=1) :: b
    a = c_char_'ab'
    b = ascii_"y"
    print *, a, b, 1_'z'
end program kind_prefixed_character_literals
