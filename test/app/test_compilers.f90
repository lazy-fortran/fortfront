program test_compilers
    !! test_compilers BUILD
    use test_tools, only: argument_path, check_compilers
    implicit none
    call check_compilers(argument_path(1))
end program test_compilers
