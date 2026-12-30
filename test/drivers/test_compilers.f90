program test_compilers
    use test_tools, only: build_programs, check_compilers
    implicit none
    character(len=:), allocatable :: tests, build, chain
    call build_programs(tests, build, chain)
    call check_compilers(build)
end program test_compilers
