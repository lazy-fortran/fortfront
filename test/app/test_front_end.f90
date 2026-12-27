program test_front_end
    !! test_front_end TESTS BUILD CHAIN [FOLDER...]
    !!
    !! The front end: trees of expressions, programs with the answer of gfortran, whole folders. TESTS is the folder of the test files.
    !! Every source is read by the program that F1 built and by the one of gfortran, with the same result. The front end has to accept
    !! its own source. In a folder every program that gfortran accepts has to be read, except those in unread.txt.
    use front_end_tests, only: test_all
    implicit none
    call test_all()
end program test_front_end
