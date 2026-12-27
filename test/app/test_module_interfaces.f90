program test_module_interfaces
    !! test_module_interfaces TESTS BUILD CHAIN
    !!
    !! interfaces.txt has modules with their interfaces. For the collection gfortran judges: modules are translated from their source
    !! and the rest of the program against the interface alone, then the program has to run as before. An interface is its own interface.
    use module_interface_tests, only: test_all
    implicit none
    call test_all()
end program test_module_interfaces
