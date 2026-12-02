program test_coarray_declarations
    ! Coarray-specs of type declaration entities and the CODIMENSION
    ! attribute (Fortran 2023 8.5.6) keep their cobounds and do not end the
    ! entity list.
    use transformation_api, only: transform_with_context, transform_context_t, &
                                  INPUT_MODE_STANDARD
    implicit none

    character(len=*), parameter :: nl = new_line('a')
    character(len=:), allocatable :: source, output, error_msg
    type(transform_context_t) :: context
    logical :: failed

    failed = .false.
    context%input_mode = INPUT_MODE_STANDARD
    source = &
        "program p"//nl// &
        "  implicit none"//nl// &
        "  integer :: x[*], s"//nl// &
        "  real :: a(3)[2,*], b, c(2)"//nl// &
        "  integer, codimension[*] :: y, z"//nl// &
        "  integer, allocatable :: v(:)[:], w[:,:]"//nl// &
        "  real, codimension[4,*] :: q, r[*]"//nl// &
        "  integer :: n[*]"//nl// &
        "  s = 1"//nl// &
        "  b = 2"//nl// &
        "  c = 3"//nl// &
        "  y = s + z + n"//nl// &
        "end program p"//nl

    call transform_with_context(source, output, error_msg, context)
    if (allocated(error_msg)) then
        if (len_trim(error_msg) > 0) then
            print *, "FAIL: coarray declarations rejected: ", trim(error_msg)
            stop 1
        end if
    end if

    call expect("x[*]")
    call expect("integer :: s")
    call expect("a(3)[2,*]")
    call expect("real :: b")
    call expect("c(2)")
    call expect("y[*]")
    call expect("z[*]")
    call expect("v(:)[:]")
    call expect("w[:,:]")
    call expect("q[4,*]")
    call expect("r[*]")
    call expect("n[*]")

    call expect_rejected("integer :: x[]")
    call expect_rejected("integer, codimension :: x")
    call expect_rejected("integer, codimension[*], codimension[*] :: x")

    if (failed) stop 1
    print *, "PASS: coarray declarations"

contains

    subroutine expect(fragment)
        character(len=*), intent(in) :: fragment

        if (index(output, fragment) == 0) then
            print *, "FAIL: missing '", fragment, "' in output:"
            print '(a)', output
            failed = .true.
        end if
    end subroutine expect

    subroutine expect_rejected(statement)
        character(len=*), intent(in) :: statement
        character(len=:), allocatable :: bad_output, bad_error

        call transform_with_context("program q"//nl//"  "//statement//nl// &
                                    "end program q"//nl, bad_output, bad_error, &
                                    context)
        if (allocated(bad_error)) then
            if (len_trim(bad_error) > 0) return
        end if
        print *, "FAIL: accepted invalid declaration: ", statement
        failed = .true.
    end subroutine expect_rejected

end program test_coarray_declarations
