program test_image_selectors
    ! Coindexed part references keep their image selector separate from the
    ! section subscripts (Fortran 2023 9.6, R924-R926). Lazy Fortran keeps
    ! brackets as array subscripts.
    use transformation_api, only: transform_with_context, transform_context_t, &
                                  INPUT_MODE_STANDARD, INPUT_MODE_LAZY
    implicit none

    character(len=*), parameter :: nl = new_line('a')
    character(len=:), allocatable :: source, output, error_msg
    type(transform_context_t) :: context
    logical :: failed

    failed = .false.
    context%input_mode = INPUT_MODE_STANDARD
    source = &
        "program p"//nl// &
        "  use iso_fortran_env, only: team_type"//nl// &
        "  implicit none"//nl// &
        "  integer :: x, s, k"//nl// &
        "  real :: a(3)"//nl// &
        "  type(team_type) :: t"//nl// &
        "  x[1] = 3"//nl// &
        "  x[1, stat=s] = 4"//nl// &
        "  a(2)[1, k] = x[this_image()]"//nl// &
        "  a(:)[2] = 0"//nl// &
        "  k = x[2, team=t] + x[1, team_number=2, stat=s]"//nl// &
        "end program p"//nl

    call transform_with_context(source, output, error_msg, context)
    if (allocated(error_msg)) then
        if (len_trim(error_msg) > 0) then
            print *, "FAIL: image selectors rejected: ", trim(error_msg)
            stop 1
        end if
    end if

    call expect("x[1] = 3")
    call expect("x[1, stat=s] = 4")
    call expect("a(2)[1, k] = x[this_image()]")
    call expect("a(:)[2] = 0")
    call expect("k = x[2, team=t] + x[1, team_number=2, stat=s]")

    call expect_rejected("x[stat=s] = 1")
    call expect_rejected("x[1, flag=s] = 1")
    call expect_rejected("x[1, stat=s, stat=s] = 1")
    call expect_rejected("x[stat=s, 1] = 1")
    call expect_rejected("x[1, team=s, team_number=2] = 1")

    context%input_mode = INPUT_MODE_LAZY
    call transform_with_context("program r"//nl//"  integer :: x, y(3)"//nl// &
                                "  x = y[2]"//nl//"end program r"//nl, output, &
                                error_msg, context)
    call expect("x = y(2)")

    if (failed) stop 1
    print *, "PASS: image selectors"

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

        call transform_with_context("program q"//nl//"  integer :: x, s"//nl// &
                                    "  "//statement//nl//"end program q"//nl, &
                                    bad_output, bad_error, context)
        if (allocated(bad_error)) then
            if (len_trim(bad_error) > 0) return
        end if
        print *, "FAIL: accepted invalid image selector: ", statement
        failed = .true.
    end subroutine expect_rejected

end program test_image_selectors
