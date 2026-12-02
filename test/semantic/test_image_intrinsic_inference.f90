program test_image_intrinsic_inference
    use transformation_api, only: transform_lazy_fortran_string
    implicit none

    character(len=*), parameter :: nl = new_line('a')
    character(len=:), allocatable :: output, error_msg
    logical :: failed

    failed = .false.
    call transform_lazy_fortran_string( &
        "me = this_image()"//nl// &
        "n = num_images()"//nl// &
        "tn = team_number()"//nl// &
        "st = image_status(1)"//nl// &
        "fi = failed_images()"//nl// &
        "si = stopped_images()"//nl// &
        "half = num_images() / 2.0"//nl, output, error_msg)
    if (allocated(error_msg)) then
        if (len_trim(error_msg) > 0) then
            print *, "FAIL: ", trim(error_msg)
            stop 1
        end if
    end if

    call expect("integer :: me, n, st, tn")
    call expect("integer, allocatable :: fi(:)")
    call expect("integer, allocatable :: si(:)")
    call expect("real(dp) :: half")
    if (failed) then
        print '(a)', output
        stop 1
    end if
    print *, "PASS: image inquiry intrinsics have integer results"

contains

    subroutine expect(fragment)
        character(len=*), intent(in) :: fragment

        if (index(output, fragment) == 0) then
            print *, "FAIL: missing '", fragment, "'"
            failed = .true.
        end if
    end subroutine expect

end program test_image_intrinsic_inference
