program test_image_control_statements
    use transformation_api, only: transform_lazy_fortran_string
    implicit none

    character(len=*), parameter :: nl = new_line('a')
    character(len=:), allocatable :: source, output, error_msg
    logical :: failed

    failed = .false.
    source = &
        "program p"//nl// &
        "  use iso_fortran_env"//nl// &
        "  implicit none"//nl// &
        "  integer :: s, c, i"//nl// &
        "  integer :: lock"//nl// &
        "  character(len=20) :: m"//nl// &
        "  type(lock_type) :: l"//nl// &
        "  type(event_type) :: e"//nl// &
        "  type(team_type) :: t"//nl// &
        "  logical :: g"//nl// &
        "  sync all"//nl// &
        "  sync all (stat=s, errmsg=m)"//nl// &
        "  sync images (*)"//nl// &
        "  sync images ([1, 2], stat=s)"//nl// &
        "  sync memory"//nl// &
        "  lock (l, acquired_lock=g, stat=s)"//nl// &
        "  unlock (l)"//nl// &
        "  event post (e)"//nl// &
        "  event wait (e, until_count=c)"//nl// &
        "  form team (1, t, new_index=1)"//nl// &
        "  sync team (t)"//nl// &
        "  do i = 1, 2"//nl// &
        "    sync images (i)"//nl// &
        "  end do"//nl// &
        "  if (s == 0) then"//nl// &
        "    sync memory (stat=s)"//nl// &
        "  end if"//nl// &
        "  lock = 3"//nl// &
        "  fail image"//nl// &
        "end program p"//nl

    call transform_lazy_fortran_string(source, output, error_msg)
    if (allocated(error_msg)) then
        if (len_trim(error_msg) > 0) then
            print *, "FAIL: image control statements rejected: ", trim(error_msg)
            stop 1
        end if
    end if

    call expect("sync all"//nl)
    call expect("sync all (stat=s, errmsg=m)")
    call expect("sync images (*)")
    call expect("sync images ([1, 2], stat=s)")
    call expect("sync memory"//nl)
    call expect("lock (l, stat=s, acquired_lock=g)")
    call expect("unlock (l)")
    call expect("event post (e)")
    call expect("event wait (e, until_count=c)")
    call expect("form team (1, t, new_index=1)")
    call expect("sync team (t)")
    call expect("sync images (i)")
    call expect("sync memory (stat=s)")
    call expect("lock = 3")
    call expect("fail image")

    call expect_rejected("sync all (acquired_lock=g)")
    call expect_rejected("sync images ()")
    call expect_rejected("sync all (stat=s, stat=c)")
    call expect_rejected("event post")

    if (failed) stop 1
    print *, "PASS: image control statements"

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

        call transform_lazy_fortran_string("program q"//nl// &
                                       "  integer :: s, c"//nl//"  logical :: g"//nl// &
                                           "  "//statement//nl//"end program q"//nl, &
                                           bad_output, bad_error)
        if (allocated(bad_error)) then
            if (len_trim(bad_error) > 0) return
        end if
        print *, "FAIL: accepted invalid statement: ", statement
        failed = .true.
    end subroutine expect_rejected

end program test_image_control_statements
