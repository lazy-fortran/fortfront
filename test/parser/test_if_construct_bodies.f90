program test_if_construct_bodies
    ! Every statement of an IF construct branch stays in its branch, for
    ! ELSE IF branches and for IF constructs inside procedure bodies.
    use fortfront_transform, only: transform_lazy_fortran_string
    implicit none

    character(len=*), parameter :: nl = new_line('a')
    logical :: all_passed

    all_passed = .true.
    if (.not. check_order("else-if branch in a program", &
                          "program p"//nl// &
                          "  integer :: x, a, b"//nl// &
                          "  x = 2"//nl// &
                          "  if (x == 1) then"//nl// &
                          "    a = 1"//nl// &
                          "  else if (x == 2) then"//nl// &
                          "    a = 2"//nl// &
                          "    b = 3"//nl// &
                          "  else"//nl// &
                          "    a = 9"//nl// &
                          "  end if"//nl// &
                          "end program p"//nl, &
               [character(len=16) :: "a = 1", "else if", "a = 2", "b = 3", "else"//nl, &
                           "a = 9", "end if"])) all_passed = .false.

    if (.not. check_order("nested if in a procedure", &
                          "program p"//nl// &
                          "  call s(1, 2)"//nl// &
                          "contains"//nl// &
                          "  subroutine s(a, b)"//nl// &
                          "    integer, intent(in) :: a, b"//nl// &
                          "    if (a > 0) then"//nl// &
                          "      if (b > 0) then"//nl// &
                          "        print *, 'pp'"//nl// &
                          "      else"//nl// &
                          "        print *, 'pn'"//nl// &
                          "      end if"//nl// &
                          "      print *, 'inner done'"//nl// &
                          "    else if (a == 0) then"//nl// &
                          "      print *, 'z1'"//nl// &
                          "      print *, 'z2'"//nl// &
                          "    else"//nl// &
                          "      print *, 'n'"//nl// &
                          "    end if"//nl// &
                          "  end subroutine s"//nl// &
                          "end program p"//nl, &
                  [character(len=16) :: "if (b > 0) then", "'pp'", "else"//nl, "'pn'", &
                          "end if", "'inner done'", "else if (a == 0", "'z1'", "'z2'", &
                   "else"//nl, "'n'", "end if", "end subroutine"])) all_passed = .false.

    if (.not. all_passed) stop 1
    print *, "PASS: IF construct branches keep all their statements"

contains

    logical function check_order(label, source, fragments) result(ok)
        character(len=*), intent(in) :: label, source
        character(len=*), intent(in) :: fragments(:)
        character(len=:), allocatable :: output, error_msg
        integer :: i, pos, found

        ok = .false.
        call transform_lazy_fortran_string(source, output, error_msg)
        if (allocated(error_msg)) then
            if (len_trim(error_msg) > 0) then
                print *, "FAIL[", label, "]: ", trim(error_msg)
                return
            end if
        end if
        pos = 1
        do i = 1, size(fragments)
            found = index(output(pos:), trim(fragments(i)))
            if (found == 0) then
                print *, "FAIL[", label, "]: missing or misplaced '", &
                    trim(fragments(i)), "'"
                print *, output
                return
            end if
            pos = pos + found - 1 + len_trim(fragments(i))
        end do
        ok = .true.
    end function check_order

end program test_if_construct_bodies
