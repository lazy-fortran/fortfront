program test_long_expression_token_window
    !! An expression longer than the parser's token view (256 tokens) still
    !! parses whole, and lookahead past the view reads the right tokens: the
    !! keyword argument at the end needs the token after `k` to be `=`.
    use, intrinsic :: iso_fortran_env, only: error_unit
    use transformation_api, only: transform_lazy_fortran_string
    implicit none
    character(len=:), allocatable :: source, output, error_msg, sum_text
    character(len=16) :: term
    integer :: i

    sum_text = '1'
    do i = 2, 320
        write (term, '(i0)') i
        sum_text = sum_text//' + '//trim(term)
    end do
    source = 'program long_sum'//new_line('a')// &
             '    implicit none'//new_line('a')// &
             '    integer :: y'//new_line('a')// &
             '    y = '//sum_text//' + g(k=2)'//new_line('a')// &
             '    print *, y'//new_line('a')// &
             'contains'//new_line('a')// &
             '    integer function g(k)'//new_line('a')// &
             '        integer, intent(in) :: k'//new_line('a')// &
             '        g = k'//new_line('a')// &
             '    end function g'//new_line('a')// &
             'end program long_sum'//new_line('a')

    call transform_lazy_fortran_string(source, output, error_msg)
    if (allocated(error_msg)) then
        if (len_trim(error_msg) > 0) then
            write (error_unit, '(a)') 'FAIL: '//trim(error_msg)
            error stop 1
        end if
    end if
    output = joined(output)
    if (index(output, '1 + 2 + 3 + ') == 0 .or. &
        index(output, '317 + 318 + 319 + 320') == 0) then
        write (error_unit, '(a)') 'FAIL: the long sum is incomplete'
        error stop 1
    end if
    if (index(output, '320 + g(k = 2)') == 0) then
        write (error_unit, '(a)') 'FAIL: the keyword argument after the view is lost'
        write (error_unit, '(a)') output
        error stop 1
    end if
    print '(a)', 'PASS: long expressions parse past the token view'

contains

    function joined(text) result(flat)
        !! Free-form continuation lines joined into one, blanks collapsed.
        character(len=*), intent(in) :: text
        character(len=:), allocatable :: flat
        integer :: i
        logical :: blank

        flat = ''
        blank = .false.
        do i = 1, len(text)
            select case (text(i:i))
            case ('&', ' ', achar(10))
                blank = .true.
            case default
                if (blank .and. len(flat) > 0) flat = flat//' '
                blank = .false.
                flat = flat//text(i:i)
            end select
        end do
    end function joined
end program test_long_expression_token_window
