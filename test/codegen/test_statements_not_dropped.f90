program test_statements_not_dropped
    ! Statements that the parser used to drop without a diagnostic: INQUIRE
    ! in a procedure (#3127), keyword-named dummies (#3128), statements after
    ! `case (...);` (#3129), an ALLOCATE object named source (#3130), an
    ! ASSOCIATE body inside TYPE IS (#3131), WHERE masks (#3132) and OpenMP
    ! directives inside DO bodies (#3133).
    use transformation_api, only: transform_lazy_fortran_string
    implicit none

    character(len=1), parameter :: nl = new_line('A')
    logical :: ok

    ok = .true.
    call check('subroutine s(path)'//nl// &
        'character(*), intent(in) :: path'//nl// &
        'logical :: there'//nl// &
        'inquire (file=path, exist=there)'//nl// &
        'rewind (10)'//nl// &
        'print *, there'//nl// &
        'end subroutine s', [character(len=40) :: 'inquire(file =path', 'rewind (10)      '], 'INQUIRE')
    call check('subroutine s(case, file, n)'//nl// &
        'integer, intent(in) :: case, n'//nl// &
        'character(*), intent(in) :: file'//nl// &
        'if (case == n) print *, file'//nl// &
        'end subroutine s', [character(len=40) :: 'subroutine s(case, file, n)'], 'keyword dummies')
    call check('integer function f(k)'//nl// &
        'integer, intent(in) :: k'//nl// &
        'select case (k)'//nl// &
        'case (1); f = 12'//nl// &
        'case default; f = 8'//nl// &
        'end select'//nl// &
        'end function f', [character(len=40) :: 'f = 12', 'f = 8 '], 'CASE with semicolon')
    call check('subroutine s(zeta)'//nl// &
        'complex, intent(in) :: zeta(:, :)'//nl// &
        'complex, allocatable :: phi(:, :), source(:, :), j(:, :)'//nl// &
        'allocate (phi, source, j, mold=zeta)'//nl// &
        'end subroutine s', [character(len=40) :: 'allocate(phi, source, j, mold=zeta)'], 'ALLOCATE')
    call check('subroutine s(ctx, x)'//nl// &
        'class(*), intent(inout) :: ctx'//nl// &
        'real, intent(in) :: x'//nl// &
        'integer :: st'//nl// &
        'select type (ctx)'//nl// &
        'type is (integer)'//nl// &
        'associate (o => ctx)'//nl// &
        'st = o'//nl// &
        'call g(o, x, &'//nl// &
        'st)'//nl// &
        'end associate'//nl// &
        'end select'//nl// &
        'end subroutine s', [character(len=40) :: 'st = o          ', 'call g(o, x, st)'], 'ASSOCIATE')
    call check('subroutine s(a, k)'//nl// &
        'real, intent(inout) :: a(:)'//nl// &
        'integer, intent(in) :: k'//nl// &
        'where (a > 0) a = 1.0'//nl// &
        'where (a < 0)'//nl// &
        'a = 2.0'//nl// &
        'elsewhere'//nl// &
        'a = 3.0'//nl// &
        'end where'//nl// &
        'select case (k)'//nl// &
        'case (1)'//nl// &
        'where (a > 1) a = 0.0'//nl// &
        'end select'//nl// &
        'end subroutine s', [character(len=40) :: 'where (a > 0)', 'where (a < 0)', 'elsewhere    ', &
        'where (a > 1)'], 'WHERE')
    call check('subroutine s(n, c)'//nl// &
        'integer, intent(in) :: n'//nl// &
        'integer, intent(inout) :: c'//nl// &
        'integer :: i'//nl// &
        '!$omp parallel do'//nl// &
        'do i = 1, n'//nl// &
        '!$omp critical'//nl// &
        'c = c + 1'//nl// &
        '!$omp end critical'//nl// &
        'end do'//nl// &
        '!$omp end parallel do'//nl// &
        'end subroutine s', [character(len=40) :: '!$omp critical    ', '!$omp end critical'], 'directives')
    call check('module pm'//nl// &
        'integer, parameter :: a = 0, b = 5, &'//nl// &
        '    c = 7'//nl// &
        'integer :: x = 1, y = 2'//nl// &
        'end module pm', [character(len=40) :: 'integer, parameter :: b = 5', &
        'integer, parameter :: c = 7', 'integer :: y = 2'], 'module entities')
    if (.not. ok) stop 1
    print *, 'PASS: no statement dropped'

contains

    subroutine check(source, expected, what)
        character(len=*), intent(in) :: source, expected(:), what
        character(len=:), allocatable :: generated, error_msg
        integer :: k

        call transform_lazy_fortran_string(source, generated, error_msg)
        if (len_trim(error_msg) > 0) then
            print *, 'FAIL ', what, ': ', trim(error_msg)
            ok = .false.
            return
        end if
        do k = 1, size(expected)
            if (index(generated, trim(expected(k))) == 0) then
                print *, 'FAIL ', what, ': missing "', trim(expected(k)), '" in'
                print '(a)', generated
                ok = .false.
            end if
        end do
    end subroutine check

end program test_statements_not_dropped
