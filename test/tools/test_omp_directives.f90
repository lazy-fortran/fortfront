program test_omp_directives
  !! The words of each directive and the token of the program behind it.
  use buffers, only: open_buffer, put_text
  use fortran_tokens, only: read_tokens, source_text, spelling, token
  use names, only: open_names
  use omp_directives, only: directive, directive_count, find_directives
  implicit none
  character(len=1), parameter :: NL = achar(10)
  integer :: failures

  failures = 0
  call open_names(spelling)
  call expect('x = 1'//NL//'!$omp parallel do private(i)'//NL//'y = 2'//NL, '[5: parallel do private ( i )]')
  call expect('  !$OMP Parallel & ! a comment'//NL//'  !$OMP& shared(a, &'//NL//'!$omp b)'//NL//'y = 2'//NL// &
    '  !$omp end parallel'//NL, '[1: Parallel shared ( a , b )][5: end parallel]')
  call expect('!$ompx parallel'//NL//'! !$omp parallel'//NL//'print *, "'//'&'//NL//'  &!$omp parallel"'//NL, '')
  call expect('!$omp barrier'//NL//'!$omp'//NL//'!$omp atomic'//NL//'x = x + 1'//NL, '[1: barrier][1: atomic]')
  call expect('!$omp parallel &'//NL//'x = 1'//NL, '[1: parallel]')
  call expect(achar(9)//'!$omp do &'//NL//'#if 1'//NL//NL//'! a comment'//NL//' !$omp private(i)'//NL//'x = 1'//NL, &
    '[1: do private ( i )]')
  if (failures > 0) error stop 1
  print '(a)', 'directives of OpenMP: all right'

contains

  subroutine expect(text, answer)
    character(len=*), intent(in) :: text, answer
    character(len=400) :: found
    character(len=12) :: number
    integer :: d, t, k
    call open_buffer(source_text, 100)
    call put_text(source_text, text//NL//NL)
    call read_tokens(source_text)
    call find_directives()
    found = ''
    do d = 1, directive_count
      write (number, '(i0)') directive(d)%behind
      found = trim(found)//'['//trim(number)//':'
      do t = directive(d)%first, directive(d)%last
        if (token(t)%length == 0) cycle
        k = len_trim(found) + 2
        found(k:k + token(t)%length - 1) = transfer(source_text%c(token(t)%place:token(t)%place + token(t)%length - 1), &
          repeat(' ', token(t)%length))
      end do
      found = trim(found)//']'
    end do
    if (found == answer) return
    failures = failures + 1
    print '(5a)', 'FAIL: ', trim(found), NL, '  not: ', answer
  end subroutine expect

end program test_omp_directives
