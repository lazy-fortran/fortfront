program test_comments
  !! Comments of whole sources, one after the other in the same program. A `!`
  !! or `#` in a text, a format or behind other characters is none.
  use buffers, only: buffer, open_buffer, put_byte_to, put_text
  use comments, only: comment, comment_count, find_comments
  use fortran_tokens, only: read_tokens, spelling, token, tokens
  use names, only: open_names
  implicit none
  character(len=1), parameter :: NL = achar(10)
  integer :: failures

  failures = 0
  call open_names(spelling)
  call expect('! first'//NL//'x = 1 ! behind  '//NL//NL//'  ! alone'//NL//'end'//NL, &
    '[0A! first][3! behind][4A! alone]')
  call expect("x = 'no ! one' // ""it's ! none"" ! yes ' !"//NL, "[5! yes ' !]")
  call expect('10 format (1h!, ''!'') ! f'//NL, '[2! f]')
  call expect('call s(a, & ! first'//NL//'  ! second'//NL//'  & b) ! third'//NL, '[5! first][5A! second][7! third]')
  call expect('#ifdef A'//NL//'x = y # z'//NL//'  #endif'//NL, '[0P#ifdef A][6P#endif]')
  call expect('abcdef& ! a word in two parts'//NL//'&gh = 1'//NL, '[0! a word in two parts]')
  call expect('a = 1; b = 2 !c'//achar(13)//NL, '[7!c]')
  call expect('', '')
  call expect('!'//NL//'!$fo require(n > 0)'//NL, '[0A!][0A!$fo require(n > 0)]')
  call expect("x = 'open ! text"//NL//'y = 1 ! next'//NL, '[7! next]')
  if (failures > 0) error stop 1
  print '(a)', 'comments: all right'

contains

  subroutine expect(text, answer)
    !! `[t! text]`: number of the token in front, A or P for a line of its own.
    character(len=*), intent(in) :: text, answer
    type(buffer) :: source, original
    character(len=400) :: found
    character(len=12) :: number
    integer :: i, k
    call open_buffer(source, 100)
    call open_buffer(original, 100)
    call put_text(source, text//NL//NL)
    call put_text(original, text//NL//NL)
    call read_tokens(source)
    call find_comments(original)
    found = ''
    do i = 1, comment_count
      write (number, '(i0)') comment(i)%behind
      found = trim(found)//'['//trim(number)
      if (comment(i)%is_preprocessor) then
        found = trim(found)//'P'
      else if (comment(i)%is_alone) then
        found = trim(found)//'A'
      end if
      do k = comment(i)%place, comment(i)%place + comment(i)%length - 1
        found(len_trim(found) + 1 + blanks_before(original, k, comment(i)%place):) = original%c(k)
      end do
      found = trim(found)//']'
    end do
    if (found == answer) return
    failures = failures + 1
    print '(5a)', 'FAIL: ', trim(found), NL, '  not: ', answer
  end subroutine expect

  integer function blanks_before(source, k, first)
    type(buffer), intent(in) :: source
    integer, intent(in) :: k, first
    blanks_before = 0
    do while (k - blanks_before > first)
      if (source%c(k - blanks_before - 1) /= ' ') exit
      blanks_before = blanks_before + 1
    end do
  end function blanks_before
end program test_comments
