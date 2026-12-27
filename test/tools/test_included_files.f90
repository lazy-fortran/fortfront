program test_included_files
  !! Included files in their places, with lines that say where the text comes from.
  use buffers, only: open_buffer, put_text
  use fortran_tokens, only: read_tokens, source_text, spelling, tokens
  use included_files, only: replace_includes
  implicit none
  character(len=1), parameter :: NL = achar(10)
  integer :: failures

  failures = 0
  call write_file('part_a.inc', 'integer :: a'//NL//'  INCLUDE "part_b.inc"')
  call write_file('part_b.inc', 'integer :: b')
  call write_file('part_c.inc', 'c a comment'//NL//'      integer'//NL//'     1  c'//NL)
  call write_file('part_d.inc', '  include ''part_d.inc'''//NL)
  call expect('x.f90', 'program p'//NL//'  include ''part_a.inc'' ! here'//NL//'end'//NL, .false., &
    'program p'//NL//'# 1 "part_a.inc"'//NL//'integer :: a'//NL//'# 1 "part_b.inc"'//NL//'integer :: b'//NL// &
    '# 3 "part_a.inc"'//NL//'# 3 "x.f90"'//NL//'end'//NL)
  call expect('x.f90', 'include = 1'//NL//'include "not_here.inc"'//NL//'print *, "include"', .false., &
    'include = 1'//NL//'include "not_here.inc"'//NL//'print *, "include"')
  call expect('no/x.f90', 'include"part_b.inc"', .false., '# 1 "./part_b.inc"'//NL//'integer :: b'//NL//'# 2 "no/x.f90"'//NL)
  call expect_words('include "part_c.inc"'//NL, 4)
  call expect_end()
  call remove_file('part_a.inc')
  call remove_file('part_b.inc')
  call remove_file('part_c.inc')
  call remove_file('part_d.inc')
  if (failures > 0) error stop 1
  print '(a)', 'included files: all right'

contains

  subroutine write_file(name, text)
    character(len=*), intent(in) :: name, text
    integer :: unit
    open (newunit=unit, file=name, access='stream', form='unformatted', status='replace')
    write (unit) text
    close (unit)
  end subroutine write_file

  subroutine remove_file(name)
    character(len=*), intent(in) :: name
    integer :: unit
    open (newunit=unit, file=name, status='old')
    close (unit, status='delete')
  end subroutine remove_file

  subroutine expect(name, text, is_fixed, answer)
    character(len=*), intent(in) :: name, text, answer
    logical, intent(in) :: is_fixed
    character(len=:), allocatable :: found
    found = text
    call replace_includes(name, [character(len=4) :: 'nono', '.'], is_fixed, 1, found)
    if (found == answer .and. len(found) == len(answer)) return
    failures = failures + 1
    print '(4a)', 'FAIL: ', found, NL//'  not: ', answer
  end subroutine expect

  subroutine expect_words(text, count)               ! of an included file in fixed form: integer, c, end of the statement, end of the text
    character(len=*), intent(in) :: text
    integer, intent(in) :: count
    character(len=:), allocatable :: found
    found = text
    call replace_includes('x.f', [character(len=1) ::], .true., 1, found)
    call open_spelling()
    call open_buffer(source_text, 100)
    call put_text(source_text, found//NL//NL)
    call read_tokens(source_text)
    if (tokens == count) return
    failures = failures + 1
    print '(a,i0,2a)', 'FAIL: tokens ', tokens, ' in ', found
  end subroutine expect_words

  subroutine open_spelling()
    use names, only: open_names
    call open_names(spelling)
  end subroutine open_spelling

  subroutine expect_end()                            ! a file that includes itself
    character(len=:), allocatable :: found
    found = 'include "part_d.inc"'
    call replace_includes('x.f90', [character(len=1) ::], .false., 1, found)
    if (index(found, 'include') > 0) return
    failures = failures + 1
    print '(a)', 'FAIL: a circle of files'
  end subroutine expect_end

end program test_included_files
