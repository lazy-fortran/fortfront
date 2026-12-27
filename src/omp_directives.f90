! The directives of OpenMP, for programs that check them or translate them. Each is a list of tokens behind those of the program, its
! clauses are read by who needs them. In fixed form they are not there.
module omp_directives
  use fortran_tokens, only: source_text, token, tokens, read_more_tokens
  use directive_lines, only: find_line, is_directive
  implicit none
  private
  public :: directive_record, directive, directive_count, find_directives

  type :: directive_record
    integer :: first, last                           ! its tokens. The last one is the end of the statement
    integer :: behind                                ! token of the program behind the directive
  end type directive_record
  type(directive_record), allocatable :: directive(:)
  integer :: directive_count

contains

  subroutine find_directives()                       ! after read_program
    integer :: start, first, last, own_tokens, t
    if (allocated(directive)) deallocate (directive)
    allocate (directive(100))
    directive_count = 0
    own_tokens = tokens
    t = 1
    call find_line('!$omp', 1, first, last)
    do while (first > 0)
      do while (t < own_tokens .and. token(t)%place < first)
        t = t + 1
      end do
      call add_continued(first, last)
      if (directive_count == size(directive)) call add_room()
      directive_count = directive_count + 1
      directive(directive_count)%first = tokens + 1
      directive(directive_count)%behind = t
      call read_more_tokens(source_text, first, last)
      directive(directive_count)%last = tokens
      if (tokens < directive(directive_count)%first) directive_count = directive_count - 1    ! nothing stands there
      start = last + 1
      call find_line('!$omp', start, first, last)
    end do
  end subroutine find_directives

  subroutine add_continued(first, last)              ! the lines behind & lose their !$omp, so that they are read as usual ones
    integer, intent(in) :: first
    integer, intent(inout) :: last
    integer :: line, i, k
    logical :: is_continued, is_found
    line = first
    is_continued = .true.
    do while (is_continued)
      is_continued = .false.
      do i = line, last
        if (source_text%c(i) == '!') exit
        if (source_text%c(i) == '&' .and. i > line) is_continued = .true.
      end do
      if (.not. is_continued) return
      i = last + 1
      call skip_other_lines(i)
      if (i > source_text%length) return
      call is_directive('!$omp', i, is_found)
      if (.not. is_found) return
      do k = i, i + 4
        source_text%c(k) = ' '
      end do
      line = i + 5
      last = line
      do while (source_text%c(last) /= achar(10))
        last = last + 1
      end do
    end do
  end subroutine add_continued

  subroutine skip_other_lines(i)                     ! empty ones, other comments and those of the preprocessor. i: then not a blank
    integer, intent(inout) :: i
    character(len=1) :: c
    logical :: is_found
    do while (i <= source_text%length)
      c = source_text%c(i)
      if (c == '!' .or. c == '#') then
        call is_directive('!$omp', i, is_found)
        if (is_found) return
        do while (source_text%c(i) /= achar(10))
          i = i + 1
        end do
      else if (c /= ' ' .and. c /= achar(9) .and. c /= achar(10) .and. c /= achar(13)) then
        return
      end if
      i = i + 1
    end do
  end subroutine skip_other_lines

  subroutine add_room()
    type(directive_record), allocatable :: larger(:)
    integer :: i
    allocate (larger(2*directive_count))
    do i = 1, directive_count
      larger(i) = directive(i)
    end do
    call move_alloc(larger, directive)
  end subroutine add_room

end module omp_directives
