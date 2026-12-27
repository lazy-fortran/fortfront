! Comments, with their places, for programs that format or check a source. The compiler does not need them. They stand between the tokens, so they are
! found there and not by reading the source a second time.
module comments
  use buffers, only: buffer
  use fortran_tokens, only: token, tokens
  implicit none
  private
  public :: source_comment, comment, comment_count, find_comments

  type :: source_comment
    integer :: place, length                         ! from ! or # to the last character that is not blank
    integer :: behind                                ! number of the token in front of it, 0: none
    logical :: is_alone                              ! nothing else stands in front of it in its line
    logical :: is_preprocessor                       ! a line for the preprocessor
  end type source_comment
  type(source_comment), allocatable :: comment(:)
  integer :: comment_count

contains

  ! After read_tokens. `source` is a copy from before it, because read_tokens moves words that go on in the next line
  subroutine find_comments(source)
    type(buffer), intent(in) :: source
    integer :: t, first, behind
    if (allocated(comment)) deallocate (comment)
    allocate (comment(100))
    comment_count = 0
    first = 1
    do t = 1, tokens
      behind = min(token(t)%place, source%length + 1)
      call find_between(source, first, behind, t - 1)
      first = max(first, token(t)%place + token(t)%length)
    end do
    call find_between(source, first, source%length + 1, tokens)
  end subroutine find_comments

  subroutine find_between(source, first, behind, t)
    type(buffer), intent(in) :: source
    integer, intent(in) :: first, behind, t
    integer :: i, start
    logical :: is_preprocessor
    i = first
    do while (i < behind)
      is_preprocessor = .false.
      if (source%c(i) == '#') is_preprocessor = starts_line(source, i)
      if (source%c(i) == '!' .or. is_preprocessor) then
        start = i
        do while (i < source%length .and. source%c(i) /= achar(10))
          i = i + 1
        end do
        call add_comment(source, start, i, t, is_preprocessor)
      end if
      i = i + 1
    end do
  end subroutine find_between

  function starts_line(source, i) result(r)          ! blanks at most in front of it
    type(buffer), intent(in) :: source
    integer, intent(in) :: i
    logical :: r
    integer :: n
    n = i - 1
    do while (n > 0)
      if (source%c(n) /= ' ' .and. source%c(n) /= achar(9)) exit
      n = n - 1
    end do
    r = n == 0
    if (n > 0) r = source%c(n) == achar(10)
  end function starts_line

  subroutine add_comment(source, start, behind, t, is_preprocessor)
    type(buffer), intent(in) :: source
    integer, intent(in) :: start, behind, t
    logical, intent(in) :: is_preprocessor
    type(source_comment), allocatable :: larger(:)
    integer :: i
    if (comment_count == size(comment)) then
      allocate (larger(2*comment_count))
      do i = 1, comment_count
        larger(i) = comment(i)
      end do
      call move_alloc(larger, comment)
    end if
    i = behind
    do while (i > start + 1)
      if (source%c(i - 1) /= ' ' .and. source%c(i - 1) /= achar(9) .and. source%c(i - 1) /= achar(13)) exit
      i = i - 1
    end do
    comment_count = comment_count + 1
    comment(comment_count)%place = start
    comment(comment_count)%length = i - start
    comment(comment_count)%behind = t
    comment(comment_count)%is_alone = starts_line(source, start)
    comment(comment_count)%is_preprocessor = is_preprocessor
  end subroutine add_comment

end module comments
