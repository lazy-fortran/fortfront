! Comments that say something to a program: !$fo and !$omp at the start of a line, in any case of the letters.
module directive_lines
  use fortran_tokens, only: source_text, begins_with
  implicit none
  private
  public :: find_line, is_directive

contains

  subroutine find_line(word, start, first, last)     ! the next line that begins with this word, such as !$fo, from the line at start on
    character(len=*), intent(in) :: word             ! small letters
    integer, intent(in) :: start
    integer, intent(out) :: first, last              ! places behind the word and of the line end. 0: none
    integer :: i
    logical :: is_found
    first = 0
    last = 0
    i = start
    do while (i <= source_text%length .and. first == 0)
      last = i
      do while (source_text%c(last) /= achar(10))
        last = last + 1
      end do
      do while (source_text%c(i) == ' ' .or. source_text%c(i) == achar(9))
        i = i + 1
      end do
      call is_directive(word, i, is_found)
      if (is_found) first = i + len(word)
      i = last + 1
    end do
    if (first == 0) last = 0
  end subroutine find_line

  subroutine is_directive(word, start, answer)       ! the word stands at this place, and no letter follows
    character(len=*), intent(in) :: word
    integer, intent(in) :: start
    logical, intent(out) :: answer
    answer = begins_with(source_text, start, word)
  end subroutine is_directive

end module directive_lines
