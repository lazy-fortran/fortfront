! From the bytes of the input to the tree of the program. Node 1 is the program.
module front_end
  use buffers, only: open_buffer, put_byte_to
  use names, only: open_names
  use fortran_tokens, only: source_text, token, tokens, spelling, read_tokens, k_end
  use messages, only: reject
  use tree, only: open_tree
  use expressions, only: open_expressions
  use syntax, only: open_syntax, close_syntax, read_rule, farthest, program_rule
  use syntax_rules, only: add_all_rules, fortran_2023, fortran_2028, fortran_2018, fortran_2008, fortran_2003, fortran_1995, &
                          fortran_1990, core, lfortran
  implicit none
  private
  public :: open_front_end, read_program

contains

  subroutine open_front_end()
    call open_names(spelling)
    call open_expressions()
  end subroutine open_front_end

  subroutine read_program()
    external :: get_byte
    integer :: byte, behind, language
    call open_buffer(source_text, 1000000)
    call get_byte(byte)
    do while (byte >= 0)
      call put_byte_to(source_text, byte)
      call get_byte(byte)
    end do
    call put_byte_to(source_text, 10)
    call put_byte_to(source_text, 10)
    call find_language(language)
    call open_syntax(language)
    call add_all_rules()
    call close_syntax()
    call read_tokens(source_text)
    call open_tree(2*tokens)
    farthest = 0
    call read_rule(program_rule, 1, behind)
    do while (behind > 0 .and. behind <= tokens)
      if (token(behind)%kind /= k_end) exit
      behind = behind + 1
    end do
    if (behind > tokens) return
    behind = max(behind, farthest)
    if (token(behind)%place >= source_text%length) call reject(behind, 'the program ends too early')
    call reject(behind, 'does not fit from here')
  end subroutine read_program

  ! Fortran 2023, or the language that the first line names: !$fo language(2008)
  subroutine find_language(language)
    integer, intent(out) :: language
    language = fortran_2023
    if (.not. begins_with('!$fo language(')) return
    language = 0
    if (begins_with('!$fo language(2028)')) language = fortran_2028
    if (begins_with('!$fo language(2023)')) language = fortran_2023
    if (begins_with('!$fo language(2018)')) language = fortran_2018
    if (begins_with('!$fo language(2008)')) language = fortran_2008
    if (begins_with('!$fo language(2003)')) language = fortran_2003
    if (begins_with('!$fo language(1995)')) language = fortran_1995
    if (begins_with('!$fo language(1990)')) language = fortran_1990
    if (begins_with('!$fo language(core)')) language = core
    if (begins_with('!$fo language(lfortran)')) language = lfortran
    if (language > 0) return
    call read_tokens(source_text)
    call reject(1, 'unknown language in the first line')
  end subroutine find_language

  function begins_with(text) result(r)
    character(len=*), intent(in) :: text
    logical :: r
    integer :: i
    r = source_text%length > len(text)
    if (.not. r) return
    do i = 1, len(text)
      if (source_text%c(i) /= text(i:i)) r = .false.
    end do
  end function begins_with

end module front_end
