! From the bytes of the input to the tree of the program. Node 1 is the program.
module front_end
  use buffers, only: open_buffer, put_byte_to
  use names, only: open_names
  use fortran_tokens, only: statement, statement_of, source_text, token, tokens, spelling, read_tokens, k_end
  use messages, only: reject, reject_place, forget_places, is_limited, is_extended
  use tree, only: open_tree
  use expressions, only: open_expressions
  use syntax, only: fits_alone, open_syntax, close_syntax, read_rule, farthest, program_rule
  use syntax_rules, only: add_all_rules
  use languages, only: fortran_2028, fortran_2023, fortran_2018, fortran_2008, fortran_2003, fortran_1995, fortran_1990, &
                       fortran_1977, fortran_1966, fortran_1958, fortran_1956, core, lfortran, gnu
  use fixed_form, only: make_free_form
  implicit none
  private
  public :: open_front_end, read_program

contains

  subroutine open_front_end()
    call open_names(spelling)
  end subroutine open_front_end

  subroutine read_program()
    external :: get_byte
    integer :: byte, behind, language, place
    logical :: fits
    call open_buffer(source_text, 1000000)
    call forget_places()
    call get_byte(byte)
    do while (byte > 0)                              ! behind a byte 0 stands something else than Fortran
      call put_byte_to(source_text, byte)
      call get_byte(byte)
    end do
    call put_byte_to(source_text, 10)
    call put_byte_to(source_text, 10)
    call find_language(language)
    if (is_fixed_form(language)) call make_free_form(source_text)
    call open_expressions(language)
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
    place = statement(statement_of(behind))%first
    call fits_alone(place, fits)
    if (fits) call reject_place(place, 'this statement is not possible here')
    call reject(behind, 'does not fit from here')
  end subroutine read_program

  ! Fortran 2023, or the language that the first line names: !$fo language(2008) or !$fo language(1990) form(fixed)
  subroutine find_language(language)
    integer, intent(out) :: language
    language = fortran_2023
    if (.not. first_line_has('!$fo') .or. .not. first_line_has('language(')) return
    language = 0
    if (first_line_has('language(2028)')) language = fortran_2028
    if (first_line_has('language(2023)')) language = fortran_2023
    if (first_line_has('language(2018)')) language = fortran_2018
    if (first_line_has('language(2008)')) language = fortran_2008
    if (first_line_has('language(2003)')) language = fortran_2003
    if (first_line_has('language(1995)')) language = fortran_1995
    if (first_line_has('language(1990)')) language = fortran_1990
    if (first_line_has('language(1977)')) language = fortran_1977
    if (first_line_has('language(1966)')) language = fortran_1966
    if (first_line_has('language(1958)')) language = fortran_1958
    if (first_line_has('language(1956)')) language = fortran_1956
    if (first_line_has('language(core)')) then
      language = core
      is_limited = .true.
    end if
    if (first_line_has('language(lfortran)')) language = lfortran
    if (first_line_has('language(gnu)')) then
      language = gnu
      is_extended = .true.
    end if
    if (language > 0) return
    call read_tokens(source_text)
    call reject(1, 'unknown language in the first line')
  end subroutine find_language

  function is_fixed_form(language) result(r)         ! Fortran had nothing else before 1990
    integer, intent(in) :: language
    logical :: r
    r = (language >= fortran_1977 .and. language <= fortran_1956) .or. (first_line_has('!$fo') .and. first_line_has('form(fixed)'))
  end function is_fixed_form

  function first_line_has(text) result(r)
    character(len=*), intent(in) :: text
    logical :: r
    integer :: i, n
    r = .false.
    i = 1
    n = 0                                            ! characters of text that fit
    do while (source_text%c(i) /= achar(10))
      if (source_text%c(i) == text(n + 1:n + 1)) then
        n = n + 1
      else
        n = 0
        if (source_text%c(i) == text(1:1)) n = 1
      end if
      r = n == len(text)
      if (r) return
      i = i + 1
    end do
  end function first_line_has

end module front_end
