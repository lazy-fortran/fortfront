! From the bytes of the input to the tree of the program. Node 1 is the program.
module front_end
  use buffers, only: open_buffer, put_byte_to
  use names, only: open_names
  use fortran_tokens, only: source_text, token, tokens, spelling, read_tokens, k_end
  use messages, only: reject
  use tree, only: open_tree
  use expressions, only: open_expressions
  use syntax, only: open_syntax, close_syntax, read_rule, farthest, program_rule
  use syntax_rules, only: add_all_rules
  implicit none
  private
  public :: open_front_end, read_program

contains

  subroutine open_front_end()
    call open_names(spelling)
    call open_expressions()
    call open_syntax()
    call add_all_rules()
    call close_syntax()
  end subroutine open_front_end

  subroutine read_program()
    external :: get_byte
    integer :: byte, behind
    call open_buffer(source_text, 1000000)
    call get_byte(byte)
    do while (byte >= 0)
      call put_byte_to(source_text, byte)
      call get_byte(byte)
    end do
    call put_byte_to(source_text, 10)
    call put_byte_to(source_text, 10)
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

end module front_end
