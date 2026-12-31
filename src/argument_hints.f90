! Comments about procedures and loops. Some take the checks of an argument away, as interfaces of MPI have them:
!   !GCC$ attributes no_arg_check :: buffer
!   !DIR$ ignore_tkr (tkr) buffer                      also !DEC$. Without letters: type, kind and rank
! Others only have to be right, as they mean nothing here:
!   !GCC$ attributes stdcall :: p                      only pointers with the same word can point to it
!   !GCC$ unroll 4                                     in front of a loop
module argument_hints
  use names, only: enter_text
  use fortran_tokens, only: source_text, token, tokens, copy_token, spelling, hints, hint, k_name
  use messages, only: complain
  use symbols, only: symbol, scope, entry
  implicit none
  private
  public :: follow_hints, check_unrolling

  integer, parameter :: word_limit = 63

contains

  subroutine follow_hints(s, first, last)            ! those between two tokens, for the arguments of a procedure
    integer, intent(in) :: s, first, last
    integer :: i
    do i = 1, hints
      if (hint(i) > token(first)%place .and. hint(i) < token(last)%place) call follow_hint(s, hint(i))
    end do
  end subroutine follow_hints

  subroutine follow_hint(s, start)
    integer, intent(in) :: s, start
    character(len=word_limit) :: word
    integer :: at, count
    logical :: any_type, any_kind, any_rank, any_gaps, is_checked, has_names
    at = start
    call read_word(at, word, count)
    if (word == 'attributes') then
      call read_word(at, word, count)
      is_checked = word /= 'no_arg_check'
      if (word == 'cdecl') call set_convention(s, at, 0)
      if (word == 'stdcall') call set_convention(s, at, 1)
      if (word == 'fastcall') call set_convention(s, at, 2)
    else
      is_checked = word /= 'ignore_tkr'
    end if
    if (is_checked) return
    any_type = .true.
    any_kind = .true.
    any_rank = .true.
    any_gaps = .false.
    has_names = .false.
    do
      call skip_blanks(at)
      if (source_text%c(at) == '(') then
        at = at + 1
        call read_word(at, word, count)
        any_type = index(word, 't') > 0
        any_kind = index(word, 'k') > 0
        any_rank = index(word, 'r') > 0
        any_gaps = index(word, 'c') > 0
        call skip_blanks(at)
        if (source_text%c(at) /= ')') return
        at = at + 1
      else if (source_text%c(at) == ':' .or. source_text%c(at) == ',') then
        at = at + 1
      else
        call read_word(at, word, count)
        if (count == 0 .and. has_names) return
        has_names = .true.
        call open_argument(s, word(1:count), any_type, any_kind, any_rank, any_gaps)
        if (count == 0) return
        any_type = .true.
        any_kind = .true.
        any_rank = .true.
        any_gaps = .false.
      end if
    end do
  end subroutine follow_hint

  subroutine set_convention(s, start, convention)    ! of the names behind ::
    integer, intent(in) :: s, start, convention
    character(len=word_limit) :: word
    integer :: at, count, name, e
    at = start
    do
      call skip_blanks(at)
      if (source_text%c(at) == ':' .or. source_text%c(at) == ',') then
        at = at + 1
        cycle
      end if
      call read_word(at, word, count)
      if (count == 0) return
      call enter_text(spelling, word(1:count), name)
      if (symbol(s)%name == name) symbol(s)%convention = convention
      e = scope(symbol(s)%inner)%first
      do while (e > 0)
        if (entry(e)%name == name) symbol(entry(e)%symbol)%convention = convention
        e = entry(e)%next
      end do
    end do
  end subroutine set_convention

  subroutine check_unrolling()                       ! !gcc$ unroll 4 in all files, behind the syntax
    character(len=word_limit) :: word
    integer :: i, t, at, count, last
    logical :: is_right
    last = tokens
    do i = 1, hints
      at = hint(i)
      call read_word(at, word, count)
      if (word /= 'unroll' .or. source_text%c(hint(i) - 3) /= 'C' .and. source_text%c(hint(i) - 3) /= 'c') cycle
      call read_word(at, word, count)
      is_right = count > 0 .and. count <= 5
      do t = 1, count
        if (index('0123456789', word(t:t)) == 0) is_right = .false.
      end do
      if (is_right .and. count == 5) is_right = word(1:5) <= '65535'
      if (.not. is_right) then
        call copy_token(last)
        token(tokens)%place = hint(i)
        call complain(tokens, 'needs a number from 0 to 65535')
        cycle
      end if
      do t = 1, last
        if (token(t)%place > hint(i)) exit
      end do
      if (t + 2 > last) cycle
      if (token(t)%kind == k_name) then
        if (is_do(t) .or. is_do(t + 2) .or. source_text%c(token(t)%place) == '!') cycle
      end if
      call complain(t, 'unroll has to stand in front of a loop')
    end do
  end subroutine check_unrolling

  function is_do(t) result(answer)
    integer, intent(in) :: t
    logical :: answer
    integer :: name
    call enter_text(spelling, 'do', name)
    answer = token(t)%kind == k_name .and. token(t)%value == name
  end function is_do

  subroutine skip_blanks(at)                         ! and the change to the next line of the hint
    integer, intent(inout) :: at
    do
      do while (source_text%c(at) == ' ' .or. source_text%c(at) == achar(9))
        at = at + 1
      end do
      if (source_text%c(at) /= '&') return
      at = at + 1
      do while (source_text%c(at) == ' ' .or. source_text%c(at) == achar(9) .or. source_text%c(at) == achar(10) .or. &
                source_text%c(at) == achar(13))
        at = at + 1
        if (at + 5 > source_text%length) return
      end do
      if (source_text%c(at) == '!' .and. source_text%c(at + 4) == '$') at = at + 5
    end do
  end subroutine skip_blanks

  subroutine read_word(at, word, count)              ! in small letters
    integer, intent(inout) :: at
    character(len=word_limit), intent(out) :: word
    integer, intent(out) :: count
    integer :: byte
    logical :: is_part
    word = ' '
    count = 0
    call skip_blanks(at)
    do
      byte = ichar(source_text%c(at))
      if (byte >= ichar('A') .and. byte <= ichar('Z')) byte = byte + 32
      is_part = byte >= ichar('a') .and. byte <= ichar('z') .or. byte >= ichar('0') .and. byte <= ichar('9') .or. &
                byte == ichar('_')
      if (.not. is_part .or. count == word_limit) return
      count = count + 1
      word(count:count) = achar(byte)
      at = at + 1
    end do
  end subroutine read_word

  subroutine open_argument(s, text, any_type, any_kind, any_rank, any_gaps)          ! without a name: all arguments
    integer, intent(in) :: s
    character(len=*), intent(in) :: text
    logical, intent(in) :: any_type, any_kind, any_rank, any_gaps
    integer :: name, e, d
    name = 0
    if (len(text) > 0) call enter_text(spelling, text, name)
    e = scope(symbol(s)%inner)%first
    do while (e > 0)                                 ! the arguments of entry statements stand behind the others
      d = entry(e)%symbol
      e = entry(e)%next
      if (len(text) > 0 .and. symbol(d)%name /= name) cycle
      if (symbol(d)%argument == 0 .or. symbol(d)%is_value .or. symbol(d)%is_procedure) cycle
      symbol(d)%has_any_type = any_type
      symbol(d)%has_any_kind = any_kind
      symbol(d)%has_any_rank = any_rank
      if (any_gaps) symbol(d)%is_contiguous = .false.            ! no copy of an array with gaps
    end do
  end subroutine open_argument

end module argument_hints
