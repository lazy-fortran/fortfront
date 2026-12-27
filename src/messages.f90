! What is wrong in a program: the line, the reason and the text at this place.
module messages
  use, intrinsic :: iso_fortran_env, only: int64
  use buffers, only: buffer, open_buffer, put_byte_to, put_decimal, put_text
  use fortran_tokens, only: source_text, token
  implicit none
  private
  public :: reject, limit, is_limited, is_extended

  type(buffer) :: message
  logical :: is_limited = .true.                     ! to Core, for a compiler that knows no more. Set before the input is read

  logical :: is_extended = .false.                   ! the dialect gnu: what is not standard, but usual

contains

  subroutine limit(t, reason)                        ! valid Fortran, but not in Core
    integer, intent(in) :: t
    character(len=*), intent(in) :: reason
    if (is_limited) call reject(t, reason)
  end subroutine limit

  subroutine reject(t, reason)                       ! ends the program
    integer, intent(in) :: t
    character(len=*), intent(in) :: reason
    external :: put_error_byte
    integer :: i, line
    call open_buffer(message, 200)
    line = 1
    do i = 1, min(token(t)%place - 1, source_text%length)
      if (source_text%c(i) == achar(10)) line = line + 1
    end do
    call put_text(message, 'line ')
    call put_decimal(message, int(line, int64))
    call put_text(message, ': ')
    call put_text(message, reason)
    if (token(t)%place <= source_text%length) then
      call put_text(message, ': ')
      i = token(t)%place
      do while (source_text%c(i) /= achar(10) .and. source_text%c(i) /= achar(13))
        call put_byte_to(message, ichar(source_text%c(i)))
        i = i + 1
      end do
    end if
    call put_byte_to(message, 10)
    do i = 1, message%length
      call put_error_byte(ichar(message%c(i)))
    end do
    stop 1
  end subroutine reject

end module messages
