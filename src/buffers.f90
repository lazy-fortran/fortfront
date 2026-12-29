! Texts that grow: the output of the compiler and the characters of all names.
module buffers
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  private
  public :: buffer, open_buffer, put_byte_to, put_text, put_decimal, put_hexadecimal, put_buffer, put_part

  type :: buffer
    character(len=1), allocatable :: c(:)
    integer :: length
  end type buffer

contains

  subroutine open_buffer(b, room)
    type(buffer), intent(inout) :: b
    integer, intent(in) :: room
    if (allocated(b%c)) deallocate (b%c)
    allocate (b%c(room))
    b%length = 0
  end subroutine open_buffer

  subroutine need_room(b, more)
    type(buffer), intent(inout) :: b
    integer, intent(in) :: more
    character(len=1), allocatable :: larger(:)
    integer :: i
    if (b%length + more <= size(b%c)) return
    allocate (larger(2*size(b%c) + more))
    do i = 1, b%length
      larger(i) = b%c(i)
    end do
    call move_alloc(larger, b%c)
  end subroutine need_room

  subroutine put_byte_to(b, byte)
    type(buffer), intent(inout) :: b
    integer, intent(in) :: byte
    if (b%length >= size(b%c)) call need_room(b, 1)
    b%length = b%length + 1
    b%c(b%length) = achar(byte)
  end subroutine put_byte_to

  subroutine put_text(b, text)
    type(buffer), intent(inout) :: b
    character(len=*), intent(in) :: text
    integer :: i
    call need_room(b, len(text))
    do i = 1, len(text)
      b%c(b%length + i) = text(i:i)
    end do
    b%length = b%length + len(text)
  end subroutine put_text

  recursive subroutine put_decimal(b, n)
    type(buffer), intent(inout) :: b
    integer(int64), intent(in) :: n
    if (n < 0) call put_text(b, '-')
    if (n > 9 .or. n < -9) call put_decimal(b, abs(n/10))
    call put_byte_to(b, 48 + int(abs(mod(n, 10_int64))))
  end subroutine put_decimal

  ! The lowest digits of n in lower case. Without a number of digits: all but the zeros in front
  subroutine put_hexadecimal(b, n, digits)
    type(buffer), intent(inout) :: b
    integer(int64), intent(in) :: n
    integer, intent(in) :: digits                    ! 0: as many as needed
    integer :: count, digit, i
    count = digits
    if (count == 0) then
      count = 1
      do i = 2, 16
        if (iand(ishft(n, 4 - 4*i), 15_int64) /= 0) count = i
      end do
    end if
    do i = count, 1, -1
      digit = int(iand(ishft(n, 4 - 4*i), 15_int64))
      if (digit > 9) digit = digit + 39
      call put_byte_to(b, 48 + digit)
    end do
  end subroutine put_hexadecimal

  subroutine put_buffer(b, more)
    type(buffer), intent(inout) :: b
    type(buffer), intent(in) :: more
    call put_part(b, more, 1, more%length)
  end subroutine put_buffer

  subroutine put_part(b, more, first, last)          ! these characters of the other one
    type(buffer), intent(inout) :: b
    type(buffer), intent(in) :: more
    integer, intent(in) :: first, last
    integer :: i, before
    call need_room(b, last - first + 1)
    before = b%length + 1 - first
    do i = first, last
      b%c(before + i) = more%c(i)
    end do
    b%length = before + last
  end subroutine put_part

end module buffers
