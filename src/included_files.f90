! Replaces the include lines of a source by their files, for programs that read whole files. In front of an included text and behind it stands
! a line # NUMBER "FILE", so messages name the right place. The compiler of the chain has no files, so this is not written in F1.
module included_files
  use buffers, only: buffer, open_buffer, put_text
  use fixed_form, only: make_free_form
  implicit none
  private
  public :: replace_includes

  integer, parameter :: depth_limit = 20
  character(len=1), parameter :: newline = achar(10)

contains

  ! A line whose file is not found stays. Files are looked for beside the one with the line, then in the folders
  recursive subroutine replace_includes(name, folders, is_fixed, depth, text)
    character(len=*), intent(in) :: name             ! of the file with the text
    character(len=*), intent(in) :: folders(:)
    logical, intent(in) :: is_fixed                  ! the text was in fixed form, and so are its included files
    integer, intent(in) :: depth                     ! 1 for the file itself
    character(len=:), allocatable, intent(inout) :: text
    character(len=:), allocatable :: whole, file, included
    character(len=12) :: number
    integer :: first, last, behind, kept, line
    if (depth > depth_limit) return
    whole = ''
    first = 1
    kept = 1                                         ! from here on nothing has been copied
    line = 0
    do while (first <= len(text))
      last = index(text(first:), newline)
      behind = merge(len(text) + 1, first + last, last == 0)
      last = merge(len(text), behind - 2, last == 0)
      line = line + 1
      call find_file(name, folders, text(first:last), file)
      if (len(file) > 0) then
        call read_file(file, included)
        if (is_fixed) call free_form(included)
        call replace_includes(file, folders, is_fixed, depth + 1, included)
        write (number, '(i0)') line + 1
        whole = whole//text(kept:first - 1)//'# 1 "'//file//'"'//newline//included//'# '//trim(number)//' "'//name//'"'//newline
        kept = behind
      end if
      first = behind
    end do
    if (kept > 1) text = whole//text(kept:)
  end subroutine replace_includes

  subroutine find_file(name, folders, line, file)    ! file: empty if this is no include line or the file is not there
    character(len=*), intent(in) :: name, folders(:), line
    character(len=:), allocatable, intent(out) :: file
    character(len=*), parameter :: word = 'include', capitals = 'INCLUDE'
    character(len=:), allocatable :: wanted
    integer :: i, k, first, last
    logical :: is_there
    file = ''
    i = verify(line, ' '//achar(9))
    if (i == 0 .or. i + len(word) > len(line)) return
    do k = 1, len(word)
      if (line(i + k - 1:i + k - 1) /= word(k:k) .and. line(i + k - 1:i + k - 1) /= capitals(k:k)) return
    end do
    i = i + len(word)
    first = verify(line(i:), ' '//achar(9))
    if (first == 0) return
    first = i + first - 1
    if (scan(line(first:first), '''"') == 0) return
    last = index(line(first + 1:), line(first:first))
    if (last < 2) return
    wanted = line(first + 1:first + last - 1)
    file = name(:scan(name, '/\', back=.true.))//wanted
    inquire (file=file, exist=is_there)
    do i = 1, size(folders)
      if (is_there) return
      file = trim(folders(i))//'/'//wanted
      inquire (file=file, exist=is_there)
    end do
    if (.not. is_there) file = ''
  end subroutine find_file

  subroutine read_file(file, text)                   ! with a line end behind the last line. What cannot be read is empty
    character(len=*), intent(in) :: file
    character(len=:), allocatable, intent(out) :: text
    integer :: unit, length, status
    text = ''
    open (newunit=unit, file=file, access='stream', form='unformatted', action='read', status='old', iostat=status)
    if (status /= 0) return
    inquire (unit=unit, size=length)
    deallocate (text)
    allocate (character(len=max(length, 0)) :: text)
    if (length > 0) read (unit, iostat=status) text
    close (unit)
    if (status /= 0) text = ''
    if (len(text) == 0) return
    if (text(len(text):) /= newline) text = text//newline
  end subroutine read_file

  subroutine free_form(text)
    character(len=:), allocatable, intent(inout) :: text
    type(buffer) :: b
    integer :: i
    call open_buffer(b, len(text) + 1)
    call put_text(b, text)
    call make_free_form(b)
    deallocate (text)
    allocate (character(len=b%length) :: text)
    do i = 1, b%length
      text(i:i) = b%c(i)
    end do
  end subroutine free_form

end module included_files
