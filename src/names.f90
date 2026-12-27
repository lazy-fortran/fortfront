! Names: each is stored once and known by its number, 1, 2, 3, ...
module names
  use buffers, only: buffer, open_buffer, put_byte_to
  implicit none
  private
  public :: name_table, open_names, enter_name, enter_text, put_name

  type :: name_table
    type(buffer) :: text                             ! all names, one behind the other
    integer, allocatable :: first(:)                 ! first character of a name. The entry behind the last name is its end
    integer, allocatable :: next(:)                  ! next name with the same hash
    integer, allocatable :: hash(:)                  ! first name with a hash
    integer :: count
  end type name_table

contains

  subroutine open_names(t)
    type(name_table), intent(inout) :: t
    integer, parameter :: room = 4096
    integer :: i
    call open_buffer(t%text, 16*room)
    if (allocated(t%first)) deallocate (t%first, t%next, t%hash)          ! a program can read one source after the other
    allocate (t%first(room), t%next(room), t%hash(2*room))
    do i = 1, 2*room
      t%hash(i) = 0
    end do
    t%first(1) = 1
    t%count = 0
  end subroutine open_names

  subroutine enter_text(t, text, n)                  ! n = number of the name
    type(name_table), intent(inout) :: t
    character(len=*), intent(in) :: text
    integer, intent(out) :: n
    integer :: i
    do i = 1, len(text)
      call put_byte_to(t%text, ichar(text(i:i)))
    end do
    call find_last(t, n)
  end subroutine enter_text

  subroutine enter_name(t, text, n)
    type(name_table), intent(inout) :: t
    character(len=1), intent(in) :: text(:)
    integer, intent(out) :: n
    integer :: i
    do i = 1, size(text)
      call put_byte_to(t%text, ichar(text(i)))
    end do
    call find_last(t, n)
  end subroutine enter_name

  ! The characters behind the last name are looked for and removed if they are known, otherwise they become a name
  subroutine find_last(t, n)
    type(name_table), intent(inout) :: t
    integer, intent(out) :: n
    integer :: start, length, place
    start = t%first(t%count + 1)
    length = t%text%length + 1 - start
    place = hash_of(t, start, t%text%length)
    n = t%hash(place)
    do while (n /= 0)
      if (t%first(n + 1) - t%first(n) == length) then
        if (same(t, t%first(n), start, length)) then
          t%text%length = start - 1
          return
        end if
      end if
      n = t%next(n)
    end do
    if (t%count + 2 > size(t%next)) then
      call enlarge(t)
      place = hash_of(t, start, t%text%length)
    end if
    t%count = t%count + 1
    n = t%count
    t%first(n + 1) = t%text%length + 1
    t%next(n) = t%hash(place)
    t%hash(place) = n
  end subroutine find_last

  subroutine enlarge(t)
    type(name_table), intent(inout) :: t
    integer, allocatable :: first(:)
    integer :: n, place, room
    room = 2*size(t%next)
    allocate (first(room))
    do n = 1, t%count + 1
      first(n) = t%first(n)
    end do
    call move_alloc(first, t%first)
    deallocate (t%next, t%hash)
    allocate (t%next(room), t%hash(2*room))
    do n = 1, 2*room
      t%hash(n) = 0
    end do
    do n = 1, t%count
      place = hash_of(t, t%first(n), t%first(n + 1) - 1)
      t%next(n) = t%hash(place)
      t%hash(place) = n
    end do
  end subroutine enlarge

  function hash_of(t, from, to) result(place)
    type(name_table), intent(in) :: t
    integer, intent(in) :: from, to
    integer :: place, i
    place = 0
    do i = from, to
      place = iand(31*place + ichar(t%text%c(i)), 16777215)
    end do
    place = mod(place, size(t%hash)) + 1
  end function hash_of

  function same(t, a, b, length) result(r)
    type(name_table), intent(in) :: t
    integer, intent(in) :: a, b, length
    logical :: r
    integer :: i
    r = .false.
    do i = 0, length - 1
      if (t%text%c(a + i) /= t%text%c(b + i)) return
    end do
    r = .true.
  end function same

  subroutine put_name(b, t, n)
    type(buffer), intent(inout) :: b
    type(name_table), intent(in) :: t
    integer, intent(in) :: n
    integer :: i
    do i = t%first(n), t%first(n + 1) - 1
      call put_byte_to(b, ichar(t%text%c(i)))
    end do
  end subroutine put_name

end module names
