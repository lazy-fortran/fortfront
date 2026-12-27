! The labels of a procedure: each is given once, and those that are used exist.
module labels
  use fortran_tokens, only: statement, statement_of, token, gaps
  use messages, only: reject
  use tree, only: node
  implicit none
  private
  public :: open_labels, use_label, check_labels

  integer, allocatable :: used(:), larger(:)         ! tokens
  integer :: uses
  integer :: unit_with(99999)                      ! the last procedure with a label
  integer :: units

contains

  subroutine open_labels()
    integer :: i
    allocate (used(100))
    uses = 0
    units = 0
    do i = 1, 99999
      unit_with(i) = 0
    end do
  end subroutine open_labels

  subroutine use_label(t)
    integer, intent(in) :: t
    integer :: i
    if (uses == size(used)) then
      allocate (larger(2*uses))
      do i = 1, uses
        larger(i) = used(i)
      end do
      call move_alloc(larger, used)
    end if
    uses = uses + 1
    used(uses) = t
  end subroutine use_label

  subroutine check_labels(n, procedures)             ! of the unit n without the procedures in it
    integer, intent(in) :: n, procedures
    integer :: i, first, last, label
    units = units + 1
    first = statement_of(node(n)%token)
    last = statement_of(node(node(n)%last)%token)
    if (procedures > 0) last = statement_of(node(procedures)%token)
    do i = first, last
      label = statement(i)%label
      if (label > 0 .and. label <= 99999) then
        if (unit_with(label) == units) call reject(statement(i)%first, 'this label is given twice')
        unit_with(label) = units
      end if
    end do
    if (procedures > 0) then                         ! end program with a label
      label = statement(statement_of(node(node(n)%last)%token))%label
      if (label > 0 .and. label <= 99999) unit_with(label) = units
    end if
    do i = 1, uses
      label = token(used(i))%value
      if (label < 1 .or. label > 99999) call reject(used(i), 'no label')
      if (unit_with(label) /= units .and. gaps == 0) call reject(used(i), 'no statement has this label')
    end do
    uses = 0
  end subroutine check_labels

end module labels
