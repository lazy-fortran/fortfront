! The labels of a procedure: each is given once, and those that are used exist.
module labels
  use fortran_tokens, only: statement, statement_of, token, gaps, k_format, spelling, symbol_code
  use names, only: enter_text
  use messages, only: reject
  use tree, only: node, new_node
  use rule_numbers, only: r_format
  use branch_rules, only: check_goto, forget_blocks
  implicit none
  private
  public :: open_labels, use_label, assign_label, wait_for_labels, check_labels, labelled_statement

  integer, allocatable :: used(:), larger(:)         ! tokens
  integer :: uses
  integer :: unit_with(99999)                      ! the last procedure with a label
  integer :: statement_with(99999)                 ! and its statement there
  integer, allocatable :: labelled_statement(:)      ! for the token of a label in use, 0: none
  integer :: units
  integer :: w_type, w_end, w_end_type, w_integer, w_real, w_character, w_logical

  ! assign 10 to i, and the statements that go to i or have it as their format
  integer, parameter :: assigned_limit = 1000
  integer :: assigned(assigned_limit), assignments = 0     ! tokens
  integer :: waiting(assigned_limit), waits = 0            ! nodes, which get all of these labels as children

contains

  subroutine open_labels()
    integer :: i
    call enter_text(spelling, 'type', w_type)
    call enter_text(spelling, 'end', w_end)
    call enter_text(spelling, 'endtype', w_end_type)
    call enter_text(spelling, 'integer', w_integer)
    call enter_text(spelling, 'real', w_real)
    call enter_text(spelling, 'character', w_character)
    call enter_text(spelling, 'logical', w_logical)
    allocate (used(100))
    uses = 0
    units = 0
    call forget_blocks()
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

  subroutine assign_label(t)
    integer, intent(in) :: t
    integer :: i
    do i = 1, assignments
      if (token(assigned(i))%value == token(t)%value) return
    end do
    if (assignments == assigned_limit) call reject(t, 'too many labels are assigned')
    assignments = assignments + 1
    assigned(assignments) = t
  end subroutine assign_label

  subroutine wait_for_labels(n)
    integer, intent(in) :: n
    if (waits == assigned_limit) call reject(node(n)%token, 'too many statements with assigned labels')
    waits = waits + 1
    waiting(waits) = n
  end subroutine wait_for_labels

  subroutine give_labels(first, last)                ! statements. A format gets those of formats, go to the others
    integer, intent(in) :: first, last
    integer :: i, k, s, n, child, before
    logical :: is_format
    do i = 1, waits
      n = node(waiting(i))%child
      before = n
      do k = 1, assignments
        is_format = .false.
        do s = first, last
          if (statement(s)%label == token(assigned(k))%value) is_format = token(statement(s)%first + 1)%kind == k_format
        end do
        if (is_format .neqv. node(waiting(i))%kind == r_format) cycle
        call new_node(0, assigned(k), child)
        node(before)%next = child
        before = child
      end do
    end do
    assignments = 0
    waits = 0
  end subroutine give_labels

  subroutine check_labels(n, procedures)             ! of the unit n without the procedures in it
    integer, intent(in) :: n, procedures
    integer :: i, first, last, label
    units = units + 1
    first = statement_of(node(n)%token)
    last = statement_of(node(node(n)%last)%token)
    if (procedures > 0) last = statement_of(node(procedures)%token)
    call give_labels(first, last)
    do i = first, last
      label = statement(i)%label
      if (label > 0 .and. label <= 99999 .and. .not. stands_in_type(i, first)) then
        if (unit_with(label) == units) &
          call reject(statement(statement_with(label))%first, 'this label is given twice')
        unit_with(label) = units
        statement_with(label) = i
      end if
    end do
    if (procedures > 0) then                         ! end program with a label
      label = statement(statement_of(node(node(n)%last)%token))%label
      if (label > 0 .and. label <= 99999) unit_with(label) = units
    end if
    call make_room()
    do i = 1, uses
      label = token(used(i))%value
      if (label < 1 .or. label > 99999) call reject(used(i), 'no label')
      if (unit_with(label) /= units .and. gaps == 0) call reject(used(i), 'no statement has this label')
      if (unit_with(label) /= units) cycle
      labelled_statement(used(i)) = statement_with(label)
      call check_goto(used(i), statement_with(label))
    end do
    call forget_blocks()
    uses = 0
  end subroutine check_labels

  function stands_in_type(i, first) result(answer)   ! the labels of components are not those of the procedure
    integer, intent(in) :: i, first
    logical :: answer
    integer :: k, t
    answer = .false.
    k = i
    do while (k >= first)
      t = statement(k)%first
      if (token(t)%value == w_type) then             ! type (t) :: a or the beginning of a definition
        answer = token(t + 1)%value /= symbol_code('(', ' ')
        return
      end if
      if (token(t)%value == w_end .or. token(t)%value == w_end_type) return
      if (token(t)%value /= w_integer .and. token(t)%value /= w_real .and. token(t)%value /= w_character .and. &
          token(t)%value /= w_logical) return
      k = k - 1
    end do
  end function stands_in_type

  subroutine make_room()
    integer :: i, before
    before = 0
    if (allocated(labelled_statement)) before = size(labelled_statement)
    if (before >= size(token)) return
    allocate (larger(size(token)))
    do i = 1, before
      larger(i) = labelled_statement(i)
    end do
    do i = before + 1, size(token)
      larger(i) = 0
    end do
    call move_alloc(larger, labelled_statement)
  end subroutine make_room

end module labels
