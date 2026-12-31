! No statement goes on behind the construct of a directive or comes into it from outside.
module branch_rules
  use fortran_tokens, only: token, statement, statement_of, k_name, k_format
  use messages, only: complain
  use clause_rules, only: is_one_of
  use tree, only: node
  use rule_numbers, only: r_exit_stmt, r_cycle_stmt, r_do_construct, r_directive_construct
  use clause_rules, only: is_mark
  use directive_constructs, only: d_tile, d_assume
  implicit none
  private
  public :: note_block, note_inner_loop, check_goto, check_return, forget_blocks

  integer, parameter :: block_limit = 5000
  integer :: first_of(block_limit), last_of(block_limit), blocks = 0     ! statements
  logical :: is_loop(block_limit)                    ! what stands in front of it and behind it is separate as well
  integer, parameter :: name_limit = 100
  integer :: name_of(name_limit), names              ! of constructs around a statement

contains

  subroutine forget_blocks()                         ! at the end of a procedure
    blocks = 0
  end subroutine forget_blocks

  subroutine note_block(n)                           ! n: directive with its statements
    integer, intent(in) :: n
    call note(n, .false.)
    names = 0
    call check_exits((node(n)%child), 0)
  end subroutine note_block

  subroutine note_inner_loop(n)                      ! a loop of the directive that stands in another one of it
    integer, intent(in) :: n
    call note(n, .true.)
  end subroutine note_inner_loop

  subroutine note(n, loop)
    integer, intent(in) :: n
    logical, intent(in) :: loop
    integer :: last
    if (blocks == block_limit) return
    blocks = blocks + 1
    last = n
    do while (node(last)%last > 0)
      last = node(last)%last
    end do
    first_of(blocks) = statement_of(node(n)%token)
    last_of(blocks) = max(first_of(blocks), statement_of(node(last)%token))
    is_loop(blocks) = loop
  end subroutine note

  subroutine check_goto(t, target)                   ! t: the label in use, target: the statement with it
    integer, intent(in) :: t, target
    integer :: i, s, here, there
    if (is_one_of(statement(target)%first, 'else elseif case ')) &
      call complain(statement(target)%first, 'no statement can go here')
    if (blocks == 0) return
    if (token(statement(target)%first + 1)%kind == k_format) return
    s = statement_of(t)
    do i = 1, blocks
      here = side(i, s)
      there = side(i, target)
      if (here == there) cycle
      if (here /= 0 .and. there /= 0 .and. .not. is_loop(i)) cycle
      call complain(t, 'goes into the construct of a directive or out of it')
      return
    end do
  end subroutine check_goto

  function side(i, s) result(answer)                 ! -1: in front of the block, 0: in it, 1: behind it
    integer, intent(in) :: i, s
    integer :: answer
    answer = 0
    if (s < first_of(i)) answer = -1
    if (s > last_of(i)) answer = 1
  end function side

  subroutine check_return(t)
    integer, intent(in) :: t
    integer :: i, s
    s = statement_of(t)
    do i = 1, blocks
      if (side(i, s) /= 0) cycle
      call complain(t, 'leaves the construct of a directive')
      return
    end do
  end subroutine check_return

  recursive subroutine check_exits(first, inner)     ! inner: so many loops in the construct are around these statements
    integer, intent(in) :: first, inner
    integer :: s, more, before, t
    s = first
    do while (s > 0)
      more = inner
      before = names
      t = node(s)%token
      select case (node(s)%kind)
      case (r_exit_stmt, r_cycle_stmt)
        call check_exit(s, inner)
      case default
        if (node(s)%kind == r_directive_construct .and. node(s)%type /= d_tile .and. node(s)%type /= d_assume) then
          s = node(s)%next                           ! checks its statements on its own
          cycle
        end if
        if (node(s)%kind == r_do_construct) more = inner + 1
        if (node(s)%child > 0 .and. names < name_limit .and. t < size(token)) then
          if (token(t)%kind == k_name .and. is_mark(t + 1, ':')) then
            names = names + 1
            name_of(names) = token(t)%value
          end if
        end if
        call check_exits((node(s)%child), more)
      end select
      names = before
      s = node(s)%next
    end do
  end subroutine check_exits

  subroutine check_exit(s, inner)
    integer, intent(in) :: s, inner
    integer :: i, name
    name = node(s)%child
    if (name == 0) then
      if (inner == 0) call complain(node(s)%token, 'leaves the construct of a directive')
      return
    end if
    do i = 1, names
      if (name_of(i) == token(node(name)%token)%value) return
    end do
    call complain(node(s)%token, 'leaves the construct of a directive')
  end subroutine check_exit

end module branch_rules
