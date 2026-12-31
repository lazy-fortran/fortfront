!> A module can stand behind the program units that use it, as other compilers take it. The tree gets the modules first.
module unit_order
  use fortran_tokens, only: token, statement, statements, tokens, spelling, k_name
  use names, only: enter_text
  use tree, only: node
  use rule_numbers, only: r_module
  implicit none
  private
  public :: put_modules_first

  integer, allocatable :: unit(:), unit_end(:)       ! nodes, and the statements behind them
  logical, allocatable :: is_placed(:)
  integer :: units, last_placed, w_use

contains

  subroutine put_modules_first(program)              ! program: the node with all units
    integer, intent(in) :: program
    integer :: n, i, s
    call enter_text(spelling, 'use', w_use)
    units = 0
    n = node(program)%child
    do while (n > 0)
      units = units + 1
      n = node(n)%next
    end do
    if (units < 2) return
    allocate (unit(units), unit_end(units), is_placed(units))
    n = node(program)%child
    s = 1
    do i = 1, units
      unit(i) = n
      is_placed(i) = .false.
      n = node(n)%next
      unit_end(i) = statements
      if (n > 0) then
        do while (s < statements .and. statement(s)%first < node(n)%token)
          s = s + 1
        end do
        unit_end(i) = s - 1
      end if
    end do
    last_placed = 0
    do i = 1, units
      call place(i, program)
    end do
    node(last_placed)%next = 0
    node(program)%last = last_placed
    deallocate (unit, unit_end, is_placed)
  end subroutine put_modules_first

  recursive subroutine place(i, program)             ! behind the modules that it uses
    integer, intent(in) :: i, program
    integer :: first, s, t, k
    if (is_placed(i)) return
    is_placed(i) = .true.
    first = 1
    if (i > 1) first = unit_end(i - 1) + 1
    do s = first, unit_end(i)
      t = statement(s)%first
      if (t + 2 > tokens) exit
      if (token(t)%kind /= k_name .or. token(t)%value /= w_use) cycle
      t = t + 1
      do while (token(t)%kind /= k_name .and. t < statement(s)%first + 3)   ! use :: m, use, intrinsic :: m
        t = t + 1
      end do
      do k = 1, units
        if (is_module(k, token(t)%value)) call place(k, program)
      end do
    end do
    if (last_placed == 0) then
      node(program)%child = unit(i)
    else
      node(last_placed)%next = unit(i)
    end if
    last_placed = unit(i)
  end subroutine place

  function is_module(k, name) result(answer)
    integer, intent(in) :: k, name
    logical :: answer
    integer :: t
    answer = node(unit(k))%kind == r_module
    if (.not. answer) return
    t = node(node(node(unit(k))%child)%child)%token
    answer = token(t)%value == name
  end function is_module

end module unit_order
