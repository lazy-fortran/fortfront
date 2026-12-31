! The directive requires of OpenMP: what a program unit needs from the device, and what is only possible with it
module requires_rules
  use fortran_tokens, only: token, k_name, k_end
  use messages, only: complain
  use symbols, only: symbol, scope, current_scope, entry
  use clause_rules, only: is_word, is_mark, is_one_of, find_clause_from, behind_brackets
  implicit none
  private
  public :: check_requires, forget_requires, note_device, compare_units, has_requirement, check_order_of_atomic, check_ancestor
  public :: n_reverse, n_shared, n_address, n_maps

  integer, parameter :: n_reverse = 1, n_shared = 2, n_address = 3, n_maps = 4
  integer, parameter :: unit_limit = 2000
  integer :: unit_place(unit_limit), units = 0       ! scopes of the program units with a directive or a device
  integer :: order(unit_limit)                       ! the token relaxed, seq_cst ... 0: none
  logical :: uses_device(unit_limit), needs(4*unit_limit)            ! needs: 4 of each unit

contains

  subroutine forget_requires()                       ! another file begins
    units = 0
  end subroutine forget_requires

  function outermost(place) result(p)                ! the scope of the program unit
    integer, intent(in) :: place
    integer :: p, outer
    p = place
    do while (p > 0)
      outer = scope(p)%outer
      if (outer == 0) return
      if (.not. scope(p)%is_block .and. scope(outer)%owner == 0 .and. .not. scope(outer)%is_block) return
      p = outer
    end do
  end function outermost

  subroutine find_unit(place, u)                     ! 0: no room
    integer, intent(in) :: place
    integer, intent(out) :: u
    integer :: p, i
    p = outermost(place)
    do i = 1, units
      u = i
      if (unit_place(i) == p) return
    end do
    u = 0
    if (units == unit_limit .or. p == 0) return
    units = units + 1
    u = units
    unit_place(u) = p
    order(u) = 0
    uses_device(u) = .false.
    needs(4*u - 3) = .false.
    needs(4*u - 2) = .false.
    needs(4*u - 1) = .false.
    needs(4*u) = .false.
  end subroutine find_unit

  !> t: the token requires
  subroutine check_requires(t, place)
    integer, intent(in) :: t, place
    integer :: c, u, again
    if (scope(place)%is_block .or. outermost(place) /= place) then
      call complain(t, 'has to stand among the declarations of a program unit')
      return
    end if
    if (token(t + 1)%kind == k_end) call complain(t, 'needs a clause')
    call find_unit(place, u)
    if (u == 0) return
    c = t + 1
    do while (token(c)%kind == k_name)
      if (.not. is_one_of(c, 'unified_address unified_shared_memory self_maps dynamic_allocators reverse_offload ') .and. &
          .not. is_one_of(c, 'atomic_default_mem_order device_safesync ')) then
        call complain(c, 'no clause of requires')
        return
      end if
      again = first_of(t + 1, c)
      if (again < c) call complain(c, 'the clause stands there twice')
      if (is_word(c, 'reverse_offload')) needs(4*u - 4 + n_reverse) = .true.
      if (is_word(c, 'unified_shared_memory')) needs(4*u - 4 + n_shared) = .true.
      if (is_word(c, 'unified_address')) needs(4*u - 4 + n_address) = .true.
      if (is_word(c, 'self_maps')) needs(4*u - 4 + n_maps) = .true.
      if (is_word(c, 'atomic_default_mem_order')) call note_order(c, u)
      c = c + 1
      if (is_mark(c, '(')) c = behind_brackets(c)
      if (is_mark(c, ',')) c = c + 1
    end do
  end subroutine check_requires

  function first_of(first, c) result(t)              ! the same clause, c itself if there is none in front of it
    integer, intent(in) :: first, c
    integer :: t
    t = first
    do while (t < c)
      if (token(t)%kind == k_name .and. token(t)%value == token(c)%value) return
      t = t + 1
    end do
  end function first_of

  subroutine note_order(c, u)
    integer, intent(in) :: c, u
    integer :: t
    if (.not. is_mark(c + 1, '(')) then
      call complain(c, 'needs an order')
      return
    end if
    t = c + 2
    if (.not. is_one_of(t, 'relaxed seq_cst acq_rel acquire release ')) then
      call complain(t, 'no order of memory')
      return
    end if
    if (order(u) > 0) then
      if (token(order(u))%value /= token(t)%value) call complain(c, 'the program unit already has another order')
    end if
    order(u) = t
  end subroutine note_order

  subroutine note_device(place)                      ! target or declare target
    integer, intent(in) :: place
    integer :: u
    call find_unit(place, u)
    if (u > 0) uses_device(u) = .true.
  end subroutine note_device

  function has_requirement(which) result(answer)     ! the present program unit
    integer, intent(in) :: which
    logical :: answer
    integer :: u
    call find_unit(current_scope, u)
    answer = .true.
    if (u > 0) answer = needs(4*u - 4 + which)
  end function has_requirement

  subroutine compare_units()                         ! all with a device need the same
    integer :: which, u, k, owner
    do which = 1, 4
      do u = 1, units
        owner = scope(unit_place(u))%owner
        if (.not. uses_device(u) .or. needs(4*u - 4 + which) .or. owner == 0) cycle
        do k = 1, units
          if (.not. needs(4*k - 4 + which)) cycle
          if (is_used(unit_place(k), unit_place(u))) cycle
          call complain((symbol(owner)%token), 'other program units have a directive requires that this one lacks')
          exit
        end do
      end do
    end do
  end subroutine compare_units

  function is_used(from, place) result(answer)       ! the unit has names of the module, whose requirements it takes with them
    integer, intent(in) :: from, place
    logical :: answer
    integer :: e, s
    answer = .false.
    e = scope(place)%first
    do while (e > 0 .and. .not. answer)
      s = entry(e)%symbol
      if (s > 0) answer = symbol(s)%scope == from
      e = entry(e)%next
    end do
  end function is_used

  !> atomic without an order. t: directive, first: token of its first clause
  subroutine check_order_of_atomic(t, first)
    integer, intent(in) :: t, first
    integer :: u, c
    call find_unit(current_scope, u)
    if (u == 0) return
    if (order(u) == 0) return
    c = first
    do while (token(c)%kind /= k_end)
      if (is_one_of(c, 'relaxed seq_cst acq_rel acquire release ')) return
      c = c + 1
    end do
    if (find_clause_from(first, 'read') > 0 .and. is_word(order(u), 'release')) &
      call complain(t, 'the order release of requires does not fit to read')
    if (find_clause_from(first, 'write') > 0 .and. is_word(order(u), 'acquire')) &
      call complain(t, 'the order acquire of requires does not fit to write')
  end subroutine check_order_of_atomic

  !> device (ancestor: 1). t: directive, first: token of its first clause, c: the clause
  subroutine check_ancestor(t, first, c, is_target)
    integer, intent(in) :: t, first, c
    logical, intent(in) :: is_target
    integer :: k
    if (.not. is_target) then
      call complain(c, 'ancestor is only possible for target')
      return
    end if
    if (.not. has_requirement(n_reverse)) then
      call complain(c, 'ancestor needs requires reverse_offload in front of it')
      return
    end if
    k = first
    do while (token(k)%kind /= k_end)
      if (is_mark(k, ',')) k = k + 1
      if (token(k)%kind == k_name .and. .not. is_one_of(k, 'device firstprivate private defaultmap map ')) &
        call complain(t, 'ancestor is not possible with this clause')
      k = k + 1
      if (is_mark(k, '(')) k = behind_brackets(k)
    end do
  end subroutine check_ancestor

end module requires_rules
