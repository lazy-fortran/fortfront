!> procedure(), pointer :: p does not say whether p is a function, but all its calls and targets agree on it (F2023 10.2.2.4)
module pointer_uses
  use messages, only: complain
  use symbols, only: symbol, is_procedure_kind
  implicit none
  private
  public :: note_target, note_use, check_pointer_uses

  integer, parameter :: limit = 2000                 ! what comes behind it is not checked
  integer :: target_of(limit), target_token(limit), targets = 0
  logical :: target_function(limit)
  integer :: used(limit), uses = 0
  logical :: used_function(limit)

contains

  subroutine note_target(s, target, t)               ! s => target at the token t
    integer, intent(in) :: s, target, t
    if (targets == limit .or. .not. is_procedure_kind(target)) return
    if (symbol(target)%inner == 0) return
    targets = targets + 1
    target_of(targets) = s
    target_token(targets) = t
    target_function(targets) = symbol(target)%result > 0
  end subroutine note_target

  subroutine note_use(s, is_function)                ! a call
    integer, intent(in) :: s
    logical, intent(in) :: is_function
    if (uses == limit) return
    if (.not. symbol(s)%is_pointer .or. symbol(s)%target > 0 .or. symbol(s)%type > 0) return
    uses = uses + 1
    used(uses) = s
    used_function(uses) = is_function
  end subroutine note_use

  subroutine check_pointer_uses()                    ! at the end of a file
    integer :: i, k
    do i = 1, targets
      do k = 1, uses
        if (used(k) /= target_of(i) .or. (used_function(k) .eqv. target_function(i))) cycle
        call complain(target_token(i), 'calls of this pointer do not fit: one is a function, the other a subroutine')
        exit
      end do
    end do
    targets = 0
    uses = 0
  end subroutine check_pointer_uses

end module pointer_uses
