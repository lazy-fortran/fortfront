!> do i = 1, n; call p(); end do: nothing can change i, also not the procedure p that sees i from its host (F2023 11.1.7.4.3)
module loop_calls
  use messages, only: object_to
  use symbols, only: symbol, scope, current_scope, unit_scope, is_procedure_kind, s_variable
  implicit none
  private
  public :: open_counter, close_counter, note_loop_call, note_change, check_loop_calls, forget_loop_calls

  integer, parameter :: limit = 5000                 ! what comes behind it is not checked
  integer :: counter(limit), counters = 0            ! the variables of the loops around the present statement
  integer :: call_symbol(limit), call_counter(limit), call_token(limit), calls = 0
  integer :: change_symbol(limit), change_scope(limit), changes = 0         ! change_scope: of the procedure with the statement

contains

  subroutine forget_loop_calls()
    counters = 0
    calls = 0
    changes = 0
  end subroutine forget_loop_calls

  subroutine open_counter(s)
    integer, intent(in) :: s
    if (counters == limit) return
    counters = counters + 1
    counter(counters) = s
  end subroutine open_counter

  subroutine close_counter()
    counters = max(0, counters - 1)
  end subroutine close_counter

  subroutine note_loop_call(s, t)                    ! of the procedure s at the token t
    integer, intent(in) :: s, t
    integer :: i
    if (.not. is_procedure_kind(s)) return
    do i = 1, counters
      if (calls == limit) return
      if (.not. is_nested(symbol(counter(i))%scope)) cycle         ! gfortran takes the variable of a module
      calls = calls + 1
      call_symbol(calls) = s
      call_counter(calls) = counter(i)
      call_token(calls) = t
    end do
  end subroutine note_loop_call

  function is_nested(outer) result(answer)           ! the present scope stands in the other one
    integer, intent(in) :: outer
    logical :: answer
    integer :: i
    i = current_scope
    do while (i > 0 .and. i /= outer)
      i = scope(i)%outer
    end do
    answer = i > 0
  end function is_nested

  subroutine note_change(s)                          ! of the variable s by the present statement
    integer, intent(in) :: s
    if (changes == limit .or. s <= 0) return
    if (symbol(s)%kind /= s_variable .or. symbol(s)%rank /= 0) return
    if (unit_scope(symbol(s)%scope) == unit_scope(current_scope)) return
    changes = changes + 1
    change_symbol(changes) = s
    change_scope(changes) = unit_scope(current_scope)
  end subroutine note_change

  subroutine check_loop_calls()                      ! when all procedures of the file are known
    integer :: i, k
    do i = 1, calls
      do k = 1, changes
        if (change_symbol(k) /= call_counter(i) .or. change_scope(k) /= symbol(call_symbol(i))%inner) cycle
        call object_to(call_token(i), 'the called procedure changes the variable of a loop around the call')
        exit
      end do
    end do
    call forget_loop_calls()
  end subroutine check_loop_calls

end module loop_calls
