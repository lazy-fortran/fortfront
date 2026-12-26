! The intrinsic procedures as a table: name, number of arguments, result. More come from table 16.1 of the standard.
module intrinsics
  use, intrinsic :: iso_fortran_env, only: int64
  use fortran_tokens, only: spelling
  use names, only: enter_text
  use symbols, only: b_integer, b_character, enter, symbol, s_intrinsic, s_module, s_constant, t_integer, open_scope, leave_scope
  implicit none
  private
  public :: intrinsic, enter_intrinsics
  public :: i_iand, i_ior, i_ieor, i_ishft, i_mod, i_min, i_max, i_abs, i_int, i_ichar, i_achar, i_index, i_len, i_len_trim, &
            i_size, i_allocated, i_move_alloc
  public :: x_first, x_integer, x_kind, x_character, x_logical, x_nothing

  integer, parameter :: i_iand = 1, i_ior = 2, i_ieor = 3, i_ishft = 4, i_mod = 5, i_min = 6, i_max = 7, i_abs = 8, i_int = 9, &
                        i_ichar = 10, i_achar = 11, i_index = 12, i_len = 13, i_len_trim = 14, i_size = 15, i_allocated = 16, &
                        i_move_alloc = 17
  integer, parameter :: intrinsic_limit = 200

  ! The result: type of the first argument, integer, integer of the kind of a second argument, ...
  integer, parameter :: x_first = 1, x_integer = 2, x_kind = 3, x_character = 4, x_logical = 5, x_nothing = 6
  type :: intrinsic_record
    integer :: fewest, most                          ! arguments
    integer :: result
    integer :: base                                  ! that all arguments must have, 0: any
  end type intrinsic_record
  type(intrinsic_record) :: intrinsic(intrinsic_limit)

contains

  subroutine enter_intrinsics()                      ! into the outermost scope
    call add('iand', i_iand, 2, 2, x_first, b_integer)
    call add('ior', i_ior, 2, 2, x_first, b_integer)
    call add('ieor', i_ieor, 2, 2, x_first, b_integer)
    call add('ishft', i_ishft, 2, 2, x_first, b_integer)
    call add('mod', i_mod, 2, 2, x_first, b_integer)
    call add('min', i_min, 2, 100, x_first, b_integer)
    call add('max', i_max, 2, 100, x_first, b_integer)
    call add('abs', i_abs, 1, 1, x_first, b_integer)
    call add('int', i_int, 1, 2, x_kind, b_integer)
    call add('ichar', i_ichar, 1, 1, x_integer, b_character)
    call add('achar', i_achar, 1, 1, x_character, b_integer)
    call add('index', i_index, 2, 2, x_integer, b_character)
    call add('len', i_len, 1, 1, x_integer, b_character)
    call add('len_trim', i_len_trim, 1, 1, x_integer, b_character)
    call add('size', i_size, 1, 1, x_integer, 0)
    call add('allocated', i_allocated, 1, 1, x_logical, 0)
    call add('move_alloc', i_move_alloc, 2, 2, x_nothing, 0)
    call enter_kinds()
  end subroutine enter_intrinsics

  subroutine add(name, number, fewest, most, result, base)
    character(len=*), intent(in) :: name
    integer, intent(in) :: number, fewest, most, result, base
    integer :: n, s
    call enter_text(spelling, name, n)
    call enter(n, s_intrinsic, 0, s)
    symbol(s)%value = number
    intrinsic(number)%fewest = fewest
    intrinsic(number)%most = most
    intrinsic(number)%result = result
    intrinsic(number)%base = base
  end subroutine add

  subroutine enter_kinds()                           ! the module iso_fortran_env (16.10.2)
    integer :: n, module
    call enter_text(spelling, 'iso_fortran_env', n)
    call enter(n, s_module, 0, module)
    call open_scope(module)
    call add_kind('int8', 1)
    call add_kind('int16', 2)
    call add_kind('int32', 4)
    call add_kind('int64', 8)
    call add_kind('real32', 4)
    call add_kind('real64', 8)
    call leave_scope()
  end subroutine enter_kinds

  subroutine add_kind(name, bytes)
    character(len=*), intent(in) :: name
    integer, intent(in) :: bytes
    integer :: n, s
    call enter_text(spelling, name, n)
    call enter(n, s_constant, 0, s)
    symbol(s)%type = t_integer
    symbol(s)%value = bytes
  end subroutine add_kind

end module intrinsics
