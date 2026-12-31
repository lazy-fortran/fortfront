! What arguments of intrinsic procedures need besides type and rank: a variable that gets a value, a kind, a size, a later standard.
! The tables name procedures as intrinsics.f90 and gnu_procedures.f90 do, and are read once behind them.
module argument_rules
  use, intrinsic :: iso_fortran_env, only: int64
  use tree, only: e_part
  use intrinsics, only: c_elemental
  use references, only: has_list_of_indices
  use fortran_tokens, only: spelling
  use names, only: enter_text
  use messages, only: object_to, accepts_all, reject, need_standard, year_at, default_integer, default_real, default_double
  use tree, only: node
  use symbols, only: symbol, types, entry, find_in, s_intrinsic, b_character, b_complex, b_integer, b_real
  use intrinsics, only: intrinsic, argument, kinds_default, kinds_double, kinds_same
  use array_sizes, only: count_elements
  use references, only: is_variable, is_unknown
  implicit none
  private
  public :: enter_argument_rules, check_argument_rules

  integer, parameter :: standards_limit = 60
  integer :: later = 0                               ! arguments, or their type, that came with a later standard
  integer :: later_row(standards_limit), later_base(standards_limit), later_year(standards_limit)

contains

  subroutine enter_argument_rules()                  ! behind all procedures, in the outermost scope
    call set_kinds(kinds_default, .true., 'alog alog10 amod dprod ifix cabs ccos cexp clog csin csqrt iabs idim isign')
    call set_kinds(kinds_default, .false., 'amax1 amin1 float max0 min0 amax0 amin0 max1 min1')
    call set_kinds(kinds_double, .true., 'dabs dacos dacosh dasin dasinh datan datan2 datanh dcos dcosh ddim dexp dint dlog dlog10')
    call set_kinds(kinds_double, .true., 'dmod dnint dsign dsin dsinh dsqrt dtan dtanh idint idnint')
    call set_kinds(kinds_double, .true., 'derf derfc dgamma dlgama dbesj0 dbesj1 dbesy0 dbesy1 dcotan dcotand dacosd dasind datand')
    call set_kinds(kinds_double, .true., 'datan2d dcosd dsind dtand dconjg dimag dreal cdabs zabs cdcos zcos cdexp zexp cdlog zlog')
    call set_kinds(kinds_double, .true., 'cdsin zsin cdsqrt zsqrt')
    call set_kinds(kinds_double, .false., 'dmax1 dmin1 sngl')
    call set_kinds(kinds_same, .true., 'atan2 hypot sign atan2d atan2pi')
    call set_kinds(kinds_same, .false., 'dim max min mod modulo')
    call set_given('cpu_time time date_and_time date date_and_time time date_and_time zone date_and_time values')
    call set_given('execute_command_line exitstat execute_command_line cmdstat execute_command_line cmdmsg')
    call set_given('get_command command get_command length get_command status get_command errmsg')
    call set_given('get_command_argument value get_command_argument length get_command_argument status')
    call set_given('get_command_argument errmsg get_environment_variable value get_environment_variable length')
    call set_given('get_environment_variable status get_environment_variable errmsg')
    call set_given('move_alloc stat move_alloc errmsg mvbits to random_number harvest random_seed size random_seed get')
    call set_given('co_sum a co_min a co_max a co_reduce a co_broadcast a')
    call set_given('split pos system_clock count system_clock count_rate system_clock count_max')
    call set_given('atomic_add atom atomic_and atom atomic_cas atom atomic_cas old atomic_define atom atomic_fetch_add atom')
    call set_given('atomic_fetch_add old atomic_fetch_and atom atomic_fetch_and old atomic_fetch_or atom atomic_fetch_or old')
    call set_given('atomic_fetch_xor atom atomic_fetch_xor old atomic_or atom atomic_ref value atomic_xor atom')
    call set_given('stat values lstat values fstat values fget c call_fget c call_fget status fgetc c call_fgetc c')
    call set_given('call_fgetc status call_fput status call_fputc status etime values dtime values call_getenv value')
    call set_given('call_kill status call_system status')
    call set_elements(8, 'random_seed put random_seed get date_and_time values')
    call set_elements(13, 'stat values lstat values fstat values')
    call set_elements(2, 'etime values dtime values')
    call set_elements(1, 'fget c call_fget c fgetc c call_fgetc c fput c call_fput c fputc c call_fputc c')
    call set_year(2003, 0, 'count kind iachar kind ichar kind index kind lbound kind len kind len_trim kind scan kind')
    call set_year(2003, 0, 'shape kind size kind ubound kind verify kind')
    call set_year(2003, b_character, 'max a1 min a1 maxval array minval array maxloc array minloc array')
    call set_year(2003, b_real, 'system_clock count_rate')
    call set_year(2008, 0, 'selected_real_kind radix')
    call set_year(2008, b_complex, 'acos x asin x atan y cosh x sinh x tan x tanh x')
    call set_year(2018, 0, 'move_alloc stat move_alloc errmsg')
  end subroutine enter_argument_rules

  ! ------ The tables

  subroutine next_word(text, place, name)            ! place: behind the last one. name = 0: no other
    character(len=*), intent(in) :: text
    integer, intent(inout) :: place
    integer, intent(out) :: name
    integer :: first
    name = 0
    if (place > len(text)) return
    first = place
    do while (place <= len(text))
      if (text(place:place) == ' ') exit
      place = place + 1
    end do
    call enter_text(spelling, text(first:place - 1), name)
    place = place + 1
  end subroutine next_word

  function number_named(name) result(number)         ! of a procedure, 0: the standard of the program has none
    integer, intent(in) :: name
    integer :: number, e
    number = 0
    e = find_in(1, name)
    if (e == 0) return
    if (symbol(entry(e)%symbol)%kind == s_intrinsic) number = int(symbol(entry(e)%symbol)%value)
  end function number_named

  subroutine set_kinds(kinds, is_always, list)
    integer, intent(in) :: kinds
    logical, intent(in) :: is_always                 ! also in the dialect gnu
    character(len=*), intent(in) :: list
    integer :: place, name, number
    place = 1
    call next_word(list, place, name)
    do while (name > 0)
      number = number_named(name)
      if (number > 0) then
        intrinsic(number)%kinds = kinds
        intrinsic(number)%has_loose_kinds = .not. is_always
      end if
      call next_word(list, place, name)
    end do
  end subroutine set_kinds

  subroutine next_row(list, place, row, is_end)      ! a procedure and its argument. row = 0: not known
    character(len=*), intent(in) :: list
    integer, intent(inout) :: place
    integer, intent(out) :: row
    logical, intent(out) :: is_end
    integer :: procedure, name, number, i
    row = 0
    call next_word(list, place, procedure)
    call next_word(list, place, name)
    is_end = name == 0
    if (is_end) return
    number = number_named(procedure)
    if (number == 0) return
    do i = intrinsic(number)%first, intrinsic(number)%first + intrinsic(number)%count - 1
      if (argument(i)%name == name) row = i
    end do
  end subroutine next_row

  subroutine set_given(list)
    character(len=*), intent(in) :: list
    integer :: place, row
    logical :: is_end
    place = 1
    call next_row(list, place, row, is_end)
    do while (.not. is_end)
      if (row > 0) argument(row)%is_given = .true.
      call next_row(list, place, row, is_end)
    end do
  end subroutine set_given

  subroutine set_elements(elements, list)            ! of an array, or characters of a text
    integer, intent(in) :: elements
    character(len=*), intent(in) :: list
    integer :: place, row
    logical :: is_end
    place = 1
    call next_row(list, place, row, is_end)
    do while (.not. is_end)
      if (row > 0) argument(row)%elements = elements
      call next_row(list, place, row, is_end)
    end do
  end subroutine set_elements

  subroutine set_year(year, base, list)              ! base: with this type, 0: with any
    integer, intent(in) :: year, base
    character(len=*), intent(in) :: list
    integer :: place, row
    logical :: is_end
    place = 1
    call next_row(list, place, row, is_end)
    do while (.not. is_end)
      if (row > 0) then
        later = later + 1
        later_row(later) = row
        later_base(later) = base
        later_year(later) = year
      end if
      call next_row(list, place, row, is_end)
    end do
  end subroutine set_year

  ! ------ The checks

  subroutine check_argument_rules(number, slot)      ! slot: the arguments of this intrinsic procedure, 0: missing
    integer, intent(in) :: number
    integer, intent(in) :: slot(:)
    integer :: i, a, row, base, k
    do i = 1, intrinsic(number)%count
      a = slot(i)
      if (a == 0) cycle
      if (is_unknown(a) .or. node(a)%type <= 0) cycle
      row = intrinsic(number)%first + i - 1
      base = types(node(a)%type)%base
      do k = 1, later
        if (later_row(k) /= row) cycle
        if (later_base(k) == 0 .or. later_base(k) == base) call need_standard(node(a)%token, later_year(k), &
          'an argument of a later standard')
      end do
      if (argument(row)%is_given) then
        if (.not. is_variable(a)) call reject(node(a)%token, 'the procedure changes this argument, it has to be a variable')
        if (node(a)%kind == e_part .and. intrinsic(number)%class /= c_elemental) then
          if (has_list_of_indices(a)) call reject(node(a)%token, 'a list of indices is no variable, and it is changed')
        end if
      end if
      if (argument(row)%elements > 0) call check_room(a, argument(row)%elements)
      if (intrinsic(number)%kinds > 0) call check_kind(number, a, slot(1), i)
    end do
  end subroutine check_argument_rules

  subroutine check_room(a, elements)
    integer, intent(in) :: a, elements
    integer(int64) :: count
    if (types(node(a)%type)%base == b_character) then
      count = types(node(a)%type)%length
    else
      call count_elements(a, count)
    end if
    if (count >= 0 .and. count < elements) call object_to(node(a)%token, 'too small for what the procedure puts there')
  end subroutine check_room

  subroutine check_kind(number, a, first, place)
    integer, intent(in) :: number, a, first, place
    integer :: kind, wanted
    if (intrinsic(number)%has_loose_kinds .and. year_at(node(a)%token) == 9999) return
    kind = types(node(a)%type)%kind
    wanted = kind
    select case (intrinsic(number)%kinds)
    case (kinds_default)
      wanted = default_real
      if (types(node(a)%type)%base == b_integer) wanted = default_integer
    case (kinds_double)
      wanted = default_double
    case (kinds_same)
      if (place > 1 .and. first > 0) wanted = types(node(first)%type)%kind
    end select
    if (kind == 0 .or. wanted == 0 .or. kind == wanted) return
    if (accepts_all) return
    if (types(node(a)%type)%base > b_complex) return
    if (intrinsic(number)%kinds == kinds_double) call object_to(node(a)%token, 'needs double precision')
    if (intrinsic(number)%kinds == kinds_default) call object_to(node(a)%token, 'needs the default kind')
    call reject(node(a)%token, 'other kind than the first argument')
  end subroutine check_kind

end module argument_rules
