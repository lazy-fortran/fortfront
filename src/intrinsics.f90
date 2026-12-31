! The intrinsic procedures and modules as tables: names, arguments, result (J3/24-007, table 16.1 and clauses 16.7 to 18).
module intrinsics
  use, intrinsic :: iso_fortran_env, only: int64
  use fortran_tokens, only: spelling
  use names, only: enter_name, enter_text
  use messages, only: is_extended, newest_standard, runs_on_arm64, runs_on_macos, lacks_real_10
  use symbols, only: b_derived, b_any, get_type, enter, symbol, s_intrinsic, s_module, s_constant, s_type, t_integer, &
                     t_character, open_scope, leave_scope, current_scope, enter_alias, scope, entry, find_in, &
                     access_private, s_generic, s_function, s_variable, t_logical, intent_in, enter_at, add_specific
  implicit none
  private
  public :: kinds_default, kinds_double, kinds_same
  public :: t_team, intrinsic, enter_intrinsics, argument_record, argument
  public :: i_iand, i_ior, i_ieor, i_ishft, i_mod, i_min, i_max, i_abs, i_int, i_ichar, i_achar, i_index, i_len, i_len_trim, &
            i_size, i_allocated, i_move_alloc
  public :: i_shape, i_lbound, i_ubound, i_matmul, i_reshape, i_spread, i_pack, i_unpack, i_transpose, i_maxloc, i_minloc, &
            i_findloc, i_transfer, i_dot_product, i_null, i_present, i_associated, i_kind, i_selected_int, i_selected_logical, &
            i_selected_real, i_compiler_options, i_compiler_version, &
            i_bit_size, i_huge, i_not, i_shiftl, i_shiftr, i_shifta, i_modulo, i_range, i_precision, i_digits, i_char, i_rank, &
            i_repeat, i_reduce, i_cshift, i_eoshift, i_storage, i_real, i_selected_char, i_popcnt, i_leadz, i_trailz, i_sign, &
            i_ibset, i_ibclr, i_btest, i_merge, i_logical, i_bessel, i_next, i_trim, i_nint, i_floor, i_ceiling, i_c_sizeof, &
            i_dim, &
            i_new_line, i_iachar, i_maxval, i_minval, i_sum, i_product, i_count, i_any, i_all, i_max_real, i_c_function, &
            i_minexponent, i_maxexponent, i_radix, i_lcobound, i_ucobound, i_coshape, i_this_image, i_no_images, i_image_index, &
            i_selected_unsigned, i_is_end, i_is_eor
  public :: add, add_statement, enter_dec_names, other, x_double_complex, x_long, x_short, x_unsigned
  public :: x_first, x_integer, x_kind, x_character, x_logical, x_nothing, x_real, x_double, x_complex, x_part, x_absolute, &
            x_special, x_derived, x_round, x_text, x_real_first
  public :: c_elemental, c_inquiry, c_reduction, c_special, c_subroutine, c_impure
  public :: want_scalar, want_array, want_vector

  integer, parameter :: i_iand = 1, i_ior = 2, i_ieor = 3, i_ishft = 4, i_mod = 5, i_min = 6, i_max = 7, i_abs = 8, i_int = 9, &
                        i_ichar = 10, i_achar = 11, i_index = 12, i_len = 13, i_len_trim = 14, i_size = 15, i_allocated = 16, &
                        i_move_alloc = 17
  integer, parameter :: i_shape = 18, i_lbound = 19, i_ubound = 20, i_matmul = 21, i_reshape = 22, i_spread = 23, i_pack = 24, &
                        i_unpack = 25, i_transpose = 26, i_maxloc = 27, i_minloc = 28, i_findloc = 29, i_transfer = 30, &
                        i_dot_product = 31, i_null = 32, i_present = 33, i_associated = 34, i_kind = 35, i_selected_int = 36, &
                        i_selected_real = 37, i_bit_size = 38, i_huge = 39, i_not = 40, i_shiftl = 41, i_shiftr = 42, &
                        i_shifta = 43, i_modulo = 44, i_range = 45, i_precision = 46, i_digits = 47, i_char = 48, i_rank = 49, &
                        i_repeat = 50, i_reduce = 51, i_cshift = 52, i_eoshift = 53, i_storage = 54, i_real = 55, &
                        i_selected_char = 56, i_popcnt = 57, i_leadz = 58, i_trailz = 59, i_sign = 60
  integer, parameter :: i_ibset = 61, i_ibclr = 62, i_btest = 63, i_merge = 64, i_logical = 65, i_bessel = 66, i_next = 67, &
                        i_trim = 68, i_nint = 69, i_floor = 70, i_ceiling = 71, i_c_sizeof = 72, i_dim = 73, i_new_line = 74, &
                        i_iachar = 75, i_maxval = 76, i_minval = 77, i_sum = 78, i_product = 79, i_count = 80, i_any = 81, &
                        i_all = 82, i_max_real = 83, i_c_function = 84, i_minexponent = 85, &
                        i_maxexponent = 86, i_radix = 87, i_lcobound = 88, i_ucobound = 89, i_coshape = 90, &
                        i_this_image = 91, i_no_images = 92, i_image_index = 93, i_selected_unsigned = 94, &
                        i_selected_logical = 95, &
                        i_compiler_options = 96, i_compiler_version = 97, i_is_end = 98, i_is_eor = 99
  integer, parameter :: other = 0                    ! gets the next number
  integer, parameter :: intrinsic_limit = 500

  ! What the result is. With an argument named kind it has this kind
  integer, parameter :: x_first = 1                  ! type of the first argument
  integer, parameter :: x_integer = 2, x_kind = 3, x_character = 4, x_logical = 5, x_nothing = 6, x_real = 7, x_double = 8
  integer, parameter :: x_complex = 9
  integer, parameter :: x_part = 10                  ! real, with the kind of the complex argument
  integer, parameter :: x_absolute = 11              ! the same for complex, otherwise the type of the first argument
  integer, parameter :: x_special = 12               ! found by a rule of its own
  integer, parameter :: x_derived = 13               ! a type of the module
  integer, parameter :: x_round = 14                 ! type of the first argument, or real with a kind
  integer, parameter :: x_text = 15                  ! text of a length that is not known
  integer, parameter :: x_real_first = 16            ! real of the default kind or of a complex argument

  integer, parameter :: x_double_complex = 17
  integer, parameter :: x_long = 18                  ! integer(int64)
  integer, parameter :: x_short = 19                 ! integer(int16)
  integer, parameter :: x_unsigned = 20              ! language gnu

  integer, parameter :: c_elemental = 1              ! works on each element
  integer, parameter :: c_inquiry = 2                ! one value about an argument
  integer, parameter :: c_reduction = 3              ! of an array to one value, or along dim
  integer, parameter :: c_special = 4, c_subroutine = 5, c_impure = 6
  type :: intrinsic_record
    integer :: rule                                  ! number of the one whose type, rank and value are found in the same way
    integer :: fewest, most                          ! arguments
    integer :: result
    integer :: base                                  ! that all arguments must have, 0: any
    integer :: class
    integer :: first                                 ! argument
    integer :: count                                 ! of arguments in the table. The last one can stand for several: most > count
    integer :: kinds                                 ! that the arguments need, 0: any
    logical :: has_loose_kinds                       ! but not in the dialect gnu
  end type intrinsic_record
  type(intrinsic_record) :: intrinsic(intrinsic_limit)
  logical :: is_taken(intrinsic_limit)
  integer :: last_number

  integer, parameter :: kinds_default = 1, kinds_double = 2, kinds_same = 3
  integer, parameter :: want_any = 0, want_scalar = 1, want_array = 2, want_vector = 3
  type :: argument_record
    integer :: name
    integer :: bases                                 ! sum of 2**base. 0: the type of the first argument
    integer :: want
    logical :: is_optional
    logical :: is_given                              ! the procedure gives it a value
    integer :: elements                              ! that it needs at least
  end type argument_record
  type(argument_record) :: argument(1500)
  integer :: arguments
  integer :: t_team
  logical :: in_module                               ! the names that are being entered
  integer :: module_type                             ! result of x_derived
  integer :: last_value                              ! of a constant of this type

contains

  subroutine enter_intrinsics()                      ! into the outermost scope
    integer :: i
    arguments = 0
    last_number = 100
    do i = 1, intrinsic_limit
      is_taken(i) = .false.
    end do
    module_type = 0
    in_module = .false.
    call enter_basics()
    call enter_mathematics()
    call enter_numbers()
    call enter_bits()
    call enter_texts()
    call enter_arrays()
    call enter_inquiries()
    call enter_subroutines()
    call enter_images()
    call enter_old_names()
    in_module = .true.
    call enter_kinds()
    call enter_c_binding()
    call enter_ieee()
    in_module = .false.
  end subroutine enter_intrinsics

  !> The names of DEC for integers of 1, 2, 4 and 8 bytes. * is b, i, j and k in turn
  subroutine enter_dec_names()
    call enter_dec('babs abs,*iabs abs,*iand iand,*ior ior,*ieor ieor,*mod mod,*not not,b*test btest,float* float,')
    call enter_dec('bbclr ibclr,*ibclr ibclr,bbits ibits,*ibits ibits,bbset ibset,*ibset ibset,bshft ishft,*ishft ishft,')
    call enter_dec('bshftc ishftc,*ishftc ishftc,*mvbits mvbits,')
  end subroutine enter_dec_names

  subroutine enter_dec(text)                         ! the name of DEC, a blank, the usual name, a comma
    character(len=*), intent(in) :: text
    character(len=4), parameter :: letters = 'bijk'
    character(len=8) :: name
    integer :: first, blank, star, i, k, n, s
    first = 1
    blank = 1
    do i = 1, len(text)
      if (text(i:i) == ' ') blank = i
      if (text(i:i) == ',') then
        call enter_text(spelling, text(blank + 1:i - 1), n)
        s = entry(find_in(current_scope, n))%symbol
        name = text(first:blank - 1)
        star = index(name, '*')
        do k = 1, 4
          if (star > 0) name(star:star) = letters(k:k)
          call enter_text(spelling, name(1:blank - first), n)
          if (find_in(current_scope, n) == 0) call enter_alias(n, s, 0)
        end do
        first = i + 1
      end if
    end do
  end subroutine enter_dec

  ! A procedure of the dialect gnu that is called with call. A function with the same name is another one: it is found by the
  ! name, and its result is this one, which gets a name of its own
  subroutine add_statement(name, own_name, list)
    character(len=*), intent(in) :: name, own_name, list
    integer :: n, e, s
    call enter_text(spelling, name, n)
    e = find_in(current_scope, n)
    if (e == 0) then
      call add(name, other, c_impure, x_nothing, list)
      return
    end if
    call add(own_name, other, c_impure, x_nothing, list)
    call enter_text(spelling, own_name, n)
    s = find_in(current_scope, n)
    symbol(entry(e)%symbol)%result = entry(s)%symbol
  end subroutine add_statement

  ! Arguments: name, ? if it can be missing, letters of the types: i r c l h (character) e (derived) b (z'ff') p (procedure) . (all)
  ! t (that of the first argument). = one value, * array, 1 with one dimension. + the last argument can be repeated
  subroutine add(name, number, class, result, list)
    character(len=*), intent(in) :: name, list
    integer, intent(in) :: number, class, result
    integer :: n, s, first
    if (newest_standard < 9999 .and. .not. in_module) then
      if (.not. is_known_name(name)) return
    end if
    call enter_text(spelling, name, n)
    s = 0
    call enter(n, s_intrinsic, 0, s)
    if (in_module) call hide_new_name(name)
    call add_row(s, number, class, result, first)
    symbol(s)%type = module_type
    call read_arguments(list, first)
  end subroutine add

  function is_known_name(name) result(is_known)      ! to the standard that -std= gives. gfortran has the same years
    character(len=*), intent(in) :: name
    logical :: is_known
    is_known = .true.
    if (newest_standard < 2003) then
      call look_up(name, ' command_argument_count extends_type_of get_command get_command_argument ', is_known)
      call look_up(name, ' get_environment_variable is_iostat_end is_iostat_eor move_alloc new_line ', is_known)
      call look_up(name, ' same_type_as selected_char_kind ', is_known)
    end if
    if (newest_standard < 2008) then
      call look_up(name, ' acosh asinh atanh bessel_j0 bessel_j1 bessel_jn bessel_y0 bessel_y1 bessel_yn ', is_known)
      call look_up(name, ' bge bgt ble blt dshiftl dshiftr erf erfc erfc_scaled execute_command_line ', is_known)
      call look_up(name, ' findloc gamma hypot iall iany image_index iparity is_contiguous lcobound leadz ', is_known)
      call look_up(name, ' log_gamma maskl maskr merge_bits norm2 num_images parity popcnt poppar shifta ', is_known)
      call look_up(name, ' shiftl shiftr storage_size this_image trailz ucobound atomic_define atomic_ref ', is_known)
      call look_up(name, ' atomic_int_kind atomic_logical_kind character_kinds int8 int16 int32 int64 ', is_known)
      call look_up(name, ' integer_kinds logical_kinds real32 real64 real128 real_kinds ', is_known)
      call look_up(name, ' iostat_inquire_internal_unit stat_locked stat_locked_other_image ', is_known)
      call look_up(name, ' stat_stopped_image stat_unlocked lock_type compiler_options compiler_version ', is_known)
      call look_up(name, ' c_sizeof ', is_known)
    end if
    if (newest_standard < 2018) then
      call look_up(name, ' atomic_add atomic_and atomic_cas atomic_fetch_add atomic_fetch_and ', is_known)
      call look_up(name, ' atomic_fetch_or atomic_fetch_xor atomic_or atomic_xor co_broadcast co_max ', is_known)
      call look_up(name, ' co_min co_reduce co_sum coshape event_query failed_images get_team image_status ', is_known)
      call look_up(name, ' out_of_range random_init rank reduce stopped_images team_number event_type ', is_known)
      call look_up(name, ' team_type current_team initial_team parent_team stat_failed_image ', is_known)
      call look_up(name, ' stat_unlocked_failed_image c_ptrdiff_t ', is_known)
    end if
    if (newest_standard < 2023) then
      call look_up(name, ' acosd asind atand atan2d cosd sind tand acospi asinpi atanpi atan2pi cospi ', is_known)
      call look_up(name, ' sinpi tanpi next previous selected_logical_kind split tokenize logical8 ', is_known)
      call look_up(name, ' logical16 logical32 logical64 real16 notify_type c_f_strpointer f_c_string ', is_known)
    end if
  end function is_known_name

  subroutine hide_new_name(name)                     ! of a module. The runtime library can still use it
    character(len=*), intent(in) :: name
    integer :: n
    if (newest_standard >= 9999) return
    if (is_known_name(name)) return
    call enter_text(spelling, name, n)
    entry(find_in(current_scope, n))%access = access_private
  end subroutine hide_new_name

  subroutine look_up(name, list, is_known)           ! blanks around all names
    character(len=*), intent(in) :: name, list
    logical, intent(inout) :: is_known
    integer :: i, n
    n = len(name)
    do i = 2, len(list) - n
      if (list(i - 1:i - 1) /= ' ' .or. list(i + n:i + n) /= ' ') cycle
      if (list(i:i + n - 1) == name) is_known = .false.
    end do
  end subroutine look_up

  subroutine add_row(s, number, class, result, n)
    integer, intent(in) :: s, number, class, result
    integer, intent(out) :: n
    n = number
    if (number /= other) then
      if (is_taken(number)) n = other
    end if
    if (n == other) then
      last_number = last_number + 1
      n = last_number
    end if
    is_taken(n) = .true.
    symbol(s)%value = n
    intrinsic(n)%rule = number
    if (number == other) intrinsic(n)%rule = n
    intrinsic(n)%result = result
    intrinsic(n)%class = class
    intrinsic(n)%fewest = 0
    intrinsic(n)%most = 0
    intrinsic(n)%first = arguments + 1
    intrinsic(n)%count = 0
    intrinsic(n)%base = 0
    intrinsic(n)%kinds = 0
    intrinsic(n)%has_loose_kinds = .false.
  end subroutine add_row

  subroutine read_arguments(list, n)
    character(len=*), intent(in) :: list
    integer, intent(in) :: n
    integer :: i, length, base
    character(len=1) :: word(40)
    logical :: in_name
    in_name = .true.
    length = 0
    do i = 1, len(list)
      if (in_name .and. list(i:i) /= ' ') then
        if (list(i:i) == ':' .or. list(i:i) == '?') then
          arguments = arguments + 1
          argument(arguments)%is_optional = list(i:i) == '?'
          argument(arguments)%bases = 0
          argument(arguments)%is_given = .false.
          argument(arguments)%elements = 0
          argument(arguments)%want = want_any
          call enter_name(spelling, word(1:length), argument(arguments)%name)
          intrinsic(n)%count = intrinsic(n)%count + 1
          intrinsic(n)%most = intrinsic(n)%most + 1
          if (list(i:i) == ':') intrinsic(n)%fewest = intrinsic(n)%fewest + 1
          in_name = .false.
          length = 0
        else
          length = length + 1
          word(length) = list(i:i)
        end if
      else if (list(i:i) == ' ') then
        in_name = .true.
      else if (list(i:i) == '=') then
        argument(arguments)%want = want_scalar
      else if (list(i:i) == '*') then
        argument(arguments)%want = want_array
      else if (list(i:i) == '1') then
        argument(arguments)%want = want_vector
      else if (list(i:i) == '+') then
        intrinsic(n)%most = 1000
      else if (list(i:i) /= 't') then
        base = index('irclheabnp.', list(i:i))
        if (base < 11) argument(arguments)%bases = ior(argument(arguments)%bases, ishft(1, base))
        if (base == 11) argument(arguments)%bases = 2047
        if (base == b_derived) argument(arguments)%bases = ior(argument(arguments)%bases, ishft(1, b_any))
      end if
    end do
  end subroutine read_arguments

  subroutine enter_basics()
    call add('iand', i_iand, c_elemental, x_first, 'i:ib j:ib')
    call add('ior', i_ior, c_elemental, x_first, 'i:ib j:ib')
    call add('ieor', i_ieor, c_elemental, x_first, 'i:ib j:ib')
    call add('ishft', i_ishft, c_elemental, x_first, 'i:i shift:i')
    call add('mod', i_mod, c_elemental, x_first, 'a:ir p:t')
    call add('min', i_min, c_elemental, x_first, 'a1:irh a2:t a3?t+')
    call add('max', i_max, c_elemental, x_first, 'a1:irh a2:t a3?t+')
    call add('abs', i_abs, c_elemental, x_absolute, 'a:irc')
    call add('int', i_int, c_elemental, x_integer, 'a:ircb kind?i=')
    call add('ichar', i_ichar, c_elemental, x_integer, 'c:h kind?i=')
    call add('achar', i_achar, c_elemental, x_character, 'i:i kind?i=')
    call add('index', i_index, c_elemental, x_integer, 'string:h substring:h back?l kind?i=')
    call add('len', i_len, c_inquiry, x_integer, 'string:h kind?i=')
    call add('len_trim', i_len_trim, c_elemental, x_integer, 'string:h kind?i=')
    call add('size', i_size, c_inquiry, x_integer, 'array:. dim?i= kind?i=')
    call add('allocated', i_allocated, c_inquiry, x_logical, 'array:.')
    call add('move_alloc', i_move_alloc, c_subroutine, x_nothing, 'from:. to:. stat?i= errmsg?h=')
  end subroutine enter_basics

  subroutine enter_mathematics()
    call add('acos', other, c_elemental, x_first, 'x:rc')
    call add('acosd', other, c_elemental, x_first, 'x:r')
    call add('acosh', other, c_elemental, x_first, 'x:rc')
    call add('acospi', other, c_elemental, x_first, 'x:r')
    call add('asin', other, c_elemental, x_first, 'x:rc')
    call add('asind', other, c_elemental, x_first, 'x:r')
    call add('asinh', other, c_elemental, x_first, 'x:rc')
    call add('asinpi', other, c_elemental, x_first, 'x:r')
    call add('atan', other, c_elemental, x_first, 'y:rc x?r')
    call add('atan2', other, c_elemental, x_first, 'y:r x:t')
    call add('atan2d', other, c_elemental, x_first, 'y:r x:t')
    call add('atan2pi', other, c_elemental, x_first, 'y:r x:t')
    call add('atand', other, c_elemental, x_first, 'y:r x?t')
    call add('atanh', other, c_elemental, x_first, 'x:rc')
    call add('atanpi', other, c_elemental, x_first, 'y:r x?t')
    call add('bessel_j0', other, c_elemental, x_first, 'x:r')
    call add('bessel_j1', other, c_elemental, x_first, 'x:r')
    call add('bessel_jn', i_bessel, c_special, x_special, 'n:i x:ir n2?r')
    call add('bessel_y0', other, c_elemental, x_first, 'x:r')
    call add('bessel_y1', other, c_elemental, x_first, 'x:r')
    call add('bessel_yn', i_bessel, c_special, x_special, 'n:i x:ir n2?r')
    call add('cos', other, c_elemental, x_first, 'x:rc')
    call add('cosd', other, c_elemental, x_first, 'x:r')
    call add('cosh', other, c_elemental, x_first, 'x:rc')
    call add('cospi', other, c_elemental, x_first, 'x:r')
    call add('erf', other, c_elemental, x_first, 'x:r')
    call add('erfc', other, c_elemental, x_first, 'x:r')
    call add('erfc_scaled', other, c_elemental, x_first, 'x:r')
    call add('exp', other, c_elemental, x_first, 'x:rc')
    call add('gamma', other, c_elemental, x_first, 'x:r')
    call add('hypot', other, c_elemental, x_first, 'x:r y:t')
    call add('log', other, c_elemental, x_first, 'x:rc')
    call add('log_gamma', other, c_elemental, x_first, 'x:r')
    call add('log10', other, c_elemental, x_first, 'x:r')
    call add('sin', other, c_elemental, x_first, 'x:rc')
    call add('sind', other, c_elemental, x_first, 'x:r')
    call add('sinh', other, c_elemental, x_first, 'x:rc')
    call add('sinpi', other, c_elemental, x_first, 'x:r')
    call add('sqrt', other, c_elemental, x_first, 'x:rc')
    call add('tan', other, c_elemental, x_first, 'x:rc')
    call add('tand', other, c_elemental, x_first, 'x:r')
    call add('tanh', other, c_elemental, x_first, 'x:rc')
    call add('tanpi', other, c_elemental, x_first, 'x:r')
  end subroutine enter_mathematics

  subroutine enter_numbers()
    call add('aimag', other, c_elemental, x_part, 'z:c')
    call add('aint', other, c_elemental, x_round, 'a:r kind?i=')
    call add('anint', other, c_elemental, x_round, 'a:r kind?i=')
    call add('ceiling', i_ceiling, c_elemental, x_integer, 'a:r kind?i=')
    call add('cmplx', other, c_elemental, x_complex, 'x:ircb y?irb kind?i=')
    call add('conjg', other, c_elemental, x_first, 'z:c')
    call add('dble', other, c_elemental, x_double, 'a:ircb')
    call add('dim', i_dim, c_elemental, x_first, 'x:ir y:t')
    call add('dprod', other, c_elemental, x_double, 'x:r y:r')
    call add('exponent', other, c_elemental, x_integer, 'x:r')
    call add('floor', i_floor, c_elemental, x_integer, 'a:r kind?i=')
    call add('fraction', other, c_elemental, x_first, 'x:r')
    call add('logical', i_logical, c_elemental, x_logical, 'l:l kind?i=')
    call add('modulo', i_modulo, c_elemental, x_first, 'a:ir p:t')
    call add('nearest', other, c_elemental, x_first, 'x:r s:r')
    call add('next', i_next, c_elemental, x_first, 'a:e stat?i')
    call add('previous', i_next, c_elemental, x_first, 'a:e stat?i')
    call add('nint', i_nint, c_elemental, x_integer, 'a:r kind?i=')
    call add('real', i_real, c_elemental, x_real_first, 'a:ircb kind?i=')
    call add('rrspacing', other, c_elemental, x_first, 'x:r')
    call add('scale', other, c_elemental, x_first, 'x:r i:i')
    call add('set_exponent', other, c_elemental, x_first, 'x:r i:i')
    call add('sign', i_sign, c_elemental, x_first, 'a:ir b:t')
    call add('spacing', other, c_elemental, x_first, 'x:r')
  end subroutine enter_numbers

  subroutine enter_bits()
    call add('bge', other, c_elemental, x_logical, 'i:ib j:ib')
    call add('bgt', other, c_elemental, x_logical, 'i:ib j:ib')
    call add('ble', other, c_elemental, x_logical, 'i:ib j:ib')
    call add('blt', other, c_elemental, x_logical, 'i:ib j:ib')
    call add('btest', i_btest, c_elemental, x_logical, 'i:i pos:i')
    call add('dshiftl', other, c_elemental, x_first, 'i:ib j:ib shift:i')
    call add('dshiftr', other, c_elemental, x_first, 'i:ib j:ib shift:i')
    call add('ibclr', i_ibclr, c_elemental, x_first, 'i:i pos:i')
    call add('ibits', other, c_elemental, x_first, 'i:i pos:i len:i')
    call add('ibset', i_ibset, c_elemental, x_first, 'i:i pos:i')
    call add('ishftc', other, c_elemental, x_first, 'i:i shift:i size?i')
    call add('leadz', i_leadz, c_elemental, x_integer, 'i:i')
    call add('maskl', other, c_elemental, x_integer, 'i:i kind?i=')
    call add('maskr', other, c_elemental, x_integer, 'i:i kind?i=')
    call add('merge_bits', other, c_elemental, x_first, 'i:ib j:ib mask:ib')
    call add('not', i_not, c_elemental, x_first, 'i:i')
    call add('popcnt', i_popcnt, c_elemental, x_integer, 'i:i')
    call add('poppar', other, c_elemental, x_integer, 'i:i')
    call add('shifta', i_shifta, c_elemental, x_first, 'i:i shift:i')
    call add('shiftl', i_shiftl, c_elemental, x_first, 'i:i shift:i')
    call add('shiftr', i_shiftr, c_elemental, x_first, 'i:i shift:i')
    call add('trailz', i_trailz, c_elemental, x_integer, 'i:i')
  end subroutine enter_bits

  subroutine enter_texts()
    call add('adjustl', other, c_elemental, x_first, 'string:h')
    call add('adjustr', other, c_elemental, x_first, 'string:h')
    call add('char', i_char, c_elemental, x_character, 'i:i kind?i=')
    call add('iachar', i_iachar, c_elemental, x_integer, 'c:h kind?i=')
    call add('lge', other, c_elemental, x_logical, 'string_a:h string_b:h')
    call add('lgt', other, c_elemental, x_logical, 'string_a:h string_b:h')
    call add('lle', other, c_elemental, x_logical, 'string_a:h string_b:h')
    call add('llt', other, c_elemental, x_logical, 'string_a:h string_b:h')
    call add('new_line', i_new_line, c_inquiry, x_character, 'a:h')
    call add('repeat', i_repeat, c_inquiry, x_text, 'string:h= ncopies:i=')
    call add('scan', other, c_elemental, x_integer, 'string:h set:h back?l kind?i=')
    call add('trim', i_trim, c_inquiry, x_text, 'string:h=')
    call add('verify', other, c_elemental, x_integer, 'string:h set:h back?l kind?i=')
  end subroutine enter_texts

  subroutine enter_arrays()
    call add('all', i_all, c_reduction, x_first, 'mask:l* dim?i=')
    call add('any', i_any, c_reduction, x_first, 'mask:l* dim?i=')
    call add('count', i_count, c_reduction, x_integer, 'mask:l* dim?i= kind?i=')
    call add('cshift', i_cshift, c_special, x_first, 'array:.* shift:i dim?i=')
    call add('dot_product', i_dot_product, c_special, x_special, 'vector_a:ircl1 vector_b:ircl1')
    call add('eoshift', i_eoshift, c_special, x_first, 'array:.* shift:i boundary?. dim?i=')
    call add('findloc', i_findloc, c_special, x_integer, 'array:.* value:. dim?i= mask?l kind?i= back?l=')
    call add('iall', other, c_reduction, x_first, 'array:i* dim?i= mask?l')
    call add('iany', other, c_reduction, x_first, 'array:i* dim?i= mask?l')
    call add('iparity', other, c_reduction, x_first, 'array:i* dim?i= mask?l')
    call add('matmul', i_matmul, c_special, x_special, 'matrix_a:ircl* matrix_b:ircl*')
    call add('maxloc', i_maxloc, c_special, x_integer, 'array:irh* dim?i= mask?l kind?i= back?l=')
    call add('maxval', i_maxval, c_reduction, x_first, 'array:irh* dim?i= mask?l')
    call add('merge', i_merge, c_elemental, x_first, 'tsource:. fsource:t mask:l')
    call add('minloc', i_minloc, c_special, x_integer, 'array:irh* dim?i= mask?l kind?i= back?l=')
    call add('minval', i_minval, c_reduction, x_first, 'array:irh* dim?i= mask?l')
    call add('norm2', other, c_reduction, x_first, 'x:r* dim?i=')
    call add('pack', i_pack, c_special, x_first, 'array:.* mask:l vector?t1')
    call add('parity', other, c_reduction, x_first, 'mask:l* dim?i=')
    call add('product', i_product, c_reduction, x_first, 'array:irc* dim?i= mask?l')
    call add('reduce', i_reduce, c_reduction, x_first, 'array:.* operation:p dim?i= mask?l identity?t= ordered?l=')
    call add('reshape', i_reshape, c_special, x_first, 'source:.* shape:i1 pad?t* order?i1')
    call add('spread', i_spread, c_special, x_first, 'source:. dim:i= ncopies:i=')
    call add('sum', i_sum, c_reduction, x_first, 'array:irc* dim?i= mask?l')
    call add('transfer', i_transfer, c_special, x_special, 'source:. mold:. size?i=')
    call add('transpose', i_transpose, c_special, x_first, 'matrix:.*')
    call add('unpack', i_unpack, c_special, x_first, 'vector:.1 mask:l* field:t')
  end subroutine enter_arrays

  subroutine enter_inquiries()
    call add('associated', i_associated, c_inquiry, x_logical, 'pointer:. target?.')
    call add('bit_size', i_bit_size, c_inquiry, x_first, 'i:i')
    call add('digits', i_digits, c_inquiry, x_integer, 'x:ir')
    call add('epsilon', other, c_inquiry, x_first, 'x:r')
    call add('extends_type_of', other, c_inquiry, x_logical, 'a:e mold:e')
    call add('huge', i_huge, c_inquiry, x_first, 'x:ire')
    call add('is_contiguous', other, c_inquiry, x_logical, 'array:.')
    call add('is_iostat_end', i_is_end, c_elemental, x_logical, 'i:i')
    call add('is_iostat_eor', i_is_eor, c_elemental, x_logical, 'i:i')
    call add('kind', i_kind, c_inquiry, x_integer, 'x:.')
    call add('lbound', i_lbound, c_special, x_integer, 'array:. dim?i= kind?i=')
    call add('maxexponent', i_maxexponent, c_inquiry, x_integer, 'x:r')
    call add('minexponent', i_minexponent, c_inquiry, x_integer, 'x:r')
    call add('null', i_null, c_special, x_special, 'mold?.')
    call add('out_of_range', other, c_elemental, x_logical, 'x:ir mold:ir round?l=')
    call add('precision', i_precision, c_inquiry, x_integer, 'x:rc')
    call add('present', i_present, c_inquiry, x_logical, 'a:.')
    call add('radix', i_radix, c_inquiry, x_integer, 'x:ir')
    call add('range', i_range, c_inquiry, x_integer, 'x:irc')
    call add('rank', i_rank, c_inquiry, x_integer, 'a:.')
    call add('same_type_as', other, c_inquiry, x_logical, 'a:e b:e')
    call add('selected_char_kind', i_selected_char, c_inquiry, x_integer, 'name:h=')
    call add('selected_int_kind', i_selected_int, c_inquiry, x_integer, 'r:i=')
    call add('selected_logical_kind', i_selected_logical, c_inquiry, x_integer, 'bits:i=')
    call add('selected_real_kind', i_selected_real, c_inquiry, x_integer, 'p?i= r?i= radix?i=')
    call add('shape', i_shape, c_special, x_integer, 'source:. kind?i=')
    call add('storage_size', i_storage, c_inquiry, x_integer, 'a:. kind?i=')
    call add('tiny', other, c_inquiry, x_first, 'x:r')
    call add('ubound', i_ubound, c_special, x_integer, 'array:. dim?i= kind?i=')
    call add('command_argument_count', other, c_inquiry, x_integer, '')
  end subroutine enter_inquiries

  subroutine enter_subroutines()
    call add('cpu_time', other, c_impure, x_nothing, 'time:r=')
    call add('date_and_time', other, c_impure, x_nothing, 'date?h= time?h= zone?h= values?i1')
    call add('execute_command_line', other, c_impure, x_nothing, 'command:h= wait?l= exitstat?i= cmdstat?i= cmdmsg?h=')
    call add('get_command', other, c_impure, x_nothing, 'command?h= length?i= status?i= errmsg?h=')
    call add('get_command_argument', other, c_impure, x_nothing, 'number:i= value?h= length?i= status?i= errmsg?h=')
    call add('get_environment_variable', other, c_impure, x_nothing, &
             'name:h= value?h= length?i= status?i= trim_name?l= errmsg?h=')
    call add('mvbits', other, c_subroutine, x_nothing, 'from:i frompos:i len:i to:t topos:i')
    call add('random_init', other, c_impure, x_nothing, 'repeatable:l= image_distinct:l=')
    call add('random_number', other, c_impure, x_nothing, 'harvest:ir')
    call add('random_seed', other, c_impure, x_nothing, 'size?i= put?i1 get?i1')
    call add('split', other, c_subroutine, x_nothing, 'string:h= set:h= pos:i= back?l=')
    call add('system_clock', other, c_impure, x_nothing, 'count?i= count_rate?ir= count_max?i=')
    call add('tokenize', other, c_subroutine, x_nothing, 'string:h= set:h= tokens:hi1 separator?hi1')
  end subroutine enter_subroutines

  subroutine enter_images()
    call add('atomic_add', other, c_subroutine, x_nothing, 'atom:i= value:i= stat?i=')
    call add('atomic_and', other, c_subroutine, x_nothing, 'atom:i= value:i= stat?i=')
    call add('atomic_cas', other, c_subroutine, x_nothing, 'atom:il= old:il= compare:il= new:il= stat?i=')
    call add('atomic_define', other, c_subroutine, x_nothing, 'atom:il= value:t= stat?i=')
    call add('atomic_fetch_add', other, c_subroutine, x_nothing, 'atom:i= value:i= old:i= stat?i=')
    call add('atomic_fetch_and', other, c_subroutine, x_nothing, 'atom:i= value:i= old:i= stat?i=')
    call add('atomic_fetch_or', other, c_subroutine, x_nothing, 'atom:i= value:i= old:i= stat?i=')
    call add('atomic_fetch_xor', other, c_subroutine, x_nothing, 'atom:i= value:i= old:i= stat?i=')
    call add('atomic_or', other, c_subroutine, x_nothing, 'atom:i= value:i= stat?i=')
    call add('atomic_ref', other, c_subroutine, x_nothing, 'value:il= atom:t= stat?i=')
    call add('atomic_xor', other, c_subroutine, x_nothing, 'atom:i= value:i= stat?i=')
    call add('co_broadcast', other, c_subroutine, x_nothing, 'a:. source_image:i= stat?i= errmsg?h=')
    call add('co_max', other, c_subroutine, x_nothing, 'a:irh result_image?i= stat?i= errmsg?h=')
    call add('co_min', other, c_subroutine, x_nothing, 'a:irh result_image?i= stat?i= errmsg?h=')
    call add('co_reduce', other, c_subroutine, x_nothing, 'a:. operation:p result_image?i= stat?i= errmsg?h=')
    call add('co_sum', other, c_subroutine, x_nothing, 'a:irc result_image?i= stat?i= errmsg?h=')
    call add('event_query', other, c_subroutine, x_nothing, 'event:e= count:i= stat?i=')
    call add('coshape', i_coshape, c_special, x_integer, 'coarray:. kind?i=')
    call add('failed_images', i_no_images, c_special, x_integer, 'team?e= kind?i=')
    call add('stopped_images', i_no_images, c_special, x_integer, 'team?e= kind?i=')
    call add('get_team', i_null, c_special, x_special, 'level?i=')
    call add('image_index', i_image_index, c_inquiry, x_integer, 'coarray:. sub:i1 team?ei=')
    call add('image_status', other, c_elemental, x_integer, 'image:i team?e=')
    call add('lcobound', i_lcobound, c_special, x_integer, 'coarray:. dim?i= kind?i=')
    call add('ucobound', i_ucobound, c_special, x_integer, 'coarray:. dim?i= kind?i=')
    call add('num_images', other, c_inquiry, x_integer, 'team?ei=')
    call add('team_number', other, c_inquiry, x_integer, 'team?e=')
    call add('this_image', i_this_image, c_special, x_integer, 'coarray?. dim?i= team?e=')
  end subroutine enter_images

  subroutine enter_old_names()                       ! for one type each (16.8)
    call add('alog', other, c_elemental, x_first, 'x:r')
    call add('alog10', other, c_elemental, x_first, 'x:r')
    call add('amax0', other, c_elemental, x_real, 'a1:i a2:i a3?i+')
    call add('amax1', other, c_elemental, x_first, 'a1:r a2:t a3?t+')
    call add('amin0', other, c_elemental, x_real, 'a1:i a2:i a3?i+')
    call add('amin1', other, c_elemental, x_first, 'a1:r a2:t a3?t+')
    call add('amod', other, c_elemental, x_first, 'a:r p:t')
    call add('cabs', other, c_elemental, x_part, 'a:c')
    call add('ccos', other, c_elemental, x_first, 'x:c')
    call add('cexp', other, c_elemental, x_first, 'x:c')
    call add('clog', other, c_elemental, x_first, 'x:c')
    call add('csin', other, c_elemental, x_first, 'x:c')
    call add('csqrt', other, c_elemental, x_first, 'x:c')
    call add('dabs', other, c_elemental, x_first, 'a:r')
    call add('dacos', other, c_elemental, x_first, 'x:r')
    call add('dasin', other, c_elemental, x_first, 'x:r')
    call add('datan', other, c_elemental, x_first, 'x:r')
    call add('datan2', other, c_elemental, x_first, 'y:r x:t')
    call add('dcos', other, c_elemental, x_first, 'x:r')
    call add('dcosh', other, c_elemental, x_first, 'x:r')
    call add('ddim', other, c_elemental, x_first, 'x:r y:t')
    call add('dexp', other, c_elemental, x_first, 'x:r')
    call add('dint', other, c_elemental, x_first, 'a:r')
    call add('dlog', other, c_elemental, x_first, 'x:r')
    call add('dlog10', other, c_elemental, x_first, 'x:r')
    call add('dmax1', other, c_elemental, x_first, 'a1:r a2:t a3?t+')
    call add('dmin1', other, c_elemental, x_first, 'a1:r a2:t a3?t+')
    call add('dmod', other, c_elemental, x_first, 'a:r p:t')
    call add('dnint', other, c_elemental, x_first, 'a:r')
    call add('dsign', other, c_elemental, x_first, 'a:r b:t')
    call add('dsin', other, c_elemental, x_first, 'x:r')
    call add('dsinh', other, c_elemental, x_first, 'x:r')
    call add('dsqrt', other, c_elemental, x_first, 'x:r')
    call add('dtan', other, c_elemental, x_first, 'x:r')
    call add('dtanh', other, c_elemental, x_first, 'x:r')
    call add('float', other, c_elemental, x_real, 'a:i')
    call add('iabs', other, c_elemental, x_first, 'a:i')
    call add('idim', other, c_elemental, x_first, 'x:i y:t')
    call add('idint', i_int, c_elemental, x_integer, 'a:r')
    call add('idnint', other, c_elemental, x_integer, 'a:r')
    call add('ifix', i_int, c_elemental, x_integer, 'a:r')
    call add('isign', other, c_elemental, x_first, 'a:i b:t')
    call add('max0', other, c_elemental, x_first, 'a1:i a2:t a3?t+')
    call add('max1', i_max_real, c_elemental, x_integer, 'a1:r a2:t a3?t+')
    call add('min0', other, c_elemental, x_first, 'a1:i a2:t a3?t+')
    call add('min1', i_max_real, c_elemental, x_integer, 'a1:r a2:t a3?t+')
    call add('sngl', other, c_elemental, x_real, 'a:r')
  end subroutine enter_old_names

  ! ------ Modules

  subroutine open_module(name)
    character(len=*), intent(in) :: name
    integer :: n, module
    call enter_text(spelling, name, n)
    call enter(n, s_module, 0, module)
    call open_scope(module)
  end subroutine open_module

  subroutine enter_kinds()                           ! the module iso_fortran_env (16.10.2)
    call open_module('iso_fortran_env')
    call add_kind('int8', 1)
    call add_kind('int16', 2)
    call add_kind('int32', 4)
    call add_kind('int64', 8)
    if (is_extended) then
      call add_kind('uint8', 1)
      call add_kind('uint16', 2)
      call add_kind('uint32', 4)
      call add_kind('uint64', 8)
    end if
    call add_kind('real32', 4)
    call add_kind('real64', 8)
    call add_kind('real16', 2)
    call add_kind('real128', 16)
    call add_kind('logical8', 1)
    call add_kind('logical16', 2)
    call add_kind('logical32', 4)
    call add_kind('logical64', 8)
    call add_kind('atomic_int_kind', 4)
    call add_kind('atomic_logical_kind', 4)
    call add_kind('character_storage_size', 8)
    call add_kind('numeric_storage_size', 32)
    call add_kind('file_storage_size', 8)
    call add_kind('input_unit', 5)
    call add_kind('output_unit', 6)
    call add_kind('error_unit', 0)
    call add_kind('iostat_end', -1)
    call add_kind('iostat_eor', -2)
    call add_kind('iostat_inquire_internal_unit', 5018)
    call add_kind('stat_failed_image', 6001)
    call add_kind('stat_locked', 1)
    call add_kind('stat_locked_other_image', 2)
    call add_kind('stat_stopped_image', 6000)
    call add_kind('stat_unlocked', 0)
    call add_kind('stat_unlocked_failed_image', 6002)
    call add_kind('current_team', -1)
    call add_kind('initial_team', -3)
    call add_kind('parent_team', -2)
    call add_list('character_kinds', 2, 0401_int64)
    call add_list('integer_kinds', 5, 1608040201_int64)
    call add_list('logical_kinds', 5, 1608040201_int64)
    if (lacks_real_10) then
      call add_list('real_kinds', 3, 160804_int64)
    else if (runs_on_arm64) then                     ! 10 is the last one, so that the array of the library serves both
      call add_list('real_kinds', 4, 10160804_int64)
    else
      call add_list('real_kinds', 4, 16100804_int64)
    end if
    call add_type('event_type')
    call add_type('lock_type')
    call add_type('notify_type')
    call add_type('team_type')
    t_team = module_type
    call add('compiler_options', i_compiler_options, c_inquiry, x_text, '')
    call add('compiler_version', i_compiler_version, c_inquiry, x_text, '')
    call leave_scope()
  end subroutine enter_kinds

  subroutine add_kind(name, value)
    character(len=*), intent(in) :: name
    integer, intent(in) :: value
    integer :: n, s
    call enter_text(spelling, name, n)
    call enter(n, s_constant, 0, s)
    call hide_new_name(name)
    symbol(s)%type = t_integer
    symbol(s)%value = value
    symbol(s)%is_known = .true.
  end subroutine add_kind

  subroutine add_list(name, elements, value)         ! a constant array of numbers. value: two digits for each, the first ones last
    character(len=*), intent(in) :: name
    integer, intent(in) :: elements
    integer(int64), intent(in) :: value
    integer :: n, s
    call enter_text(spelling, name, n)
    call enter(n, s_constant, 0, s)
    call hide_new_name(name)
    symbol(s)%type = t_integer
    symbol(s)%rank = 1
    symbol(s)%elements = elements
    symbol(s)%value = value
  end subroutine add_list

  subroutine add_type(name)                          ! with components that nobody can see
    character(len=*), intent(in) :: name
    integer :: n, s
    call enter_text(spelling, name, n)
    call enter(n, s_type, 0, s)
    call get_type(b_derived, 0, 0, s, module_type)
    symbol(s)%type = module_type
    last_value = 0
    call open_scope(s)
    call leave_scope()
  end subroutine add_type

  subroutine add_value(name)                         ! a constant of the last type, which gets the next number
    character(len=*), intent(in) :: name
    last_value = last_value + 1
    call add_same(name)
  end subroutine add_value

  subroutine add_same(name)                          ! another name for the last value
    character(len=*), intent(in) :: name
    integer :: n, s
    call enter_text(spelling, name, n)
    call enter(n, s_constant, 0, s)
    symbol(s)%type = module_type
    symbol(s)%value = last_value
    symbol(s)%is_known = .true.
  end subroutine add_same

  subroutine enter_c_binding()                       ! 18.2
    integer :: fast_2, fast_4, long_double
    fast_2 = 8
    fast_4 = 8
    long_double = 10
    if (runs_on_arm64) long_double = 16
    if (runs_on_macos) then
      fast_2 = 2
      fast_4 = 4
      long_double = 8
    end if
    call open_module('iso_c_binding')
    call add_kind('c_int', 4)
    call add_kind('c_short', 2)
    call add_kind('c_long', 8)
    call add_kind('c_long_long', 8)
    call add_kind('c_signed_char', 1)
    call add_kind('c_size_t', 8)
    call add_kind('c_int8_t', 1)
    call add_kind('c_int16_t', 2)
    call add_kind('c_int32_t', 4)
    call add_kind('c_int64_t', 8)
    call add_kind('c_int_least8_t', 1)
    call add_kind('c_int_least16_t', 2)
    call add_kind('c_int_least32_t', 4)
    call add_kind('c_int_least64_t', 8)
    call add_kind('c_int_fast8_t', 1)
    call add_kind('c_int_fast16_t', fast_2)
    call add_kind('c_int_fast32_t', fast_4)
    call add_kind('c_int_fast64_t', 8)
    call add_kind('c_intmax_t', 8)
    call add_kind('c_intptr_t', 8)
    call add_kind('c_ptrdiff_t', 8)
    if (is_extended) call enter_gnu_kinds(fast_2, fast_4)
    call add_kind('c_float', 4)
    call add_kind('c_double', 8)
    call add_kind('c_long_double', long_double)
    call add_kind('c_float128', 16)
    call add_kind('c_float_complex', 4)
    call add_kind('c_double_complex', 8)
    call add_kind('c_long_double_complex', long_double)
    call add_kind('c_float128_complex', 16)
    call add_kind('c_bool', 1)
    call add_kind('c_char', 1)
    call add_character('c_null_char', 0)
    call add_character('c_alert', 7)
    call add_character('c_backspace', 8)
    call add_character('c_form_feed', 12)
    call add_character('c_new_line', 10)
    call add_character('c_carriage_return', 13)
    call add_character('c_horizontal_tab', 9)
    call add_character('c_vertical_tab', 11)
    call add_type('c_funptr')
    call add_same('c_null_funptr')
    call add('c_funloc', i_c_function, c_inquiry, x_derived, 'x:p')
    call add_type('c_ptr')
    call add_same('c_null_ptr')
    call add('c_loc', other, c_inquiry, x_derived, 'x:.')
    call add('c_associated', other, c_inquiry, x_logical, 'c_ptr_1:e= c_ptr_2?e=')
    call add('c_f_pointer', other, c_subroutine, x_nothing, 'cptr:e= fptr:. shape?i1 lower?i1')
    call add('c_f_procpointer', other, c_subroutine, x_nothing, 'cptr:e= fptr:p')
    call add('c_f_strpointer', other, c_subroutine, x_nothing, 'cstrptr:. fstrptr:h nchars?i=')
    call add('c_sizeof', i_c_sizeof, c_inquiry, x_integer, 'x:.')
    call add('f_c_string', other, c_inquiry, x_text, 'string:h= asis?l=')
    call leave_scope()
  end subroutine enter_c_binding

  subroutine enter_gnu_kinds(fast_2, fast_4)
    integer, intent(in) :: fast_2, fast_4
    call add_kind('c_int128_t', 16)
    call add_kind('c_int_least128_t', 16)
    call add_kind('c_int_fast128_t', 16)
    call add_kind('c_unsigned', 4)
    call add_kind('c_unsigned_short', 2)
    call add_kind('c_unsigned_char', 1)
    call add_kind('c_unsigned_long', 8)
    call add_kind('c_unsigned_long_long', 8)
    call add_kind('c_uintmax_t', 8)
    call add_kind('c_uint8_t', 1)
    call add_kind('c_uint16_t', 2)
    call add_kind('c_uint32_t', 4)
    call add_kind('c_uint64_t', 8)
    call add_kind('c_uint128_t', 16)
    call add_kind('c_uint_least8_t', 1)
    call add_kind('c_uint_least16_t', 2)
    call add_kind('c_uint_least32_t', 4)
    call add_kind('c_uint_least64_t', 8)
    call add_kind('c_uint_least128_t', 16)
    call add_kind('c_uint_fast8_t', 1)
    call add_kind('c_uint_fast16_t', fast_2)
    call add_kind('c_uint_fast32_t', fast_4)
    call add_kind('c_uint_fast64_t', 8)
    call add_kind('c_uint_fast128_t', 16)
  end subroutine enter_gnu_kinds

  subroutine add_character(name, value)
    character(len=*), intent(in) :: name
    integer, intent(in) :: value
    integer :: n, s
    call enter_text(spelling, name, n)
    call enter(n, s_constant, 0, s)
    symbol(s)%type = t_character
    symbol(s)%value = value
    symbol(s)%is_known = .true.
  end subroutine add_character

  subroutine enter_ieee()                            ! clause 17
    integer :: e, exceptions
    call open_module('ieee_features')
    call add_type('ieee_features_type')
    call add_value('ieee_datatype')
    call add_value('ieee_denormal')
    call add_value('ieee_divide')
    call add_value('ieee_halting')
    call add_value('ieee_inexact_flag')
    call add_value('ieee_inf')
    call add_value('ieee_invalid_flag')
    call add_value('ieee_nan')
    call add_value('ieee_rounding')
    call add_value('ieee_sqrt')
    call add_value('ieee_subnormal')
    call add_value('ieee_underflow_flag')
    call leave_scope()
    call open_module('ieee_exceptions')
    exceptions = current_scope
    call enter_exceptions()
    call leave_scope()
    call open_module('ieee_arithmetic')
    e = scope(exceptions)%first                      ! it offers everything of ieee_exceptions too
    do while (e > 0)
      call enter_alias((entry(e)%name), (entry(e)%symbol), 0)
      e = entry(e)%next
    end do
    call enter_arithmetic()
    call leave_scope()
  end subroutine enter_ieee

  subroutine enter_exceptions()
    integer :: n, s, item
    call add_type('ieee_status_type')
    call add_type('ieee_modes_type')
    call add_type('ieee_flag_type')
    call add_value('ieee_invalid')
    call add_value('ieee_overflow')
    call add_value('ieee_divide_by_zero')
    call add_value('ieee_underflow')
    call add_value('ieee_inexact')
    do item = 1, 2
      if (item == 1) call enter_text(spelling, 'ieee_all', n)
      if (item == 2) call enter_text(spelling, 'ieee_usual', n)
      call enter(n, s_constant, 0, s)
      symbol(s)%type = module_type
      symbol(s)%rank = 1
      symbol(s)%elements = 7 - 2*item
      symbol(s)%value = 10302                        ! overflow, divide by zero, invalid, the first one last
      if (item == 1) symbol(s)%value = 504010302
    end do
    call add('ieee_get_flag', other, c_subroutine, x_nothing, 'flag:e flag_value:l')
    call add('ieee_get_halting_mode', other, c_subroutine, x_nothing, 'flag:e halting:l')
    call add('ieee_get_modes', other, c_subroutine, x_nothing, 'modes:e=')
    call add('ieee_get_status', other, c_subroutine, x_nothing, 'status_value:e=')
    call add('ieee_set_flag', other, c_subroutine, x_nothing, 'flag:e flag_value:l')
    call add('ieee_set_halting_mode', other, c_subroutine, x_nothing, 'flag:e halting:l')
    call add('ieee_set_modes', other, c_subroutine, x_nothing, 'modes:e=')
    call add('ieee_set_status', other, c_subroutine, x_nothing, 'status_value:e=')
    call add('ieee_support_flag', other, c_inquiry, x_logical, 'flag:e= x?r')
    call add('ieee_support_halting', other, c_inquiry, x_logical, 'flag:e=')
  end subroutine enter_exceptions

  ! operator(==) or operator(/=) for the types of the module, in an entry with the name that operator_name gives
  subroutine add_comparison(name, generic)
    character(len=*), intent(in) :: name
    integer, intent(out) :: generic
    integer :: n
    call enter_text(spelling, name, n)
    call enter(n, s_generic, 0, generic)
  end subroutine add_comparison

  subroutine add_compared(generic, value)            ! two values of the last type. value: 1 if it is true for different ones
    integer, intent(in) :: generic
    integer(int64), intent(in) :: value
    integer :: procedure, a, n, i
    call enter_at(current_scope, 0, s_function, 0, procedure)
    symbol(procedure)%type = t_logical
    symbol(procedure)%value = value
    symbol(procedure)%arguments = 2
    symbol(procedure)%is_elemental = .true.
    symbol(procedure)%is_pure = .true.
    call open_scope(procedure)
    do i = 1, 2
      if (i == 1) call enter_text(spelling, 'x', n)
      if (i == 2) call enter_text(spelling, 'y', n)
      call enter(n, s_variable, 0, a)
      symbol(a)%type = module_type
      symbol(a)%argument = i
      symbol(a)%intent = intent_in
    end do
    call leave_scope()
    call add_specific(generic, symbol(generic)%name, current_scope, procedure)
  end subroutine add_compared

  subroutine enter_arithmetic()
    integer :: equal, different
    call add_comparison('.==.', equal)
    call add_comparison('./=.', different)
    call add_type('ieee_round_type')
    call add_compared(equal, 0_int64)
    call add_compared(different, 1_int64)
    call add_value('ieee_nearest')
    call add_value('ieee_to_zero')
    call add_value('ieee_up')
    call add_value('ieee_down')
    call add_value('ieee_away')
    call add_value('ieee_other')
    call add('ieee_get_rounding_mode', other, c_subroutine, x_nothing, 'round_value:e= radix?i=')
    call add('ieee_set_rounding_mode', other, c_subroutine, x_nothing, 'round_value:e= radix?i=')
    call add('ieee_get_underflow_mode', other, c_subroutine, x_nothing, 'gradual:l=')
    call add('ieee_set_underflow_mode', other, c_subroutine, x_nothing, 'gradual:l=')
    call add('ieee_support_rounding', other, c_inquiry, x_logical, 'round_value:e= x?r')
    call add_type('ieee_class_type')
    call add_compared(equal, 0_int64)
    call add_compared(different, 1_int64)
    call add_value('ieee_signaling_nan')
    call add_value('ieee_quiet_nan')
    call add_value('ieee_negative_inf')
    call add_value('ieee_negative_normal')
    call add_value('ieee_negative_denormal')
    call add_same('ieee_negative_subnormal')
    call add_value('ieee_negative_zero')
    call add_value('ieee_positive_zero')
    call add_value('ieee_positive_denormal')
    call add_same('ieee_positive_subnormal')
    call add_value('ieee_positive_normal')
    call add_value('ieee_positive_inf')
    call add_value('ieee_other_value')
    call add('ieee_class', other, c_elemental, x_derived, 'x:r')
    call add('ieee_value', other, c_elemental, x_first, 'x:r class:e')
    call add('ieee_copy_sign', other, c_elemental, x_first, 'x:r y:r')
    call add('ieee_fma', other, c_elemental, x_first, 'a:r b:t c:t')
    call add('ieee_int', other, c_elemental, x_integer, 'a:r round:e= kind?i=')
    call add('ieee_is_finite', other, c_elemental, x_logical, 'x:r')
    call add('ieee_is_nan', other, c_elemental, x_logical, 'x:r')
    call add('ieee_is_negative', other, c_elemental, x_logical, 'x:r')
    call add('ieee_is_normal', other, c_elemental, x_logical, 'x:r')
    call add('ieee_logb', other, c_elemental, x_first, 'x:r')
    call add('ieee_max', other, c_elemental, x_first, 'x:r y:t')
    call add('ieee_max_mag', other, c_elemental, x_first, 'x:r y:t')
    call add('ieee_max_num', other, c_elemental, x_first, 'x:r y:t')
    call add('ieee_max_num_mag', other, c_elemental, x_first, 'x:r y:t')
    call add('ieee_min', other, c_elemental, x_first, 'x:r y:t')
    call add('ieee_min_mag', other, c_elemental, x_first, 'x:r y:t')
    call add('ieee_min_num', other, c_elemental, x_first, 'x:r y:t')
    call add('ieee_min_num_mag', other, c_elemental, x_first, 'x:r y:t')
    call add('ieee_next_after', other, c_elemental, x_first, 'x:r y:r')
    call add('ieee_next_down', other, c_elemental, x_first, 'x:r')
    call add('ieee_next_up', other, c_elemental, x_first, 'x:r')
    call add('ieee_quiet_eq', other, c_elemental, x_logical, 'a:r b:t')
    call add('ieee_quiet_ge', other, c_elemental, x_logical, 'a:r b:t')
    call add('ieee_quiet_gt', other, c_elemental, x_logical, 'a:r b:t')
    call add('ieee_quiet_le', other, c_elemental, x_logical, 'a:r b:t')
    call add('ieee_quiet_lt', other, c_elemental, x_logical, 'a:r b:t')
    call add('ieee_quiet_ne', other, c_elemental, x_logical, 'a:r b:t')
    call add('ieee_signaling_eq', other, c_elemental, x_logical, 'a:r b:t')
    call add('ieee_signaling_ge', other, c_elemental, x_logical, 'a:r b:t')
    call add('ieee_signaling_gt', other, c_elemental, x_logical, 'a:r b:t')
    call add('ieee_signaling_le', other, c_elemental, x_logical, 'a:r b:t')
    call add('ieee_signaling_lt', other, c_elemental, x_logical, 'a:r b:t')
    call add('ieee_signaling_ne', other, c_elemental, x_logical, 'a:r b:t')
    call add('ieee_real', other, c_elemental, x_real, 'a:ir kind?i=')
    call add('ieee_rem', other, c_elemental, x_first, 'x:r y:r')
    call add('ieee_rint', other, c_elemental, x_first, 'x:r round?e=')
    call add('ieee_scalb', other, c_elemental, x_first, 'x:r i:i')
    call add('ieee_signbit', other, c_elemental, x_logical, 'x:r')
    call add('ieee_unordered', other, c_elemental, x_logical, 'x:r y:r')
    call add('ieee_selected_real_kind', i_selected_real, c_inquiry, x_integer, 'p?i= r?i= radix?i=')
    call add('ieee_support_datatype', other, c_inquiry, x_logical, 'x?r')
    call add('ieee_support_denormal', other, c_inquiry, x_logical, 'x?r')
    call add('ieee_support_divide', other, c_inquiry, x_logical, 'x?r')
    call add('ieee_support_inf', other, c_inquiry, x_logical, 'x?r')
    call add('ieee_support_io', other, c_inquiry, x_logical, 'x?r')
    call add('ieee_support_nan', other, c_inquiry, x_logical, 'x?r')
    call add('ieee_support_sqrt', other, c_inquiry, x_logical, 'x?r')
    call add('ieee_support_standard', other, c_inquiry, x_logical, 'x?r')
    call add('ieee_support_subnormal', other, c_inquiry, x_logical, 'x?r')
    call add('ieee_support_underflow_control', other, c_inquiry, x_logical, 'x?r')
  end subroutine enter_arithmetic

end module intrinsics
