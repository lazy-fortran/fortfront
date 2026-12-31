! Arguments of intrinsic procedures that are never right: the bit -1, dimension 4 of a matrix, two texts of different lengths
module value_checks
  use, intrinsic :: iso_fortran_env, only: int64
  use fortran_tokens, only: spelling, token, takes_any_boz
  use names, only: enter_text
  use messages, only: object_to, reject, need_standard, year_at, wraps_numbers, default_integer, is_extended
  use tree, only: node, e_name, e_images, e_member, e_element, e_part, e_named, e_binary, e_implied_do, e_intrinsic, e_call, &
    e_section
  use symbols, only: scope, find_outward
  use symbols, only: symbol, types, b_character, b_integer, b_real, b_derived, b_any, b_procedure, b_nothing, b_typeless, &
                     b_unknown, a_assumed_size, a_explicit, s_constant, s_function, s_variable, is_unsigned, &
                     any_rank, is_procedure_kind
  use intrinsics, only: intrinsic, argument, i_ishft, c_elemental, c_reduction, i_reshape, i_eoshift, i_unpack, i_pack, &
      i_transfer, &
                        i_present, i_associated, i_move_alloc, i_c_sizeof, i_storage, i_lcobound, &
                        i_ucobound, i_selected_real, i_iand, i_ior, i_ieor
  use constant_values, only: find_value, find_element, find_range, find_number, is_constant_expression
  use exact_numbers, only: exact_number, c_zero
  use array_sizes, only: count_elements, count_dimension, bytes_of, part, same_values
  use references, only: has_attribute, is_target, is_unknown, is_variable, same_types, types_fit, is_coarray, is_on_other_image
  use part_checks, only: check_constant_part
  implicit none
  private
  public :: check_lengths, has_gaps
  public :: open_value_checks, check_values, check_shapes, check_loops, is_function_statement

  integer :: n_dim, n_pos, n_len, n_shift, n_size, n_array, n_source, n_p, n_c, n_fsource, n_mask, n_vector_b, n_matrix_b, n_i, &
             n_fptr, n_frompos, n_topos, w_maskl, w_maskr, w_ishftc, w_mvbits, w_complex, w_system_clock, w_random_seed, &
             w_c_loc, w_nearest, w_repeat, w_c_f_pointer, w_c_funloc
  integer :: w_second(6)                             ! functions of Bessel of the second kind
  integer, parameter :: room = 12                    ! for arguments
  integer(int64) :: rounds = 0                       ! of the loops of one constant
  integer(int64), parameter :: element_limit = 1000  ! more of them are not looked at

contains

  subroutine open_value_checks()                     ! before the tokens are read
    call enter_text(spelling, 'dim', n_dim)
    call enter_text(spelling, 'pos', n_pos)
    call enter_text(spelling, 'len', n_len)
    call enter_text(spelling, 'shift', n_shift)
    call enter_text(spelling, 'size', n_size)
    call enter_text(spelling, 'array', n_array)
    call enter_text(spelling, 'source', n_source)
    call enter_text(spelling, 'p', n_p)
    call enter_text(spelling, 'c', n_c)
    call enter_text(spelling, 'fsource', n_fsource)
    call enter_text(spelling, 'mask', n_mask)
    call enter_text(spelling, 'vector_b', n_vector_b)
    call enter_text(spelling, 'matrix_b', n_matrix_b)
    call enter_text(spelling, 'i', n_i)
    call enter_text(spelling, 'fptr', n_fptr)
    call enter_text(spelling, 'frompos', n_frompos)
    call enter_text(spelling, 'topos', n_topos)
    call enter_text(spelling, 'maskl', w_maskl)
    call enter_text(spelling, 'maskr', w_maskr)
    call enter_text(spelling, 'ishftc', w_ishftc)
    call enter_text(spelling, 'mvbits', w_mvbits)
    call enter_text(spelling, 'complex', w_complex)
    call enter_text(spelling, 'system_clock', w_system_clock)
    call enter_text(spelling, 'random_seed', w_random_seed)
    call enter_text(spelling, 'c_loc', w_c_loc)
    call enter_text(spelling, 'c_f_pointer', w_c_f_pointer)
    call enter_text(spelling, 'c_funloc', w_c_funloc)
    call enter_text(spelling, 'nearest', w_nearest)
    call enter_text(spelling, 'repeat', w_repeat)
    call enter_text(spelling, 'bessel_y0', w_second(1))
    call enter_text(spelling, 'bessel_y1', w_second(2))
    call enter_text(spelling, 'bessel_yn', w_second(3))
    call enter_text(spelling, 'besy0', w_second(4))
    call enter_text(spelling, 'besy1', w_second(5))
    call enter_text(spelling, 'besyn', w_second(6))
  end subroutine open_value_checks

  subroutine check_values(n, number, name, slot)     ! slot: the arguments of this intrinsic procedure, 0: missing
    integer, intent(in) :: n, number, name
    integer, intent(in) :: slot(:)
    integer :: i, first, own, a, class
    if (intrinsic(number)%rule == i_selected_real .and. slot(1) == 0 .and. slot(2) == 0) &
      call need_standard(node(n)%token, 2008, 'the precision or the range is missing')
    if (name == w_system_clock) call check_clock(slot)
    if (name == w_random_seed) call check_seed(n, slot)
    if (name == w_c_loc .and. slot(1) > 0) call check_address(slot(1))
    if (name == w_c_f_pointer .and. slot(2) > 0) call check_pointer_for_c(slot(2), slot(3))
    if (name == w_c_f_pointer .and. slot(4) > 0) call need_standard(node(slot(4))%token, 2023, 'lower')
    if (name == w_c_funloc .and. slot(1) > 0) then
      if (year_at(node(n)%token) < 2018) call check_procedure_for_c(slot(1))
    end if
    first = slot(1)
    if (first == 0) return
    class = intrinsic(number)%class
    call check_objects(number, slot)
    do i = 1, intrinsic(number)%count
      a = slot(i)
      if (a == 0) cycle
      if (is_unknown(a)) return
      own = argument(intrinsic(number)%first + i - 1)%name
      if (node(a)%rank == any_rank .and. (class == c_reduction .or. class == c_elemental)) &
        call reject(node(a)%token, 'the number of its dimensions is not known')
      if (name == w_complex) then
        if (is_unsigned(node(a)%type)) call reject(node(a)%token, 'an unsigned number is not possible here')
      end if
      if (i > 1) then
        if (own == n_fptr .and. i < intrinsic(number)%count) then
          if (node(a)%rank > 0 .and. slot(i + 1) == 0) call reject(node(a)%token, 'the shape of this array is missing')
        end if
        if (own == n_dim) call check_dimension(number, first, a, class == c_reduction)
        if (class == c_elemental .or. name == w_mvbits) call check_shapes(first, a, node(a)%token)
        if (own == n_mask .and. intrinsic(number)%rule /= i_unpack) call check_shapes(first, a, node(a)%token)
        if (own == n_vector_b) call check_shapes(first, a, node(a)%token)
        if (own == n_matrix_b) call check_product(first, a)
        if (own == n_fsource) call check_lengths(first, a)
      else if (own == n_c .and. class == c_elemental) then
        call check_character(a)
      end if
    end do
    if (name == w_nearest .and. slot(2) > 0) call check_direction(slot(2))
    if (is_second_bessel(name)) call check_zero(slot(max(1, intrinsic(number)%count)), slot(1))
    if (name == w_repeat .and. slot(2) > 0) call check_count(slot(2))
    call check_bits(number, name, slot)
    select case (intrinsic(number)%rule)
    case (i_reshape)
      call check_reshape(slot(1), slot(2), slot(3), slot(4))
    case (i_eoshift)
      call check_shift(n, slot(1), slot(3), slot(4))
    case (i_unpack)
      call check_shapes(slot(2), slot(3), node(slot(3))%token)
      call check_true(slot(2), slot(1), slot(1))
    case (i_pack)
      if (slot(3) > 0) call check_true(slot(2), slot(3), slot(1))
    case (i_transfer)
      if ((slot(3) == 0 .or. node(slot(2))%rank > 0) .and. &
          bytes_of(node(slot(2))%type) == 0 .and. bytes_of(node(slot(1))%type) > 0) &
        call reject(node(slot(2))%token, 'a type without memory cannot take the value')
    end select
  end subroutine check_values

  function is_second_bessel(name) result(answer)
    integer, intent(in) :: name
    logical :: answer
    integer :: i
    answer = .false.
    do i = 1, size(w_second)
      if (name == w_second(i)) answer = .true.
    end do
  end function is_second_bessel

  subroutine check_zero(last, only)                  ! bessel_yn (1, 0.0) is minus infinity. only: the argument of bessel_y0
    integer, intent(in) :: last, only
    type(exact_number) :: x, y
    logical :: is_known
    integer :: a
    a = last
    if (a == 0) a = only
    if (wraps_numbers) return
    if (types(node(a)%type)%base /= b_real .or. node(a)%rank /= 0) return
    if (.not. is_constant_expression(a)) return
    call find_number(a, x, y, is_known)
    if (is_known .and. x%class == c_zero) call reject(node(a)%token, 'the result is infinite')
  end subroutine check_zero

  !> The same for the calls in the loops of a constant: [(btest(8, i), i = -1, 2)]
  recursive subroutine check_loops(n, is_in_loop)
    integer, intent(in) :: n
    logical, intent(in) :: is_in_loop
    integer :: child, control, index, kind, slot(room), number
    integer(int64) :: first, last, step, i
    logical :: is_known
    if (is_in_loop .and. (node(n)%kind == e_element .or. node(n)%kind == e_part)) call check_constant_part(n)
    if (node(n)%kind == e_implied_do) then
      if (.not. is_in_loop) rounds = 0
      call find_range(n, control, first, last, step, is_known)
      if (.not. is_known) return
      index = node(control)%symbol
      if (index == 0) return
      kind = symbol(index)%kind
      symbol(index)%kind = s_constant
      symbol(index)%is_known = .true.
      i = first
      do while ((step > 0 .and. i <= last .or. step < 0 .and. i >= last) .and. rounds < element_limit)
        symbol(index)%value = i
        child = node(n)%child
        do while (child /= control)
          call check_loops(child, .true.)
          child = node(child)%next
        end do
        i = i + step
        rounds = rounds + 1
      end do
      symbol(index)%kind = kind
      symbol(index)%is_known = .false.
      return
    end if
    child = node(n)%child
    if (node(n)%kind == e_intrinsic .and. child > 0) child = node(child)%next
    do while (child > 0)
      call check_loops(child, is_in_loop)
      child = node(child)%next
    end do
    if (node(n)%kind /= e_intrinsic .or. .not. is_in_loop) return
    number = node(n)%symbol
    call find_slots(n, number, slot)
    child = node(n)%child
    if (child > 0) call check_values(n, number, symbol(max(node(child)%symbol, 1))%name, slot)
  end subroutine check_loops

  subroutine find_slots(n, number, slot)
    integer, intent(in) :: n, number
    integer, intent(out) :: slot(:)
    integer :: a, i, k
    do i = 1, size(slot)
      slot(i) = 0
    end do
    a = node(node(n)%child)%next
    i = 0
    do while (a > 0)
      i = i + 1
      if (node(a)%kind == e_named) then
        do k = 1, min(intrinsic(number)%count, size(slot))
          if (argument(intrinsic(number)%first + k - 1)%name == word_at(a)) slot(k) = node(a)%child
        end do
      else if (i <= min(intrinsic(number)%count, size(slot))) then
        slot(i) = a
      end if
      a = node(a)%next
    end do
  end subroutine find_slots

  function word_at(n) result(word)
    integer, intent(in) :: n
    integer :: word
    word = token(node(n)%token)%value
  end function word_at

  subroutine check_dimension(number, array, n, is_reduction)
    integer, intent(in) :: number, array, n
    logical, intent(in) :: is_reduction
    integer(int64) :: value
    integer :: name, rank
    logical :: is_known
    name = argument(intrinsic(number)%first)%name
    if (name /= n_array .and. name /= n_source .and. name /= n_mask) return
    if (is_reduction .and. node(n)%kind == e_name) then
      if (node(n)%symbol > 0) then
        if (symbol(node(n)%symbol)%is_optional) call object_to(node(n)%token, 'cannot be optional')
      end if
    end if
    rank = node(array)%rank
    if (rank < 0 .or. rank == 0 .and. name /= n_source) return
    if (name == n_source) rank = rank + 1            ! spread
    if (types(node(n)%type)%base /= b_integer .or. node(n)%rank /= 0) return
    call find_value(n, value, is_known)
    if (.not. is_known) return
    if (value < 1 .or. value > rank) call reject(node(n)%token, 'the array has no such dimension')
  end subroutine check_dimension

  ! ------ Bits

  subroutine check_bits(number, name, slot)
    integer, intent(in) :: number, name
    integer, intent(in) :: slot(:)
    integer :: i, own, type, bits, row
    type = node(slot(1))%type
    if (types(type)%base /= b_integer) return
    do i = 2, intrinsic(number)%count
      if (slot(i) == 0) cycle
      if (argument(intrinsic(number)%first + i - 1)%name == n_p) call check_numbers(slot(i), 0, 0, 0, .true.)
    end do
    if (types(type)%kind == 0) return
    bits = 8*types(type)%kind
    row = intrinsic(number)%first
    if (name == w_maskl .or. name == w_maskr) then
      if (slot(2) == 0) call check_numbers(slot(1), 0, 8*default_integer, 0, .false.)
      if (slot(2) > 0) call check_mask(slot(1), slot(2))
      return
    end if
    if (argument(row)%name /= n_i .and. name /= w_mvbits) return
    do i = 2, intrinsic(number)%count
      if (slot(i) == 0) cycle
      if (name == w_mvbits .and. is_extended .and. node(slot(i))%rank /= 0) cycle     ! gfortran looks at one number only
      own = argument(row + i - 1)%name
      if (own == n_shift .and. (intrinsic(number)%rule == i_ishft .or. name == w_ishftc)) then
        call check_numbers(slot(i), -bits, bits, 0, .false.)
      else if (own == n_shift .or. own == n_len) then
        call check_numbers(slot(i), 0, bits, 0, .false.)
      else if (own == n_size) then
        call check_numbers(slot(i), 1, bits, 0, .false.)
        call check_circle(slot(2), slot(i))
      else if (own == n_pos .and. intrinsic(number)%count == 2) then
        call check_numbers(slot(i), 0, bits - 1, 0, .false.)
      else if (own == n_pos .or. own == n_frompos) then
        call check_numbers(slot(i), 0, bits, slot(3), .false.)
      else if (own == n_topos) then
        call check_numbers(slot(i), 0, bits, slot(3), .false.)
      end if
    end do
  end subroutine check_bits

  subroutine check_mask(n, kind_node)                ! maskl(i, kind)
    integer, intent(in) :: n, kind_node
    integer(int64) :: kind
    logical :: is_known
    call find_value(kind_node, kind, is_known)
    if (is_known .and. kind > 0 .and. kind <= 16) call check_numbers(n, 0, int(8*kind), 0, .false.)
  end subroutine check_mask

  subroutine check_count(n)                          ! repeat(text, n)
    integer, intent(in) :: n
    integer(int64) :: value
    logical :: is_known
    if (types(node(n)%type)%base /= b_integer .or. node(n)%rank /= 0) return
    call find_value(n, value, is_known)
    if (is_known .and. value < 0) call object_to(node(n)%token, 'cannot be negative')
  end subroutine check_count

  subroutine check_direction(n)                      ! nearest(x, n)
    integer, intent(in) :: n
    type(exact_number) :: x, y
    logical :: is_known
    if (types(node(n)%type)%base /= b_real .or. node(n)%rank /= 0) return
    call find_number(n, x, y, is_known)
    if (.not. is_known) return
    if (x%class == c_zero) call object_to(node(n)%token, 'zero is no direction')
  end subroutine check_direction

  subroutine check_address(n)                        ! c_loc(n)
    integer, intent(in) :: n
    integer :: s
    if (is_unknown(n) .or. node(n)%type <= 0) return
    if (types(node(n)%type)%is_class) call reject(node(n)%token, 'the type is not known before the program runs')
    if (is_on_other_image(n)) call reject(node(n)%token, 'on another image')
    if (.not. is_target(n)) call reject(node(n)%token, 'neither a target nor a pointer')
    if (types(node(n)%type)%base == b_derived .and. node(n)%rank /= 0) then
      s = types(node(n)%type)%symbol
      if (.not. symbol(s)%is_bound .and. symbol(s)%token > 0) &
        call need_standard(node(n)%token, 2018, 'an array of a type without bind(c) had no address')
    end if
    if (node(n)%kind /= e_name .or. node(n)%rank == 0) return
    s = node(n)%symbol
    if (s == 0) return
    if (.not. symbol(s)%is_allocatable .and. symbol(s)%shape /= a_assumed_size .and. symbol(s)%shape /= a_explicit) &
      call need_standard(node(n)%token, 2008, 'the address of an array that can have gaps')
  end subroutine check_address

  subroutine check_pointer_for_c(n, shape)           ! c_f_pointer (cptr, n, shape)
    integer, intent(in) :: n, shape
    if (is_unknown(n) .or. node(n)%type <= 0) return
    if (types(node(n)%type)%base == b_procedure) call reject(node(n)%token, 'no pointer')
    if (node(n)%kind == e_call .or. .not. has_attribute(n, .true.)) call reject(node(n)%token, 'no pointer')
    if (types(node(n)%type)%is_class) call reject(node(n)%token, 'the type is not known before the program runs')
    if (shape > 0 .and. node(n)%rank == 0) call reject(node(shape)%token, 'the pointer is no array')
  end subroutine check_pointer_for_c

  subroutine check_procedure_for_c(n)                ! c_funloc (n)
    integer, intent(in) :: n
    integer :: s
    if (node(n)%kind /= e_name) return
    s = node(n)%symbol
    if (s == 0) return
    if (.not. is_procedure_kind(s)) return
    if (.not. symbol(s)%is_bound) call need_standard(node(n)%token, 2018, 'a procedure without bind(c) had no address')
  end subroutine check_procedure_for_c

  !> A section whose elements do not follow each other for certain: a(::3), a(1:2, :). It answers false if something is not known
  function has_gaps(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    integer :: i, k, seen
    integer(int64) :: extent, whole, step
    logical :: is_known, is_split
    answer = .false.
    if (node(n)%kind /= e_part) return
    is_split = .false.
    k = 0
    seen = 0
    i = node(node(n)%child)%next
    do while (i > 0)
      k = k + 1
      extent = 1
      if (node(i)%kind /= e_section .and. node(i)%rank /= 0) return
      if (node(i)%kind == e_section) then
        seen = seen + 1
        call count_dimension(n, seen, extent)
        step = 1
        is_known = .true.
        if (part(i, 3) > 0) call find_value(part(i, 3), step, is_known)
        if (.not. is_known) return
        if (extent > 1 .and. step /= 1) answer = .true.
        if (extent > 1 .and. is_split) answer = .true.
      end if
      if (answer .or. extent < 0) return
      call count_dimension(node(n)%child, k, whole)
      if (whole < 0) return
      if (extent /= whole) is_split = .true.
      i = node(i)%next
    end do
  end function has_gaps

  subroutine check_circle(shift, size_node)          ! ishftc(i, shift, size)
    integer, intent(in) :: shift, size_node
    integer(int64) :: count, bits
    logical :: is_known, both
    call find_value(shift, count, is_known)
    call find_value(size_node, bits, both)
    if (.not. is_known .or. .not. both) return
    if (abs(count) > bits) call reject(node(shift)%token, 'more than the bits that are shifted')
  end subroutine check_circle

  subroutine check_numbers(n, least, most, length, is_divisor)   ! all of an array, as far as they are constant
    integer, intent(in) :: n, least, most
    integer, intent(in) :: length                    ! node of a number that is added for the upper limit, 0: none
    logical, intent(in) :: is_divisor                ! only zero is wrong
    integer(int64) :: value, more, count, i
    logical :: is_known, both
    if (types(node(n)%type)%base /= b_integer) return
    count = 1
    if (node(n)%rank /= 0) call count_elements(n, count)
    i = 0
    do while (i < min(count, element_limit))
      if (node(n)%rank == 0) call find_value(n, value, is_known)
      if (node(n)%rank /= 0) call find_element(n, i, value, is_known)
      if (.not. is_known) return
      if (is_divisor) then
        if (value == 0) call reject(node(n)%token, 'division by zero')
      else
        if (value < least .and. least > 0) call reject(node(n)%token, 'has to be positive')
        if (value < least .and. least == 0) call object_to(node(n)%token, 'cannot be negative')
        if (value < least .or. value > most) call object_to(node(n)%token, 'more than the number has bits')
        if (length > 0 .and. node(n)%rank == 0) then
          call find_value(length, more, both)
          if (both .and. value + more > most) call object_to(node(n)%token, 'the bits end behind those of the number')
        end if
      end if
      i = i + 1
    end do
  end subroutine check_numbers

  ! ------ Shapes

  subroutine check_reshape(source, shape_node, pad, order)
    integer, intent(in) :: source, shape_node, pad, order
    integer(int64) :: rank, extent, total, given, i, k, place, other
    logical :: is_known, is_complete
    call count_elements(shape_node, rank)
    if (rank < 0 .or. rank > 15) return
    total = 1
    is_complete = .true.
    i = 0
    do while (i < rank)
      call find_element(shape_node, i, extent, is_known)
      if (is_known .and. extent < 0) call reject(node(shape_node)%token, 'a dimension cannot be negative')
      if (.not. is_known) is_complete = .false.
      if (is_complete) total = total*extent
      if (is_complete .and. total > 1000000000000_int64) return
      i = i + 1
    end do
    if (is_complete .and. pad == 0) then
      call count_elements(source, given)
      if (given >= 0 .and. given < total) call reject(node(source)%token, 'too few elements for this shape')
    end if
    if (order == 0) return
    call count_elements(order, given)
    if (given >= 0 .and. given /= rank) call reject(node(order)%token, 'needs one number for each dimension')
    i = 0
    do while (i < rank)
      call find_element(order, i, place, is_known)
      if (.not. is_known) return
      if (place < 1 .or. place > rank) call reject(node(order)%token, 'the result has no such dimension')
      k = 0
      do while (k < i)
        call find_element(order, k, other, is_known)
        if (other == place) call reject(node(order)%token, 'a dimension is given twice')
        k = k + 1
      end do
      i = i + 1
    end do
  end subroutine check_reshape

  subroutine check_shift(n, array, boundary, dim_node)           ! eoshift
    integer, intent(in) :: n, array, boundary, dim_node
    integer(int64) :: dim, one, two
    integer :: k, i
    logical :: is_known
    if (boundary == 0) then
      if (types(node(array)%type)%base == b_derived) call reject(node(n)%token, 'this type needs a boundary')
      return
    end if
    if (types(node(boundary)%type)%base /= b_typeless .and. .not. same_types(node(array)%type, node(boundary)%type)) &
      call reject(node(boundary)%token, 'other type than the array')
    call check_lengths(array, boundary)
    if (node(boundary)%rank == 0) return
    if (node(boundary)%rank /= node(array)%rank - 1) call reject(node(boundary)%token, 'needs one dimension less than the array')
    dim = 1
    if (dim_node > 0) then
      call find_value(dim_node, dim, is_known)
      if (.not. is_known) return
    end if
    i = 0
    do k = 1, node(array)%rank
      if (k == dim) cycle
      i = i + 1
      call count_dimension(array, k, one)
      call count_dimension(boundary, i, two)
      if (one >= 0 .and. two >= 0 .and. one /= two) call reject(node(boundary)%token, 'the arrays have different shapes')
    end do
  end subroutine check_shift

  subroutine check_true(mask, vector, array)         ! an element of the vector for each .true. of the mask
    integer, intent(in) :: mask, vector, array
    integer(int64) :: elements, count, i, value, given
    logical :: is_known
    call count_elements(vector, given)
    if (given < 0) return
    count = 0
    if (node(mask)%rank == 0) then
      call find_value(mask, value, is_known)
      if (.not. is_known) return
      if (value /= 0) call count_elements(array, count)
    else
      call count_elements(mask, elements)
      if (elements < 0 .or. elements > element_limit) return
      i = 0
      do while (i < elements)
        call find_element(mask, i, value, is_known)
        if (.not. is_known) return
        if (value /= 0) count = count + 1
        i = i + 1
      end do
    end if
    if (given < count) call reject(node(vector)%token, 'too few elements for the mask')
  end subroutine check_true

  ! ------ Arguments that are variables or procedures

  subroutine check_objects(number, slot)
    integer, intent(in) :: number
    integer, intent(in) :: slot(:)
    integer :: a, base, s
    a = slot(1)
    if (is_unknown(a) .or. node(a)%type <= 0) return
    base = types(node(a)%type)%base
    s = 0
    if (node(a)%kind == e_name) s = node(a)%symbol
    select case (intrinsic(number)%rule)
    case (i_present)
      if (s == 0) call reject(node(a)%token, 'needs an optional argument of the procedure')
      if (.not. is_optional_variable(s)) &
        call reject(node(a)%token, 'needs an optional argument of the procedure')
    case (i_associated)
      if (base == b_nothing) return
      if (.not. has_attribute(a, .true.) .and. .not. names_object(s, base)) call reject(node(a)%token, 'no pointer')
      if (is_on_other_image(a)) call reject(node(a)%token, 'on another image')
      if (slot(2) > 0) then
        if (is_on_other_image(slot(2))) call reject(node(slot(2))%token, 'on another image')
        call check_target(a, slot(2))
      end if
    case (i_move_alloc)
      call check_moved(a, slot(2))
    case (i_c_sizeof, i_storage)
      call check_measured(a, base, s, intrinsic(number)%rule == i_storage)
    case (i_lcobound, i_ucobound)
      if (.not. is_coarray(a)) call reject(node(a)%token, 'no coarray')
    case (i_iand, i_ior, i_ieor)
      if (slot(2) == 0 .or. takes_any_boz) return
      if (base == b_typeless .and. types(node(slot(2))%type)%base == b_typeless) &
        call reject(node(a)%token, 'one of the arguments needs a type')
    end select
  end subroutine check_objects

  function is_optional_variable(s) result(answer)    ! or its private copy in a construct
    integer, intent(in) :: s
    logical :: answer
    integer :: outer
    answer = symbol(s)%is_optional
    if (answer .or. .not. scope(symbol(s)%scope)%is_block) return
    outer = find_outward(scope(symbol(s)%scope)%outer, symbol(s)%name)
    if (outer > 0) answer = symbol(outer)%is_optional
  end function is_optional_variable

  function names_object(s, base) result(answer)      ! in select type, where gfortran looks at the selector
    integer, intent(in) :: s, base
    logical :: answer
    answer = .false.
    if (s > 0) answer = symbol(s)%is_associated .and. (base == b_derived .or. base == b_any)
  end function names_object

  subroutine check_target(a, target_node)
    integer, intent(in) :: a, target_node
    integer :: base
    base = types(node(target_node)%type)%base
    if (base == b_unknown .or. base == b_nothing .or. base == b_procedure) return
    if (types(node(a)%type)%base == b_procedure) return
    if (node(target_node)%rank == any_rank) call reject(node(target_node)%token, 'the number of its dimensions is not known')
    if (.not. is_target(target_node)) call reject(node(target_node)%token, 'neither a target nor a pointer')
    if (node(a)%rank >= 0 .and. node(target_node)%rank >= 0 .and. node(a)%rank /= node(target_node)%rank) &
      call reject(node(target_node)%token, 'other rank than the pointer')
  end subroutine check_target

  subroutine check_moved(from, to)                   ! move_alloc
    integer, intent(in) :: from, to
    integer :: k
    if (node(from)%kind == e_images) call reject(node(from)%token, 'on another image')
    if (node(to)%kind == e_images) call reject(node(to)%token, 'on another image')
    if (.not. is_variable(from)) call reject(node(from)%token, 'cannot be changed')
    if (.not. is_variable(to)) call reject(node(to)%token, 'cannot be changed')
    if (is_unknown(to)) return
    k = to
    do while (node(k)%kind == e_member .and. node(k)%symbol > 0)
      k = node(k)%child
      if (same_values(from, k)) call reject(node(from)%token, 'the target is a part of it')
    end do
    if (same_values(from, to)) call reject(node(from)%token, 'source and target are the same')
    if (node(from)%rank /= node(to)%rank) call reject(node(to)%token, 'the arrays do not fit together')
    if (corank_of(from) /= corank_of(to)) call reject(node(to)%token, 'other codimensions than the first argument')
    if (types(node(from)%type)%is_class .and. .not. types(node(to)%type)%is_class) &
      call reject(node(to)%token, 'needs class, as the first argument has it')
    if (.not. types_fit(node(from)%type, node(to)%type)) call reject(node(to)%token, 'other type than the first argument')
  end subroutine check_moved

  function corank_of(n) result(corank)
    integer, intent(in) :: n
    integer :: corank
    corank = 0
    if (node(n)%kind /= e_name .and. node(n)%kind /= e_member) return
    if (node(n)%symbol > 0) corank = symbol(node(n)%symbol)%corank
  end function corank_of

  subroutine check_measured(a, base, s, is_of_element)           ! c_sizeof, sizeof and storage_size
    integer, intent(in) :: a, base, s                ! s: the variable, 0: another expression
    logical, intent(in) :: is_of_element
    if (base == b_procedure) call reject(node(a)%token, 'a procedure has no size')
    if (base == b_nothing .and. node(a)%child > 0) then
      if (node(node(a)%child)%next == 0) call reject(node(a)%token, 'null() has no type here')
    end if
    if (s == 0) return
    if (base == b_any .and. .not. types(node(a)%type)%is_class .and. node(a)%rank == 0) &
      call reject(node(a)%token, 'nothing is known about the type')
    if (.not. is_of_element .and. symbol(s)%rank > 0 .and. symbol(s)%shape == a_assumed_size .and. symbol(s)%kind == s_variable) &
      call reject(node(a)%token, 'the size of this array is not known')
  end subroutine check_measured

  function is_function_statement(s) result(answer)   ! f(x) = 2*x
    integer, intent(in) :: s
    logical :: answer
    answer = symbol(s)%kind == s_function .and. symbol(s)%inner > 0 .and. symbol(s)%result == 0 .and. symbol(s)%token > 0
  end function is_function_statement

  subroutine check_clock(slot)                       ! system_clock
    integer, intent(in) :: slot(:)
    integer :: i, a, kind, year
    kind = 0
    do i = 1, 3
      a = slot(i)
      if (a == 0) cycle
      if (is_unknown(a) .or. types(node(a)%type)%base /= b_integer) cycle
      year = year_at(node(a)%token)
      if (types(node(a)%type)%kind /= default_integer) call need_standard(node(a)%token, 2003, 'needs the default kind')
      if (year /= 2023) cycle
      if (types(node(a)%type)%kind < default_integer) call reject(node(a)%token, 'needs at least the default kind')
      if (kind == 0) kind = types(node(a)%type)%kind
      if (types(node(a)%type)%kind /= kind) call reject(node(a)%token, 'needs the same kind as the other integers')
    end do
  end subroutine check_clock

  subroutine check_seed(n, slot)                     ! random_seed: at most one argument is there
    integer, intent(in) :: n
    integer, intent(in) :: slot(:)
    integer :: i, count
    count = 0
    do i = 1, 3
      if (slot(i) == 0) cycle
      count = count + 1
      if (node(slot(i))%kind == e_name) then
        if (symbol(max(node(slot(i))%symbol, 1))%is_optional) count = count - 1
      end if
    end do
    if (count > 1) call reject(node(n)%token, 'takes at most one argument')
  end subroutine check_seed

  subroutine check_character(n)
    integer, intent(in) :: n
    if (types(node(n)%type)%base /= b_character) return
    if (node(n)%kind == e_binary .and. is_extended) then         ! ichar(a//b) gives the first one
      if (.not. is_constant_expression(n)) return
    end if
    if (types(node(n)%type)%length >= 0 .and. types(node(n)%type)%length /= 1) call object_to(node(n)%token, 'needs one character')
  end subroutine check_character

  subroutine check_lengths(a, b)
    integer, intent(in) :: a, b
    if (types(node(a)%type)%base /= b_character .or. types(node(b)%type)%base /= b_character) return
    if (types(node(a)%type)%length < 0 .or. types(node(b)%type)%length < 0) return
    if (types(node(a)%type)%length /= types(node(b)%type)%length) call object_to(node(b)%token, 'the texts have different lengths')
  end subroutine check_lengths

  subroutine check_product(a, b)                     ! matmul
    integer, intent(in) :: a, b
    integer(int64) :: columns, rows
    if (node(a)%rank < 1 .or. node(b)%rank < 1) return
    call count_dimension(a, (node(a)%rank), columns)
    call count_dimension(b, 1, rows)
    if (columns >= 0 .and. rows >= 0 .and. columns /= rows) call reject(node(b)%token, 'the arrays have different sizes')
  end subroutine check_product

  subroutine check_shapes(a, b, t)                   ! arrays that have to have the same shape
    integer, intent(in) :: a, b, t
    integer(int64) :: first, second
    integer :: k
    if (node(a)%rank <= 0 .or. node(b)%rank <= 0) return
    if (node(a)%rank /= node(b)%rank) return
    call count_elements(a, first)
    call count_elements(b, second)
    if (first >= 0 .and. second >= 0 .and. first /= second) call reject(t, 'the arrays have different sizes')
    if (node(a)%rank == 1) return
    do k = 1, node(a)%rank
      call count_dimension(a, k, first)
      call count_dimension(b, k, second)
      if (first >= 0 .and. second >= 0 .and. first /= second) call reject(t, 'the arrays have different shapes')
    end do
  end subroutine check_shapes

end module value_checks
