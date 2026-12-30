! Arguments of intrinsic procedures that are never right: the bit -1, dimension 4 of a matrix, two texts of different lengths
module value_checks
  use, intrinsic :: iso_fortran_env, only: int64
  use fortran_tokens, only: spelling
  use names, only: enter_text
  use messages, only: reject
  use tree, only: node, e_name
  use symbols, only: symbol, types, b_character, b_integer, b_derived
  use intrinsics, only: intrinsic, argument, i_ishft, c_elemental, c_reduction
  use constant_values, only: find_value
  use array_sizes, only: count_elements, count_dimension
  implicit none
  private
  public :: open_value_checks, check_values, check_shapes

  integer :: n_dim, n_pos, n_len, n_shift, n_size, n_array, n_source, n_p, n_c, n_fsource, n_mask, n_vector_b, n_matrix_b, n_i, &
             n_fptr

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
  end subroutine open_value_checks

  subroutine check_values(number, slot)              ! slot: the arguments of this intrinsic procedure, 0: missing
    integer, intent(in) :: number
    integer, intent(in) :: slot(:)
    integer :: i, first, name, a, class
    first = slot(1)
    if (first == 0) return
    class = intrinsic(number)%class
    do i = 1, intrinsic(number)%count
      a = slot(i)
      if (a == 0) cycle
      name = argument(intrinsic(number)%first + i - 1)%name
      if (i > 1) then
        if (name == n_fptr .and. i < intrinsic(number)%count) then
          if (node(a)%rank > 0 .and. slot(i + 1) == 0) call reject(node(a)%token, 'the shape of this array is missing')
        end if
        if (name == n_dim) call check_dimension(number, first, a, class == c_reduction)
        if (class == c_elemental) then
          call check_bits(number, i, name, slot)
          call check_shapes(first, a, node(a)%token)
        end if
        if (class == c_reduction .and. name == n_mask) call check_shapes(first, a, node(a)%token)
        if (name == n_vector_b) call check_shapes(first, a, node(a)%token)
        if (name == n_matrix_b) call check_product(first, a)
        if (name == n_fsource) call check_lengths(first, a)
      else if (name == n_c .and. class == c_elemental) then
        call check_character(a)
      end if
    end do
  end subroutine check_values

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
        if (symbol(node(n)%symbol)%is_optional) call reject(node(n)%token, 'cannot be optional')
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

  subroutine check_bits(number, i, name, slot)
    integer, intent(in) :: number, i, name
    integer, intent(in) :: slot(:)
    integer(int64) :: value, bits, least
    integer :: n, type
    logical :: is_known
    if (name /= n_pos .and. name /= n_len .and. name /= n_shift .and. name /= n_size .and. name /= n_p) return
    n = slot(i)
    type = node(slot(1))%type
    if (types(type)%base /= b_integer .or. types(node(n)%type)%base /= b_integer .or. node(n)%rank /= 0) return
    call find_value(n, value, is_known)
    if (.not. is_known) return
    if (name == n_p) then
      if (value == 0) call reject(node(n)%token, 'division by zero')
      return
    end if
    if (argument(intrinsic(number)%first)%name /= n_i .or. types(type)%kind == 0) return
    bits = 8_int64*types(type)%kind
    least = 0
    if (name == n_shift .and. (intrinsic(number)%rule == i_ishft .or. &
                               argument(intrinsic(number)%first + 2)%name == n_size)) least = -bits
    if (value < least) call reject(node(n)%token, 'cannot be negative')
    if (name == n_pos .and. intrinsic(number)%count == 2) bits = bits - 1
    if (value > bits) call reject(node(n)%token, 'more than the number has bits')
  end subroutine check_bits

  subroutine check_character(n)
    integer, intent(in) :: n
    if (types(node(n)%type)%base /= b_character) return
    if (types(node(n)%type)%length >= 0 .and. types(node(n)%type)%length /= 1) call reject(node(n)%token, 'needs one character')
  end subroutine check_character

  subroutine check_lengths(a, b)
    integer, intent(in) :: a, b
    if (types(node(a)%type)%base /= b_character .or. types(node(b)%type)%base /= b_character) return
    if (types(node(a)%type)%length < 0 .or. types(node(b)%type)%length < 0) return
    if (types(node(a)%type)%length /= types(node(b)%type)%length) call reject(node(b)%token, 'the texts have different lengths')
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
