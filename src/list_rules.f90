! The variables in the lists of a directive of OpenMP or OpenACC: which ones can stand in a clause, and in which clauses together.
! The lists are read here once more from the tokens, so that the tree of the directive does not change.
module list_rules
  use, intrinsic :: iso_fortran_env, only: int64
  use symbols, only: sees_unknown, unit_scope
  use symbols, only: scope
  use symbols, only: entry, base_of, is_class_type
  use symbols, only: b_derived
  use fortran_tokens, only: token, k_end, k_name
  use messages, only: object_to, complain
  use tree, only: node, e_name, e_member, e_part, e_element, e_substring, e_section, e_empty
  use symbols, only: symbol, symbols_used, types, current_scope, find_outward, s_variable, s_component, s_constant, s_unknown, &
                     b_any, a_assumed_size, a_explicit, any_rank
  use references, only: n_kind, n_len, n_re, n_im
  use constant_values, only: find_value
  use array_sizes, only: find_bounds_of
  use expression_types, only: find_types
  use clause_rules, only: is_word, is_mark, is_one_of, behind_brackets, colon_before
  use directive_constructs, only: read_node, read_name, name_words, part_limit
  use variant_rules, only: local_way
  implicit none
  private
  public :: check_lists, clause_with_name

  integer, parameter :: item_limit = 1000
  integer :: item_clause(item_limit)                 ! token with the name of the clause
  integer :: item_first(item_limit), item_last(item_limit)       ! tokens
  integer :: item_symbol(item_limit)                 ! 0: not known
  integer :: items
  logical :: is_openacc, is_combined, is_target

contains

  subroutine check_lists(n, of_openacc)              ! of a directive
    integer, intent(in) :: n
    logical, intent(in) :: of_openacc
    integer :: codes(part_limit), count, start, first, t, i
    logical :: is_end
    if (.not. is_word(node(n)%token, 'omp$directive') .and. .not. is_word(node(n)%token, 'acc$directive')) return
    call read_name(n, codes, count, is_end, first)
    if (is_end) return
    is_openacc = of_openacc
    is_combined = name_words > 1
    start = node(n)%token + 1
    is_target = is_word(start, 'target') .and. .not. is_word(start + 1, 'data') .and. .not. is_word(start + 1, 'update') .and. &
                .not. is_word(start + 1, 'enter') .and. .not. is_word(start + 1, 'exit')
    items = 0
    t = first
    do while (token(t)%kind /= k_end)
      if (is_mark(t, ',')) t = t + 1
      if (is_mark(t + 1, '(')) then
        if (has_list(t)) call read_list(t)
        t = behind_brackets(t + 1)
      else
        t = t + 1
      end if
    end do
    do i = 1, items
      call check_item(i)
      call compare_item(i)
    end do
  end subroutine check_lists

  !> The clause of the last directive with the whole variable of a name, if it is one of the list. 0: none
  function clause_with_name(name, list) result(c)
    integer, intent(in) :: name
    character(len=*), intent(in) :: list
    integer :: c, i
    c = 0
    do i = 1, items
      if (token(item_first(i))%value /= name .or. item_first(i) /= item_last(i)) cycle
      if (is_one_of(item_clause(i), list)) c = item_clause(i)
    end do
  end function clause_with_name

  function has_list(c) result(answer)                ! the clause at token c
    integer, intent(in) :: c
    logical :: answer
    answer = is_one_of(c, 'private firstprivate reduction ')
    if (answer) return
    if (is_openacc) then
      answer = is_data(c) .or. is_one_of(c, 'use_device host device self delete attach detach ')
      if (is_word(c, 'self')) answer = is_word(c - 1, 'update') .or. is_mark(c - 1, ')') .or. is_mark(c - 1, ',')
    else
      answer = is_one_of(c, 'shared copyin copyprivate lastprivate in_reduction task_reduction linear aligned nontemporal map ')
      if (.not. answer) answer = is_one_of(c, 'to from use_device_ptr use_device_addr is_device_ptr ')
      if (.not. answer) answer = is_one_of(c, 'has_device_addr depend affinity ')
    end if
  end function has_list

  function is_data(c) result(answer)                 ! a clause of OpenACC for memory on the device
    integer, intent(in) :: c
    logical :: answer
    answer = is_one_of(c, 'copy copyin copyout create no_create present deviceptr pcopy pcopyin pcopyout pcreate ')
    if (.not. answer) answer = is_one_of(c, 'present_or_copy present_or_copyin present_or_copyout present_or_create ')
  end function is_data

  subroutine read_list(c)
    integer, intent(in) :: c
    integer :: t, last, colon, start
    last = behind_brackets(c + 1) - 1
    t = c + 2
    colon = colon_before(t, last)
    if (colon > 0) then
      if (is_word(c, 'linear') .or. is_word(c, 'aligned')) then
        last = colon                                 ! linear (a: 2)
      else
        if ((is_word(c, 'depend') .or. is_word(c, 'map')) .and. has_word_before(t, colon, 'iterator')) &
          return
        t = colon + 1                                ! map (to: a)
      end if
    else if (is_word(c, 'depend')) then
      return
    end if
    if (is_word(c, 'linear') .and. is_mark(t + 1, '(')) then     ! linear (val (a): 2)
      last = behind_brackets(t + 1) - 1
      t = t + 2
    end if
    if (is_word(c, 'depend') .and. (is_word(c + 2, 'sink') .or. is_word(c + 2, 'source') .or. is_word(c + 2, 'depobj'))) return
    do while (t < last)
      start = t
      do while (t < last .and. .not. is_mark(t, ','))
        if (is_mark(t, '(')) then
          t = behind_brackets(t)
        else
          t = t + 1
        end if
      end do
      if (is_openacc) call check_images(start, t - 1)
      if (is_mark(start, '/')) then
        call add_common(c, start)
      else
        call add_item(c, start, t - 1, find_outward(current_scope, token(start)%value))
      end if
      t = t + 1
    end do
  end subroutine read_list

  function has_word_before(first, last, text) result(answer)
    integer, intent(in) :: first, last
    character(len=*), intent(in) :: text
    logical :: answer
    integer :: i
    answer = .false.
    do i = first, last
      if (is_word(i, text)) answer = .true.
    end do
  end function has_word_before

  subroutine add_item(c, first, last, s)
    integer, intent(in) :: c, first, last, s
    if (items == item_limit) return
    items = items + 1
    item_clause(items) = c
    item_first(items) = first
    item_last(items) = last
    item_symbol(items) = s
  end subroutine add_item

  subroutine check_images(first, last)               ! a[2]
    integer, intent(in) :: first, last
    integer :: t
    do t = first, last
      if (is_mark(t, '{')) call complain(first, 'a variable of another image')         ! [ for the rules
    end do
  end subroutine check_images

  subroutine add_common(c, start)                    ! the variables of /name/
    integer, intent(in) :: c, start
    integer :: s
    logical :: is_found, is_own
    if (is_openacc .and. is_one_of(c, 'present deviceptr ')) call complain(start, 'no common block is possible here')
    is_found = is_openacc .or. .not. is_word(c, 'copyin') .or. sees_unknown()
    do s = 1, symbols_used
      if (symbol(s)%common == token(start + 1)%value .and. symbol(s)%scope == unit_scope(current_scope)) is_found = .true.
    end do
    if (.not. is_found) call complain(start, 'no common block of this program unit')
    is_own = .false.
    do s = 1, symbols_used
      if (symbol(s)%common == token(start + 1)%value .and. symbol(s)%scope == unit_scope(current_scope)) is_own = .true.
    end do
    do s = 1, symbols_used
      if (symbol(s)%common /= token(start + 1)%value .or. symbol(s)%name == 0) cycle
      if (is_own .and. symbol(s)%scope /= unit_scope(current_scope)) cycle ! that of a module with the same name
      if (find_outward(current_scope, symbol(s)%name) == s) call add_item(c, start, start, s)
    end do
  end subroutine add_common

  ! ------ One item

  subroutine check_item(i)
    integer, intent(in) :: i
    integer :: c, t, s, e, behind
    logical :: is_plain
    c = item_clause(i)
    t = item_first(i)
    s = item_symbol(i)
    is_plain = item_first(i) == item_last(i)
    if (token(t)%kind /= k_name .and. .not. is_mark(t, '/')) call complain(t, 'needs a variable')
    if (.not. is_plain .and. .not. can_have_parts(c)) call complain(t, 'needs a variable without indices or components')
    if (.not. is_mark(t, '/') .and. has_place(c)) then           ! memory
      if (s > 0) then
        if (symbol(s)%kind == s_constant .and. is_openacc) return
      end if
      if (.not. is_plain) then
        call read_node(t, e, behind)
        call find_types(e)
        call check_place(e, c)
        if (is_openacc) call check_target(e, c)
      end if
    end if
    if (s == 0) return
    if (is_openacc .and. symbol(s)%corank > 0 .and. is_word(c, 'reduction')) call complain(t, 'a coarray')
    if (symbol(s)%kind == s_unknown) return
    if (symbol(s)%kind /= s_variable .or. symbol(s)%is_procedure .and. .not. symbol(s)%is_pointer) then
      if (has_place(c)) call complain(t, 'needs a variable')
      return
    end if
    if (.not. is_plain) return
    if (is_openacc) call check_openacc(c, t, s)
    if (.not. is_openacc) call check_openmp(c, t, s)
  end subroutine check_item

  function can_have_parts(c) result(answer)
    integer, intent(in) :: c
    logical :: answer
    answer = has_place(c) .or. is_one_of(c, 'reduction in_reduction task_reduction use_device_addr has_device_addr ')
  end function can_have_parts

  function has_place(c) result(answer)               ! the clause names memory, so parts of variables are possible
    integer, intent(in) :: c
    logical :: answer
    if (is_openacc) then
      answer = is_data(c) .or. is_one_of(c, 'host device self delete attach detach ')
    else
      answer = is_one_of(c, 'map to from depend affinity ')
    end if
  end function has_place

  recursive subroutine check_place(e, c)             ! a(1)%b(2:3): only at the end can several elements stand
    integer, intent(in) :: e, c
    integer :: name
    select case (node(e)%kind)
    case (e_member)
      name = token(node(e)%token + 1)%value
      if (name == n_re .or. name == n_im .or. name == n_kind .or. name == n_len) then
        if (node(e)%symbol == 0 .or. name == n_re .or. name == n_im) call complain(node(e)%token, 'a part of a number has no place')
      end if
      if (node(node(e)%child)%rank /= 0) call complain(node(e)%token, 'components of several elements do not follow each other')
      call check_place((node(e)%child), c)
    case (e_substring)
      call object_to(node(e)%token, 'not possible for a part of a text')
    case (e_part)
      call check_section(e, c)
      call check_place((node(e)%child), c)
    case (e_element)
      call check_place((node(e)%child), c)
    end select
  end subroutine check_place

  !> a(1:3, 2): its elements have to follow each other. Only what is known now is checked, and sections with one element are fine
  subroutine check_section(e, c)
    integer, intent(in) :: e, c
    integer :: array, s, i, k
    integer(int64) :: lowest, extent, first, last, step
    logical :: is_known, has_gap
    array = node(e)%child
    s = node(array)%symbol
    if (s == 0) return
    if (symbol(s)%kind /= s_variable .and. symbol(s)%kind /= s_component) return
    has_gap = .false.
    k = 0
    i = node(array)%next
    do while (i > 0)
      k = k + 1
      extent = -1
      lowest = 0
      if (symbol(s)%shape == a_explicit) call find_bounds_of(s, k, lowest, extent)
      if (node(i)%kind == e_section) then
        call find_section(i, lowest, extent, first, last, step, is_known)
        if (step /= 1 .and. .not. is_update(c)) call complain(node(e)%token, 'needs all elements between the bounds')
        if (has_gap .and. is_known .and. last > first .and. .not. is_update(c) .and. .not. is_word(c, 'depend')) &
          call object_to(node(e)%token, 'the elements do not follow each other')
        if (is_known .and. extent > 0 .and. last - first + 1 < extent) has_gap = .true.
        if (symbol(s)%shape == a_assumed_size .and. node(i)%next == 0) then
          if (node(node(node(i)%child)%next)%kind == e_empty) &
            call complain(node(e)%token, 'needs an upper bound, as the size of the array is not known')
        end if
      else if (extent > 1) then
        has_gap = .true.
      end if
      i = node(i)%next
    end do
  end subroutine check_section

  subroutine find_section(n, lowest, extent, first, last, step, is_known)              ! first:last:step. extent <= 0: not known
    integer, intent(in) :: n
    integer(int64), intent(in) :: lowest, extent
    integer(int64), intent(out) :: first, last, step
    logical, intent(out) :: is_known                 ! first and last
    integer :: bound
    logical :: has_value
    is_known = .true.
    first = lowest
    last = lowest + extent - 1
    step = 1
    bound = node(n)%child
    if (node(bound)%kind /= e_empty) call find_value(bound, first, is_known)
    if (node(bound)%kind == e_empty .and. extent <= 0) is_known = .false.
    bound = node(bound)%next
    has_value = extent > 0
    if (node(bound)%kind /= e_empty) call find_value(bound, last, has_value)
    is_known = is_known .and. has_value
    bound = node(bound)%next
    if (bound == 0) return
    if (node(bound)%kind == e_empty) return
    call find_value(bound, step, has_value)
    if (.not. has_value) step = 1
  end subroutine find_section

  function is_update(c) result(answer)               ! these clauses can copy each element for itself
    integer, intent(in) :: c
    logical :: answer
    answer = is_one_of(c, 'to from host self device use_device_addr has_device_addr ')
  end function is_update

  subroutine check_target(e, c)                      ! attach (a%b)
    integer, intent(in) :: e, c
    integer :: s
    if (.not. is_one_of(c, 'attach detach ') .or. node(e)%kind /= e_member) return
    s = node(e)%symbol
    if (s == 0) return
    if (.not. symbol(s)%is_pointer .and. .not. symbol(s)%is_allocatable) &
      call complain(node(e)%token, 'needs a pointer or an allocatable variable')
  end subroutine check_target

  subroutine check_openacc(c, t, s)                  ! a whole variable
    integer, intent(in) :: c, t, s
    logical :: is_pointed                            ! a Cray pointer
    is_pointed = symbol(s)%address > 0
    if (is_pointed) call complain(t, 'the target of a Cray pointer')
    if (symbol(s)%is_address .and. is_one_of(c, 'deviceptr use_device reduction ')) call complain(t, 'a Cray pointer')
    if (symbol(s)%rank == any_rank) call complain(t, 'the rank of the array is not known')
    if (symbol(s)%shape == a_assumed_size .and. symbol(s)%rank > 0) call complain(t, 'the size of the array is not known')
    if (is_word(c, 'reduction') .and. symbol(s)%rank /= 0) call complain(t, 'the reduction needs a scalar')
    if (is_word(c, 'reduction') .and. symbol(s)%is_pointer) call complain(t, 'the reduction of a pointer')
    if (is_word(c, 'deviceptr') .and. (symbol(s)%is_pointer .or. symbol(s)%is_allocatable .or. symbol(s)%is_value)) &
      call complain(t, 'needs a variable that is no pointer, not allocatable and without the attribute value')
    if (is_word(c, 'use_device') .and. symbol(s)%rank == 0 .and. .not. symbol(s)%is_pointer .and. symbol(s)%corank == 0) &
      call complain(t, 'needs a pointer or an array')
    if (is_one_of(c, 'attach detach ') .and. .not. symbol(s)%is_pointer .and. .not. symbol(s)%is_allocatable) &
      call complain(t, 'needs a pointer or an allocatable variable')
  end subroutine check_openacc

  subroutine check_openmp(c, t, s)
    integer, intent(in) :: c, t, s
    if (symbol(s)%is_associated .and. .not. has_place(c)) then
      if (is_one_of(c, 'private firstprivate lastprivate shared reduction linear ')) call complain(t, 'an associate name')
    end if
    if (is_one_of(c, 'map to from ')) then
      if (symbol(s)%shape == a_assumed_size .and. symbol(s)%rank > 0) call complain(t, 'the size of the array is not known')
      if (symbol(s)%is_threadprivate .and. is_word(c, 'map')) call complain(t, 'each thread has its own one')
    end if
    if (is_word(c, 'map') .and. base_of((symbol(s)%type)) == b_any .and. is_class_type((symbol(s)%type))) &
      call complain(t, 'the type is only known when the program runs')
    if (is_word(c, 'map') .and. local_way(s) > 0) call complain(t, 'the device has a variable of its own')
    if (is_word(c, 'map')) then
      if (has_any((symbol(s)%type), 0)) call complain(t, 'the type of a component is only known when the program runs')
    end if
    if (is_target .and. is_one_of(c, 'private firstprivate ') .and. is_class_type((symbol(s)%type))) &
      call complain(t, 'polymorphic on a device')
  end subroutine check_openmp

  !> A component class (*), also in a component
  recursive function has_any(type, depth) result(answer)
    integer, intent(in) :: type, depth
    logical :: answer
    integer :: e, c, s
    answer = .false.
    if (type <= 0 .or. depth > 10) return
    if (types(type)%base /= b_derived) return
    s = types(type)%symbol
    if (symbol(s)%inner == 0) return
    e = scope(symbol(s)%inner)%first
    do while (e > 0 .and. .not. answer)
      c = entry(e)%symbol
      if (symbol(c)%kind == s_component .and. .not. symbol(c)%is_procedure .and. symbol(c)%type > 0) then
        if (base_of((symbol(c)%type)) == b_any .and. is_class_type((symbol(c)%type))) then
          answer = .true.
        else if (.not. symbol(c)%is_pointer) then
          answer = has_any((symbol(c)%type), depth + 1)
        end if
      end if
      e = entry(e)%next
    end do
  end function has_any

  ! ------ The same variable twice

  subroutine compare_item(i)
    integer, intent(in) :: i
    integer :: k, a, b
    logical :: is_plain
    if (item_symbol(i) == 0) return
    is_plain = item_first(i) == item_last(i)
    b = item_clause(i)
    do k = 1, i - 1
      if (item_symbol(k) /= item_symbol(i)) cycle
      a = item_clause(k)
      if (is_openacc .and. has_place(a) .and. has_place(b)) then
        if (is_plain .neqv. item_first(k) == item_last(k)) then
          call check_mixed(i, k)
        else if (.not. is_plain) then
          if (is_same_part(i, k)) call complain((item_first(i)), 'stands already in the directive')
        end if
      end if
      if (.not. is_plain .or. item_first(k) /= item_last(k)) cycle
      if (exclude_each_other(a, b)) call object_to((item_first(i)), 'stands already in the directive')
    end do
  end subroutine compare_item

  subroutine check_mixed(i, k)                       ! a and a%b
    integer, intent(in) :: i, k
    integer :: longer
    longer = i
    if (item_first(i) == item_last(i)) longer = k
    if (is_mark(item_first(longer) + 1, '%')) call complain((item_first(i)), 'the variable and a component of it')
  end subroutine check_mixed

  function is_same_part(i, k) result(answer)         ! a%b and a%b(2), but not a(1)%b and a(2)%b
    integer, intent(in) :: i, k
    logical :: answer
    integer :: a, b, a_end, b_end
    answer = .false.
    a = item_first(i)
    b = item_first(k)
    a_end = item_last(i)
    b_end = item_last(k)
    if (is_mark(a_end, ')')) a_end = opening(a, a_end) - 1
    if (is_mark(b_end, ')')) b_end = opening(b, b_end) - 1
    if (a_end == a .or. a_end - a /= b_end - b) return
    do while (a <= a_end)
      if (token(a)%kind /= token(b)%kind .or. token(a)%value /= token(b)%value) return
      a = a + 1
      b = b + 1
    end do
    answer = .true.
  end function is_same_part

  function opening(first, last) result(t)            ! the ( of the ) at last
    integer, intent(in) :: first, last
    integer :: t, depth
    depth = 0
    do t = last, first, -1
      if (is_mark(t, ')')) depth = depth + 1
      if (is_mark(t, '(')) depth = depth - 1
      if (depth == 0) return
    end do
    t = first
  end function opening

  !> Clauses that cannot have the same variable. A combined directive gives it to its parts
  function exclude_each_other(a, b) result(answer)
    integer, intent(in) :: a, b
    logical :: answer
    answer = .false.
    if (is_openacc) then
      if (is_word(a, 'reduction') .and. is_word(b, 'reduction')) answer = .true.
      if (is_word(a, 'reduction') .neqv. is_word(b, 'reduction')) then
        answer = .not. is_combined .and. (is_one_of(a, 'private firstprivate ') .or. is_one_of(b, 'private firstprivate '))
        return
      end if
      answer = .true.
      return
    end if
    answer = excludes(a, b)
    if (.not. answer) answer = excludes(b, a)
  end function exclude_each_other

  function excludes(a, b) result(answer)
    integer, intent(in) :: a, b
    logical :: answer
    answer = token(a)%value == token(b)%value .and. .not. is_one_of(a, 'reduction in_reduction task_reduction from depend ')
    if (answer) return
    if (is_word(a, 'private')) then
      answer = is_one_of(b, 'firstprivate lastprivate shared copyin copyprivate linear reduction in_reduction nontemporal ')
      if (.not. answer) answer = is_word(b, 'affinity')
      if (.not. is_combined .and. .not. answer) answer = is_one_of(b, 'map is_device_ptr has_device_addr ')
    else if (is_word(a, 'firstprivate')) then
      answer = is_one_of(b, 'shared copyin copyprivate affinity ')
      if (is_word(b, 'linear')) answer = .not. is_target
      if (.not. is_combined .and. is_target) answer = is_one_of(b, 'map in_reduction is_device_ptr has_device_addr ')
    else if (is_word(a, 'lastprivate')) then
      answer = is_one_of(b, 'shared nontemporal ')
      if (is_word(b, 'linear')) answer = .not. is_target
    else if (is_word(a, 'shared')) then
      answer = is_one_of(b, 'reduction in_reduction copyin ')
    else if (is_word(a, 'linear')) then
      answer = is_one_of(b, 'nontemporal map ')
    else if (is_word(a, 'map')) then
      answer = is_one_of(b, 'is_device_ptr has_device_addr ') .or. is_word(b, 'in_reduction') .and. .not. is_combined
    else if (is_word(a, 'is_device_ptr')) then
      answer = is_word(b, 'has_device_addr')
    else if (is_word(a, 'use_device_ptr')) then
      answer = is_word(b, 'use_device_addr')
    else if (is_word(a, 'to')) then
      answer = is_word(b, 'from')
    end if
  end function excludes

end module list_rules
