!> Names that the whole program shares: those of main programs, modules, external procedures and common blocks, and the names for C.
!> No two of them can be the same (F2023 19.2), and a name for C needs something that C can see (F2023 8.5.5, 18.10.2).
module global_names
  use fortran_tokens, only: token, spelling, statement, statements, statement_of, symbol_code
  use names, only: enter_name
  use buffers, only: buffer, open_buffer, put_byte_to
  use messages, only: object_to, complain, year_at
  use tree, only: node, nodes
  use rule_numbers, only: r_language_binding_spec, r_bind_entity, r_common_stmt, r_common_block_object, r_block_data
  use symbols, only: symbol, scope, symbols_used, global_scope, is_procedure_kind, s_variable, s_module, s_program
  use references, only: interface_of, are_in_same_file, is_internal
  use constant_values, only: find_character, filled_length
  implicit none
  private
  public :: check_global_names

  integer, parameter :: g_unit = 1, g_common = 2
  integer, parameter :: g_labelled_common = 3        ! has a name for C, which counts instead
  integer, parameter :: g_common_label = 4, g_procedure = 5, g_variable = 6, g_interface = 7         ! the names for C
  integer, parameter :: g_call = 8
  type :: record
    integer :: name                                  ! in small letters
    integer :: kind
    integer :: token
    integer :: symbol                                ! of a common block its name for C. 0: none
    integer :: next                                  ! with the same name
    logical :: has_capitals                          ! the name in the program has
  end type record
  type(record), allocatable :: item(:)
  integer :: items
  integer, allocatable :: first_item(:)              ! of a name
  integer, allocatable :: first_symbol(:), next_symbol(:)        ! declared in a statement
  type :: label_record                               ! of a common block
    integer :: block
    integer :: scope
    integer :: label                                 ! 0: none
  end type label_record
  type(label_record), allocatable :: label(:)
  integer :: labels
  type(buffer) :: text
  character(len=28), parameter :: small = 'abcdefghijklmnopqrstuvwxyz_$'
  character(len=26), parameter :: capitals = 'ABCDEFGHIJKLMNOPQRSTUVWXYZ'
  logical :: has_capitals

contains

  subroutine check_global_names(program)
    integer, intent(in) :: program
    integer :: n, i
    allocate (item(1000), first_item(2*spelling%count + 1000))
    allocate (first_symbol(statements), next_symbol(symbols_used), label(100))
    items = 0
    labels = 0
    do i = 1, size(first_item)
      first_item(i) = 0
    end do
    do i = 1, statements
      first_symbol(i) = 0
    end do
    call find_symbols()
    n = node(program)%child
    do while (n > 0)
      if (node(n)%kind == r_block_data) call add_block_data(n)
      n = node(n)%next
    end do
    do n = 1, nodes
      if (node(n)%kind == r_language_binding_spec) call add_binding(n)
    end do
    do n = 1, nodes
      if (node(n)%kind == r_common_stmt) call add_commons(n)
    end do
    deallocate (item, first_item, first_symbol, next_symbol, label)
  end subroutine check_global_names

  subroutine find_symbols()                          ! by their statements, and the names of program units
    integer :: s, k
    logical, allocatable :: is_result(:)
    allocate (is_result(symbols_used))
    do s = 1, symbols_used
      is_result(s) = .false.
    end do
    do s = 1, symbols_used
      if (is_procedure_kind(s) .and. symbol(s)%result > 0) is_result(symbol(s)%result) = .true.
    end do
    do s = 1, symbols_used
      next_symbol(s) = 0
      if (symbol(s)%token == 0) cycle
      if (.not. is_procedure_kind(s) .and. symbol(s)%kind /= s_variable) then
        if (symbol(s)%kind == s_module .and. symbol(s)%parent == 0) call add_unit(s)
        if (symbol(s)%kind == s_program) call add_unit(s)
        cycle
      end if
      if (.not. is_procedure_kind(s)) then           ! an argument or result can stand in the statement of its procedure
        if (symbol(s)%argument > 0 .or. symbol(s)%scope == 0 .or. is_result(s)) cycle
      end if
      k = statement_of(symbol(s)%token)
      next_symbol(s) = first_symbol(k)
      first_symbol(k) = s
      if (.not. is_procedure_kind(s)) cycle
      if (symbol(s)%scope == global_scope) then
        if (symbol(s)%is_external .and. .not. symbol(s)%is_bound) call add_unit(s)
      else if (symbol(s)%is_external .and. symbol(s)%inner == 0 .and. symbol(s)%called > 0 .and. symbol(s)%argument == 0) then
        call add(symbol(s)%name, g_call, symbol(s)%called, s)
      end if
    end do
  end subroutine find_symbols

  subroutine add_unit(s)
    integer, intent(in) :: s
    has_capitals = .false.
    if (symbol(s)%name > 0) call add(symbol(s)%name, g_unit, symbol(s)%token, s)
  end subroutine add_unit

  subroutine add_block_data(n)                       ! no two are without a name
    integer, intent(in) :: n
    integer :: name
    has_capitals = .false.
    name = node(node(n)%child)%child
    if (name > 0) call add(token(node(name)%token)%value, g_unit, node(n)%token, 0)
    if (name == 0) call add(size(first_item), g_unit, node(n)%token, 0)
  end subroutine add_block_data

  subroutine add(name, kind, t, s)
    integer, intent(in) :: name, kind, t, s
    type(record), allocatable :: more(:)
    integer :: i
    i = first_item(name)
    do while (i > 0)
      call compare(i, kind, t, s)
      i = item(i)%next
    end do
    if (items == size(item)) then
      allocate (more(2*items))
      do i = 1, items
        more(i) = item(i)
      end do
      call move_alloc(more, item)
    end if
    items = items + 1
    item(items)%name = name
    item(items)%kind = kind
    item(items)%token = t
    item(items)%symbol = s
    item(items)%has_capitals = has_capitals
    item(items)%next = first_item(name)
    first_item(name) = items
  end subroutine add

  subroutine compare(i, kind, t, s)                  ! the item i and a new one with the same name
    integer, intent(in) :: i, kind, t, s
    integer :: low, high, place
    logical :: is_wrong
    if (s > 0 .and. item(i)%symbol == s .and. .not. is_common(kind)) return            ! the tree can have a statement twice
    low = min(item(i)%kind, kind)
    high = max(item(i)%kind, kind)
    select case (high)
    case (g_call)
      is_wrong = low == g_common
    case (g_interface)
      is_wrong = .false.
      if (low == g_unit) then
        is_wrong = is_module(item(i)%symbol) .or. is_module(s)
      else if (is_used(item(i)%symbol) .or. is_used(s)) then
        is_wrong = low == g_variable
        if (low >= g_procedure .and. (are_together((item(i)%symbol), s) .or. is_used(item(i)%symbol) .and. is_used(s))) &
          is_wrong = kind_of(item(i)%symbol) /= kind_of(s)
      end if
    case (g_procedure, g_variable)
      is_wrong = low /= g_labelled_common
      if (low == g_unit .and. (item(i)%has_capitals .or. has_capitals)) is_wrong = is_module(item(i)%symbol) .or. is_module(s)
    case (g_common_label)
      is_wrong = low == g_unit
    case (g_labelled_common)
      is_wrong = year_at(t) < 2008
      if (low == g_labelled_common) is_wrong = is_wrong .and. item(i)%symbol /= s
    case default
      is_wrong = low == g_unit
    end select
    if (.not. is_wrong) return
    place = max(item(i)%token, t)
    if (high == g_call) then
      if (item(i)%kind == g_call) place = item(i)%token
    else if (high /= low .and. .not. (low == g_unit .and. high == g_procedure)) then       ! at a variable or common block
      place = t
      if (is_common(item(i)%kind) .or. item(i)%kind == g_variable .and. .not. is_common(kind)) place = item(i)%token
    end if
    if (.not. are_in_same_file((item(i)%token), t)) then           ! one is in a module of another file
      if (low == g_unit .or. high == g_interface .or. high == g_call) return
      place = t
      if (are_in_same_file((item(i)%token), last_token())) place = item(i)%token
      if (.not. are_in_same_file(place, last_token())) return
    end if
    call object_to(place, 'the program has this name already')
  end subroutine compare

  function are_together(a, b) result(answer)         ! in one scope
    integer, intent(in) :: a, b
    logical :: answer
    answer = .false.
    if (a > 0 .and. b > 0) answer = symbol(a)%scope == symbol(b)%scope
  end function are_together

  function last_token() result(t)                     ! belongs to the file that is translated, the modules it uses stand in front
    integer :: t
    t = statement(statements)%first
  end function last_token

  function kind_of(s) result(kind)                   ! subroutine or function, for procedure(x) :: s that of x
    integer, intent(in) :: s
    integer :: kind, p
    kind = symbol(s)%kind
    p = interface_of(s)
    if (p > 0) kind = symbol(p)%kind
  end function kind_of

  function is_common(kind) result(answer)
    integer, intent(in) :: kind
    logical :: answer
    answer = kind >= g_common .and. kind <= g_common_label
  end function is_common

  function is_used(s) result(answer)
    integer, intent(in) :: s
    logical :: answer
    answer = .false.
    if (s > 0) answer = symbol(s)%called > 0
  end function is_used

  function is_module(s) result(answer)
    integer, intent(in) :: s
    logical :: answer
    answer = .false.
    if (s > 0) answer = symbol(s)%kind == s_module
  end function is_module

  ! ------ Names for C

  subroutine add_binding(n)                          ! n: bind(c) or bind(c, name = 'x')
    integer, intent(in) :: n
    integer :: s, count, child
    count = 0
    s = first_symbol(statement_of(node(n)%token))
    do while (s > 0)
      count = count + 1
      call add_symbol(n, s)
      s = next_symbol(s)
    end do
    if (count == 0) then                             ! bind(c) :: a, /b/
      child = node(n)%next
      do while (child > 0)
        if (node(child)%kind /= r_bind_entity) exit
        count = count + 1
        s = node(child)%symbol
        if (is_in_slashes(child)) then
          call add_label(n, child)
        else if (s > 0) then
          call add_symbol(n, s)
        end if
        child = node(child)%next
      end do
    end if
    if (count > 1 .and. node(n)%child > 0) call complain(node(n)%token, 'one name for several things')
  end subroutine add_binding

  function is_in_slashes(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    answer = token(node(n)%token)%value == symbol_code('/', ' ')
  end function is_in_slashes

  subroutine add_symbol(n, s)
    integer, intent(in) :: n, s
    integer :: name, kind, p
    if (is_procedure_kind(s) .or. symbol(s)%is_procedure) then
      if (node(n)%child > 0) call refuse_name(n, s)
      p = interface_of(s)
      if (p == 0) then
        call object_to(node(n)%token, 'needs an interface with bind(c)')
        return
      end if
      if (.not. symbol(p)%is_bound) call object_to(node(n)%token, 'needs an interface with bind(c)')
    end if
    has_capitals = .false.
    name = symbol(s)%name
    if (node(n)%child > 0) call find_label(node(n)%child, name)
    if (symbol(s)%argument > 0 .or. symbol(s)%is_abstract .or. symbol(s)%is_pointer .or. name == 0) return
    kind = g_procedure
    if (symbol(s)%kind == s_variable .and. .not. symbol(s)%is_procedure) kind = g_variable
    if (kind == g_procedure .and. symbol(s)%is_external .and. symbol(s)%scope /= global_scope) kind = g_interface
    if (symbol(s)%is_module_procedure) kind = g_interface        ! its body can have the same name
    if (symbol(s)%target > 0 .and. kind == g_procedure) kind = g_interface               ! procedure(x), bind(c, name = 'y') :: s
    if (kind == g_procedure .and. is_internal(s)) return
    call add(name, kind, symbol(s)%token, s)
  end subroutine add_symbol

  subroutine refuse_name(n, s)
    integer, intent(in) :: n, s
    if (symbol(s)%argument > 0) call complain(node(n)%token, 'a dummy procedure has no name for C')
    if (symbol(s)%is_abstract) call complain(node(n)%token, 'an abstract interface has no name for C')
    if (symbol(s)%is_pointer) call complain(node(n)%token, 'a procedure pointer has no name for C')
    if (.not. is_internal(s)) return
    if (symbol(s)%result > 0) then                   ! gfortran allows it behind result(x)
      if (symbol(symbol(s)%result)%token > symbol(s)%token .and. symbol(symbol(s)%result)%token < node(n)%token) return
    end if
    call complain(node(n)%token, 'an internal procedure has no name for C')
  end subroutine refuse_name

  subroutine find_label(n, name)                     ! 0: no name
    integer, intent(in) :: n
    integer, intent(out) :: name
    integer :: i, k, byte
    logical :: is_right
    name = 0
    has_capitals = .false.
    call open_buffer(text, 100)
    do i = 1, filled_length(n)
      call find_character(n, i, byte)
      if (byte < 0) return
      if (byte == 32 .and. text%length == 0) cycle   ! blanks around the name do not count
      k = index(capitals, achar(byte))
      if (k > 0) then
        has_capitals = .true.
        byte = ichar(small(k:k))
      end if
      is_right = index(small, achar(byte)) > 0
      if (text%length > 0 .and. index('0123456789', achar(byte)) > 0) is_right = .true.
      if (.not. is_right) call complain(node(n)%token, 'no name in C')
      call put_byte_to(text, byte)
    end do
    if (text%length == 0) return
    call enter_name(spelling, text%c(1:text%length), name)
  end subroutine find_label

  subroutine add_label(n, block)                     ! bind(c) :: /b/
    integer, intent(in) :: n, block
    integer :: name
    type(label_record), allocatable :: more(:)
    integer :: i
    if (labels == size(label)) then
      allocate (more(2*labels))
      do i = 1, labels
        more(i) = label(i)
      end do
      call move_alloc(more, label)
    end if
    name = token(node(block)%token + 1)%value
    labels = labels + 1
    label(labels)%block = name
    label(labels)%scope = node(block)%symbol
    if (node(n)%child > 0) call find_label(node(n)%child, name)
    label(labels)%label = name
  end subroutine add_label

  subroutine add_commons(n)                          ! common /b/ x, y
    integer, intent(in) :: n
    integer :: child, block, name, i, found, t
    has_capitals = .false.
    child = node(n)%child
    block = 0
    do while (child > 0)
      if (node(child)%kind /= r_common_block_object) then
        block = child
      else if (block > 0) then
        name = 0
        t = node(block)%token
        if (t > 0) name = token(t)%value
        i = node(node(child)%child)%symbol
        if (name > 0 .and. i > 0) then
          found = 0
          do t = 1, labels
            if (label(t)%block == name .and. label(t)%scope == symbol(i)%scope) found = t
          end do
          t = node(block)%token
          if (found == 0) then
            call add(name, g_common, t, 0)
          else
            call add(name, g_labelled_common, t, label(found)%label)
            if (label(found)%label > 0) call add(label(found)%label, g_common_label, t, 0)
          end if
        end if
        block = 0
      end if
      child = node(child)%next
    end do
  end subroutine add_commons

end module global_names
