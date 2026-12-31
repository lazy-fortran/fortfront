! The directives of OpenMP and OpenACC among the declarations of a unit
module declared_directives
  use fortran_tokens, only: token, k_end, k_name
  use messages, only: complain, reject
  use symbols, only: symbol, symbols_used, scope, current_scope, find_outward, s_variable, s_module, s_subroutine, &
                     s_function, s_intrinsic, s_unknown, s_generic, s_program, s_constant, a_assumed_size
  use tree, only: node
  use rule_numbers, only: r_implicit_part, r_directive_declaration_stmt
  use clause_rules, only: is_word, is_mark, is_one_of, find_clause_from, behind_brackets, check_clauses
  use variant_rules, only: check_procedure_directive
  use region_rules, only: l_gang, l_worker, l_vector, l_seq
  implicit none
  private
  public :: check_declared, check_described, check_late_directive

  integer, parameter :: seen_limit = 2000
  integer :: seen_symbol(seen_limit), seen_scope(seen_limit), seen = 0       ! variables in declare of OpenACC
  logical :: in_interface

contains

  subroutine check_declared(n, is_interface)         ! is_interface: of a procedure that is only described here
    integer, intent(in) :: n
    logical, intent(in) :: is_interface
    integer :: t
    in_interface = is_interface
    t = node(n)%token + 1
    if (.not. is_word(node(n)%token, 'acc$declaration')) then
      call check_procedure_directive(t, current_scope, owner_of(current_scope), is_interface)
      return
    end if
    if (is_word(t, 'routine')) call check_routine(t)
    if (is_word(t, 'declare')) call check_declare(t)
  end subroutine check_declared

  recursive subroutine check_described(part)         ! the declarations in an interface. 0: none
    integer, intent(in) :: part
    integer :: n
    if (part == 0) return
    n = node(part)%child
    do while (n > 0)
      if (node(n)%kind == r_implicit_part) call check_described(n)
      if (node(n)%kind == r_directive_declaration_stmt) then
        call check_declared(n, .true.)
        if (is_word(node(n)%token + 1, 'threadprivate')) call mark_commons(node(n)%token + 2)
      end if
      n = node(n)%next
    end do
  end subroutine check_described

  subroutine mark_commons(open)                      ! threadprivate(/c/) holds in a body of module procedure p too
    integer, intent(in) :: open
    integer :: t, s
    t = open + 1
    do while (token(t)%kind /= k_end .and. .not. is_mark(t, ')'))
      if (is_mark(t - 1, '/')) then
        do s = 1, symbols_used
          if (symbol(s)%common == token(t)%value .and. symbol(s)%scope == current_scope) symbol(s)%is_threadprivate = .true.
        end do
      end if
      t = t + 1
    end do
  end subroutine mark_commons

  subroutine check_late_directive(n)                 ! one among the statements
    integer, intent(in) :: n
    call complain(node(n)%token, 'has to stand among the declarations')
  end subroutine check_late_directive

  function owner_of(place) result(s)                 ! the procedure, module or program of a scope. 0: none
    integer, intent(in) :: place
    integer :: s, p
    p = place
    s = 0
    do while (p > 0)
      s = scope(p)%owner
      if (.not. scope(p)%is_block) return
      p = scope(p)%outer
    end do
  end function owner_of

  ! ------ OpenACC

  subroutine check_routine(t)                        ! routine (name) gang
    integer, intent(in) :: t
    integer :: words(1), first, s, owner, level, name
    owner = owner_of(current_scope)
    s = owner
    first = t + 1
    name = 0
    if (is_mark(first, '(')) then
      name = first + 1
      if (token(name)%kind /= k_name .or. .not. is_mark(name + 1, ')')) call reject(first, 'needs a name in brackets')
      first = first + 3
      s = find_outward(current_scope, (token(name)%value))
    end if
    words(1) = token(t)%value
    call check_clauses(words, 1, first, .true.)
    level = l_seq
    if (find_clause_from(first, 'gang') > 0) level = l_gang
    if (find_clause_from(first, 'worker') > 0) level = l_worker
    if (find_clause_from(first, 'vector') > 0) level = l_vector
    if (name > 0 .and. owner > 0) then
      if (in_interface .and. .not. symbol(owner)%is_module_procedure) call complain(name, 'needs no name in an interface')
    end if
    if (s == 0) then
      if (name > 0) call complain(name, 'needs the name of a procedure')
      return
    end if
    if (symbol(s)%kind == s_intrinsic) then
      if (level /= l_seq .or. find_clause_from(first, 'nohost') > 0) call complain(t, 'the procedure is part of the language')
      return
    end if
    if (symbol(s)%kind == s_unknown .or. symbol(s)%kind == s_generic) return
    if (name == 0 .and. (symbol(s)%kind == s_module .or. symbol(s)%kind == s_program)) then
      call complain(t, 'needs the name of a procedure')
      return
    end if
    if (name > 0) then
      if (is_of_module(s, owner)) call complain(name, 'the procedure comes from a module')
      if (symbol(s)%kind == s_variable .and. .not. symbol(s)%is_procedure .and. .not. symbol(s)%is_external .and. &
          symbol(s)%type > 0) then                    ! a function without external has only a type
        if (is_own_result(s, owner)) then
          s = owner
        else if (symbol(s)%rank /= 0 .or. symbol(s)%is_allocatable .or. symbol(s)%is_pointer .or. symbol(s)%argument > 0) then
          call complain(name, 'needs the name of a procedure')
        end if
      end if
    end if
    if (symbol(s)%is_pure .and. level /= l_seq) call complain(t, 'a pure procedure cannot have a level of parallel loops')
    if (find_clause_from(first, 'nohost') > 0) level = level + 10
    if (symbol(s)%level > 0 .and. symbol(s)%level /= level) &
      call complain(t, 'another directive already gives the procedure a level')
    symbol(s)%level = level
  end subroutine check_routine

  function is_own_result(s, owner) result(answer)    ! the variable with the name of the function
    integer, intent(in) :: s, owner
    logical :: answer
    answer = .false.
    if (owner > 0) answer = symbol(owner)%name == symbol(s)%name
  end function is_own_result

  function is_of_module(s, owner) result(answer)     ! from another module than the one that is being read
    integer, intent(in) :: s, owner
    logical :: answer
    integer :: p, place
    answer = .false.
    if (symbol(s)%scope == 0 .or. owner == 0) return
    p = scope(symbol(s)%scope)%owner
    if (p == 0) return
    if (symbol(p)%kind /= s_module) return
    place = current_scope
    do while (place > 0)
      if (place == symbol(s)%scope) return
      place = scope(place)%outer
    end do
    answer = .true.
  end function is_of_module

  subroutine check_declare(t)                        ! declare copyin (a)
    integer, intent(in) :: t
    integer :: words(1), c, i, s, last
    logical :: is_module
    words(1) = token(t)%value
    call check_clauses(words, 1, t + 1, .true.)
    is_module = symbol(owner_of(current_scope))%kind == s_module
    c = t + 1
    do while (token(c)%kind /= k_end)
      if (is_mark(c, ',')) c = c + 1
      if (.not. is_mark(c + 1, '(')) call reject(c, 'needs a list of variables')
      if (is_module .and. .not. is_one_of(c, 'create copyin device_resident link pcreate pcopyin present_or_create ') .and. &
          .not. is_word(c, 'present_or_copyin')) call complain(c, 'not possible in a module')
      last = behind_brackets(c + 1) - 1
      i = c + 2
      if (is_mark(i + 1, ':')) i = i + 2             ! readonly:
      do while (i < last)
        if (is_mark(i, '/')) then
          call check_common(c, i)
          i = i + 3
        else
          s = find_outward(current_scope, (token(i)%value))
          call check_variable(c, i, s)
          i = i + 1
        end if
        if (is_mark(i, '(')) i = behind_brackets(i)
        if (is_mark(i, '%')) call reject(i, 'needs a whole variable')
        if (i < last .and. .not. is_mark(i, ',')) call reject(i, 'needs a comma')
        i = i + 1
      end do
      c = last + 1
    end do
  end subroutine check_declare

  subroutine check_common(c, i)                      ! /name/ in a clause
    integer, intent(in) :: c, i
    integer :: s
    logical :: is_found
    is_found = .false.
    do s = 1, symbols_used
      if (symbol(s)%common == 0 .or. symbol(s)%scope /= current_scope) cycle
      if (symbol(s)%common /= token(i + 1)%value) cycle
      is_found = .true.
      call note_variable(i, s)
    end do
    if (.not. is_found) call complain(i, 'no common block')
    if (.not. is_one_of(c, 'link device_resident copyin create copy copyout present ')) call complain(i, 'needs a variable')
  end subroutine check_common

  subroutine check_variable(c, i, s)
    integer, intent(in) :: c, i, s
    if (s == 0) return
    if (symbol(s)%kind == s_unknown) return
    if (symbol(s)%kind == s_constant) return
    if (symbol(s)%kind /= s_variable .or. symbol(s)%is_procedure) then
      call complain(i, 'needs a variable')
      return
    end if
    if (symbol(s)%scope /= current_scope) call complain(i, 'declared elsewhere')
    if (is_word(c, 'link') .and. symbol(s)%common /= 0) call complain(i, 'stands in a common block, which has to be named')
    if (symbol(s)%shape == a_assumed_size .and. symbol(s)%rank > 0) call complain(i, 'the size of the array is not known')
    call note_variable(i, s)
  end subroutine check_variable

  subroutine note_variable(i, s)
    integer, intent(in) :: i, s
    integer :: k
    do k = 1, seen
      if (seen_symbol(k) == s .and. seen_scope(k) == current_scope) then
        call complain(i, 'stands already in a directive declare')
        return
      end if
    end do
    if (seen == seen_limit) return
    seen = seen + 1
    seen_symbol(seen) = s
    seen_scope(seen) = current_scope
  end subroutine note_variable

end module declared_directives
