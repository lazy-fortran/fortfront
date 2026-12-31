!> What an object of a namelist can be (F2023 8.9). Before Fortran 2003 more was forbidden
module group_checks
  use messages, only: object_to, complain, need_standard
  use symbols, only: symbol, types, entry, scope, current_scope, usual_type, find_in, b_derived, b_character, a_assumed, &
                     a_assumed_size, access_private, s_component, s_type, find_outward, &
                     intent_in
  use references, only: is_inside
  implicit none
  private
  public :: check_group_object

contains

  subroutine check_group_object(group, s, t)         ! s: the object at t
    integer, intent(in) :: group, s, t
    integer :: type
    if (group == 0 .or. s == 0) return
    if (symbol(s)%intent == intent_in) symbol(group)%is_fixed = .true.       ! see check_group
    if (symbol(s)%is_protected) symbol(group)%is_protected = .true.
    if (symbol(s)%scope == current_scope .and. symbol(s)%declared > t .and. symbol(s)%argument == 0) then
      type = find_outward(scope(current_scope)%outer, symbol(s)%name)
      if (type > 0) then
        if (symbol(type)%kind == s_type) call complain(symbol(type)%token, 'a namelist uses the name for a variable')
      end if
      if (usual_type(current_scope, symbol(s)%name) == 0) call object_to(t, 'its declaration has to stand in front of the namelist')
    end if
    if (is_private(s) .and. .not. is_private(group)) call complain(t, 'the namelist is public, but this object is private')
    if (symbol(s)%rank /= 0) then
      if (symbol(s)%shape == a_assumed_size) call complain(t, 'the size of the array is not known')
      if (symbol(s)%shape == a_assumed .or. symbol(s)%elements < 0) &
        call need_standard(t, 2003, 'an array in a namelist had a constant size')
    end if
    type = symbol(s)%type
    if (type == 0) return
    if (types(type)%base == b_character .and. types(type)%length < 0) &
      call need_standard(t, 2003, 'a text in a namelist had a constant length')
    if (types(type)%base /= b_derived) return
    if (types(type)%is_class .or. has_address(types(type)%symbol)) symbol(group)%address = type                ! see find_group
    if (has_hidden(types(type)%symbol, 0)) call complain(t, 'the type has components that are private in another module')
    if (has_address(types(type)%symbol)) call need_standard(t, 2003, 'a type in a namelist had no pointers')
  end subroutine check_group_object

  function is_private(s) result(answer)              ! in the module of the current scope
    integer, intent(in) :: s
    logical :: answer
    integer :: e
    answer = .false.
    e = find_in(current_scope, symbol(s)%name)
    if (e > 0) answer = entry(e)%access == access_private
  end function is_private

  recursive function has_hidden(type, depth) result(answer)
    integer, intent(in) :: type, depth
    logical :: answer
    integer :: e, c
    answer = .false.
    if (symbol(type)%inner == 0 .or. depth > 20) return
    e = scope(symbol(type)%inner)%first
    do while (e > 0 .and. .not. answer)
      c = entry(e)%symbol
      if (symbol(c)%kind == s_component) then
        answer = entry(e)%access == access_private .and. .not. is_inside((symbol(type)%scope))
        if (.not. answer .and. symbol(c)%type > 0 .and. .not. symbol(c)%is_pointer .and. .not. symbol(c)%is_allocatable) then
          if (types(symbol(c)%type)%base == b_derived) answer = has_hidden(types(symbol(c)%type)%symbol, depth + 1)
        end if
      end if
      e = entry(e)%next
    end do
  end function has_hidden

  recursive function has_address(type) result(answer)
    integer, intent(in) :: type
    logical :: answer
    integer :: e, c
    answer = .false.
    if (symbol(type)%inner == 0) return
    e = scope(symbol(type)%inner)%first
    do while (e > 0 .and. .not. answer)
      c = entry(e)%symbol
      if (symbol(c)%kind == s_component) then
        answer = symbol(c)%is_pointer .or. symbol(c)%is_allocatable
        if (.not. answer .and. symbol(c)%type > 0) then
          if (types(symbol(c)%type)%base == b_derived) answer = has_address(types(symbol(c)%type)%symbol)
        end if
      end if
      e = entry(e)%next
    end do
  end function has_address

end module group_checks
