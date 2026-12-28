! b = a for a type whose final procedure frees a pointer: both variables have the same memory afterwards, and it is freed twice. The
! same happens with the result of a function, which ends behind the assignment. It is right if a gives the memory away: a%x => null().
module owners
  use messages, only: advise
  use tree, only: node, nodes, e_name, e_member, e_call, e_parentheses
  use rule_numbers, only: r_assignment_stmt, r_deallocate_stmt, r_nullify_stmt, r_pointer_assignment_stmt
  use symbols, only: symbol, types, b_derived, specific, s_subroutine
  use references, only: procedure_named
  use effects, only: base_of, body
  use parallel_regions, only: is_in_tree
  implicit none
  private
  public :: find_second_owners

contains

  subroutine find_second_owners()
    integer :: n, a, b, part
    do n = 1, nodes
      if (node(n)%kind /= r_assignment_stmt .or. node(n)%symbol > 0 .or. node(n)%child == 0) cycle
      a = node(n)%child
      b = node(a)%next
      if (b == 0 .or. node(a)%type == 0 .or. .not. is_in_tree(n)) cycle
      if (types(node(a)%type)%base /= b_derived) cycle
      part = freed_component(types(node(a)%type)%symbol)
      if (part == 0) cycle
      do while (node(b)%kind == e_parentheses)
        b = node(b)%child
      end do
      if (base_of(b) > 0) then
        if (.not. is_given_away(base_of(b), part)) &
          call advise(node(b)%token, '[aliasing] both variables free the same memory, so the type needs assignment(=)')
      else if (node(b)%kind == e_call) then
        call advise(node(b)%token, '[aliasing] the result and the variable free the same memory, so the type needs assignment(=)')
      end if
    end do
  end subroutine find_second_owners

  function freed_component(type) result(part)        ! by a final procedure of the type or of one that it extends. 0: none
    integer, intent(in) :: type
    integer :: part, t, i, s
    part = 0
    t = type
    do while (t > 0 .and. part == 0)
      i = symbol(t)%first_specific
      do while (i > 0 .and. part == 0)
        s = specific(i)%symbol
        if (s == 0) s = procedure_named(specific(i)%scope, specific(i)%name)
        if (s > 0) then
          if (symbol(s)%kind == s_subroutine .and. body(s) > 0) call find_freed(body(s), part)
        end if
        i = specific(i)%next
      end do
      t = symbol(t)%parent
    end do
  end function freed_component

  recursive subroutine find_freed(n, part)           ! the pointer component of the argument in deallocate (x%part)
    integer, intent(in) :: n
    integer, intent(inout) :: part
    integer :: child, object
    child = node(n)%child
    do while (child > 0 .and. part == 0)
      if (node(n)%kind == r_deallocate_stmt) then
        object = child
        if (node(object)%kind < e_name) object = node(object)%child
        if (object > 0) then
          if (is_pointer_of_argument(object)) part = node(object)%symbol
        end if
      else
        call find_freed(child, part)
      end if
      child = node(child)%next
    end do
  end subroutine find_freed

  function is_pointer_of_argument(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    answer = .false.
    if (node(n)%kind /= e_member .or. node(n)%symbol == 0) return
    if (node(node(n)%child)%kind /= e_name .or. node(node(n)%child)%symbol == 0) return
    answer = symbol(node(n)%symbol)%is_pointer .and. symbol(node(node(n)%child)%symbol)%argument > 0
  end function is_pointer_of_argument

  function is_given_away(name, part) result(answer)  ! the variable gets another pointer behind this place
    integer, intent(in) :: name, part
    logical :: answer
    integer :: n, child, object
    answer = .false.
    do n = 1, nodes
      if (node(n)%kind /= r_pointer_assignment_stmt .and. node(n)%kind /= r_nullify_stmt) cycle
      if (node(n)%token < node(name)%token) cycle
      child = node(n)%child
      do while (child > 0)
        object = child
        if (node(object)%kind < e_name) object = node(object)%child
        if (object > 0) then
          if (node(object)%kind == e_member .and. node(object)%symbol == part .and. base_of(object) > 0) &
            answer = answer .or. node(base_of(object))%symbol == node(name)%symbol
        end if
        if (node(n)%kind == r_pointer_assignment_stmt) exit
        child = node(child)%next
      end do
    end do
  end function is_given_away

end module owners
