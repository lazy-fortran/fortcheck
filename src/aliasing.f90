! Arguments of a call that are the same variable, or a variable that the procedure also uses directly. If the procedure changes one of
! them, the other one may have the old or the new value: compilers rely on the promise that this does not happen.
! It is worse if the procedure moves the memory that an argument is in. A copy helps: (x) instead of x.
module aliasing
  use fortran_tokens, only: token
  use messages, only: advise
  use tree, only: node, nodes, e_name, e_member, e_call, e_element, e_part, e_substring, e_literal, e_unary, e_binary, e_parentheses, &
                  e_section, e_empty
  use symbols, only: symbol, s_unknown, s_binding, a_explicit, a_assumed_size
  use references, only: interface_of
  use effects, only: effect_record, effect_on, path_with, path_of, variable_of, moved_path, reads, changes, moves, is_outside, body, list_arguments, &
                     argument_limit
  implicit none
  private
  public :: find_aliases

contains

  subroutine find_aliases()
    integer :: n, procedure
    do n = 1, nodes
      if (node(n)%kind /= e_call .or. node(n)%symbol == 0) cycle
      if (symbol(node(n)%symbol)%kind == s_unknown .or. symbol(node(n)%symbol)%kind == s_binding) cycle
      procedure = interface_of(node(n)%symbol)
      if (procedure == 0) cycle
      if (body(procedure) > 0) call check_call(n, procedure)
    end do
  end subroutine find_aliases

  subroutine check_call(n, procedure)
    integer, intent(in) :: n, procedure
    integer :: actual(argument_limit), dummy(argument_limit), count, i, k, p, start
    type(effect_record) :: own
    logical :: is_found
    call list_arguments(n, procedure, actual, dummy, count)
    do i = 1, count
      if (is_free(dummy(i)) .or. .not. is_plain(actual(i))) cycle
      own = effect_on(procedure, path_with(0, dummy(i)))
      p = path_of(actual(i))
      if (own%bits == 0 .or. p == 0) cycle
      is_found = .false.
      if (is_outside(variable_of(p), procedure)) &
        call compare(actual(i), own, effect_on(procedure, p), .true., 'the procedure also uses this variable directly', is_found)
      do k = 1, count
        if (is_found) exit
        if (k == i .or. is_free(dummy(k)) .or. .not. is_plain(actual(k))) cycle
        start = path_of(actual(k))
        if (start == 0) cycle
        if (is_same(actual(i), actual(k))) then
          if (k < i) call compare(actual(i), own, effect_on(procedure, path_with(0, dummy(k))), .false., 'passed twice', is_found)
        else if (is_part(actual(i), actual(k)) .and. .not. starts_early(dummy(k))) then
          call compare(actual(i), own, effect_on(procedure, moved_path(p, start, path_with(0, dummy(k)))), .true., 'passed twice', &
                       is_found)
        end if
      end do
    end do
  end subroutine check_call

  ! other: the effect on the same variable under its other name. can_differ: perhaps on another element
  subroutine compare(actual, own, other, can_differ, reason, is_found)
    integer, intent(in) :: actual
    type(effect_record), intent(in) :: own, other
    logical, intent(in) :: can_differ
    character(len=*), intent(in) :: reason
    logical, intent(inout) :: is_found
    if (iand(other%bits, moves) > 0 .and. own%last >= other%move .and. node(actual)%kind /= e_name) then
      call advise(node(actual)%token, '[aliasing] '//reason//', and it can lose its memory there')
    else if (is_clash(own, other) .and. .not. (can_differ .and. has_index(actual))) then
      call advise(node(actual)%token, '[aliasing] '//reason//', and it changes there')
    else
      return
    end if
    is_found = .true.
  end subroutine compare

  function has_index(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    integer :: part
    answer = .false.
    part = n
    do while (node(part)%kind /= e_name .and. .not. answer)
      answer = node(part)%kind == e_element .or. node(part)%kind == e_part
      part = node(part)%child
    end do
  end function has_index

  function is_free(s) result(answer)                 ! may have other names
    integer, intent(in) :: s
    logical :: answer
    answer = symbol(s)%is_value .or. symbol(s)%is_pointer .or. symbol(s)%is_target
  end function is_free

  function is_clash(a, b) result(answer)             ! one is used after the other one has changed
    type(effect_record), intent(in) :: a, b
    logical :: answer
    answer = .false.
    if (a%bits == 0 .or. b%bits == 0) return
    if (iand(ior(a%bits, b%bits), reads) == 0) return            ! two results that nobody needs
    answer = (iand(a%bits, changes) > 0 .and. b%last >= a%change) .or. (iand(b%bits, changes) > 0 .and. a%last >= b%change)
  end function is_clash

  function is_plain(n) result(answer)                ! no pointer on the way
    integer, intent(in) :: n
    logical :: answer
    integer :: part
    answer = .true.
    part = n
    do while (part > 0)
      if (node(part)%kind == e_name .or. node(part)%kind == e_member) then
        if (node(part)%symbol == 0) then
          answer = .false.
        else if (symbol(node(part)%symbol)%is_pointer) then
          answer = .false.
        end if
      end if
      if (node(part)%kind == e_name) return
      part = node(part)%child
    end do
  end function is_plain

  function starts_early(dummy) result(answer)        ! the dummy perhaps gets only the first elements
    integer, intent(in) :: dummy
    logical :: answer
    answer = symbol(dummy)%rank /= 0 .and. (symbol(dummy)%shape == a_explicit .or. symbol(dummy)%shape == a_assumed_size)
  end function starts_early

  function is_part(part, whole) result(answer)
    integer, intent(in) :: part, whole
    logical :: answer
    integer :: n
    answer = .false.
    n = part
    do while (node(n)%kind /= e_name .and. .not. answer)
      n = node(n)%child
      answer = is_same(n, whole)
    end do
  end function is_part

  recursive function is_same(a, b) result(answer)    ! the same variable, component, element or index
    integer, intent(in) :: a, b
    logical :: answer
    integer :: i, k
    answer = .false.
    if (node(a)%kind /= node(b)%kind) return
    select case (node(a)%kind)
    case (e_name)
      answer = node(a)%symbol > 0 .and. node(a)%symbol == node(b)%symbol
      return
    case (e_member)
      if (node(a)%symbol == node(b)%symbol) answer = is_same(node(a)%child, node(b)%child)
      return
    case (e_literal, e_unary, e_binary)
      if (token(node(a)%token)%value /= token(node(b)%token)%value) return
    case (e_element, e_part, e_substring, e_parentheses, e_section, e_empty)
    case default
      return
    end select
    i = node(a)%child
    k = node(b)%child
    do while (i > 0 .and. k > 0)
      if (.not. is_same(i, k)) return
      i = node(i)%next
      k = node(k)%next
    end do
    answer = i == 0 .and. k == 0
  end function is_same

end module aliasing
