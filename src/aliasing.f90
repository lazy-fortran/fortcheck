! Arguments of a call that are the same variable, or a variable that the procedure also uses directly. If the procedure changes one of
! them, the other one may have the old or the new value: compilers rely on the promise that this does not happen.
! It is worse if the procedure moves the memory that an argument is in. A copy helps: (x) instead of x.
module aliasing
  use, intrinsic :: iso_fortran_env, only: int64
  use fortran_tokens, only: token
  use messages, only: advise
  use tree, only: node, nodes, e_name, e_member, e_call, e_element, e_part, e_substring, e_literal, e_unary, e_binary, e_parentheses, &
                  e_section, e_empty
  use symbols, only: symbol, types, s_unknown, s_variable, b_integer, a_explicit, a_assumed_size
  use expressions, only: op_add, op_subtract, op_multiply
  use constant_values, only: find_value
  use linear_forms, only: form_record, set_constant, set_unknown_form, combine, open_forms, add_fact, is_proven
  use flow_state, only: is_strict
  use references, only: interface_of
  use effects, only: begins_with, effect_record, effect_on, path_with, path_of, variable_of, moved_path, reads, changes, moves, is_outside, body, list_arguments, &
                     argument_limit
  implicit none
  private
  public :: find_aliases

contains

  subroutine find_aliases()
    integer :: n, procedure
    do n = 1, nodes
      if (node(n)%kind /= e_call .or. node(n)%symbol == 0) cycle
      if (symbol(node(n)%symbol)%kind == s_unknown) cycle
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
        else if (is_strict .and. begins_with(p, start)) then
          if (.not. is_clash(own, effect_on(procedure, moved_path(p, start, path_with(0, dummy(k)))))) cycle
          if (are_apart(actual(i), actual(k), dummy(i), dummy(k))) cycle
          if (k > i .and. start == p) cycle          ! reported for the other one
          call advise(node(actual(i))%token, '[aliasing] perhaps passed twice, and it changes there')
          is_found = .true.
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

  ! ------ Parts of the same variable

  function are_apart(a, b, dummy_a, dummy_b) result(answer)      ! proven: they have no element in common
    integer, intent(in) :: a, b, dummy_a, dummy_b
    logical :: answer
    integer, parameter :: depth_limit = 20
    integer :: chain_a(depth_limit), chain_b(depth_limit), depth_a, depth_b, i, k, level, facts
    answer = .false.
    call open_forms()
    facts = 0
    call list_parts(a, chain_a, depth_a)
    call list_parts(b, chain_b, depth_b)
    do level = 1, min(depth_a, depth_b)
      i = chain_a(depth_a + 1 - level)
      k = chain_b(depth_b + 1 - level)
      if (node(i)%kind == e_member .and. node(k)%kind == e_member) then
        answer = node(i)%symbol /= node(k)%symbol
      else if (is_indexed(i) .and. is_indexed(k)) then
        if ((i == a .and. goes_on(i, dummy_a)) .or. (k == b .and. goes_on(k, dummy_b))) return
        call add_lengths(i, facts)
        call add_lengths(k, facts)
        i = node(node(i)%child)%next
        k = node(node(k)%child)%next
        do while (i > 0 .and. k > 0 .and. .not. answer)
          answer = is_behind(i, k, facts) .or. is_behind(k, i, facts)
          i = node(i)%next
          k = node(k)%next
        end do
      else
        return
      end if
      if (answer) return
    end do
  end function are_apart

  subroutine list_parts(n, chain, depth)             ! from the last part to the first, without the name. Too many: depth 0
    integer, intent(in) :: n
    integer, intent(out) :: chain(:), depth
    integer :: part
    chain = 0
    depth = 0
    part = n
    do while (node(part)%kind /= e_name)
      if (depth == size(chain)) then
        depth = 0
        return
      end if
      depth = depth + 1
      chain(depth) = part
      part = node(part)%child
    end do
  end subroutine list_parts

  function is_indexed(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    answer = any(node(n)%kind == [e_element, e_part, e_substring])
  end function is_indexed

  function goes_on(n, dummy) result(answer)          ! x(i) for an array: the dummy gets the elements behind it as well
    integer, intent(in) :: n, dummy
    logical :: answer
    answer = node(n)%kind == e_element .and. symbol(dummy)%rank /= 0
  end function goes_on

  subroutine add_lengths(n, facts)                   ! x(first:last): first <= last, because an empty part has nothing in common with others
    integer, intent(in) :: n
    integer, intent(inout) :: facts
    type(form_record) :: low, high, length
    integer :: i
    i = node(node(n)%child)%next
    do while (i > 0)
      if (node(i)%kind == e_section) then
        call find_end(i, .false., low)
        call find_end(i, .true., high)
        call combine(high, -1_int64, low, 0_int64, length)
        call add_fact(length, facts)
      end if
      i = node(i)%next
    end do
  end subroutine add_lengths

  function is_behind(i, k, facts) result(answer)     ! all values of the index i are larger than those of k
    integer, intent(in) :: i, k, facts
    logical :: answer
    type(form_record) :: low, high, distance
    call find_end(i, .false., low)
    call find_end(k, .true., high)
    call combine(low, -1_int64, high, -1_int64, distance)
    answer = is_proven(distance, facts)
  end function is_behind

  subroutine find_end(n, is_last, f)                 ! the smallest or largest value of an index
    integer, intent(in) :: n
    logical, intent(in) :: is_last
    type(form_record), intent(out) :: f
    integer :: first, last, step
    integer(int64) :: by
    logical :: is_known, is_down
    if (node(n)%kind /= e_section) then
      call form_of(n, f)
      return
    end if
    first = node(n)%child
    last = node(first)%next
    step = node(last)%next
    is_down = .false.
    if (step > 0) then
      if (node(step)%kind /= e_empty) then
        call find_value(step, by, is_known)
        if (.not. is_known) then
          call set_unknown_form(f)
          return
        end if
        is_down = by < 0
      end if
    end if
    call form_of(merge(last, first, is_last .neqv. is_down), f)
  end subroutine find_end

  recursive subroutine form_of(n, f)                 ! the arguments of a call get their values at the same time: a variable has one
    integer, intent(in) :: n
    type(form_record), intent(out) :: f
    type(form_record) :: a, b, zero
    integer(int64) :: value
    integer :: s
    logical :: is_known
    call set_unknown_form(f)
    if (node(n)%kind == e_empty) return
    call find_value(n, value, is_known)
    if (is_known) then
      call set_constant(value, f)
      return
    end if
    select case (node(n)%kind)
    case (e_name)
      s = node(n)%symbol
      if (s == 0) return
      if (symbol(s)%kind /= s_variable .or. symbol(s)%rank /= 0 .or. symbol(s)%type == 0) return
      if (types(symbol(s)%type)%base /= b_integer) return
      f%is_known = .true.
      f%terms = 1
      f%unknown(1) = s
      f%factor(1) = 1
    case (e_parentheses)
      call form_of(node(n)%child, f)
    case (e_binary)
      call form_of(node(n)%child, a)
      call form_of(node(node(n)%child)%next, b)
      call set_constant(0_int64, zero)
      if (node(n)%symbol == op_add) then
        call combine(a, 1_int64, b, 0_int64, f)
      else if (node(n)%symbol == op_subtract) then
        call combine(a, -1_int64, b, 0_int64, f)
      else if (node(n)%symbol == op_multiply .and. a%is_known .and. a%terms == 0) then
        call combine(zero, a%value, b, 0_int64, f)
      else if (node(n)%symbol == op_multiply .and. b%is_known .and. b%terms == 0) then
        call combine(zero, b%value, a, 0_int64, f)
      end if
    end select
  end subroutine form_of

end module aliasing
