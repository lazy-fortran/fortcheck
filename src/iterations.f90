! Two iterations of a parallel loop that use the same element, and one of them changes it: do concurrent, and loops whose rounds OpenMP
! divides among threads. Reported is what is certain: a(i) is written and a(i - 1) is used, where nothing else differs, the step and
! the bounds allow the distance, and no condition picks some of the rounds.
module iterations
  use, intrinsic :: iso_fortran_env, only: int64
  use fortran_tokens, only: token
  use messages, only: advise
  use tree, only: node, e_name, e_member, e_literal, e_unary, e_binary, e_element, e_part, e_substring, e_call, e_intrinsic, &
                  e_parentheses, e_section, e_empty
  use rule_numbers, only: r_do_construct, r_loop_control, r_concurrent_header, r_concurrent_control
  use expressions, only: op_add, op_subtract
  use symbols, only: symbol, s_constant, s_variable
  use intrinsics, only: intrinsic, c_inquiry
  use constant_values, only: find_value
  use statements_meaning, only: child_of_kind
  use effects, only: base_of
  use data_races, only: written_by
  use parallel_regions, only: is_in_tree, is_divided_loop, loop_inside, is_reached_by_all, is_protected, is_private, region_at, &
                              variable_of_loop
  implicit none
  private
  public :: find_shared_elements

  integer, parameter :: index_limit = 15
  integer :: loop                                    ! the parallel one
  integer :: indices
  integer :: index_symbol(index_limit), limits(index_limit)      ! limits: node of the first value
  logical :: is_concurrent                           ! the first value is a rule with an expression in it
  integer, allocatable :: place(:)                   ! elements that the loop uses
  logical, allocatable :: is_written(:)
  integer :: places
  integer, allocatable :: changed(:)                 ! symbols of variables that the loop perhaps changes

contains

  subroutine find_shared_elements(last_node)
    integer, intent(in) :: last_node
    integer :: n, i, k, part
    allocate (place(1000), is_written(1000))
    do n = 1, last_node
      if (node(n)%kind /= r_do_construct .or. .not. is_in_tree(n)) cycle
      loop = n
      call find_indices()
      if (indices == 0) cycle
      places = 0
      changed = [integer ::]
      part = node(node(n)%child)%next
      do while (part > 0)
        call collect(part)
        part = node(part)%next
      end do
      do i = 1, places                               ! each place is reported once
        do k = 1, places
          if (.not. is_written(k) .or. (is_written(i) .and. k >= i)) cycle
          if (.not. meet(place(i), place(k))) cycle
          call advise(node(place(i))%token, '[data-race] another iteration writes this element')
          exit
        end do
      end do
    end do
  end subroutine find_shared_elements

  subroutine find_indices()
    integer :: control, header, child, inner
    indices = 0
    control = child_of_kind(node(loop)%child, r_loop_control)
    if (control == 0) return
    header = child_of_kind(control, r_concurrent_header)
    is_concurrent = header > 0
    if (is_concurrent) then
      child = node(header)%child
      do while (child > 0)
        if (node(child)%kind >= e_name) then         ! a condition picks some of the rounds
          indices = 0
          return
        end if
        if (node(child)%kind == r_concurrent_control) call add_index(node(child)%child)
        child = node(child)%next
      end do
      return
    end if
    inner = loop
    do while (inner > 0)                             ! collapse(2)
      if (.not. is_divided_loop(inner)) return
      if (variable_of_loop(inner) > 0) call add_index(node(child_of_kind(node(inner)%child, r_loop_control))%child)
      inner = loop_inside(inner)
    end do
  end subroutine find_indices

  subroutine add_index(name)
    integer, intent(in) :: name
    if (indices == index_limit .or. node(name)%symbol == 0) return
    indices = indices + 1
    index_symbol(indices) = node(name)%symbol
    limits(indices) = node(name)%next
  end subroutine add_index

  recursive subroutine collect(n)
    integer, intent(in) :: n
    integer :: target, child
    target = written_by(n)
    if (target > 0) then
      if (base_of(target) > 0) then
        call add_place(target, .true.)
        call collect_indices(target)
      end if
      child = node(target)%next
    else if (base_of(n) > 0) then
      call add_place(n, .false.)
      call collect_indices(n)
      return
    else if (node(n)%kind == e_call) then            ! what it does with its arguments is another question
      child = node(node(n)%child)%next
      do while (child > 0)
        if (base_of(child) > 0) then
          changed = [changed, node(base_of(child))%symbol]
          call collect_indices(child)
        else
          call collect(child)
        end if
        child = node(child)%next
      end do
      return
    else
      child = node(n)%child
      if (node(n)%kind == e_intrinsic) then
        if (intrinsic(node(n)%symbol)%class == c_inquiry) return
        child = node(child)%next
      end if
    end if
    do while (child > 0)
      call collect(child)
      child = node(child)%next
    end do
  end subroutine collect

  recursive subroutine collect_indices(n)
    integer, intent(in) :: n
    integer :: part, child
    part = n
    do while (node(part)%kind /= e_name)
      if (node(part)%kind /= e_member) then
        child = node(node(part)%child)%next
        do while (child > 0)
          call collect(child)
          child = node(child)%next
        end do
      end if
      part = node(part)%child
    end do
  end subroutine collect_indices

  subroutine add_place(n, is_target)
    integer, intent(in) :: n
    logical, intent(in) :: is_target
    integer :: root, s
    root = base_of(n)
    s = node(root)%symbol
    if (is_target) changed = [changed, s]
    if (n == root .or. is_own(s)) return
    if (.not. is_concurrent) then
      if (is_private(s, node(root)%token, region_at(node(root)%token))) return
    end if
    if (is_protected(node(root)%token)) return
    if (.not. is_reached_by_all(n, region_at(node(root)%token), loop)) return
    if (places == size(place)) then
      place = [place, place]
      is_written = [is_written, is_written]
    end if
    places = places + 1
    place(places) = n
    is_written(places) = is_target
  end subroutine add_place

  function is_own(s) result(answer)                  ! declared in the loop or by local(...)
    integer, intent(in) :: s
    logical :: answer
    answer = symbol(s)%token >= node(loop)%token .and. symbol(s)%token < node(loop)%behind
  end function is_own

  ! ------ Two places

  function meet(a, b) result(answer)                 ! the same element in two rounds
    integer, intent(in) :: a, b
    logical :: answer
    integer(int64) :: distance(index_limit)
    logical :: is_set(index_limit)
    integer :: part, other, i, k, m
    answer = .false.
    distance = 0
    is_set = .false.
    part = a
    other = b
    do while (node(part)%kind /= e_name)
      if (node(part)%kind /= node(other)%kind) return
      select case (node(part)%kind)
      case (e_member)
        if (node(part)%symbol /= node(other)%symbol .or. node(part)%symbol == 0) return
        if (symbol(node(part)%symbol)%is_pointer) return
      case (e_element, e_part, e_substring)
        i = node(node(part)%child)%next
        k = node(node(other)%child)%next
        do while (i > 0 .and. k > 0)
          if (.not. can_agree(i, k)) return
          i = node(i)%next
          k = node(k)%next
        end do
        if (i > 0 .or. k > 0) return
      case default
        return
      end select
      part = node(part)%child
      other = node(other)%child
    end do
    if (node(other)%kind /= e_name .or. node(part)%symbol /= node(other)%symbol) return
    do m = 1, indices
      if (distance(m) == 0) cycle
      if (.not. is_reachable(m, abs(distance(m)))) return
      answer = .true.
    end do
  contains
    function can_agree(i, k) result(agree)           ! two indices of the same dimension
      integer, intent(in) :: i, k
      logical :: agree
      integer :: m, m_other
      integer(int64) :: value, value_other
      call split(i, m, value)
      call split(k, m_other, value_other)
      if (m > 0 .and. m == m_other) then
        agree = .not. is_set(m) .or. distance(m) == value - value_other
        is_set(m) = .true.
        distance(m) = value - value_other
      else if (m > 0 .or. m_other > 0) then
        agree = .false.
      else
        agree = is_steady_pair(i, k)
      end if
    end function can_agree
  end function meet

  recursive subroutine split(n, m, value)            ! index + value. m: 0 if it is something else
    integer, intent(in) :: n
    integer, intent(out) :: m
    integer(int64), intent(out) :: value
    integer :: a, b, i
    integer(int64) :: number
    logical :: is_known
    m = 0
    value = 0
    a = node(n)%child
    select case (node(n)%kind)
    case (e_name)
      do i = 1, indices
        if (node(n)%symbol == index_symbol(i)) m = i
      end do
    case (e_parentheses)
      call split(a, m, value)
    case (e_binary)
      b = node(a)%next
      if (node(n)%symbol /= op_add .and. node(n)%symbol /= op_subtract) return
      call find_value(b, number, is_known)
      if (is_known) then
        call split(a, m, value)
        if (node(n)%symbol == op_subtract) number = -number
      else if (node(n)%symbol == op_add) then
        call find_value(a, number, is_known)
        if (.not. is_known) return
        call split(b, m, value)
      end if
      value = value + number
    end select
  end subroutine split

  ! The same expression, and it has the same value in all rounds or runs through the same values in each of them
  recursive function is_steady_pair(a, b) result(answer)
    integer, intent(in) :: a, b
    logical :: answer
    integer :: i, k
    answer = .false.
    if (node(a)%kind /= node(b)%kind) return
    select case (node(a)%kind)
    case (e_name)
      answer = node(a)%symbol > 0 .and. node(a)%symbol == node(b)%symbol
      if (answer) answer = is_steady(node(a)%symbol, node(a)%token)
      return
    case (e_literal)
      answer = token(node(a)%token)%value == token(node(b)%token)%value .and. node(a)%type == node(b)%type
      return
    case (e_unary, e_binary)
      if (node(a)%symbol /= node(b)%symbol) return
    case (e_parentheses, e_section, e_empty)
    case default
      return
    end select
    i = node(a)%child
    k = node(b)%child
    do while (i > 0 .and. k > 0)
      if (.not. is_steady_pair(i, k)) return
      i = node(i)%next
      k = node(k)%next
    end do
    answer = i == 0 .and. k == 0
  end function is_steady_pair

  recursive function is_steady(s, t) result(answer)
    integer, intent(in) :: s, t
    logical :: answer
    integer :: inner, bound
    answer = symbol(s)%kind == s_constant
    if (answer .or. symbol(s)%kind /= s_variable) return
    if (any(index_symbol(:indices) == s)) return
    inner = loop_around(node(loop)%child, s, t)
    if (inner > 0) then                              ! all rounds go through the same values
      answer = .true.
      bound = node(node(child_of_kind(node(inner)%child, r_loop_control))%child)%next
      do while (bound > 0)
        if (answer) answer = is_steady_pair(bound, bound)
        bound = node(bound)%next
      end do
      return
    end if
    answer = .not. is_own(s) .and. .not. any(changed == s)
    if (answer .and. .not. is_concurrent) answer = .not. is_private(s, t, region_at(t))
  end function is_steady

  recursive function loop_around(first, s, t) result(found)      ! inside of the parallel one, with the variable s. 0: none
    integer, intent(in) :: first, s, t
    integer :: found, n
    found = 0
    n = first
    do while (n > 0 .and. found == 0)
      if (node(n)%token <= t .and. t < node(n)%behind .and. node(n)%kind < e_name) then
        if (node(n)%kind == r_do_construct) then
          if (variable_of_loop(n) == s) found = n
        end if
        if (found == 0) found = loop_around(node(n)%child, s, t)
      end if
      n = node(n)%next
    end do
  end function loop_around

  function is_reachable(m, distance) result(answer)  ! by the step and within the bounds
    integer, intent(in) :: m
    integer(int64), intent(in) :: distance
    logical :: answer
    integer(int64) :: value(3)
    logical :: is_known(3)
    integer :: n, i
    value = 1
    is_known = .false.
    n = limits(m)
    do i = 1, 3
      if (n == 0) exit
      if (is_concurrent) then
        call find_value(node(n)%child, value(i), is_known(i))
      else
        call find_value(n, value(i), is_known(i))
      end if
      if (i == 3 .and. .not. is_known(3)) then
        answer = .false.
        return
      end if
      n = node(n)%next
    end do
    answer = value(3) /= 0
    if (answer) answer = mod(distance, abs(value(3))) == 0
    if (is_known(1) .and. is_known(2)) answer = answer .and. distance <= abs(value(2) - value(1))
  end function is_reachable

end module iterations
