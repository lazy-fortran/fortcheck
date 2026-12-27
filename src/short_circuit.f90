! `allocated(a) .and. a(1) > 0`: Fortran can read both parts in any order, also if the first one is false already. Found is a part that
! reads what the part in front of it guards: an argument, pointer or allocatable variable that is perhaps not there, an element of
! something with a compared size, or an element with a compared index.
module short_circuit
  use fortran_tokens, only: token, k_integer
  use messages, only: advise
  use tree, only: node, e_name, e_unary, e_binary, e_member, e_parentheses, e_element, e_part, e_substring, e_call, e_intrinsic
  use expressions, only: operator_at, w_not, op_and, op_or, op_equal, op_not_equal, op_less, op_less_equal, op_greater, &
                         op_greater_equal, op_add, op_subtract
  use intrinsics, only: i_allocated, i_associated, i_present, i_len, i_size, i_ubound, i_len_trim
  use symbols, only: symbol, s_variable
  implicit none
  private
  public :: find_short_circuits

  integer, parameter :: g_place = 1, g_size = 2, g_index = 3         ! what a guard is about

contains

  subroutine find_short_circuits(last)               ! last: node. Behind it are contracts, which nothing evaluates
    integer, intent(in) :: last
    integer :: n, op
    logical :: is_found
    do n = 1, last
      if (node(n)%kind == e_binary) then
        op = operator_at(node(n)%token)
        is_found = .false.
        if (op == op_and .or. op == op_or) call check_guards(node(n)%child, node(node(n)%child)%next, op, is_found)
      end if
    end do
  end subroutine find_short_circuits

  recursive subroutine check_guards(a, b, op, is_found)              ! a: the part in front
    integer, intent(in) :: a, b, op
    logical, intent(inout) :: is_found
    integer :: child, own, other
    logical :: is_below                              ! the guard says that its left side is smaller
    if (is_found) return
    child = node(a)%child
    select case (node(a)%kind)
    case (e_parentheses)
      call check_guards(child, b, op, is_found)
    case (e_unary)
      if (token(node(a)%token)%value == w_not) call check_guards(child, b, op_and + op_or - op, is_found)
    case (e_intrinsic)
      if (is_question(a)) then
        child = node(child)%next
        if (child > 0) call find_use(b, child, g_place, is_found)
      end if
    case (e_binary)
      own = operator_at(node(a)%token)
      if (own == op) then
        call check_guards(child, b, op, is_found)
        call check_guards(node(child)%next, b, op, is_found)
      else if (own == op_less .or. own == op_less_equal .or. own == op_greater .or. own == op_greater_equal) then
        other = node(child)%next
        is_below = (own == op_less .or. own == op_less_equal) .eqv. op == op_and
        call check_side(child, b, is_below .or. is_number(other), is_found)
        call check_side(other, b, .not. is_below .or. is_number(child), is_found)
      else if (own == op_equal .or. own == op_not_equal) then
        call check_side(child, b, .false., is_found)
        call check_side(node(child)%next, b, .false., is_found)
      end if
    end select
  end subroutine check_guards

  recursive subroutine check_side(a, b, is_limit, is_found)          ! of a comparison. is_limit: it can keep an index within its bounds:
                                                                     ! i <= n or i > 0, but not i > first
    integer, intent(in) :: a, b
    logical, intent(in) :: is_limit
    logical, intent(inout) :: is_found
    integer :: i, op
    if (is_found) return
    select case (node(a)%kind)
    case (e_parentheses)
      call check_side(node(a)%child, b, is_limit, is_found)
    case (e_binary)
      op = operator_at(node(a)%token)
      if (op == op_add .or. op == op_subtract) then
        call check_side(node(a)%child, b, is_limit, is_found)
        call check_side(node(node(a)%child)%next, b, is_limit, is_found)
      end if
    case (e_intrinsic)
      i = node(a)%symbol
      if (i == i_len .or. i == i_size .or. i == i_ubound .or. i == i_len_trim) &
        call find_use(b, node(node(a)%child)%next, g_size, is_found)
    case (e_name, e_member)
      if (is_limit .and. node(a)%rank == 0) call find_use(b, a, g_index, is_found)
    end select
  end subroutine check_side

  function is_number(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    answer = token(node(n)%token)%kind == k_integer .and. node(n)%child == 0
  end function is_number

  function is_question(n) result(answer)             ! whether something is there
    integer, intent(in) :: n
    logical :: answer
    answer = node(n)%kind == e_intrinsic .and. &
             (node(n)%symbol == i_allocated .or. node(n)%symbol == i_associated .or. node(n)%symbol == i_present)
  end function is_question

  recursive subroutine find_use(n, guarded, guard, is_found)
    integer, intent(in) :: n, guarded, guard
    logical, intent(inout) :: is_found
    integer :: child, i
    logical :: is_hit
    if (is_found) return
    child = node(n)%child
    is_hit = .false.
    if (node(n)%kind == e_element .or. node(n)%kind == e_part .or. node(n)%kind == e_substring) then
      if (guard == g_size) is_hit = is_same(child, guarded)
      if (guard == g_index) is_hit = has_part(node(child)%next, guarded)
    end if
    if (guard == g_place) is_hit = is_same(n, guarded)
    if (is_hit) then
      is_found = .true.
      i = n
      do while (node(i)%kind /= e_name .and. node(i)%child > 0)
        i = node(i)%child
      end do
      call advise(node(i)%token, '[short-circuit] can be read although the condition in front of it is false')
      return
    end if
    do while (child > 0)
      ! whether something is there can be asked of all, and a procedure can get what is not there
      if (.not. ((is_question(n) .or. node(n)%kind == e_call) .and. is_same(child, guarded))) &
        call find_use(child, guarded, guard, is_found)
      child = node(child)%next
    end do
  end subroutine find_use

  recursive function has_part(first, wanted) result(answer)          ! in this node, its parts or the nodes behind it
    integer, intent(in) :: first, wanted
    logical :: answer
    integer :: n
    answer = .false.
    n = first
    do while (n > 0 .and. .not. answer)
      answer = is_same(n, wanted)
      if (.not. answer) answer = has_part(node(n)%child, wanted)
      n = node(n)%next
    end do
  end function has_part

  recursive function is_same(a, b) result(answer)    ! the same variable, component or element
    integer, intent(in) :: a, b
    logical :: answer
    integer :: i, k
    answer = .false.
    if (node(a)%kind /= node(b)%kind) return
    if (node(a)%kind == e_name) then
      answer = node(a)%symbol > 0 .and. node(a)%symbol == node(b)%symbol
      if (answer) answer = symbol(node(a)%symbol)%kind == s_variable
      return
    end if
    if (token(node(a)%token)%kind /= token(node(b)%token)%kind .or. token(node(a)%token)%value /= token(node(b)%token)%value) return
    i = node(a)%child
    k = node(b)%child
    if (node(a)%kind == e_member .and. i > 0 .and. k > 0) then
      if (is_same(i, k)) answer = token(node(node(i)%next)%token)%value == token(node(node(k)%next)%token)%value
      return
    end if
    do while (i > 0 .and. k > 0)
      if (.not. is_same(i, k)) return
      i = node(i)%next
      k = node(k)%next
    end do
    answer = i == 0 .and. k == 0
  end function is_same

end module short_circuit
