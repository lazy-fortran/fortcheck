! Loops that go through memory in steps: a(i, j) lies beside a(i + 1, j), so the loop of i belongs inside. Reported are loops that can
! change places: nothing stands between them, the bounds of one do not depend on the other, and the statements inside do nothing whose
! order somebody sees.
module loop_order
  use, intrinsic :: iso_fortran_env, only: int64
  use index_flow, only: find_constant
  use messages, only: advise
  use parallel_regions, only: is_in_tree, variable_of_loop
  use tree, only: node, e_name, e_element, e_call
  use rule_numbers, only: r_do_construct, r_loop_control, r_block, r_call_stmt, r_read_stmt, r_write_stmt, r_print_stmt, r_exit_stmt, &
                          r_cycle_stmt, r_return_stmt, r_goto_stmt, r_stop_stmt, r_error_stop_stmt
  use statements_meaning, only: child_of_kind
  implicit none
  private
  public :: find_loop_order

  integer, parameter :: small = 1000                 ! rounds that nobody waits for
  integer, parameter :: depth_limit = 10
  integer :: around(depth_limit), depth              ! variables of the loops around the inner one
  integer :: inner                                   ! its variable
  integer :: in_steps, in_order                      ! arrays that the inner loop goes through

contains

  subroutine find_loop_order(last_node)              ! after open_regions
    integer, intent(in) :: last_node
    integer :: n
    do n = 1, last_node
      if (node(n)%kind /= r_do_construct) cycle
      if (.not. is_in_tree(n)) cycle
      call check_nest(n)
    end do
  end subroutine find_loop_order

  subroutine check_nest(outer)
    integer, intent(in) :: outer
    integer :: loop, next
    integer(int64) :: count
    depth = 0
    loop = outer
    count = rounds_of(loop)
    do
      next = only_loop_in(loop)
      if (next == 0 .or. depth == depth_limit) exit
      if (variable_of_loop(loop) == 0 .or. variable_of_loop(next) == 0) return
      depth = depth + 1
      around(depth) = variable_of_loop(loop)
      if (has_name_of(child_of_kind(node(next)%child, r_loop_control), .true.)) return
      count = min(count*rounds_of(next), huge(1)*1_int64)
      loop = next
    end do
    if (depth == 0 .or. count <= small) return
    inner = variable_of_loop(loop)
    in_steps = 0
    in_order = 0
    if (is_fixed(node(node(loop)%child)%next)) return
    if (in_steps > 0 .and. in_order == 0) &
      call advise(node(child_of_kind(node(loop)%child, r_loop_control))%token, &
                  '[loop-order] goes through memory in steps, faster as an outer loop')
  end subroutine check_nest

  function rounds_of(loop) result(count)             ! many if not known
    integer, intent(in) :: loop
    integer(int64) :: count, first, last
    integer :: control
    logical :: is_known, both
    count = small + 1
    control = child_of_kind(node(loop)%child, r_loop_control)
    if (control == 0) return
    control = node(control)%child
    if (control == 0) return
    if (node(control)%kind /= e_name .or. node(control)%next == 0) return
    control = node(control)%next
    if (node(control)%next == 0) return
    call find_constant(control, first, is_known)
    call find_constant(node(control)%next, last, both)
    if (is_known .and. both) count = min(count, abs(last - first) + 1)
  end function rounds_of

  function only_loop_in(loop) result(inside)         ! 0: also other statements, or none
    integer, intent(in) :: loop
    integer :: inside
    inside = node(node(loop)%child)%next
    if (inside == 0) return
    if (node(inside)%kind == r_block) inside = node(inside)%child
    if (inside == 0) return
    if (node(inside)%kind /= r_do_construct .or. node(inside)%next > 0) inside = 0
  end function only_loop_in

  recursive function has_name_of(n, is_around) result(answer)    ! of the loops around, or of the inner one
    integer, intent(in) :: n
    logical, intent(in) :: is_around
    logical :: answer
    integer :: child
    answer = .false.
    if (n == 0) return
    if (node(n)%kind == e_name) then
      if (is_around) answer = any(around(:depth) == node(n)%symbol)
      if (.not. is_around) answer = node(n)%symbol == inner
    end if
    child = node(n)%child
    do while (child > 0 .and. .not. answer)
      answer = has_name_of(child, is_around)
      child = node(child)%next
    end do
  end function has_name_of

  ! Counts the arrays, and finds what keeps the loops in their order
  recursive function is_fixed(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    integer :: child, index
    answer = .false.
    if (n == 0) return
    select case (node(n)%kind)
    case (r_do_construct, r_call_stmt, r_read_stmt, r_write_stmt, r_print_stmt, r_exit_stmt, r_cycle_stmt, r_return_stmt, &
          r_goto_stmt, r_stop_stmt, r_error_stop_stmt, e_call)         ! a call costs more than the way through memory
      answer = .true.
      return
    case (e_element)
      index = node(node(n)%child)%next
      if (index > 0) then
        if (node(index)%next > 0) then
          if (has_name_of(index, .false.)) then
            in_order = in_order + 1
          else if (has_name_of(index, .true.) .and. has_inner_behind(index)) then
            in_steps = in_steps + 1
          end if
        end if
      end if
    end select
    child = node(n)%child
    do while (child > 0 .and. .not. answer)
      answer = is_fixed(child)
      child = node(child)%next
    end do
  end function is_fixed

  function has_inner_behind(index) result(answer)
    integer, intent(in) :: index
    logical :: answer
    integer :: n
    answer = .false.
    n = node(index)%next
    do while (n > 0)
      if (has_name_of(n, .false.)) answer = .true.
      n = node(n)%next
    end do
  end function has_inner_behind

end module loop_order
