! Statements that no way leads to: they stand behind a jump, or behind a construct that is only left by jumps. Conditions do not count.
! Nothing is said if a line in front is in an #if: without that line, the way can be open.
module unreachable
  use fortran_tokens, only: statement, statement_of, token
  use fortcheck_input, only: FILE_START, LEFT_OUT
  use messages, only: advise
  use tree, only: node, nodes
  use rule_numbers, only: r_main_program, r_function_subprogram, r_subroutine_subprogram, r_separate_module_subprogram, &
                          r_execution_part, r_block, r_do_construct, r_if_construct, r_else_stmt, r_case_construct, r_case_stmt, &
                          r_select_type_construct, r_type_guard_stmt, r_select_rank_construct, r_select_rank_case_stmt, &
                          r_associate_construct, r_block_construct, r_critical_construct, r_change_team_construct, r_loop_control, &
                          r_exit_stmt, r_cycle_stmt, r_return_stmt, r_stop_stmt, r_error_stop_stmt, r_goto_stmt, &
                          r_arithmetic_if_stmt, r_format_stmt, r_data_stmt, r_entry_stmt, r_include_stmt
  use statements_meaning, only: child_of_kind
  implicit none
  private
  public :: find_unreachable

  character(len=:), allocatable :: text

contains

  subroutine find_unreachable(input)
    character(len=*), intent(in) :: input            ! the text of the program
    integer :: n
    logical :: goes_on
    text = input
    do n = 1, nodes
      select case (node(n)%kind)
      case (r_main_program, r_function_subprogram, r_subroutine_subprogram, r_separate_module_subprogram)
        if (node(n)%symbol > 0) call visit_list(child_of_kind(n, r_execution_part), goes_on)
      end select
    end do
  end subroutine find_unreachable

  recursive subroutine visit_list(list, goes_on)     ! goes_on: the statement behind the list can be reached
    integer, intent(in) :: list                      ! node with the statements, 0: none
    logical, intent(out) :: goes_on
    integer :: n, before
    logical :: is_reported
    goes_on = .true.
    is_reported = .false.
    if (list == 0) return
    n = node(list)%child
    before = n                                       ! the last statement that can be reached
    do while (n > 0)
      if (.not. goes_on) goes_on = is_entrance(n)
      if (goes_on) then
        before = n
        call visit(n, goes_on)
      else if (.not. is_reported .and. node(n)%kind /= r_format_stmt .and. node(n)%kind /= r_data_stmt) then
        if (.not. is_conditional(before)) call advise(node(n)%token, '[unreachable] no way leads here')
        is_reported = .true.
      end if
      n = node(n)%next
    end do
  end subroutine visit_list

  function is_entrance(n) result(answer)             ! perhaps reached by a jump
    integer, intent(in) :: n
    logical :: answer
    answer = node(n)%kind == r_entry_stmt .or. node(n)%kind == r_include_stmt .or. statement(statement_of(node(n)%token))%label > 0
  end function is_entrance

  function is_conditional(n) result(answer)          ! one of its lines is in an #if
    integer, intent(in) :: n
    logical :: answer
    integer :: first, last, finish, file
    answer = .false.
    first = token(node(n)%token)%place
    file = max(index(text(:first), new_line('a')//FILE_START//new_line('a'), back=.true.), 1)
    if (index(text(file:first), LEFT_OUT) == 0) return
    finish = token(node(n)%behind - 1)%place
    do while (first <= finish .and. .not. answer)
      last = index(text(first:)//new_line('a'), new_line('a')) + first - 2
      if (last >= first) answer = index(text(file:first), LEFT_OUT//trim(adjustl(text(first:last)))//new_line('a')) > 0
      first = last + 2
    end do
  end function is_conditional

  recursive subroutine visit(n, goes_on)
    integer, intent(in) :: n
    logical, intent(out) :: goes_on
    logical :: is_complete, is_left
    goes_on = .true.
    select case (node(n)%kind)
    case (r_exit_stmt, r_cycle_stmt, r_return_stmt, r_stop_stmt, r_error_stop_stmt, r_goto_stmt, r_arithmetic_if_stmt)
      goes_on = .false.
    case (r_block)
      call visit_list(n, goes_on)
    case (r_if_construct, r_case_construct, r_select_type_construct, r_select_rank_construct)
      call visit_blocks(n, is_complete, goes_on)
      goes_on = goes_on .or. .not. is_complete .or. has_exit(n, .true.)
    case (r_associate_construct, r_block_construct, r_critical_construct, r_change_team_construct)
      call visit_blocks(n, is_complete, goes_on)
      goes_on = goes_on .or. has_exit(n, .true.)
    case (r_do_construct)
      call visit_blocks(n, is_complete, is_left)
      goes_on = child_of_kind(node(n)%child, r_loop_control) > 0 .or. has_exit(n, .false.)
    end select
  end subroutine visit

  recursive subroutine visit_blocks(n, is_complete, goes_on)
    integer, intent(in) :: n
    logical, intent(out) :: is_complete              ! one of the blocks is chosen in any case
    logical, intent(out) :: goes_on                  ! behind at least one of them
    integer :: child
    logical :: is_passed
    is_complete = .false.
    goes_on = .false.
    child = node(n)%child
    do while (child > 0)
      select case (node(child)%kind)
      case (r_block)
        call visit_list(child, is_passed)
        goes_on = goes_on .or. is_passed
      case (r_else_stmt)
        is_complete = .true.
      case (r_case_stmt)
        if (node(node(child)%child)%child == 0) is_complete = .true.
      case (r_type_guard_stmt, r_select_rank_case_stmt)
        if (node(child)%child == 0) is_complete = .true.
      end select
      child = node(child)%next
    end do
  end subroutine visit_blocks

  recursive function has_exit(n, needs_name) result(answer)      ! perhaps to the end of the construct around n
    integer, intent(in) :: n
    logical, intent(in) :: needs_name                ! without one it leaves a loop inside or outside of the construct
    logical :: answer
    integer :: child
    answer = .false.
    if (node(n)%kind == r_exit_stmt) answer = .not. needs_name .or. child_of_kind(n, 0) > 0
    child = node(n)%child
    do while (child > 0 .and. .not. answer)
      answer = has_exit(child, needs_name .or. node(child)%kind == r_do_construct)
      child = node(child)%next
    end do
  end function has_exit

end module unreachable
