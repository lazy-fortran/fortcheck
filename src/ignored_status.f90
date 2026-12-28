! A status says whether something went wrong: the variable of stat= and similar specifiers, and an argument with a name such as ierr that
! a procedure only gives a value, or one that its contract names: !$fo must_use(count). It is ignored if the variable is used for nothing else, or if another status takes its place first.
! A name that begins with "ignored" says that this is meant. Procedures that clean up, such as file_remove, have no error that matters.
module ignored_status
  use contracts, only: contract, contract_count, c_must_use
  use fortstd_string, only: to_lower
  use fortran_tokens, only: source_text, token
  use messages, only: advise
  use tree, only: node, nodes, e_name, e_call
  use rule_numbers, only: r_function_subprogram, r_subroutine_subprogram, r_main_program, r_separate_module_subprogram, r_block, &
                          r_execution_part, r_assignment_stmt, r_call_stmt, r_return_stmt, r_exit_stmt, r_cycle_stmt, r_goto_stmt, &
                          r_computed_goto_stmt, r_arithmetic_if_stmt
  use symbols, only: symbol, symbols_used, types, s_variable, s_unknown, s_module, s_program, scope, b_integer, b_logical, b_derived, intent_out
  use references, only: interface_of
  use effects, only: list_arguments, argument_limit
  use unused_names, only: is_open, open_name, newest_open
  implicit none
  private
  public :: find_ignored_status, text_of

  logical, allocatable :: is_status(:)               ! node: a variable that gets a status
  logical, allocatable :: is_important(:)            ! symbol: named by must_use
  integer, allocatable :: uses(:)                    ! of a variable for something else

contains

  subroutine find_ignored_status(list)
    type(open_name), intent(in) :: list(:)           ! in lines that nobody reads here
    logical, allocatable :: is_given(:)
    integer :: n
    allocate (is_status(nodes), uses(symbols_used), is_important(symbols_used))
    is_important = .false.
    do n = 1, contract_count
      if (contract(n)%kind == c_must_use) is_important(node(contract(n)%expression)%symbol) = .true.
    end do
    is_status = .false.
    uses = 0
    do n = 1, nodes
      if (node(n)%kind == r_call_stmt) then          ! the result of a function says enough
        if (node(node(n)%child)%kind == e_call) call mark_arguments(node(n)%child)
      else if (node(n)%kind < e_name) then
        call mark_specifiers(n)
      end if
    end do
    allocate (is_given(nodes))
    is_given = .false.
    do n = 1, nodes                                  ! a value that is given is no use
      if (node(n)%kind == r_assignment_stmt .and. node(n)%child > 0) is_given(node(n)%child) = .true.
    end do
    do n = 1, nodes
      if (node(n)%kind /= e_name .or. node(n)%symbol == 0) cycle
      if (.not. is_status(n) .and. .not. is_given(n)) uses(node(n)%symbol) = uses(node(n)%symbol) + 1
    end do
    do n = 1, nodes
      select case (node(n)%kind)
      case (r_main_program, r_function_subprogram, r_subroutine_subprogram, r_separate_module_subprogram)
        if (node(n)%symbol > 0) call visit(n, n, list)
      end select
    end do
  end subroutine find_ignored_status

  subroutine mark_arguments(n)
    integer, intent(in) :: n
    integer :: actual(argument_limit), dummy(argument_limit), count, i, procedure
    logical :: is_free
    if (node(n)%symbol == 0) return
    if (symbol(node(n)%symbol)%kind == s_unknown) return
    procedure = interface_of(node(n)%symbol)
    if (procedure == 0) return
    is_free = cleans_up(node(n)%symbol)
    call list_arguments(n, procedure, actual, dummy, count)
    do i = 1, count
      if (.not. is_important(dummy(i))) then
        if (is_free .or. symbol(dummy(i))%intent /= intent_out .or. symbol(dummy(i))%rank > 0) cycle
        if (.not. says_status(dummy(i))) cycle
      end if
      is_status(actual(i)) = node(actual(i))%kind == e_name
    end do
  end subroutine mark_arguments

  subroutine mark_specifiers(n)
    integer, intent(in) :: n
    integer :: child, value
    child = node(n)%child
    do while (child > 0)
      value = node(child)%child
      if (node(child)%kind > 0 .and. node(child)%kind < e_name .and. value > 0) then
        if (node(value)%kind == e_name .and. node(value)%token > node(child)%token) then
          select case (text_of(node(child)%token))
          case ('stat', 'iostat')
            is_status(value) = node(value)%token == node(child)%token + 2
          end select
        end if
      end if
      child = node(child)%next
    end do
  end subroutine mark_specifiers

  function cleans_up(s) result(answer)               ! the name of a procedure
    integer, intent(in) :: s
    logical :: answer
    character(len=*), parameter :: words(9) = [character(len=7) :: 'remove', 'delete', 'unlink', 'free', 'release', 'destroy', &
                                               'cancel', 'cleanup', 'close']
    character(len=:), allocatable :: name
    integer :: i
    answer = .false.
    if (symbol(s)%token == 0) return
    name = text_of(symbol(s)%token)
    do i = 1, size(words)
      if (index(name, trim(words(i))) > 0) answer = .true.
    end do
  end function cleans_up

  function says_status(s) result(answer)             ! the name of a dummy argument
    integer, intent(in) :: s
    logical :: answer
    character(len=:), allocatable :: name
    integer :: base
    answer = .false.
    if (symbol(s)%token == 0 .or. symbol(s)%type == 0) return
    base = types(symbol(s)%type)%base
    if (base /= b_integer .and. base /= b_logical .and. base /= b_derived) return
    name = text_of(symbol(s)%token)
    select case (name)
    case ('ios', 'ier', 'err', 'error', 'stat', 'ok', 'success', 'rc')
      answer = .true.
    case ('info')                                    ! also the name of a record about something
      answer = base == b_integer
    case default
      answer = index(name, 'ierr') > 0 .or. index(name, 'iostat') > 0 .or. index(name, 'status') > 0
    end select
  end function says_status

  recursive subroutine visit(n, unit, list)
    integer, intent(in) :: n, unit
    type(open_name), intent(in) :: list(:)
    integer :: child
    child = node(n)%child
    do while (child > 0)
      select case (node(child)%kind)
      case (r_main_program, r_function_subprogram, r_subroutine_subprogram, r_separate_module_subprogram)      ! has its own turn
      case default
        if (is_status(child)) call check(child, unit, list)
        call visit(child, unit, list)
      end select
      child = node(child)%next
    end do
    if (node(n)%kind == r_block .or. node(n)%kind == r_execution_part) call find_lost(n)
  end subroutine visit

  subroutine check(n, unit, list)
    integer, intent(in) :: n, unit
    type(open_name), intent(in) :: list(:)
    integer :: s, name
    s = node(n)%symbol
    if (s == 0) return
    if (uses(s) > 0 .or. .not. is_own(s) .or. is_meant(s)) return
    name = symbol(s)%name
    if (name <= size(newest_open)) then
      if (is_open(newest_open(name), unit, list)) return
    end if
    call advise(node(n)%token, '[ignored-status] nobody looks at this status')
    is_status(n) = .false.                           ! reported once
  end subroutine check

  function is_own(s) result(answer)                  ! lost when the procedure ends
    integer, intent(in) :: s
    logical :: answer
    integer :: place, owner
    answer = .false.
    if (symbol(s)%kind /= s_variable .or. symbol(s)%argument > 0 .or. symbol(s)%is_pointer .or. symbol(s)%is_target) return
    place = symbol(s)%scope
    do while (scope(place)%is_block)
      place = scope(place)%outer
    end do
    owner = scope(place)%owner
    if (owner == 0) return
    if (symbol(s)%is_saved .and. symbol(owner)%kind /= s_program) return
    answer = symbol(owner)%kind /= s_module .and. symbol(owner)%result /= s
  end function is_own

  function is_meant(s) result(answer)
    integer, intent(in) :: s
    logical :: answer
    answer = index(text_of(symbol(s)%token), 'ignored') == 1
  end function is_meant

  subroutine find_lost(list)                         ! the next statement with the variable gives it another status
    integer, intent(in) :: list
    integer :: n, i, first, second
    n = node(list)%child
    do while (n > 0)
      call find_status(n, first)
      if (first > 0) then
        i = node(n)%next
        do while (i > 0)
          if (has(i, node(first)%symbol) .or. has_jump(i)) exit
          i = node(i)%next
        end do
        if (i > 0) then
          call find_status(i, second)
          if (second > 0) then
            if (node(second)%symbol == node(first)%symbol .and. .not. is_read(i, second)) &
              call advise(node(first)%token, '[ignored-status] nobody looks at this status before the next one takes its place')
          end if
        end if
      end if
      n = node(n)%next
    end do
  end subroutine find_lost

  subroutine find_status(n, found)                   ! in a simple statement. 0: none
    integer, intent(in) :: n
    integer, intent(out) :: found
    integer :: child, argument
    found = 0
    child = node(n)%child
    if (node(n)%kind == r_call_stmt) child = node(child)%child
    do while (child > 0)
      argument = child
      if (node(child)%kind /= e_name) argument = node(child)%child
      if (argument > 0) then
        if (is_status(argument)) then
          if (node(argument)%symbol > 0) then
            if (.not. is_meant(node(argument)%symbol)) found = argument
          end if
        end if
      end if
      child = node(child)%next
    end do
  end subroutine find_status

  recursive function has(n, s) result(answer)        ! the variable s
    integer, intent(in) :: n, s
    logical :: answer
    integer :: child
    answer = node(n)%kind == e_name .and. node(n)%symbol == s
    child = node(n)%child
    do while (child > 0 .and. .not. answer)
      answer = has(child, s)
      child = node(child)%next
    end do
  end function has

  recursive function has_jump(n) result(answer)      ! perhaps to where somebody looks at it
    integer, intent(in) :: n
    logical :: answer
    integer :: child
    select case (node(n)%kind)
    case (r_return_stmt, r_exit_stmt, r_cycle_stmt, r_goto_stmt, r_computed_goto_stmt, r_arithmetic_if_stmt)
      answer = .true.
    case default
      answer = .false.
    end select
    child = node(n)%child
    do while (child > 0 .and. .not. answer)
      answer = has_jump(child)
      child = node(child)%next
    end do
  end function has_jump

  recursive function is_read(n, place) result(answer)            ! the variable of the node place stands elsewhere in n too
    integer, intent(in) :: n, place
    logical :: answer
    integer :: child
    answer = n /= place .and. node(n)%kind == e_name .and. node(n)%symbol == node(place)%symbol
    child = node(n)%child
    do while (child > 0 .and. .not. answer)
      answer = is_read(child, place)
      child = node(child)%next
    end do
  end function is_read

  function text_of(t) result(text)
    integer, intent(in) :: t
    character(len=:), allocatable :: text
    integer :: i
    allocate (character(len=token(t)%length) :: text)
    do i = 1, len(text)
      text(i:i) = source_text%c(token(t)%place + i - 1)
    end do
    text = to_lower(text)
  end function text_of

end module ignored_status
