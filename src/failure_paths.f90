! Tests that always end as if all were well: they reach no error stop, no stop with a number and no call that ends the program like
! that. Nobody would hear of their failures. A library also stops, if its arguments are wrong. So only what is reached through the
! program itself and through helpers counts. A helper is a procedure with a name that says so, or in a module with such a name, or in a
! module that no other module uses. A procedure whose text is not there counts too, except for a C function whose names do not speak
! of an end.
module failure_paths
  use fortran_tokens, only: source_text, spelling, token, k_end, k_name, k_text
  use messages, only: advise
  use names, only: enter_text
  use tree, only: node, nodes, e_name, e_literal, e_member, e_call
  use references, only: interface_of, procedure_named
  use rule_numbers, only: r_main_program, r_program_stmt, r_function_subprogram, r_subroutine_subprogram, r_separate_module_subprogram, &
                          r_execution_part, r_stop_stmt, r_error_stop_stmt, r_stop_code, r_assignment_stmt, r_include_stmt, &
                          r_module, r_submodule, r_use_stmt, r_module_nature
  use statements_meaning, only: child_of_kind
  use symbols, only: symbol, symbols_used, scope, specific, types, global_scope, b_character, s_subroutine, s_function, s_generic, &
                     s_binding, s_unknown, s_module
  use unused_names, only: is_open, open_name, newest_open
  implicit none
  private
  public :: find_idle_programs

  integer, allocatable :: body(:)                    ! node with the text of a procedure or program, 0: none
  integer, allocatable :: newest(:), before(:)       ! the last procedure with a text or binding of a name, and the one with the same name
  logical, allocatable :: can_fail(:)                ! of each symbol
  logical, allocatable :: is_used(:)                 ! name of a module that another one uses
  integer, allocatable :: caller(:), called(:)       ! symbols
  integer :: calls
  integer :: w_bind, w_exit, w_abort

contains

  subroutine find_idle_programs(list)
    type(open_name), intent(in) :: list(:)           ! in lines that nobody reads here
    integer :: n, s, i, t, word(3)
    logical :: is_changed
    call enter_text(spelling, 'bind', w_bind)
    call enter_text(spelling, 'exit', w_exit)
    call enter_text(spelling, 'abort', w_abort)
    word = [0, w_exit, w_abort]
    call enter_text(spelling, 'stop', word(1))
    allocate (body(symbols_used), before(symbols_used), can_fail(symbols_used), newest(spelling%count), caller(1000), called(1000), &
              is_used(spelling%count))
    body = 0
    before = 0
    can_fail = .false.
    newest = 0
    calls = 0
    is_used = .false.
    do n = 1, nodes
      if (node(n)%kind == r_module .or. node(n)%kind == r_submodule) call find_uses(n)
    end do
    do n = 1, nodes
      if (is_unit(n)) body(node(n)%symbol) = n
    end do
    do s = 1, symbols_used
      if (body(s) == 0 .and. symbol(s)%kind /= s_binding) cycle
      if (symbol(s)%name == 0) cycle
      before(s) = newest(symbol(s)%name)
      newest(symbol(s)%name) = s
    end do
    do s = 1, symbols_used
      n = body(s)
      if (n == 0) cycle
      do i = 1, size(word)
        if (word(i) > size(newest_open)) cycle
        if (is_open(newest_open(word(i)), n, list)) can_fail(s) = is_helper(s)
      end do
      if (is_helper(s)) call follow(child_of_kind(n, r_execution_part), s)
    end do
    is_changed = .true.
    do while (is_changed)
      is_changed = .false.
      do i = calls, 1, -1
        if (can_fail(caller(i)) .or. .not. can_fail(called(i))) cycle
        can_fail(caller(i)) = .true.
        is_changed = .true.
      end do
    end do
    do n = 1, nodes
      if (node(n)%kind /= r_main_program .or. node(n)%symbol == 0) cycle      ! 0: the parser has tried it and gone back
      if (can_fail(node(n)%symbol)) cycle
      t = node(n)%token
      i = child_of_kind(n, r_program_stmt)
      if (i > 0) t = node(node(i)%child)%token
      call advise(t, '[cannot-fail] ends without an error in all cases')
    end do
  end subroutine find_idle_programs

  recursive subroutine find_uses(n)
    integer, intent(in) :: n
    integer :: child
    child = node(n)%child
    if (node(n)%kind == r_use_stmt) then
      if (node(child)%kind == r_module_nature) child = node(child)%next
      is_used(token(node(child)%token)%value) = .true.
      return
    end if
    do while (child > 0)
      if (node(child)%kind < e_name) call find_uses(child)
      child = node(child)%next
    end do
  end subroutine find_uses

  function is_helper(s) result(answer)               ! or a part of a program
    integer, intent(in) :: s
    logical :: answer
    integer :: owner
    answer = .true.
    owner = s
    do while (symbol(owner)%scope /= global_scope .and. symbol(owner)%kind /= s_module)
      if (says_test(symbol(owner)%token)) return
      if (scope(symbol(owner)%scope)%owner == 0) return
      owner = scope(symbol(owner)%scope)%owner
    end do
    if (symbol(owner)%kind /= s_module) return
    answer = says_test(symbol(owner)%token)
    if (.not. is_used(symbol(owner)%name)) answer = .true.
  end function is_helper

  function says_test(t) result(answer)
    integer, intent(in) :: t                         ! 0: none
    logical :: answer
    character(len=*), parameter :: words(10) = [character(len=7) :: 'test', 'check', 'assert', 'expect', 'verify', 'require', 'exit', &
                                                'fail', 'fatal', 'abort']
    integer :: i
    answer = .false.
    if (t == 0) return
    do i = 1, size(words)
      if (index(text_of(t), trim(words(i))) > 0) answer = .true.
    end do
  end function says_test

  function is_unit(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    select case (node(n)%kind)
    case (r_main_program, r_function_subprogram, r_subroutine_subprogram, r_separate_module_subprogram)
      answer = node(n)%symbol > 0
    case default
      answer = .false.
    end select
  end function is_unit

  recursive subroutine follow(n, unit)               ! unit: the symbol of the program or procedure
    integer, intent(in) :: n, unit
    integer :: child
    if (n == 0) return
    child = node(n)%child
    select case (node(n)%kind)
    case (r_error_stop_stmt, r_include_stmt)         ! a file that is missing
      can_fail(unit) = .true.
    case (r_stop_stmt)
      child = child_of_kind(n, r_stop_code)
      if (child > 0) child = node(child)%child
      if (child > 0) then
        if (types(node(child)%type)%base /= b_character .and. .not. is_zero(child)) can_fail(unit) = .true.
      end if
      child = node(n)%child
    case (e_call)
      if (node(n)%symbol == 0) then
        can_fail(unit) = .true.
      else if (symbol(node(n)%symbol)%kind == s_unknown .and. symbol(node(n)%symbol)%token == 0) then      ! known to the compiler
        if (symbol(node(n)%symbol)%name == w_abort) can_fail(unit) = .true.
        if (symbol(node(n)%symbol)%name == w_exit .and. node(child)%next > 0) then
          if (.not. is_zero(node(child)%next)) can_fail(unit) = .true.
        end if
      else                                           ! the name in front stands for all procedures of a generic name
        if (node(child)%kind == e_member) call follow(node(child)%child, unit)
        if (node(child)%kind == e_name .or. node(child)%kind == e_member) child = node(child)%next
      end if
    end select
    if ((node(n)%kind == e_name .or. node(n)%kind == e_member .or. node(n)%kind == e_call .or. node(n)%kind == r_assignment_stmt) &
        .and. node(n)%symbol > 0) call add_use(node(n)%symbol, unit)
    do while (child > 0)
      call follow(child, unit)
      child = node(child)%next
    end do
  end subroutine follow

  recursive subroutine add_use(s, unit)              ! a call, or a name that is passed or assigned
    integer, intent(in) :: s, unit
    integer :: i, target
    select case (symbol(s)%kind)
    case (s_unknown)
      if (symbol(s)%token > 0) can_fail(unit) = .true.
    case (s_generic)
      i = symbol(s)%first_specific
      do while (i > 0)
        target = specific(i)%symbol
        if (target == 0) target = procedure_named(specific(i)%scope, specific(i)%name)
        if (target > 0 .and. target /= s) call add_use(target, unit)
        i = specific(i)%next
      end do
    case (s_binding)                                 ! perhaps the one of an extension of the type
      i = newest(symbol(s)%name)
      do while (i > 0)
        if (is_same_or_later(i, s)) then
          target = interface_of(i)
          if (target > 0 .and. .not. symbol(i)%is_deferred) then
            if (symbol(target)%kind == s_subroutine .or. symbol(target)%kind == s_function) call add_use(target, unit)
          end if
        end if
        i = before(i)
      end do
    case (s_subroutine, s_function)
      if (body(s) > 0) then
        call add_call(unit, s)
      else if (symbol(s)%argument == 0 .and. .not. symbol(s)%is_abstract .and. .not. symbol(s)%is_pointer) then
        call find_text(s, unit)
      end if
    end select
  end subroutine add_use

  function is_same_or_later(b, a) result(answer)     ! b: a or a binding with its name in an extension of the type
    integer, intent(in) :: a, b
    logical :: answer
    integer :: type
    answer = .false.
    if (symbol(b)%kind /= s_binding) return
    type = scope(symbol(b)%scope)%owner
    do while (type > 0 .and. .not. answer)
      answer = type == scope(symbol(a)%scope)%owner
      type = symbol(type)%parent
    end do
  end function is_same_or_later

  subroutine find_text(s, unit)                      ! in a submodule or behind the other files
    integer, intent(in) :: s, unit
    integer :: i
    logical :: is_found
    if (symbol(s)%name == 0) return
    is_found = .false.
    i = newest(symbol(s)%name)
    do while (i > 0)
      if (body(i) > 0 .and. (symbol(s)%is_module_procedure .or. symbol(i)%scope == global_scope)) then
        call add_call(unit, i)
        is_found = .true.
      end if
      i = before(i)
    end do
    if (.not. is_found) can_fail(unit) = can_fail(unit) .or. .not. is_harmless(s)
  end subroutine find_text

  function is_harmless(s) result(answer)             ! a C function without exit or abort in its names
    integer, intent(in) :: s
    logical :: answer
    integer :: t
    answer = .false.
    t = symbol(s)%token
    if (t == 0) return
    if (says_end(t)) return
    do while (token(t)%kind /= k_end)
      if (token(t)%kind == k_name .and. token(t)%value == w_bind) answer = .true.
      if (token(t)%kind == k_text .and. answer) then
        if (says_end(t)) then
          answer = .false.
          return
        end if
      end if
      t = t + 1
    end do
  end function is_harmless

  function says_end(t) result(answer)
    integer, intent(in) :: t
    logical :: answer
    character(len=:), allocatable :: text
    text = text_of(t)
    answer = index(text, 'exit') > 0 .or. index(text, 'abort') > 0
  end function says_end

  function is_zero(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    answer = .false.
    if (node(n)%kind == e_literal) answer = verify(text_of(node(n)%token), '0') == 0
  end function is_zero

  function text_of(t) result(text)
    integer, intent(in) :: t
    character(len=:), allocatable :: text
    integer :: i
    allocate (character(len=token(t)%length) :: text)
    do i = 1, len(text)
      text(i:i) = source_text%c(token(t)%place + i - 1)
    end do
  end function text_of

  subroutine add_call(from, to)
    integer, intent(in) :: from, to
    if (calls == size(caller)) then
      caller = [caller, caller]
      called = [called, called]
    end if
    calls = calls + 1
    caller(calls) = from
    called(calls) = to
  end subroutine add_call

end module failure_paths
