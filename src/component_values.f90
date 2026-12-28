! Components of variables that are used without a value: the variable has values for others, but nothing before the use can have given
! one to this. What a procedure reads in every call before it gives a value is found in its text, also through the procedures it
! calls. So it is a mistake too if one procedure has to run before another one and does not. The same holds for pointers whose state is
! asked for before they have one, for variables that a call should have given a value, for groups that are written, and for variables
! of modules that get a value nowhere.
module component_values
  use buffers, only: buffer, open_buffer, put_text
  use effects, only: argument_limit, base_of, body, effect, effect_on, effect_record, fills, first_effect, is_certain_call, is_outside, &
                     last_of, list_arguments, moved_path, reads, owner_of, parent_of, path_of, path_with, variable_of
  use expressions, only: op_and, op_or, operator_at
  use fortran_tokens, only: spelling, token, k_name
  use intrinsics, only: i_associated, i_transfer, intrinsic, x_nothing
  use messages, only: advise, note
  use names, only: put_name
  use references, only: interface_of
  use rule_numbers, only: r_arithmetic_if_stmt, r_assignment_stmt, r_call_stmt, r_case_construct, r_common_stmt, r_computed_goto_stmt, &
                          r_concurrent_header, r_cycle_stmt, r_data_stmt, r_do_construct, r_else_if_stmt, r_entry_stmt, &
                          r_equivalence_stmt, r_error_stop_stmt, r_execution_part, r_exit_stmt, r_goto_stmt, r_if_construct, r_if_stmt, &
                          r_if_then_stmt, r_include_stmt, r_internal_subprogram_part, r_loop_control, r_namelist_stmt, r_output_item, &
                          r_print_stmt, r_return_stmt, r_stop_stmt, r_volatile_stmt, r_write_stmt, r_read_stmt, r_namelist_group_object, r_bind_stmt, &
                          r_language_binding_spec, r_type_declaration_stmt
  use symbols, only: access_private, entry, scope, s_group, s_module, intent_in, symbol, symbols_used, types, b_any, b_derived, b_unknown, intent_out, s_component, s_program, s_variable
  use tree, only: child_of_kind, node, e_alternate, e_binary, e_call, e_choice, e_element, e_images, e_implied_do, e_intrinsic, &
                  e_member, e_name, e_named, e_part, e_substring
  use value_flow, only: is_inquiry
  implicit none
  private
  public :: find_component_mistakes

  type :: need_record
    integer :: path                                  ! read in every call before the procedure can have given it a value
    logical :: is_state                              ! only whether the pointer is associated
    integer :: next                                  ! of the same procedure
  end type need_record
  type(need_record), allocatable :: need(:)
  integer :: needs
  integer, allocatable :: first_need(:)              ! of each procedure
  integer, allocatable :: progress(:)                ! 0: its needs are not known yet, 1: they are looked for, 2: known

  logical, allocatable :: is_hidden(:)               ! names that also get values in places that are not followed
  logical, allocatable :: is_shared(:)               ! variables that get values in a procedure inside
  logical, allocatable :: is_passed(:)               ! variables that an earlier call in this procedure could have given a value
  integer, allocatable :: group(:), member(:)        ! of namelist: each group with each of its variables
  integer, allocatable :: read_groups(:)
  integer, parameter :: by_statement = 1, by_call = 2, by_group = 3
  integer, allocatable :: reported(:)                ! paths
  integer :: last_report                             ! token
  integer :: owner                                   ! the procedure whose text is followed
  logical :: is_first                                ! its needs are looked for, so only what every call reaches counts. Else its mistakes

contains

  ! After find_effects. open_names: of variables whose values can also come from elsewhere
  subroutine find_component_mistakes(open_names)
    integer, intent(in) :: open_names(:)
    integer :: s, e, variable, i
    allocate (is_passed(symbols_used), group(0), member(0), read_groups(0))
    allocate (need(1000), first_need(symbols_used), progress(symbols_used), is_shared(symbols_used), reported(0))
    allocate (is_hidden(size(spelling%first)), source=.false.)
    needs = 0
    last_report = 0
    first_need = 0
    progress = 0
    is_shared = .false.
    is_hidden(pack(open_names, open_names <= size(is_hidden))) = .true.
    call hide_names(1)
    do i = 1, size(group)
      if (any(read_groups == group(i))) is_hidden(symbol(member(i))%name) = .true.
    end do
    do s = 1, symbols_used
      if (body(s) == 0) cycle
      e = first_effect(s)
      do while (e > 0)
        variable = variable_of(effect(e)%path)
        if (iand(effect(e)%bits, fills) > 0 .and. is_outside(variable, s)) is_shared(variable) = .true.
        e = effect(e)%next
      end do
    end do
    do s = 1, symbols_used
      if (body(s) > 0) call find_needs(s)
    end do
    is_first = .false.
    do s = 1, symbols_used
      if (body(s) == 0) cycle
      owner = s
      is_passed = .false.
      call follow_body(s)
    end do
    call find_never_given()
  end subroutine find_component_mistakes

  recursive subroutine hide_names(n)                 ! all that stand in statements which share storage or give values in other ways
    integer, intent(in) :: n
    integer :: child, t, own_group
    select case (node(n)%kind)
    case (r_namelist_stmt)
      child = node(n)%child
      own_group = 0
      do while (child > 0)
        if (node(child)%kind /= r_namelist_group_object) then
          own_group = node(child)%symbol
        else if (own_group > 0 .and. node(node(child)%child)%symbol > 0) then
          group = [group, own_group]
          member = [member, node(node(child)%child)%symbol]
        end if
        child = node(child)%next
      end do
    case (r_read_stmt)
      if (group_of(n) > 0) read_groups = [read_groups, group_of(n)]
    case (r_common_stmt, r_equivalence_stmt, r_data_stmt, r_volatile_stmt, r_bind_stmt)
      do t = node(n)%token, node(n)%behind - 1
        if (token(t)%kind == k_name) is_hidden(token(t)%value) = .true.
      end do
    case default
      if (node(n)%kind == r_type_declaration_stmt) then
        if (contains_kind(n, is_binding)) then       ! C gives them values
          do t = node(n)%token, node(n)%behind - 1
            if (token(t)%kind == k_name) is_hidden(token(t)%value) = .true.
          end do
        end if
      end if
      child = node(n)%child
      do while (child > 0)
        if (node(child)%kind < e_name) call hide_names(child)
        child = node(child)%next
      end do
    end select
  end subroutine hide_names

  pure logical function is_binding(kind)
    integer, intent(in) :: kind
    is_binding = kind == r_language_binding_spec
  end function is_binding

  function group_of(n) result(s)                     ! that a statement reads or writes, 0: none
    integer, intent(in) :: n
    integer :: s, child, value
    s = 0
    child = node(n)%child
    do while (child > 0 .and. s == 0)
      value = child
      do while (value > 0 .and. s == 0)              ! below nodes of the syntax
        if ((node(value)%kind == e_name .or. node(value)%kind == 0) .and. node(value)%symbol > 0) then
          if (symbol(node(value)%symbol)%kind == s_group) s = node(value)%symbol
        end if
        if (node(value)%kind >= e_name) exit
        value = node(value)%child
      end do
      child = node(child)%next
    end do
  end function group_of

  recursive subroutine find_needs(s)
    integer, intent(in) :: s
    integer :: outer_owner
    logical :: was_first
    if (progress(s) > 0) return
    progress(s) = 1
    outer_owner = owner
    was_first = is_first
    owner = s
    is_first = .true.
    call follow_body(s)
    owner = outer_owner
    is_first = was_first
    progress(s) = 2
  end subroutine find_needs

  ! ------ Statements

  recursive subroutine follow_body(s)
    integer, intent(in) :: s
    integer :: part
    part = child_of_kind(body(s), r_execution_part)
    if (part == 0) return
    if (.not. contains_kind(body(s), is_jump_anywhere)) call follow_list(node(part)%child)
  end subroutine follow_body

  recursive function contains_kind(n, is_wanted) result(answer)
    integer, intent(in) :: n
    interface
      pure logical function is_wanted(kind)
        integer, intent(in) :: kind
      end function is_wanted
    end interface
    logical :: answer
    integer :: child
    answer = is_wanted(node(n)%kind)
    child = node(n)%child
    do while (child > 0 .and. .not. answer)
      if (node(child)%kind < e_name .and. node(child)%kind /= r_internal_subprogram_part) answer = contains_kind(child, is_wanted)
      child = node(child)%next
    end do
  end function contains_kind

  pure logical function is_jump_anywhere(kind)       ! the order of the text is not that of the program
    integer, intent(in) :: kind
    is_jump_anywhere = any(kind == [r_goto_stmt, r_computed_goto_stmt, r_arithmetic_if_stmt, r_entry_stmt, r_include_stmt])
  end function is_jump_anywhere

  pure logical function is_end(kind)                 ! what follows is perhaps not reached
    integer, intent(in) :: kind
    is_end = any(kind == [r_return_stmt, r_stop_stmt, r_error_stop_stmt, r_exit_stmt, r_cycle_stmt])
  end function is_end

  recursive subroutine follow_list(first)
    integer, intent(in) :: first
    integer :: n
    n = first
    do while (n > 0)
      if (node(n)%kind < e_name) call follow(n)
      if (is_first) then
        if (contains_kind(n, is_end)) return
      end if
      n = node(n)%next
    end do
  end subroutine follow_list

  recursive subroutine follow(n)
    integer, intent(in) :: n
    integer :: child
    child = node(n)%child
    if (child == 0) return
    select case (node(n)%kind)
    case (r_assignment_stmt)
      call read_indices(child)
      if (node(n)%symbol == 0) call read(node(child)%next)
    case (r_call_stmt)
      call read(child)
    case (r_if_stmt)
      call read(child)
      if (.not. is_first) call follow(node(child)%next)
    case (r_if_then_stmt, r_else_if_stmt)
      call read_expressions(child)
    case (r_if_construct)
      call follow(child)
      if (.not. is_first) call follow_list(node(child)%next)
    case (r_case_construct)
      call read_expressions(node(child)%child)
      if (.not. is_first) call follow_list(node(child)%next)
    case (r_do_construct)
      call follow_control(child_of_kind(child, r_loop_control))
      if (.not. is_first) call follow_list(node(child)%next)
    case (r_print_stmt, r_write_stmt)
      call read_group(n)
      do while (child > 0)
        if (node(child)%kind == r_output_item) call read_expressions(node(child)%child)
        child = node(child)%next
      end do
    case default
      if (.not. is_first) call follow_list(child)
    end select
  end subroutine follow

  subroutine read_group(n)                           ! write (unit, nml=group)
    integer, intent(in) :: n
    integer :: i, own_group
    if (size(group) == 0) return
    own_group = group_of(n)
    do i = 1, size(group)
      if (group(i) == own_group) call read_path(path_with(0, member(i)), node(n)%token, by_group, .false.)
    end do
  end subroutine read_group

  recursive subroutine follow_control(control)       ! i = 1, n or while (a)
    integer, intent(in) :: control
    integer :: child
    if (control == 0) return
    if (child_of_kind(control, r_concurrent_header) > 0) return
    child = node(control)%child
    if (child == 0) return
    if (node(child)%next > 0) child = node(child)%next
    call read_expressions(child)
  end subroutine follow_control

  recursive subroutine read_expressions(first)       ! and leave out names of constructs
    integer, intent(in) :: first
    integer :: n
    n = first
    do while (n > 0)
      if (node(n)%kind >= e_name) call read(n)
      n = node(n)%next
    end do
  end subroutine read_expressions

  ! ------ Expressions

  recursive subroutine read(n)                       ! its value is needed
    integer, intent(in) :: n
    integer :: child
    if (n == 0) return
    child = node(n)%child
    select case (node(n)%kind)
    case (e_name, e_member, e_element, e_part, e_substring, e_images)
      if (base_of(n) > 0) then
        call read_indices(n)
        call read_path(path_of(n), node(n)%token, by_statement, .false.)
      else
        call read_expressions(child)
      end if
    case (e_binary)
      call read(child)
      if (is_first .and. (operator_at(node(n)%token) == op_and .or. operator_at(node(n)%token) == op_or)) return
      call read(node(child)%next)
    case (e_choice)
      call read(child)
      if (.not. is_first) call read_expressions(node(child)%next)
    case (e_implied_do, e_alternate)                 ! perhaps without a round
    case (e_call)
      call read_call(n)
    case (e_intrinsic)
      call read_intrinsic(n)
    case default
      call read_expressions(child)
    end select
  end subroutine read

  recursive subroutine read_indices(n)               ! of a variable, but not its value
    integer, intent(in) :: n
    integer :: part
    if (base_of(n) == 0) then
      call read(n)
      return
    end if
    part = n
    do while (node(part)%kind /= e_name)
      if (node(part)%kind /= e_member) call read_expressions(node(node(part)%child)%next)
      part = node(part)%child
    end do
  end subroutine read_indices

  recursive subroutine read_intrinsic(n)
    integer, intent(in) :: n
    integer :: argument, i
    i = node(n)%symbol
    if (i == 0) return
    if (intrinsic(i)%result == x_nothing) return
    argument = node(node(n)%child)%next
    if (argument == 0) return
    if (i == i_associated) then
      call read_indices(value_of(argument))
      call read_path(path_of(value_of(argument)), node(value_of(argument))%token, by_statement, .true.)
    else if (is_inquiry(i)) then
      call read_indices(value_of(argument))
      call read_expressions(node(argument)%next)
    else if (i == i_transfer) then                   ! only the type of the second one counts
      call read(argument)
    else
      call read_expressions(argument)
    end if
  end subroutine read_intrinsic

  function value_of(argument) result(n)              ! behind name =
    integer, intent(in) :: argument
    integer :: n
    n = argument
    if (node(n)%kind == e_named) n = node(n)%child
  end function value_of

  recursive subroutine read_call(n)
    integer, intent(in) :: n
    integer :: actual(argument_limit), dummy(argument_limit), count, i, argument, procedure, e, next, variable, at
    argument = node(node(n)%child)%next
    do while (argument > 0)
      if (value_of(argument) > 0) call read_indices(value_of(argument))
      argument = node(argument)%next
    end do
    if (.not. is_certain_call(n)) return
    procedure = interface_of(node(n)%symbol)
    call find_needs(procedure)
    call list_arguments(n, procedure, actual, dummy, count)
    e = first_need(procedure)
    do while (e > 0)
      next = need(e)%next                            ! the list can move
      variable = variable_of(need(e)%path)
      at = findloc(dummy(:count), variable, 1)
      if (at > 0) then
        if (path_of(actual(at)) > 0) &
          call read_path(moved_path((need(e)%path), path_with(0, variable), path_of(actual(at))), node(actual(at))%token, &
                         by_call, (need(e)%is_state))
      else if (is_outside(variable, procedure)) then
        call read_path((need(e)%path), node(n)%token, by_call, (need(e)%is_state))
      end if
      e = next
    end do
    if (is_first) return
    do i = 1, count
      if ((symbol(dummy(i))%intent /= intent_in .or. symbol(dummy(i))%is_target) .and. .not. symbol(dummy(i))%is_value .and. node(actual(i))%kind == e_name) &
        is_passed(node(actual(i))%symbol) = .true.
    end do
  end subroutine read_call

  ! ------ Values

  subroutine read_path(p, at, way, is_state)
    integer, intent(in) :: p, at                     ! at: token
    integer, intent(in) :: way                       ! by_statement, by_call, by_group
    logical, intent(in) :: is_state
    type(effect_record) :: before
    integer :: s
    if (p == 0) return
    if (.not. is_plain(p, is_state)) return
    before = effect_on(owner, p)
    if (before%fill <= at) return
    s = variable_of(p)
    if (is_first) then
      if (symbol(s)%argument > 0 .or. is_outside(s, owner)) call add_need(p, is_state)
      return
    end if
    if (.not. starts_empty(s, is_state .and. parent_of(p) == 0)) return
    if (way /= by_group .and. .not. is_state .and. .not. is_passed(s)) then      ! a variable without any value is found by value_flow
      if (parent_of(p) == 0) return
      before = effect_on(owner, path_with(0, s))
      if (before%fill > at) return
    end if
    if (at == last_report .or. any(reported == p)) return
    last_report = at
    reported = [reported, p]
    call report(p, at, way, is_state)
  end subroutine read_path

  subroutine add_need(p, is_state)
    integer, intent(in) :: p
    logical, intent(in) :: is_state
    integer :: e, last
    if (body(owner_of(variable_of(p))) == 0) return  ! of a module: which procedure has run before is not known
    e = first_need(owner)
    last = 0
    do while (e > 0)
      if (need(e)%path == p) return
      last = e
      e = need(e)%next
    end do
    if (needs == size(need)) need = [need, need]
    needs = needs + 1
    need(needs) = need_record(p, is_state, 0)
    if (last > 0) then
      need(last)%next = needs
    else
      first_need(owner) = needs
    end if
  end subroutine add_need

  function is_plain(p, is_state) result(answer)      ! without a value until a statement gives one to it
    integer, intent(in) :: p
    logical, intent(in) :: is_state
    logical :: answer
    integer :: i, s
    s = last_of(p)
    answer = .false.
    if (symbol(s)%type == 0) return
    if (is_state .neqv. symbol(s)%is_pointer) return
    if (.not. is_state .and. any(types(symbol(s)%type)%base == [b_derived, b_any, b_unknown])) return
    if (symbol(s)%start > 0 .or. symbol(s)%elements == 0) return
    i = p
    do while (parent_of(i) > 0)
      s = last_of(i)
      if (symbol(s)%kind /= s_component .or. symbol(s)%start > 0 .or. symbol(s)%is_allocatable .or. symbol(s)%is_procedure .or. &
          (symbol(s)%is_pointer .and. i /= p)) return
      i = parent_of(i)
      if (.not. is_simple_type(symbol(last_of(i))%type)) return
    end do
    answer = .true.
  end function is_plain

  function is_simple_type(type) result(answer)       ! derived, with all components in its own text
    integer, intent(in) :: type
    logical :: answer
    integer :: s
    answer = .false.
    if (type == 0) return
    if (types(type)%base /= b_derived) return
    s = types(type)%symbol
    answer = symbol(s)%parent == 0 .and. .not. symbol(s)%is_incomplete
  end function is_simple_type

  function starts_empty(s, can_point) result(answer) ! the variable has no value when the procedure begins
    integer, intent(in) :: s
    logical, intent(in) :: can_point
    logical :: answer
    answer = .false.
    if (symbol(s)%kind /= s_variable .or. is_outside(s, owner) .or. is_shared(s) .or. is_hidden(symbol(s)%name)) return
    if (scope(symbol(s)%scope)%is_block) return      ! perhaps a name for another variable, as in select type
    if (symbol(s)%argument > 0 .and. symbol(s)%intent /= intent_out) return
    if (symbol(s)%is_saved .and. symbol(owner)%kind /= s_program) return
    if (symbol(s)%is_pointer .and. .not. can_point) return
    answer = .not. ( symbol(s)%is_target .or. symbol(s)%start > 0 .or. symbol(s)%corank > 0 .or. &
                    symbol(s)%is_fixed .or. types(symbol(s)%type)%is_class)
  end function starts_empty

  subroutine find_never_given()                      ! variables of modules
    integer :: s, e, variable, i
    integer, allocatable :: known(:)                 ! paths
    logical :: has_program
    has_program = .false.
    do s = 1, symbols_used
      if (body(s) > 0) has_program = has_program .or. symbol(s)%kind == s_program
    end do
    allocate (known(0))
    do s = 1, symbols_used
      if (body(s) == 0) cycle
      e = first_effect(s)
      do while (e > 0)
        i = effect(e)%path
        variable = variable_of(i)
        if (iand(effect(e)%bits, reads) > 0 .and. body(owner_of(variable)) == 0 .and. symbol(variable)%token > 0) then
          if (.not. any(known == i)) then
            known = [known, i]
            if (has_program .and. is_plain(i, .false.) .and. .not. is_given_somewhere(i)) call report_never(i, variable)
          end if
        end if
        e = effect(e)%next
      end do
    end do
  end subroutine find_never_given

  subroutine report_never(p, s)
    integer, intent(in) :: p, s
    if (is_hidden(symbol(s)%name) .or. symbol(s)%is_pointer .or. symbol(s)%is_allocatable .or. symbol(s)%is_target .or. &
        symbol(s)%start > 0 .or. symbol(s)%corank > 0 .or. symbol(s)%is_address .or. symbol(s)%is_fixed) return
    if (symbol(scope(symbol(s)%scope)%owner)%kind /= s_module) return
    if (any(reported == path_with(0, s))) return
    reported = [reported, path_with(0, s)]
    if (is_private(s)) then
      call note(symbol(s)%token, name_of(p)//' is read, but no statement gives it a value')
    else                                             ! perhaps in a file that is missing here
      call advise(symbol(s)%token, '[never-set] '//name_of(p)//' is read, but no statement gives it a value')
    end if
  end subroutine report_never

  function is_private(s) result(answer)              ! nothing outside of the module can use the variable
    integer, intent(in) :: s
    logical :: answer
    integer :: e
    answer = .false.
    e = scope(symbol(s)%scope)%first
    do while (e > 0)
      if (entry(e)%symbol == s) answer = entry(e)%access == access_private
      e = entry(e)%next
    end do
  end function is_private

  function is_given_somewhere(p) result(answer)
    integer, intent(in) :: p
    logical :: answer
    type(effect_record) :: all
    integer :: s
    answer = .true.
    do s = 1, symbols_used
      if (body(s) == 0) cycle
      all = effect_on(s, p)
      if (all%fill < huge(0)) return
    end do
    answer = .false.
  end function is_given_somewhere

  subroutine report(p, at, way, is_state)
    integer, intent(in) :: p, at, way
    logical, intent(in) :: is_state
    if (is_state .and. way == by_call) then
      call note(at, 'the call asks for the state of the pointer '//name_of(p)//', which is neither associated nor null here')
    else if (is_state) then
      call note(at, 'the pointer '//name_of(p)//' is neither associated nor null here')
    else if (way == by_group) then
      call note(at, 'the group is written with '//name_of(p)//', which has no value here')
    else if (way == by_call) then
      call note(at, 'the call reads '//name_of(p)//', which has no value here')
    else if (parent_of(p) == 0) then
      call note(at, 'has no value here')
    else
      call note(at, name_of(p)//' has no value here')
    end if
  end subroutine report

  function name_of(p) result(name)                   ! a%b%c
    integer, intent(in) :: p
    character(len=:), allocatable :: name
    type(buffer) :: text
    integer :: i
    call open_buffer(text, 100)
    call put_components(p, text)
    allocate (character(len=text%length) :: name)
    do i = 1, text%length
      name(i:i) = text%c(i)
    end do
  end function name_of

  recursive subroutine put_components(p, text)       ! a%b%c
    integer, intent(in) :: p
    type(buffer), intent(inout) :: text
    if (parent_of(p) > 0) then
      call put_components(parent_of(p), text)
      call put_text(text, '%')
    end if
    call put_name(text, spelling, symbol(last_of(p))%name)
  end subroutine put_components

end module component_values
