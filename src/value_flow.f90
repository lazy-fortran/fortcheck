! Variables that are used without a value, and allocatable variables, pointers and optional arguments that are used when nothing is
! there. The statements of each procedure are followed in their order. For every variable the state has what is possible on the ways
! that lead to a statement. A mistake is reported if no way is left on which the use is right.
module value_flow
  use, intrinsic :: iso_fortran_env, only: int64
  use fortran_tokens, only: spelling, token, k_name, k_integer, k_end
  use names, only: enter_text
  use contracts, only: contract, contract_count, c_require, c_ensure, c_invariant, c_assume
  use contract_terms, only: open_contracts, next_contract, contracts_behind, bind, bind_all, unbind, actual_of, term_of, &
                            text_of_contract, b_requires, b_ensures
  use messages, only: note, advise
  use tree, only: node, nodes, e_name, e_unary, e_binary, e_member, e_section, e_named, e_implied_do, e_images, e_alternate, e_empty, &
                  e_parentheses, e_element, e_part, e_substring, e_call, e_intrinsic, e_structure, e_typed, e_choice
  use expressions, only: operator_at, w_not, op_and, op_or
  use rule_numbers, only: r_module, r_submodule, r_main_program, r_function_subprogram, r_subroutine_subprogram, &
                          r_separate_module_subprogram, r_module_subprogram_part, r_internal_subprogram_part, r_execution_part, &
                          r_block, r_if_stmt, r_if_construct, r_if_then_stmt, r_else_if_stmt, r_case_construct, &
                          r_case_stmt, r_select_type_construct, r_select_rank_construct, r_type_guard_stmt, &
                          r_select_rank_case_stmt, r_selector, r_do_construct, r_loop_control, r_concurrent_header, &
                          r_concurrent_control, r_forall_construct, r_forall_stmt, r_where_construct, r_where_stmt, &
                          r_where_construct_stmt, r_masked_elsewhere_stmt, r_associate_construct, r_association, &
                          r_block_construct, r_critical_construct, r_assignment_stmt, r_pointer_assignment_stmt, r_nullify_stmt, &
                          r_call_stmt, r_allocate_stmt, r_allocation, r_alloc_opt, r_deallocate_stmt, r_allocate_object, &
                          r_stop_stmt, r_error_stop_stmt, r_return_stmt, r_exit_stmt, r_cycle_stmt, r_goto_stmt, &
                          r_computed_goto_stmt, r_arithmetic_if_stmt, r_entry_stmt, r_common_stmt, r_equivalence_stmt, &
                          r_data_stmt, r_namelist_stmt, r_volatile_stmt, r_read_stmt, r_write_stmt, r_print_stmt, r_open_stmt, &
                          r_close_stmt, r_inquire_stmt, r_backspace_stmt, r_endfile_stmt, r_rewind_stmt, r_flush_stmt, &
                          r_wait_stmt, r_input_item, r_output_item, r_io_unit, r_type_declaration_stmt, r_specification_part, &
                          r_change_team_construct, r_include_stmt
  use symbols, only: symbol, symbols_used, types, entry, scope, s_variable, s_program, s_unknown, s_type, s_component, s_parameter, &
                     intent_in, intent_out, &
                     b_derived, b_character, b_any, b_unknown, b_nothing, b_procedure, is_procedure_kind, l_deferred
  use intrinsics, only: intrinsic, c_inquiry, x_nothing, i_allocated, i_associated, i_present, i_move_alloc, i_size, i_shape, &
                        i_lbound, i_ubound, i_len, i_transfer, i_null, i_trim, i_repeat
  use references, only: interface_of, dummy_number, n_kind, n_len
  use constant_values, only: is_control
  use transfers, only: is_given
  use tree, only: child_of_kind
  use linear_forms, only: form_record, open_forms
  use flow_state, only: number, variable_limit, count, own_count, variable, state, room, silent, is_dead, kill, &
                        get_state, set_state, join, join_at, add_from, form_place, is_strict, pointers, pointer_at, count_pointers, &
                        owner_of, set_owner, forget_owned
  use index_flow, only: find_bounds, is_aliased, find_constant, conditions, rounds, open_forms_of, is_counted, start_forms, forget_forms, &
                        form_of, keep_form, copy_forms, set_allocated, set_target, check_indices, is_impossible, learn, check_overflow, check_range, &
                        learn_case, open_round, start_round, has_certain_round, has_no_round, close_round, variable_at, leave_rounds
  use leaks, only: is_alone, is_given_back, taken_at
  implicit none
  private
  public :: find_value_mistakes, is_inquiry

  ! What is possible for a variable. Without one of the two marks for unknown the possibilities are complete
  integer, parameter :: no_value = 1, has_value = 2, value_unknown = 4
  integer, parameter :: is_absent = 8, is_there = 16, place_unknown = 32          ! allocated, associated or present
  integer, parameter :: is_given_by_caller = 64      ! the value of an argument, whatever it is
  integer, parameter :: is_gone = 128                ! a pointer whose memory was given back
  integer, parameter :: value_bits = 71, place_bits = 184

  integer :: w_volatile, w_asynchronous, w_mold, w_stat, w_errmsg, w_iomsg, w_unit, w_ieee_value

  logical, allocatable :: needs_value(:)             ! an argument whose value is used in every call
  logical, allocatable :: is_open(:)                 ! names that also stand in lines for OpenMP
  integer :: opened

  integer :: start(variable_limit)                   ! state at the beginning
  logical :: is_shared(variable_limit)               ! with procedures in this one
  logical :: is_named(variable_limit)                ! in namelist, common, equivalence and so on, which also give it values
  integer :: association(variable_limit)             ! token of the last p => a
  logical :: is_reported(variable_limit)             ! that its memory is lost
  logical :: is_followed                             ! nothing jumps in this procedure
  integer :: depth                                   ! of a statement in constructs
  logical :: has_subroutine_call                     ! that perhaps does not return
  logical :: is_masked                               ! in where: only some elements get a value
  integer :: branches                                ! around the statement: it is perhaps not reached
  logical :: can_be_left                             ! nor if the procedure ends or a loop is left before it
  integer :: owner                                   ! the procedure
  integer :: result, result_state                    ! number of the variable for the result, and what returns have left there

  ! The constructs around the statement
  integer, parameter :: level_limit = 100
  integer :: level
  integer :: construct_name(level_limit)
  logical :: is_loop(level_limit)
  logical :: is_counted_loop(level_limit)
  integer, allocatable :: leaving(:), repeating(:)   ! states at exit and cycle, one behind the other for each construct

contains

  ! After find_meaning. open_names: numbers of names whose values can also come from elsewhere
  subroutine find_value_mistakes(open_names)
    integer, intent(in) :: open_names(:)
    integer :: i, n
    call enter_text(spelling, 'volatile', w_volatile)
    call enter_text(spelling, 'asynchronous', w_asynchronous)
    call enter_text(spelling, 'mold', w_mold)
    call enter_text(spelling, 'stat', w_stat)
    call enter_text(spelling, 'errmsg', w_errmsg)
    call enter_text(spelling, 'iomsg', w_iomsg)
    call enter_text(spelling, 'unit', w_unit)
    call enter_text(spelling, 'ieee_value', w_ieee_value)
    allocate (number(symbols_used), needs_value(symbols_used))
    do i = 1, symbols_used
      number(i) = 0
      needs_value(i) = .false.
    end do
    call open_contracts()
    call find_bounds()
    opened = 0
    do i = 1, size(open_names)
      opened = max(opened, open_names(i))
    end do
    allocate (is_open(opened))
    do i = 1, opened
      is_open(i) = .false.
    end do
    do i = 1, size(open_names)
      is_open(open_names(i)) = .true.
    end do
    do i = 1, 0, -1                                  ! first to find what the procedures need
      silent = i
      n = node(1)%child
      do while (n > 0)
        call follow_unit(n)
        n = node(n)%next
      end do
    end do
  end subroutine find_value_mistakes

  function is_inquiry(i) result(answer)              ! the value of the first argument is not needed
    integer, intent(in) :: i
    logical :: answer
    answer = (intrinsic(i)%class == c_inquiry .and. i /= i_trim .and. i /= i_repeat) .or. needs_place(i)
  end function is_inquiry

  function needs_place(i) result(answer)             ! but it has to be allocated
    integer, intent(in) :: i
    logical :: answer
    answer = i == i_size .or. i == i_shape .or. i == i_lbound .or. i == i_ubound
  end function needs_place

  ! ------ Procedures

  recursive subroutine follow_unit(n)
    integer, intent(in) :: n
    integer :: part
    select case (node(n)%kind)
    case (r_module, r_submodule)
      call follow_parts(child_of_kind(n, r_module_subprogram_part))
    case (r_main_program, r_function_subprogram, r_subroutine_subprogram, r_separate_module_subprogram)
      part = child_of_kind(n, r_internal_subprogram_part)
      if (node(n)%symbol > 0) call follow_procedure(n, part)
      call follow_parts(part)
    end select
  end subroutine follow_unit

  recursive subroutine follow_parts(part)            ! behind contains, 0: none
    integer, intent(in) :: part
    integer :: n
    if (part == 0) return
    n = node(node(part)%child)%next
    do while (n > 0)
      call follow_unit(n)
      n = node(n)%next
    end do
  end subroutine follow_parts

  subroutine follow_procedure(n, internal)
    integer, intent(in) :: n, internal
    integer :: body, s, i
    body = child_of_kind(n, r_execution_part)
    s = node(n)%symbol
    if (body == 0 .or. symbol(s)%inner == 0) return
    count = 0
    is_followed = .true.
    depth = 0
    call add_variables(symbol(s)%inner)
    result = symbol(s)%result
    if (result > 0) result = number(result)
    call prepare(child_of_kind(n, r_specification_part), symbol(s)%inner)
    call prepare(body, symbol(s)%inner)
    if (internal > 0) call find_shared(internal)
    own_count = count
    if (is_followed) call add_outside(body, symbol(s)%kind == s_program)
    if (is_followed .and. count > 0) then
      call find_pointers()
      allocate (state(room()), leaving(room()*level_limit), repeating(room()*level_limit))
      do i = 1, room()
        state(i) = 0
      end do
      do i = 1, count
        state(i) = start(i)
        call open_forms_of(i, is_named(i))
      end do
      state(count + 1) = 1
      call open_forms()
      call start_forms(1, count)
      level = 0
      rounds = 0
      branches = 0
      conditions = 0
      can_be_left = .false.
      result_state = 0
      has_subroutine_call = .false.
      is_masked = .false.
      owner = s
      call assume_all(next_contract(0, s, c_require))
      call follow(body)
      call leave_procedure(node(node(n)%last)%token)
      call check_result()
      deallocate (state, leaving, repeating)
    end if
    if (is_strict .and. silent == 0 .and. .not. is_followed) &
      call advise(node(n)%token, '[not-proven] nothing is known, because statements jump or a file is missing')
    do i = 1, count
      number(variable(i)) = 0
    end do
  end subroutine follow_procedure

  subroutine find_pointers()
    logical :: is_pointer(variable_limit)
    integer :: k
    do k = 1, count
      is_pointer(k) = symbol(variable(k))%is_pointer
      association(k) = 0
      is_reported(k) = .false.
    end do
    call count_pointers(is_pointer)
  end subroutine find_pointers

  subroutine check_result()
    integer :: s
    if (result == 0 .or. has_subroutine_call .or. silent > 0) return
    s = variable(result)
    if (symbol(s)%token == 0 .or. symbol(s)%is_pointer) return
    if (iand(result_state, place_bits) == is_absent) then
      call note(symbol(s)%token, 'the result of the function is never allocated')
    else if (iand(result_state, value_bits) == no_value) then
      call note(symbol(s)%token, 'the result of the function never gets a value')
    end if
  end subroutine check_result

  subroutine add_variables(place)                    ! of a scope
    integer, intent(in) :: place
    integer :: e, s
    e = scope(place)%first
    do while (e > 0)
      s = entry(e)%symbol
      if (symbol(s)%kind == s_variable .and. symbol(s)%scope == place .and. .not. symbol(s)%is_procedure .and. &
          number(s) == 0) call add_variable(s)
      e = entry(e)%next
    end do
  end subroutine add_variables

  recursive subroutine add_outside(n, is_program)    ! variables of modules and the host that are used in n
    integer, intent(in) :: n
    logical, intent(in) :: is_program                ! nothing was done before, so that nothing is allocated yet
    integer :: child, s
    child = node(n)%child
    do while (child > 0)
      s = node(child)%symbol
      if (node(child)%kind == e_name .and. s > 0) then
        if (symbol(s)%kind == s_variable .and. .not. symbol(s)%is_procedure .and. number(s) == 0) then
          call add_variable(s)
          if (number(s) > 0) then
            is_shared(count) = .not. scope(symbol(s)%scope)%is_block           ! the index of an implied loop
            is_named(count) = is_named(count) .or. is_aliased(s)
            call set_unknown(count, start(count))
            if (is_program .and. .not. is_named(count) .and. (symbol(s)%is_allocatable .or. symbol(s)%is_pointer) .and. &
                symbol(s)%start == 0 .and. symbol(s)%corank == 0) start(count) = value_unknown + is_absent
          end if
        end if
      end if
      call add_outside(child, is_program)
      child = node(child)%next
    end do
  end subroutine add_outside

  subroutine add_variable(s)
    integer, intent(in) :: s
    if (count == variable_limit) then
      is_followed = .false.
      return
    end if
    count = count + 1
    variable(count) = s
    number(s) = count
    is_shared(count) = .false.
    is_named(count) = .false.
    start(count) = state_of_value(s) + state_of_place(s)
    if (symbol(s)%name <= opened) then
      is_named(count) = is_open(symbol(s)%name)
    end if
    if (is_named(count)) call set_unknown(count, start(count))
  end subroutine add_variable

  subroutine set_unknown(k, bits)
    integer, intent(in) :: k
    integer, intent(inout) :: bits
    bits = value_unknown + is_there
    if (has_place(variable(k))) bits = value_unknown + place_unknown
  end subroutine set_unknown

  function state_of_value(s) result(bits)            ! when the procedure begins
    integer, intent(in) :: s
    integer :: bits
    bits = is_given_by_caller
    if (symbol(s)%argument > 0 .and. symbol(s)%intent /= intent_out .and. .not. symbol(s)%is_pointer .and. &
        .not. symbol(s)%is_allocatable) return
    bits = value_unknown
    if (symbol(s)%is_pointer .or. symbol(s)%is_target .or. is_kept(s) .or. symbol(s)%elements == 0) return
    if (symbol(s)%type == 0 .or. symbol(s)%corank > 0) return
    if (types(symbol(s)%type)%is_class .or. has_own_value(symbol(s)%type)) return
    if (symbol(s)%argument == 0 .or. symbol(s)%intent == intent_out) bits = no_value
  end function state_of_value

  function has_place(s) result(answer)               ! that can be absent
    integer, intent(in) :: s
    logical :: answer
    answer = symbol(s)%is_pointer .or. symbol(s)%is_allocatable .or. symbol(s)%is_optional
  end function has_place

  function state_of_place(s) result(bits)
    integer, intent(in) :: s
    integer :: bits
    bits = is_there
    if (.not. has_place(s)) return
    bits = place_unknown
    if (is_kept(s) .or. symbol(s)%is_optional .or. symbol(s)%corank > 0) return
    if (symbol(s)%argument == 0 .or. (symbol(s)%intent == intent_out .and. symbol(s)%is_allocatable)) bits = is_absent
  end function state_of_place

  function is_kept(s) result(answer)                 ! from an earlier call. A program is only called once
    integer, intent(in) :: s
    logical :: answer
    integer :: owner
    answer = symbol(s)%start > 0
    owner = scope(symbol(s)%scope)%owner
    if (symbol(s)%is_saved) answer = answer .or. symbol(owner)%kind /= s_program
  end function is_kept

  recursive function has_own_value(type) result(answer)          ! or cannot be seen from here
    integer, intent(in) :: type
    logical :: answer
    integer :: s, e, c
    logical :: is_empty
    answer = types(type)%base == b_any .or. types(type)%base == b_unknown
    if (types(type)%base /= b_derived) return
    s = types(type)%symbol
    answer = symbol(s)%kind /= s_type .or. symbol(s)%inner == 0 .or. symbol(s)%is_incomplete
    if (answer) return
    answer = symbol(s)%parent > 0
    e = scope(symbol(s)%inner)%first
    is_empty = .true.
    do while (e > 0 .and. .not. answer)
      c = entry(e)%symbol
      if (symbol(c)%kind == s_component) is_empty = .false.
      answer = symbol(c)%start > 0 .or. symbol(c)%is_allocatable .or. symbol(c)%is_pointer .or. symbol(c)%is_procedure
      if (symbol(c)%kind == s_component .and. .not. answer) answer = has_own_value(symbol(c)%type)
      e = entry(e)%next
    end do
    if (is_empty) answer = .true.
  end function has_own_value

  ! Variables with storage that is shared, and statements that jump
  recursive subroutine prepare(n, place)
    integer, intent(in) :: n, place
    integer :: child, inside
    if (n == 0) return
    inside = place
    select case (node(n)%kind)
    case (r_goto_stmt, r_computed_goto_stmt, r_arithmetic_if_stmt, r_entry_stmt, r_include_stmt)          ! a file that is missing
      is_followed = .false.
    case (r_read_stmt, r_write_stmt, r_open_stmt, r_close_stmt, r_inquire_stmt, r_backspace_stmt, r_endfile_stmt, r_rewind_stmt, &
          r_flush_stmt, r_wait_stmt)
      call find_jump(n)
      return
    case (r_call_stmt)
      child = node(node(n)%child)%child
      do while (child > 0)
        if (node(child)%kind == e_alternate) is_followed = .false.
        child = node(child)%next
      end do
      return
    case (r_common_stmt, r_equivalence_stmt, r_data_stmt, r_namelist_stmt, r_volatile_stmt)
      call open_variables(n, place)
      return
    case (r_type_declaration_stmt)
      if (has_volatile(n)) call open_variables(n, place)
      return
    case (r_block_construct)
      inside = node(n)%symbol
      if (inside > 0) call add_variables(inside)
    end select
    depth = depth + 1
    if (depth > level_limit) is_followed = .false.
    child = node(n)%child
    do while (child > 0)
      if (node(child)%kind > 0 .and. node(child)%kind < e_name) call prepare(child, inside)
      child = node(child)%next
    end do
    depth = depth - 1
  end subroutine prepare

  subroutine find_jump(n)                            ! err=10
    integer, intent(in) :: n
    integer :: child, value
    child = node(n)%child
    do while (child > 0)
      value = node(child)%child
      if (value > 0) then
        if (node(value)%kind == 0 .and. token(node(value)%token)%kind == k_integer) is_followed = .false.
      end if
      child = node(child)%next
    end do
  end subroutine find_jump

  function has_volatile(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    integer :: child
    answer = .false.
    child = node(n)%child
    do while (child > 0)
      if (node(child)%kind > 0) answer = answer .or. node(child)%token == node(child)%behind - 1 .and. &
                                         is_word(node(child)%token)
      child = node(child)%next
    end do
  end function has_volatile

  function is_word(t) result(answer)                 ! volatile or asynchronous
    integer, intent(in) :: t
    logical :: answer
    answer = .false.
    if (token(t)%kind == k_name) answer = token(t)%value == w_volatile .or. token(t)%value == w_asynchronous
  end function is_word

  subroutine open_variables(n, place)                ! all that n names
    integer, intent(in) :: n, place
    integer :: e, s, t, i
    e = scope(place)%first
    do while (e > 0)
      s = entry(e)%symbol
      if (number(s) > 0) then
        do t = node(n)%token, node(n)%behind - 1
          if (token(t)%kind == k_name .and. token(t)%value == entry(e)%name) then
            i = number(s)
            is_named(i) = .true.
            call set_unknown(i, start(i))
          end if
        end do
      end if
      e = entry(e)%next
    end do
  end subroutine open_variables

  recursive subroutine find_shared(n)                ! variables of this procedure in those behind contains
    integer, intent(in) :: n
    integer :: child
    child = node(n)%child
    do while (child > 0)
      if (node(child)%symbol > 0 .and. node(child)%kind == e_name) then
        if (number(node(child)%symbol) > 0) is_shared(number(node(child)%symbol)) = .true.
      end if
      call find_shared(child)
      child = node(child)%next
    end do
  end subroutine find_shared

  ! ------ States

  subroutine set_value(k, bits)
    integer, intent(in) :: k, bits
    if (is_dead()) return
    state(k) = iand(state(k), place_bits) + bits
    if (is_counted(k)) call forget_forms(k)
  end subroutine set_value

  subroutine set_place(k, bits)
    integer, intent(in) :: k, bits
    if (is_dead()) return
    state(k) = iand(state(k), value_bits) + bits
    call forget_owned(k)
  end subroutine set_place

  subroutine forget(k)
    integer, intent(in) :: k
    if (is_dead()) return
    call set_unknown(k, state(k))
    call forget_forms(k)
    if (has_place(variable(k))) call forget_owned(k)
  end subroutine forget

  subroutine forget_shared()                         ! a call can change them
    integer :: i
    do i = 1, count
      if (is_shared(i)) call forget(i)
    end do
  end subroutine forget_shared

  subroutine check_place(n, k)
    integer, intent(in) :: n, k
    integer :: s, bits
    bits = iand(state(k), place_bits)
    if (bits == 0 .or. iand(bits, is_there + place_unknown) > 0) then
      if (is_strict .and. silent == 0 .and. iand(bits, is_absent + is_gone + place_unknown) > 0) then
        call advise(node(n)%token, '[not-proven] perhaps not there')
        call set_place(k, is_there)                  ! the statements behind it are only reached if it is
      end if
      return
    end if
    s = variable(k)
    if (silent > 0) return
    if (iand(bits, is_gone) > 0) then
      call note(node(n)%token, 'points to memory that is gone here')
    else if (symbol(s)%is_allocatable) then
      call note(node(n)%token, 'not allocated here')
    else if (symbol(s)%is_pointer) then
      call note(node(n)%token, 'not associated here')
    else
      call note(node(n)%token, 'not present here')
    end if
    call forget(k)
  end subroutine check_place

  subroutine check_value(n, k)
    integer, intent(in) :: n, k
    call check_place(n, k)
    if (branches == 0 .and. .not. can_be_left .and. iand(state(k), value_bits) == is_given_by_caller) &
      needs_value(variable(k)) = .true.
    if (silent > 0 .or. iand(state(k), no_value) == 0) return
    if (iand(state(k), value_bits) /= no_value) then
      if (.not. is_strict) return
      call advise(node(n)%token, '[not-proven] perhaps has no value')
    else
      call note(node(n)%token, 'has no value here')
    end if
    call set_value(k, value_unknown)
  end subroutine check_value

  ! ------ Constructs

  subroutine open_construct(first, loop)             ! first: its first statement
    integer, intent(in) :: first
    logical, intent(in) :: loop
    integer :: name, i
    level = level + 1
    is_loop(level) = loop
    is_counted_loop(level) = .false.
    name = child_of_kind(first, 0)
    construct_name(level) = 0
    if (name > 0) then
      if (node(name)%token == node(first)%token) construct_name(level) = token(node(name)%token)%value
    end if
    do i = (level - 1)*room() + 1, level*room()
      leaving(i) = 0
      repeating(i) = 0
    end do
  end subroutine open_construct

  subroutine clear_construct()                       ! before a loop is followed again
    integer :: i
    do i = (level - 1)*room() + 1, level*room()
      leaving(i) = 0
      repeating(i) = 0
    end do
  end subroutine clear_construct

  subroutine close_construct()
    call add_from(leaving, level)
    level = level - 1
  end subroutine close_construct

  subroutine leave_construct(n)                      ! exit or cycle
    integer, intent(in) :: n
    integer :: name, i
    can_be_left = .true.
    name = child_of_kind(n, 0)
    if (name > 0) name = token(node(name)%token)%value
    i = level
    do while (i > 0)
      if (name == 0 .and. is_loop(i)) exit
      if (name > 0 .and. construct_name(i) == name) exit
      i = i - 1
    end do
    if (i > 0) then
      if (node(n)%kind == r_exit_stmt) then
        call join_at(leaving, i)
      else
        call join_at(repeating, i)
      end if
      if (is_loop(i)) then
        call leave_rounds(i)
      else
        call leave_rounds(0)
      end if
    end if
    call kill()
  end subroutine leave_construct

  subroutine leave_procedure(t)                      ! at the token t
    integer, intent(in) :: t
    call check_promises(t)
    call check_targets()
    call check_leaks()
    can_be_left = .true.
    call leave_rounds(0)
    if (result > 0) result_state = ior(result_state, state(result))
    call kill()
  end subroutine leave_procedure

  subroutine check_targets()                         ! pointers that others still see when the variables of the procedure are gone
    integer :: i, k, target
    if (is_dead() .or. silent > 0) return
    do i = 1, pointers
      k = pointer_at(i)
      target = owner_of(k)
      if (target == 0 .or. association(k) == 0) cycle
      if (.not. ends_with_procedure(target) .or. .not. is_seen_outside(k)) cycle
      call advise(association(k), '[dangling-pointer] the variable ends with the procedure, the pointer does not')
      association(k) = 0
    end do
  end subroutine check_targets

  subroutine check_leaks()                           ! the memory stays when the only pointer to it ends
    integer :: i, k, s, place
    if (is_dead() .or. silent > 0 .or. symbol(owner)%kind == s_program) return
    do i = 1, pointers
      k = pointer_at(i)
      s = variable(k)
      if (.not. is_only_way(k) .or. symbol(s)%scope /= symbol(owner)%inner .or. is_reported(k)) cycle
      place = iand(state(k), place_bits)
      if (place == is_there .or. (place == is_there + is_absent .and. .not. is_given_back(s))) then
        call advise(taken_at(s), '[leak] the pointer ends with the procedure, its memory does not')
        is_reported(k) = .true.
      end if
    end do
  end subroutine check_leaks

  subroutine check_lost(n)                           ! the pointer n gets other memory or none
    integer, intent(in) :: n
    integer :: k
    if (root_of(n) /= n .or. is_dead() .or. silent > 0) return
    k = number(node(n)%symbol)
    if (.not. is_only_way(k)) return
    if (iand(state(k), place_bits) == is_there) call advise(node(n)%token, '[leak] nothing points to the memory from before any more')
  end subroutine check_lost

  function is_only_way(k) result(answer)             ! to the memory that it has, if any
    integer, intent(in) :: k
    logical :: answer
    integer :: s
    s = variable(k)
    answer = k <= own_count .and. k /= result .and. .not. is_shared(k) .and. .not. is_named(k)
    if (answer) answer = is_alone(s) .and. symbol(s)%argument == 0 .and. .not. is_kept(s) .and. .not. symbol(s)%is_saved
  end function is_only_way

  function ends_with_procedure(k) result(answer)     ! the memory of k
    integer, intent(in) :: k
    logical :: answer
    integer :: s
    s = variable(k)
    answer = k <= own_count .and. symbol(s)%argument == 0 .and. .not. symbol(s)%is_pointer .and. .not. is_named(k)
    if (answer) answer = .not. is_kept(s) .and. .not. symbol(s)%is_saved
  end function ends_with_procedure

  function is_seen_outside(k) result(answer)
    integer, intent(in) :: k
    logical :: answer
    integer :: s
    s = variable(k)
    answer = k > own_count .or. k == result .or. is_kept(s) .or. (symbol(s)%argument > 0 .and. symbol(s)%intent /= intent_in)
  end function is_seen_outside

  ! The memory of k is given back: no pointer to it can be used any more
  subroutine lose_memory(k)
    integer, intent(in) :: k
    integer :: i, other, owner
    owner = owner_of(k)
    if (owner == 0) owner = k
    if (is_dead()) return
    if (owner /= k) then
      if (.not. symbol(variable(owner))%is_pointer) return
    end if
    do i = 1, pointers
      other = pointer_at(i)
      if (other == k .or. (other /= owner .and. owner_of(other) /= owner)) cycle
      state(other) = iand(state(other), value_bits) + is_gone
      call set_owner(other, 0)
    end do
  end subroutine lose_memory

  ! The variable whose memory n is a part of, 0: not known
  function owner_at(n) result(owner)
    integer, intent(in) :: n
    integer :: owner, part, root
    owner = 0
    root = root_of(n)
    if (root == 0 .or. is_dead()) return
    part = n
    do while (part /= root)
      if (node(part)%kind == e_member) then
        if (node(part)%symbol == 0) return
        if (symbol(node(part)%symbol)%is_pointer) return
      end if
      part = node(part)%child
    end do
    owner = number(node(root)%symbol)
    if (owner_of(owner) > 0) owner = owner_of(owner)
  end function owner_at

  recursive subroutine follow_list(first)
    integer, intent(in) :: first
    integer :: n
    n = first
    do while (n > 0)
      call follow_contracts(node(n)%token)
      call follow(n)
      if (node(n)%next == 0) call follow_contracts(first_token(node(n)%behind))
      n = node(n)%next
    end do
  end subroutine follow_list

  function first_token(t) result(first)              ! of the next statement
    integer, intent(in) :: t
    integer :: first
    first = t
    do while (token(first)%kind == k_end .and. first < size(token))
      first = first + 1
    end do
  end function first_token

  recursive subroutine follow(n)                     ! a statement or construct
    integer, intent(in) :: n
    integer :: child
    if (is_dead()) return
    child = node(n)%child
    select case (node(n)%kind)
    case (r_execution_part, r_block)
      call follow_list(child)
    case (r_if_stmt)
      call follow_if(n)
    case (r_if_construct)
      call open_construct(child, .false.)
      call follow_branches(child)
      call close_construct()
    case (r_case_construct, r_select_type_construct, r_select_rank_construct)
      call open_construct(child, .false.)
      call follow_choices(n)
      call close_construct()
    case (r_do_construct)
      call follow_loop(n)
    case (r_forall_construct)
      call follow_concurrent(node(child)%child, node(child)%next)
    case (r_forall_stmt)
      call follow_concurrent(child, node(child)%next)
    case (r_where_construct, r_where_stmt)
      call follow_where(n)
    case (r_associate_construct)
      call open_construct(child, .false.)
      call follow_associations(child)
      call follow_list(node(child)%next)
      call close_construct()
    case (r_block_construct)
      call open_construct(child, .false.)
      call follow_block(n)
      call close_construct()
    case (r_critical_construct, r_change_team_construct)
      call open_construct(child, .false.)
      call follow_list(child)
      call close_construct()
    case (r_exit_stmt, r_cycle_stmt)
      call leave_construct(n)
    case (r_stop_stmt, r_error_stop_stmt)
      call read_parts(n)
      call leave_rounds(0)
      call kill()
    case (r_return_stmt)
      call leave_procedure(node(n)%token)
    case default
      call follow_action(n)
    end select
  end subroutine follow

  recursive subroutine follow_unsure(n)              ! a statement or block that is perhaps not reached
    integer, intent(in) :: n
    branches = branches + 1
    conditions = conditions + 1
    call follow(n)
    conditions = conditions - 1
    branches = branches - 1
  end subroutine follow_unsure

  recursive subroutine follow_if_true(n, condition, is_first)    ! is_first: no other condition stands before it
    integer, intent(in) :: n, condition
    logical, intent(in) :: is_first
    logical :: is_certain
    is_certain = is_first .and. is_impossible(condition, .false.)
    call refine(condition, .true.)
    if (is_certain) conditions = conditions - 1
    call follow_unsure(n)
    if (is_certain) conditions = conditions + 1
  end subroutine follow_if_true

  recursive subroutine follow_if(n)
    integer, intent(in) :: n
    integer, allocatable :: before(:)
    call read_value(node(n)%child)
    call get_state(before)
    call follow_if_true(node(node(n)%child)%next, node(n)%child, .true.)
    call finish_branch(before, node(n)%child)
  end subroutine follow_if

  ! The state behind a branch without another one: that at its end or that before it with the condition not fulfilled
  subroutine finish_branch(before, condition)
    integer, intent(in) :: before(:), condition
    integer, allocatable :: after(:)
    call get_state(after)
    call set_state(before)
    call refine(condition, .false.)
    call join(after)
    call set_state(after)
  end subroutine finish_branch

  recursive subroutine follow_branches(first)        ! if () then, block, else if () then, block, else, block, end if
    integer, intent(in) :: first
    integer :: n, condition
    integer, allocatable :: before(:), after(:)
    logical :: is_first
    call get_state(after)
    call clear(after)
    n = first
    do while (n > 0)
      select case (node(n)%kind)
      case (r_if_then_stmt, r_else_if_stmt)
        condition = node(n)%child
        if (node(condition)%kind == 0) condition = node(condition)%next
        is_first = node(n)%kind == r_if_then_stmt
        if (is_first) then
          call read_value(condition)
        else if (.not. is_dead()) then
          call read_unsure(condition)
        end if
        call get_state(before)
        n = node(n)%next
        call follow_if_true(n, condition, is_first)
        call join(after)
        call set_state(before)
        call refine(condition, .false.)
      case (r_block)
        call follow_unsure(n)
      end select
      n = node(n)%next
    end do
    call join(after)
    call set_state(after)
  end subroutine follow_branches

  subroutine clear(copy)
    integer, intent(inout) :: copy(:)
    integer :: i
    do i = 1, count + 1
      copy(i) = 0
    end do
  end subroutine clear

  recursive subroutine follow_choices(n)             ! select case, select type, select rank
    integer, intent(in) :: n
    integer :: child, selector, value, choice
    integer, allocatable :: before(:), after(:)
    logical :: has_default, can_be
    child = node(n)%child
    value = 0
    choice = 0
    if (node(n)%kind == r_case_construct) then
      call read_parts(child)
      value = node(child)%child
      do while (value > 0)                           ! behind the name of the construct
        if (node(value)%kind >= e_name) exit
        value = node(value)%next
      end do
    else
      selector = child_of_kind(child, r_selector)
      selector = node(selector)%child
      if (node(n)%kind == r_select_rank_construct) then          ! it need not be there
        call pass_unknown(selector, 2)
      else
        call read_selector(selector)
      end if
    end if
    has_default = .false.
    call get_state(before)
    call get_state(after)
    call clear(after)
    child = node(child)%next
    do while (child > 0)
      select case (node(child)%kind)
      case (r_case_stmt)
        if (node(node(child)%child)%child == 0) has_default = .true.
        choice = child
      case (r_type_guard_stmt, r_select_rank_case_stmt)
        if (node(child)%child == 0) has_default = .true.
      case (r_block)
        call set_state(before)
        can_be = .true.
        if (value > 0 .and. choice > 0) call learn_case(value, choice, can_be)
        if (.not. can_be) call kill()
        call follow_unsure(child)
        call join(after)
      end select
      child = node(child)%next
    end do
    call set_state(before)
    if (.not. has_default .or. node(n)%kind /= r_case_construct) call join(after)
    call set_state(after)
  end subroutine follow_choices

  recursive subroutine follow_loop(n)
    integer, intent(in) :: n
    integer :: control, header, first
    control = child_of_kind(node(n)%child, r_loop_control)
    header = 0
    if (control > 0) header = child_of_kind(control, r_concurrent_header)
    call open_construct(node(n)%child, .true.)
    first = node(node(n)%child)%next
    if (header > 0) then
      call follow_concurrent(header, first)
      call add_from(repeating, level)
    else if (control == 0) then
      call repeat_loop(first, 0)
      call kill()                                    ! only exit leads out of it
    else if (node(node(control)%child)%next == 0) then
      call repeat_loop(first, node(control)%child)
      call refine(node(control)%child, .false.)
    else
      call follow_counted(node(control)%child, first)
    end if
    call close_construct()
  end subroutine follow_loop

  recursive subroutine follow_counted(name, first)   ! i = 1, n
    integer, intent(in) :: name, first
    integer :: bound
    integer, allocatable :: before(:)
    bound = node(name)%next
    do while (bound > 0)
      call read_value(bound)
      bound = node(bound)%next
    end do
    is_counted_loop(level) = .true.
    call open_counted(name, level)
    call give_value(name, .false.)
    if (has_round(name) .or. has_certain_round()) then
      call start_round(variable_at(name))
      call repeat_loop(first, 0)
    else if (.not. has_no_round()) then
      call get_state(before)
      call start_round(variable_at(name))
      branches = branches + 1
      call repeat_loop(first, 0)
      branches = branches - 1
      call join(before)
      call set_state(before)
    end if
    call close_round(variable_at(name))
  end subroutine follow_counted

  subroutine open_counted(name, place)               ! in front of = with the bounds behind it
    integer, intent(in) :: name, place
    integer :: first, last
    first = node(name)%next
    last = node(first)%next
    call open_round(first, last, node(last)%next, place)
  end subroutine open_counted

  function has_round(name) result(answer)            ! the statements in the loop are reached at least once
    integer, intent(in) :: name
    logical :: answer
    integer(int64) :: first, last
    logical :: is_known, both
    call find_constant(node(name)%next, first, is_known)
    call find_constant(node(node(name)%next)%next, last, both)
    answer = is_known .and. both .and. first <= last .and. node(node(node(name)%next)%next)%next == 0
  end function has_round

  ! With what the end of the loop brings to its beginning. The state behind it: before the condition is read, or without one at the end
  recursive subroutine repeat_loop(first, condition)
    integer, intent(in) :: first, condition          ! 0: no condition
    integer, allocatable :: before(:), old(:)
    logical :: is_same
    integer :: i
    if (is_dead()) return
    call get_state(before)
    is_same = .false.
    silent = silent + 1
    do while (.not. is_same)
      call follow_round(first, condition)
      allocate (old(room()))
      do i = 1, room()
        old(i) = before(i)
      end do
      call join(before)
      is_same = .true.
      do i = 1, room()
        if (old(i) /= before(i)) is_same = .false.
      end do
      deallocate (old)
      call set_state(before)
    end do
    silent = silent - 1
    call follow_round(first, condition)
    if (condition > 0) call set_state(before)
  end subroutine repeat_loop

  recursive subroutine follow_round(first, condition)
    integer, intent(in) :: first, condition
    call clear_construct()
    if (condition > 0) then
      call read_value(condition)
      call refine(condition, .true.)
      branches = branches + 1
    end if
    if (is_open_loop()) conditions = conditions + 1
    call follow_list(first)
    if (is_open_loop()) conditions = conditions - 1
    if (condition > 0) branches = branches - 1
    call add_from(repeating, level)
  end subroutine follow_round

  function is_open_loop() result(answer)        ! a loop without a count: later rounds are perhaps not reached
    logical :: answer
    answer = .not. is_counted_loop(level)
  end function is_open_loop

  recursive subroutine follow_concurrent(header, first)          ! perhaps no round at all
    integer, intent(in) :: header, first
    integer :: child, limit, last, opened_rounds, mask
    integer, allocatable :: before(:)
    call get_state(before)
    opened_rounds = 0
    mask = 0
    child = node(header)%child
    do while (child > 0)
      if (node(child)%kind == r_concurrent_control) then
        limit = node(node(child)%child)%next
        do while (limit > 0)
          call read_parts(limit)
          limit = node(limit)%next
        end do
        limit = node(node(child)%child)%next
        last = node(limit)%next
        opened_rounds = opened_rounds + 1
        if (node(last)%next > 0) then
          call open_round(node(limit)%child, node(last)%child, node(node(last)%next)%child, 0)
        else
          call open_round(node(limit)%child, node(last)%child, 0, 0)
        end if
        call forget_named(node(child)%token)
        call start_round(index_in(first, token(node(child)%token)%value))
      end if
      child = node(child)%next
    end do
    child = node(header)%child
    do while (child > 0)
      if (node(child)%kind >= e_name) then
        call read_value(child)
        call refine(child, .true.)
        mask = child
      end if
      child = node(child)%next
    end do
    branches = branches + 1
    if (mask > 0) conditions = conditions + 1
    call follow_list(first)
    if (mask > 0) conditions = conditions - 1
    branches = branches - 1
    do while (opened_rounds > 0)
      call close_round(0)
      opened_rounds = opened_rounds - 1
    end do
    call join(before)
    call set_state(before)
  end subroutine follow_concurrent

  recursive function index_in(first, name) result(k) ! the index of the loop is a variable of its own. 0: not used
    integer, intent(in) :: first, name
    integer :: k, n
    k = 0
    n = first
    do while (n > 0 .and. k == 0)
      if (node(n)%kind == e_name .and. node(n)%symbol > 0) then
        if (token(node(n)%token)%value == name .and. scope(symbol(node(n)%symbol)%scope)%is_block) k = number(node(n)%symbol)
      end if
      if (k == 0) k = index_in(node(n)%child, name)
      n = node(n)%next
    end do
  end function index_in

  subroutine forget_named(t)                         ! the index in the header has the name of a variable
    integer, intent(in) :: t
    integer :: i
    do i = 1, count
      if (symbol(variable(i))%name == token(t)%value) call forget_forms(i)
    end do
  end subroutine forget_named

  recursive subroutine follow_where(n)
    integer, intent(in) :: n
    integer :: child, mask
    logical :: was_masked
    was_masked = is_masked
    child = node(n)%child
    do while (child > 0)
      select case (node(child)%kind)
      case (r_where_construct_stmt, r_masked_elsewhere_stmt)
        mask = node(child)%child
        if (node(mask)%kind == 0) mask = node(mask)%next
        call read_value(mask)
      case default
        if (node(child)%kind >= e_name) then
          call read_value(child)
        else
          is_masked = .true.
          call follow_unsure(child)
          is_masked = was_masked
        end if
      end select
      child = node(child)%next
    end do
  end subroutine follow_where

  subroutine follow_associations(n)
    integer, intent(in) :: n
    integer :: child
    child = node(n)%child
    do while (child > 0)
      if (node(child)%kind == r_association) call read_selector(node(node(node(child)%child)%next)%child)
      child = node(child)%next
    end do
  end subroutine follow_associations

  subroutine read_selector(n)                        ! what is done with it under its other name is not followed
    integer, intent(in) :: n
    integer :: root
    root = root_of(n)
    if (root == 0) then
      call read_value(n)
      return
    end if
    call read_indices(n)
    call check_indices(n)
    call check_place(root, number(node(root)%symbol))
    call set_value(number(node(root)%symbol), value_unknown)
  end subroutine read_selector

  recursive subroutine follow_block(n)
    integer, intent(in) :: n
    integer :: e, k
    e = 0
    if (node(n)%symbol > 0) e = scope(node(n)%symbol)%first
    do while (e > 0)
      k = number(entry(e)%symbol)
      if (k > 0) then
        state(k) = start(k)
        state(form_place(k)) = 0
        call forget_owned(k)
        call start_forms(k, k)
      end if
      e = entry(e)%next
    end do
    k = node(node(n)%child)%next
    do while (k > 0)
      if (node(k)%kind == r_block .or. node(k)%kind == r_execution_part) call follow(k)
      k = node(k)%next
    end do
    e = 0
    if (node(n)%symbol > 0) e = scope(node(n)%symbol)%first
    do while (e > 0)                                 ! the variables of the block are gone
      k = number(entry(e)%symbol)
      if (k > 0) then
        if (ends_with_procedure(k)) call lose_memory(k)
      end if
      e = entry(e)%next
    end do
  end subroutine follow_block

  ! ------ Conditions

  recursive subroutine refine(n, truth)              ! what is known if the condition n has this value
    integer, intent(in) :: n
    logical, intent(in) :: truth
    integer :: op
    integer(int64) :: value
    logical :: is_known
    if (is_dead()) return
    call find_constant(n, value, is_known)
    if (is_known) then                               ! if (.false.)
      if ((value /= 0) .neqv. truth) call kill()
      return
    end if
    select case (node(n)%kind)
    case (e_parentheses)
      call refine(node(n)%child, truth)
    case (e_unary)
      if (token(node(n)%token)%value == w_not) call refine(node(n)%child, .not. truth)
    case (e_binary)
      op = operator_at(node(n)%token)
      if ((op == op_and .and. truth) .or. (op == op_or .and. .not. truth)) then
        call refine(node(n)%child, truth)
        call refine(node(node(n)%child)%next, truth)
      else if (is_impossible(n, truth)) then
        call kill()
      else
        call learn(n, truth)
      end if
    case (e_intrinsic)
      call refine_place(n, truth)
    end select
  end subroutine refine

  subroutine refine_place(n, truth)                  ! allocated (a), associated (a), present (a)
    integer, intent(in) :: n
    logical, intent(in) :: truth
    integer :: a, i, k, bits
    i = node(n)%symbol
    if (i /= i_allocated .and. i /= i_associated .and. i /= i_present) return
    a = node(node(n)%child)%next
    if (node(a)%kind /= e_name .or. (node(a)%next > 0 .and. .not. truth)) return
    if (node(a)%symbol == 0) return
    k = number(node(a)%symbol)
    if (k == 0) return
    if (symbol(node(a)%symbol)%is_optional .and. i /= i_present .and. .not. truth) return
    if (symbol(node(a)%symbol)%is_optional .and. i == i_present .and. truth .and. &
        (symbol(node(a)%symbol)%is_allocatable .or. symbol(node(a)%symbol)%is_pointer)) return
    bits = iand(state(k), place_bits)
    if (iand(bits, place_unknown + is_gone) > 0) bits = is_absent + is_there
    if (truth) bits = iand(bits, is_there)
    if (.not. truth) bits = iand(bits, is_absent)
    if (bits == 0) then
      call kill()
    else
      call set_place(k, bits)
    end if
  end subroutine refine_place

  ! ------ Values that are read

  recursive subroutine read_parts(n)                 ! all expressions in a statement or a part of it
    integer, intent(in) :: n
    integer :: child
    child = node(n)%child
    do while (child > 0)
      if (node(child)%kind >= e_name) then
        call read_value(child)
      else if (node(child)%kind > 0) then
        call read_parts(child)
      end if
      child = node(child)%next
    end do
  end subroutine read_parts

  recursive subroutine read_value(n)
    integer, intent(in) :: n
    integer :: child
    select case (node(n)%kind)
    case (e_name)
      if (node(n)%symbol == 0) return
      if (number(node(n)%symbol) > 0) call check_value(n, number(node(n)%symbol))
    case (e_member)
      child = node(n)%symbol
      if (child > 0) then
        if (symbol(child)%kind == s_parameter) return            ! known from the declaration
      end if
      if (token(node(n)%behind - 1)%value /= n_kind .and. token(node(n)%behind - 1)%value /= n_len) call read_value(node(n)%child)
    case (e_call)
      call read_call(n)
    case (e_intrinsic)
      call read_intrinsic(n)
    case (e_structure)
      call read_components(node(node(n)%child)%next)
    case (e_implied_do)
      call read_implied_do(n)
    case (e_typed, e_alternate)
    case (e_choice)
      call read_choice(n)
    case (e_element, e_substring)
      call check_indices(n)
      child = node(n)%child
      do while (child > 0)
        if (node(child)%kind >= e_name) call read_value(child)
        child = node(child)%next
      end do
    case (e_part)
      call check_indices(n)
      if (has_elements(n)) then
        call read_unsure(node(n)%child)
      else if (root_of(n) > 0) then
        call check_place(root_of(n), number(node(root_of(n))%symbol))
      end if
      call read_indices(n)
    case (e_binary)
      call read_value(node(n)%child)
      child = node(node(n)%child)%next
      if (operator_at(node(n)%token) == op_and .or. operator_at(node(n)%token) == op_or) then
        call read_second(node(n)%child, child, operator_at(node(n)%token) == op_and)
      else
        call read_value(child)
      end if
      call check_overflow(n)
    case default
      child = node(n)%child
      do while (child > 0)
        if (node(child)%kind >= e_name) call read_value(child)
        child = node(child)%next
      end do
    end select
  end subroutine read_value

  function has_elements(n) result(answer)            ! a(:), a(2:3). Not known for a(i:j)
    integer, intent(in) :: n
    logical :: answer
    integer :: child
    answer = .true.
    child = node(node(n)%child)%next
    do while (child > 0)
      if (node(child)%kind == e_section) then
        if (node(node(child)%child)%kind /= e_empty .or. node(node(node(child)%child)%next)%kind /= e_empty) then
          if (.not. is_constant_section(child)) then
            answer = .false.
          else if (is_zero(child)) then
            answer = .false.
          end if
        end if
      else if (node(child)%rank > 0) then
        answer = .false.
      end if
      child = node(child)%next
    end do
  end function has_elements

  function is_constant_section(n) result(answer)     ! 2:3
    integer, intent(in) :: n
    logical :: answer
    integer(int64) :: value
    integer :: child
    logical :: is_known
    answer = .true.
    child = node(n)%child
    do while (child > 0)
      if (node(child)%kind == e_empty) then
        if (child /= node(n)%last) answer = .false.
      else
        call find_constant(child, value, is_known)
        answer = answer .and. is_known
      end if
      child = node(child)%next
    end do
  end function is_constant_section

  recursive subroutine read_unsure(n)
    integer, intent(in) :: n
    branches = branches + 1
    conditions = conditions + 1
    call read_value(n)
    conditions = conditions - 1
    branches = branches - 1
  end subroutine read_unsure

  ! The part b of a .and. b, or of a .or. b, is perhaps only read if a has the value truth
  recursive subroutine read_second(a, b, truth)
    integer, intent(in) :: a, b
    logical, intent(in) :: truth
    integer, allocatable :: before(:)
    call get_state(before)
    if (is_impossible(a, truth)) then
      call kill()
    else
      call refine_numbers(a, truth)
    end if
    call read_unsure(b)
    call join(before)
    call set_state(before)
  end subroutine read_second

  recursive subroutine refine_numbers(n, truth)      ! only from comparisons
    integer, intent(in) :: n
    logical, intent(in) :: truth
    integer :: op
    if (node(n)%kind == e_parentheses) then
      call refine_numbers(node(n)%child, truth)
    else if (node(n)%kind == e_binary) then
      op = operator_at(node(n)%token)
      if ((op == op_and .and. truth) .or. (op == op_or .and. .not. truth)) then
        call refine_numbers(node(n)%child, truth)
        call refine_numbers(node(node(n)%child)%next, truth)
      else
        call learn(n, truth)
      end if
    end if
  end subroutine refine_numbers

  recursive subroutine read_choice(n)                ! ( a ? b : c )
    integer, intent(in) :: n
    integer :: a, b
    integer, allocatable :: before(:), after(:)
    a = node(n)%child
    b = node(a)%next
    call read_value(a)
    call get_state(before)
    call refine(a, .true.)
    if (.not. is_dead()) call read_unsure(b)
    call get_state(after)
    call set_state(before)
    call refine(a, .false.)
    if (.not. is_dead()) call read_unsure(node(b)%next)
    call join(after)
    call set_state(after)
  end subroutine read_choice

  recursive subroutine read_components(first)        ! t(a): a need not be allocated if the component is allocatable too
    integer, intent(in) :: first
    integer :: n, value
    logical :: is_free
    n = first
    do while (n > 0)
      value = n
      if (node(n)%kind == e_named) value = node(n)%child
      is_free = .false.
      if (node(value)%kind == e_name .and. node(value)%symbol > 0) is_free = symbol(node(value)%symbol)%is_allocatable .or. &
                                                                             symbol(node(value)%symbol)%is_pointer
      if (.not. is_free) call read_value(value)
      n = node(n)%next
    end do
  end subroutine read_components

  function control_of(n) result(child)               ! the name in front of = in an implied loop
    integer, intent(in) :: n
    integer :: child
    child = node(n)%child
    do while (child > 0)
      if (is_control(child)) exit
      child = node(child)%next
    end do
  end function control_of

  recursive subroutine open_implied(n)               ! its variable has values of the loop until close_implied
    integer, intent(in) :: n
    integer :: name
    name = control_of(n)
    if (name == 0) return
    call open_counted(name, 0)
    call give_value(name, .false.)                   ! in input and output it is the variable around the statement
    call forget_named(node(name)%token)
    call start_round(variable_at(name))
  end subroutine open_implied

  subroutine close_implied(n)
    integer, intent(in) :: n
    if (control_of(n) == 0) return
    call close_round(variable_at(control_of(n)))
    call forget_named(node(control_of(n))%token)     ! in input and output it is the variable around the statement
  end subroutine close_implied

  recursive subroutine read_implied_do(n)
    integer, intent(in) :: n
    integer :: child
    logical :: is_behind
    is_behind = .false.
    call open_implied(n)
    child = node(n)%child
    do while (child > 0)
      if (is_control(child)) then
        is_behind = .true.
      else if (is_behind) then
        call read_value(child)
      else if (node(child)%kind >= e_name) then
        branches = branches + 1
        call read_value(child)
        branches = branches - 1
      end if
      child = node(child)%next
    end do
    call close_implied(n)
  end subroutine read_implied_do

  recursive subroutine read_indices(n)               ! of a variable, but not its value
    integer, intent(in) :: n
    integer :: child
    child = node(n)%child
    if (child == 0) return
    if (node(n)%kind /= e_member) then
      child = node(child)%next
      do while (child > 0)
        call read_value(child)
        child = node(child)%next
      end do
    end if
    call read_indices(node(n)%child)
  end subroutine read_indices

  recursive function root_of(n) result(root)         ! the name of the followed variable that n is a part of, 0: none
    integer, intent(in) :: n
    integer :: root
    root = 0
    select case (node(n)%kind)
    case (e_name)
      if (node(n)%symbol > 0) then
        if (number(node(n)%symbol) > 0) root = n
      end if
    case (e_element, e_part, e_substring, e_images, e_member)
      root = root_of(node(n)%child)
    end select
  end function root_of

  ! ------ Values that are given

  ! can_allocate: an assignment to the whole variable, which gives it memory if it has none
  recursive subroutine give_value(n, can_allocate)
    integer, intent(in) :: n
    logical, intent(in) :: can_allocate
    integer :: root, k
    root = root_of(n)
    if (root == 0) then
      if (node(n)%kind == e_call) then
        call read_value(n)
      else if (node(n)%kind /= e_name) then
        call read_indices(n)
        call check_indices(n)
      end if
      return
    end if
    call read_indices(n)
    call check_indices(n)
    k = number(node(root)%symbol)
    if (can_allocate .and. root == n .and. symbol(variable(k))%is_allocatable) then
      call set_place(k, is_there)
      call forget_forms(k)
    else
      call check_place(root, k)
    end if
    if (is_dead()) return
    if (is_counted(k)) call forget_forms(k)
    if (is_masked) then
      state(k) = ior(state(k), has_value)
    else if (iand(state(k), value_unknown) == 0) then
      call set_value(k, has_value)
    else if (root == n) then                         ! it is not known who else gives it values, but it has one
      call set_value(k, value_unknown)
    end if
  end subroutine give_value

  subroutine give_unknown(n)                         ! perhaps a value
    integer, intent(in) :: n
    integer :: root
    root = root_of(n)
    if (root == 0) return
    call read_indices(n)
    call set_value(number(node(root)%symbol), value_unknown)
  end subroutine give_unknown

  ! ------ Calls

  recursive subroutine read_call(n)
    integer, intent(in) :: n
    integer :: head, object, procedure, round
    head = node(n)%child
    object = 0
    if (node(head)%kind == e_member) object = node(head)%child
    procedure = 0
    if (node(n)%symbol > 0) then
      if (symbol(node(n)%symbol)%kind /= s_unknown) procedure = interface_of(node(n)%symbol)
    end if
    if (procedure > 0) then
      if (symbol(procedure)%arguments < 0) procedure = 0
    end if
    do round = 1, 2                                  ! first everything is read
      if (procedure == 0) then
        if (object > 0) call pass_unknown(object, round)
        call pass_all_unknown(node(head)%next, round)
      else
        call pass_arguments(n, procedure, object, round)
        if (round == 1) call check_requirements(n, procedure, object)
      end if
    end do
    call forget_shared()
    if (procedure > 0) call use_promises(n, procedure, object, 0)
  end subroutine read_call

  ! ------ Contracts

  subroutine follow_contracts(t)                     ! invariant and assume in front of the token t
    integer, intent(in) :: t
    integer :: i
    i = contracts_behind(t)
    do while (i <= contract_count .and. .not. is_dead())
      if (contract(i)%behind /= t) exit
      select case (contract(i)%kind)
      case (c_invariant)
        if (silent == 0) call check_invariant(contract(i)%expression)
        call refine(contract(i)%expression, .true.)
      case (c_assume)
        call refine(contract(i)%expression, .true.)
      end select
      i = i + 1
    end do
  end subroutine follow_contracts

  subroutine check_invariant(n)
    integer, intent(in) :: n
    if (is_broken(n, .true.)) then
      call note(node(n)%token, 'never true here')
    else if (is_strict) then
      if (.not. is_broken(n, .false.)) call advise(node(n)%token, '[not-proven] perhaps not true here')
    end if
  end subroutine check_invariant

  subroutine assume_all(first)                       ! what the caller has to care for
    integer, intent(in) :: first
    integer :: i
    i = first
    do while (i > 0)
      call refine(contract(i)%expression, .true.)
      i = next_contract(i, owner, c_require)
    end do
  end subroutine assume_all

  subroutine check_promises(t)                       ! when the procedure ends
    integer, intent(in) :: t
    integer :: i
    if (is_dead() .or. silent > 0) return
    i = next_contract(0, owner, c_ensure)
    do while (i > 0)
      if (is_broken(contract(i)%expression, .true.)) then
        call note(t, 'the procedure ends here without ensure('//text_of_contract(i)//')')
      else if (is_strict) then
        if (.not. is_broken(contract(i)%expression, .false.)) &
          call advise(t, '[not-proven] the procedure perhaps ends here without ensure('//text_of_contract(i)//')')
      end if
      i = next_contract(i, owner, c_ensure)
    end do
  end subroutine check_promises

  subroutine check_requirements(n, procedure, object)            ! of a call
    integer, intent(in) :: n, procedure, object
    integer :: i
    if (is_dead() .or. silent > 0) return
    i = next_contract(0, procedure, c_require)
    if (i == 0) return
    call pass_arguments(n, procedure, object, 0)
    call bind_all(procedure, b_requires)
    do while (i > 0)
      if (is_broken(contract(i)%expression, .true.)) then
        call note(node(node(n)%child)%token, 'the procedure needs require('//text_of_contract(i)//')')
      else if (is_strict) then
        if (.not. is_broken(contract(i)%expression, .false.)) &
          call advise(node(node(n)%child)%token, '[not-proven] the procedure needs require('//text_of_contract(i)//')')
      end if
      i = next_contract(i, procedure, c_require)
    end do
    call unbind(procedure)
  end subroutine check_requirements

  ! What holds behind the call n. given: the variable that has got its result, 0: none
  subroutine use_promises(n, procedure, object, given)
    integer, intent(in) :: n, procedure, object, given
    integer :: i
    if (is_dead()) return
    i = next_contract(0, procedure, c_ensure)
    if (i == 0) return
    call pass_arguments(n, procedure, object, 0)
    if (given > 0) call bind_result(procedure, given)
    call bind_all(procedure, b_ensures)
    do while (i > 0)
      call use_promise(contract(i)%expression, .true.)
      i = next_contract(i, procedure, c_ensure)
    end do
    call unbind(procedure)
  end subroutine use_promises

  subroutine bind_result(procedure, given)           ! arguments with this variable had another value
    integer, intent(in) :: procedure, given
    integer :: i, dummy
    do i = 1, symbol(procedure)%arguments
      dummy = dummy_at(procedure, i)
      if (actual_of(dummy) == 0) cycle
      if (node(actual_of(dummy))%kind == e_name .and. node(actual_of(dummy))%symbol == node(given)%symbol) call bind(dummy, 0)
    end do
    call bind(symbol(procedure)%result, given)
  end subroutine bind_result

  recursive subroutine use_promise(n, truth)
    integer, intent(in) :: n
    logical, intent(in) :: truth
    integer :: a, op, term, known
    a = node(n)%child
    if (node(n)%kind == e_parentheses) then
      call use_promise(a, truth)
      return
    end if
    if (node(n)%kind == e_binary) then
      op = operator_at(node(n)%token)
      if ((op == op_and .and. truth) .or. (op == op_or .and. .not. truth)) then
        call use_promise(a, truth)
        call use_promise(node(a)%next, truth)
        return
      end if
    end if
    known = nodes
    call term_of(n, term)
    if (term > 0) call refine(term, truth)
    nodes = known
  end subroutine use_promise

  recursive function is_broken(n, truth) result(answer)          ! the condition n of a contract cannot have this value
    integer, intent(in) :: n
    logical, intent(in) :: truth
    logical :: answer, right
    integer :: a, op, term, known
    a = node(n)%child
    answer = .false.
    if (node(n)%kind == e_parentheses) then
      answer = is_broken(a, truth)
      return
    else if (node(n)%kind == e_unary) then
      if (token(node(n)%token)%value == w_not) answer = is_broken(a, .not. truth)
      return
    else if (node(n)%kind == e_binary) then
      op = operator_at(node(n)%token)
      if (op == op_and .or. op == op_or) then
        answer = is_broken(a, truth)
        right = is_broken(node(a)%next, truth)
        if ((op == op_and) .eqv. truth) then
          answer = answer .or. right
        else
          answer = answer .and. right
        end if
        return
      end if
    end if
    known = nodes
    call term_of(n, term)
    if (term > 0) answer = is_impossible(term, truth)
    if (node(n)%kind == e_intrinsic) answer = answer .or. has_other_place(n, term, truth)
    nodes = known
  end function is_broken

  function has_other_place(n, term, truth) result(answer)        ! present (a), allocated (a), associated (a). term: 0 or n for a call
    integer, intent(in) :: n, term
    logical, intent(in) :: truth
    logical :: answer
    integer :: i, dummy, a, s, bits
    answer = .false.
    i = node(n)%symbol
    if (i /= i_allocated .and. i /= i_associated .and. i /= i_present) return
    if (term == 0) then                              ! perhaps no argument is given
      if (i /= i_present) return
      dummy = node(node(node(n)%child)%next)%symbol
      if (actual_of(dummy) == 0) answer = truth .and. symbol(dummy)%is_optional
      return
    end if
    a = node(node(term)%child)%next
    if (node(a)%next > 0) return
    s = 0
    if (node(a)%kind == e_name) s = node(a)%symbol
    if (s > 0) then
      if (.not. has_place(s)) s = 0
    end if
    if (s == 0) then
      if (i == i_present) answer = .not. truth .and. node(a)%kind /= e_member           ! a component is perhaps not allocated
      return
    end if
    if (number(s) == 0) return
    if (symbol(s)%is_optional .and. (symbol(s)%is_allocatable .or. symbol(s)%is_pointer)) return
    bits = iand(state(number(s)), place_bits)
    answer = (bits == is_absent .and. truth) .or. (bits == is_there .and. .not. truth)
  end function has_other_place

  recursive subroutine pass_all_unknown(first, round)
    integer, intent(in) :: first, round
    integer :: actual
    actual = first
    do while (actual > 0)
      if (node(actual)%kind == e_named) then
        call pass_unknown(node(actual)%child, round)
      else
        call pass_unknown(actual, round)
      end if
      actual = node(actual)%next
    end do
  end subroutine pass_all_unknown

  recursive subroutine pass_unknown(n, round)        ! nothing is known about the procedure
    integer, intent(in) :: n, round
    integer :: root
    root = root_of(n)
    if (root == 0) then
      if (round == 1) call read_value(n)
    else if (round == 1) then
      call read_indices(n)
      if (node(n)%kind == e_part) call check_indices(n)
    else
      call forget(number(node(root)%symbol))
    end if
  end subroutine pass_unknown

  recursive subroutine pass_arguments(n, procedure, object, round)
    integer, intent(in) :: n, procedure, object, round
    integer :: actual, place, pass, i
    pass = 0
    if (object > 0 .and. .not. symbol(node(n)%symbol)%has_no_pass) then
      pass = 1
      if (symbol(node(n)%symbol)%pass > 0) pass = dummy_number(procedure, symbol(node(n)%symbol)%pass)
      call pass_argument(object, dummy_at(procedure, pass), round)
    end if
    i = 0
    actual = node(node(n)%child)%next
    do while (actual > 0)
      if (node(actual)%kind == e_named) then
        place = dummy_number(procedure, token(node(actual)%token)%value)
        call pass_argument(node(actual)%child, dummy_at(procedure, place), round)
      else
        i = i + 1
        if (i == pass) i = i + 1
        call pass_argument(actual, dummy_at(procedure, i), round)
      end if
      actual = node(actual)%next
    end do
  end subroutine pass_arguments

  function dummy_at(procedure, place) result(s)      ! 0: none
    integer, intent(in) :: procedure, place
    integer :: s, e, i
    s = 0
    if (place < 1 .or. place > symbol(procedure)%arguments) return
    e = scope(symbol(procedure)%inner)%first
    do i = 2, place
      e = entry(e)%next
    end do
    s = entry(e)%symbol
  end function dummy_at

  recursive subroutine pass_argument(n, dummy, round)            ! round 1: what is read, 2: what is given a value
    integer, intent(in) :: n, dummy, round           ! 0: for contracts
    integer :: root, k
    logical :: is_free                               ! the variable need not be there
    if (round == 0) then
      call bind(dummy, n)
      return
    end if
    root = root_of(n)
    if (root == 0 .or. dummy == 0) then
      call pass_unknown(n, round)
      return
    end if
    if (symbol(dummy)%is_procedure .or. is_procedure_kind(dummy)) return
    k = number(node(root)%symbol)
    is_free = root == n .and. (symbol(dummy)%is_allocatable .or. symbol(dummy)%is_pointer .or. symbol(dummy)%is_optional)
    if (round == 1) then
      call read_indices(n)
      if (symbol(dummy)%rank == 0 .or. node(n)%kind == e_part) call check_indices(n)         ! else the first of several elements
      if (.not. is_free) call check_place(root, k)
      if (is_free .and. (symbol(dummy)%is_allocatable .or. symbol(dummy)%is_pointer)) return
      if (iand(state(k), place_bits) == is_absent) return
      if (needs_value(dummy)) call check_value(root, k)
      return
    end if
    if ((symbol(dummy)%intent == intent_in .and. .not. symbol(dummy)%is_target) .or. symbol(dummy)%is_value) return
    if (is_free .and. (symbol(dummy)%is_allocatable .or. symbol(dummy)%is_pointer)) then
      call forget(k)
    else
      call set_value(k, value_unknown)
    end if
  end subroutine pass_argument

  recursive subroutine read_intrinsic(n)
    integer, intent(in) :: n
    integer :: first, i, a, place, root
    i = node(n)%symbol
    first = node(node(n)%child)%next
    if (i == i_move_alloc) then
      call move_memory(first)
      return
    end if
    if (i == i_null) return
    place = 0
    a = first
    do while (a > 0)
      place = place + 1
      if (intrinsic(i)%result == x_nothing) then
        call pass_all_unknown_one(a)
      else if (place == 1 .and. is_inquiry(i)) then
        root = root_of(a)
        if (root > 0) then
          call read_indices(a)
          if (root /= a .or. needs_place(i) .or. (i == i_len .and. has_open_length(root))) &
            call check_place(root, number(node(root)%symbol))
        else if (node(a)%kind == e_call) then        ! it runs and can give its arguments values
          call read_value(a)
        end if
      else if (place == 1 .and. token(node(node(n)%child)%token)%value == w_ieee_value) then       ! only its kind
      else if (place == 2 .and. (i == i_transfer .or. (is_inquiry(i) .and. .not. needs_place(i)))) then
      else
        call read_value(a)
      end if
      a = node(a)%next
    end do
    if (intrinsic(i)%result == x_nothing) call forget_shared()
  end subroutine read_intrinsic

  function has_open_length(n) result(answer)         ! character(len=:)
    integer, intent(in) :: n
    logical :: answer
    answer = types(symbol(node(n)%symbol)%type)%length == l_deferred
  end function has_open_length

  recursive subroutine pass_all_unknown_one(n)
    integer, intent(in) :: n
    integer :: value
    value = n
    if (node(n)%kind == e_named) value = node(n)%child
    call pass_unknown(value, 1)
    call pass_unknown(value, 2)
  end subroutine pass_all_unknown_one

  recursive subroutine move_memory(first)            ! move_alloc (from, to)
    integer, intent(in) :: first
    integer :: a, from, to, moved, moved_forms, other
    a = first
    moved = value_unknown + place_unknown
    moved_forms = 0
    from = root_of(a)
    if (node(a)%kind == e_named .or. node(node(a)%next)%kind == e_named) then
      do while (a > 0)
        call pass_all_unknown_one(a)
        a = node(a)%next
      end do
      return
    end if
    call read_indices(a)
    if (from > 0) then
      if (from == a) then
        moved = state(number(node(a)%symbol))
        moved_forms = state(form_place(number(node(a)%symbol)))
        call forget_forms(number(node(a)%symbol))
        call set_place(number(node(a)%symbol), is_absent)
        call set_value(number(node(a)%symbol), without_value(node(a)%symbol))
      else
        call check_place(from, number(node(from)%symbol))
      end if
    end if
    to = node(a)%next
    other = root_of(to)
    if (other == to .and. .not. is_dead()) then
      state(number(node(to)%symbol)) = moved
      call copy_forms(number(node(to)%symbol), moved_forms)
    else if (other > 0) then
      call give_value(to, .false.)
    end if
    a = node(to)%next
    do while (a > 0)
      call pass_all_unknown_one(a)
      a = node(a)%next
    end do
  end subroutine move_memory

  function without_value(s) result(bits)             ! memory that is new
    integer, intent(in) :: s
    integer :: bits
    bits = no_value
    if (symbol(s)%is_pointer .or. symbol(s)%is_target .or. types(symbol(s)%type)%is_class .or. symbol(s)%corank > 0) then
      bits = value_unknown
    else if (has_own_value(symbol(s)%type)) then
      bits = value_unknown
    end if
    if (is_named(number(s))) bits = value_unknown
  end function without_value

  ! ------ Statements

  subroutine follow_action(n)
    integer, intent(in) :: n
    integer :: child
    child = node(n)%child
    select case (node(n)%kind)
    case (r_assignment_stmt)
      call follow_assignment(n)
    case (r_pointer_assignment_stmt)
      call follow_pointer(child, node(child)%next)
    case (r_nullify_stmt)
      do while (child > 0)
        call check_lost(node(child)%child)
        call place_object(node(child)%child, is_absent, value_unknown)
        child = node(child)%next
      end do
    case (r_call_stmt)
      call read_value(child)
      has_subroutine_call = .true.
    case (r_allocate_stmt)
      call follow_allocate(n)
    case (r_deallocate_stmt)
      call follow_deallocate(n)
    case (r_read_stmt, r_write_stmt, r_print_stmt, r_open_stmt, r_close_stmt, r_inquire_stmt, r_backspace_stmt, r_endfile_stmt, &
          r_rewind_stmt, r_flush_stmt, r_wait_stmt)
      call follow_transfer(n)
    case default
      call forget_parts(n)
    end select
  end subroutine follow_action

  recursive subroutine forget_parts(n)               ! a statement that is not followed
    integer, intent(in) :: n
    integer :: child
    if (node(n)%kind == e_name .and. node(n)%symbol > 0) then
      if (number(node(n)%symbol) > 0) call forget(number(node(n)%symbol))
    end if
    child = node(n)%child
    do while (child > 0)
      call forget_parts(child)
      child = node(child)%next
    end do
  end subroutine forget_parts

  subroutine follow_assignment(n)
    integer, intent(in) :: n
    integer :: a, b, procedure, round
    type(form_record) :: value
    a = node(n)%child
    b = node(a)%next
    procedure = 0
    if (node(n)%symbol > 0) then
      procedure = interface_of(node(n)%symbol)
      do round = 1, 2
        call pass_argument(a, defined_dummy(procedure, 1), round)
        call pass_argument(b, defined_dummy(procedure, 2), round)
      end do
      call forget_shared()
      return
    end if
    call read_value(b)
    call form_of(b, value)
    call check_range(b, node(a)%type, value)
    call give_value(a, .not. is_masked .and. (node(b)%rank /= 0 .or. node(a)%rank == 0 .or. &
                                              types(node(b)%type)%base == b_unknown))
    call keep_form(a, value)
    if (node(b)%kind == e_call .and. node(a)%kind == e_name .and. node(a)%symbol > 0) call use_result(a, b)
  end subroutine follow_assignment

  subroutine use_result(a, b)                        ! a = b()
    integer, intent(in) :: a, b
    integer :: object, procedure
    procedure = 0
    if (node(b)%symbol > 0) then
      if (symbol(node(b)%symbol)%kind /= s_unknown) procedure = interface_of(node(b)%symbol)
    end if
    if (procedure == 0) return
    if (symbol(procedure)%arguments < 0) return
    object = 0
    if (node(node(b)%child)%kind == e_member) object = node(node(b)%child)%child
    call use_promises(b, procedure, object, a)
  end subroutine use_result

  function defined_dummy(procedure, place) result(s)
    integer, intent(in) :: procedure, place
    integer :: s
    s = 0
    if (procedure > 0) s = dummy_at(procedure, place)
  end function defined_dummy

  subroutine follow_pointer(a, b)                    ! a => b
    integer, intent(in) :: a, b
    integer :: pointer, bits, root, owner
    pointer = a
    owner = owner_at(b)
    if (node(a)%kind /= e_name .and. node(a)%kind /= e_member) then            ! p(1:) => q
      call read_indices(a)
      pointer = node(a)%child
    end if
    bits = is_there
    root = root_of(b)
    if (types(node(b)%type)%base == b_nothing) then
      bits = is_absent
    else if (types(node(b)%type)%base == b_procedure) then
      bits = place_unknown
    else if (root == 0) then
      call read_value(b)
      if (node(b)%kind == e_call) bits = place_unknown
    else
      call read_indices(b)
      if (root == b .and. symbol(node(root)%symbol)%is_pointer) then
        bits = iand(state(number(node(root)%symbol)), place_bits)
      else
        call check_place(root, number(node(root)%symbol))
        if (node(b)%kind == e_member .and. node(b)%symbol > 0) bits = place_unknown
      end if
      call set_value(number(node(root)%symbol), value_unknown)
    end if
    call check_indices(b)
    if (bits == is_absent) call check_lost(pointer)
    call place_object(pointer, bits, value_unknown)
    if (root_of(pointer) == pointer) then
      root = number(node(pointer)%symbol)
      if (owner /= root) call set_owner(root, owner)
      association(root) = node(b)%token
    end if
    if (pointer == a .and. root_of(a) == a) call set_target(number(node(a)%symbol), b)
  end subroutine follow_pointer

  subroutine place_object(n, place, value)           ! n gets or loses its memory
    integer, intent(in) :: n, place, value
    integer :: root
    root = root_of(n)
    if (root == 0) then
      call read_indices(n)
      return
    end if
    call read_indices(n)
    call check_indices(n)
    if (root == n) then
      call forget_forms(number(node(n)%symbol))
      call set_place(number(node(n)%symbol), place)
      call set_value(number(node(n)%symbol), value)
    else
      call check_place(root, number(node(root)%symbol))
      call set_value(number(node(root)%symbol), value_unknown)
    end if
  end subroutine place_object

  subroutine follow_allocate(n)
    integer, intent(in) :: n
    integer :: child, object, value, given, size
    logical :: has_status, was_absent
    given = 0
    has_status = .false.
    child = node(n)%child
    do while (child > 0)                             ! stat=, errmsg=, source=, mold=
      if (node(child)%kind == r_alloc_opt) then
        if (is_given_by(child)) then
          has_status = .true.
          call give_option(child)
        else if (token(node(child)%token)%value == w_mold) then
          if (root_of(node(child)%child) > 0) call read_indices(node(child)%child)
        else
          call read_value(node(child)%child)
          given = has_value
        end if
      else if (node(child)%kind /= r_allocation) then
        if (has_zero(child)) given = value_unknown   ! character(len=0) ::
      end if
      child = node(child)%next
    end do
    child = node(n)%child
    do while (child > 0)
      if (node(child)%kind == r_allocation) then
        object = node(child)%child
        value = given
        do while (node(object)%kind /= e_name .and. node(object)%kind /= e_member)          ! a(n)[*]
          size = node(node(object)%child)%next
          do while (size > 0)
            call read_value(size)
            if (is_zero(size)) value = value_unknown
            size = node(size)%next
          end do
          object = node(object)%child
        end do
        was_absent = .not. has_status
        if (root_of(object) == object) was_absent = was_absent .or. &
                                                    iand(state(number(node(object)%symbol)), place_bits) == is_absent
        call allocate_object(object, value, has_status)
        if (root_of(object) == object .and. was_absent .and. node(node(child)%child)%kind /= e_images .and. &
            node(child)%child /= object) call set_allocated(number(node(object)%symbol), node(child)%child)
      end if
      child = node(child)%next
    end do
  end subroutine follow_allocate

  recursive function has_zero(n) result(answer)      ! in a type
    integer, intent(in) :: n
    logical :: answer
    integer :: child
    answer = .false.
    child = node(n)%child
    do while (child > 0 .and. .not. answer)
      if (node(child)%kind >= e_name) then
        answer = is_zero(child)
      else if (node(child)%kind > 0) then
        answer = has_zero(child)
      end if
      child = node(child)%next
    end do
  end function has_zero

  function is_zero(n) result(answer)                 ! a constant size without elements
    integer, intent(in) :: n
    logical :: answer
    integer(int64) :: value, first
    logical :: is_known, both
    answer = .false.
    if (node(n)%kind == e_section) then              ! 3:2
      if (.not. is_constant_section(n)) return
      call find_constant(node(n)%child, first, is_known)
      call find_constant(node(node(n)%child)%next, value, both)
      answer = is_known .and. both .and. value < first .and. node(node(node(n)%child)%next)%next == 0
      return
    end if
    call find_constant(n, value, is_known)
    answer = is_known .and. value <= 0
  end function is_zero

  subroutine allocate_object(n, value, has_status)
    integer, intent(in) :: n, value
    logical, intent(in) :: has_status
    integer :: bits, k
    bits = value_unknown
    if (root_of(n) == n) then
      k = number(node(n)%symbol)
      bits = without_value(node(n)%symbol)
      if (value > 0 .and. bits == no_value) bits = value
      if (has_status .and. iand(state(k), place_bits) /= is_absent) bits = value_unknown     ! what was there stays
      if (symbol(node(n)%symbol)%is_allocatable .and. iand(state(k), place_bits) == is_there .and. silent == 0 .and. &
          .not. has_status) call note(node(n)%token, 'allocated already')
    end if
    if (.not. has_status) call check_lost(n)
    if (has_status) then
      call place_object(n, is_absent + is_there, bits)
    else
      call place_object(n, is_there, bits)
    end if
  end subroutine allocate_object

  subroutine follow_deallocate(n)
    integer, intent(in) :: n
    integer :: child, object, bits
    logical :: has_status
    has_status = .false.
    child = node(n)%child
    do while (child > 0)
      if (node(child)%kind /= r_allocate_object) then
        has_status = .true.
        call give_option(child)
      end if
      child = node(child)%next
    end do
    child = node(n)%child
    do while (child > 0)
      if (node(child)%kind == r_allocate_object) then
        object = node(child)%child
        bits = value_unknown
        if (root_of(object) == object) then
          bits = without_value(node(object)%symbol)
          if (.not. has_status) call check_place(object, number(node(object)%symbol))
          call check_deallocation(object)
          call lose_memory(number(node(object)%symbol))
        end if
        call place_object(object, is_absent, bits)
      end if
      child = node(child)%next
    end do
  end subroutine follow_deallocate

  subroutine check_deallocation(n)                   ! of a pointer to a variable
    integer, intent(in) :: n
    integer :: owner
    owner = owner_of(number(node(n)%symbol))
    if (owner == 0 .or. silent > 0) return
    if (symbol(variable(owner))%is_pointer .or. symbol(variable(owner))%argument > 0) return
    call note(node(n)%token, 'points to a variable, not to memory of its own')
  end subroutine check_deallocation

  function is_given_by(n) result(answer)             ! stat= and errmsg=
    integer, intent(in) :: n
    logical :: answer
    answer = token(node(n)%token)%value == w_stat .or. token(node(n)%token)%value == w_errmsg
  end function is_given_by

  subroutine give_option(n)                          ! errmsg only gets a value after a mistake
    integer, intent(in) :: n
    if (token(node(n)%token)%value == w_errmsg) then
      call give_unknown(node(n)%child)
    else
      call give_value(node(n)%child, .false.)
    end if
  end subroutine give_option

  ! ------ Input and output

  subroutine follow_transfer(n)
    integer, intent(in) :: n
    integer :: child, value, round
    logical :: is_unit
    do round = 1, 2
      is_unit = .true.                               ! the first one is the unit, even without unit=
      child = node(n)%child
      do while (child > 0)
        value = node(child)%child
        if (node(child)%kind >= e_name) then
          if (node(n)%kind == r_inquire_stmt) then   ! iolength=
            if (round == 2) call give_value(child, .false.)
          else if (round == 1) then
            call read_value(child)
          end if
        else if (value > 0) then
          if (node(child)%kind == r_input_item) then
            if (round == 2) call give_item(value)
          else if (node(child)%kind == r_output_item) then
            if (round == 1 .and. node(n)%kind /= r_inquire_stmt) call read_value(value)
          else
            call follow_specifier(n, child, value, is_unit, round)
          end if
        end if
        is_unit = .false.
        child = node(child)%next
      end do
    end do
  end subroutine follow_transfer

  subroutine follow_specifier(n, child, value, is_unit, round)
    integer, intent(in) :: n, child, value, round
    logical, intent(in) :: is_unit
    integer :: unit
    if (node(value)%kind >= e_name) then
      if (node(value)%token > node(child)%token .and. is_given(token(node(child)%token)%value, node(n)%kind)) then
        if (round == 2 .and. token(node(child)%token)%value == w_iomsg) call give_unknown(value)
        if (round == 2 .and. token(node(child)%token)%value /= w_iomsg) call give_value(value, .false.)
      else if (round == 1) then
        call read_value(value)
      end if
    else if (node(value)%kind > 0) then
      unit = node(value)%child
      if (unit == 0) return
      if (node(unit)%kind < e_name) return
      if (node(value)%kind == r_io_unit .and. node(n)%kind == r_write_stmt .and. (is_unit .or. &
          token(node(child)%token)%value == w_unit)) then
        if (types(node(unit)%type)%base == b_character) then
          if (round == 2) call give_value(unit, .false.)
          return
        else if (types(node(unit)%type)%base == b_unknown) then
          if (round == 2) call give_unknown(unit)
          return
        end if
      end if
      if (round == 1) call read_value(unit)
    end if
  end subroutine follow_specifier

  recursive subroutine give_item(n)
    integer, intent(in) :: n
    integer :: child
    logical :: is_behind
    if (node(n)%kind /= e_implied_do) then
      call give_value(n, .false.)
      return
    end if
    is_behind = .false.
    call open_implied(n)
    child = node(n)%child
    do while (child > 0)
      if (is_control(child)) then
        is_behind = .true.
      else if (is_behind) then
        call read_value(child)
      else
        call give_item(child)
      end if
      child = node(child)%next
    end do
    call close_implied(n)
  end subroutine give_item

end module value_flow
