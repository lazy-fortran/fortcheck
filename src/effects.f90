! What each procedure reads and changes, by itself and through the procedures it calls: its arguments, and the variables of modules and of
! the procedure around it. Conditions do not count, so an effect is possible, not certain. What is not known, such as
! the effects of a procedure whose text is not there, is left out.
!
! An effect belongs to a path: a variable, or components of it such as a%b%c. Indices do not count. What is behind a pointer is no part
! of the variable.
module effects
  use, intrinsic :: iso_fortran_env, only: int64
  use fortran_tokens, only: token
  use fortstd_map, only: int_map_t
  use tree, only: node, nodes, e_name, e_member, e_named, e_implied_do, e_images, e_alternate, e_element, e_part, e_substring, e_call, &
                  e_intrinsic
  use rule_numbers, only: r_main_program, r_function_subprogram, r_subroutine_subprogram, r_separate_module_subprogram, &
                          r_execution_part, r_do_construct, r_forall_construct, r_assignment_stmt, r_pointer_assignment_stmt, r_nullify_stmt, r_allocate_stmt, &
                          r_allocation, r_alloc_opt, r_deallocate_stmt, r_allocate_object, r_loop_control, r_input_item, r_read_stmt, &
                          r_write_stmt, r_inquire_stmt, r_io_unit, r_association, r_selector, r_open_stmt, r_close_stmt, &
                          r_backspace_stmt, r_endfile_stmt, r_rewind_stmt, r_flush_stmt, r_wait_stmt, r_sync_all_stmt, &
                          r_sync_images_stmt, r_sync_memory_stmt, r_sync_team_stmt, r_lock_stmt, r_unlock_stmt, &
                          r_event_post_stmt, r_event_wait_stmt, r_critical_stmt
  use symbols, only: symbol, symbols_used, scope, entry, types, s_variable, s_unknown, s_generic, s_binding, b_character, b_derived, intent_in, &
                     intent_out
  use intrinsics, only: intrinsic, c_inquiry, x_nothing, i_move_alloc
  use references, only: interface_of, dummy_number
  use tree, only: child_of_kind
  use transfers, only: is_given
  use parallel_regions, only: is_written_by_all, is_common_place, is_reached_by_all, is_protected, is_kept, region_at
  implicit none
  private
  public :: find_effects, begins_with, effect_record, effect_on, path_with, path_of, variable_of, moved_path, reads, changes, moves, fills, body, list_arguments, &
            base_of, is_outside, argument_limit, races, effect, first_effect, is_certain_call, parent_of, last_of, owner_of

  integer, parameter :: reads = 1, changes = 2
  integer, parameter :: moves = 4                    ! gives it other memory
  integer, parameter :: races = 8                    ! changes it in all threads that run the procedure, and nothing protects it
  integer, parameter :: fills = 16                   ! perhaps gives it a value, directly or in something whose text is not there
  integer, parameter :: argument_limit = 200

  type :: path_record
    integer :: parent                                ! path without the last component, 0: a variable
    integer :: symbol                                ! of the variable or the last component
    integer :: depth                                 ! number of components
  end type path_record
  type(path_record), allocatable :: path(:)
  integer :: paths
  integer, parameter :: depth_limit = 4              ! deeper ones count as their beginning
  type(int_map_t) :: known_paths

  type :: effect_record
    integer :: path, bits
    integer :: next                                  ! of the same procedure
    integer :: time                                  ! of its last change
    integer :: last                                  ! token of the last use
    integer :: change, move                          ! first token behind which there is another value or other memory
    integer :: fill                                  ! first token behind which it perhaps has a value
  end type effect_record
  type(effect_record), allocatable :: effect(:)
  integer :: effects_used
  integer, allocatable :: first_effect(:)            ! of each symbol
  integer, allocatable :: last_change(:)             ! of the effects of each symbol
  integer :: time                                    ! grows with each change
  type(int_map_t) :: known                           ! number of the effect of a procedure on a path

  integer, allocatable :: body(:)                    ! node with the text of a procedure or program, 0: none
  integer, allocatable :: call_node(:), caller(:)    ! calls of procedures with a text
  integer :: calls
  integer :: last_token                              ! behind the statement: it is evaluated before the variable changes
  integer :: loop                                    ! token of the outermost one around the statement, 0: none
  integer, allocatable :: call_loop(:)

contains

  subroutine find_effects()
    integer :: n, s, i
    integer, allocatable :: seen(:)                  ! time of the last look at each call
    integer :: now
    logical :: is_changed
    allocate (body(symbols_used), first_effect(symbols_used), last_change(symbols_used), effect(1000), path(1000), call_node(1000), caller(1000), call_loop(1000))
    body = 0
    first_effect = 0
    effects_used = 0
    paths = 0
    time = 0
    loop = 0
    last_change = 0
    calls = 0
    do n = 1, nodes
      if (is_unit(n)) body(node(n)%symbol) = n
    end do
    do s = 1, symbols_used
      if (body(s) == 0) cycle
      call add_new_arguments(s)
      call visit_parts(child_of_kind(body(s), r_execution_part), s)
    end do
    allocate (seen(calls))
    seen = -1
    is_changed = .true.
    do while (is_changed)
      is_changed = .false.
      do i = calls, 1, -1
        if (seen(i) >= last_change(procedure_of(call_node(i)))) cycle
        now = time
        call add_effects_of_call(call_node(i), caller(i), call_loop(i), seen(i), is_changed)
        seen(i) = now
      end do
    end do
  end subroutine find_effects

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

  ! ------ Paths

  function path_with(parent, symbol) result(p)
    integer, value :: parent, symbol                 ! copies, because path can move
    integer :: p
    integer(int64) :: number
    if (known_paths%get(key_of(parent, symbol), number)) then
      p = int(number)
      return
    end if
    if (parent > 0) then
      if (path(parent)%depth == depth_limit) then
        p = parent
        return
      end if
    end if
    if (paths == size(path)) path = [path, path]
    paths = paths + 1
    p = paths
    path(p) = path_record(parent, symbol, 0)
    if (parent > 0) path(p)%depth = path(parent)%depth + 1
    call known_paths%set(key_of(parent, symbol), int(p, int64))
  end function path_with

  recursive function path_of(n) result(p)            ! 0: no variable, or behind a pointer
    integer, intent(in) :: n
    integer :: p
    p = 0
    select case (node(n)%kind)
    case (e_name)
      if (node(n)%symbol == 0) return
      if (symbol(node(n)%symbol)%kind == s_variable) p = path_with(0, node(n)%symbol)
    case (e_member)
      if (is_pointer(node(n)%child)) return
      if (node(n)%symbol > 0) p = path_of(node(n)%child)
      if (p > 0) p = path_with(p, node(n)%symbol)
    case (e_element, e_part, e_substring, e_images)
      if (node(n)%kind /= e_substring .and. is_pointer(node(n)%child)) return
      p = path_of(node(n)%child)
    end select
  end function path_of

  recursive function is_pointer(n) result(answer)    ! a component or one of its elements. A variable that is one has the effects itself
    integer, intent(in) :: n
    logical :: answer
    answer = .false.
    if (node(n)%kind == e_element .or. node(n)%kind == e_part) answer = is_pointer(node(n)%child)
    if (node(n)%kind == e_member .and. node(n)%symbol > 0) answer = symbol(node(n)%symbol)%is_pointer
  end function is_pointer

  function variable_of(p) result(s)
    integer, intent(in) :: p
    integer :: s, i
    i = p
    do while (path(i)%parent > 0)
      i = path(i)%parent
    end do
    s = path(i)%symbol
  end function variable_of

  function parent_of(p) result(parent)               ! without the last component, 0: a variable
    integer, intent(in) :: p
    integer :: parent
    parent = path(p)%parent
  end function parent_of

  function last_of(p) result(s)                      ! symbol of the last component or of the variable
    integer, intent(in) :: p
    integer :: s
    s = path(p)%symbol
  end function last_of

  function begins_with(p, start) result(answer)
    integer, intent(in) :: p, start
    logical :: answer
    integer :: i
    i = p
    do while (i > 0 .and. i /= start)
      i = path(i)%parent
    end do
    answer = i == start
  end function begins_with

  recursive function moved_path(p, from, to) result(new)         ! from%a%b as to%a%b
    integer, intent(in) :: p, from, to
    integer :: new
    new = to
    if (p /= from) new = path_with(moved_path((path(p)%parent), from, to), (path(p)%symbol))
  end function moved_path

  ! ------ Effects

  ! On what has this path, on parts of it and on what contains it. The memory only moves if that of the whole does
  function effect_on(procedure, wanted) result(all)
    integer, intent(in) :: procedure, wanted
    type(effect_record) :: all
    integer :: e, bits
    all = effect_record(wanted, 0, 0, 0, 0, huge(0), huge(0), huge(0))
    e = first_effect(procedure)
    do while (e > 0)
      bits = 0
      if (begins_with(wanted, effect(e)%path)) then
        bits = effect(e)%bits
      else if (begins_with(effect(e)%path, wanted)) then
        bits = iand(effect(e)%bits, reads + changes + races + fills)
      end if
      if (bits > 0) call add_bits(all, bits, effect(e)%last, effect(e)%change, effect(e)%move, effect(e)%fill)
      e = effect(e)%next
    end do
  end function effect_on

  subroutine add_bits(record, bits, last, change, move, fill)
    type(effect_record), intent(inout) :: record
    integer, intent(in) :: bits, last, change, move, fill
    record%bits = ior(record%bits, bits)
    record%last = max(record%last, last)
    if (iand(bits, changes) > 0) record%change = min(record%change, change)
    if (iand(bits, moves) > 0) record%move = min(record%move, move)
    if (iand(bits, fills) > 0) record%fill = min(record%fill, fill)
  end subroutine add_bits

  function key_of(a, b) result(key)
    integer, intent(in) :: a, b
    integer(int64) :: key
    key = 2_int64**32*a + b
  end function key_of

  subroutine add_effect(procedure, p, bits, last, change, move, is_changed)
    integer, intent(in) :: procedure, p, bits
    integer, intent(in) :: last, change, move        ! tokens
    logical, intent(inout) :: is_changed
    integer(int64) :: place
    integer :: new_bits, old_bits
    new_bits = bits
    if (p == 0) return
    if (path(p)%depth == depth_limit) new_bits = iand(bits, reads + changes + races + fills)
    if (new_bits == 0) return
    if (.not. known%get(key_of(procedure, p), place)) then
      if (effects_used == size(effect)) effect = [effect, effect]
      effects_used = effects_used + 1
      place = effects_used
      effect(place) = effect_record(p, 0, first_effect(procedure), 0, 0, huge(0), huge(0), huge(0))
      first_effect(procedure) = effects_used
      call known%set(key_of(procedure, p), place)
    end if
    old_bits = effect(place)%bits
    call add_bits(effect(place), new_bits, last, change, move, change)
    if (effect(place)%bits == old_bits) return
    time = time + 1
    effect(place)%time = time
    last_change(procedure) = time
    is_changed = .true.
  end subroutine add_effect

  subroutine add_new_arguments(s)                    ! intent(out) takes the memory of all components away
    integer, intent(in) :: s
    integer :: i, dummy
    logical :: is_changed
    is_changed = .false.
    do i = 1, symbol(s)%arguments
      call find_dummy(s, i, dummy)
      if (dummy == 0) cycle
      if (symbol(dummy)%is_target) &                 ! also through its address, which libraries of C keep in spite of intent(in)
        call add_effect(s, path_with(0, dummy), fills, 0, 0, 0, is_changed)
      if (symbol(dummy)%intent /= intent_out) cycle
      if (symbol(dummy)%is_allocatable .or. base_type(symbol(dummy)%type) == b_derived) &
        call add_effect(s, path_with(0, dummy), changes + moves, 0, 0, 0, is_changed)
    end do
  end subroutine add_new_arguments

  ! ------ The text of a procedure

  recursive subroutine visit(n, unit)
    integer, intent(in) :: n, unit                   ! unit: symbol of the procedure
    integer :: child
    child = node(n)%child
    if (node(n)%kind < e_name) last_token = node(n)%behind
    select case (node(n)%kind)
    case (r_do_construct, r_forall_construct)
      if (loop > 0) then
        call visit_parts(n, unit)
      else
        loop = node(n)%token
        call visit_parts(n, unit)
        loop = 0
      end if
    case (e_name)
      call add_use(n, unit, reads)
    case (e_member, e_element, e_part, e_substring, e_images)
      if (base_of(n) > 0) then
        call visit_indices(n, unit)
        call add_use(n, unit, reads)
      else if (node(n)%kind == e_member) then
        call visit(child, unit)
      else
        call visit_parts(n, unit)
      end if
    case (e_named)
      if (child > 0) call visit(child, unit)
    case (e_call)
      call visit_call(n, unit)
    case (e_intrinsic)
      call visit_intrinsic(n, unit)
    case (e_implied_do)
      call visit_parts(n, unit)
    case (r_assignment_stmt)
      if (node(n)%symbol > 0) then
        call visit_defined_assignment(n, unit)
      else
        call give(child, unit)
        call move(child, unit)
        call visit(node(child)%next, unit)
      end if
    case (r_pointer_assignment_stmt)
      call give(child, unit)
      call visit_indices(node(child)%next, unit)
    case (r_nullify_stmt)
      do while (child > 0)                           ! the expression stands below each name
        call give(node(child)%child, unit)
        child = node(child)%next
      end do
    case (r_deallocate_stmt, r_allocate_stmt)
      do while (child > 0)
        call visit_object(child, unit)
        child = node(child)%next
      end do
    case (r_loop_control)
      if (child > 0) then
        if (node(child)%kind == e_name .and. node(child)%next > 0) then
          call give(child, unit)
          child = node(child)%next
        end if
      end if
      do while (child > 0)
        call visit(child, unit)
        child = node(child)%next
      end do
    case (r_association)
      call fill(child, unit)
    case (r_selector, r_open_stmt, r_close_stmt, r_backspace_stmt, r_endfile_stmt, r_rewind_stmt, r_flush_stmt, r_wait_stmt, &
          r_sync_all_stmt, r_sync_images_stmt, r_sync_memory_stmt, r_sync_team_stmt, r_lock_stmt, r_unlock_stmt, &
          r_event_post_stmt, r_event_wait_stmt, r_critical_stmt)             ! status and other results
      call visit_parts(n, unit)
      call fill(n, unit)
    case (r_input_item)
      call give_item(child, unit)
    case (r_read_stmt, r_write_stmt, r_inquire_stmt)
      call visit_transfer(n, unit)
    case default
      call visit_parts(n, unit)
    end select
  end subroutine visit

  recursive subroutine visit_parts(n, unit)
    integer, intent(in) :: n, unit
    integer :: child
    if (n == 0) return
    child = node(n)%child
    do while (child > 0)
      call visit(child, unit)
      child = node(child)%next
    end do
  end subroutine visit_parts

  function base_of(n) result(base)                   ! the name of the variable that n is a part of, 0: none
    integer, intent(in) :: n
    integer :: base
    base = n
    do while (base > 0)
      select case (node(base)%kind)
      case (e_element, e_part, e_substring, e_images, e_member)
        base = node(base)%child
      case (e_name)
        if (node(base)%symbol == 0) base = 0
        exit
      case default
        base = 0
      end select
    end do
    if (base > 0) then
      if (symbol(node(base)%symbol)%kind /= s_variable) base = 0
    end if
  end function base_of

  recursive subroutine visit_indices(n, unit)        ! of a variable, but not its value
    integer, intent(in) :: n, unit
    integer :: part, index
    if (base_of(n) == 0) then
      call visit(n, unit)
      return
    end if
    part = n
    do while (node(part)%kind /= e_name)
      if (node(part)%kind /= e_member) then
        index = node(node(part)%child)%next
        do while (index > 0)
          call visit(index, unit)
          index = node(index)%next
        end do
      end if
      part = node(part)%child
    end do
  end subroutine visit_indices

  subroutine add_use(n, unit, bits)
    integer, intent(in) :: n, unit, bits
    integer :: change, kept_bits
    logical :: is_changed
    is_changed = .false.
    change = last_token
    if (loop > 0) change = loop
    kept_bits = bits
    if (iand(bits, changes) > 0 .and. base_of(n) > 0) then
      if (is_written_by_all(n, base_of(n))) kept_bits = bits + races
    end if
    if (iand(bits, changes) > 0) kept_bits = ior(kept_bits, fills)
    call add_effect(unit, path_of(n), kept_bits, node(n)%token, change, change, is_changed)
  end subroutine add_use

  recursive subroutine give(n, unit)
    integer, intent(in) :: n, unit
    call visit_indices(n, unit)
    call add_use(n, unit, changes)
  end subroutine give

  recursive subroutine fill(n, unit)                 ! all variables in it
    integer, intent(in) :: n, unit
    integer :: child
    if (base_of(n) > 0) then
      call add_use(n, unit, fills)
      return
    end if
    child = node(n)%child
    do while (child > 0)
      call fill(child, unit)
      child = node(child)%next
    end do
  end subroutine fill

  subroutine move(n, unit)                           ! the whole gets a value or memory
    integer, intent(in) :: n, unit
    if (node(n)%kind /= e_name .and. node(n)%kind /= e_member) return
    if (node(n)%symbol == 0) return
    if (symbol(node(n)%symbol)%is_allocatable .or. base_type(symbol(node(n)%symbol)%type) == b_derived) &
      call add_use(n, unit, moves)
  end subroutine move

  recursive subroutine give_item(n, unit)
    integer, intent(in) :: n, unit
    integer :: child
    if (n == 0) return
    if (node(n)%kind /= e_implied_do) then
      call give(n, unit)
      return
    end if
    child = node(n)%child
    do while (child > 0)
      if (base_of(child) > 0) then
        call give(child, unit)                       ! also the index of the loop
      else if (node(child)%kind == e_implied_do) then
        call give_item(child, unit)
      else
        call visit(child, unit)
      end if
      child = node(child)%next
    end do
  end subroutine give_item

  recursive subroutine visit_object(n, unit)         ! of allocate, deallocate and nullify, and their options
    integer, intent(in) :: n, unit
    integer :: object
    object = node(n)%child
    select case (node(n)%kind)
    case (r_allocation)
      do while (node(object)%kind /= e_name .and. node(object)%kind /= e_member)     ! a(n)[*]
        call visit_parts(object, unit)
        object = node(object)%child
      end do
      call give(object, unit)
      call move(object, unit)
    case (r_allocate_object)
      call give(object, unit)
      call move(object, unit)
    case default
      if (node(n)%kind /= r_alloc_opt .or. object == 0) then
        if (node(n)%kind >= e_name) call give(n, unit)
      else if (base_of(object) > 0) then
        call visit(object, unit)                     ! source= or stat=
        call fill(object, unit)
      end if
    end select
  end subroutine visit_object

  recursive subroutine visit_transfer(n, unit)
    integer, intent(in) :: n, unit
    integer :: child, value, file
    child = node(n)%child
    do while (child > 0)
      value = node(child)%child
      if (node(child)%kind == r_input_item .or. value == 0 .or. node(child)%kind >= e_name) then
        call visit(child, unit)
      else if (node(value)%kind >= e_name .and. is_given(token(node(child)%token)%value, node(n)%kind) .and. &
               node(value)%token > node(child)%token) then
        call give(value, unit)
      else if (node(value)%kind == r_io_unit .and. node(n)%kind == r_write_stmt) then
        file = node(value)%child
        if (file > 0) then
          if (base_type(node(file)%type) == b_character) then
            call give(file, unit)
          else
            call visit(file, unit)
          end if
        end if
      else
        call visit(child, unit)
      end if
      child = node(child)%next
    end do
  end subroutine visit_transfer

  recursive subroutine visit_intrinsic(n, unit)
    integer, intent(in) :: n, unit
    integer :: argument, i
    i = node(n)%symbol
    argument = node(node(n)%child)%next
    if (i == i_move_alloc) then
      do while (argument > 0)
        call give(value_of(argument), unit)
        call move(value_of(argument), unit)
        argument = node(argument)%next
      end do
      return
    end if
    if (argument == 0) return
    if (intrinsic(i)%class == c_inquiry) then
      call visit_indices(value_of(argument), unit)
      argument = node(argument)%next
    end if
    do while (argument > 0)
      if (intrinsic(i)%result == x_nothing) then     ! which argument gets a value is not looked up
        call visit_indices(value_of(argument), unit)
        call fill(value_of(argument), unit)
      else
        call visit(argument, unit)
      end if
      argument = node(argument)%next
    end do
  end subroutine visit_intrinsic

  function value_of(argument) result(n)              ! behind name =
    integer, intent(in) :: argument
    integer :: n
    n = argument
    if (node(n)%kind == e_named) n = node(n)%child
  end function value_of

  ! ------ Calls

  ! The arguments that are variables or parts of them. An object in front of % is one, if it is passed
  subroutine list_arguments(n, procedure, actual, dummy, count)
    integer, intent(in) :: n, procedure
    integer, intent(out) :: actual(argument_limit), dummy(argument_limit), count
    integer :: head, argument, place, pass, i, value, number
    count = 0
    if (symbol(procedure)%arguments < 0) return
    head = node(n)%child
    pass = 0
    if (node(head)%kind == e_member) then
      if (.not. symbol(node(n)%symbol)%has_no_pass) then
        pass = 1
        if (symbol(node(n)%symbol)%pass > 0) pass = dummy_number(procedure, symbol(node(n)%symbol)%pass)
        call add_argument(node(head)%child, pass)
      end if
    end if
    i = 0
    argument = node(head)%next
    do while (argument > 0)
      value = value_of(argument)
      if (value /= argument) then
        place = dummy_number(procedure, token(node(argument)%token)%value)
      else
        i = i + 1
        if (i == pass) i = i + 1
        place = i
      end if
      call add_argument(value, place)
      argument = node(argument)%next
    end do
  contains
    subroutine add_argument(value, place)
      integer, intent(in) :: value, place
      if (count == argument_limit .or. value == 0) return
      if (base_of(value) == 0) return
      call find_dummy(procedure, place, number)
      if (number == 0) return
      count = count + 1
      actual(count) = value
      dummy(count) = number
    end subroutine add_argument
  end subroutine list_arguments

  subroutine find_dummy(procedure, place, s)         ! 0: none
    integer, intent(in) :: procedure, place
    integer, intent(out) :: s
    integer :: e, i
    s = 0
    if (place < 1 .or. place > symbol(procedure)%arguments) return
    e = scope(symbol(procedure)%inner)%first
    do i = 2, place
      e = entry(e)%next
    end do
    s = entry(e)%symbol
    if (symbol(s)%kind /= s_variable) s = 0
  end subroutine find_dummy

  function procedure_of(n) result(procedure)         ! 0: not known
    integer, intent(in) :: n
    integer :: procedure
    procedure = 0
    if (node(n)%symbol == 0) return
    if (symbol(node(n)%symbol)%kind == s_unknown) return
    procedure = interface_of(node(n)%symbol)
  end function procedure_of

  function is_certain_call(n) result(answer)         ! the text of the procedure is there, and it is no other one while the program runs
    integer, intent(in) :: n
    logical :: answer
    integer :: s
    s = node(n)%symbol
    answer = .false.
    if (procedure_of(n) == 0) return
    answer = body(procedure_of(n)) > 0 .and. symbol(procedure_of(n))%arguments >= 0
    if (.not. answer) return
    answer = s == procedure_of(n) .or. symbol(s)%kind == s_generic .or. symbol(s)%kind == s_binding
    if (.not. answer .or. node(node(n)%child)%kind /= e_member) return
    answer = .not. types(node(node(node(n)%child)%child)%type)%is_class
  end function is_certain_call

  recursive subroutine visit_call(n, unit)
    integer, intent(in) :: n, unit
    integer :: argument, head, procedure
    head = node(n)%child
    if (node(head)%kind == e_member) then
      call visit_indices(node(head)%child, unit)
      if (.not. is_certain_call(n)) call fill(node(head)%child, unit)
    else if (node(head)%kind /= e_name) then         ! the first part of a .plus. b
      call visit_indices(head, unit)
    end if
    argument = node(head)%next
    do while (argument > 0)
      if (value_of(argument) > 0) then
        if (node(argument)%kind /= e_alternate) call visit_indices(value_of(argument), unit)
        if (.not. is_certain_call(n)) call fill(value_of(argument), unit)
      end if
      argument = node(argument)%next
    end do
    procedure = procedure_of(n)
    if (procedure == 0) return
    if (calls == size(caller)) then
      caller = [caller, caller]
      call_node = [call_node, call_node]
      call_loop = [call_loop, call_loop]
    end if
    calls = calls + 1
    caller(calls) = unit
    call_node(calls) = n
    call_loop(calls) = loop
  end subroutine visit_call

  subroutine visit_defined_assignment(n, unit)
    integer, intent(in) :: n, unit
    call visit_indices(node(n)%child, unit)
    call visit(node(node(n)%child)%next, unit)
    call add_use(node(n)%child, unit, changes)
  end subroutine visit_defined_assignment

  subroutine add_effects_of_call(n, unit, loop, after, is_changed)
    integer, intent(in) :: n, unit, loop             ! loop: around the call, 0: none
    integer, intent(in) :: after                     ! only effects that are newer
    logical, intent(inout) :: is_changed
    integer :: actual(argument_limit), dummy(argument_limit), count, i, procedure, own, p, e, next, variable
    integer :: change, move
    procedure = procedure_of(n)
    move = node(n)%token
    change = node(n)%behind                          ! what the call itself does with two names for one variable is reported in the
    if (loop > 0) then                               ! called procedure. Lost memory is reported in both
      move = loop
      change = loop
    end if
    call list_arguments(n, procedure, actual, dummy, count)
    do i = 1, count
      p = path_of(actual(i))
      if (p == 0) cycle
      if (is_pointer(actual(i)) .and. .not. symbol(dummy(i))%is_pointer) then            ! the call gets what is behind the pointer
        call add_effect(unit, p, reads, node(n)%token, change, move, is_changed)
      else if (body(procedure) == 0) then
        if (symbol(dummy(i))%intent == intent_in) call add_effect(unit, p, reads, node(n)%token, change, move, is_changed)
        if (symbol(dummy(i))%intent /= intent_in) call add_effect(unit, p, fills, node(n)%token, change, move, is_changed)
        if (symbol(dummy(i))%intent == intent_out) call add_effect(unit, p, changes, node(n)%token, change, move, is_changed)
      else if (symbol(dummy(i))%is_value) then
        call add_effect(unit, p, reads, node(n)%token, change, move, is_changed)
      else
        own = path_with(0, dummy(i))
        e = first_effect(procedure)
        do while (e > 0)
          next = effect(e)%next                      ! unit can be the procedure
          if (effect(e)%time > after .and. variable_of(effect(e)%path) == dummy(i)) &
            call add_effect(unit, moved_path(effect(e)%path, own, p), bits_of(effect(e)%bits, is_common_place(actual(i), region_at(node(n)%token))), node(n)%token, change, move, is_changed)
          e = next
        end do
      end if
    end do
    if (body(procedure) == 0 .or. procedure == unit) return
    e = first_effect(procedure)
    do while (e > 0)
      variable = variable_of(effect(e)%path)
      if (effect(e)%time > after) then
        if (is_outside(variable, procedure) .and. is_seen(variable, unit)) then
          call add_effect(unit, (effect(e)%path), bits_of(effect(e)%bits, .true.), node(n)%token, change, move, is_changed)
        else if (is_kept(variable)) then
          call add_effect(unit, (effect(e)%path), iand(bits_of(effect(e)%bits, .true.), races), node(n)%token, change, move, is_changed)
        end if
      end if
      e = effect(e)%next
    end do
  contains
    function bits_of(bits, is_common) result(own_bits)           ! without races if the threads do not meet here
      integer, intent(in) :: bits
      logical, intent(in) :: is_common
      integer :: own_bits
      own_bits = bits
      if (iand(bits, races) == 0) return
      if (is_common .and. .not. is_protected(node(n)%token)) then
        if (is_reached_by_all(n, region_at(node(n)%token))) return
      end if
      own_bits = bits - races
    end function bits_of
  end subroutine add_effects_of_call

  function is_seen(variable, unit) result(answer)    ! a variable of a module, of the unit or of a procedure around it. Those of a
    integer, intent(in) :: variable, unit            ! procedure that is called again are other ones
    logical :: answer
    integer :: owner, place
    owner = owner_of(variable)
    answer = .true.
    if (owner == 0) return
    if (body(owner) == 0) return
    place = symbol(unit)%inner
    do while (place > 0)
      if (scope(place)%owner == owner) return
      place = scope(place)%outer
    end do
    answer = .false.
  end function is_seen

  function owner_of(variable) result(owner)
    integer, intent(in) :: variable
    integer :: owner, place
    place = symbol(variable)%scope
    do while (scope(place)%is_block)
      place = scope(place)%outer
    end do
    owner = scope(place)%owner
  end function owner_of

  function base_type(type) result(base)              ! 0: the type is not known, as in a program with a mistake
    integer, intent(in) :: type
    integer :: base
    base = 0
    if (type > 0) base = types(type)%base
  end function base_type

  function is_outside(variable, procedure) result(answer)        ! not declared in the procedure
    integer, intent(in) :: variable, procedure
    logical :: answer
    answer = owner_of(variable) /= procedure
  end function is_outside

end module effects
