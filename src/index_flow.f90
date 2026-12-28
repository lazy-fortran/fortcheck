! Indices outside the bounds of an array or text. value_flow follows the statements. This module keeps the values of integers and the
! bounds of arrays as sums of unknown values, and what conditions and loops say about them. A mistake is reported if the index is
! wrong each time the statement is reached, or in the first or last round of a loop in which it is always reached. That an array
! has at least no negative size is taken for granted.
module index_flow
  use, intrinsic :: iso_fortran_env, only: int64
  use fortran_tokens, only: token, k_name
  use messages, only: note, advise
  use tree, only: node, e_name, e_unary, e_binary, e_member, e_section, e_named, e_images, e_empty, e_parentheses, e_element, &
                  e_part, e_substring, e_intrinsic, e_call
  use expressions, only: operator_at, w_not, op_and, op_or, op_multiply, op_divide, op_add, op_subtract, op_equal, op_not_equal, op_less, &
                         op_less_equal, op_greater, op_greater_equal
  use rule_numbers, only: r_module, r_submodule, r_derived_type_def, r_interface_block, &
                          r_attr_spec, r_component_attr_spec, r_entity_decl, &
                          r_component_decl, r_array_spec, r_component_array_spec, r_assumed_size_spec, r_implied_shape_spec, &
                          r_assumed_implied_spec, r_explicit_shape_spec, r_assumed_shape_spec, r_block_construct, &
                          r_common_stmt, r_equivalence_stmt, r_volatile_stmt, r_namelist_stmt, r_main_program, &
                          r_function_subprogram, r_subroutine_subprogram, r_separate_module_subprogram, r_execution_part, &
                          r_case_value_range, r_case_value
  use symbols, only: symbol, symbols_used, types, entry, scope, s_component, s_constant, b_integer, b_logical, is_unsigned, &
                     b_character
  use intrinsics, only: i_size, i_max, i_min, i_lbound, i_ubound, i_len
  use constant_values, only: find_value
  use linear_forms, only: form_record, form, set_constant, set_unknown_form, set_new, combine, store_form, add_fact, facts, &
                          is_proven, unknowns
  use flow_state, only: number, own_count, variable, forms_of, state, silent, is_dead, form_place, facts_place, is_strict
  implicit none
  private
  public :: find_bounds, is_aliased, variable_at, find_constant, conditions, rounds, open_forms_of, is_counted, start_forms, forget_forms, form_of, keep_form, &
            copy_forms, set_allocated, set_target, check_indices, is_impossible, learn, learn_case, open_round, start_round, &
            has_certain_round, has_no_round, close_round, leave_rounds, check_overflow, check_range

  integer, allocatable :: shape_of(:)                ! node with the bounds of a symbol, 0: none
  logical, allocatable :: is_aliased(:)              ! a symbol whose storage has other names
  logical, allocatable :: is_reported(:)             ! a node

  integer :: conditions                              ! around the statement, without those that always hold

  ! The counted loops around the statement
  integer, parameter :: round_limit = 100
  integer :: rounds
  type :: round_record
    type(form_record) :: index, first, last          ! last: the value in the last round
    integer :: step                                  ! 1, -1, or 0: not known
    integer :: oldest                                ! number of unknown values before the loop
    integer :: facts                                 ! last one before the loop
    integer :: conditions
    integer :: level                                 ! of its construct, 0: none
    logical :: is_left                               ! perhaps not every round is reached or complete
  end type round_record
  type(round_record) :: round(round_limit)

contains

  ! ------ Declarations

  subroutine find_bounds()                           ! of all arrays in the program
    integer :: i
    allocate (shape_of(symbols_used), is_aliased(symbols_used), is_reported(size(node)))
    do i = 1, symbols_used
      shape_of(i) = 0
      is_aliased(i) = .false.
    end do
    do i = 1, size(node)
      is_reported(i) = .false.
    end do
    call find_bounds_in(1, 0)
  end subroutine find_bounds

  recursive subroutine find_bounds_in(n, place)      ! place: scope of the names
    integer, intent(in) :: n, place
    integer :: child, inside, s, usual
    inside = place
    usual = 0
    select case (node(n)%kind)
    case (r_execution_part, r_interface_block)
      if (node(n)%kind == r_interface_block) return
    case (r_module, r_submodule, r_main_program, r_function_subprogram, r_subroutine_subprogram, r_separate_module_subprogram)
      if (node(n)%symbol > 0) inside = symbol(node(n)%symbol)%inner
    case (r_block_construct)
      if (node(n)%symbol > 0) inside = node(n)%symbol
    case (r_derived_type_def)
      child = node(node(n)%child)%child
      inside = 0
      do while (child > 0)
        s = symbol_in(place, child)
        if (s > 0) inside = symbol(s)%inner
        child = node(child)%next
      end do
    case (r_common_stmt, r_equivalence_stmt, r_volatile_stmt, r_namelist_stmt)
      call mark_aliased(n, place)
    end select
    s = 0
    child = node(n)%child
    do while (child > 0)
      select case (node(child)%kind)
      case (0)
        s = symbol_in(inside, child)
      case (r_array_spec, r_component_array_spec, r_assumed_size_spec, r_implied_shape_spec, r_assumed_implied_spec)
        if (s > 0) shape_of(s) = child
      case (r_attr_spec, r_component_attr_spec)
        if (node(child)%child > 0) then
          if (is_shape(node(node(child)%child)%kind)) usual = node(child)%child
        end if
      case (r_entity_decl, r_component_decl)
        s = symbol_in(inside, node(child)%child)
        if (s > 0 .and. usual > 0) shape_of(s) = usual
        call find_bounds_in(child, inside)
        s = 0
      case default
        if (node(child)%kind < e_name) call find_bounds_in(child, inside)
      end select
      child = node(child)%next
    end do
  end subroutine find_bounds_in

  function is_shape(kind) result(answer)
    integer, intent(in) :: kind
    logical :: answer
    answer = kind == r_array_spec .or. kind == r_component_array_spec .or. kind == r_assumed_size_spec .or. &
             kind == r_implied_shape_spec .or. kind == r_assumed_implied_spec
  end function is_shape

  function symbol_in(place, n) result(s)             ! the name n in a scope, 0: none
    integer, intent(in) :: place, n
    integer :: s, e, name
    s = 0
    if (place == 0 .or. n == 0) return
    if (token(node(n)%token)%kind /= k_name) return
    name = token(node(n)%token)%value
    e = scope(place)%first
    do while (e > 0 .and. s == 0)
      if (entry(e)%name == name) s = entry(e)%symbol
      e = entry(e)%next
    end do
  end function symbol_in

  recursive subroutine mark_aliased(n, place)
    integer, intent(in) :: n, place
    integer :: child, s
    child = node(n)%child
    do while (child > 0)
      s = symbol_in(place, child)
      if (s > 0) is_aliased(s) = .true.
      call mark_aliased(child, place)
      child = node(child)%next
    end do
  end subroutine mark_aliased

  ! ------ Variables

  subroutine open_forms_of(k, is_named)              ! is_named: gets values in ways that are not followed
    integer, intent(in) :: k
    logical, intent(in) :: is_named
    integer :: s, base
    s = variable(k)
    forms_of(k) = 0
    if (symbol(s)%type == 0 .or. symbol(s)%rank < 0 .or. symbol(s)%corank > 0) return
    base = types(symbol(s)%type)%base
    if (symbol(s)%rank > 0 .or. base == b_character) then
      forms_of(k) = 1 + 2*symbol(s)%rank
    else if (is_signed(symbol(s)%type) .and. .not. (symbol(s)%is_pointer .or. symbol(s)%is_target .or. symbol(s)%is_allocatable .or. &
                                            is_named .or. is_aliased(s))) then
      forms_of(k) = 1
    end if
  end subroutine open_forms_of

  function is_signed(type) result(answer)            ! an integer whose sums do not begin again at 0
    integer, intent(in) :: type
    logical :: answer
    answer = types(type)%base == b_integer .and. .not. is_unsigned(type)
  end function is_signed

  function is_counted(k) result(answer)              ! the form is the value of an integer
    integer, intent(in) :: k
    logical :: answer
    answer = forms_of(k) == 1 .and. symbol(variable(k))%rank == 0
    if (answer) answer = is_signed(symbol(variable(k))%type)
  end function is_counted

  function is_changing(k) result(answer)             ! bounds that change when the program runs
    integer, intent(in) :: k
    logical :: answer
    answer = symbol(variable(k))%is_allocatable .or. symbol(variable(k))%is_pointer
  end function is_changing

  subroutine start_forms(first, last)                ! of variables, when their procedure or block begins
    integer, intent(in) :: first, last
    integer :: k
    do k = first, last
      if (is_counted(k)) call forget_forms(k)
      if (is_counted(k)) call need_forms(k)
    end do
    do k = first, last
      if (forms_of(k) > 0 .and. .not. is_counted(k) .and. .not. is_changing(k)) call need_forms(k)
    end do
  end subroutine start_forms

  subroutine forget_forms(k)
    integer, intent(in) :: k
    if (forms_of(k) == 0 .or. is_dead()) return
    if (is_counted(k) .or. is_changing(k)) state(form_place(k)) = 0
  end subroutine forget_forms

  recursive subroutine need_forms(k)                 ! new unknown values if nothing is known
    integer, intent(in) :: k
    type(form_record) :: f
    if (forms_of(k) == 0 .or. is_dead()) return
    if (state(form_place(k)) > 0) return
    if (is_counted(k)) then
      call set_new(f, largest_of(symbol(variable(k))%type))
      call store_form(f, state(form_place(k)))
    else
      call store_declared(k)
    end if
  end subroutine need_forms

  recursive subroutine store_declared(k)             ! length and bounds, as far as the declaration tells them
    integer, intent(in) :: k
    type(form_record) :: bounds(31), length
    integer :: s, dimension, i
    s = variable(k)
    call find_length(symbol(s)%type, length)
    if (.not. length%is_known) call set_new(length)
    dimension = 0
    if (shape_of(s) > 0) dimension = node(shape_of(s))%child
    do i = 1, symbol(s)%rank
      call find_dimension(s, dimension, bounds(2*i - 1), bounds(2*i))
      if (dimension > 0) dimension = node(dimension)%next
    end do
    call store_bounds(k, length, bounds)
  end subroutine store_declared

  recursive subroutine find_length(type, length)     ! of a text
    integer, intent(in) :: type
    type(form_record), intent(out) :: length
    call set_constant(int(types(type)%length, int64), length)
    length%is_known = types(type)%base == b_character .and. types(type)%length >= 0
  end subroutine find_length

  recursive subroutine find_dimension(s, n, lower, upper)
    integer, intent(in) :: s, n                      ! n: 0 if the declaration is not known
    type(form_record), intent(out) :: lower, upper
    integer :: bound
    call set_unknown_form(lower)
    call set_unknown_form(upper)
    if (n > 0 .and. .not. symbol(s)%is_allocatable .and. .not. symbol(s)%is_pointer) then
      bound = node(n)%child
      call set_constant(1_int64, lower)
      if (node(n)%kind == r_explicit_shape_spec) then
        if (node(bound)%next > 0) then
          call find_bound(s, node(bound)%child, lower)
          bound = node(bound)%next
        end if
        ! a (1) as the last dimension of an argument stands for a (*) in old programs
        if (symbol(s)%argument == 0 .or. node(n)%next > 0 .or. .not. is_one(node(bound)%child)) &
          call find_bound(s, node(bound)%child, upper)
      else if (node(n)%kind == r_assumed_shape_spec) then
        if (bound > 0) call find_bound(s, node(bound)%child, lower)
      else
        call set_unknown_form(lower)
      end if
    end if
    if (.not. lower%is_known) call set_new(lower)
    if (.not. upper%is_known) call set_new(upper)
  end subroutine find_dimension

  function is_one(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    integer(int64) :: value
    call find_constant(n, value, answer)
    answer = answer .and. value == 1
  end function is_one

  recursive subroutine find_bound(s, n, f)           ! in the declaration of s
    integer, intent(in) :: s, n
    type(form_record), intent(out) :: f
    integer(int64) :: value
    logical :: is_known, is_own
    call find_constant(n, value, is_known)
    call set_constant(value, f)
    if (is_known) return
    f%is_known = .false.
    is_own = .false.
    if (number(s) > 0) is_own = number(s) <= own_count          ! else the values are those of an earlier time
    if (is_own) call form_of(n, f)
  end subroutine find_bound

  subroutine store_bounds(k, length, bounds)
    integer, intent(in) :: k
    type(form_record), intent(in) :: length
    type(form_record), intent(inout) :: bounds(:)
    type(form_record) :: extent
    integer :: i, first, last
    call store_form(length, first)
    last = first
    do i = 1, symbol(variable(k))%rank
      call combine(bounds(2*i), -1_int64, bounds(2*i - 1), 1_int64, extent)
      if (extent%is_known .and. extent%terms == 0 .and. extent%value < 0) then          ! a(5:2)
        bounds(2*i) = bounds(2*i - 1)
        bounds(2*i)%value = bounds(2*i)%value - 1
      else
        call add_fact(extent, state(facts_place()))
      end if
      call store_form(bounds(2*i - 1), last)
      call store_form(bounds(2*i), last)
    end do
    if (last == 0) first = 0
    state(form_place(k)) = first
  end subroutine store_bounds

  ! ------ Values that are given

  subroutine keep_form(n, f)                         ! the variable n has got the value f
    integer, intent(in) :: n
    type(form_record), intent(in) :: f
    integer :: k
    k = variable_at(n)
    if (k == 0 .or. .not. f%is_known .or. is_dead()) return
    if (is_counted(k)) call store_form(f, state(form_place(k)))
  end subroutine keep_form

  function variable_at(n) result(k)                  ! 0: n is no name of a followed variable
    integer, intent(in) :: n
    integer :: k
    k = 0
    if (node(n)%kind /= e_name .or. node(n)%symbol == 0) return
    k = number(node(n)%symbol)
  end function variable_at

  subroutine copy_forms(k, first)                    ! k has got the memory of another array
    integer, intent(in) :: k, first
    if (forms_of(k) > 0 .and. .not. is_dead()) state(form_place(k)) = first
  end subroutine copy_forms

  subroutine set_target(k, n)                        ! k => n
    integer, intent(in) :: k, n
    integer :: other
    call forget_forms(k)
    other = variable_at(n)
    if (other == 0 .or. forms_of(k) == 0) return
    if (forms_of(other) /= forms_of(k) .or. is_counted(k) .or. is_counted(other)) return
    call need_forms(other)
    call copy_forms(k, state(form_place(other)))
  end subroutine set_target

  subroutine set_allocated(k, sizes)                 ! sizes: a(n, 0:m)
    integer, intent(in) :: k, sizes
    type(form_record) :: length, bounds(31)
    integer :: child, i
    call forget_forms(k)
    if (forms_of(k) < 3 .or. is_dead()) return
    child = node(node(sizes)%child)%next
    call find_length(symbol(variable(k))%type, length)
    if (.not. length%is_known) call set_new(length)
    do i = 1, symbol(variable(k))%rank
      if (child == 0) return
      call set_constant(1_int64, bounds(2*i - 1))
      if (node(child)%kind == e_section) then
        call form_of(node(child)%child, bounds(2*i - 1))
        call form_of(node(node(child)%child)%next, bounds(2*i))
      else if (node(child)%rank == 0) then
        call form_of(child, bounds(2*i))
      else
        return
      end if
      if (.not. bounds(2*i - 1)%is_known) call set_new(bounds(2*i - 1))
      if (.not. bounds(2*i)%is_known) call set_new(bounds(2*i))
      child = node(child)%next
    end do
    if (child == 0) call store_bounds(k, length, bounds)
  end subroutine set_allocated

  ! ------ Expressions

  subroutine find_constant(n, value, is_known)       ! also of what is no expression or has no type
    integer, intent(in) :: n
    integer(int64), intent(out) :: value
    logical, intent(out) :: is_known
    value = 0
    is_known = .false.
    if (node(n)%kind < e_name .or. node(n)%type == 0) return
    call find_value(n, value, is_known)
  end subroutine find_constant

  recursive subroutine form_of(n, f)                 ! the value of an integer expression
    integer, intent(in) :: n
    type(form_record), intent(out) :: f
    type(form_record) :: a, b, zero
    integer(int64) :: value
    integer :: k, right
    logical :: is_known
    call set_unknown_form(f)
    if (node(n)%kind == e_empty .or. node(n)%type == 0 .or. is_dead()) return
    if (.not. is_signed(node(n)%type) .or. node(n)%rank /= 0) return
    call find_constant(n, value, is_known)
    if (is_known) then
      call set_constant(value, f)
      return
    end if
    select case (node(n)%kind)
    case (e_name)
      k = variable_at(n)
      if (k == 0) return
      if (.not. is_counted(k)) return
      call need_forms(k)
      if (state(form_place(k)) > 0) f = form(state(form_place(k)))
    case (e_parentheses)
      call form_of(node(n)%child, f)
    case (e_unary, e_binary)
      call form_of(node(n)%child, a)
      call set_constant(0_int64, zero)
      if (node(n)%kind == e_unary) then
        if (operator_at(node(n)%token) == op_subtract) call combine(zero, -1_int64, a, 0_int64, f)
        if (operator_at(node(n)%token) == op_add) f = a
        return
      end if
      right = node(node(n)%child)%next
      call form_of(right, b)
      select case (operator_at(node(n)%token))
      case (op_add)
        call combine(a, 1_int64, b, 0_int64, f)
      case (op_subtract)
        call combine(a, -1_int64, b, 0_int64, f)
      case (op_multiply)
        if (a%is_known .and. a%terms == 0) call combine(zero, a%value, b, 0_int64, f)
        if (b%is_known .and. b%terms == 0) call combine(zero, b%value, a, 0_int64, f)
      end select
    case (e_intrinsic)
      if (node(n)%symbol == i_max .or. node(n)%symbol == i_min) then
        call form_of_limit(n, node(n)%symbol == i_max, f)
      else
        call form_of_inquiry(n, f)
      end if
    end select
  end subroutine form_of

  recursive subroutine form_of_limit(n, is_max, f)   ! max (a, b, ...): one of them, or a new value that is not smaller than each
    integer, intent(in) :: n
    logical, intent(in) :: is_max
    type(form_record), intent(out) :: f
    type(form_record) :: value, larger, difference
    integer :: a
    logical :: is_complete
    call set_unknown_form(f)
    is_complete = .true.
    a = node(node(n)%child)%next
    do while (a > 0)
      if (node(a)%kind == e_named) return
      call form_of(a, value)
      if (.not. value%is_known) then
        is_complete = .false.
      else if (.not. f%is_known) then
        f = value
      else
        call combine_limits(value, f, is_max, difference)
        if (.not. is_proven(difference, state(facts_place()))) then        ! f is perhaps not the limit
          call combine_limits(f, value, is_max, difference)
          if (is_proven(difference, state(facts_place()))) then
            f = value
          else
            call set_new(larger)
            call combine_limits(f, larger, is_max, difference)
            call add_fact(difference, state(facts_place()))
            call combine_limits(value, larger, is_max, difference)
            call add_fact(difference, state(facts_place()))
            f = larger
          end if
        end if
      end if
      a = node(a)%next
    end do
    if (is_complete .or. .not. f%is_known) return
    call set_new(larger)                             ! one of the values is not known
    call combine_limits(f, larger, is_max, difference)
    call add_fact(difference, state(facts_place()))
    f = larger
  end subroutine form_of_limit

  subroutine combine_limits(a, b, is_max, f)         ! f = b - a for max, a - b for min
    type(form_record), intent(in) :: a, b
    logical, intent(in) :: is_max
    type(form_record), intent(out) :: f
    if (is_max) then
      call combine(b, -1_int64, a, 0_int64, f)
    else
      call combine(a, -1_int64, b, 0_int64, f)
    end if
  end subroutine combine_limits

  recursive subroutine form_of_inquiry(n, f)         ! size (a), ubound (a, 1), len (s)
    integer, intent(in) :: n
    type(form_record), intent(out) :: f
    type(form_record) :: lower, upper
    integer :: i, a, second
    integer(int64) :: dimension
    logical :: is_known
    call set_unknown_form(f)
    i = node(n)%symbol
    if (i /= i_size .and. i /= i_lbound .and. i /= i_ubound .and. i /= i_len) return
    a = node(node(n)%child)%next
    if (a == 0) return
    second = node(a)%next
    dimension = 1
    if (node(a)%kind == e_named) return
    if (i == i_len) then
      if (second > 0) return
      if (node(a)%kind == e_name .or. node(a)%kind == e_element) call find_bounds_of(a, 0, lower, f)
      return
    end if
    if (second > 0) then
      if (node(second)%kind == e_named .or. node(second)%next > 0) return
      call find_constant(second, dimension, is_known)
      if (.not. is_known) return
    else if (node(a)%rank /= 1) then
      return
    end if
    if (dimension < 1 .or. dimension > node(a)%rank .or. (node(a)%kind /= e_name .and. node(a)%kind /= e_member)) return
    call find_bounds_of(a, int(dimension), lower, upper)
    if (i == i_size) then
      call combine(upper, -1_int64, lower, 1_int64, f)
    else if (i == i_lbound) then
      f = lower                                      ! 1 if there are no elements
      if (.not. (lower%terms == 0 .and. lower%value == 1)) f%is_known = .false.
    else
      f = upper
      if (.not. (lower%terms == 0 .and. lower%value == 1)) f%is_known = .false.
    end if
  end subroutine form_of_inquiry

  recursive subroutine find_bounds_of(n, dimension, lower, upper)          ! 0: of a text
    integer, intent(in) :: n, dimension
    type(form_record), intent(out) :: lower, upper
    integer :: s, k, i, first
    call set_unknown_form(lower)
    call set_unknown_form(upper)
    if (dimension == 0) then
      call set_constant(1_int64, lower)
      call find_length(node(n)%type, upper)
      if (upper%is_known) return
      if (node(n)%kind == e_element) then
        call find_bounds_of(node(n)%child, 0, lower, upper)
        return
      end if
    end if
    if ((node(n)%kind /= e_name .and. node(n)%kind /= e_member) .or. node(n)%symbol == 0) return
    s = node(n)%symbol
    if (node(n)%kind == e_name) then
      k = number(s)
      if (k > 0) then
        call need_forms(k)
        first = state(form_place(k))
        if (first == 0 .or. forms_of(k) < 1 + 2*dimension .or. is_counted(k)) return
        if (dimension == 0) then
          upper = form(first)
        else
          lower = form(first + 2*dimension - 1)
          upper = form(first + 2*dimension)
        end if
        return
      end if
    end if
    if (dimension == 0 .or. node(n)%rank == 0) return
    if (node(n)%kind == e_member .and. (symbol(s)%kind /= s_component .or. symbol(s)%rank == 0)) return
    if (node(n)%kind == e_name .and. symbol(s)%kind /= s_constant) return
    if (symbol(s)%is_allocatable .or. symbol(s)%is_pointer) return
    if (symbol(s)%rank == 1 .and. symbol(s)%elements >= 0) then
      call set_constant(symbol(s)%lower, lower)
      call set_constant(symbol(s)%lower + symbol(s)%elements - 1, upper)
    else if (shape_of(s) > 0) then
      i = node(shape_of(s))%child
      do k = 2, dimension
        if (i > 0) i = node(i)%next
      end do
      if (i > 0) call find_dimension(s, i, lower, upper)
    end if
  end subroutine find_bounds_of

  ! ------ Conditions

  function is_comparison(n) result(answer)           ! of integers
    integer, intent(in) :: n
    logical :: answer
    integer :: a, b, op
    answer = .false.
    if (node(n)%kind /= e_binary) return
    op = operator_at(node(n)%token)
    if (op < op_equal .or. op > op_greater_equal) return
    a = node(n)%child
    b = node(a)%next
    if (node(a)%type == 0 .or. node(b)%type == 0) return
    answer = is_signed(node(a)%type) .and. is_signed(node(b)%type) .and. node(a)%rank == 0 .and. &
             node(b)%rank == 0
  end function is_comparison

  ! first, second: what is not negative if the comparison n has this value. kind: 2 for both, 1 for the first one, 0 for a /= b
  subroutine compare(n, truth, first, second, kind)
    integer, intent(in) :: n
    logical, intent(in) :: truth
    type(form_record), intent(out) :: first, second
    integer, intent(out) :: kind
    type(form_record) :: a, b
    integer :: op
    call form_of(node(n)%child, a)
    call form_of(node(node(n)%child)%next, b)
    op = operator_at(node(n)%token)
    if (.not. truth) then
      select case (op)
      case (op_equal)
        op = op_not_equal
      case (op_not_equal)
        op = op_equal
      case (op_less)
        op = op_greater_equal
      case (op_less_equal)
        op = op_greater
      case (op_greater)
        op = op_less_equal
      case (op_greater_equal)
        op = op_less
      end select
    end if
    kind = 1
    call combine(a, -1_int64, b, 0_int64, first)
    call combine(b, -1_int64, a, 0_int64, second)
    select case (op)
    case (op_equal)
      kind = 2
    case (op_not_equal)
      kind = 0
    case (op_less)
      call combine(b, -1_int64, a, -1_int64, first)
    case (op_less_equal)
      first = second
    case (op_greater)
      call combine(a, -1_int64, b, -1_int64, first)
    end select
  end subroutine compare

  function is_negative(f) result(answer)             ! proven
    type(form_record), intent(in) :: f
    logical :: answer
    type(form_record) :: zero, opposite
    call set_constant(0_int64, zero)
    call combine(zero, -1_int64, f, -1_int64, opposite)
    answer = is_proven(opposite, state(facts_place()))
  end function is_negative

  recursive function is_impossible(n, truth) result(answer)      ! the condition n cannot have this value
    integer, intent(in) :: n
    logical, intent(in) :: truth
    logical :: answer
    type(form_record) :: first, second
    integer(int64) :: value
    integer :: kind, op, a
    logical :: is_known, right
    answer = .false.
    if (node(n)%type == 0 .or. is_dead()) return
    if (types(node(n)%type)%base /= b_logical .or. node(n)%rank /= 0) return
    call find_constant(n, value, is_known)
    if (is_known) then
      answer = (value /= 0) .neqv. truth
      return
    end if
    if (node(n)%kind == e_parentheses) then
      answer = is_impossible(node(n)%child, truth)
    else if (node(n)%kind == e_unary) then
      if (token(node(n)%token)%value == w_not) answer = is_impossible(node(n)%child, .not. truth)
    else if (is_comparison(n)) then
      call compare(n, truth, first, second, kind)
      if (kind > 0) answer = is_negative(first)
      if (kind == 2 .and. .not. answer) answer = is_negative(second)
      if (kind == 0) answer = first%is_known .and. first%terms == 0 .and. first%value == 0
    else if (node(n)%kind == e_binary) then
      op = operator_at(node(n)%token)
      a = node(n)%child
      if (op /= op_and .and. op /= op_or) return
      answer = is_impossible(a, truth)
      right = is_impossible(node(a)%next, truth)
      if ((op == op_and) .eqv. truth) then
        answer = answer .or. right
      else
        answer = answer .and. right
      end if
    end if
  end function is_impossible

  subroutine learn(n, truth)                         ! from a comparison
    integer, intent(in) :: n
    logical, intent(in) :: truth
    type(form_record) :: first, second
    integer :: kind
    if (.not. is_comparison(n) .or. is_dead()) return
    call compare(n, truth, first, second, kind)
    if (kind > 0) call add_fact(first, state(facts_place()))
    if (kind == 2) call add_fact(second, state(facts_place()))
  end subroutine learn

  subroutine learn_case(selector, n, can_be)         ! n: case (1:3, 5)
    integer, intent(in) :: selector, n
    logical, intent(out) :: can_be
    type(form_record) :: value, lower, upper
    integer :: child
    can_be = .true.
    call form_of(selector, value)
    child = node(node(n)%child)%child
    if (.not. value%is_known .or. child == 0) return ! or case default
    can_be = .false.
    do while (child > 0)
      call find_distance(value, child, lower, upper)
      if (.not. (is_negative(lower) .or. is_negative(upper))) can_be = .true.
      child = node(child)%next
    end do
    child = node(node(n)%child)%child
    if (.not. can_be .or. node(child)%next > 0) return
    call find_distance(value, child, lower, upper)
    call add_fact(lower, state(facts_place()))
    call add_fact(upper, state(facts_place()))
  end subroutine learn_case

  subroutine find_distance(value, n, lower, upper)   ! from the bounds of a range in case (). Not negative inside
    type(form_record), intent(in) :: value
    integer, intent(in) :: n
    type(form_record), intent(out) :: lower, upper
    type(form_record) :: bound
    integer :: child
    call set_unknown_form(lower)
    call set_unknown_form(upper)
    child = node(n)%child
    if (child == 0) return
    if (node(n)%kind == r_case_value) then
      call form_of(child, bound)
      call combine(value, -1_int64, bound, 0_int64, lower)
      call combine(bound, -1_int64, value, 0_int64, upper)
    else if (node(n)%kind == r_case_value_range) then
      do while (child > 0)
        if (node(child)%kind == r_case_value) then
          call form_of(node(child)%child, bound)
          if (node(child)%token == node(n)%token) call combine(value, -1_int64, bound, 0_int64, lower)
          if (node(child)%token /= node(n)%token) call combine(bound, -1_int64, value, 0_int64, upper)
        end if
        child = node(child)%next
      end do
    end if
  end subroutine find_distance

  ! ------ Loops

  subroutine open_round(first, last, by, level)      ! by: 0 without a step
    integer, intent(in) :: first, last, by, level
    type(form_record) :: step, distance
    if (is_dead() .or. rounds < 0 .or. rounds >= round_limit) then
      rounds = -abs(rounds) - 1                      ! until it is closed, nothing is concluded from loops
      return
    end if
    rounds = rounds + 1
    round(rounds)%oldest = unknowns
    round(rounds)%facts = state(facts_place())
    round(rounds)%conditions = conditions
    round(rounds)%level = level
    round(rounds)%is_left = .false.
    call set_unknown_form(round(rounds)%index)
    round(rounds)%index%unknown(1) = 0
    call form_of(first, round(rounds)%first)
    call form_of(last, round(rounds)%last)
    call set_constant(1_int64, step)
    if (by > 0) call form_of(by, step)
    round(rounds)%step = 0
    if (.not. step%is_known .or. step%terms > 0 .or. step%value == 0) then
      call set_unknown_form(round(rounds)%last)
      return
    end if
    if (abs(step%value) == 1) then
      round(rounds)%step = int(step%value)
      return
    end if
    call combine(round(rounds)%last, -1_int64, round(rounds)%first, 0_int64, distance)
    round(rounds)%last%is_known = .false.
    if (.not. distance%is_known .or. distance%terms > 0) return
    if (distance%value/step%value < 0 .or. (distance%value > 0 .neqv. step%value > 0)) return
    call set_constant(distance%value/step%value*step%value, distance)
    call combine(round(rounds)%first, 1_int64, distance, 0_int64, round(rounds)%last)
    round(rounds)%step = 1
    if (step%value < 0) round(rounds)%step = -1
  end subroutine open_round

  subroutine start_round(k)                          ! the variable k gets a value of which only the limits are known
    integer, intent(in) :: k
    type(form_record) :: f
    if (is_dead() .or. rounds < 1 .or. k == 0) return
    if (.not. is_counted(k)) return
    call set_new(f, largest_of(symbol(variable(k))%type))
    call store_form(f, state(form_place(k)))
    round(rounds)%index = f
    call add_limits(rounds, f)
  end subroutine start_round

  subroutine add_limits(r, f)                        ! f is a value of the variable of a loop
    integer, intent(in) :: r
    type(form_record), intent(in) :: f
    type(form_record) :: distance
    integer(int64) :: direction
    if (round(r)%step == 0) return
    direction = round(r)%step
    call combine(f, -1_int64, round(r)%first, 0_int64, distance)
    if (direction < 0) call combine(round(r)%first, -1_int64, f, 0_int64, distance)
    call add_fact(distance, state(facts_place()))
    call combine(round(r)%last, -1_int64, f, 0_int64, distance)
    if (direction < 0) call combine(f, -1_int64, round(r)%last, 0_int64, distance)
    call add_fact(distance, state(facts_place()))
  end subroutine add_limits

  function has_certain_round() result(answer)
    logical :: answer
    answer = .false.
    if (rounds > 0) answer = is_not_empty(rounds, round(rounds)%facts)
  end function has_certain_round

  function has_no_round() result(answer)
    logical :: answer
    type(form_record) :: distance
    answer = .false.
    if (rounds < 1) return
    if (round(rounds)%step == 0) return
    call combine(round(rounds)%last, -1_int64, round(rounds)%first, 0_int64, distance)
    if (round(rounds)%step < 0) call combine(round(rounds)%first, -1_int64, round(rounds)%last, 0_int64, distance)
    answer = is_negative(distance)
  end function has_no_round

  function is_not_empty(r, last) result(answer)
    integer, intent(in) :: r, last
    logical :: answer
    type(form_record) :: distance
    answer = .false.
    if (round(r)%step == 0) return
    if (round(r)%step > 0) then
      call combine(round(r)%last, -1_int64, round(r)%first, 0_int64, distance)
    else
      call combine(round(r)%first, -1_int64, round(r)%last, 0_int64, distance)
    end if
    answer = is_proven(distance, last)
  end function is_not_empty

  subroutine close_round(k)                          ! behind the loop its variable is behind the last value
    integer, intent(in) :: k
    type(form_record) :: f, distance
    logical :: has_value
    has_value = .false.
    if (k > 0) has_value = is_counted(k) .and. .not. is_dead()
    if (rounds < 0) then
      rounds = -rounds - 1
      if (has_value) call forget_forms(k)
      return
    end if
    if (.not. is_dead()) state(facts_place()) = round(rounds)%facts
    if (has_value) then
      call set_new(f, largest_of(symbol(variable(k))%type))
      call store_form(f, state(form_place(k)))
      call set_unknown_form(distance)
      if (round(rounds)%step > 0) call combine(f, -1_int64, round(rounds)%last, -1_int64, distance)
      if (round(rounds)%step < 0) call combine(round(rounds)%last, -1_int64, f, -1_int64, distance)
      call add_fact(distance, state(facts_place()))
    end if
    rounds = rounds - 1
  end subroutine close_round

  subroutine leave_rounds(level)                     ! of constructs from this level inwards
    integer, intent(in) :: level
    integer :: i
    do i = 1, rounds
      if (round(i)%level >= level .or. level == 0) round(i)%is_left = .true.
    end do
  end subroutine leave_rounds

  ! ------ Indices

  recursive subroutine check_indices(n)              ! of a variable
    integer, intent(in) :: n
    integer :: child, dimension
    type(form_record) :: lower, upper
    if (silent > 0 .or. is_dead()) return
    select case (node(n)%kind)
    case (e_element, e_part)
      call check_indices(node(n)%child)
      child = node(node(n)%child)%next
      dimension = 0
      do while (child > 0)
        dimension = dimension + 1
        if (.not. is_reported(child)) then
          call find_bounds_of(node(n)%child, dimension, lower, upper)
          call check_index(child, lower, upper)
        end if
        child = node(child)%next
      end do
    case (e_substring)
      call check_indices(node(n)%child)
      child = node(node(n)%child)%next
      if (child == 0 .or. is_reported(n)) return
      call find_bounds_of(node(n)%child, 0, lower, upper)
      call check_index(child, lower, upper)
    case (e_member, e_images)
      call check_indices(node(n)%child)
    end select
  end subroutine check_indices

  subroutine check_index(n, lower, upper)
    integer, intent(in) :: n
    type(form_record), intent(in) :: lower, upper
    type(form_record) :: first, last, distance
    integer :: a, b
    if (node(n)%kind /= e_section) then
      call form_of(n, first)
      call check_limit(n, n, first, upper, .true.)
      call check_limit(n, n, lower, first, .false.)
      return
    end if
    a = node(n)%child                                ! first : last : step
    b = node(a)%next
    if (node(b)%next > 0) then
      if (.not. is_one(node(b)%next)) return
    end if
    first = lower
    last = upper
    if (node(a)%kind /= e_empty) call form_of(a, first)
    if (node(b)%kind /= e_empty) call form_of(b, last)
    call combine(first, -1_int64, last, -1_int64, distance)
    if (is_proven(distance, state(facts_place()))) return          ! no elements
    if (node(b)%kind /= e_empty) call check_limit(n, b, last, upper, .true.)
    if (node(a)%kind /= e_empty) call check_limit(n, a, lower, first, .false.)
  end subroutine check_index

  ! large has to be at most small. at: where the mistake is
  subroutine check_limit(n, at, large, small, is_above)
    integer, intent(in) :: n, at
    type(form_record), intent(in) :: large, small
    logical, intent(in) :: is_above
    type(form_record) :: distance
    integer :: old_facts, where, place
    if (is_reported(n)) return
    call combine(large, -1_int64, small, -1_int64, distance)
    where = -1
    if (distance%is_known) then
      old_facts = facts
      call try_rounds(rounds, 0, distance, state(facts_place()), where)
      facts = old_facts
      if (where == 0) then
        if (depends_on_empty(distance)) return
      end if
    end if
    if (where < 0) then
      if (is_strict) call check_proof(n, at, large, small, is_above)
      return
    end if
    is_reported(n) = .true.
    place = at
    do while (node(place)%child > 0 .and. (node(place)%kind == e_binary .or. node(place)%kind == e_intrinsic .or. &
                                           node(place)%kind == e_call .or. node(place)%kind == e_element .or. &
                                           node(place)%kind == e_member))
      place = node(place)%child
    end do
    if (is_above) then
      call report(node(place)%token, 'above the upper bound', where)
    else
      call report(node(place)%token, 'below the lower bound', where)
    end if
  end subroutine check_limit

  subroutine check_overflow(n)                       ! of an operator between integers
    integer, intent(in) :: n
    type(form_record) :: f
    if (silent > 0 .or. is_dead() .or. node(n)%type == 0) return
    if (.not. is_signed(node(n)%type) .or. node(n)%rank /= 0) return
    call form_of(n, f)
    call check_range(n, node(n)%type, f)
    if (is_strict) call prove_range(n, f)
  end subroutine check_overflow

  subroutine prove_range(n, f)                       ! f is the value of n
    integer, intent(in) :: n
    type(form_record), intent(in) :: f
    type(form_record) :: limit, above, below
    integer(int64) :: largest
    integer :: child, part
    largest = largest_of(node(n)%type)
    if (largest == 0 .or. operator_at(node(n)%token) == op_divide) return
    child = node(n)%child
    do while (child > 0)                             ! what is wrong there is the cause
      part = child
      do while (node(part)%kind == e_parentheses .or. node(part)%kind == e_unary)
        part = node(part)%child
      end do
      if (is_reported(part)) is_reported(n) = .true.
      child = node(child)%next
    end do
    if (is_reported(n)) return
    call set_constant(largest, limit)
    call combine(limit, -1_int64, f, 0_int64, above)
    call combine(f, 1_int64, limit, 1_int64, below)
    if (is_proven(above, state(facts_place())) .and. is_proven(below, state(facts_place()))) return
    is_reported(n) = .true.
    call advise(node(n)%token, '[not-proven] perhaps outside the range of this kind of integer')
    call add_fact(above, state(facts_place()))       ! the statements behind it are only reached if it is right
    call add_fact(below, state(facts_place()))
  end subroutine prove_range

  function largest_of(type) result(largest)          ! 0: no integer, or one that is too large for the sums here
    integer, intent(in) :: type
    integer(int64) :: largest
    largest = 0
    if (type == 0) return
    if (is_signed(type) .and. types(type)%kind >= 1 .and. types(type)%kind <= 4) &
      largest = 2_int64**(8*types(type)%kind - 1) - 1
  end function largest_of

  subroutine check_range(n, type, f)                 ! the value f of n fits into this type of integer
    integer, intent(in) :: n, type
    type(form_record), intent(in) :: f
    type(form_record) :: limit, distance
    integer(int64) :: largest
    integer :: old_facts, where
    if (silent > 0 .or. is_dead() .or. .not. f%is_known .or. type == 0) return
    if (.not. is_signed(type) .or. types(type)%kind < 1 .or. types(type)%kind > 4 .or. is_reported(n)) return
    largest = 2_int64**(8*types(type)%kind - 1) - 1
    call set_constant(largest + 1, limit)
    call combine(f, -1_int64, limit, 0_int64, distance)
    old_facts = facts
    call try_rounds(rounds, 0, distance, state(facts_place()), where)
    if (where < 0) then
      call set_constant(-largest - 2, limit)
      call combine(limit, -1_int64, f, 0_int64, distance)
      call try_rounds(rounds, 0, distance, state(facts_place()), where)
    end if
    facts = old_facts
    if (where < 0) return
    if (where == 0) then
      if (depends_on_empty(distance)) return
    end if
    is_reported(n) = .true.
    call report(node(n)%token, 'outside the range of this kind of integer', where)
  end subroutine check_range

  subroutine check_proof(n, at, large, small, is_above)          ! that large is at most small
    integer, intent(in) :: n, at
    type(form_record), intent(in) :: large, small
    logical, intent(in) :: is_above
    type(form_record) :: distance
    call combine(small, -1_int64, large, 0_int64, distance)
    if (is_proven(distance, state(facts_place()))) return
    if (is_above) then
      call advise(node(at)%token, '[not-proven] perhaps above the upper bound')
    else
      call advise(node(at)%token, '[not-proven] perhaps below the lower bound')
    end if
    call add_fact(distance, state(facts_place()))    ! the statements behind it are only reached if it is right
  end subroutine check_proof

  ! Wrong in every round of a loop that perhaps never has one, such as i = n + 1, m
  function depends_on_empty(f) result(answer)
    type(form_record), intent(in) :: f
    logical :: answer
    integer :: r, i
    answer = .false.
    do r = 1, rounds
      do i = 1, f%terms
        if (round(r)%index%is_known .and. f%unknown(i) == round(r)%index%unknown(1)) &
          answer = answer .or. .not. is_not_empty(r, round(r)%facts)
      end do
    end do
  end function depends_on_empty

  subroutine report(place, text, where)
    integer, intent(in) :: place, where
    character(len=*), intent(in) :: text
    select case (where)
    case (0)
      call note(place, text)
    case (1)
      call note(place, text//' in the first round of a loop')
    case (2)
      call note(place, text//' in the last round of a loop')
    case default
      call note(place, text//' in a round of the loops')
    end select
  end subroutine report

  ! Whether f is not negative in all rounds, or in the first or last round of the loops 1 to r.
  ! where: 0: always, 1: first round, 2: last round, 3: rounds of several loops, -1: not proven
  recursive subroutine try_rounds(r, before, f, last, where)
    integer, intent(in) :: r, before, last           ! before: where for the loops inside
    type(form_record), intent(in) :: f
    integer, intent(out) :: where
    type(form_record) :: value
    integer :: i, inner, now
    where = -1
    if (is_proven(f, last)) then
      where = before
      return
    end if
    if (r < 1 .or. r < rounds - 2) return
    if (round(r)%is_left .or. round(r)%conditions /= conditions) return
    do i = 0, 2
      if (i == 0) then
        call try_rounds(r - 1, before, f, last, where)
      else
        value = round(r)%first
        if (i == 2) value = round(r)%last
        inner = last
        call add_equal(round(r)%index, value, inner)
        if (inner /= last) then
          if (are_reached(r, value)) then
            now = i
            if (before > 0) now = 3
            call try_rounds(r - 1, now, f, inner, where)
          end if
        end if
      end if
      if (where >= 0) return
    end do
  end subroutine try_rounds

  subroutine add_equal(a, b, last)
    type(form_record), intent(in) :: a, b
    integer, intent(inout) :: last
    type(form_record) :: difference
    call combine(a, -1_int64, b, 0_int64, difference)
    call add_fact(difference, last)
    call combine(b, -1_int64, a, 0_int64, difference)
    call add_fact(difference, last)
  end subroutine add_equal

  ! The loops inside r have a round when the variable of r has this value: always, or whether they have one does not depend on r
  function are_reached(r, value) result(answer)
    integer, intent(in) :: r
    type(form_record), intent(in) :: value
    logical :: answer
    integer :: i, last
    answer = .true.
    do i = r + 1, rounds
      if (is_older(round(i)%first, round(r)%oldest) .and. is_older(round(i)%last, round(r)%oldest)) cycle
      last = round(i)%facts
      call add_equal(round(r)%index, value, last)
      if (.not. is_not_empty(i, last)) answer = .false.
    end do
  end function are_reached

  function is_older(f, limit) result(answer)
    type(form_record), intent(in) :: f
    integer, intent(in) :: limit
    logical :: answer
    integer :: i
    answer = f%is_known
    do i = 1, f%terms
      if (f%unknown(i) > limit) answer = .false.
    end do
  end function is_older

end module index_flow
