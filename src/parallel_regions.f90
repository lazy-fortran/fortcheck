! Where several threads run the same statements, and what is shared there: the regions of OpenMP with their clauses. In doubt nothing is
! shared, so that no rule built on this reports what is right. Regions for accelerators are left out.
module parallel_regions
  use fortstd_string, only: to_lower
  use fortran_tokens, only: source_text, token, statement, statement_of, statements, k_name, k_integer
  use omp_directives, only: directive, directive_count, find_directives
  use tree, only: node, nodes, e_name, e_literal, e_unary, e_binary, e_member, e_section, e_empty, e_images, e_parentheses, e_element, &
                  e_part, e_substring, e_intrinsic, e_call
  use expressions, only: operator_at, op_equal, op_not_equal, op_less, op_less_equal, op_greater, op_greater_equal
  use rule_numbers, only: r_do_construct, r_loop_control, r_if_construct, r_if_then_stmt, r_else_if_stmt, r_if_stmt, r_case_construct, &
                          r_select_type_construct, r_select_rank_construct, r_where_construct, r_where_stmt, &
                          r_main_program, r_function_subprogram, r_subroutine_subprogram, r_separate_module_subprogram, &
                          r_cycle_stmt, r_exit_stmt, r_return_stmt, r_goto_stmt, r_stop_stmt, r_error_stop_stmt
  use symbols, only: symbol, symbols_used, scope, s_variable, s_constant, s_module
  use tree, only: child_of_kind
  implicit none
  private
  public :: open_regions, region_at, is_in_tree, is_protected, is_private, is_written_by_all, is_common_place, &
            is_reached_by_all, is_kept, mark_changed, variable_of_loop, is_divided_loop, loop_inside
  public :: section_record, critical_section, critical_sections, section_at, is_certain_in, is_apart, unit_at

  integer, parameter :: w_parallel = 1, w_loop = 2, w_shield = 4, w_target = 8, w_end = 16

  type :: extent_record                              ! of a directive with something behind it
    integer :: directive
    integer :: bits
    integer :: first, last                           ! tokens
  end type extent_record
  type(extent_record), allocatable :: extent(:)

  type :: section_record                             ! a critical one
    integer :: first, last                           ! tokens
    character(len=:), allocatable :: name
  end type section_record
  type(section_record), allocatable :: critical_section(:)

  integer :: regions                                 ! parallel ones
  integer, allocatable :: region_first(:), region_last(:)
  integer, allocatable :: parent(:)                  ! node around each node of the tree
  integer, allocatable :: loop_at(:)                 ! token: the loop that begins there, 0: none
  integer, allocatable :: end_from(:)                ! token: last one of the construct that begins there
  integer, allocatable :: unit_of(:)                 ! token: the first one of the procedure around it
  logical, allocatable :: is_divided(:)              ! node: a loop whose rounds are divided among the threads
  logical, allocatable :: is_of_thread(:)            ! symbol: threadprivate
  integer, allocatable :: changed_in(:)              ! symbol: the last region that is known to change it
  integer, allocatable :: loop_with(:)               ! symbol: the last loop with this variable
  integer, allocatable :: loop_before(:)             ! node: another loop with the same variable

contains

  subroutine open_regions()
    integer :: n, d
    call find_directives()
    allocate (extent(0), region_first(0), region_last(0), critical_section(0))
    allocate (parent(nodes), loop_at(size(token)), end_from(size(token)), unit_of(size(token)), is_divided(nodes), loop_before(nodes))
    allocate (is_of_thread(symbols_used), changed_in(symbols_used), loop_with(symbols_used))
    parent = 0
    loop_at = 0
    end_from = 0
    unit_of = 0
    is_divided = .false.
    is_of_thread = .false.
    changed_in = 0
    loop_with = 0
    loop_before = 0
    regions = 0
    call find_parents(1)
    do n = 1, nodes
      if (node(n)%kind == r_do_construct .and. parent(n) > 0) call add_loop(n)
    end do
    do d = 1, directive_count
      if (word(directive(d)%first) == 'threadprivate') then
        call mark_threadprivate(d)
      else
        call add_extent(d)
      end if
    end do
    call add_locks()
  end subroutine open_regions

  function is_divided_loop(n) result(answer)         ! its rounds are divided among the threads
    integer, intent(in) :: n
    logical :: answer
    answer = is_divided(n)
  end function is_divided_loop

  function is_in_tree(n) result(answer)              ! the parser has made other nodes and then gone back
    integer, intent(in) :: n
    logical :: answer
    answer = parent(n) > 0
  end function is_in_tree

  recursive subroutine find_parents(n)
    integer, intent(in) :: n
    integer :: child
    child = node(n)%child
    do while (child > 0)
      parent(child) = n
      if (node(child)%kind < e_name) end_from(node(child)%token) = max(end_from(node(child)%token), node(child)%behind - 1)
      select case (node(child)%kind)
      case (r_main_program, r_function_subprogram, r_subroutine_subprogram, r_separate_module_subprogram)
        unit_of(node(child)%token:node(child)%behind) = node(child)%token
      end select
      call find_parents(child)
      child = node(child)%next
    end do
  end subroutine find_parents

  subroutine add_loop(n)
    integer, intent(in) :: n
    integer :: s
    loop_at(node(n)%token) = n
    s = variable_of_loop(n)
    if (s == 0) return
    loop_before(n) = loop_with(s)
    loop_with(s) = n
  end subroutine add_loop

  function control_of(n) result(control)             ! i = 1, n: the node of i, 0: no counted loop
    integer, intent(in) :: n
    integer :: control
    control = child_of_kind(node(n)%child, r_loop_control)
    if (control == 0) return
    control = node(control)%child
    if (control == 0) return
    if (node(control)%kind /= e_name .or. node(control)%next == 0) control = 0
  end function control_of

  function variable_of_loop(n) result(s)
    integer, intent(in) :: n
    integer :: s
    s = control_of(n)
    if (s > 0) s = node(s)%symbol
  end function variable_of_loop

  function word(t) result(text)
    integer, intent(in) :: t
    character(len=:), allocatable :: text
    integer :: i
    allocate (character(len=token(t)%length) :: text)
    do i = 1, len(text)
      text(i:i) = source_text%c(token(t)%place + i - 1)
    end do
    text = to_lower(text)
  end function word

  ! ------ Directives

  subroutine read_name(d, bits, name)                ! name: what an end has to repeat
    integer, intent(in) :: d
    integer, intent(out) :: bits
    character(len=:), allocatable, intent(out) :: name
    character(len=:), allocatable :: text
    integer :: t
    bits = 0
    name = ''
    do t = directive(d)%first, directive(d)%last
      if (token(t)%kind /= k_name) exit
      text = word(t)
      select case (text)
      case ('end')
        bits = ior(bits, w_end)
        cycle
      case ('parallel')
        bits = ior(bits, w_parallel)
      case ('do', 'distribute', 'taskloop', 'loop', 'simd')
        if (text /= 'simd') bits = ior(bits, w_loop)
      case ('critical', 'atomic', 'single', 'master', 'masked', 'ordered', 'sections', 'workshare', 'task')
        bits = ior(bits, w_shield)
      case ('target', 'teams')
        bits = ior(bits, w_target)
      case default
        exit
      end select
      name = name//' '//text
    end do
  end subroutine read_name

  subroutine add_extent(d)
    integer, intent(in) :: d
    character(len=:), allocatable :: name
    integer :: bits, first, last, loop, k, levels
    type(section_record) :: section
    call read_name(d, bits, name)
    if (bits == 0 .or. iand(bits, w_end) > 0) return
    first = directive(d)%behind
    if (iand(bits, w_loop) > 0) then
      loop = loop_at(first)
      if (loop == 0) return
      last = node(loop)%behind - 1
      levels = number_in(d, 'collapse')
      do k = 1, levels
        if (loop == 0) exit
        is_divided(loop) = .true.
        loop = loop_inside(loop)
      end do
    else
      call find_end(d, name, last)
      if (last == 0) last = end_of_statement(first)
    end if
    extent = [extent, extent_record(d, bits, first, last)]
    if (name == ' critical') then
      section%first = first
      section%last = last
      section%name = critical_name(d)
      critical_section = [critical_section, section]
    end if
    if (iand(bits, w_parallel) == 0 .or. iand(bits, w_target) > 0) return
    regions = regions + 1
    region_first = [region_first, first]
    region_last = [region_last, last]
  end subroutine add_extent

  function critical_name(d) result(name)             ! critical (name)
    integer, intent(in) :: d
    character(len=:), allocatable :: name
    name = ''
    if (directive(d)%last < directive(d)%first + 2) return
    if (token(directive(d)%first + 1)%length /= 1 .or. token(directive(d)%first + 2)%kind /= k_name) return
    if (source_text%c(token(directive(d)%first + 1)%place) == '(') name = word(directive(d)%first + 2)
  end function critical_name

  subroutine find_end(d, name, last)                 ! 0: none
    integer, intent(in) :: d
    character(len=*), intent(in) :: name
    integer, intent(out) :: last
    character(len=:), allocatable :: other
    integer :: i, bits, depth
    last = 0
    depth = 1
    do i = d + 1, directive_count
      call read_name(i, bits, other)
      if (other /= name) cycle
      if (iand(bits, w_end) > 0) then
        depth = depth - 1
      else if (name == ' atomic') then               ! the end is only needed for several statements
        return
      else
        depth = depth + 1
      end if
      if (depth > 0) cycle
      if (unit_of(directive(i)%behind) == unit_of(directive(d)%behind)) last = directive(i)%behind - 1
      return
    end do
  end subroutine find_end

  function end_of_statement(t) result(last)          ! or of the construct that begins there
    integer, intent(in) :: t
    integer :: last
    last = max(t, end_from(t))
    if (statement_of(t) < statements) last = max(last, statement(statement_of(t) + 1)%first - 1)
  end function end_of_statement

  function loop_inside(loop) result(inner)           ! 0: none
    integer, intent(in) :: loop
    integer :: inner, n
    inner = 0
    n = node(node(loop)%child)%next
    if (n > 0) n = node(n)%child
    do while (n > 0 .and. inner == 0)
      if (node(n)%kind == r_do_construct) inner = n
      n = node(n)%next
    end do
  end function loop_inside

  function number_in(d, clause) result(value)        ! collapse(2). 1 without the clause
    integer, intent(in) :: d
    character(len=*), intent(in) :: clause
    integer :: value, t, state
    character(len=:), allocatable :: text
    value = 1
    do t = directive(d)%first, directive(d)%last - 2
      if (token(t)%kind /= k_name .or. token(t + 2)%kind /= k_integer) cycle
      if (word(t) /= clause) cycle
      text = word(t + 2)
      read (text, *, iostat=state) value
      if (state /= 0) value = 1
    end do
  end function number_in

  subroutine mark_threadprivate(d)                   ! names of variables or, between slashes, of common blocks
    integer, intent(in) :: d
    integer :: t, s
    do t = directive(d)%first + 1, directive(d)%last
      if (token(t)%kind /= k_name) cycle
      do s = 1, symbols_used
        if (symbol(s)%name == token(t)%value .and. symbol(s)%kind == s_variable) is_of_thread(s) = .true.
      end do
    end do
  end subroutine mark_threadprivate

  subroutine add_locks()                             ! from omp_set_lock or table_lock to the last unlock before the next lock
    integer :: t, open, unit
    if (directive_count == 0) return
    open = 0
    unit = 0
    do t = 1, directive(1)%first - 1
      if (token(t)%kind /= k_name .or. token(t)%length < 4) cycle
      if (unit_of(t) /= unit) open = 0
      select case (lock_word(word(t)))
      case ('lock')
        extent = [extent, extent_record(0, w_shield, t, t)]
        open = size(extent)
        unit = unit_of(t)
      case ('unlock')
        if (open > 0) extent(open)%last = t
      end select
    end do
  end subroutine add_locks

  function lock_word(name) result(found)             ! the part of a name between _ that says it
    character(len=*), intent(in) :: name
    character(len=6) :: found
    integer :: first, last
    found = ''
    first = 1
    do while (first <= len(name))
      last = index(name(first:)//'_', '_') + first - 2
      if (name(first:last) == 'lock' .or. name(first:last) == 'unlock') found = name(first:last)
      if (name(first:last) == 'unset') then
        found = 'unlock'
        return
      end if
      first = last + 2
    end do
  end function lock_word

  ! ------ Critical sections

  function critical_sections() result(count)
    integer :: count
    count = size(critical_section)
  end function critical_sections

  function section_at(t) result(section)             ! 0: none
    integer, intent(in) :: t
    integer :: section, i
    section = 0
    do i = 1, size(critical_section)
      if (critical_section(i)%first <= t .and. t <= critical_section(i)%last) section = i
    end do
  end function section_at

  function unit_at(t) result(unit)                   ! the first token of the procedure around t
    integer, intent(in) :: t
    integer :: unit
    unit = unit_of(t)
  end function unit_at

  function is_certain_in(n, section) result(answer)  ! no condition in the section decides whether n is reached
    integer, intent(in) :: n, section
    logical :: answer
    integer :: outer
    answer = .true.
    outer = parent(n)
    do while (outer > 0 .and. answer)
      if (node(outer)%token < critical_section(section)%first) return
      answer = .not. is_choice(outer) .and. node(outer)%kind /= r_do_construct
      outer = parent(outer)
    end do
  end function is_certain_in

  function is_choice(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    select case (node(n)%kind)
    case (r_if_stmt, r_if_construct, r_case_construct, r_select_type_construct, r_select_rank_construct, r_where_construct, r_where_stmt)
      answer = .true.
    case default
      answer = .false.
    end select
  end function is_choice

  function is_apart(a, b) result(answer)             ! b perhaps does not follow a: another branch, a jump or a barrier between them
    integer, intent(in) :: a, b
    logical :: answer
    integer :: outer, n, d
    answer = .false.
    outer = parent(a)
    do while (outer > 0)
      if (node(outer)%token <= node(b)%token .and. node(b)%token < node(outer)%behind) exit
      outer = parent(outer)
    end do
    if (outer > 0) answer = is_choice(outer)
    do n = 1, size(parent)
      if (answer) return
      if (node(n)%token <= node(a)%token .or. node(n)%token >= node(b)%token .or. parent(n) == 0) cycle
      select case (node(n)%kind)
      case (r_cycle_stmt, r_exit_stmt, r_return_stmt, r_goto_stmt, r_stop_stmt, r_error_stop_stmt)
        answer = .true.
      end select
    end do
    do d = 1, directive_count
      if (directive(d)%behind <= node(a)%token .or. directive(d)%behind > node(b)%token) cycle
      if (word(directive(d)%first) == 'barrier') answer = .true.
    end do
  end function is_apart

  ! ------ Questions about a place

  function region_at(t) result(region)               ! the innermost parallel one, 0: none
    integer, intent(in) :: t
    integer :: region, r
    region = 0
    do r = 1, regions
      if (region_first(r) <= t .and. t <= region_last(r)) region = r
    end do
  end function region_at

  function is_protected(t) result(answer)            ! one thread at a time, or on an accelerator
    integer, intent(in) :: t
    logical :: answer
    integer :: i
    answer = .false.
    do i = 1, size(extent)
      if (extent(i)%first <= t .and. t <= extent(i)%last) answer = answer .or. iand(extent(i)%bits, w_shield + w_target) > 0
    end do
  end function is_protected

  function is_private(s, t, region) result(answer)   ! each thread has its own s at the token t
    integer, intent(in) :: s, t, region              ! region: 0 for a procedure that threads perhaps call
    logical :: answer
    integer :: i, loop, first, last
    answer = is_of_thread(s)
    if (answer) return
    if (region == 0) then
      answer = .not. is_kept(s) .and. .not. is_of_module(s)
      return
    end if
    first = region_first(region)
    last = region_last(region)
    answer = symbol(s)%token >= first .and. symbol(s)%token <= last            ! declared in a block
    loop = loop_with(s)
    do while (loop > 0 .and. .not. answer)
      answer = node(loop)%token >= first .and. node(loop)%token <= last
      loop = loop_before(loop)
    end do
    do i = 1, size(extent)
      if (answer) return
      if (extent(i)%directive == 0 .or. extent(i)%first > t .or. t > extent(i)%last) cycle
      answer = gives_own(extent(i)%directive, symbol(s)%name)
    end do
  end function is_private

  function gives_own(d, name) result(answer)         ! a clause makes the variable private
    integer, intent(in) :: d, name
    logical :: answer
    integer :: t, depth
    character(len=:), allocatable :: clause
    logical :: is_default, is_shared, is_listed
    answer = .false.
    is_default = .false.
    is_shared = .false.
    depth = 0
    clause = ''
    do t = directive(d)%first, directive(d)%last
      if (token(t)%length == 1) then
        if (source_text%c(token(t)%place) == '(') depth = depth + 1
        if (source_text%c(token(t)%place) == ')') depth = depth - 1
      end if
      if (token(t)%kind /= k_name) cycle
      if (depth == 0) then
        clause = word(t)
        cycle
      end if
      is_listed = depth == 1 .and. token(t)%value == name
      select case (clause)
      case ('private', 'firstprivate', 'lastprivate', 'linear', 'reduction', 'in_reduction', 'task_reduction', 'copyin', 'copyprivate')
        answer = answer .or. is_listed
      case ('shared')
        is_shared = is_shared .or. is_listed
      case ('default')
        is_default = index(word(t), 'private') > 0
      end select
    end do
    answer = answer .or. (is_default .and. .not. is_shared)
  end function gives_own

  function is_kept(s) result(answer)                 ! a variable of a procedure that all calls share
    integer, intent(in) :: s
    logical :: answer
    answer = symbol(s)%kind == s_variable .and. symbol(s)%argument == 0 .and. (symbol(s)%is_saved .or. symbol(s)%start > 0) .and. &
             .not. is_of_module(s)
  end function is_kept

  function is_of_module(s) result(answer)
    integer, intent(in) :: s
    logical :: answer
    integer :: owner
    answer = .false.
    if (symbol(s)%scope == 0) return
    owner = scope(symbol(s)%scope)%owner
    if (owner > 0) answer = symbol(owner)%kind == s_module
  end function is_of_module

  subroutine mark_changed(region, s)
    integer, intent(in) :: region, s
    changed_in(s) = region
  end subroutine mark_changed

  ! The variable n is written by all threads at the same place, and nothing protects it
  function is_written_by_all(n, root) result(answer) ! root: the name of the variable
    integer, intent(in) :: n, root
    logical :: answer
    integer :: region, t
    answer = .false.
    t = node(root)%token
    region = region_at(t)
    if (node(root)%symbol == 0) return
    if (region == 0) then                            ! an argument is what the caller gives
      if (is_of_thread(node(root)%symbol)) return
      if (symbol(node(root)%symbol)%argument == 0 .and. is_private(node(root)%symbol, t, 0)) return
    else
      if (is_private(node(root)%symbol, t, region)) return
    end if
    if (.not. is_common_place(n, region)) return
    if (is_protected(t)) return
    answer = is_reached_by_all(n, region)
  end function is_written_by_all

  recursive function is_common_place(n, region) result(answer)       ! the same element for all threads
    integer, intent(in) :: n, region
    logical :: answer
    integer :: part, i
    answer = .true.
    part = n
    do while (part > 0 .and. answer)
      select case (node(part)%kind)
      case (e_element, e_part, e_substring)
        i = node(node(part)%child)%next
        do while (i > 0)
          answer = answer .and. is_common(i, region)
          i = node(i)%next
        end do
      case (e_member)
        if (node(part)%symbol > 0) answer = .not. symbol(node(part)%symbol)%is_pointer
      case (e_name)
        if (node(part)%symbol > 0) answer = answer .and. .not. is_of_thread(node(part)%symbol)
        exit
      case default
        answer = .false.
      end select
      part = node(part)%child
    end do
  end function is_common_place

  recursive function is_common(n, region) result(answer)             ! a value that is the same for all threads
    integer, intent(in) :: n, region
    logical :: answer
    integer :: child, s
    answer = .false.
    select case (node(n)%kind)
    case (e_literal, e_empty)
      answer = .true.
    case (e_name)
      s = node(n)%symbol
      if (s == 0) then
        answer = token(node(n)%token)%kind /= k_name
        return
      end if
      if (symbol(s)%kind == s_constant) then
        answer = .true.
      else if (symbol(s)%kind == s_variable) then
        if (is_private(s, node(n)%token, region)) then
          answer = is_common_loop(s, node(n)%token, region)
        else
          answer = region > 0 .and. changed_in(s) /= region
          if (region == 0) answer = .true.
        end if
      end if
    case (e_unary, e_binary, e_parentheses, e_section, e_intrinsic, e_member, e_element)
      answer = .true.
      child = node(n)%child
      if (node(n)%kind == e_intrinsic) child = node(child)%next
      do while (child > 0)
        answer = answer .and. is_common(child, region)
        if (node(n)%kind == e_member) exit
        child = node(child)%next
      end do
    end select
  end function is_common

  recursive function is_common_loop(s, t, region) result(answer)     ! every thread runs through all rounds of the loop around t
    integer, intent(in) :: s, t, region
    logical :: answer
    integer :: loop, bound
    answer = .false.
    loop = loop_with(s)
    do while (loop > 0)
      if (node(loop)%token <= t .and. t < node(loop)%behind .and. statement_of(t) /= statement_of(node(loop)%token)) exit
      loop = loop_before(loop)                       ! i in do i = i, n has its value from outside
    end do
    if (loop == 0) return
    if (is_divided(loop)) return
    if (region > 0) then
      if (node(loop)%token < region_first(region)) return
    end if
    answer = .true.
    bound = node(control_of(loop))%next
    do while (bound > 0)
      answer = answer .and. is_common(bound, region)
      bound = node(bound)%next
    end do
  end function is_common_loop

  ! No condition around the statement picks a single thread or round, such as if (i == 1) or if (is_first)
  function is_reached_by_all(n, region, outermost) result(answer)
    integer, intent(in) :: n, region
    integer, intent(in), optional :: outermost       ! a loop: what is around it does not count
    logical :: answer
    integer :: outer, child, condition, before
    answer = .true.
    outer = parent(n)
    child = n
    do while (outer > 0 .and. answer)
      if (region > 0) then
        if (node(outer)%token < region_first(region)) return
      end if
      select case (node(outer)%kind)
      case (r_if_stmt)
        if (node(outer)%child /= child) answer = has_many(node(outer)%child, region)
      case (r_if_construct)
        condition = node(outer)%child
        do while (condition > 0 .and. condition /= child)            ! all in front of the block
          if (node(condition)%kind == r_if_then_stmt .or. node(condition)%kind == r_else_if_stmt) &
            answer = answer .and. has_many(expression_in(condition), region)
          condition = node(condition)%next
        end do
      case (r_case_construct, r_select_type_construct, r_select_rank_construct, r_where_construct, r_where_stmt)
        answer = .false.
      end select
      before = node(outer)%child
      do while (before > 0 .and. before /= child .and. answer)       ! if (i > 1) cycle
        if (node(before)%kind == r_if_stmt .or. node(before)%kind == r_if_construct) then
          if (has_jump(before)) answer = has_many(expression_in(condition_of(before)), region)
        end if
        before = node(before)%next
      end do
      if (present(outermost)) then
        if (outer == outermost) return
      end if
      child = outer
      outer = parent(outer)
    end do
  end function is_reached_by_all

  function condition_of(n) result(holder)            ! the node whose child is the condition
    integer, intent(in) :: n
    integer :: holder
    holder = n
    if (node(n)%kind == r_if_construct) holder = node(n)%child
  end function condition_of

  recursive function has_jump(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    integer :: child
    answer = node(n)%kind == r_cycle_stmt .or. node(n)%kind == r_exit_stmt .or. node(n)%kind == r_return_stmt .or. &
             node(n)%kind == r_goto_stmt
    child = node(n)%child
    do while (child > 0 .and. .not. answer)
      answer = has_jump(child)
      child = node(child)%next
    end do
  end function has_jump

  function expression_in(n) result(child)
    integer, intent(in) :: n
    integer :: child
    child = node(n)%child
    do while (child > 0)
      if (node(child)%kind >= e_name) return
      child = node(child)%next
    end do
  end function expression_in

  recursive function has_state(n) result(answer)     ! a variable that stays from call to call, but not in a > b
    integer, intent(in) :: n
    logical :: answer
    integer :: child, op
    answer = .false.
    if (node(n)%kind == e_name .and. node(n)%symbol > 0) then
      if (symbol(node(n)%symbol)%kind == s_variable) answer = is_kept(node(n)%symbol) .or. is_of_module(node(n)%symbol)
    else if (node(n)%kind == e_binary) then
      op = operator_at(node(n)%token)
      if (op == op_less .or. op == op_less_equal .or. op == op_greater .or. op == op_greater_equal) return
    end if
    child = node(n)%child
    if (node(n)%kind == e_intrinsic) child = node(child)%next
    do while (child > 0 .and. .not. answer)
      answer = has_state(child)
      child = node(child)%next
    end do
  end function has_state

  recursive function has_many(n, region) result(answer)              ! the condition can hold for many threads: x > largest
    integer, intent(in) :: n, region
    logical :: answer
    integer :: op, a, b
    answer = .false.
    if (n == 0) return
    if (is_common(n, region)) then                   ! if (.not. is_loaded) is mostly true once, before the threads start
      answer = .not. has_state(n)
      return
    end if
    a = node(n)%child
    select case (node(n)%kind)
    case (e_parentheses, e_unary)
      answer = has_many(a, region)
    case (e_binary)
      b = node(a)%next
      op = operator_at(node(n)%token)
      if (op == op_less .or. op == op_less_equal .or. op == op_greater .or. op == op_greater_equal) then
        answer = .true.
      else if (op /= op_equal .and. op /= op_not_equal) then
        answer = has_many(a, region)
        if (answer) answer = has_many(b, region)
      end if
    end select
  end function has_many

end module parallel_regions
