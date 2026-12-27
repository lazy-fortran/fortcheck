! Names in `use m, only: a` that nothing needs. A name is needed if it stands anywhere else in the program unit, also under a declaration
! that hides it, in lines for OpenMP or in lines that the preprocessor left out.
module unused_names
  use fortran_tokens, only: spelling, token, tokens, statement, statements, statement_of, k_name, k_text, k_end, symbol_code
  use names, only: enter_text
  use messages, only: advise
  use tree, only: node, e_name
  use expressions, only: operator_at
  use references, only: operator_name
  use rule_numbers, only: r_module, r_submodule, r_main_program, r_function_subprogram, r_subroutine_subprogram, &
                          r_separate_module_subprogram, r_interface_body, r_block_construct, r_block_data, r_use_stmt, r_rename, &
                          r_module_nature
  use symbols, only: symbol, entry, scope, find_in, access_private
  use shared_names, only: generic_name
  implicit none
  private
  public :: find_unused_names, open_name, newest_open, is_open

  type :: open_name                                  ! in a line that nobody reads here
    integer :: name, place, behind                   ! where in the input it counts
  end type open_name

  integer :: w_include, w_use, w_only, w_operator
  integer, allocatable :: next_same(:)               ! token with the same name behind this one, outside of use statements. 0: none
  integer, allocatable :: newest_open(:)             ! last of each name in the list of open names. 0: none
  integer, allocatable :: before(:)                  ! the one with the same name in front
  integer, allocatable :: include(:)                 ! tokens of include lines whose files are not there
  integer :: includes

contains

  subroutine find_unused_names(list)
    type(open_name), intent(in) :: list(:)
    integer :: i, names
    call enter_text(spelling, 'include', w_include)
    call enter_text(spelling, 'use', w_use)
    call enter_text(spelling, 'only', w_only)
    call enter_text(spelling, 'operator', w_operator)
    names = 0
    do i = 1, size(list)
      names = max(names, list(i)%name)
    end do
    allocate (newest_open(names), before(size(list)))
    do i = 1, names
      newest_open(i) = 0
    end do
    do i = 1, size(list)
      before(i) = newest_open(list(i)%name)
      newest_open(list(i)%name) = i
    end do
    call join_names()
    call visit(1, 0, list)
  end subroutine find_unused_names

  subroutine join_names()
    integer, allocatable :: newest(:)                ! token of each name
    integer :: i, t, last, names
    names = 0
    do t = 1, tokens
      names = max(names, name_in(t))
    end do
    allocate (newest(names), next_same(tokens), include(statements))
    includes = 0
    do i = 1, names
      newest(i) = 0
    end do
    last = tokens
    do i = statements, 1, -1
      do t = last, statement(i)%first, -1
        next_same(t) = 0
        if (name_in(t) > 0) next_same(t) = newest(name_in(t))
      end do
      t = statement(i)%first
      if (token(t)%kind == k_name .and. token(t)%value == w_include .and. t < tokens) then
        if (token(t + 1)%kind == k_text) then
          includes = includes + 1
          include(includes) = t
        end if
      end if
      if (.not. is_use(t)) then
        do t = last, statement(i)%first, -1
          if (name_in(t) > 0) then
            next_same(t) = newest(name_in(t))
            newest(name_in(t)) = t
          end if
        end do
      end if
      last = statement(i)%first - 1
    end do
  end subroutine join_names

  function name_in(t) result(name)                   ! also n of 1_n. 0: none
    integer, intent(in) :: t
    integer :: name
    name = token(t)%suffix
    if (token(t)%kind == k_name) name = token(t)%value
  end function name_in

  function is_use(first) result(answer)              ! use m, or a variable with this name
    integer, intent(in) :: first
    logical :: answer
    answer = token(first)%kind == k_name .and. token(first)%value == w_use
    if (answer) answer = token(first + 1)%kind == k_name .or. token(first + 1)%value == symbol_code(',', ' ') .or. &
                         token(first + 1)%value == symbol_code(':', ':')
  end function is_use

  recursive subroutine visit(n, unit, list)          ! unit: with names of its own, around the node
    integer, intent(in) :: n, unit
    type(open_name), intent(in) :: list(:)
    integer :: child, own
    own = unit
    select case (node(n)%kind)
    case (r_module, r_submodule, r_main_program, r_function_subprogram, r_subroutine_subprogram, r_separate_module_subprogram, &
          r_interface_body, r_block_construct, r_block_data)
      own = n
    case (r_use_stmt)
      if (unit > 0) call check_use(n, unit, list)
      return
    end select
    child = node(n)%child
    do while (child > 0)
      if (node(child)%kind < e_name) call visit(child, own, list)
      child = node(child)%next
    end do
  end subroutine visit

  subroutine check_use(n, unit, list)
    integer, intent(in) :: n, unit
    type(open_name), intent(in) :: list(:)
    integer :: child, local, t, name
    logical :: is_for_nobody
    child = node(n)%child
    if (node(child)%kind == r_module_nature) child = node(child)%next
    t = node(child)%behind
    if (token(t)%value /= symbol_code(',', ' ') .or. token(t + 1)%value /= w_only .or. token(t + 2)%value /= symbol_code(':', ' ')) return
    if (has_unread_parts(unit)) return
    child = node(child)%next
    do while (child > 0)
      local = child
      if (node(child)%kind == r_rename) local = node(child)%child
      call generic_name(local, name)
      t = node(local)%token
      is_for_nobody = .not. is_for_others(name, unit)
      if (is_for_nobody .and. name <= size(newest_open)) is_for_nobody = .not. is_open(newest_open(name), unit, list)
      if (is_for_nobody) then
        if (.not. is_needed(name, t, unit)) call advise(t, '[unused-import] imported and never used')
      end if
      child = node(child)%next
    end do
  end subroutine check_use

  function has_unread_parts(unit) result(answer)     ! an include file or a submodule that is not there
    integer, intent(in) :: unit
    logical :: answer
    integer :: i, e
    answer = .false.
    do i = 1, includes
      if (is_inside(include(i), unit)) answer = .true.
    end do
    if (node(unit)%kind /= r_module .and. node(unit)%kind /= r_submodule) return
    e = scope(symbol(node(unit)%symbol)%inner)%first
    do while (e > 0)
      if (symbol(entry(e)%symbol)%is_module_procedure) answer = .true.
      e = entry(e)%next
    end do
  end function has_unread_parts

  function is_for_others(name, unit) result(answer)  ! a module gives it to those who use it
    integer, intent(in) :: name, unit
    logical :: answer
    integer :: e
    answer = .false.
    if (node(unit)%kind /= r_module) return
    e = find_in(symbol(node(unit)%symbol)%inner, name)
    if (e > 0) answer = entry(e)%access /= access_private
  end function is_for_others

  function is_open(newest, unit, list) result(answer)
    integer, intent(in) :: newest, unit
    type(open_name), intent(in) :: list(:)
    logical :: answer
    integer :: i
    answer = .false.
    i = newest
    do while (i > 0 .and. .not. answer)
      answer = list(i)%place < token(end_of(unit) - 1)%place .and. list(i)%behind > token(node(unit)%token)%place
      i = before(i)
    end do
  end function is_open

  function is_needed(name, t, unit) result(answer)   ! t: its token in the use statement
    integer, intent(in) :: name, t, unit
    logical :: answer
    integer :: i, behind
    behind = end_of(unit)
    if (token(t)%kind == k_name .and. token(t)%value == name) then
      answer = .false.
      i = node(unit)%token                           ! type(name) function f()
      do while (token(i)%kind /= k_end)
        if (name_in(i) == name) answer = .true.
        i = i + 1
      end do
      i = next_same(t)
      do while (i > 0 .and. i < behind .and. .not. answer)
        answer = is_seen(i, unit)
        i = next_same(i)
      end do
    else
      answer = has_operator(name, t, unit)
    end if
  end function is_needed

  function has_operator(name, t, unit) result(answer)
    integer, intent(in) :: name, t, unit
    logical :: answer
    integer :: i, k, other, behind
    behind = end_of(unit)
    answer = token(t)%value /= w_operator            ! assignment and transfer are needed without their names
    do i = statement_of(node(unit)%token), statements
      k = statement(i)%first
      if (answer .or. k >= behind) return
      if (is_seen(k, unit) .and. .not. is_use(k)) then
        do while (token(k)%kind /= k_end .and. .not. answer)
          if (operator_at(k) > 0) then
            call operator_name(k, other)
            answer = other == name
          end if
          k = k + 1
        end do
      end if
    end do
  end function has_operator

  function end_of(unit) result(behind)               ! nothing behind this token can need its names
    integer, intent(in) :: unit
    integer :: behind, n
    behind = node(unit)%behind
    if (node(unit)%kind /= r_module .and. node(unit)%kind /= r_submodule) return
    n = node(1)%child
    do while (n > 0)
      if (node(n)%kind == r_submodule) behind = max(behind, node(n)%behind)
      n = node(n)%next
    end do
  end function end_of

  function is_seen(t, unit) result(answer)           ! in the unit, or a submodule that can belong to it
    integer, intent(in) :: t, unit
    logical :: answer
    integer :: n
    answer = is_inside(t, unit)
    if (node(unit)%kind /= r_module .and. node(unit)%kind /= r_submodule) return
    n = node(1)%child
    do while (n > 0)
      if (node(n)%kind == r_submodule) answer = answer .or. is_inside(t, n)
      n = node(n)%next
    end do
  end function is_seen

  function is_inside(t, n) result(answer)
    integer, intent(in) :: t, n
    logical :: answer
    answer = t >= node(n)%token .and. t < node(n)%behind
  end function is_inside

end module unused_names
