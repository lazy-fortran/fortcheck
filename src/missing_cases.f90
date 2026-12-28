! select case without case default over constants with names that belong together: they stand in one declaration or one enum. If one of
! them has no case, it was perhaps forgotten when it was added. For the level strict: case default says that the others are meant.
module missing_cases
  use fortran_tokens, only: statement_of
  use messages, only: advise
  use tree, only: node, nodes, e_name
  use rule_numbers, only: r_case_construct, r_case_stmt, r_case_value, r_enum_def
  use symbols, only: symbol, symbols_used, types, s_constant, b_integer
  use parallel_regions, only: is_in_tree
  use ignored_status, only: text_of
  use flow_state, only: is_strict
  implicit none
  private
  public :: find_missing_cases

  integer, parameter :: case_limit = 500
  integer, allocatable :: enums(:)                   ! nodes

contains

  subroutine find_missing_cases()
    integer :: n, given(case_limit), cases, s, group
    logical :: is_complete
    if (.not. is_strict) return
    enums = pack([(n, n=1, nodes)], node(:nodes)%kind == r_enum_def)
    do n = 1, nodes
      if (node(n)%kind /= r_case_construct .or. .not. is_in_tree(n)) cycle
      call list_cases(n, given, cases, is_complete)
      if (is_complete .or. cases < 2) cycle
      group = group_of(given(1))
      if (any([(group_of(given(s)) /= group, s=1, cases)])) cycle
      do s = 1, symbols_used
        if (.not. is_named(s)) cycle
        if (group_of(s) /= group) cycle
        if (any(symbol(given(:cases))%value == symbol(s)%value)) cycle
        call advise(node(n)%token, '[missing-case] no case for '//text_of(symbol(s)%token))
        exit
      end do
    end do
  end subroutine find_missing_cases

  subroutine list_cases(n, given, cases, is_complete)
    integer, intent(in) :: n
    integer, intent(out) :: given(:), cases
    logical, intent(out) :: is_complete              ! or something else than constants with names
    integer :: child, value, name
    cases = 0
    given = 0
    is_complete = .true.
    child = node(n)%child
    do while (child > 0)
      if (node(child)%kind == r_case_stmt) then
        value = node(node(child)%child)%child
        if (value == 0) return                       ! case default
        do while (value > 0)
          if (node(value)%kind /= r_case_value .or. cases == size(given)) return
          name = node(value)%child
          if (node(name)%kind /= e_name .or. node(name)%symbol == 0) return
          if (.not. is_named(node(name)%symbol)) return
          cases = cases + 1
          given(cases) = node(name)%symbol
          value = node(value)%next
        end do
      end if
      child = node(child)%next
    end do
    is_complete = .false.
  end subroutine list_cases

  function is_named(s) result(answer)
    integer, intent(in) :: s
    logical :: answer
    answer = .false.
    if (symbol(s)%kind /= s_constant .or. symbol(s)%token == 0 .or. symbol(s)%rank /= 0 .or. symbol(s)%type == 0) return
    answer = types(symbol(s)%type)%base == b_integer .and. symbol(s)%is_known
  end function is_named

  function group_of(s) result(group)                 ! below 0: an enum, otherwise the number of a statement
    integer, intent(in) :: s
    integer :: group, i
    group = statement_of(symbol(s)%token)
    do i = 1, size(enums)
      if (node(enums(i))%token <= symbol(s)%token .and. symbol(s)%token < node(enums(i))%behind) group = -enums(i)
    end do
  end function group_of

end module missing_cases
