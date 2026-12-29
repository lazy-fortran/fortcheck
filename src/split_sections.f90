! A thread sets a shared variable in one critical section and reads it back in a later one of the same name. Between them another thread
! can set it too, so the first one goes on with the value of the other. It is right to read it before the first section ends.
module split_sections
  use messages, only: advise
  use tree, only: node, nodes, e_name, e_call, e_literal
  use rule_numbers, only: r_assignment_stmt
  use symbols, only: symbol, s_unknown, s_variable
  use references, only: interface_of
  use effects, only: base_of, body
  use parallel_regions, only: is_in_tree, region_at, is_private, is_common_place, critical_section, critical_sections, section_at, is_certain_in, &
                              is_apart, unit_at
  implicit none
  private
  public :: find_split_sections

  logical, allocatable :: is_target(:)               ! node: a name that gets a value, or that a call perhaps gives one

contains

  subroutine find_split_sections()
    integer :: n
    if (critical_sections() < 2) return
    allocate (is_target(nodes))
    is_target = .false.
    do n = 1, nodes
      if (.not. is_in_tree(n)) cycle
      if (node(n)%kind == r_assignment_stmt) then
        if (base_of(node(n)%child) > 0) is_target(base_of(node(n)%child)) = .true.
      else if (node(n)%kind == e_call) then
        call mark_arguments(n)
      end if
    end do
    do n = 1, nodes
      if (node(n)%kind == r_assignment_stmt .and. is_in_tree(n)) call check(n)
    end do
    deallocate (is_target)
  end subroutine find_split_sections

  subroutine mark_arguments(n)
    integer, intent(in) :: n
    integer :: a
    a = node(node(n)%child)%next
    do while (a > 0)
      if (base_of(a) > 0) is_target(base_of(a)) = .true.
      a = node(a)%next
    end do
  end subroutine mark_arguments

  subroutine check(n)                                ! an assignment
    integer, intent(in) :: n
    integer :: section, other, s, reader, call_node, procedure, first
    section = section_at(node(n)%token)
    if (section == 0) return
    if (base_of(node(n)%child) == 0) return
    s = node(base_of(node(n)%child))%symbol
    if (is_private(s, node(n)%token, region_at(node(n)%token)) .or. .not. is_certain_in(n, section)) return
    if (.not. is_common_place(node(n)%child, region_at(node(n)%token))) return             ! each thread its own element
    if (node(node(node(n)%child)%next)%kind == e_literal .or. has_name(node(node(n)%child)%next, s)) return
    if (.not. has_variable(node(node(n)%child)%next)) return           ! every thread sets the same
    do other = 1, critical_sections()
      if (critical_section(other)%first <= critical_section(section)%last) cycle
      if (critical_section(other)%name /= critical_section(section)%name) cycle
      if (unit_at(critical_section(other)%first) /= unit_at(node(n)%token)) cycle
      reader = reader_in(other, s)
      if (reader == 0) cycle
      if (is_apart(n, reader)) cycle
      call advise(node(base_of(node(n)%child))%token, '[data-race] another thread can change this before a later critical section reads it')
      return
    end do
    do call_node = 1, nodes
      if (node(call_node)%kind /= e_call .or. .not. is_in_tree(call_node)) cycle
      first = node(call_node)%token
      if (first <= critical_section(section)%last .or. unit_at(first) /= unit_at(node(n)%token)) cycle
      if (node(call_node)%symbol == 0) cycle
      if (symbol(node(call_node)%symbol)%kind == s_unknown) cycle
      procedure = interface_of(node(call_node)%symbol)
      if (procedure == 0) cycle
      if (body(procedure) == 0 .or. symbol(s)%scope == symbol(procedure)%inner) cycle
      do other = 1, critical_sections()
        if (critical_section(other)%name /= critical_section(section)%name) cycle
        if (unit_at(critical_section(other)%first) /= unit_at(node(body(procedure))%token)) cycle
        reader = reader_in(other, s)
        if (reader == 0) cycle
        if (is_apart(n, call_node)) cycle
        call advise(node(base_of(node(n)%child))%token, '[data-race] another thread can change this before a later critical section reads it')
        return
      end do
    end do
  end subroutine check

  function reader_in(section, s) result(reader)      ! reads s, and nothing in the section has surely set it before. 0: none
    integer, intent(in) :: section, s
    integer :: reader, n
    reader = 0
    do n = 1, nodes
      if (node(n)%token < critical_section(section)%first .or. node(n)%token > critical_section(section)%last) cycle
      if (node(n)%kind == e_name) then
        if (node(n)%symbol /= s .or. is_target(n) .or. .not. is_in_tree(n)) cycle
        if (reader == 0) reader = n
        if (node(n)%token < node(reader)%token) reader = n
      end if
    end do
    if (reader == 0) return
    do n = 1, nodes
      if (node(n)%kind /= r_assignment_stmt .or. .not. is_in_tree(n)) cycle
      if (node(n)%token < critical_section(section)%first .or. node(n)%token >= node(reader)%token) cycle
      if (base_of(node(n)%child) == 0) cycle
      if (node(base_of(node(n)%child))%symbol == s .and. is_certain_in(n, section) .and. &
          .not. has_name(node(node(n)%child)%next, s)) then
        reader = 0
        return
      end if
    end do
  end function reader_in

  recursive function has_name(n, s) result(answer)
    integer, intent(in) :: n, s
    logical :: answer
    integer :: child
    answer = node(n)%kind == e_name .and. node(n)%symbol == s
    child = node(n)%child
    do while (child > 0 .and. .not. answer)
      answer = has_name(child, s)
      child = node(child)%next
    end do
  end function has_name

  recursive function has_variable(n) result(answer)
    integer, intent(in) :: n
    logical :: answer
    integer :: child
    answer = .false.
    if (node(n)%kind == e_name .and. node(n)%symbol > 0) answer = symbol(node(n)%symbol)%kind == s_variable
    child = node(n)%child
    do while (child > 0 .and. .not. answer)
      answer = has_variable(child)
      child = node(child)%next
    end do
  end function has_variable

end module split_sections
