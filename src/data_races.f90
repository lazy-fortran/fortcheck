! A shared variable that every thread writes at the same time: which value stays depends on chance. Found in parallel regions of OpenMP,
! also if a procedure that is called there writes a variable of a module or one that it keeps from call to call.
module data_races
  use fortran_tokens, only: source_text, token
  use messages, only: advise
  use tree, only: node, nodes, e_name, e_call
  use rule_numbers, only: r_assignment_stmt, r_pointer_assignment_stmt, r_input_item, r_allocation, r_allocate_object
  use symbols, only: symbol, s_unknown, s_binding
  use references, only: interface_of
  use effects, only: effect_record, effect, first_effect, variable_of, body, base_of, list_arguments, argument_limit, races, changes, &
                     is_outside
  use parallel_regions, only: region_at, is_in_tree, is_protected, is_private, is_written_by_all, is_common_place, &
                              is_reached_by_all, is_kept, mark_changed
  implicit none
  private
  public :: find_races

contains

  subroutine find_races(last_node)
    integer, intent(in) :: last_node
    integer, allocatable :: place(:), region(:)      ! statements and calls in parallel regions
    integer :: n, count, i, first, behind
    allocate (place(1000), region(1000))
    count = 0
    do n = 1, last_node
      if (.not. is_in_tree(n)) cycle
      if (node(n)%kind /= e_call .and. written_by(n) == 0) cycle
      if (region_at(node(n)%token) == 0) cycle
      if (count == size(place)) then
        place = [place, place]
        region = [region, region]
      end if
      count = count + 1
      place(count) = n
      region(count) = region_at(node(n)%token)
    end do
    first = 1
    do while (first <= count)                        ! nodes of one region mostly stand together
      behind = first
      do while (behind <= count)
        if (region(behind) /= region(first)) exit
        behind = behind + 1
      end do
      do i = first, behind - 1
        call note_changes(place(i), region(i))
      end do
      do i = first, behind - 1
        call check(place(i), region(i))
      end do
      first = behind
    end do
  end subroutine find_races

  function written_by(n) result(target)              ! the variable that a statement writes, 0: none
    integer, intent(in) :: n
    integer :: target
    target = 0
    select case (node(n)%kind)
    case (r_assignment_stmt, r_pointer_assignment_stmt, r_input_item, r_allocation, r_allocate_object)
      target = node(n)%child
      if (node(n)%kind == r_assignment_stmt .and. node(n)%symbol > 0) target = 0         ! by a procedure
    end select
    if (target == 0) return
    if (node(target)%kind < e_name) target = 0
  end function written_by

  subroutine note_changes(n, region)
    integer, intent(in) :: n, region
    integer :: target, root
    target = written_by(n)
    if (target == 0) return
    root = base_of(target)
    if (root > 0) call mark_changed(region, node(root)%symbol)
  end subroutine note_changes

  subroutine check(n, region)
    integer, intent(in) :: n, region
    integer :: target, root
    if (node(n)%kind == e_call) then
      call check_call(n, region)
      return
    end if
    target = written_by(n)
    if (target == 0) return
    root = base_of(target)
    if (root == 0) return
    if (is_written_by_all(target, root)) call advise(node(root)%token, '[data-race] all threads write this shared variable')
  end subroutine check

  subroutine check_call(n, region)
    integer, intent(in) :: n, region
    integer :: actual(argument_limit), dummy(argument_limit), count, procedure, e, i, s, root, last, others
    character(len=:), allocatable :: name
    if (node(n)%symbol == 0) return
    if (symbol(node(n)%symbol)%kind == s_unknown .or. symbol(node(n)%symbol)%kind == s_binding) return
    procedure = interface_of(node(n)%symbol)
    if (procedure == 0) return
    if (body(procedure) == 0 .or. is_protected(node(n)%token)) return
    if (.not. is_reached_by_all(n, region)) return
    call list_arguments(n, procedure, actual, dummy, count)
    last = 0
    others = 0
    e = first_effect(procedure)
    do while (e > 0)
      s = variable_of(effect(e)%path)
      if (iand(effect(e)%bits, races) > 0 .and. s /= last) then
        last = s
        if (is_outside(s, procedure) .or. is_kept(s)) then
          others = others + 1
          if (others == 1) name = name_of(s)
        else
          do i = 1, count
            if (dummy(i) /= s) cycle
            root = base_of(actual(i))
            if (root == 0) cycle
            if (is_private(node(root)%symbol, node(root)%token, region) .or. .not. is_common_place(actual(i), region)) cycle
            call advise(node(root)%token, '[data-race] all threads write this shared variable in the procedure')
          end do
        end if
      end if
      e = effect(e)%next
    end do
    if (others == 0) return
    if (others > 1) name = name//' and other shared variables'
    call advise(node(node(n)%child)%token, '[data-race] all threads write '//name//' in this procedure')
  end subroutine check_call

  function name_of(s) result(name)
    integer, intent(in) :: s
    character(len=:), allocatable :: name
    integer :: t, i
    t = symbol(s)%token
    allocate (character(len=token(t)%length) :: name)
    do i = 1, len(name)
      name(i:i) = source_text%c(token(t)%place + i - 1)
    end do
  end function name_of

end module data_races
