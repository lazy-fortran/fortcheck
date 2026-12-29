! Which pointers are the only way to their memory, so that it is lost if the pointer ends or gets other memory: nothing else in the
! program gets the pointer or a part of it as a pointer. See value_flow for the places where the memory is lost.
module leaks
  use tree, only: node, e_name, e_call, e_structure, e_intrinsic
  use rule_numbers, only: r_pointer_assignment_stmt, r_association, r_selector, r_allocate_object, r_allocation
  use symbols, only: symbol, symbols_used, types, b_nothing, s_unknown
  use intrinsics, only: intrinsic, c_elemental, c_reduction, i_associated, i_size, i_shape, i_lbound, i_ubound, i_len
  use references, only: interface_of
  use effects, only: base_of, list_arguments, argument_limit
  implicit none
  private
  public :: find_lonely_pointers, is_alone, is_given_back, taken_at

  logical, allocatable :: is_passed_on(:)            ! symbol
  logical, allocatable :: is_freed(:)                ! somewhere
  integer, allocatable :: taken(:)                   ! token in the first allocate, 0: none

contains

  subroutine find_lonely_pointers()
    allocate (is_passed_on(symbols_used), is_freed(symbols_used), taken(symbols_used))
    is_passed_on = .false.
    is_freed = .false.
    taken = 0
    call visit(1)
  end subroutine find_lonely_pointers

  function is_alone(s) result(answer)
    integer, intent(in) :: s
    logical :: answer
    answer = symbol(s)%is_pointer .and. taken(s) > 0 .and. .not. is_passed_on(s)
  end function is_alone

  function is_given_back(s) result(answer)
    integer, intent(in) :: s
    logical :: answer
    answer = is_freed(s)
  end function is_given_back

  function taken_at(s) result(t)
    integer, intent(in) :: s
    integer :: t
    t = taken(s)
  end function taken_at

  recursive subroutine visit(n)
    integer, intent(in) :: n
    integer :: child, target, place, s
    child = node(n)%child
    if (child == 0) return
    select case (node(n)%kind)
    case (r_pointer_assignment_stmt)
      target = node(child)%next
      if (types(node(target)%type)%base /= b_nothing .or. node(child)%kind /= e_name) then
        call pass_on(child)
        call pass_on(target)
      end if
    case (r_allocation)
      place = child
      do while (node(place)%kind /= e_name .and. node(place)%child > 0)
        if (node(place)%symbol > 0) return           ! a%b
        place = node(place)%child
      end do
      s = node(place)%symbol
      if (node(place)%kind == e_name .and. s > 0) then
        if (taken(s) == 0) taken(s) = node(place)%token
      end if
    case (r_allocate_object)
      if (node(child)%kind == e_name .and. node(child)%symbol > 0) is_freed(node(child)%symbol) = .true.
    case (r_association, r_selector, e_structure)
      call pass_on(child)
    case (e_intrinsic)
      select case (node(n)%symbol)
      case (i_associated, i_size, i_shape, i_lbound, i_ubound, i_len)
      case default
        if (intrinsic(node(n)%symbol)%class /= c_elemental .and. intrinsic(node(n)%symbol)%class /= c_reduction) call pass_on(child)
      end select
    case (e_call)
      call visit_call(n)
    end select
    do while (child > 0)
      call visit(child)
      child = node(child)%next
    end do
  end subroutine visit

  subroutine visit_call(n)
    integer, intent(in) :: n
    integer :: actual(argument_limit), dummy(argument_limit), count, procedure, i
    procedure = 0
    if (node(n)%symbol > 0) then
      if (symbol(node(n)%symbol)%kind /= s_unknown) procedure = interface_of(node(n)%symbol)
    end if
    if (procedure > 0) then
      if (symbol(procedure)%arguments < 0) procedure = 0
    end if
    if (procedure == 0) then
      call pass_on(node(n)%child)
      return
    end if
    call list_arguments(n, procedure, actual, dummy, count)
    do i = 1, count
      if (symbol(dummy(i))%is_pointer .or. symbol(dummy(i))%is_target) then
        if (base_of(actual(i)) > 0) is_passed_on(node(base_of(actual(i)))%symbol) = .true.
      end if
    end do
  end subroutine visit_call

  recursive subroutine pass_on(first)                ! first and all behind it
    integer, intent(in) :: first
    integer :: n
    n = first
    do while (n > 0)
      if (node(n)%kind == e_name .and. node(n)%symbol > 0) is_passed_on(node(n)%symbol) = .true.
      call pass_on(node(n)%child)
      n = node(n)%next
    end do
  end subroutine pass_on

end module leaks
