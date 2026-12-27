! What is known at a statement of a procedure that is followed. For each variable the state has bits, see value_flow, and the number
! of a stored form: the value of an integer, or the length and the bounds of a text or array, see index_flow.
module flow_state
  use linear_forms, only: are_same, common_facts
  implicit none
  private
  public :: number, variable_limit, count, own_count, variable, forms_of, state, room, silent, is_dead, kill, get_state, &
            set_state, join, join_at, add_from, form_place, facts_place, is_strict, pointers, pointer_at, count_pointers, owner_of, set_owner, &
            forget_owned

  integer, allocatable :: number(:)                  ! of a symbol among the variables of the procedure, 0: not followed
  integer :: count                                   ! of variables
  integer :: own_count                               ! the ones behind belong to a module or the host
  integer, parameter :: variable_limit = 5000
  integer :: variable(variable_limit)                ! symbol
  integer :: forms_of(variable_limit)                ! how many stored forms belong to one, 0: none are kept
  integer :: pointers                                ! among the variables
  integer :: pointer_at(variable_limit)              ! number of a variable
  integer :: place_of(variable_limit)                ! of a variable among the pointers, 0: is none
  ! Bits of each variable. Behind them: 1 if the statement can be reached, the last fact, the first stored form of each variable or 0,
  ! and for each pointer the variable whose memory it points to, or 0 if that is not known
  integer, allocatable :: state(:)
  integer :: silent                                  ! > 0: nothing is reported, for example because a loop is followed again
  logical :: is_strict = .false.                     ! also what is not proven to be right

contains

  function room() result(size)                       ! of a state
    integer :: size
    size = 2*count + 2 + pointers
  end function room

  function facts_place() result(place)
    integer :: place
    place = count + 2
  end function facts_place

  function form_place(k) result(place)
    integer, intent(in) :: k
    integer :: place
    place = count + 2 + k
  end function form_place

  subroutine count_pointers(is_pointer)              ! before a state is used
    logical, intent(in) :: is_pointer(:)
    integer :: k
    pointers = 0
    do k = 1, count
      place_of(k) = 0
      if (.not. is_pointer(k)) cycle
      pointers = pointers + 1
      pointer_at(pointers) = k
      place_of(k) = pointers
    end do
  end subroutine count_pointers

  function owner_of(k) result(owner)                 ! the variable whose memory the pointer k points to. 0: not known, or no pointer
    integer, intent(in) :: k
    integer :: owner
    owner = 0
    if (place_of(k) > 0) owner = state(2*count + 2 + place_of(k))
  end function owner_of

  subroutine set_owner(k, owner)
    integer, intent(in) :: k, owner
    if (place_of(k) > 0 .and. .not. is_dead()) state(2*count + 2 + place_of(k)) = owner
  end subroutine set_owner

  subroutine forget_owned(k)                         ! k gets other memory
    integer, intent(in) :: k
    integer :: i
    call set_owner(k, 0)
    do i = 1, pointers
      if (owner_of(pointer_at(i)) == k) call set_owner(pointer_at(i), 0)
    end do
  end subroutine forget_owned

  function is_dead() result(answer)                  ! nothing leads here
    logical :: answer
    answer = state(count + 1) == 0
  end function is_dead

  subroutine kill()
    integer :: i
    do i = 1, room()
      state(i) = 0
    end do
  end subroutine kill

  subroutine get_state(copy)
    integer, allocatable, intent(out) :: copy(:)
    integer :: i
    allocate (copy(room()))
    do i = 1, room()
      copy(i) = state(i)
    end do
  end subroutine get_state

  subroutine set_state(copy)
    integer, intent(in) :: copy(:)
    integer :: i
    do i = 1, room()
      state(i) = copy(i)
    end do
  end subroutine set_state

  subroutine join(copy)                              ! copy: also what the state has
    integer, intent(inout) :: copy(:)
    call join_at(copy, 1)
  end subroutine join

  subroutine join_at(copies, place)                  ! the same for the states of a construct
    integer, intent(inout) :: copies(:)
    integer, intent(in) :: place
    integer :: i, first
    logical :: is_first
    if (is_dead()) return
    first = (place - 1)*room()
    is_first = copies(first + count + 1) == 0
    do i = 1, count + 1
      copies(first + i) = ior(copies(first + i), state(i))
    end do
    if (is_first) then
      do i = count + 2, room()
        copies(first + i) = state(i)
      end do
      return
    end if
    i = first + facts_place()
    copies(i) = common_facts(copies(i), state(facts_place()))
    do i = 1, count
      if (copies(first + form_place(i)) /= state(form_place(i))) call join_forms(i, copies(first + form_place(i)))
    end do
    do i = 2*count + 3, room()
      if (copies(first + i) /= state(i)) copies(first + i) = 0
    end do
  end subroutine join_at

  subroutine join_forms(k, a)                        ! a becomes 0 if it differs from what the state has
    integer, intent(in) :: k
    integer, intent(inout) :: a
    integer :: b, i
    b = state(form_place(k))
    if (a == 0) return
    if (b == 0) then
      a = 0
      return
    end if
    do i = 0, forms_of(k) - 1
      if (.not. are_same(a + i, b + i)) then
        a = 0
        return
      end if
    end do
  end subroutine join_forms

  subroutine add_from(copies, place)                 ! to the state
    integer, intent(inout) :: copies(:)
    integer, intent(in) :: place
    integer :: i, first
    call join_at(copies, place)
    first = (place - 1)*room()
    do i = 1, room()
      state(i) = copies(first + i)
    end do
  end subroutine add_from

end module flow_state
