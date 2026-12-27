! The conditions of contracts, such as !$fo require(n > 0), for the statement or call where they are looked at. In a call the actual
! arguments take the place of the dummy arguments. What cannot be said with the names of the caller gives no term.
module contract_terms
  use, intrinsic :: iso_fortran_env, only: int64
  use contracts, only: contract, contract_count
  use fortran_tokens, only: source_text, token
  use tree, only: node, nodes, syntax_node, new_node, e_name, e_intrinsic
  use symbols, only: symbol, symbols_used, scope, entry, types, s_variable, a_assumed, a_deferred, b_character, l_assumed, l_deferred
  use intrinsics, only: i_size, i_len, i_present, i_allocated, i_associated
  use index_flow, only: find_constant
  implicit none
  private
  public :: open_contracts, next_contract, contracts_behind, bind, bind_all, unbind, actual_of, term_of, text_of_contract
  public :: b_requires, b_ensures

  integer, parameter :: b_requires = 1, b_ensures = 2            ! bound for the values before a call or behind it
  integer, parameter :: spare = 5000                 ! nodes for terms. The tree must not move while it is followed
  integer, allocatable :: actual(:)                  ! of a dummy argument, 0: none
  integer, allocatable :: first_of(:), next_of(:)    ! contracts of a procedure
  integer :: bound                                   ! the procedure that is called, 0: names stand for themselves
  integer :: moment

contains

  subroutine open_contracts()                        ! after find_contracts
    type(syntax_node), allocatable :: larger(:)
    integer :: i, s
    allocate (larger(nodes + spare))
    larger(:nodes) = node(:nodes)
    call move_alloc(larger, node)
    allocate (actual(symbols_used), first_of(symbols_used), next_of(contract_count))
    actual = 0
    first_of = 0
    bound = 0
    do i = contract_count, 1, -1
      s = contract(i)%procedure
      next_of(i) = first_of(s)
      first_of(s) = i
    end do
  end subroutine open_contracts

  function next_contract(i, procedure, kind) result(answer)      ! of a procedure behind the contract i, 0: the first one or none
    integer, intent(in) :: i, procedure, kind
    integer :: answer
    if (i == 0) then
      answer = first_of(procedure)
    else
      answer = next_of(i)
    end if
    do while (answer > 0)
      if (contract(answer)%kind == kind) exit
      answer = next_of(answer)
    end do
  end function next_contract

  function contracts_behind(t) result(first)         ! the first one in front of the token t or a later one
    integer, intent(in) :: t
    integer :: first, last, middle
    first = 1
    last = contract_count + 1
    do while (first < last)
      middle = (first + last)/2
      if (contract(middle)%behind < t) then
        first = middle + 1
      else
        last = middle
      end if
    end do
  end function contracts_behind

  ! ------ Arguments of a call

  subroutine bind(dummy, n)                          ! also the result of a function to what gets its value
    integer, intent(in) :: dummy, n
    if (dummy > 0) actual(dummy) = n
  end subroutine bind

  subroutine bind_all(procedure, when)               ! the terms that follow are for a call
    integer, intent(in) :: procedure, when
    bound = procedure
    moment = when
  end subroutine bind_all

  subroutine unbind(procedure)
    integer, intent(in) :: procedure
    integer :: e
    e = scope(symbol(procedure)%inner)%first
    do while (e > 0)
      actual(entry(e)%symbol) = 0
      e = entry(e)%next
    end do
    bound = 0
  end subroutine unbind

  function actual_of(s) result(n)
    integer, intent(in) :: s
    integer :: n
    n = actual(s)
  end function actual_of

  ! ------ Terms

  recursive subroutine term_of(n, term)              ! 0: cannot be said here
    integer, intent(in) :: n
    integer, intent(out) :: term
    integer :: child, part, last
    term = n
    if (bound == 0) return
    if (node(n)%kind == e_name) then
      call name_of(n, term)
      return
    end if
    call copy_node(n, term)
    if (term == 0) return
    node(term)%child = 0
    last = 0
    child = node(n)%child
    do while (child > 0)
      if (node(n)%kind == e_intrinsic .and. last == 1) then
        call argument_of(node(n)%symbol, child, part)
      else
        call term_of(child, part)
      end if
      if (part == 0) then
        term = 0
        return
      end if
      if (last == 0) then
        node(term)%child = part
      else
        node(node(term)%last)%next = part
      end if
      node(term)%last = part
      last = last + 1
      child = node(child)%next
    end do
  end subroutine term_of

  subroutine copy_node(n, copy)
    integer, intent(in) :: n
    integer, intent(out) :: copy
    copy = 0
    if (nodes == size(node)) return
    call new_node(node(n)%kind, node(n)%token, copy)
    node(copy) = node(n)
    node(copy)%next = 0
  end subroutine copy_node

  subroutine name_of(n, term)
    integer, intent(in) :: n
    integer, intent(out) :: term
    integer :: s
    s = node(n)%symbol
    term = 0
    if (is_own(s)) then
      if (symbol(s)%rank > 0) return                 ! its bounds are perhaps other ones here
      call actual_term(s, term)
    else
      call copy_node(n, term)
    end if
  end subroutine name_of

  function is_own(s) result(answer)                  ! a variable of the procedure that is called
    integer, intent(in) :: s
    logical :: answer
    answer = .false.
    if (s == 0) return
    if (symbol(s)%kind == s_variable) answer = symbol(s)%scope == symbol(bound)%inner
  end function is_own

  subroutine argument_of(i, n, term)                 ! the first one of the intrinsic procedure i
    integer, intent(in) :: i, n
    integer, intent(out) :: term
    integer :: s
    s = 0
    if (node(n)%kind == e_name) s = node(n)%symbol
    if (.not. is_own(s)) then
      call term_of(n, term)
      return
    end if
    term = 0
    select case (i)
    case (i_size)
      if (symbol(s)%shape /= a_assumed .and. symbol(s)%shape /= a_deferred) return
    case (i_len)
      if (types(symbol(s)%type)%length /= l_assumed .and. types(symbol(s)%type)%length /= l_deferred) return
    case (i_allocated, i_associated, i_present)
    case default
      if (symbol(s)%rank > 0) return
    end select
    call actual_term(s, term)
  end subroutine argument_of

  subroutine actual_term(s, term)
    integer, intent(in) :: s
    integer, intent(out) :: term
    integer(int64) :: value
    logical :: is_known
    term = 0
    if (actual(s) == 0) return
    if (node(actual(s))%rank /= symbol(s)%rank) return           ! an elemental procedure, or elements in their order
    if (moment == b_ensures) then                    ! only what surely has the same meaning behind the call
      if (symbol(s)%is_value) return
      if (node(actual(s))%kind /= e_name) then
        call find_constant(actual(s), value, is_known)
        if (.not. is_known) return
      end if
    end if
    call copy_node(actual(s), term)
  end subroutine actual_term

  ! ------ Messages

  function text_of_contract(i) result(text)          ! what stands in the brackets
    integer, intent(in) :: i
    character(len=:), allocatable :: text
    integer :: n, first, last, k
    n = contract(i)%expression
    last = token(node(n)%behind - 1)%place + token(node(n)%behind - 1)%length - 1
    do while (node(n)%child > 0)
      if (node(node(n)%child)%token >= node(n)%token) exit
      n = node(n)%child
    end do
    first = token(node(n)%token)%place
    allocate (character(len=last - first + 1) :: text)
    do k = first, last
      text(k - first + 1:k - first + 1) = source_text%c(k)
    end do
  end function text_of_contract

end module contract_terms
