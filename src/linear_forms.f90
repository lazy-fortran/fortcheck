! Integer values as sums such as 2*u + v - 1, where u and v are unknown values that never change, and facts about them. A fact says that
! a sum is not negative. The facts at a statement form a list: each one points to the one before it, so that the facts of two ways
! that meet are the common beginning of their lists.
module linear_forms
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  private
  public :: form_record, form, open_forms, set_constant, set_unknown_form, set_new, combine, store_form, are_same, add_fact, &
            common_facts, is_proven, unknowns, facts

  integer, parameter :: term_limit = 6
  type :: form_record
    logical :: is_known                              ! .false.: no sum of this kind, or too long
    integer(int64) :: value
    integer :: terms
    integer :: unknown(term_limit)
    integer(int64) :: factor(term_limit)
  end type form_record

  integer, parameter :: form_limit = 200000
  type(form_record), allocatable :: form(:)          ! that belong to variables
  integer :: forms
  integer :: unknowns                                ! younger ones have larger numbers
  integer(int64), allocatable :: largest(:)          ! of an unknown from a variable, whose smallest value is -largest - 1. 0: no limit

  integer, parameter :: fact_limit = 100000
  type(form_record), allocatable :: fact(:)
  integer, allocatable :: fact_before(:)             ! 0: none
  integer :: facts

  integer(int64), parameter :: value_limit = 2_int64**40         ! the sums below cannot overflow
  integer(int64), parameter :: factor_limit = 2_int64**20
  integer, parameter :: depth_limit = 6, step_limit = 400
  integer :: steps

contains

  subroutine open_forms()                            ! for each procedure
    if (.not. allocated(form)) allocate (form(form_limit), fact(fact_limit), fact_before(fact_limit), largest(1000))
    forms = 0
    unknowns = 0
    facts = 0
  end subroutine open_forms

  subroutine set_constant(value, f)
    integer(int64), intent(in) :: value
    type(form_record), intent(out) :: f
    f%is_known = abs(value) < value_limit
    f%value = value
    f%terms = 0
  end subroutine set_constant

  subroutine set_unknown_form(f)
    type(form_record), intent(out) :: f
    call set_constant(0_int64, f)
    f%is_known = .false.
  end subroutine set_unknown_form

  subroutine set_new(f, limit)                       ! a value of which nothing is known, but perhaps its largest value
    type(form_record), intent(out) :: f
    integer(int64), intent(in), optional :: limit
    call set_constant(0_int64, f)
    unknowns = unknowns + 1
    if (unknowns > size(largest)) largest = [largest, largest]
    largest(unknowns) = 0
    if (present(limit)) largest(unknowns) = limit
    f%terms = 1
    f%unknown(1) = unknowns
    f%factor(1) = 1
  end subroutine set_new

  subroutine combine(a, factor, b, value, f)         ! a + factor*b + value
    type(form_record), intent(in) :: a, b
    integer(int64), intent(in) :: factor, value
    type(form_record), intent(out) :: f
    integer :: i, k
    call set_unknown_form(f)
    if (.not. a%is_known .or. .not. b%is_known .or. abs(factor) > factor_limit .or. abs(value) > value_limit) return
    f%value = a%value + factor*b%value + value
    f%terms = a%terms
    do i = 1, a%terms
      f%unknown(i) = a%unknown(i)
      f%factor(i) = a%factor(i)
    end do
    do i = 1, b%terms
      k = place_in(f, b%unknown(i))
      if (k == 0) then
        if (f%terms == term_limit) return
        f%terms = f%terms + 1
        k = f%terms
        f%unknown(k) = b%unknown(i)
        f%factor(k) = 0
      end if
      f%factor(k) = f%factor(k) + factor*b%factor(i)
      if (abs(f%factor(k)) > factor_limit) return
      if (f%factor(k) == 0) then
        f%unknown(k) = f%unknown(f%terms)
        f%factor(k) = f%factor(f%terms)
        f%terms = f%terms - 1
      end if
    end do
    f%is_known = abs(f%value) < value_limit
  end subroutine combine

  function place_in(f, unknown) result(place)        ! 0: not there
    type(form_record), intent(in) :: f
    integer, intent(in) :: unknown
    integer :: place, i
    place = 0
    do i = 1, f%terms
      if (f%unknown(i) == unknown) place = i
    end do
  end function place_in

  subroutine store_form(f, n)                        ! n: 0 if there is no room
    type(form_record), intent(in) :: f
    integer, intent(out) :: n
    n = 0
    if (forms == form_limit) return
    forms = forms + 1
    n = forms
    form(n) = f
  end subroutine store_form

  function are_same(a, b) result(answer)             ! numbers of stored forms
    integer, intent(in) :: a, b
    logical :: answer
    type(form_record) :: difference
    call combine(form(a), -1_int64, form(b), 0_int64, difference)
    answer = difference%is_known .and. difference%terms == 0 .and. difference%value == 0
  end function are_same

  ! ------ Facts

  subroutine add_fact(f, last)                       ! last: the list it is added to
    type(form_record), intent(in) :: f
    integer, intent(inout) :: last
    if (.not. f%is_known .or. f%terms == 0 .or. facts == fact_limit) return
    facts = facts + 1
    fact(facts) = f
    fact_before(facts) = last
    last = facts
  end subroutine add_fact

  function common_facts(a, b) result(last)
    integer, intent(in) :: a, b
    integer :: last, other
    last = a
    other = b
    do while (last /= other)
      if (last > other) then
        last = fact_before(last)
      else
        other = fact_before(other)
      end if
    end do
  end function common_facts

  function is_proven(f, last) result(answer)         ! f is not negative
    type(form_record), intent(in) :: f
    integer, intent(in) :: last
    logical :: answer
    steps = 0
    answer = .false.
    if (f%is_known) call prove(f, last, depth_limit, answer)
  end function is_proven

  ! Facts are taken away from f until a number is left
  recursive subroutine prove(f, last, depth, answer)
    type(form_record), intent(in) :: f
    integer, intent(in) :: last, depth
    logical, intent(out) :: answer
    type(form_record) :: rest
    integer :: i, k
    integer(int64) :: factor
    answer = is_never_negative(f)
    if (answer .or. f%terms == 0 .or. depth == 0) return
    i = last
    do while (i > 0 .and. .not. answer .and. steps < step_limit)
      k = place_in(fact(i), f%unknown(1))
      if (k > 0) then
        factor = f%factor(1)/fact(i)%factor(k)
        if (factor > 0 .and. factor*fact(i)%factor(k) == f%factor(1)) then
          steps = steps + 1
          call combine(f, -factor, fact(i), 0_int64, rest)
          if (rest%is_known) call prove(rest, last, depth - 1, answer)
        end if
      end if
      i = fact_before(i)
    end do
  end subroutine prove

  function is_never_negative(f) result(answer)       ! whatever its variables contain
    type(form_record), intent(in) :: f
    logical :: answer
    integer(int64) :: lowest, limit
    integer :: i
    lowest = f%value
    answer = .false.
    do i = 1, f%terms
      limit = largest(f%unknown(i))
      if (limit == 0) return
      lowest = lowest - abs(f%factor(i))*(limit + merge(1, 0, f%factor(i) > 0))
    end do
    answer = lowest >= 0
  end function is_never_negative

end module linear_forms
