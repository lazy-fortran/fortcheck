! Places that the analysis cannot judge, for the level strict: pointers, parallel regions, calls to C, arguments with a size that a
! caller can miss, and procedures without an interface. A person has judged them if the
! file has a line such as !$fo unsafe(pointer): the list is freed in close_list. A line without a reason does not count.
module unsafe_places
  use fortstd_string, only: to_lower
  use fortcheck_input, only: FILE_START
  use flow_state, only: is_strict
  use fortran_tokens, only: spelling, token, tokens, statement, statement_of, k_name
  use names, only: enter_text
  use expressions, only: is_symbol
  use messages, only: advise
  use omp_directives, only: directive, directive_count
  use symbols, only: symbol, symbols_used, scope, types, s_variable, s_component, s_function, s_subroutine, a_explicit, &
                     a_assumed_size, b_character
  implicit none
  private
  public :: find_unsafe_places

  character(len=*), parameter :: newline = new_line('a')
  character(len=:), allocatable :: text

contains

  subroutine find_unsafe_places(input, program_tokens)           ! after open_regions
    character(len=*), intent(in) :: input            ! the text of the program
    integer, intent(in) :: program_tokens            ! the ones behind belong to directives
    character(len=*), parameter :: names_for_c(5) = [character(len=15) :: 'c_loc', 'c_funloc', 'c_f_pointer', 'c_f_procpointer', &
                                                     'c_f_strpointer']
    integer :: w_c(size(names_for_c)), w_bind, w_letter, w_type, w_use, w_parallel, w_end, i, t, first
    if (.not. is_strict) return
    text = to_lower(input)
    do i = 1, size(names_for_c)
      call enter_text(spelling, trim(names_for_c(i)), w_c(i))
    end do
    call enter_text(spelling, 'bind', w_bind)
    call enter_text(spelling, 'c', w_letter)
    call enter_text(spelling, 'type', w_type)
    call enter_text(spelling, 'use', w_use)
    call enter_text(spelling, 'parallel', w_parallel)
    call enter_text(spelling, 'end', w_end)
    do i = 1, symbols_used
      if (.not. symbol(i)%is_pointer .or. symbol(i)%token == 0) cycle
      if (all(symbol(i)%kind /= [s_variable, s_component, s_function])) cycle
      call report(symbol(i)%token, 'pointer', 'a pointer')
    end do
    do i = 1, symbols_used
      if (symbol(i)%token == 0 .or. symbol(i)%token > program_tokens) cycle
      if (has_no_interface(i)) call report(symbol(i)%token, 'interface', 'a procedure without an interface')
      if (.not. has_fixed_size(i)) cycle
      if (.not. is_for_c(scope(symbol(i)%scope)%owner, w_bind)) call report(symbol(i)%token, 'size', 'an argument with a size of its own')
    end do
    do t = 1, program_tokens - 2
      if (token(t)%kind /= k_name) cycle
      first = token(statement(statement_of(t))%first)%value
      if (first == w_use) cycle
      if (token(t)%value == w_bind .and. is_symbol(t + 1, '(', ' ') .and. first /= w_type) then
        if (token(t + 2)%kind == k_name .and. token(t + 2)%value == w_letter) call report(t, 'ffi', 'a procedure or variable for C')
      else if (any(w_c == token(t)%value)) then
        call report(t, 'ffi', 'an address for C')
      end if
    end do
    do i = 1, directive_count
      t = directive(i)%first
      if (token(t)%value == w_end) cycle
      do t = directive(i)%first, directive(i)%last
        if (token(t)%kind /= k_name) exit
        if (token(t)%value == w_parallel) call report(t, 'omp', 'a parallel region')
      end do
    end do
  end subroutine find_unsafe_places

  function has_no_interface(s) result(answer)        ! nothing compares the arguments of its calls
    integer, intent(in) :: s
    logical :: answer
    answer = symbol(s)%is_external .and. symbol(s)%arguments < 0 .and. &
             any(symbol(s)%kind == [s_subroutine, s_function, s_variable])
  end function has_no_interface

  function has_fixed_size(s) result(answer)          ! x(n), x(*) or a text(len=8): a caller can give less memory
    integer, intent(in) :: s
    logical :: answer
    answer = .false.
    if (symbol(s)%argument == 0 .or. symbol(s)%kind /= s_variable .or. symbol(s)%type == 0) return
    if (symbol(s)%is_pointer .or. symbol(s)%is_allocatable .or. symbol(s)%is_value) return
    answer = symbol(s)%rank > 0 .and. any(symbol(s)%shape == [a_explicit, a_assumed_size])
    if (types(symbol(s)%type)%base == b_character) &
      answer = answer .or. types(symbol(s)%type)%length > 1 .or. symbol(s)%length > 0
  end function has_fixed_size

  function is_for_c(s, w_bind) result(answer)        ! a procedure with bind, which needs the marker ffi
    integer, intent(in) :: s, w_bind
    logical :: answer
    integer :: i, t
    answer = .false.
    if (s == 0) return
    if (symbol(s)%token == 0) return
    i = statement_of(symbol(s)%token)
    do t = symbol(s)%token, tokens
      if (statement_of(t) /= i) exit
      if (token(t)%kind == k_name .and. token(t)%value == w_bind) answer = .true.
    end do
  end function is_for_c

  subroutine report(t, kind, what)
    integer, intent(in) :: t
    character(len=*), intent(in) :: kind, what
    if (.not. is_marked(token(t)%place, kind)) call advise(t, '[unsafe] '//what//' needs !$fo unsafe('//kind//') and a reason in this file')
  end subroutine report

  function is_marked(place, kind) result(answer)
    integer, intent(in) :: place
    character(len=*), intent(in) :: kind
    logical :: answer
    character(len=:), allocatable :: marker
    integer :: first, last, at
    first = max(index(text(:place), newline//FILE_START//newline, back=.true.), 1)
    last = index(text(place:), newline//FILE_START//newline)
    last = merge(place + last, len(text), last > 0)
    marker = '!$fo unsafe('//kind//'):'
    answer = .false.
    do while (.not. answer)
      at = index(text(first:last), marker)
      if (at == 0) return
      first = first + at - 1 + len(marker)
      at = index(text(first:last)//newline, newline)
      answer = len_trim(text(first:first + at - 2)) > 0
    end do
  end function is_marked

end module unsafe_places
