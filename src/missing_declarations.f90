! Declarations that Fortran does not demand, and without which it finds fewer mistakes: implicit none, and what a procedure does with an
! argument. Procedures outside of modules are left out, because much old code is written like that.
module missing_declarations
  use effects, only: body
  use messages, only: advise
  use parallel_regions, only: is_in_tree
  use tree, only: node
  use rule_numbers, only: r_module, r_submodule, r_main_program
  use symbols, only: symbol, symbols_used, scope, global_scope, s_module, s_variable, intent_none
  implicit none
  private
  public :: find_missing_declarations

contains

  subroutine find_missing_declarations(last_node)
    integer, intent(in) :: last_node
    integer :: n
    do n = 1, last_node
      select case (node(n)%kind)
      case (r_module, r_submodule, r_main_program)
        if (node(n)%symbol > 0 .and. is_in_tree(n)) call check_unit(n)
      end select
    end do
    call check_arguments()
    call check_global_names()
  end subroutine find_missing_declarations

  subroutine check_global_names()                    ! gfortran only sees it if both are in one file
    integer :: s, module
    do module = 1, symbols_used
      if (symbol(module)%kind /= s_module .or. symbol(module)%token == 0) cycle
      do s = 1, symbols_used
        if (body(s) == 0 .or. symbol(s)%scope /= global_scope .or. symbol(s)%name /= symbol(module)%name) cycle
        if (symbol(s)%token > 0) call advise(symbol(s)%token, '[shared-name] a module has this name too, which the standard forbids')
      end do
    end do
  end subroutine check_global_names

  subroutine check_unit(n)
    integer, intent(in) :: n
    integer :: inner, t
    inner = symbol(node(n)%symbol)%inner
    if (inner == 0) return
    if (all(scope(inner)%usual_type == 0) .or. scope(inner)%first == 0) return             ! no names of its own: left out by an #if
    t = symbol(node(n)%symbol)%token
    if (t == 0) t = node(n)%token                    ! a program without a name
    call advise(t, '[implicit-none] no implicit none')
  end subroutine check_unit

  subroutine check_arguments()
    integer :: s, procedure
    do s = 1, symbols_used
      if (symbol(s)%kind /= s_variable .or. symbol(s)%argument == 0 .or. symbol(s)%intent /= intent_none) cycle
      if (symbol(s)%is_procedure .or. symbol(s)%is_pointer .or. symbol(s)%is_value .or. symbol(s)%token == 0) cycle
      procedure = scope(symbol(s)%scope)%owner
      if (procedure == 0) cycle
      if (body(procedure) == 0 .or. symbol(procedure)%scope == global_scope) cycle
      call advise(symbol(s)%token, '[missing-intent] an argument without intent')
    end do
  end subroutine check_arguments

end module missing_declarations
