program main
    !! `fortcheck [--language NAME] [-I FOLDER] [-D MACRO] [--limit N] [--tests] [--strict] FILE...`, for tests and trials. `fo` uses the library.
    use, intrinsic :: iso_fortran_env, only: error_unit
    use fortcheck, only: check_files, check_options_t, message_t, message_text
    use fortcheck_worker, only: run_worker
    use fortstd_program, only: program_arguments
    use fortstd_status, only: status_t
    use fortstd_string, only: string_list_t
    use fortstd_system, only: program_own
    implicit none
    type(string_list_t) :: arguments, files, missing, unread
    type(check_options_t) :: options
    type(message_t), allocatable :: messages(:)
    type(status_t) :: status
    logical :: is_complete
    integer :: i

    call program_arguments(arguments)
    if (arguments%n > 1) then
        if (arguments%items(1)%s == '--worker') call run_worker(2)
    end if
    call read_arguments()
    call program_own(options%program, status)
    call options%arguments%push('--worker')
    if (status%ok()) call check_files(files, options, messages, missing, unread, is_complete, status)
    if (allocated(messages)) then
        do i = 1, size(messages)
            write (*, '(a)', advance='no') message_text(messages(i))
        end do
    end if
    if (.not. status%ok()) then
        write (error_unit, '(a)') status%message
        stop 2
    end if
    do i = 1, unread%n
        write (*, '(2a)') 'Not checked: ', unread%items(i)%s
    end do
    do i = 1, missing%n
        write (*, '(3a)') 'The module ', missing%items(i)%s, ' is in none of the files. Its names are not checked.'
    end do
    if (is_complete .and. size(messages) + unread%n == 0) stop
    if (.not. is_complete) write (*, '(a)') 'There can be more errors.'
    stop 1, quiet = .true.

contains

    subroutine read_arguments()
        integer :: k
        k = 1
        do while (k <= arguments%n)
            select case (arguments%items(k)%s)
            case ('--language')
                options%input%language = value_of(k)
            case ('-I')
                call options%input%folders%push(value_of(k))
            case ('-D')
                call options%input%macros%push(value_of(k))
            case ('--strict')
                options%is_strict = .true.
            case ('--tests')
                options%are_tests = .true.
            case ('--limit')
                read (arguments%items(k + 1)%s, *) options%limit
                k = k + 1
            case default
                call files%push(arguments%items(k)%s)
            end select
            k = k + 1
        end do
        if (files%n > 0) return
        write (error_unit, '(a)') 'fortcheck [--language NAME] [-I FOLDER] [-D MACRO] [--limit N] [--tests] [--strict] FILE...'
        stop 2
    end subroutine read_arguments

    function value_of(k) result(text)
        integer, intent(inout) :: k
        character(len=:), allocatable :: text
        k = k + 1
        text = ''
        if (k <= arguments%n) text = arguments%items(k)%s
    end function value_of

end program main
