module fortcheck_worker
    !! One run of the front end. It ends the program at the first mistake, so it
    !! runs in a process of its own that `check_files` starts again and again.
    use, intrinsic :: iso_fortran_env, only: error_unit
    use fortran_tokens, only: add_gap, spelling
    use fortstd_program, only: program_arguments
    use fortstd_status, only: status_t
    use fortstd_string, only: string_list_t, to_lower
    use fortstd_system, only: file_read_all
    use front_end, only: open_front_end, read_program
    use messages, only: is_limited, is_repeated
    use names, only: enter_text
    use program_units, only: find_meaning, open_meaning
    use value_flow, only: find_value_mistakes
    implicit none
    private
    public :: run_worker, next_input_byte, write_error_byte

    character(len=*), parameter :: letters = 'abcdefghijklmnopqrstuvwxyz'
    character(len=:), allocatable :: input, line
    integer :: at = 0

contains

    subroutine run_worker(first)
        !! Ends the program. `first`: the number of its argument with the file.
        !! Behind it stand pairs of kind and place of gaps, see `fortran_tokens`.
        integer, intent(in) :: first
        type(string_list_t) :: arguments
        type(status_t) :: status
        integer :: gap(2), i, k

        call program_arguments(arguments)
        call file_read_all(arguments%items(first)%s, input, status)
        if (.not. status%ok()) then
            write (error_unit, '(a)') status%message
            stop 2
        end if
        at = 0
        line = ''
        do i = first + 1, arguments%n - 1, 2
            do k = 1, 2
                read (arguments%items(i + k - 1)%s, *) gap(k)
            end do
            call add_gap(gap(1), gap(2))
        end do
        is_limited = .false.
        is_repeated = .true.
        call open_front_end()
        call open_meaning()
        call read_program()
        call find_meaning(1)
        if (arguments%n == first) call find_value_mistakes(names_for_openmp())
        stop
    end subroutine run_worker

    function names_for_openmp() result(names)
        !! In lines such as `!$ x = 1`, which are comments for the front end.
        integer, allocatable :: names(:)
        character(len=:), allocatable :: text
        integer :: line, behind, first, length, name

        allocate (names(0))
        line = 1
        do while (line <= len(input))
            behind = index(input(line:), achar(10))
            if (behind == 0) behind = len(input) - line + 2
            behind = line + behind
            text = adjustl(input(line:behind - 2))
            line = behind
            if (len(text) < 3) cycle
            if (index('!cC*', text(1:1)) == 0 .or. text(2:2) /= '$' .or. index(' &0123456789', text(3:3)) == 0) cycle
            text = to_lower(text(3:))//' '
            first = scan(text, letters)
            do while (first > 0)
                length = verify(text(first:), letters//'0123456789_') - 1
                call enter_text(spelling, text(first:first + length - 1), name)
                names = [names, name]
                text = text(first + length:)
                first = scan(text, letters)
            end do
        end do
    end function names_for_openmp

    integer function next_input_byte() result(byte)
        byte = -1
        if (at >= len(input)) return
        at = at + 1
        byte = ichar(input(at:at))
    end function next_input_byte

    subroutine write_error_byte(byte)
        integer, intent(in) :: byte
        if (byte == 10) then
            write (error_unit, '(a)') line
            line = ''
        else
            line = line//achar(byte)
        end if
    end subroutine write_error_byte

end module fortcheck_worker

! The front end calls these by name, because it also runs without a library.
subroutine get_byte(byte)
    use fortcheck_worker, only: next_input_byte
    implicit none
    integer, intent(out) :: byte
    byte = next_input_byte()
end subroutine get_byte

subroutine put_error_byte(byte)
    use fortcheck_worker, only: write_error_byte
    implicit none
    integer, intent(in) :: byte
    call write_error_byte(byte)
end subroutine put_error_byte
