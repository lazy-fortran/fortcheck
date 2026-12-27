module fortcheck_worker
    !! One run of the front end. It ends the program at the first mistake, so it
    !! runs in a process of its own that `check_files` starts again and again.
    use, intrinsic :: iso_fortran_env, only: error_unit
    use fortran_tokens, only: add_gap
    use fortstd_program, only: program_arguments
    use fortstd_status, only: status_t
    use fortstd_string, only: string_list_t
    use fortstd_system, only: file_read_all
    use front_end, only: open_front_end, read_program
    use messages, only: is_limited, is_repeated
    use program_units, only: find_meaning, open_meaning
    implicit none
    private
    public :: run_worker, next_input_byte, write_error_byte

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
        stop
    end subroutine run_worker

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
