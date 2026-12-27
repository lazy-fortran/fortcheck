module fortcheck_worker
    !! One run of the front end. It ends the program at the first mistake, so it
    !! runs in a process of its own that `check_files` starts again and again.
    use, intrinsic :: iso_fortran_env, only: error_unit
    use fortcheck_input, only: FILE_START, LEFT_OUT
    use fortran_tokens, only: add_gap, spelling
    use fortstd_program, only: program_arguments
    use fortstd_status, only: status_t
    use fortstd_string, only: string_list_t, to_lower
    use fortstd_system, only: file_read_all
    use front_end, only: open_front_end, read_program
    use messages, only: is_limited, is_repeated
    use names, only: enter_text
    use program_units, only: find_meaning, open_meaning
    use unused_names, only: find_unused_names, open_name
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
        type(open_name), allocatable :: open_names(:)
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
        if (arguments%n == first) then
            call find_open_names([character(len=3) :: '!$ ', '!$&'], open_names)
            call find_value_mistakes(open_names%name)
            call find_open_names([character(len=3) :: '!$ ', '!$&', '!$o', '!$a', LEFT_OUT], open_names)
            call find_unused_names(open_names)
        end if
        stop
    end subroutine run_worker

    subroutine find_open_names(starts, names)
        !! In lines such as `!$ x = 1`, which are comments for the front end.
        character(len=3), intent(in) :: starts(:)       !! with lower case letters. A digit counts as a blank
        type(open_name), allocatable, intent(out) :: names(:)
        type(open_name), allocatable :: larger(:)
        character(len=:), allocatable :: text
        character(len=3) :: start
        integer :: line, behind, first, length, count, file, i

        allocate (names(1000))
        count = 0
        file = 1                                        ! number of the first name of this file
        line = 1
        do while (line <= len(input))
            behind = index(input(line:), achar(10))
            if (behind == 0) behind = len(input) - line + 2
            behind = line + behind
            if (input(line:min(line + 2, len(input))) == FILE_START) then
                do i = file, count
                    if (names(i)%behind == 0) names(i)%behind = line
                end do
                file = count + 1
            end if
            first = line
            line = behind
            text = adjustl(input(first:behind - 2))
            if (len(text) < 3) cycle
            if (index('!cC*', text(1:1)) == 0) cycle
            text = to_lower(text)//' '
            start = '!'//text(2:3)
            if (index('0123456789', text(3:3)) > 0) start(3:3) = ' '
            if (all(starts /= start)) cycle
            i = 3
            do while (i <= len(text))
                length = verify(text(i:), letters//'0123456789_') - 1
                if (length > 0 .and. index(letters, text(i:i)) > 0) then
                    if (count == size(names)) then
                        allocate (larger(2*count))
                        larger(:count) = names
                        call move_alloc(larger, names)
                    end if
                    count = count + 1
                    names(count) = open_name(0, first, behind)
                    if (start == LEFT_OUT) names(count)%behind = 0      ! up to the end of the file
                    call enter_text(spelling, text(i:i + length - 1), names(count)%name)
                end if
                i = i + max(length, 1)
            end do
        end do
        do i = file, count
            if (names(i)%behind == 0) names(i)%behind = len(input) + 1
        end do
        names = names(:count)
    end subroutine find_open_names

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
