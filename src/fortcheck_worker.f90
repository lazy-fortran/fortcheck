module fortcheck_worker
    !! One run of the front end. It ends the program at the first mistake, so it
    !! runs in a process of its own that `check_files` starts again and again.
    use, intrinsic :: iso_fortran_env, only: error_unit
    use leaks, only: find_lonely_pointers
    use split_sections, only: find_split_sections
    use aliasing, only: find_aliases
    use component_values, only: find_component_mistakes
    use contracts, only: find_contracts
    use data_races, only: find_races
    use iterations, only: find_shared_elements
    use owners, only: find_second_owners
    use effects, only: find_effects
    use failure_paths, only: find_idle_programs
    use flow_state, only: is_strict
    use fortcheck_input, only: FILE_START, LEFT_OUT
    use fortran_tokens, only: add_gap, gap_declaration, gap_statement, spelling, tokens
    use fortstd_program, only: program_arguments
    use fortstd_status, only: status_t
    use fortstd_string, only: string_list_t, to_lower
    use fortstd_system, only: file_read_all
    use front_end, only: open_front_end, read_program
    use ignored_status, only: find_ignored_status
    use loop_order, only: find_loop_order
    use messages, only: is_repeated
    use missing_cases, only: find_missing_cases
    use missing_declarations, only: find_missing_declarations
    use names, only: enter_text
    use parallel_regions, only: open_regions
    use program_units, only: find_meaning, open_meaning
    use short_circuit, only: find_short_circuits
    use tree, only: nodes
    use unreachable, only: find_unreachable
    use unsafe_places, only: find_unsafe_places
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
        !! Kind 0 asks for all places that are not proven.
        integer, intent(in) :: first
        type(string_list_t) :: arguments
        type(status_t) :: status
        type(open_name), allocatable :: open_names(:)
        integer, allocatable :: hidden_names(:)         !! in lines that only OpenMP reads
        integer, allocatable :: left_out_at(:)
        logical :: has_gaps
        integer :: gap(2), i, k, program_nodes, program_tokens

        call program_arguments(arguments)
        call file_read_all(arguments%items(first)%s, input, status)
        if (.not. status%ok()) then
            write (error_unit, '(a)') status%message
            stop 2
        end if
        at = 0
        line = ''
        allocate (left_out_at(0))
        has_gaps = .false.
        do i = first + 1, arguments%n - 1, 2
            do k = 1, 2
                read (arguments%items(i + k - 1)%s, *) gap(k)
            end do
            if (gap(1) == 0) then
                is_strict = .true.
                cycle
            end if
            has_gaps = .true.
            call add_gap(gap(1), gap(2))
            if (gap(1) == gap_statement .or. gap(1) == gap_declaration) left_out_at = [left_out_at, gap(2)]
        end do
        is_repeated = .true.
        call open_front_end()
        call open_meaning()
        call read_program()
        call find_meaning(1)
        program_nodes = nodes
        program_tokens = tokens
        call find_contracts()
        if (.not. has_gaps) then
            call find_open_names([character(len=3) :: '!$ ', '!$&'], open_names)
            hidden_names = open_names%name
            call find_lonely_pointers()
            call find_value_mistakes(hidden_names)
        end if
        call find_open_names([character(len=3) :: '!$ ', '!$&', '!$o', '!$a', '!$f', LEFT_OUT], open_names)
        do i = 1, size(left_out_at)
            call add_left_out(open_names, left_out_at(i))
        end do
        call find_unused_names(open_names)
        call find_short_circuits(program_nodes)
        call find_idle_programs(open_names)
        call open_regions()
        call find_effects()
        if (.not. has_gaps) call find_component_mistakes(hidden_names)
        call find_aliases()
        call find_second_owners()
        call find_races(program_nodes)
        call find_split_sections()
        call find_shared_elements(program_nodes)
        call find_ignored_status(open_names)
        call find_unreachable(input)
        call find_missing_declarations(program_nodes)
        call find_missing_cases()
        call find_loop_order(program_nodes)
        call find_unsafe_places(input, program_tokens)
        stop
    end subroutine run_worker

    subroutine find_open_names(starts, names)
        !! In lines such as `!$ x = 1`, which are comments for the front end.
        character(len=3), intent(in) :: starts(:)       !! with lower case letters. A digit counts as a blank
        type(open_name), allocatable, intent(out) :: names(:)
        character(len=:), allocatable :: text
        character(len=3) :: start
        integer :: line, behind, first, count, file, i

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
            call add_names(names, count, text(3:), first, merge(0, behind, start == LEFT_OUT))      ! 0: up to the end of the file
        end do
        do i = file, count
            if (names(i)%behind == 0) names(i)%behind = len(input) + 1
        end do
        names = names(:count)
    end subroutine find_open_names

    subroutine add_names(names, count, text, first, behind)
        type(open_name), allocatable, intent(inout) :: names(:)
        integer, intent(inout) :: count                 !! of the names in the list
        character(len=*), intent(in) :: text            !! in lower case
        integer, intent(in) :: first, behind            !! where they count
        type(open_name), allocatable :: larger(:)
        integer :: i, length

        i = 1
        do while (i <= len(text))
            length = verify(text(i:)//' ', letters//'0123456789_') - 1
            if (length > 0 .and. index(letters, text(i:i)) > 0) then
                if (count == size(names)) then
                    allocate (larger(2*count + 100))
                    larger(:count) = names
                    call move_alloc(larger, names)
                end if
                count = count + 1
                names(count) = open_name(0, first, behind)
                call enter_text(spelling, text(i:i + length - 1), names(count)%name)
            end if
            i = i + max(length, 1)
        end do
    end subroutine add_names

    subroutine add_left_out(names, place)
        !! The names of a statement that was left out because of a mistake.
        type(open_name), allocatable, intent(inout) :: names(:)
        integer, intent(in) :: place
        integer :: behind, count, comment
        character(len=:), allocatable :: line

        behind = place
        do
            line = input(behind:behind + index(input(behind:)//achar(10), achar(10)) - 2)
            behind = behind + len(line) + 1
            comment = index(line//'!', '!')
            line = trim(line(:comment - 1))
            if (behind > len(input)) exit
            if (len(line) > 0) then
                if (line(len(line):) /= '&') exit
            end if
        end do
        count = size(names)
        call add_names(names, count, to_lower(input(place:min(behind, len(input) + 1) - 1)), place, behind)
        names = names(:count)
    end subroutine add_left_out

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
