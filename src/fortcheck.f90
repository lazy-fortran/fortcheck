module fortcheck
    !! Checks Fortran files that belong together.
    !!
    !! The front end stops at the first mistake. It is started again without the
    !! statement at fault until it finds nothing or `limit` mistakes are known.
    use fortcheck_input, only: FILE_START, input_options_t, join_files, read_file
    use fortran_tokens, only: gap_checked, gap_declaration, gap_name, gap_statement, gap_values
    use fortstd_program, only: job_t, program_result_t, program_run
    use fortstd_status, only: STD_ERR_FORMAT, status_fail, status_t
    use fortstd_string, only: str, string_list_t, to_lower
    use fortstd_system, only: file_write_all, folder_create_temporary, folder_remove_tree
    implicit none
    private
    public :: check_options_t, input_options_t, message_t, check_files, message_text, is_generated

    type :: check_options_t
        type(input_options_t) :: input
        integer :: limit = 20                           !! mistakes
        character(len=:), allocatable :: program        !! that calls `run_worker` with the name of a file and gaps
        type(string_list_t) :: arguments                !! in front of them
        type(string_list_t) :: tests                    !! those of the files that are tests, see `is_left_out`
        logical :: is_strict = .false.                  !! advice about every place that is not proven to be right
    end type check_options_t

    type :: message_t
        character(len=:), allocatable :: file
        integer :: line = 0
        integer :: column = 0                           !! 0: not known
        character(len=:), allocatable :: reason
        character(len=:), allocatable :: source         !! the line
        logical :: is_advice = .false.                  !! no mistake, but better changed
        character(len=:), allocatable :: rule           !! of an advice: unused-import, short-circuit, cannot-fail, aliasing,
                                                        !! ignored-status, unreachable, data-race, dangling-pointer,
                                                        !! loop-order, implicit-none, missing-intent, unsafe or not-proven
    end type message_t

    type :: mistake_t
        character(len=1) :: kind = ' '                  !! see `is_repeated` of the front end
        integer :: statement = 0, place = 0
        character(len=:), allocatable :: text           !! of the program from the place on
        type(message_t) :: message
    end type mistake_t

    type :: open_source_t                               !! the file of the last message, for the next one
        character(len=:), allocatable :: file, text
        integer :: line = 1, first = 1                  !! a line and where it begins
        logical :: is_there = .false.
    end type open_source_t

    character(len=1), parameter :: newline = achar(10)
    integer, parameter :: misplaced_limit = 10          !! statements after which nothing fits any more

contains

    subroutine check_files(files, options, messages, missing, unread, is_complete, status)
        !! Without `is_complete` there can be more mistakes. Nothing is said about names from the `missing` modules,
        !! and nothing about the `unread` files, which stand there with the reason.
        type(string_list_t), intent(in) :: files
        type(check_options_t), intent(in) :: options
        type(message_t), allocatable, intent(out) :: messages(:)
        type(string_list_t), intent(out) :: missing, unread
        logical, intent(out) :: is_complete
        type(status_t), intent(out) :: status
        type(message_t), allocatable :: more(:)
        type(string_list_t) :: twins, order, absent, ignored, others
        logical :: is_part_complete, is_text_generated
        logical, allocatable :: is_wanted(:)
        integer :: i, k

        call check_program(files, options, .false., messages, missing, unread, twins, is_complete, status)
        do i = 1, twins%n                               ! each with its own version of a module
            if (.not. status%ok()) return
            order = string_list_t()
            call order%push(twins%items(i)%s)
            do k = 1, files%n
                if (files%items(k)%s /= twins%items(i)%s) call order%push(files%items(k)%s)
            end do
            call check_program(order, options, .true., more, absent, ignored, others, is_part_complete, status)
            is_complete = is_complete .and. is_part_complete
            do k = 1, size(more)
                if (more(k)%file == twins%items(i)%s) messages = [messages, more(k)]
            end do
        end do
        call sort_messages(files, messages)
        allocate (is_wanted(size(messages)))
        is_text_generated = .false.
        do i = 1, size(messages)
            if (i == 1) then
                is_text_generated = is_generated(messages(i)%file, options%input)
            else if (messages(i)%file /= messages(i - 1)%file) then
                is_text_generated = is_generated(messages(i)%file, options%input)
            end if
            is_wanted(i) = .not. (messages(i)%is_advice .and. is_text_generated) .and. &
                           .not. is_left_out(messages(i), options) .and. &
                           .not. is_said(messages, i)
        end do
        messages = pack(messages, is_wanted)
    end subroutine check_files

    pure logical function is_said(messages, i)
        !! Each instance of a template has the mistakes of its text again.
        type(message_t), intent(in) :: messages(:)      !! sorted
        integer, intent(in) :: i
        integer :: k

        is_said = .false.
        do k = i - 1, 1, -1
            if (messages(k)%line /= messages(i)%line .or. messages(k)%column /= messages(i)%column) return
            if (messages(k)%file /= messages(i)%file) return
            is_said = messages(k)%reason == messages(i)%reason
            if (is_said) return
        end do
    end function is_said

    logical function is_left_out(message, options)
        !! What does not matter in tests: they compare what comes out, and their arrays are small. Only a test has to
        !! be able to fail, a benchmark just measures.
        type(message_t), intent(in) :: message
        type(check_options_t), intent(in) :: options
        logical :: is_test

        is_left_out = .false.
        if (.not. message%is_advice) return
        is_test = options%tests%has(message%file)
        select case (message%rule)
        case ('ignored-status', 'loop-order')
            is_left_out = is_test
        case ('cannot-fail')
            is_left_out = .not. is_test .or. index(message%reason, ': bench_') > 0
        end select
    end function is_left_out

    logical function is_generated(file, options)
        !! One of the first five lines is a comment with "generated" and "do not edit".
        character(len=*), intent(in) :: file
        type(input_options_t), intent(in), optional :: options
        type(input_options_t) :: chosen
        character(len=:), allocatable :: text, line
        type(status_t) :: status
        integer :: i, first, last

        if (present(options)) chosen = options
        is_generated = .false.
        call read_file(file, chosen, text, status)
        if (.not. status%ok()) return
        first = 1
        do i = 1, 5
            if (first > len(text) .or. is_generated) return
            last = first + index(text(first:)//newline, newline) - 2
            line = to_lower(adjustl(text(first:last)))
            is_generated = index(line, '!') == 1 .and. index(line, 'generated') > 0 .and. index(line, 'do not edit') > 0
            first = last + 2
        end do
    end function is_generated

    subroutine check_program(files, options, is_alone, messages, missing, unread, twins, is_complete, status)
        !! See `join_files`.
        type(string_list_t), intent(in) :: files
        type(check_options_t), intent(in) :: options
        logical, intent(in) :: is_alone
        type(message_t), allocatable, intent(out) :: messages(:)
        type(string_list_t), intent(out) :: missing, unread, twins
        logical, intent(out) :: is_complete
        type(status_t), intent(out) :: status
        character(len=:), allocatable :: input, folder
        type(status_t) :: removed

        allocate (messages(0))
        is_complete = .false.
        call join_files(files, options%input, is_alone, input, missing, unread, twins, status)
        if (.not. status%ok()) return
        call folder_create_temporary('fortcheck-', folder, status)
        if (.not. status%ok()) return
        call file_write_all(folder//'/input', input, status)
        if (status%ok()) call find_mistakes(folder//'/input', input, options, messages, unread, is_complete, status)
        call folder_remove_tree(folder, removed)
    end subroutine check_program

    subroutine find_mistakes(name, input, options, messages, unread, is_complete, status)
        !! `input` is the content of the file `name`.
        character(len=*), intent(in) :: name
        character(len=:), allocatable, intent(inout) :: input
        type(check_options_t), intent(in) :: options
        type(message_t), allocatable, intent(inout) :: messages(:)
        type(string_list_t), intent(inout) :: unread
        logical, intent(out) :: is_complete
        type(status_t), intent(out) :: status
        type(mistake_t) :: mistake
        integer :: gaps(2, 2*options%limit + 100), count, misplaced
        logical :: is_syntax, is_broken, is_bridged, is_right, has_lost_file

        count = 0
        misplaced = 0
        is_broken = .false.
        is_syntax = .true.                              ! whether the statements have never fitted together
        has_lost_file = .false.
        is_complete = .false.
        do
            call run_front_end(name, options, gaps(:, 1:count), mistake, messages, is_right, status)
            is_complete = is_right .and. .not. has_lost_file
            if (is_right .or. .not. status%ok() .or. count == size(gaps, 2)) return
            if (mistake%kind /= 's' .and. mistake%kind /= 'm') is_syntax = .false.
            if (is_twin(input, mistake)) then
                call unread%push(mistake%message%file//': '//mistake%message%reason)
                call leave_out_file(input, mistake%statement)
                if (has_no_file(input)) return
                call file_write_all(name, input, status)
                if (.not. status%ok()) return
                cycle
            end if
            call bridge()
            if (size(messages) == options%limit) return
            if (is_bridged) cycle
            if (mistake%statement > len(input)) return
            call leave_out_file(input, mistake%statement)
            if (has_no_file(input)) return
            call file_write_all(name, input, status)
            if (.not. status%ok()) return
            has_lost_file = .true.
            is_broken = .false.
            misplaced = 0
        end do

    contains

        subroutine bridge()
            !! A message and a gap, so that the next run gets further.
            integer :: gap(2)

            is_bridged = .false.
            if ((mistake%kind == 's' .or. mistake%kind == 'm') .and. .not. is_syntax .and. count > 0) then
                ! the statement that was left out began a construct
                if (gaps(1, count) /= gap_statement .and. gaps(1, count) /= gap_declaration) return
                gaps(1, count) = gap_values
                is_bridged = .true.
                return
            end if
            if (any(gaps(2, 1:count) == mistake%statement .and. gaps(1, 1:count) == gap_values)) return
            gap = gap_after(mistake, input)
            if (any(gaps(1, 1:count) == gap(1) .and. gaps(2, 1:count) == gap(2))) return
            if (mistake%kind == 's' .and. mistake%place >= len(input)) then      ! an end is missing
                if (.not. is_broken) messages = [messages, mistake%message]
                return
            end if
            ! a statement at a wrong place can miss what was left out before
            if (mistake%kind == 'm') misplaced = misplaced + 1
            if (.not. ((mistake%kind == 'm' .and. count > 0) .or. (mistake%kind == 'e' .and. is_broken))) &
                messages = [messages, mistake%message]
            if (mistake%kind == 's' .or. mistake%kind == 'm') is_broken = .true.
            if (misplaced == misplaced_limit) return
            count = count + 1
            gaps(:, count) = gap
            is_bridged = .true.
        end subroutine bridge

    end subroutine find_mistakes

    pure logical function is_twin(input, mistake)
        !! The first statement of a file declares what another file has. They belong to different programs.
        character(len=*), intent(in) :: input
        type(mistake_t), intent(in) :: mistake
        integer :: line, behind

        is_twin = .false.
        if (index(mistake%message%reason, 'declared twice') /= 1) return
        line = mistake%statement
        do
            behind = index(input(:line - 1), newline, back=.true.)
            if (behind == 0) return
            line = index(input(:behind - 1), newline, back=.true.) + 1
            if (input(line:behind) == FILE_START//newline) exit
            if (scan(adjustl(input(line:behind)), '!#'//newline) /= 1) return
        end do
        is_twin = .true.
    end function is_twin

    pure subroutine leave_out_file(input, place)
        !! The one with the place becomes blank, so that all other places stay.
        character(len=:), allocatable, intent(inout) :: input
        integer, intent(in) :: place
        integer :: first, behind, i

        first = index(input(:place), newline//FILE_START//newline, back=.true.) + 1
        behind = index(input(place:), newline//FILE_START//newline)
        behind = merge(place + behind, len(input) + 1, behind > 0)
        do i = first, behind - 1
            if (input(i:i) /= newline) input(i:i) = ' '
        end do
    end subroutine leave_out_file

    pure logical function has_no_file(input)
        !! All are left out. The first line names the language.
        character(len=*), intent(in) :: input

        has_no_file = verify(input(index(input, newline):), ' '//newline) == 0
    end function has_no_file

    pure function gap_after(mistake, input) result(gap)
        !! What the next run leaves out.
        type(mistake_t), intent(in) :: mistake
        character(len=*), intent(in) :: input
        integer :: gap(2)
        character(len=:), allocatable :: text

        select case (mistake%kind)
        case ('n')
            gap = [gap_name, mistake%place]
        case ('c', 'e')
            gap = [gap_checked, mistake%place]
        case ('a')
            gap = [gap_statement, mistake%statement]
        case ('d')
            gap = [gap_declaration, mistake%statement]
        case default
            text = input(mistake%statement:)
            gap = [gap_declaration, mistake%statement]
            if (is_action(to_lower(text(:index(text, newline) - 1)))) gap(1) = gap_statement
        end select
    end function gap_after

    pure logical function is_action(text)
        !! Whether a statement that nobody can read declares no name. In doubt it does.
        character(len=*), intent(in) :: text
        character(len=*), parameter :: words(12) = [character(len=11) :: 'allocate', 'call', 'close', 'deallocate', &
            'do', 'else', 'end', 'if', 'open', 'print', 'read', 'write']
        character(len=:), allocatable :: word
        is_action = .false.
        if (index(text, '::') > 0) return
        word = text(:verify(text//'(', 'abcdefghijklmnopqrstuvwxyz0123456789_') - 1)
        is_action = any(words == word) .or. index(adjustl(text(len(word) + 1:)), '=') == 1
    end function is_action

    subroutine run_front_end(name, options, gaps, mistake, messages, is_right, status)
        !! With a right program `messages` gets what the analysis has found.
        character(len=*), intent(in) :: name
        type(check_options_t), intent(in) :: options
        integer, intent(in) :: gaps(:, :)
        type(mistake_t), intent(out) :: mistake
        type(message_t), allocatable, intent(inout) :: messages(:)
        logical, intent(out) :: is_right
        type(status_t), intent(out) :: status
        type(job_t) :: job
        type(program_result_t) :: result
        character(len=:), allocatable :: error
        type(open_source_t) :: source
        type(message_t), allocatable :: larger(:)
        integer :: i, state, first, known, mistakes

        job%program = options%program
        job%arguments = options%arguments
        call job%arguments%push(name)
        if (options%is_strict) then
            call job%arguments%push('0')
            call job%arguments%push('0')
        end if
        do i = 1, size(gaps, 2)
            call job%arguments%push(str(gaps(1, i)))
            call job%arguments%push(str(gaps(2, i)))
        end do
        call program_run(job, result, status, error=error)
        is_right = status%ok() .and. result%exit_code == 0
        if (.not. status%ok()) return
        first = 1
        known = size(messages)
        mistakes = count(.not. messages%is_advice)
        do while (first <= len(error) .or. .not. is_right)
            call take_mistake(error, first, options%input, source, mistake, state)
            if (state /= 0) status = status_fail(STD_ERR_FORMAT, 'the front end failed: '//error(min(first, len(error) + 1):))
            if (state /= 0 .or. .not. is_right) exit
            mistake%message%is_advice = mistake%kind == 'u'
            if (.not. mistake%message%is_advice) mistakes = mistakes + 1
            if (.not. mistake%message%is_advice .and. mistakes > options%limit) cycle
            if (known == size(messages)) then
                allocate (larger(2*known + 100))
                larger(:known) = messages
                call move_alloc(larger, messages)
            end if
            known = known + 1
            messages(known) = mistake%message
        end do
        if (known < size(messages)) messages = messages(:known)
    end subroutine run_front_end

    subroutine take_mistake(text, first, options, source, mistake, state)
        !! The two lines of the text from `first` on, which moves behind them.
        character(len=*), intent(in) :: text
        integer, intent(inout) :: first
        type(input_options_t), intent(in) :: options
        type(open_source_t), intent(inout) :: source
        type(mistake_t), intent(out) :: mistake
        integer, intent(out) :: state
        integer :: behind, last

        behind = index(text(first:), newline) + first - 1
        state = 1
        if (behind >= first) read (text(first:behind - 1), *, iostat=state) mistake%kind, mistake%statement, mistake%place
        if (state /= 0) return
        last = index(text(behind + 1:), newline) + behind
        if (last == behind) last = len(text) + 1
        call read_message(text(behind + 1:last - 1), options, source, mistake, state)
        first = last + 1
    end subroutine take_mistake

    subroutine read_message(text, options, source, mistake, state)
        !! file:line:column: reason: text of the program
        character(len=*), intent(in) :: text
        type(input_options_t), intent(in) :: options
        type(open_source_t), intent(inout) :: source
        type(mistake_t), intent(inout) :: mistake
        integer, intent(out) :: state
        character(len=:), allocatable :: line, place
        integer :: first, second, colon

        line = text(:index(text//newline, newline) - 1)
        first = index(line, ': ')
        place = line(:max(first - 1, 0))
        colon = index(place, ':', back=.true.)
        state = 1
        if (colon < 2) return
        read (place(colon + 1:), *, iostat=state) mistake%message%column
        if (state /= 0) return
        place = place(:colon - 1)
        colon = index(place, ':', back=.true.)
        state = 1
        if (colon < 2) return
        read (place(colon + 1:), *, iostat=state) mistake%message%line
        mistake%message%file = place(:colon - 1)
        line = line(first + 2:)
        second = index(line, ': ')
        mistake%text = ''
        if (second > 0) mistake%text = line(second + 2:)
        mistake%message%reason = line
        if (second > 0) mistake%message%reason = line(:second - 1)
        mistake%message%rule = ''
        if (line(1:1) == '[') then
            mistake%message%rule = line(2:index(line, ']') - 1)
            mistake%message%reason = mistake%message%reason(index(line, ']') + 2:)
        end if
        if (index(line, 'declared') > 0 .or. index(line, 'component') > 0 .or. index(line, 'no type') > 0 .or. &
            index(line, 'dummy argument') > 0 .or. index(line, 'needs an intent') > 0 .or. &
            mistake%kind == 'v' .or. mistake%kind == 'u') then
            second = verify(to_lower(mistake%text)//' ', 'abcdefghijklmnopqrstuvwxyz0123456789_')
            if (index(to_lower(mistake%text), 'operator(') == 1) second = index(mistake%text, ')') + 1
            if (second > 1) mistake%message%reason = mistake%message%reason//': '//mistake%text(:second - 1)
        end if
        call find_source(options, source, mistake)
    end subroutine read_message

    subroutine find_source(options, source, mistake)
        !! The column is that of the text that the front end has read. Macros and fixed form change it.
        type(input_options_t), intent(in) :: options
        type(open_source_t), intent(inout) :: source
        type(mistake_t), intent(inout) :: mistake
        character(len=:), allocatable :: text
        type(status_t) :: status
        integer :: first, length
        logical :: is_open

        mistake%message%source = ''
        is_open = allocated(source%file)
        if (is_open) is_open = source%file == mistake%message%file
        if (.not. is_open) then
            call read_file(mistake%message%file, options, source%text, status)
            source%file = mistake%message%file
            source%is_there = status%ok()
        end if
        if (.not. source%is_there) return
        if (.not. is_open .or. mistake%message%line < source%line) then
            source%line = 1
            source%first = 1
        end if
        do while (source%line < mistake%message%line)
            source%first = source%first + index(source%text(source%first:), newline)
            source%line = source%line + 1
        end do
        first = source%first
        text = source%text(first:first + index(source%text(first:)//newline, newline) - 2)
        mistake%message%source = text
        length = min(len(mistake%text), 8)
        first = mistake%message%column
        if (first + length - 1 <= len(text)) then
            if (text(first:first + length - 1) == mistake%text(:length)) return
        end if
        mistake%message%column = 0
        if (length > 0) mistake%message%column = index_without_blanks(text, mistake%text(:length))
    end subroutine find_source

    pure integer function index_without_blanks(text, part) result(first)
        !! Fixed form can have blanks anywhere, and the front end reads it without them.
        character(len=*), intent(in) :: text, part
        integer :: at, k

        do first = 1, len(text)
            if (text(first:first) == ' ') cycle
            at = first
            do k = 1, len(part)
                if (part(k:k) == ' ') cycle
                at = at + verify(text(at:)//'!', ' ') - 1
                if (at > len(text)) exit
                if (text(at:at) /= part(k:k)) exit
                at = at + 1
            end do
            if (k > len(part)) return
        end do
        first = 0
    end function index_without_blanks

    subroutine sort_messages(files, messages)
        !! In the order of the files, then by line and column. Equal ones keep their order.
        type(string_list_t), intent(in) :: files
        type(message_t), allocatable, intent(inout) :: messages(:)
        integer, allocatable :: place(:, :), order(:), merged(:)
        integer :: width, first, middle, last, i, k, m

        allocate (place(3, size(messages)), order(size(messages)), merged(size(messages)))
        do i = 1, size(messages)
            order(i) = i
            place(:, i) = [files%n + 1, messages(i)%line, messages(i)%column]
            if (i > 1) then
                if (messages(i)%file == messages(i - 1)%file) then
                    place(1, i) = place(1, i - 1)
                    cycle
                end if
            end if
            do k = 1, files%n
                if (files%items(k)%s == messages(i)%file) exit
            end do
            place(1, i) = k
        end do
        width = 1
        do while (width < size(order))
            do first = 1, size(order), 2*width
                middle = min(first + width, size(order) + 1)
                last = min(first + 2*width, size(order) + 1)
                i = first
                k = middle
                do m = first, last - 1
                    if (k == last) then
                        merged(m) = order(i)
                        i = i + 1
                    else if (i == middle) then
                        merged(m) = order(k)
                        k = k + 1
                    else if (is_before(place(:, order(k)), place(:, order(i)))) then
                        merged(m) = order(k)
                        k = k + 1
                    else
                        merged(m) = order(i)
                        i = i + 1
                    end if
                end do
            end do
            order = merged
            width = 2*width
        end do
        messages = messages(order)
    end subroutine sort_messages

    pure logical function is_before(a, b)
        integer, intent(in) :: a(3), b(3)
        integer :: i

        is_before = .false.
        do i = 1, 3
            if (a(i) == b(i)) cycle
            is_before = a(i) < b(i)
            return
        end do
    end function is_before

    function message_text(message) result(text)
        type(message_t), intent(in) :: message
        character(len=:), allocatable :: text
        character(len=:), allocatable :: number, blanks
        integer :: i

        text = message%file//':'//str(message%line)
        if (message%column > 0) text = text//':'//str(message%column)
        text = text//trim(merge(': advice:', ': error: ', message%is_advice))//' '//message%reason
        if (message%is_advice) text = text//' ['//message%rule//']'
        text = text//newline
        if (len(message%source) == 0) return
        number = str(message%line)
        text = text//'  '//number//' | '//message%source//newline
        if (message%column == 0) return
        blanks = message%source(:message%column - 1)
        do i = 1, len(blanks)
            if (blanks(i:i) /= achar(9)) blanks(i:i) = ' '
        end do
        text = text//'  '//repeat(' ', len(number))//' | '//blanks//'^'//newline
    end function message_text

end module fortcheck
