module fortcheck_input
    !! Makes one text of several files: modules in front of their users, included
    !! files in their places. A line `# NUMBER "FILE"` says where the next line
    !! comes from.
    use buffers, only: buffer, open_buffer, put_text
    use fixed_form, only: make_free_form
    use fortran_tokens, only: k_end, k_name, k_symbol, read_tokens, spelling, statement, &
        statements, symbol_code, token, tokens
    use fortstd_program, only: job_t, program_result_t, program_run
    use fortstd_status, only: status_t
    use fortstd_string, only: builder_t, ends_with, replace_all, str, string_list_t, to_lower
    use fortstd_system, only: file_exists, file_read_all
    use names, only: enter_text, open_names
    implicit none
    private
    public :: input_options_t, is_fixed_form, join_files, read_file, FILE_START, LEFT_OUT

    character(len=3), parameter :: FILE_START = '!##'
    character(len=3), parameter :: LEFT_OUT = '!# '     !! in front of lines whose text depends on macros

    type :: input_options_t
        character(len=:), allocatable :: language       !! such as 2018 or gnu. 2023 if not given
        character(len=:), allocatable :: preprocessor   !! gfortran if not given
        type(string_list_t) :: folders                  !! of included files
        type(string_list_t) :: macros                   !! NAME or NAME=VALUE
        character(len=:), allocatable :: open_file      !! in an editor,
        character(len=:), allocatable :: open_text      !! which has this text instead of the one on disk
    end type input_options_t

    type :: source_t
        character(len=:), allocatable :: text
        integer, allocatable :: gives(:), needs(:)      !! names of modules
        logical :: is_done = .false.
    end type source_t

    integer, parameter :: include_depth = 20
    character(len=1), parameter :: newline = achar(10)
    integer :: w_include, w_module, w_procedure, w_submodule, w_use

contains

    subroutine join_files(files, options, is_alone, input, missing, unread, twins, status)
        !! `missing`: the modules that are used and in none of the files, without those of the language.
        !! `unread`: files that the preprocessor rejects, with the reason.
        !! `twins`: files that are left out because one in front of them has a module with the same name. They belong
        !! to another program.
        type(string_list_t), intent(in) :: files
        type(input_options_t), intent(in) :: options
        logical, intent(in) :: is_alone                 !! only the first file and what it needs
        character(len=:), allocatable, intent(out) :: input
        type(string_list_t), intent(out) :: missing, unread, twins
        type(status_t), intent(out) :: status
        type(source_t), allocatable :: source(:)
        character(len=:), allocatable :: error
        type(builder_t) :: whole
        character(len=:), allocatable :: language
        integer :: i

        input = ''
        call enter_words()
        allocate (source(files%n))
        do i = 1, files%n
            call read_source(files%items(i)%s, options, source(i)%text, error, status)
            if (.not. status%ok()) return
            if (len(error) > 0) call unread%push(files%items(i)%s//': '//error)
            call find_modules(source(i))
            call leave_out_twin(source(:i), files, twins)
        end do
        language = '2023'
        if (allocated(options%language)) language = options%language
        call whole%add('!$fo language('//language//')'//newline)
        do i = 1, merge(1, files%n, is_alone)
            call add_source(source, i, files, whole)
        end do
        input = whole%str()
        call find_missing(source, missing)
    end subroutine join_files

    subroutine leave_out_twin(source, files, twins)
        !! Looks at the last source.
        type(source_t), intent(inout) :: source(:)
        type(string_list_t), intent(in) :: files
        type(string_list_t), intent(inout) :: twins
        integer :: i, k, last

        last = size(source)
        do i = 1, last - 1
            do k = 1, size(source(last)%gives)
                if (all(source(i)%gives /= source(last)%gives(k))) cycle
                call twins%push(files%items(last)%s)
                source(last) = source_t(text='', gives=[integer ::], needs=[integer ::])
                return
            end do
        end do
    end subroutine leave_out_twin

    subroutine find_missing(source, missing)
        type(source_t), intent(in) :: source(:)
        type(string_list_t), intent(inout) :: missing
        character(len=*), parameter :: known(9) = [character(len=15) :: 'iso_fortran_env', 'iso_c_binding', &
            'ieee_arithmetic', 'ieee_exceptions', 'ieee_features', 'omp_lib', 'omp_lib_kinds', 'openacc', 'openacc_kinds']
        character(len=:), allocatable :: name
        integer :: i, k, other
        logical :: is_there

        do i = 1, size(source)
            do k = 1, size(source(i)%needs)
                is_there = .false.
                do other = 1, size(source)
                    if (any(source(other)%gives == source(i)%needs(k))) is_there = .true.
                end do
                name = spelled(source(i)%needs(k))
                if (.not. is_there .and. all(known /= name) .and. .not. missing%has(name)) call missing%push(name)
            end do
        end do
    end subroutine find_missing

    subroutine enter_words()
        call open_names(spelling)
        call enter_text(spelling, 'include', w_include)
        call enter_text(spelling, 'module', w_module)
        call enter_text(spelling, 'procedure', w_procedure)
        call enter_text(spelling, 'submodule', w_submodule)
        call enter_text(spelling, 'use', w_use)
    end subroutine enter_words

    recursive subroutine add_source(source, i, files, whole)
        !! In front of it what it needs. A circle of modules is a mistake that the front end finds.
        type(source_t), intent(inout) :: source(:)
        integer, intent(in) :: i
        type(string_list_t), intent(in) :: files
        type(builder_t), intent(inout) :: whole
        integer :: k, other

        if (source(i)%is_done) return
        source(i)%is_done = .true.
        do k = 1, size(source(i)%needs)
            if (any(source(i)%gives == source(i)%needs(k))) cycle
            do other = 1, size(source)
                if (any(source(other)%gives == source(i)%needs(k))) then
                    call add_source(source, other, files, whole)
                    exit
                end if
            end do
        end do
        call whole%add(FILE_START//newline//'# 1 "'//files%items(i)%s//'"'//newline)
        call whole%add(source(i)%text)
    end subroutine add_source

    ! ------ One file

    subroutine read_source(name, options, text, error, status)
        character(len=*), intent(in) :: name
        type(input_options_t), intent(in) :: options
        character(len=:), allocatable, intent(out) :: text, error       !! error: of the preprocessor
        type(status_t), intent(out) :: status
        type(buffer) :: free
        character(len=:), allocatable :: conditional

        conditional = ''
        error = ''
        call read_file(name, options, text, status)
        if (.not. status%ok()) return
        if (ends_with(name, '.F90') .or. has_directive(text)) then
            conditional = conditional_lines(text)
            call preprocess(name, options, text, error, status)
            if (.not. status%ok()) return
            conditional = conditional//conditional_lines_of_others(name, text)
        end if
        if (is_fixed_form(name, text)) then
            call to_buffer(with_end(text), free)
            call make_free_form(free)
            text = to_text(free)
        end if
        text = replace_includes(name, options, text, 1)
        if (len(conditional) > 0) text = conditional//'# 1 "'//name//'"'//newline//text
    end subroutine read_source

    subroutine read_file(name, options, text, status)
        character(len=*), intent(in) :: name
        type(input_options_t), intent(in) :: options
        character(len=:), allocatable, intent(out) :: text
        type(status_t), intent(out) :: status

        if (is_open(name, options)) then
            text = options%open_text
        else
            call file_read_all(name, text, status)
        end if
    end subroutine read_file

    pure logical function is_open(name, options)
        character(len=*), intent(in) :: name
        type(input_options_t), intent(in) :: options
        is_open = .false.
        if (allocated(options%open_file) .and. allocated(options%open_text)) is_open = name == options%open_file
    end function is_open

    pure logical function is_fixed_form(name, text)
        !! The ending of the name decides, as for the compilers. A project can
        !! declare free form for such files too, which a letter in front of
        !! column 6 shows, except where it may start a comment.
        character(len=*), intent(in) :: name, text
        character(len=*), parameter :: letters = 'abefghijklmnopqrstuvwxyzABEFGHIJKLMNOPQRSTUVWXYZ'
        character(len=:), allocatable :: ending
        integer :: start, finish

        ending = to_lower(trim(name(index(name, '.', back=.true.) + 1:)))
        is_fixed_form = ending == 'f' .or. ending == 'for' .or. ending == 'ftn' .or. ending == 'f77'
        start = 1
        do while (is_fixed_form .and. start <= len(text))
            finish = index(text(start:), newline)
            finish = merge(start + finish - 2, len(text), finish > 0)
            is_fixed_form = .not. starts_early(text(start:finish))
            start = finish + 2
        end do

    contains

        pure logical function starts_early(line)
            character(len=*), intent(in) :: line
            integer :: first
            first = verify(line, ' ')
            starts_early = .false.
            if (first > 0 .and. first < 6) starts_early = index(letters, line(first:first)) > 0
            if (first > 1 .and. first < 6) starts_early = starts_early .or. scan(line(first:first), 'cCdD') > 0
        end function starts_early

    end function is_fixed_form

    pure logical function has_directive(text)
        character(len=*), intent(in) :: text
        has_directive = index(newline//text, newline//'#') > 0
    end function has_directive

    pure function conditional_lines(text) result(lines)
        !! As comments, for rules that must not say that something is never used.
        character(len=*), intent(in) :: text
        character(len=:), allocatable :: lines
        character(len=:), allocatable :: line
        integer :: first, behind, depth

        lines = ''
        depth = 0
        first = 1
        do while (first <= len(text))
            behind = first + index(text(first:)//newline, newline)
            line = trim(adjustl(text(first:min(behind - 2, len(text)))))
            first = behind
            if (index(line, '#') == 1) then
                line = adjustl(line(2:))
                if (index(line, 'if') == 1) depth = depth + 1
                if (index(line, 'endif') == 1) depth = depth - 1
                if (index(line, 'define') == 1) lines = lines//LEFT_OUT//line//newline
            else if (depth > 0 .and. index(to_lower(line), 'use ') /= 1 .and. index(to_lower(line), 'use,') /= 1) then
                lines = lines//LEFT_OUT//line//newline
            end if
        end do
    end function conditional_lines

    function conditional_lines_of_others(name, text) result(lines)
        !! Of the files that `#include` names. The preprocessor writes each name behind `# 1`.
        character(len=*), intent(in) :: name, text      !! text: from the preprocessor
        character(len=:), allocatable :: lines
        character(len=*), parameter :: start = newline//'# 1 "'
        character(len=:), allocatable :: file, content
        type(string_list_t) :: seen
        type(status_t) :: status
        integer :: at, found

        lines = ''
        call seen%push(name)
        at = 1
        do
            found = index(text(at:), start)
            if (found == 0) exit
            at = at + found + len(start) - 1
            file = text(at:at + index(text(at:), '"') - 2)
            if (index(file, '<') == 1 .or. seen%has(file)) cycle
            call seen%push(file)
            call file_read_all(file, content, status)
            if (status%ok()) lines = lines//conditional_lines(content)
        end do
    end function conditional_lines_of_others

    subroutine preprocess(name, options, text, error, status)
        character(len=*), intent(in) :: name
        type(input_options_t), intent(in) :: options
        character(len=:), allocatable, intent(inout) :: text
        character(len=:), allocatable, intent(out) :: error
        type(status_t), intent(out) :: status
        type(job_t) :: job
        type(program_result_t) :: result
        character(len=:), allocatable :: input, output
        integer :: at, i

        job%program = 'gfortran'
        if (allocated(options%preprocessor)) job%program = options%preprocessor
        call job%arguments%push('-cpp')
        call job%arguments%push('-E')
        do i = 1, options%macros%n
            call job%arguments%push('-D'//options%macros%items(i)%s)
        end do
        do i = 1, options%folders%n
            call job%arguments%push('-I'//options%folders%items(i)%s)
        end do
        input = ''
        if (is_open(name, options)) then
            input = text
            call job%arguments%push('-I'//name(:scan(name, '/\', back=.true.))//'.')
            call job%arguments%push('-x')
            call job%arguments%push(trim(merge('f77-cpp-input', 'f95-cpp-input', is_fixed_form(name, text))))
            call job%arguments%push('-')
        else
            call job%arguments%push(name)
        end if
        call program_run(job, result, status, input=input, output=output, error=error)
        text = replace_all(output, '"<stdin>"', '"'//name//'"')
        if (.not. status%ok()) return
        if (result%exit_code == 0) then
            error = ''
            return
        end if
        text = ''
        at = index(error, 'Error: ')
        if (at > 0) error = error(at + 7:)
        error = error(:index(error//newline, newline) - 1)
        if (error == '') error = 'the preprocessor failed'
    end subroutine preprocess

    recursive function replace_includes(name, options, text, depth) result(whole)
        !! A line whose file is not found stays. The front end then leaves open what it declares.
        character(len=*), intent(in) :: name, text
        type(input_options_t), intent(in) :: options
        integer, intent(in) :: depth
        character(len=:), allocatable :: whole
        character(len=:), allocatable :: line, file, included
        type(builder_t) :: result
        type(status_t) :: status
        integer :: first, behind, number

        whole = text
        if (depth > include_depth .or. index(to_lower(text), 'include') == 0) return
        first = 1
        number = 0
        do while (first <= len(text))
            behind = index(text(first:), newline)
            if (behind == 0) behind = len(text) - first + 2
            behind = first + behind - 1
            line = text(first:behind - 1)
            first = behind + 1
            number = number + 1
            file = ''
            if (index(adjustl(to_lower(line)), 'include') == 1) file = included_file(name, options, line)
            if (len(file) > 0) then
                call file_read_all(file, included, status)
                if (status%ok()) then
                    call result%add('# 1 "'//file//'"'//newline)
                    call result%add(replace_includes(file, options, with_end(included), depth + 1))
                    call result%add('# '//str(number + 1)//' "'//name//'"'//newline)
                    cycle
                end if
            end if
            call result%add(line//newline)
        end do
        whole = result%str()
    end function replace_includes

    function included_file(name, options, line) result(file)
        !! Beside the file with the line, then in the folders of the options. Empty if not found.
        character(len=*), intent(in) :: name, line
        type(input_options_t), intent(in) :: options
        character(len=:), allocatable :: file
        character(len=:), allocatable :: wanted
        integer :: first, last, i

        file = ''
        first = scan(line, '''"')
        if (first == 0) return
        last = index(line(first + 1:), line(first:first))
        if (last < 2) return
        wanted = line(first + 1:first + last - 1)
        file = name(:scan(name, '/\', back=.true.))//wanted
        if (file_exists(file)) return
        do i = 1, options%folders%n
            file = options%folders%items(i)%s//'/'//wanted
            if (file_exists(file)) return
        end do
        file = ''
    end function included_file

    pure function with_end(text) result(whole)
        character(len=*), intent(in) :: text
        character(len=:), allocatable :: whole
        whole = text
        if (len(text) == 0) return
        if (text(len(text):) /= newline) whole = text//newline
    end function with_end

    ! ------ Modules

    subroutine find_modules(source)
        type(source_t), intent(inout) :: source
        type(buffer) :: text
        integer :: i, first, name, parent

        source%text = with_end(source%text)
        allocate (source%gives(0), source%needs(0))
        call to_buffer(source%text//newline, text)
        call read_tokens(text)
        do i = 1, statements
            first = statement(i)%first
            if (first + 2 > tokens .or. token(first)%kind /= k_name) cycle
            if (token(first)%value == w_module .and. token(first + 1)%kind == k_name .and. token(first + 2)%kind == k_end) then
                if (token(first + 1)%value /= w_procedure) source%gives = [source%gives, token(first + 1)%value]
            else if (token(first)%value == w_use) then
                name = first + 1
                if (is_symbol(name, ',')) name = name + 2               ! use, intrinsic ::
                if (is_symbol(name, ':')) name = name + 1
                if (token(name)%kind == k_name) source%needs = [source%needs, token(name)%value]
            else if (token(first)%value == w_submodule .and. is_symbol(first + 1, '(')) then
                parent = token(first + 2)%value
                source%needs = [source%needs, parent]
                name = first + 3
                if (is_symbol(name, ':')) then
                    source%needs = [source%needs, name_of_submodule(parent, token(name + 1)%value)]
                    name = name + 2
                end if
                source%gives = [source%gives, name_of_submodule(parent, token(name + 1)%value)]
            end if
        end do
    end subroutine find_modules

    logical function is_symbol(t, sign)
        integer, intent(in) :: t
        character(len=1), intent(in) :: sign
        is_symbol = token(t)%kind == k_symbol .and. &
            (token(t)%value == symbol_code(sign, ' ') .or. token(t)%value == symbol_code(sign, sign))
    end function is_symbol

    integer function name_of_submodule(parent, name) result(n)
        integer, intent(in) :: parent, name
        call enter_text(spelling, 'submodule '//spelled(parent)//' '//spelled(name), n)
    end function name_of_submodule

    function spelled(name) result(text)
        integer, intent(in) :: name
        character(len=:), allocatable :: text
        integer :: i, first
        first = spelling%first(name)
        allocate (character(len=spelling%first(name + 1) - first) :: text)
        do i = 1, len(text)
            text(i:i) = spelling%text%c(first + i - 1)
        end do
    end function spelled

    ! ------ Texts

    subroutine to_buffer(text, b)
        character(len=*), intent(in) :: text
        type(buffer), intent(inout) :: b
        call open_buffer(b, len(text) + 10)
        call put_text(b, text)
    end subroutine to_buffer

    function to_text(b) result(text)
        type(buffer), intent(in) :: b
        character(len=:), allocatable :: text
        integer :: i
        allocate (character(len=b%length) :: text)
        do i = 1, b%length
            text(i:i) = b%c(i)
        end do
    end function to_text

end module fortcheck_input
