program test_fortcheck
    !! Runs the cases of cases.txt. This program is also the one that `check_files` starts.
    use fortcheck, only: check_files, check_options_t, message_t
    use fortcheck_worker, only: run_worker
    use fortstd_program, only: program_arguments
    use fortstd_status, only: status_t
    use fortstd_string, only: starts_with, str, string_list_t
    use fortstd_system, only: file_write_all, folder_create_temporary, folder_remove_tree, program_own
    implicit none
    type(string_list_t) :: arguments, files, expected, unread
    type(status_t) :: status
    character(len=:), allocatable :: folder, title, name, text
    character(len=300) :: line
    integer :: unit, end_of_file, cases, failures
    logical :: can_have_more, are_tests, is_strict

    call program_arguments(arguments)
    if (arguments%n > 1) then
        if (arguments%items(1)%s == '--worker') call run_worker(2)
    end if
    call folder_create_temporary('fortcheck-test-', folder, status)
    if (.not. status%ok()) error stop 'no temporary folder'
    cases = 0
    failures = 0
    title = ''
    name = ''
    open (newunit=unit, file='test/cases.txt', status='old', action='read')
    do
        read (unit, '(a)', iostat=end_of_file) line
        if (end_of_file /= 0) exit
        if (starts_with(line, '--- ')) then
            call run_case()
            title = trim(line(5:))
            files = string_list_t()
            expected = string_list_t()
            can_have_more = .false.
            are_tests = .false.
            is_strict = .false.
        else if (starts_with(line, '+++ ')) then
            call finish_file()
            name = folder//'/'//trim(line(5:))
            text = ''
        else if (starts_with(line, '=> ')) then
            call expected%push(trim(line(4:)))
        else if (line == '... more') then
            can_have_more = .true.
        else if (line == '... tests') then
            are_tests = .true.
        else if (line == '... strict') then
            is_strict = .true.
        else if (title /= '') then
            text = text//trim(line)//achar(10)
        end if
    end do
    call run_case()
    call test_missing()
    call test_open_file()
    call test_unread_file()
    call folder_remove_tree(folder, status)
    if (failures > 0) error stop 1
    print '(i0,a)', cases, ' cases'

contains

    subroutine finish_file()
        if (name == '') return
        call file_write_all(name, text, status)
        if (.not. status%ok()) error stop 'cannot write'
        if (index(name, '.inc') == 0) call files%push(name)
        name = ''
    end subroutine finish_file

    subroutine check(messages, missing, is_complete)
        type(message_t), allocatable, intent(out) :: messages(:)
        type(string_list_t), intent(out) :: missing
        logical, intent(out) :: is_complete
        type(check_options_t) :: options
        call program_own(options%program, status)
        call options%arguments%push('--worker')
        options%are_tests = are_tests
        options%is_strict = is_strict
        if (are_tests) options%input%language = 'gnu'    ! knows exit and abort
        call check_files(files, options, messages, missing, unread, is_complete, status)
        if (.not. status%ok()) error stop 'the check failed'
    end subroutine check

    subroutine run_case()
        type(message_t), allocatable :: messages(:)
        type(string_list_t) :: missing
        character(len=:), allocatable :: found
        logical :: is_complete, is_right
        integer :: i

        if (title == '') return
        call finish_file()
        call check(messages, missing, is_complete)
        cases = cases + 1
        is_right = size(messages) == expected%n .and. (is_complete .neqv. can_have_more)
        do i = 1, size(messages)
            found = messages(i)%file(len(folder) + 2:)//':'//str(messages(i)%line)//':'//str(messages(i)%column)//': '// &
                messages(i)%reason
            if (.not. expected%has(found)) then
                print '(4a)', title, ': not expected: ', found
                is_right = .false.
            end if
        end do
        if (is_right) return
        failures = failures + 1
        print '(2a,i0,a,i0,a,l1)', title, ': ', size(messages), ' messages, ', expected%n, ' expected, complete: ', is_complete
    end subroutine run_case

    subroutine test_missing()
        type(message_t), allocatable :: messages(:)
        type(string_list_t) :: missing
        logical :: is_complete

        files = string_list_t()
        name = folder//'/missing.f90'
        text = 'program p'//achar(10)//'use not_here'//achar(10)//'use iso_fortran_env'//achar(10)// &
            'implicit none'//achar(10)//'call x(y)'//achar(10)//'end program p'//achar(10)
        call finish_file()
        call check(messages, missing, is_complete)
        if (missing%n == 1 .and. missing%has('not_here') .and. size(messages) == 0 .and. is_complete) return
        failures = failures + 1
        print '(a)', 'the missing module is not named'
    end subroutine test_missing

    subroutine test_unread_file()
        !! A missing file for the preprocessor does not keep the others from being checked, nor a second module of the same name.
        type(message_t), allocatable :: messages(:)
        type(string_list_t) :: missing
        logical :: is_complete
        integer :: i

        files = string_list_t()
        name = folder//'/unread.F90'
        text = 'module unread'//achar(10)//'#include "not_here.h"'//achar(10)//'end module unread'//achar(10)
        call finish_file()
        name = folder//'/reads.f90'
        text = 'program p'//achar(10)//'use unread, only: x'//achar(10)//'implicit none'//achar(10)// &
            'y = x'//achar(10)//'end program p'//achar(10)
        call finish_file()
        do i = 1, 2
            name = folder//'/twin'//str(i)//'.f90'
            text = 'module twin'//achar(10)//'integer :: a = .true.'//achar(10)//'end module twin'//achar(10)
            call finish_file()
        end do
        call check(messages, missing, is_complete)
        if (unread%n == 1 .and. size(messages) == 3) then
            if (index(unread%items(1)%s, 'unread.F90: not_here.h') > 0 .and. messages(1)%line == 4 .and. &
                index(messages(2)%file, 'twin1.f90') > 0 .and. index(messages(3)%file, 'twin2.f90') > 0) return
        end if
        failures = failures + 1
        print '(a)', 'files that are left out'
        do i = 1, unread%n
            print '(a)', unread%items(i)%s
        end do
    end subroutine test_unread_file

    subroutine test_open_file()
        !! The text of an editor counts, not the one on disk, with macros and fixed form too.
        character(len=*), parameter :: names(2) = [character(len=5) :: 'e.F90', 'e.F']
        character(len=1), parameter :: newline = achar(10)
        type(check_options_t) :: options
        type(message_t), allocatable :: messages(:)
        type(string_list_t) :: missing
        logical :: is_complete
        integer :: i

        do i = 1, size(names)
            files = string_list_t()
            call files%push(folder//'/'//trim(names(i)))
            call file_write_all(files%items(1)%s, 'not Fortran', status)
            call program_own(options%program, status)
            options%arguments = string_list_t()
            call options%arguments%push('--worker')
            options%input%open_file = files%items(1)%s
            options%input%open_text = '      SUBROUTINE S(X)'//newline//'#define KIND_OF_X INTEGER'//newline// &
                '      KIND_OF_X, INTENT(IN) :: X'//newline//'      X = 1'//newline//'      END'
            call check_files(files, options, messages, missing, unread, is_complete, status)
            if (status%ok() .and. size(messages) == 1) then
                if (messages(1)%line == 4 .and. messages(1)%column == 7 .and. messages(1)%file == files%items(1)%s .and. &
                    messages(1)%source == '      X = 1') cycle
            end if
            failures = failures + 1
            print '(2a)', 'text of an editor: ', trim(names(i))
            if (.not. status%ok()) print '(a)', status%message
        end do
    end subroutine test_open_file

end program test_fortcheck
