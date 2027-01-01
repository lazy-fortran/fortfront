module test_tools
    !! What the tests of a compiler need: running programs, reading files and working on many items at the same time.
    !!
    !! What threads call returns a text of unknown length from a subroutine, since gfortran keeps the length of such a function
    !! result in one place for all threads (GCC bug 113797).
    use iso_c_binding, only: c_ptr, c_null_ptr
    use iso_fortran_env, only: int64, error_unit
    use fortstd_parallel, only: parallel_do, lock_t, lock_take, lock_give
    use fortstd_program, only: job_t, program_result_t, program_run, program_arguments
    use fortstd_status, only: status_t, STD_ERR_BUSY
    use fortstd_string, only: string_list_t, split, ends_with
    use fortstd_system, only: file_read_all, file_write_all, file_exists, folder_create, folder_create_temporary, folder_exists, &
        folder_list, folder_open, folder_close, folder_remove_tree, name_resolve, program_find, system_cores, time_sleep, KIND_FOLDER
    implicit none
    private
    public :: begin, finish, fail, argument_path, argument_count, build_programs, read_file, read_blocks, write_file, make_folder, files_in, run
    public :: for_all, number, check_compilers

    type, public :: run_t
        integer :: status = 0            ! 124 if it takes too long
        character(len=:), allocatable :: output, error
    end type run_t

    type, public :: block_t              ! of a file: the text behind `--- TITLE`
        character(len=:), allocatable :: title, text
    end type block_t

    abstract interface
        subroutine work_on(item)
            integer, intent(in) :: item
        end subroutine work_on
    end interface

    character(len=:), allocatable, public, protected :: work     ! folder that `finish` and `fail` remove
    type(lock_t) :: failing, taking
    integer :: next_item, last_item
    procedure(work_on), pointer :: current => null()
    type(string_list_t) :: sources, commands     ! of `check_compilers`
    character(len=:), allocatable :: source_folder

contains

    subroutine begin()
        type(status_t) :: status
        call folder_create_temporary('test-', work, status)
        call expect(status)
    end subroutine begin

    subroutine finish(message)
        character(*), intent(in) :: message
        type(status_t) :: status
        call folder_remove_tree(work, status)
        print '(a)', message
    end subroutine finish

    subroutine fail(message)
        !! Ends the test. Of several threads the first one tells its message.
        character(*), intent(in) :: message
        type(status_t) :: status
        call lock_take(failing)
        write (error_unit, '(2a)') 'FAIL: ', message
        flush (error_unit)
        if (allocated(work)) call folder_remove_tree(work, status)
        stop 1, quiet=.true.
    end subroutine fail

    subroutine expect(status)
        type(status_t), intent(in) :: status
        if (.not. status%ok()) call fail(status%message)
    end subroutine expect

    pure integer function digits_of(n) result(count)
        integer, intent(in) :: n
        character(len=12) :: digits
        write (digits, '(i0)') n
        count = len_trim(digits)
    end function digits_of

    pure function number(n) result(text)
        integer, intent(in) :: n
        character(len=digits_of(n)) :: text
        write (text, '(i0)') n
    end function number

    ! files

    function argument_path(k) result(path)
        !! Argument `k` of this program, which names a file or folder, from the root.
        integer, intent(in) :: k
        character(len=:), allocatable :: path
        type(string_list_t) :: arguments
        type(status_t) :: status
        call program_arguments(arguments)
        if (k > arguments%n) call fail('argument ' // number(k) // ' is missing')
        call name_resolve(arguments%get(k), path, status)
        call expect(status)
    end function argument_path

    subroutine build_programs(tests, build, chain)
        !! Builds what the tests compare, and gives the folders: test files, programs of app/ and the programs of fortseed that run them.
        !! Other computers than Linux on x86-64 cannot run what F1 writes.
        character(len=:), allocatable, intent(out) :: tests, build, chain
        type(status_t) :: status
        integer :: ended
        call execute_command_line('test "$(uname -s -m)" = "Linux x86_64"', exitstat=ended)
        if (ended /= 0) then
            print '(a)', 'NOT run, needs Linux on x86-64'
            stop 77, quiet=.true.
        end if
        call execute_command_line('sh test/build_programs.sh', exitstat=ended)
        if (ended /= 0) call fail('test/build_programs.sh ended with status ' // number(ended))
        call name_resolve('test', tests, status)
        call expect(status)
        call name_resolve('build/front_end', build, status)
        call expect(status)
        chain = build // '/chain'
    end subroutine build_programs

    integer function argument_count()
        type(string_list_t) :: arguments
        call program_arguments(arguments)
        argument_count = arguments%n
    end function argument_count

    recursive subroutine read_file(name, text)
        character(*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: text
        type(status_t) :: status
        call file_read_all(name, text, status)
        call expect(status)
    end subroutine read_file

    subroutine read_blocks(name, blocks)
        !! The parts of a file, each behind a line that begins with `--- `, without the line end in front of the next one.
        character(*), intent(in) :: name
        type(block_t), allocatable, intent(out) :: blocks(:)
        character(*), parameter :: LINE_END = new_line('a')
        type(string_list_t) :: parts
        character(len=:), allocatable :: text
        integer :: i, at
        call read_file(name, text)
        parts = split(LINE_END // text, LINE_END // '--- ')
        allocate (blocks(parts%n - 1))
        do i = 1, size(blocks)
            associate (part => parts%items(i + 1)%s)
                at = index(part, LINE_END)
                blocks(i)%title = part(:at - 1)
                blocks(i)%text = part(at + 1:)
            end associate
        end do
    end subroutine read_blocks

    recursive subroutine write_file(name, text, is_program)
        character(*), intent(in) :: name, text
        logical, intent(in), optional :: is_program
        type(status_t) :: status
        integer :: permissions
        permissions = int(o'644')
        if (present(is_program)) permissions = merge(int(o'755'), permissions, is_program)
        call file_write_all(name, text, status, permissions=permissions)
        call expect(status)
    end subroutine write_file

    recursive subroutine make_folder(name)
        character(*), intent(in) :: name
        type(status_t) :: status
        call folder_create(name, status, parents=.true.)
        call expect(status)
    end subroutine make_folder

    recursive subroutine files_in(folder, ending, names, with_folders)
        !! The files whose name has this ending, in the order of their names. With `with_folders` also those in the folders of the
        !! folder, but not behind links. The names begin behind that of the folder.
        character(*), intent(in) :: folder, ending
        type(string_list_t), intent(out) :: names
        logical, intent(in), optional :: with_folders
        type(string_list_t) :: entries, inner
        integer, allocatable :: kinds(:)
        type(status_t) :: status
        logical :: is_deep
        integer :: i, k
        is_deep = .false.
        if (present(with_folders)) is_deep = with_folders
        call folder_list(folder, entries, kinds, status)
        call expect(status)
        do i = 1, entries%n
            if (kinds(i) == KIND_FOLDER) then
                if (.not. is_deep) cycle
                call files_in(folder // '/' // entries%items(i)%s, ending, inner, is_deep)
                do k = 1, inner%n
                    call names%push(entries%items(i)%s // '/' // inner%items(k)%s)
                end do
            else if (ends_with(entries%items(i)%s, ending)) then
                call names%push(entries%items(i)%s)
            end if
        end do
        call names%sort()
    end subroutine files_in

    ! programs

    logical function has_program(name)
        character(*), intent(in) :: name
        character(len=:), allocatable :: path
        type(status_t) :: status
        call program_find(name, path, status)
        has_program = status%ok()
    end function has_program

    recursive function run(command, input, folder, seconds) result(done)
        !! `command` is a program and its arguments, with a blank between them. Without `input` the program has nothing to read.
        character(*), intent(in) :: command
        character(*), intent(in), optional :: input, folder
        integer, intent(in), optional :: seconds
        type(run_t) :: done
        type(string_list_t) :: words
        type(job_t) :: job
        type(program_result_t) :: result
        type(status_t) :: status, closing
        character(len=:), allocatable :: text
        integer(int64) :: limit
        integer :: i, attempt
        text = ''
        if (present(input)) text = input
        words = split(command, ' ')
        job%program = words%items(1)%s
        do i = 2, words%n
            if (len(words%items(i)%s) > 0) call job%arguments%push(words%items(i)%s)
        end do
        if (present(folder)) then
            call folder_open(job%folder, folder, status)
            call expect(status)
        end if
        limit = 60
        if (present(seconds)) limit = seconds
        do attempt = 1, 100
            call program_run(job, result, status, input=text, output=done%output, error=done%error, limit=limit * 1000000000_int64)
            ! another thread that starts a program at this moment may still have the new file open for writing
            if (status%code /= STD_ERR_BUSY) exit
            call time_sleep(10000000_int64)
        end do
        if (present(folder)) call folder_close(job%folder, closing)
        call expect(status)
        done%status = merge(124, result%exit_code, result%timed_out)
    end function run

    ! many items

    subroutine for_all(n, work_on_item)
        !! Calls a module procedure for 1 to `n`, on all cores. A core that is ready takes the next item.
        integer, intent(in) :: n
        procedure(work_on) :: work_on_item
        integer :: threads
        threads = min(n, system_cores())
        next_item = 1
        last_item = n
        current => work_on_item
        if (threads > 0) call parallel_do(take_items, int(threads, int64), threads, c_null_ptr)
    end subroutine for_all

    recursive subroutine take_items(item, thread, context)
        integer(int64), intent(in) :: item
        integer, intent(in) :: thread
        type(c_ptr), intent(in) :: context
        integer :: mine
        associate (unused_item => item, unused_thread => thread, unused_context => context)
        end associate
        do
            call lock_take(taking)
            mine = next_item
            next_item = next_item + 1
            call lock_give(taking)
            if (mine > last_item) exit
            call current(mine)
        end do
    end subroutine take_items

    ! compilers

    subroutine check_compilers(folder)
        !! The sources of a compiler are ordinary Fortran: every compiler installed here accepts them without a warning.
        character(*), intent(in) :: folder
        character(len=:), allocatable :: message
        type(string_list_t) :: names
        call begin()
        call files_in(folder, '.f90', names)
        if (names%n == 0) call fail('no sources in ' // folder)
        sources = names
        source_folder = folder
        commands = string_list_t()
        call commands%push('gfortran -std=f2008 -pedantic -Wall -Werror')
        call commands%push('gfortran -std=f2018 -pedantic -Wall -Werror')
        call commands%push('gfortran -std=f2023 -pedantic -Wall -Werror')
        message = names%join(' ') // ' accepted by gfortran as Fortran 2008, 2018 and 2023'
        if (has_program('flang')) then
            call commands%push('flang -std=f2018 -pedantic -Werror')
            message = message // ', Flang'
        end if
        if (has_program('lfortran')) then
            ! external procedures without an interface are standard, LFortran wants an option for them
            call commands%push('lfortran --no-style-suggestions --implicit-interface')
            message = message // ', LFortran'
        end if
        call for_all(names%n * commands%n, compile)
        call finish(message)
    end subroutine check_compilers

    recursive subroutine compile(item)
        !! One source by one compiler, in a folder of its own for the modules.
        integer, intent(in) :: item
        character(len=:), allocatable :: folder, name
        type(run_t) :: done
        integer :: which
        which = mod(item - 1, commands%n) + 1
        name = sources%items((item - 1) / commands%n + 1)%s
        folder = work // '/' // number(item)
        call make_folder(folder)
        done = run(commands%items(which)%s // ' -c -o file.o ' // source_folder // '/' // name, folder=folder, seconds=300)
        if (done%status /= 0) call fail(commands%items(which)%s // ' ' // name // new_line('a') // done%output // done%error)
    end subroutine compile

end module test_tools
