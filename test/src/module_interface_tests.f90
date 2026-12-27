module module_interface_tests
    !! What test_module_interfaces does.
    use fortstd_string, only: string_list_t, split, starts_with, to_lower
    use test_tools, only: begin, finish, fail, argument_path, write_file, make_folder, files_in, run, run_t, for_all, number, &
        read_blocks, block_t, work
    implicit none
    private
    public :: test_all

    character(*), parameter :: LINE_END = new_line('a')
    character(*), parameter :: GFORTRAN = 'gfortran -w -std=gnu -ffree-line-length-none -fcoarray=single -fopenmp '
    character(*), parameter :: UNSET = 'program: reject namelist 01 14'          ! prints memory that has no value
    character(*), parameter :: LETTERS = 'abcdefghijklmnopqrstuvwxyz0123456789_'
    integer, parameter :: LEAST = 150            ! programs of the collection that gfortran can judge

    character(len=:), allocatable :: build, chain
    type(block_t), allocatable :: programs(:)
    logical, allocatable :: is_judged(:)

contains

    subroutine test_all()
        character(len=:), allocatable :: tests
        call begin()
        tests = argument_path(1)
        build = argument_path(2)
        chain = argument_path(3)
        call test_texts(tests // '/interfaces.txt')
        call test_collection(tests // '/programs')
        call finish('interfaces of modules as expected')
    end subroutine test_all

    recursive subroutine find_interface(source, text)
        !! Both builds of the program have to write the same.
        character(*), intent(in) :: source
        character(len=:), allocatable, intent(out) :: text
        type(run_t) :: ours, host
        ours = run(chain // '/starter ' // build // '/write_module_interfaces', source)
        host = run(build // '/host-write_module_interfaces', source)
        if (ours%status /= 0 .or. host%status /= 0 .or. ours%output /= host%output) &
            call fail('the two programs differ or fail: ' // ours%error // host%error // LINE_END // source)
        text = host%output
    end subroutine find_interface

    subroutine test_texts(name)
        character(*), intent(in) :: name
        type(block_t), allocatable :: cases(:)
        type(string_list_t) :: parts
        character(len=:), allocatable :: text
        integer :: i
        call read_blocks(name, cases)
        if (size(cases) == 0) call fail('no texts of interfaces')
        do i = 1, size(cases)
            parts = split(cases(i)%text, LINE_END // '===' // LINE_END)
            call find_interface(parts%items(1)%s // LINE_END, text)
            if (without_empty_end(text) /= without_empty_end(parts%items(2)%s)) call fail(cases(i)%title // ':' // LINE_END // text)
        end do
        print '(a)', number(size(cases)) // ' texts of interfaces are right'
    end subroutine test_texts

    function without_empty_end(text) result(part)
        character(*), intent(in) :: text
        character(len=:), allocatable :: part
        part = text(:verify(text, ' ' // LINE_END, back=.true.))
    end function without_empty_end

    subroutine test_collection(folder)
        character(*), intent(in) :: folder
        type(string_list_t) :: names
        type(block_t), allocatable :: more(:)
        integer :: i, k
        call files_in(folder, '.txt', names)
        allocate (programs(0))
        do i = 1, names%n
            call read_blocks(folder // '/' // names%items(i)%s, more)
            do k = 1, size(more)                     ! the others are parts that do not run
                if (starts_with(more(k)%title, 'program: ')) programs = [programs, more(k)]
            end do
        end do
        allocate (is_judged(size(programs)))
        call for_all(size(programs), test_program)
        if (count(is_judged) < LEAST) call fail('only ' // number(count(is_judged)) // ' programs with modules')
        print '(a)', number(count(is_judged)) // ' programs run the same with the interfaces of their modules'
    end subroutine test_collection

    recursive subroutine separate(source, modules, others)
        !! The modules, and the rest of a program.
        character(*), intent(in) :: source
        character(len=:), allocatable, intent(out) :: modules, others
        type(string_list_t) :: lines
        character(len=:), allocatable :: text
        logical :: is_inside
        integer :: i
        lines = split(source, LINE_END)
        modules = ''
        others = ''
        is_inside = .false.
        do i = 1, lines%n
            associate (line => lines%items(i)%s)
                text = to_lower(trim(adjustl(line)))
                is_inside = is_inside .or. begins_module(text)
                if (is_inside) then
                    modules = modules // line // LINE_END
                else
                    others = others // line // LINE_END
                end if
                is_inside = is_inside .and. .not. ends_module(text)
            end associate
        end do
    end subroutine separate

    pure recursive logical function begins_module(text)
        character(*), intent(in) :: text
        character(len=len(text)) :: name
        begins_module = .false.
        if (starts_with(text, 'module ')) then
            name = adjustl(text(8:))
            begins_module = verify(trim(name), LETTERS) == 0 .and. &
                .not. any(name == [character(len=10) :: '', 'procedure', 'function', 'subroutine'])
        else if (starts_with(text, 'submodule')) then
            begins_module = starts_with(adjustl(text(10:)), '(')
        end if
    end function begins_module

    pure recursive logical function ends_module(text)
        character(*), intent(in) :: text
        ends_module = text == 'end'
        if (.not. starts_with(text, 'end')) return
        ends_module = ends_module .or. starts_with(adjustl(text(4:)), 'module') .or. starts_with(adjustl(text(4:)), 'submodule')
    end function ends_module

    recursive subroutine test_program(item)
        integer, intent(in) :: item
        character(len=:), allocatable :: modules, others, text, again, place
        type(run_t) :: first, second
        is_judged(item) = .false.
        call separate(programs(item)%text, modules, others)
        if (verify(modules, ' ' // LINE_END) == 0) return
        place = work // '/' // number(item)
        call make_folder(place // '/source')
        call make_folder(place // '/interface')
        call write_file(place // '/modules.f90', modules)
        call write_file(place // '/others.f90', others)
        if (.not. translates('-c -Jsource modules.f90')) return
        if (.not. translates('-c -Isource others.f90 -o source.o')) return
        call find_interface(modules, text)
        call find_interface(text, again)
        if (again /= text) call fail(programs(item)%title // ': another interface of the interface' // LINE_END // text)
        call write_file(place // '/interface.f90', text)
        call need('-fsyntax-only -Jinterface interface.f90')
        call need('-c -Iinterface others.f90 -o interface.o')
        if (.not. translates('source.o modules.o -o source.out')) return
        if (.not. translates('interface.o modules.o -o interface.out')) return
        first = run(place // '/source.out', folder=place)
        second = run(place // '/interface.out', folder=place)
        if ((first%status /= second%status .or. first%output /= second%output) .and. programs(item)%title /= UNSET) &
            call fail(programs(item)%title // ': status ' // number(first%status) // ' and ' // number(second%status) // LINE_END // &
            first%output // LINE_END // second%output)
        is_judged(item) = .true.

    contains

        recursive logical function translates(options)
            character(*), intent(in) :: options
            type(run_t) :: done
            done = run(GFORTRAN // options, folder=place)
            translates = done%status == 0
        end function translates

        recursive subroutine need(options)
            character(*), intent(in) :: options
            type(run_t) :: done
            done = run(GFORTRAN // options, folder=place)
            if (done%status /= 0) call fail(programs(item)%title // ': ' // done%error // LINE_END // text)
        end subroutine need

    end subroutine test_program

end module module_interface_tests
