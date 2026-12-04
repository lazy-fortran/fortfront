    function test_executable_path(stem) result(path)
        character(len=*), intent(in) :: stem
        character(len=:), allocatable :: path
        character(len=24) :: process_id
        character(len=4096) :: tmp_dir
        integer :: tmp_len, tmp_status

        write (process_id, '(I0)') getpid()
        if (is_windows()) then
            ! MinGW's command runner does not resolve a bare relative path
            ! beginning with a directory name. Keep the output under the
            ! project build tree, but make the current-directory prefix and
            ! Windows separators explicit for execute_command_line.
            path = '.\build\'//trim(stem)//'_'//trim(process_id)//'.exe'
        else
            call get_environment_variable('TMPDIR', tmp_dir, tmp_len, &
                                          tmp_status)
            if (tmp_status /= 0 .or. tmp_len == 0) tmp_dir = '/tmp'
            path = trim(tmp_dir)//'/'//trim(stem)//'_'//trim(process_id)
        end if
    end function test_executable_path

    subroutine test_remove_file(path)
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: command

        if (is_windows()) then
            command = 'cmd /c del /q "'//trim(path)//'" >nul 2>&1'
        else
            command = 'rm -f "'//trim(path)//'"'
        end if
        call execute_command_line(command, wait=.true.)
    end subroutine test_remove_file

    logical function is_windows()
        character(len=128) :: os_value
        integer :: os_len, os_status

        is_windows = .false.
        call get_environment_variable('OS', value=os_value, length=os_len, &
                                      status=os_status)
        if (os_status == 0 .and. os_len > 0) then
            is_windows = trim(os_value(:os_len)) == 'Windows_NT'
        end if
        if (.not. is_windows) then
            call get_environment_variable('WINDIR', value=os_value, &
                                          length=os_len, status=os_status)
            is_windows = os_status == 0
        end if
    end function is_windows
