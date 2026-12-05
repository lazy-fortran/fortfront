program test_kind_prefixed_character_literals
    ! kind_'text' (F2018 R724) parses as one character literal that keeps
    ! its kind parameter, not as a name followed by a string.
    use, intrinsic :: iso_fortran_env, only: error_unit, input_unit, iostat_end, &
        & iostat_eor
    use frontend_transformation, only: INPUT_MODE_STANDARD
    use transformation_api, only: transform_context_t, transform_with_context
    implicit none

    character(len=:), allocatable :: source_code
    character(len=:), allocatable :: output_code
    character(len=:), allocatable :: error_msg
    type(transform_context_t) :: ctx

    call read_example('examples/f90/kind_prefixed_character_literals.f90', &
        & source_code)

    ctx%input_mode = INPUT_MODE_STANDARD
    ctx%has_filename = .true.
    ctx%source_name = 'kind_prefixed_character_literals'

    call transform_with_context(source_code, output_code, error_msg, ctx)
    if (allocated(error_msg) .and. len_trim(error_msg) > 0) then
        write (error_unit, '(A)') 'FAIL: transform_with_context error: '// &
            & trim(error_msg)
        error stop 1
    end if
    if (index(output_code, "c_char_'ab'") == 0 .or. &
        index(output_code, 'ascii_"y"') == 0 .or. &
        index(output_code, "1_'z'") == 0) then
        write (error_unit, '(A)') 'FAIL: kind-prefixed literal lost in output'
        write (error_unit, '(A)') output_code
        error stop 1
    end if

    print *, 'PASS: kind-prefixed character literals'

contains

    include 'common/read_example.inc'
end program test_kind_prefixed_character_literals
