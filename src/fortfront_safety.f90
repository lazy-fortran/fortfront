module fortfront_safety
    !! Static safety checks of one source file and the module summaries they
    !! read and write. See docs/architecture/SAFETY_ANALYSIS.md.
    use frontend_compiler_api, only: compiler_frontend_options_t, &
        compiler_frontend_result_t, compile_frontend_from_string
    use frontend_compiler_diagnostics, only: compiler_diagnostic_t, &
        DIAGNOSTIC_PHASE_SAFETY
    use fortfront_types, only: DIAGNOSTIC_ERROR, DIAGNOSTIC_WARNING
    use semantic_input_mode, only: INPUT_MODE_STANDARD
    use safety_summary, only: summary_set_t, summary_read, summary_write, &
        SUMMARY_MAGIC, SUMMARY_VERSION
    use safety_state, only: safety_diag_t, &
        SAFETY_ALLOC_DEFINITE, SAFETY_ALLOC_MAYBE, &
        SAFETY_UNDEF_DEFINITE, SAFETY_UNDEF_MAYBE, &
        SAFETY_BOUNDS_DEFINITE, SAFETY_BOUNDS_MAYBE, &
        SAFETY_STATUS_DEFINITE, SAFETY_STATUS_MAYBE, &
        SAFETY_ALIAS_DEFINITE, SAFETY_ALIAS_MAYBE, &
        SAFETY_RACE_DEFINITE, SAFETY_RACE_MAYBE, &
        SAFETY_OVERFLOW_DEFINITE, SAFETY_OVERFLOW_MAYBE, &
        SAFETY_LIFETIME_DEFINITE, SAFETY_LIFETIME_MAYBE, &
        SAFETY_CONTRACT_DEFINITE, SAFETY_CONTRACT_MAYBE, &
        SAFETY_UNSAFE_DIRECTIVE
    use safety_analysis, only: safety_options_t, safety_analyze, obligation_t
    implicit none
    private

    public :: safety_options_t, safety_result_t
    public :: safety_check_source, safety_check_file, safety_code_name
    public :: summary_set_t, summary_read, summary_write
    public :: SUMMARY_MAGIC, SUMMARY_VERSION, DIAGNOSTIC_PHASE_SAFETY
    public :: SAFETY_ALLOC_DEFINITE, SAFETY_ALLOC_MAYBE
    public :: SAFETY_UNDEF_DEFINITE, SAFETY_UNDEF_MAYBE
    public :: SAFETY_BOUNDS_DEFINITE, SAFETY_BOUNDS_MAYBE
    public :: SAFETY_STATUS_DEFINITE, SAFETY_STATUS_MAYBE
    public :: SAFETY_ALIAS_DEFINITE, SAFETY_ALIAS_MAYBE
    public :: SAFETY_RACE_DEFINITE, SAFETY_RACE_MAYBE
    public :: SAFETY_OVERFLOW_DEFINITE, SAFETY_OVERFLOW_MAYBE
    public :: SAFETY_LIFETIME_DEFINITE, SAFETY_LIFETIME_MAYBE
    public :: SAFETY_CONTRACT_DEFINITE, SAFETY_CONTRACT_MAYBE, obligation_t
    public :: SAFETY_UNSAFE_DIRECTIVE

    type :: safety_result_t
        !! parsed is false when the file could not be parsed; diagnostics and
        !! summary are then empty and error says why.
        logical :: parsed = .false.
        character(len=:), allocatable :: error
        character(len=:), allocatable :: summary
        type(compiler_diagnostic_t), allocatable :: diagnostics(:)
        !! Undecided contracts as SMT-LIB scripts; each matches the 818
        !! diagnostic with the same line and message.
        type(obligation_t), allocatable :: obligations(:)
    end type safety_result_t

contains

    subroutine safety_check_source(source, filename, imported, result, options)
        !! Analyze source text. imported holds the summaries of the modules it
        !! uses (concatenated summary texts, possibly empty).
        character(len=*), intent(in) :: source, filename, imported
        type(safety_result_t), intent(out) :: result
        type(safety_options_t), intent(in), optional :: options
        type(compiler_frontend_options_t) :: frontend
        type(compiler_frontend_result_t) :: parsed
        type(summary_set_t) :: known, own
        type(safety_options_t) :: opts
        type(safety_diag_t), allocatable :: diags(:)
        type(obligation_t), allocatable :: obligations(:)
        character(len=:), allocatable :: read_error
        integer :: ndiag, i, nobligation

        allocate (result%diagnostics(0), result%obligations(0))
        result%summary = ''
        result%error = ''
        if (present(options)) opts = options
        if (len_trim(imported) > 0) then
            call summary_read(imported, known, read_error)
            if (len(read_error) > 0) then
                result%error = 'imported summaries: '//read_error
                return
            end if
        end if
        frontend%run_semantics = .false.
        frontend%input_mode = INPUT_MODE_STANDARD
        call compile_frontend_from_string(source, parsed, frontend)
        if (.not. parsed%parse_ok .or. parsed%root_index <= 0) then
            result%error = 'parse failed'
            if (allocated(parsed%error_msg)) result%error = parsed%error_msg
            return
        end if
        call safety_analyze(parsed%arena, parsed%root_index, filename, known, opts, &
            own, diags, ndiag, obligations, nobligation)
        result%obligations = obligations(1:nobligation)
        result%parsed = .true.
        call summary_write(own, result%summary)
        deallocate (result%diagnostics)
        allocate (result%diagnostics(ndiag))
        do i = 1, ndiag
            result%diagnostics(i)%phase = DIAGNOSTIC_PHASE_SAFETY
            result%diagnostics(i)%code = diags(i)%code
            result%diagnostics(i)%severity = DIAGNOSTIC_WARNING
            if (diags(i)%definite) result%diagnostics(i)%severity = DIAGNOSTIC_ERROR
            result%diagnostics(i)%span%start%line = diags(i)%line
            result%diagnostics(i)%span%start%column = diags(i)%column
            result%diagnostics(i)%span%end = result%diagnostics(i)%span%start
            result%diagnostics(i)%message = diags(i)%message
            result%diagnostics(i)%category = safety_code_name(diags(i)%code)
        end do
    end subroutine safety_check_source

    subroutine safety_check_file(path, imported, result, options)
        character(len=*), intent(in) :: path, imported
        type(safety_result_t), intent(out) :: result
        type(safety_options_t), intent(in), optional :: options
        character(len=:), allocatable :: source
        integer :: unit, ios, size_bytes

        open (newunit=unit, file=path, access='stream', form='unformatted', &
            status='old', action='read', iostat=ios)
        if (ios /= 0) then
            allocate (result%diagnostics(0), result%obligations(0))
            result%summary = ''
            result%error = 'cannot open '//path
            return
        end if
        inquire (unit=unit, size=size_bytes)
        allocate (character(len=max(size_bytes, 0)) :: source)
        if (size_bytes > 0) read (unit, iostat=ios) source
        close (unit)
        if (ios /= 0) then
            allocate (result%diagnostics(0), result%obligations(0))
            result%summary = ''
            result%error = 'cannot read '//path
            return
        end if
        call safety_check_source(source, path, imported, result, options)
    end subroutine safety_check_file

    pure function safety_code_name(code) result(name)
        !! Stable short name of a safety diagnostic code.
        integer, intent(in) :: code
        character(len=:), allocatable :: name

        select case (code)
        case (SAFETY_ALLOC_DEFINITE, SAFETY_ALLOC_MAYBE)
            name = 'allocation'
        case (SAFETY_UNDEF_DEFINITE, SAFETY_UNDEF_MAYBE)
            name = 'initialisation'
        case (SAFETY_BOUNDS_DEFINITE, SAFETY_BOUNDS_MAYBE)
            name = 'bounds'
        case (SAFETY_STATUS_DEFINITE, SAFETY_STATUS_MAYBE)
            name = 'status'
        case (SAFETY_ALIAS_DEFINITE, SAFETY_ALIAS_MAYBE)
            name = 'aliasing'
        case (SAFETY_RACE_DEFINITE, SAFETY_RACE_MAYBE)
            name = 'race'
        case (SAFETY_OVERFLOW_DEFINITE, SAFETY_OVERFLOW_MAYBE)
            name = 'overflow'
        case (SAFETY_LIFETIME_DEFINITE, SAFETY_LIFETIME_MAYBE)
            name = 'lifetime'
        case (SAFETY_CONTRACT_DEFINITE, SAFETY_CONTRACT_MAYBE)
            name = 'contract'
        case (SAFETY_UNSAFE_DIRECTIVE)
            name = 'unsafe'
        case default
            name = 'safety'
        end select
    end function safety_code_name

end module fortfront_safety
