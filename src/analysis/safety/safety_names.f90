module safety_names
    !! Name classes the safety analysis needs: intrinsic procedures, inquiry
    !! functions that do not read the value of their first argument, and the
    !! dummy names treated as error status.
    implicit none
    private

    public :: is_intrinsic_function, is_inquiry_function, needs_allocation_only
    public :: is_intrinsic_subroutine, is_status_keyword, is_status_name
    public :: intrinsic_status_position

    character(len=*), parameter :: FUNCTIONS = ' abs achar acos acosh adjustl &
        &adjustr aimag aint all allocated anint any asin asinh associated atan &
        &atan2 atanh bessel_j0 bessel_j1 bessel_jn bessel_y0 bessel_y1 bessel_yn &
        &bge bgt ble blt bit_size btest c_associated c_funloc c_loc c_sizeof &
        &ceiling char cmplx command_argument_count conjg cos cosh count cshift &
        &dble digits dim dot_product dprod dshiftl dshiftr eoshift epsilon erf &
        &erfc erfc_scaled exp exponent extends_type_of findloc floor fraction &
        &gamma hypot huge iachar iall iand iany ibclr ibits ibset ichar ieor &
        &image_index index int ior iparity is_contiguous is_iostat_end &
        &is_iostat_eor ishft ishftc kind lbound lcobound leadz len len_trim lge &
        &lgt lle llt log log10 log_gamma logical maskl maskr matmul max &
        &maxexponent maxloc maxval merge merge_bits min minexponent minloc &
        &minval mod modulo nearest new_line nint norm2 not null num_images &
        &out_of_range pack parity popcnt poppar precision present product radix &
        &range rank real repeat reshape rrspacing same_type_as scale scan &
        &selected_char_kind selected_int_kind selected_real_kind set_exponent &
        &shape shifta shiftl shiftr sign sin sinh size sizeof spacing spread sqrt &
        &storage_size sum tan tanh this_image tiny trailz transfer transpose &
        &trim ubound ucobound unpack verify dabs dsqrt dexp dlog dsin dcos dtan &
        &datan dmax1 dmin1 amax1 amin1 max0 min0 float sngl idint ifix dfloat &
        &iabs dsign isign dmod alog alog10 cabs cexp csqrt clog dconjg dimag &
        &dcmplx dreal loc acosd asind atand atan2d cosd sind tand reduce coshape &
        &acospi asinpi atanpi atan2pi cospi sinpi tanpi split tokenize '

    character(len=*), parameter :: INQUIRY = ' allocated associated present kind &
        &size shape lbound ubound len rank storage_size is_contiguous c_loc &
        &c_sizeof sizeof loc bit_size digits epsilon huge maxexponent &
        &minexponent precision radix range tiny new_line c_associated &
        &extends_type_of same_type_as lcobound ucobound coshape c_funloc '

    ! Inquiries that need an allocated first argument but do not read values.
    character(len=*), parameter :: ALLOC_ONLY = ' size shape lbound ubound len &
        &is_contiguous storage_size sizeof c_sizeof '

    character(len=*), parameter :: SUBROUTINES = ' cpu_time date_and_time &
        &execute_command_line get_command get_command_argument &
        &get_environment_variable move_alloc mvbits random_init random_number &
        &random_seed system_clock c_f_pointer c_f_procpointer atomic_define &
        &atomic_ref atomic_add atomic_and atomic_or atomic_xor atomic_cas &
        &atomic_fetch_add atomic_fetch_and atomic_fetch_or atomic_fetch_xor &
        &co_broadcast co_max co_min co_reduce co_sum event_query fail_image &
        &split tokenize '

    character(len=*), parameter :: STATUS_KEYS = ' stat status exitstat cmdstat &
        &iostat '

    ! Integer intent(out) dummies with these names carry an error status.
    character(len=*), parameter :: STATUS_NAMES = ' ierr ierror info istat &
        &iostat ios iret ierror_out stat status error_code errcode '

contains

    pure logical function in_list(list, name)
        character(len=*), intent(in) :: list, name

        in_list = index(list, ' '//trim(name)//' ') > 0
    end function in_list

    pure logical function is_intrinsic_function(name)
        character(len=*), intent(in) :: name

        is_intrinsic_function = in_list(FUNCTIONS, name)
    end function is_intrinsic_function

    pure logical function is_inquiry_function(name)
        character(len=*), intent(in) :: name

        is_inquiry_function = in_list(INQUIRY, name)
    end function is_inquiry_function

    pure logical function needs_allocation_only(name)
        character(len=*), intent(in) :: name

        needs_allocation_only = in_list(ALLOC_ONLY, name)
    end function needs_allocation_only

    pure logical function is_intrinsic_subroutine(name)
        character(len=*), intent(in) :: name

        is_intrinsic_subroutine = in_list(SUBROUTINES, name)
    end function is_intrinsic_subroutine

    pure logical function is_status_keyword(name)
        character(len=*), intent(in) :: name

        is_status_keyword = in_list(STATUS_KEYS, name)
    end function is_status_keyword

    pure logical function is_status_name(name)
        character(len=*), intent(in) :: name

        is_status_name = in_list(STATUS_NAMES, name)
    end function is_status_name

    pure logical function intrinsic_status_position(name, position)
        !! True when the positional argument of an intrinsic subroutine is
        !! its status result.
        character(len=*), intent(in) :: name
        integer, intent(in) :: position

        select case (trim(name))
        case ('get_command_argument', 'get_environment_variable')
            intrinsic_status_position = position == 4
        case ('get_command')
            intrinsic_status_position = position == 3
        case ('execute_command_line')
            intrinsic_status_position = position == 3 .or. position == 4
        case default
            intrinsic_status_position = .false.
        end select
    end function intrinsic_status_position

end module safety_names
