! SPDX-License-Identifier: MIT
!> Standard conformance (-std=f90, f95, f2003, f2008, f2018, f2023, f2028): with a
!> standard chosen, a feature of a later standard, an extension, or a
!> feature deleted by then is an error, and an obsolescent one a warning.
!> Without -std (std_level 0, as for -std=legacy or gnu), nothing is checked.
module sf_std
    use sf_base, only: die, warn, EXIT_SOURCE_ERROR
    implicit none
    private
    public :: std_level, intrinsic_year, std_set, std_require, std_extension, std_deleted, std_obsolescent, std_intrinsic, &
              std_name, std_format, option_name, gnu_replacement, STANDARD_FUNCTIONS

    !> The standard's intrinsic procedures (and the specific names of older
    !> code), so that one sfort lacks is reported as not supported yet rather
    !> than as unknown. Those sfort has never reach that message.
    character(*), parameter :: STANDARD_FUNCTIONS = ' abs achar acos acosd acosh acospi adjustl adjustr aimag' // &
        ' aint all allocated anint any asin asind asinh asinpi associated atan atan2 atan2d atan2pi atand atanh' // &
        ' atanpi bessel_j0 bessel_j1 bessel_jn bessel_y0 bessel_y1 bessel_yn bge bgt bit_size ble blt btest' // &
        ' ceiling char cmplx command_argument_count compiler_options compiler_version conjg cos cosd cosh cospi' // &
        ' count cshift dble digits dim dot_product dprod dshiftl dshiftr eoshift epsilon erf erfc erfc_scaled' // &
        ' exp exponent extends_type_of findloc floor fraction gamma huge hypot iachar iall iand iany ibclr ibits' // &
        ' ibset ichar ieor image_index index int ior iparity ishft ishftc is_contiguous is_iostat_end' // &
        ' is_iostat_eor kind lbound lcobound leadz len len_trim lge lgt lle llt log log_gamma log10 logical' // &
        ' maskl maskr matmul max maxexponent maxloc maxval merge merge_bits min minexponent minloc minval mod' // &
        ' modulo nearest new_line nint norm2 not null num_images out_of_range pack parity popcnt poppar' // &
        ' precision present product radix range rank real reduce repeat reshape rrspacing same_type_as scale' // &
        ' scan selected_char_kind selected_int_kind selected_logical_kind selected_real_kind set_exponent' // &
        ' shape shifta shiftl shiftr sign sin sind sinh sinpi size spacing spread sqrt storage_size sum tan' // &
        ' tand tanh tanpi this_image tiny trailz transfer transpose trim ubound ucobound unpack verify' // &
        ' iabs dabs cabs dsqrt csqrt dexp cexp alog dlog clog alog10 dlog10 dsin csin dcos ccos dtan dasin' // &
        ' dacos datan datan2 dsinh dcosh dtanh amod dmod isign dsign idim ddim max0 amax0 max1 amax1 dmax1' // &
        ' min0 amin0 min1 amin1 dmin1 ifix idint idnint dnint dint dprod sngl float '

    !> The standard checked against, by its year (1990, 1995, 2003, 2008,
    !> 2018, 2023, 2028), or 0 for none.
    integer :: std_level = 0

contains

    !> -std=name: true if name is known.
    logical function std_set(name) result(ok)
        character(*), intent(in) :: name
        ok = .true.
        select case (name)
        case ('f90'); std_level = 1990
        case ('f95'); std_level = 1995
        case ('f2003'); std_level = 2003
        case ('f2008'); std_level = 2008
        case ('f2018'); std_level = 2018
        case ('f2023'); std_level = 2023
        case ('f2028'); std_level = 2028
        case ('legacy', 'gnu'); std_level = 0
        case default; ok = .false.
        end select
    end function std_set

    !> "Fortran 2008", for a year.
    function std_name(year) result(s)
        integer, intent(in) :: year
        character(:), allocatable :: s
        character(8) :: buf
        select case (year)
        case (1990); s = 'Fortran 90'
        case (1995); s = 'Fortran 95'
        case default
            write (buf, '(i0)') year
            s = 'Fortran '//trim(buf)
        end select
    end function std_name

    !> The -std= option in effect, as "-std=f2018".
    function option_name() result(s)
        character(:), allocatable :: s
        character(8) :: buf
        select case (std_level)
        case (1990); s = '-std=f90'
        case (1995); s = '-std=f95'
        case default
            write (buf, '(i0)') std_level
            s = '-std=f'//trim(buf)
        end select
    end function option_name

    !> Feature what, of the standard of year: an error with an earlier one.
    subroutine std_require(year, what, line, col)
        integer, intent(in) :: year, line, col
        character(*), intent(in) :: what
        if (std_level == 0 .or. year <= std_level) return
        call die(line, col, what//' is '//std_name(year)//', not allowed with '//option_name(), EXIT_SOURCE_ERROR)
    end subroutine std_require

    !> An extension: an error with any standard.
    subroutine std_extension(what, line, col)
        character(*), intent(in) :: what
        integer, intent(in) :: line, col
        if (std_level == 0) return
        call die(line, col, what//' is not standard Fortran, not allowed with '//option_name(), EXIT_SOURCE_ERROR)
    end subroutine std_extension

    !> A feature deleted by the standard of year: an error from then on.
    subroutine std_deleted(year, what, line, col)
        integer, intent(in) :: year, line, col
        character(*), intent(in) :: what
        if (std_level == 0 .or. std_level < year) return
        call die(line, col, what//' was deleted in '//std_name(year)//', not allowed with '//option_name(), &
                 EXIT_SOURCE_ERROR)
    end subroutine std_deleted

    !> A feature made obsolescent by the standard of year: a warning.
    subroutine std_obsolescent(year, what, line, col)
        integer, intent(in) :: year, line, col
        character(*), intent(in) :: what
        if (std_level == 0 .or. std_level < year) return
        call warn(line, col, what//' is obsolescent in '//std_name(year))
    end subroutine std_obsolescent

    !> A format (its text, at line and col), already found valid: its edit
    !> descriptors of later standards (I0 and F0.d F95; DC, DP and RN.. F2003;
    !> G0 and *( F2008; EX F2018; AT and LZ F2023).
    subroutine std_format(text, line, col)
        character(*), intent(in) :: text
        integer, intent(in) :: line, col
        character(:), allocatable :: t, w
        character(1) :: q
        integer :: i, j
        if (std_level == 0) return
        t = text
        do i = 1, len(t)
            if (t(i:i) >= 'a' .and. t(i:i) <= 'z') t(i:i) = achar(iachar(t(i:i)) - 32)
        end do
        q = ' '
        i = 1
        do while (i <= len(t))
            if (q /= ' ') then
                if (t(i:i) == q) q = ' '
                i = i + 1
                cycle
            end if
            if (t(i:i) == '"' .or. t(i:i) == "'") then
                q = t(i:i)
                i = i + 1
                cycle
            end if
            if (t(i:i) == '*') then
                if (i < len(t)) then
                    if (t(i + 1:i + 1) == '(') call std_require(2008, 'an unlimited format item, *( ),', line, col)
                end if
                i = i + 1
                cycle
            end if
            if (t(i:i) < 'A' .or. t(i:i) > 'Z') then
                i = i + 1
                cycle
            end if
            j = i
            do while (j <= len(t))
                if (t(j:j) < 'A' .or. t(j:j) > 'Z') exit
                j = j + 1
            end do
            w = t(i:j - 1)
            select case (w)
            case ('DC', 'DP', 'RN', 'RZ', 'RU', 'RD', 'RC', 'RP')
                call std_require(2003, 'the '//w//' edit descriptor', line, col)
            case ('EX')
                call std_require(2018, 'the EX edit descriptor', line, col)
            case ('AT', 'LZ', 'LZS', 'LZP')
                call std_require(2023, 'the '//w//' edit descriptor', line, col)
            case ('G', 'I', 'F', 'B', 'O', 'Z')
                if (j <= len(t)) then
                    if (t(j:j) == '0') then
                        if (j == len(t)) then
                            call zero_width()
                        else if (t(j + 1:j + 1) < '0' .or. t(j + 1:j + 1) > '9') then
                            call zero_width()
                        end if
                    end if
                end if
            end select
            i = j
        end do
    contains
        subroutine zero_width()
            if (w == 'G') then
                call std_require(2008, 'the G0 edit descriptor', line, col)
            else
                call std_require(1995, 'a width of 0, as in '//w//'0,', line, col)
            end if
        end subroutine zero_width
    end subroutine std_format

    !> An intrinsic procedure name: an error if it is of a later standard,
    !> or not standard.
    subroutine std_intrinsic(name, line, col)
        character(*), intent(in) :: name
        integer, intent(in) :: line, col
        integer :: year
        if (std_level == 0) return
        year = intrinsic_year(name)
        if (year < 0) then
            if (len(gnu_replacement(name)) > 0) then
                call std_extension('intrinsic "'//name//'" (a GNU extension; the standard has '// &
                                   gnu_replacement(name)//')', line, col)
            else
                call std_extension('intrinsic "'//name//'"', line, col)
            end if
        else
            call std_require(year, 'intrinsic "'//name//'"', line, col)
        end if
    end subroutine std_intrinsic

    !> The standard an intrinsic procedure (or an intrinsic module's) came
    !> in: 1990 for those of Fortran 90 and older, -1 for an extension.
    integer function intrinsic_year(name) result(y)
        character(*), intent(in) :: name
        select case (name)
        case ('cpu_time', 'null')
            y = 1995
        case ('command_argument_count', 'get_command', 'get_command_argument', 'get_environment_variable', &
              'is_iostat_end', 'is_iostat_eor', 'move_alloc', 'new_line', 'selected_char_kind', 'extends_type_of', &
              'same_type_as', 'c_loc', 'c_funloc', 'c_associated', 'c_f_pointer', 'c_f_procpointer')
            y = 2003
        case ('acosh', 'asinh', 'atanh', 'bessel_j0', 'bessel_j1', 'bessel_jn', 'bessel_y0', 'bessel_y1', 'bessel_yn', &
              'bge', 'bgt', 'ble', 'blt', 'dshiftl', 'dshiftr', 'erf', 'erfc', 'erfc_scaled', 'execute_command_line', &
              'findloc', 'gamma', 'hypot', 'iall', 'iany', 'iparity', 'image_index', 'is_contiguous', 'leadz', &
              'lcobound', 'ucobound', 'log_gamma', 'maskl', 'maskr', 'merge_bits', 'norm2', 'num_images', 'parity', &
              'popcnt', 'poppar', 'shifta', 'shiftl', 'shiftr', 'storage_size', 'this_image', 'trailz', &
              'compiler_options', 'compiler_version', 'c_sizeof', 'atomic_define', 'atomic_ref')
            y = 2008
        case ('co_broadcast', 'co_max', 'co_min', 'co_reduce', 'co_sum', 'coshape', 'event_query', 'failed_images', &
              'get_team', 'image_status', 'out_of_range', 'random_init', 'reduce', 'stopped_images', 'team_number', &
              'atomic_add', 'atomic_and', 'atomic_cas', 'atomic_fetch_add', 'atomic_fetch_and', 'atomic_fetch_or', &
              'atomic_fetch_xor', 'atomic_or', 'atomic_xor', 'ieee_max', 'ieee_min')
            y = 2018
        case ('acosd', 'asind', 'atand', 'atan2d', 'cosd', 'sind', 'tand', 'acospi', 'asinpi', 'atanpi', 'atan2pi', &
              'cospi', 'sinpi', 'tanpi', 'selected_logical_kind', 'split', 'tokenize', 'c_f_strpointer', &
              'f_c_string', 'next', 'previous')
            y = 2023
        case ('isnan', 'dimag', 'dconjg', 'dcmplx', 'dreal', 'iargc', 'getarg', 'getenv', 'system', 'sleep', &
              'flush', 'rand', 'srand', 'irand', 'etime', 'dtime', 'fdate', 'time', 'ctime', 'lnblnk', 'dfloat', &
              'lshift', 'rshift', 'and', 'or', 'xor', 'exit', 'abort', 'second', 'time8', 'itime', 'idate', &
              'ltime', 'gmtime', 'lgamma', 'algama', 'dlgama', 'besj0', 'besj1', 'besjn', 'besy0', 'besy1', &
              'besyn', 'dbesj0', 'dbesj1', 'dbesjn', 'dbesy0', 'dbesy1', 'dbesyn', 'imag', 'imagpart', 'realpart', 'dgamma', 'complex', &
              'loc', 'sizeof', 'cdabs', 'zabs', 'cdsqrt', 'zsqrt', 'cdexp', 'zexp', 'cdlog', 'zlog', 'cdsin', 'zsin', &
              'cdcos', 'zcos')
            y = -1
        case default
            y = 1990
        end select
    end function intrinsic_year

    !> The standard procedure or statement that replaces GNU extension name,
    !> for messages and docs/gnu-extensions.md; '' when it is not one.
    function gnu_replacement(name) result(s)
        character(*), intent(in) :: name
        character(:), allocatable :: s
        select case (name)
        case ('rand', 'irand'); s = 'RANDOM_NUMBER'
        case ('srand'); s = 'RANDOM_SEED or RANDOM_INIT'
        case ('iargc'); s = 'COMMAND_ARGUMENT_COUNT'
        case ('getarg'); s = 'GET_COMMAND_ARGUMENT'
        case ('getenv'); s = 'GET_ENVIRONMENT_VARIABLE'
        case ('system'); s = 'EXECUTE_COMMAND_LINE'
        case ('exit'); s = 'STOP'
        case ('abort'); s = 'ERROR STOP'
        case ('flush'); s = 'the FLUSH statement'
        case ('lnblnk'); s = 'LEN_TRIM'
        case ('lgamma', 'algama', 'dlgama'); s = 'LOG_GAMMA'
        case ('imag', 'imagpart'); s = 'AIMAG'
        case ('dgamma'); s = 'GAMMA'
        case ('complex'); s = 'CMPLX with KIND='
        case ('realpart'); s = 'REAL'
        case ('besj0', 'dbesj0'); s = 'BESSEL_J0'
        case ('besj1', 'dbesj1'); s = 'BESSEL_J1'
        case ('besjn', 'dbesjn'); s = 'BESSEL_JN'
        case ('besy0', 'dbesy0'); s = 'BESSEL_Y0'
        case ('besy1', 'dbesy1'); s = 'BESSEL_Y1'
        case ('besyn', 'dbesyn'); s = 'BESSEL_YN'
        case ('dfloat'); s = 'DBLE'
        case ('dreal'); s = 'REAL'
        case ('dimag'); s = 'AIMAG'
        case ('cdabs', 'zabs'); s = 'ABS'
        case ('cdsqrt', 'zsqrt'); s = 'SQRT'
        case ('cdexp', 'zexp'); s = 'EXP'
        case ('cdlog', 'zlog'); s = 'LOG'
        case ('cdsin', 'zsin'); s = 'SIN'
        case ('cdcos', 'zcos'); s = 'COS'
        case ('dconjg'); s = 'CONJG'
        case ('dcmplx'); s = 'CMPLX with KIND='
        case ('lshift'); s = 'SHIFTL'
        case ('rshift'); s = 'SHIFTA'
        case ('and'); s = 'IAND or .AND.'
        case ('or'); s = 'IOR or .OR.'
        case ('xor'); s = 'IEOR or .NEQV.'
        case ('isnan'); s = 'IEEE_IS_NAN'
        case ('etime', 'dtime', 'second'); s = 'CPU_TIME'
        case ('time', 'time8', 'ctime', 'fdate', 'itime', 'idate', 'ltime', 'gmtime'); s = 'DATE_AND_TIME'
        case ('sleep'); s = 'EXECUTE_COMMAND_LINE'
        case ('loc'); s = 'TRANSFER(C_LOC(x), 0_C_INTPTR_T), x a TARGET'
        case ('sizeof'); s = 'STORAGE_SIZE(x, 8)/8 * PRODUCT(SHAPE(x, KIND=8))'
        case default; s = ''
        end select
    end function gnu_replacement

end module sf_std
