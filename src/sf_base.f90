! SPDX-License-Identifier: MIT
!> Kinds, diagnostics and process exit shared by every sfort component.
module sf_base
    use, intrinsic :: iso_fortran_env, only: int32, int64, real32, real64, real128, output_unit, error_unit
    use, intrinsic :: iso_c_binding, only: c_int
    implicit none
    private
    public :: add_fixed_range, fixed_line
    public :: i4, i8, sp, dp, qp, lower, int_str, object_of, handle_owner, die, warn, quit, source_name, set_source_name, add_source_file, &
              EXIT_SOURCE_ERROR, EXIT_RUNTIME_ERROR, exit_hook, failing, hook_proc, place, local_line, partial_probe
    public :: real_kind_for, int_kind_for, logical_kind_for
    public :: warning, warning_option, any_warnings, flush_warnings, warning_on, W_IMPLICIT_SAVE, W_INTEGER_DIVISION, &
              W_PRECISION_LOSS, W_CHARACTER_TRUNCATION, W_SHORT_CIRCUIT, W_MERGE_GUARD, W_FORMAT_REVERSION, &
              W_FORMAT_UNUSED, W_MAYBE_UNINITIALIZED, W_INTENT_OUT_UNSET, W_UNNAMED_OPTIONAL, W_ATTRIBUTE_STATEMENT, &
              W_UNUSED, W_UNUSED_PARAMETER, W_UNUSED_BUT_SET, W_UNUSED_DUMMY, W_UNUSED_PRIVATE, W_UNUSED_LABEL, &
              W_UNUSED_ONLY, W_MISSING_INTENT, W_COULD_BE_INTENT_IN, W_COULD_BE_INTENT_OUT, &
              W_CONVERSION, W_IMPLICIT_OPEN, W_UNREACHABLE, W_ZEROTRIP, W_UNGUARDED_OPTIONAL, W_SHADOW, W_REPEATED_IF, W_COULD_BE_ASSUMED_SHAPE, NWARN, &
              WARNING_NAMES

    integer, parameter :: i4 = int32, i8 = int64, sp = real32, dp = real64
    !> REAL(16), quadruple precision: the host compiler's, so its arithmetic,
    !> library and formatting are gfortran's.
    integer, parameter :: qp = real128
    integer, parameter :: EXIT_SOURCE_ERROR = 1, EXIT_RUNTIME_ERROR = 2

    character(:), allocatable :: source_name

    !> A program of several source files is compiled as one text: the name of
    !> each file and the line of that text where it starts.
    !> A run of lines of the program text from one file: its first line in the
    !> text is line local of the file. A file has several runs when it
    !> INCLUDEs others, or is resumed after them.
    type :: source_file_t
        character(:), allocatable :: name
        integer :: first = 1, local = 1
    end type source_file_t
    type(source_file_t), allocatable :: source_files(:)

    !> Called (once) when the process ends normally, as by STOP; not after an
    !> error, which sets failing. The REPL saves its state here.
    abstract interface
        subroutine hook_proc()
        end subroutine hook_proc
    end interface
    procedure(hook_proc), pointer :: exit_hook => null()
    logical :: failing = .false.
    !> `--partial-probe=FILE` (a run of sfort by `--partial`): the file die
    !> writes the line of a source error to (the line of the joined source).
    character(:), allocatable :: partial_probe

    interface
        subroutine c_exit(status) bind(c, name='exit')
            import :: c_int
            integer(c_int), value :: status
        end subroutine c_exit
    end interface

    !> The warnings, each named by its option -W<name>: off by default; -Wall
    !> turns on those of likely mistakes, -Wextra all (those of style,
    !> unnamed-optional and attribute-statement, and unused-parameter, as
    !> in gfortran, too).
    integer, parameter :: W_IMPLICIT_SAVE = 1, W_INTEGER_DIVISION = 2, W_PRECISION_LOSS = 3, &
                          W_CHARACTER_TRUNCATION = 4, W_SHORT_CIRCUIT = 5, W_MERGE_GUARD = 6, &
                          W_FORMAT_REVERSION = 7, W_FORMAT_UNUSED = 8, W_MAYBE_UNINITIALIZED = 9, &
                          W_INTENT_OUT_UNSET = 10, W_UNNAMED_OPTIONAL = 11, W_ATTRIBUTE_STATEMENT = 12, &
                          W_UNUSED = 13, W_UNUSED_PARAMETER = 14, W_UNUSED_BUT_SET = 15, &
                          W_UNUSED_DUMMY = 16, W_UNUSED_PRIVATE = 17, W_UNUSED_LABEL = 18, W_UNUSED_ONLY = 19, &
                          W_MISSING_INTENT = 20, W_COULD_BE_INTENT_IN = 21, W_COULD_BE_INTENT_OUT = 22, &
                          W_CONVERSION = 23, W_IMPLICIT_OPEN = 24, W_UNREACHABLE = 25, W_ZEROTRIP = 26, &
                          W_UNGUARDED_OPTIONAL = 27, W_SHADOW = 28, W_REPEATED_IF = 29, &
                          W_COULD_BE_ASSUMED_SHAPE = 30, NWARN = 30
    character(*), parameter :: WARNING_NAMES(NWARN) = [character(23) :: 'implicit-save', 'integer-division', &
        'precision-loss', 'character-truncation', 'short-circuit', 'merge-guard', 'format-reversion', &
        'format-unused', 'maybe-uninitialized', 'intent-out-unset', 'unnamed-optional', 'attribute-statement', &
        'unused', 'unused-parameter', 'unused-but-set-variable', 'unused-dummy-argument', 'unused-private', &
        'unused-label', 'unused-only', 'missing-intent', 'could-be-intent-in', 'could-be-intent-out', &
        'conversion', 'implicit-open', 'unreachable', 'zerotrip', 'unguarded-optional', 'shadow', 'repeated-if', 'could-be-assumed-shape']
    !> Whether each warning is on, and whether it is an error (-Werror=<name>,
    !> or -Werror for all).
    logical :: warning_on(NWARN) = .false., warning_is_error(NWARN) = .false.
    logical :: werror_all = .false.
    !> The warnings reported, as "w:line:col", so that code compiled twice
    !> (two passes, specializations) reports each once.
    character(:), allocatable :: warned
    !> The warnings not yet written (flush_warnings writes them in the order
    !> of the source).
    type :: pending_t
        integer :: line = 0, col = 0
        logical :: error = .false.
        character(:), allocatable :: msg
    end type pending_t
    type(pending_t), allocatable :: pending(:)
    integer :: npending = 0

    !> The lines of the source that came from files in fixed form, whose
    !> program units have implicit typing by default (old code relies on it).
    integer, allocatable :: fixed_first(:), fixed_last(:)

contains

    subroutine set_source_name(name)
        character(*), intent(in) :: name
        source_name = name
    end subroutine set_source_name

    subroutine add_fixed_range(first, last)
        integer, intent(in) :: first, last
        if (.not. allocated(fixed_first)) allocate (fixed_first(0), fixed_last(0))
        fixed_first = [fixed_first, first]
        fixed_last = [fixed_last, last]
    end subroutine add_fixed_range

    logical function fixed_line(line)
        integer, intent(in) :: line
        integer :: k
        fixed_line = .false.
        if (.not. allocated(fixed_first)) return
        do k = 1, size(fixed_first)
            if (line >= fixed_first(k) .and. line <= fixed_last(k)) fixed_line = .true.
        end do
    end function fixed_line

    subroutine add_source_file(name, first, local)
        character(*), intent(in) :: name
        integer, intent(in) :: first
        integer, intent(in), optional :: local
        type(source_file_t), allocatable :: tmp(:)
        integer :: n
        if (.not. allocated(source_files)) allocate (source_files(0))
        n = size(source_files)
        allocate (tmp(n + 1))
        tmp(1:n) = source_files
        tmp(n + 1)%name = name
        tmp(n + 1)%first = first
        tmp(n + 1)%local = 1
        if (present(local)) tmp(n + 1)%local = local
        call move_alloc(tmp, source_files)
    end subroutine add_source_file

    !> The object of a component name such as "x%a%b": "x".
    pure function object_of(name) result(r)
        character(*), intent(in) :: name
        character(:), allocatable :: r
        r = name(1:index(name//'%', '%') - 1)
    end function object_of

    !> The variable whose handle is name ("p$h", of a pointer, CLASS or
    !> ALLOCATABLE object of derived type): "p"; other names unchanged.
    pure function handle_owner(name) result(r)
        character(*), intent(in) :: name
        character(:), allocatable :: r
        r = name
        if (len(name) > 2) then
            if (name(len(name) - 1:) == '$h') r = name(:len(name) - 2)
        end if
    end function handle_owner

    pure function lower(s) result(r)
        character(*), intent(in) :: s
        character(len(s)) :: r
        integer :: i, c
        r = s
        do i = 1, len(s)
            c = iachar(s(i:i))
            if (c >= iachar('A') .and. c <= iachar('Z')) r(i:i) = achar(c + 32)
        end do
    end function lower

    !> SELECTED_REAL_KIND(P, R, RADIX) for sfort's REAL kinds 4, 8 and 16
    !> (gfortran's on x86-64, but for its kind 10, which sfort lacks: there
    !> 16): the smallest kind with
    !> precision p and range r, else -1 if no kind has the precision, -2 if
    !> none has the range, -3 if neither, -5 if the radix is not 2. (-4,
    !> each but not both, cannot happen: each kind has more of both than the
    !> one before.)
    pure integer function real_kind_for(p, r, radix) result(k)
        integer(i8), intent(in) :: p, r, radix
        if (radix /= 2) then
            k = -5
        else if (p <= 6 .and. r <= 37) then
            k = 4
        else if (p <= 15 .and. r <= 307) then
            k = 8
        else if (p <= 33 .and. r <= 4931) then
            k = 16
        else if (p > 33 .and. r > 4931) then
            k = -3
        else if (p > 33) then
            k = -1
        else
            k = -2
        end if
    end function real_kind_for

    !> SELECTED_INT_KIND(R) for sfort's INTEGER kinds, 1, 2, 4 and 8: the
    !> smallest with range r, else -1.
    pure integer function int_kind_for(r) result(k)
        integer(i8), intent(in) :: r
        if (r <= 2) then
            k = 1
        else if (r <= 4) then
            k = 2
        else if (r <= 9) then
            k = 4
        else if (r <= 18) then
            k = 8
        else
            k = -1
        end if
    end function int_kind_for

    !> SELECTED_LOGICAL_KIND(BITS) for sfort's LOGICAL kinds, 1, 2, 4 and 8
    !> (of 8, 16, 32 and 64 bits): the smallest of at least that many bits,
    !> else -1.
    pure integer function logical_kind_for(bits) result(k)
        integer(i8), intent(in) :: bits
        select case (bits)
        case (:8); k = 1
        case (9:16); k = 2
        case (17:32); k = 4
        case (33:64); k = 8
        case default; k = -1
        end select
    end function logical_kind_for

    !> The decimal text of i, as I0 writes it. Computed here rather than by an
    !> internal WRITE, which on Windows costs some microseconds in the run-time
    !> library whatever it writes; list-directed and I output use this.
    pure function int_str(i) result(s)
        integer(i8), intent(in) :: i
        character(:), allocatable :: s
        character(20) :: buf
        integer(i8) :: v
        integer :: k
        ! (Digits of the value made negative, so that -huge(i)-1 has them too.)
        v = -abs(i)
        if (i == -huge(i) - 1) v = i
        k = len(buf) + 1
        do
            k = k - 1
            buf(k:k) = achar(iachar('0') - int(mod(v, 10_i8)))
            v = v / 10
            if (v == 0) exit
        end do
        if (i < 0) then
            s = '-'//buf(k:)
        else
            s = buf(k:)
        end if
    end function int_str

    !> Leave the process with an exit status, flushing Fortran output first.
    !> C exit() avoids the STOP message that a nonzero Fortran STOP code prints.
    subroutine quit(code)
        integer, intent(in) :: code
        procedure(hook_proc), pointer :: h
        ! (Warnings of a compilation that ends otherwise, as the REPL's.)
        call flush_warnings(.true.)
        if (associated(exit_hook) .and. .not. failing) then
            h => exit_hook
            exit_hook => null()
            call h()
        end if
        flush (output_unit)
        flush (error_unit)
        call c_exit(int(code, kind=c_int))
    end subroutine quit

    !> A warning at line, col of the source (as die writes an error).
    subroutine warn(line, col, msg)
        integer, intent(in) :: line, col
        character(*), intent(in) :: msg
        character(:), allocatable :: where
        integer :: at
        call place(line, where, at)
        flush (output_unit)
        write (error_unit, '(a)') where//':'//int_str(int(at, kind=i8))//':'// &
            int_str(int(col, kind=i8))//': warning: '//msg
    end subroutine warn

    !> Warning w at line, col, if it is on: "file:line:col: warning: message
    !> [-Wname]", as gfortran writes one; an error with -Werror.
    subroutine warning(w, line, col, msg)
        integer, intent(in) :: w, line, col
        character(*), intent(in) :: msg
        character(:), allocatable :: key
        if (.not. warning_on(w)) return
        key = ' '//int_str(int(w, kind=i8))//':'//int_str(int(line, kind=i8))//':'//int_str(int(col, kind=i8))//' '
        if (.not. allocated(warned)) warned = ' '
        if (index(warned, key) > 0) return
        warned = warned//key(2:)
        if (.not. allocated(pending)) allocate (pending(16))
        if (npending == size(pending)) pending = [pending, pending]
        npending = npending + 1
        pending(npending)%line = line
        pending(npending)%col = col
        pending(npending)%error = warning_is_error(w) .or. werror_all
        if (pending(npending)%error) then
            pending(npending)%msg = msg//' [-Werror='//trim(WARNING_NAMES(w))//']'
        else
            pending(npending)%msg = msg//' [-W'//trim(WARNING_NAMES(w))//']'
        end if
    end subroutine warning

    !> Write the warnings found so far, in the order of the source; exit if
    !> one is an error (-Werror), unless only_write (before an error).
    subroutine flush_warnings(only_write)
        logical, intent(in), optional :: only_write
        type(pending_t) :: tmp
        integer :: i, j
        logical :: err
        character(:), allocatable :: where
        integer :: at
        if (npending == 0) return
        do i = 2, npending
            tmp = pending(i)
            j = i - 1
            do while (j >= 1)
                if (pending(j)%line < tmp%line .or. (pending(j)%line == tmp%line .and. pending(j)%col <= tmp%col)) &
                    exit
                pending(j + 1) = pending(j)
                j = j - 1
            end do
            pending(j + 1) = tmp
        end do
        err = .false.
        flush (output_unit)
        do i = 1, npending
            if (pending(i)%error) then
                err = .true.
                call place(pending(i)%line, where, at)
                write (error_unit, '(a)') where//':'//int_str(int(at, kind=i8))//':'// &
                    int_str(int(pending(i)%col, kind=i8))//': error: '//pending(i)%msg
            else
                call warn(pending(i)%line, pending(i)%col, pending(i)%msg)
            end if
        end do
        npending = 0
        if (present(only_write)) then
            if (only_write) return
        end if
        if (err) then
            failing = .true.
            call quit(EXIT_SOURCE_ERROR)
        end if
    end subroutine flush_warnings

    !> Whether any warning is on.
    logical function any_warnings()
        any_warnings = any(warning_on)
    end function any_warnings

    !> A -W option: -Wall, -Wextra, -Werror, -W<name>, -Wno-<name>,
    !> -Werror=<name> (which also turns it on), -Wno-error=<name>. False for
    !> an unknown name.
    logical function warning_option(opt) result(ok)
        character(*), intent(in) :: opt
        character(:), allocatable :: name
        logical :: on, err, noerr
        integer :: w
        ok = .true.
        select case (opt)
        case ('-Wall')
            warning_on = .true.
            warning_on(W_UNNAMED_OPTIONAL) = .false.
            warning_on(W_ATTRIBUTE_STATEMENT) = .false.
            warning_on(W_UNUSED_PARAMETER) = .false.
            warning_on(W_MISSING_INTENT) = .false.
            warning_on(W_UNGUARDED_OPTIONAL) = .false.
            warning_on(W_REPEATED_IF) = .false.
            warning_on(W_COULD_BE_ASSUMED_SHAPE) = .false.
            return
        case ('-Wextra')
            warning_on = .true.
            return
        case ('-Werror')
            werror_all = .true.
            return
        end select
        ok = .false.
        if (len(opt) < 3) return
        if (opt(1:2) /= '-W') return
        name = opt(3:)
        on = .true.
        err = .false.
        noerr = .false.
        if (len(name) > 9) then
            if (name(1:9) == 'no-error=') then
                noerr = .true.
                name = name(10:)
            end if
        end if
        if (.not. noerr .and. len(name) > 6) then
            if (name(1:6) == 'error=') then
                err = .true.
                name = name(7:)
            end if
        end if
        if (.not. noerr .and. .not. err .and. len(name) > 3) then
            if (name(1:3) == 'no-') then
                on = .false.
                name = name(4:)
            end if
        end if
        ! (gfortran's name for it.)
        if (name == 'unused-variable') name = 'unused'
        do w = 1, NWARN
            if (name /= trim(WARNING_NAMES(w))) cycle
            ok = .true.
            if (noerr) then
                warning_is_error(w) = .false.
            else if (err) then
                warning_on(w) = .true.
                warning_is_error(w) = .true.
            else
                warning_on(w) = on
            end if
        end do
    end function warning_option

    !> The file holding line of the source, and the line in that file.
    subroutine place(line, where, at)
        integer, intent(in) :: line
        character(:), allocatable, intent(out) :: where
        integer, intent(out) :: at
        integer :: k
        if (allocated(source_name)) then
            where = source_name
        else
            where = '<input>'
        end if
        at = line
        if (allocated(source_files)) then
            do k = size(source_files), 1, -1
                if (line >= source_files(k)%first) then
                    where = source_files(k)%name
                    at = line - source_files(k)%first + source_files(k)%local
                    exit
                end if
            end do
        end if
    end subroutine place

    !> The number, in its own file, of line of the joined source: what a
    !> message quoting a line ("declared at line 12") should give.
    integer function local_line(line) result(at)
        integer, intent(in) :: line
        character(:), allocatable :: where
        call place(line, where, at)
    end function local_line

    subroutine die(line, col, msg, code)
        integer, intent(in) :: line, col, code
        character(*), intent(in) :: msg
        character(:), allocatable :: where
        integer :: k, at
        if (allocated(source_name)) then
            where = source_name
        else
            where = '<input>'
        end if
        ! The file holding the line, and the line in that file.
        at = line
        if (allocated(source_files)) then
            do k = size(source_files), 1, -1
                if (line >= source_files(k)%first) then
                    where = source_files(k)%name
                    at = line - source_files(k)%first + source_files(k)%local
                    exit
                end if
            end do
        end if
        failing = .true.
        call flush_warnings(.true.)
        flush (output_unit)
        write (error_unit, '(a)') where//':'//int_str(int(at, kind=i8))//':'// &
            int_str(int(col, kind=i8))//': error: '//msg
        if (allocated(partial_probe)) then
            block
                integer :: u
                open (newunit=u, file=partial_probe, status='replace', action='write')
                write (u, '(i0)') line
                write (u, '(a)') where//':'//int_str(int(at, kind=i8))//': '//msg
                close (u)
            end block
        end if
        call quit(code)
    end subroutine die

end module sf_base
