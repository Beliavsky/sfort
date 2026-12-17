! SPDX-License-Identifier: MIT
!> Kinds, diagnostics and process exit shared by every sfort component.
module sf_base
    use, intrinsic :: iso_fortran_env, only: int32, int64, real32, real64, real128, output_unit, error_unit
    use, intrinsic :: iso_c_binding, only: c_int
    implicit none
    private
    public :: add_fixed_range, fixed_line, SFORT_VERSION

    !> sfort's version (--version, and COMPILER_VERSION of ISO_FORTRAN_ENV).
    character(*), parameter :: SFORT_VERSION = '0.1.0'
    public :: i4, i8, sp, dp, qp, lower, int_str, object_of, handle_owner, die, warn, quit, source_name, set_source_name, add_source_file, &
              EXIT_SOURCE_ERROR, EXIT_RUNTIME_ERROR, exit_hook, failing, hook_proc, place
    public :: real_kind_for, int_kind_for, logical_kind_for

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

    interface
        subroutine c_exit(status) bind(c, name='exit')
            import :: c_int
            integer(c_int), value :: status
        end subroutine c_exit
    end interface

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

    function int_str(i) result(s)
        integer(i8), intent(in) :: i
        character(:), allocatable :: s
        character(24) :: buf
        write (buf, '(i0)') i
        s = trim(buf)
    end function int_str

    !> Leave the process with an exit status, flushing Fortran output first.
    !> C exit() avoids the STOP message that a nonzero Fortran STOP code prints.
    subroutine quit(code)
        integer, intent(in) :: code
        procedure(hook_proc), pointer :: h
        if (associated(exit_hook) .and. .not. failing) then
            h => exit_hook
            exit_hook => null()
            call h()
        end if
        flush (output_unit)
        flush (error_unit)
        call c_exit(int(code, c_int))
    end subroutine quit

    !> Report "file:line:col: error: message" on standard error and exit.
    !> A warning at line, col of the source (as die writes an error).
    subroutine warn(line, col, msg)
        integer, intent(in) :: line, col
        character(*), intent(in) :: msg
        character(:), allocatable :: where
        integer :: at
        call place(line, where, at)
        flush (output_unit)
        write (error_unit, '(a)') where//':'//int_str(int(at, i8))//':'// &
            int_str(int(col, i8))//': warning: '//msg
    end subroutine warn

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
        flush (output_unit)
        write (error_unit, '(a)') where//':'//int_str(int(at, i8))//':'// &
            int_str(int(col, i8))//': error: '//msg
        call quit(code)
    end subroutine die

end module sf_base
