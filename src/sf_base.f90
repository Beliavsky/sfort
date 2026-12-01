! SPDX-License-Identifier: MIT
! Kinds, diagnostics and process exit shared by every sfort component.
module sf_base
    use, intrinsic :: iso_fortran_env, only: int32, int64, real32, real64, output_unit, error_unit
    use, intrinsic :: iso_c_binding, only: c_int
    implicit none
    private
    public :: i4, i8, sp, dp, lower, int_str, die, quit, source_name, set_source_name, &
              EXIT_SOURCE_ERROR, EXIT_RUNTIME_ERROR, exit_hook, failing, hook_proc

    integer, parameter :: i4 = int32, i8 = int64, sp = real32, dp = real64
    integer, parameter :: EXIT_SOURCE_ERROR = 1, EXIT_RUNTIME_ERROR = 2

    character(:), allocatable :: source_name

    ! Called (once) when the process ends normally, as by STOP; not after an
    ! error, which sets failing. The REPL saves its state here.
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

contains

    subroutine set_source_name(name)
        character(*), intent(in) :: name
        source_name = name
    end subroutine set_source_name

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

    function int_str(i) result(s)
        integer(i8), intent(in) :: i
        character(:), allocatable :: s
        character(24) :: buf
        write (buf, '(i0)') i
        s = trim(buf)
    end function int_str

    ! Leave the process with an exit status, flushing Fortran output first.
    ! C exit() avoids the STOP message that a nonzero Fortran STOP code prints.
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

    ! Report "file:line:col: error: message" on standard error and exit.
    subroutine die(line, col, msg, code)
        integer, intent(in) :: line, col, code
        character(*), intent(in) :: msg
        character(:), allocatable :: where
        if (allocated(source_name)) then
            where = source_name
        else
            where = '<input>'
        end if
        failing = .true.
        flush (output_unit)
        write (error_unit, '(a)') where//':'//int_str(int(line, i8))//':'// &
            int_str(int(col, i8))//': error: '//msg
        call quit(code)
    end subroutine die

end module sf_base
