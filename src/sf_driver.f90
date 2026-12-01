! SPDX-License-Identifier: MIT
! Command-line driver: read a source file, compile it to bytecode and run it.
module sf_driver
    use, intrinsic :: iso_fortran_env, only: output_unit, error_unit
    use sf_base
    use sf_parser, only: parse_source
    use sf_compiler, only: compile_program, implicit_typing
    use sf_vm, only: vm_run
    implicit none
    private
    public :: run_command_line, SFORT_VERSION

    character(*), parameter :: SFORT_VERSION = '0.1.0'

contains

    subroutine run_command_line()
        integer :: i, n, length
        character(:), allocatable :: arg, path, src
        logical :: check_only
        check_only = .false.
        path = ''
        n = command_argument_count()
        do i = 1, n
            call get_command_argument(i, length=length)
            allocate (character(length) :: arg)
            call get_command_argument(i, arg)
            select case (arg)
            case ('--help', '-h')
                call usage()
                call quit(0)
            case ('--version')
                write (output_unit, '(a)') 'sfort '//SFORT_VERSION
                call quit(0)
            case ('--check')
                check_only = .true.
            case ('--implicit-typing')
                implicit_typing = .true.
            case default
                if (arg(1:1) == '-') then
                    write (error_unit, '(a)') 'sfort: unknown option "'//arg//'"; see --help'
                    call quit(EXIT_SOURCE_ERROR)
                end if
                if (path /= '') then
                    write (error_unit, '(a)') 'sfort: only one source file is supported'
                    call quit(EXIT_SOURCE_ERROR)
                end if
                path = arg
            end select
            deallocate (arg)
        end do
        if (path == '') then
            call usage()
            call quit(EXIT_SOURCE_ERROR)
        end if
        call set_source_name(path)
        call read_source(path, src)
        call compile_program(parse_source(src))
        if (check_only) call quit(0)
        call vm_run(1, .false.)
        call quit(0)
    end subroutine run_command_line

    subroutine usage()
        write (output_unit, '(a)') 'Usage: sfort [--check] [--implicit-typing] source.f90'
        write (output_unit, '(a)') '  --check            compile only; report errors without running'
        write (output_unit, '(a)') '  --implicit-typing  allow implicit typing (by default every scope is IMPLICIT NONE)'
        write (output_unit, '(a)') '  --version          print the version'
        write (output_unit, '(a)') 'Exit status: 0 success (or the STOP code), 1 source error, 2 runtime error.'
    end subroutine usage

    ! Read the whole file, dropping a UTF-8 byte-order mark and CR characters.
    subroutine read_source(path, src)
        character(*), intent(in) :: path
        character(:), allocatable, intent(out) :: src
        integer :: unit, ios, size_bytes, i, j
        character(:), allocatable :: raw
        open (newunit=unit, file=path, access='stream', form='unformatted', status='old', &
              action='read', iostat=ios)
        if (ios /= 0) then
            write (error_unit, '(a)') 'sfort: cannot open "'//path//'"'
            call quit(EXIT_SOURCE_ERROR)
        end if
        inquire (unit=unit, size=size_bytes)
        allocate (character(max(size_bytes, 0)) :: raw)
        if (size_bytes > 0) read (unit, iostat=ios) raw
        close (unit)
        if (ios /= 0) then
            write (error_unit, '(a)') 'sfort: cannot read "'//path//'"'
            call quit(EXIT_SOURCE_ERROR)
        end if
        i = 1
        if (len(raw) >= 3) then
            if (raw(1:3) == achar(239)//achar(187)//achar(191)) i = 4
        end if
        allocate (character(len(raw)) :: src)
        j = 0
        do while (i <= len(raw))
            if (raw(i:i) /= achar(13)) then
                j = j + 1
                src(j:j) = raw(i:i)
            end if
            i = i + 1
        end do
        src = src(1:j)
        if (j > 0) then
            if (src(j:j) /= achar(10)) src = src//achar(10)
        end if
    end subroutine read_source

end module sf_driver
