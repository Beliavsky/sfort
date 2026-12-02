! SPDX-License-Identifier: MIT
! Command-line driver: read a source file, compile it to bytecode and run it.
module sf_driver
    use, intrinsic :: iso_fortran_env, only: output_unit, error_unit
    use sf_base
    use sf_parser, only: parse_source
    use sf_compiler, only: compile_program, implicit_typing, repl_skip_line, repl_storage, add_native_module
    use sf_native, only: scan_native, native_verbose
    use sf_vm, only: vm_run, program_name, program_args, repl_names, repl_isarr, repl_bank, repl_id, repl_kind, repl_restore_file, repl_save, &
                     repl_show
    use sf_bytecode, only: string_t, prog
    use sf_format, only: strip_output, discard_output
    use sf_repl, only: repl_main
    implicit none
    private
    public :: run_command_line, SFORT_VERSION

    character(*), parameter :: SFORT_VERSION = '0.1.0'

    ! --no-native: modules marked !$sfort native are interpreted.
    logical :: no_native = .false.

    ! A REPL step: where to save the state when the program stops; where to
    ! write the compile and run times ('' for nowhere), and the clock.
    character(:), allocatable :: step_state_out, step_time_file
    integer(i8) :: clock_rate = 1, clock_start = 0, clock_compiled = 0

contains

    subroutine run_command_line()
        integer :: i, n, length
        character(:), allocatable :: arg, src, prompt
        type(string_t), allocatable :: paths(:)
        logical :: check_only, nologo, dump
        check_only = .false.
        dump = .false.
        nologo = .false.
        prompt = '> '
        allocate (paths(0))
        n = command_argument_count()
        i = 0
        do while (i < n)
            i = i + 1
            call get_command_argument(i, length=length)
            allocate (character(length) :: arg)
            call get_command_argument(i, arg)
            select case (arg)
            case ('--repl-step')
                call repl_step(i + 1, n)
            case ('--nologo')
                nologo = .true.
            case ('--prompt')
                if (i == n) then
                    write (error_unit, '(a)') 'sfort: --prompt needs the prompt text'
                    call quit(EXIT_SOURCE_ERROR)
                end if
                i = i + 1
                deallocate (arg)
                call get_command_argument(i, length=length)
                allocate (character(length) :: arg)
                call get_command_argument(i, arg)
                prompt = arg
            case ('--help', '-h')
                call usage()
                call quit(0)
            case ('--version')
                write (output_unit, '(a)') 'sfort '//SFORT_VERSION
                call quit(0)
            case ('--check')
                check_only = .true.
            case ('--dump')
                dump = .true.
            case ('--no-native')
                no_native = .true.
            case ('--verbose')
                native_verbose = .true.
            case ('--')
                ! The rest are the program's arguments.
                allocate (program_args(n - i))
                block
                    integer :: ln, k
                    do k = i + 1, n
                        call get_command_argument(k, length=ln)
                        allocate (character(ln) :: program_args(k - i)%s)
                        call get_command_argument(k, program_args(k - i)%s)
                    end do
                end block
                deallocate (arg)
                exit
            case ('--implicit-typing')
                implicit_typing = .true.
            case default
                if (arg(1:1) == '-') then
                    write (error_unit, '(a)') 'sfort: unknown option "'//arg//'"; see --help'
                    call quit(EXIT_SOURCE_ERROR)
                end if
                if (arg(1:1) == '@') then
                    call read_manifest(arg(2:), paths)
                else
                    paths = [paths, string_t(arg)]
                end if
            end select
            deallocate (arg)
        end do
        if (size(paths) == 0) then
            ! No source file: the interactive REPL.
            call repl_main(implicit_typing, nologo, prompt)
        end if
        program_name = paths(1)%s
        if (.not. allocated(program_args)) allocate (program_args(0))
        call read_sources(paths, src)
        call register_native(src)
        call compile_program(parse_source(src))
        if (dump) call dump_bytecode()
        if (check_only) call quit(0)
        call vm_run(1, .false.)
        call quit(0)
    end subroutine run_command_line

    ! Modules marked "!$sfort native" in the source (none with --no-native).
    subroutine register_native(src)
        character(*), intent(in) :: src
        type(string_t), allocatable :: names(:), prefixes(:), bodies(:), tails(:)
        integer :: k
        if (no_native) return
        call scan_native(src, names, prefixes, bodies, tails)
        do k = 1, size(names)
            call add_native_module(names(k)%s, prefixes(k)%s//bodies(k)%s, tails(k)%s)
        end do
    end subroutine register_native

    ! --dump: the bytecode, one instruction a line (for developing sfort).
    subroutine dump_bytecode()
        integer :: i
        do i = 1, prog%nc
            write (error_unit, '(i6,a,i4,5i8,a,i0)') i, ':', prog%op(i), prog%d(i), prog%a(i), prog%b(i), &
                prog%c(i), prog%k(i), '  line ', prog%line(i)
        end do
    end subroutine dump_bytecode

    subroutine usage()
        write (output_unit, '(a)') 'Usage: sfort [--check] [--implicit-typing] [--no-native] [--verbose] source.f90|@list.txt ...'
        write (output_unit, '(a)') '       sfort [--implicit-typing] [--nologo] [--prompt text]   (the REPL)'
        write (output_unit, '(a)') '  @list.txt          read the source files, in compilation order, from list.txt'
        write (output_unit, '(a)') '  --check            compile only; report errors without running'
        write (output_unit, '(a)') '  --dump             write the bytecode to standard error (for developing sfort)'
        write (output_unit, '(a)') '  --no-native        interpret modules marked !$sfort native instead of compiling them'
        write (output_unit, '(a)') '  --verbose          report on standard error how native modules are built or loaded'
        write (output_unit, '(a)') '  --implicit-typing  allow implicit typing (by default every scope is IMPLICIT NONE)'
        write (output_unit, '(a)') '  --version          print the version'
        write (output_unit, '(a)') 'Exit status: 0 success (or the STOP code), 1 source error, 2 runtime error.'
    end subroutine usage

    ! A step of the REPL, in a child process: arguments k.. are the program
    ! file, the state to restore and the state to save ('-' for none), the
    ! line from which statements run, the mode (run, query, vars, shapes or
    ! sizes) and, for vars, the names to show.
    subroutine repl_step(k, n)
        integer, intent(in) :: k, n
        character(:), allocatable :: a(:), src, mode
        type(string_t), allocatable :: names(:)
        integer :: i, skip, ios, what
        if (n - k + 1 < 5) then
            write (error_unit, '(a)') 'sfort: --repl-step needs 5 arguments'
            call quit(EXIT_SOURCE_ERROR)
        end if
        allocate (character(4096) :: a(n - k + 1))
        do i = k, n
            call get_command_argument(i, a(i - k + 1))
        end do
        read (a(4), *, iostat=ios) skip
        mode = trim(a(5))
        step_time_file = ''
        if (mode /= 'vars' .and. mode /= 'shapes' .and. mode /= 'sizes' .and. size(a) >= 6) &
            step_time_file = trim(a(6))
        call system_clock(clock_start, clock_rate)
        call set_source_name('repl')
        call read_source(trim(a(1)), src)
        repl_skip_line = skip
        call register_native(src)
        call compile_program(parse_source(src))
        call repl_storage(repl_names, repl_isarr, repl_bank, repl_id, repl_kind)
        if (trim(a(2)) /= '-') repl_restore_file = trim(a(2))
        if (mode == 'run' .or. mode == 'quiet' .or. mode == 'query') then
            strip_output = mode == 'query'
            discard_output = mode == 'quiet'
            step_state_out = trim(a(3))
            exit_hook => save_step
            call system_clock(clock_compiled)
            call vm_run(1, .false.)
            call quit(0)
        end if
        ! Showing values: nothing runs.
        call vm_run(1, .false.)
        allocate (names(n - k + 1 - 5))
        do i = 1, size(names)
            names(i)%s = trim(a(5 + i))
        end do
        what = 0
        if (mode == 'shapes') what = 1
        if (mode == 'sizes') what = 2
        call repl_show(names, what)
        call quit(0)
    end subroutine repl_step

    ! At the end of a step (normal, or STOP): the times, then the state.
    subroutine save_step()
        integer(i8) :: clock_end
        integer :: u
        call system_clock(clock_end)
        if (len(step_time_file) > 0) then
            open (newunit=u, file=step_time_file, status='replace', action='write')
            write (u, '(es24.16, 1x, es24.16)') real(clock_compiled - clock_start, dp)/real(clock_rate, dp), &
                real(clock_end - clock_compiled, dp)/real(clock_rate, dp)
            close (u)
        end if
        if (step_state_out /= '-') call repl_save(step_state_out)
    end subroutine save_step

    ! @manifest: a file listing source files in compilation order, one a line,
    ! appended to paths. Blank lines and lines starting with # or ! are
    ! ignored; a relative path is relative to the manifest's directory.
    subroutine read_manifest(manifest, paths)
        character(*), intent(in) :: manifest
        type(string_t), allocatable, intent(inout) :: paths(:)
        character(:), allocatable :: text, dir, item
        integer :: i, j, k, line, found
        logical :: exists
        if (len(manifest) == 0) then
            write (error_unit, '(a)') 'sfort: "@" must be followed by the name of a file listing the sources'
            call quit(EXIT_SOURCE_ERROR)
        end if
        inquire (file=manifest, exist=exists)
        if (.not. exists) then
            write (error_unit, '(a)') 'sfort: cannot open the list of source files "'//manifest//'"'
            call quit(EXIT_SOURCE_ERROR)
        end if
        call read_source(manifest, text)
        dir = ''
        do k = len(manifest), 1, -1
            if (manifest(k:k) == '/' .or. manifest(k:k) == '\') then
                dir = manifest(1:k)
                exit
            end if
        end do
        found = 0
        line = 0
        i = 1
        do while (i <= len(text))
            j = index(text(i:), achar(10))
            if (j == 0) then
                j = len(text) + 1
            else
                j = i + j - 1
            end if
            line = line + 1
            item = trim(adjustl(replace_tabs(text(i:j - 1))))
            i = j + 1
            if (len(item) == 0) cycle
            if (item(1:1) == '#' .or. item(1:1) == '!') cycle
            if (item(1:1) == '@') then
                write (error_unit, '(a,i0,a)') manifest//':', line, ': a list of source files cannot name another list'
                call quit(EXIT_SOURCE_ERROR)
            end if
            if (.not. absolute(item)) item = dir//item
            inquire (file=item, exist=exists)
            if (.not. exists) then
                write (error_unit, '(a,i0,a)') manifest//':', line, ': cannot find source file "'//item//'"'
                call quit(EXIT_SOURCE_ERROR)
            end if
            paths = [paths, string_t(item)]
            found = found + 1
        end do
        if (found == 0) then
            write (error_unit, '(a)') 'sfort: "'//manifest//'" lists no source files'
            call quit(EXIT_SOURCE_ERROR)
        end if
    contains
        function replace_tabs(t) result(r)
            character(*), intent(in) :: t
            character(len(t)) :: r
            integer :: m
            r = t
            do m = 1, len(r)
                if (r(m:m) == achar(9)) r(m:m) = ' '
            end do
        end function replace_tabs
        logical function absolute(p)
            character(*), intent(in) :: p
            absolute = p(1:1) == '/' .or. p(1:1) == '\'
            if (len(p) >= 2) absolute = absolute .or. p(2:2) == ':'
        end function absolute
    end subroutine read_manifest

    ! The program is the source files in the order given, as one text; the
    ! lines where each starts are recorded so that messages name the file.
    subroutine read_sources(paths, src)
        type(string_t), intent(in) :: paths(:)
        character(:), allocatable, intent(out) :: src
        integer :: k, line
        src = ''
        line = 1
        call set_source_name(paths(1)%s)
        do k = 1, size(paths)
            call add_file(paths(k)%s, src, line, [string_t(paths(k)%s)])
        end do
    end subroutine read_sources

    ! Append the text of file path to src, line being the line of the text
    ! where it starts; INCLUDE lines are replaced by the files they name.
    ! stack holds the files being included, to catch one that includes itself.
    recursive subroutine add_file(path, src, line, stack)
        character(*), intent(in) :: path
        character(:), allocatable, intent(inout) :: src
        integer, intent(inout) :: line
        type(string_t), intent(in) :: stack(:)
        character(:), allocatable :: text, name, full
        integer :: i, j, local, chunk, col, k
        logical :: exists
        call read_source(path, text)
        call add_source_file(path, line, 1)
        local = 0
        chunk = 1
        i = 1
        do while (i <= len(text))
            j = index(text(i:), achar(10))
            if (j == 0) j = len(text) - i + 2
            j = i + j - 1
            local = local + 1
            if (include_line(text(i:j - 1), name, col)) then
                src = src//text(chunk:i - 1)
                full = included_path(name, path, stack(1)%s)
                inquire (file=full, exist=exists)
                if (.not. exists) call die(line, col, 'cannot find the INCLUDE file "'//name//'"', EXIT_SOURCE_ERROR)
                do k = 1, size(stack)
                    if (stack(k)%s == full) call die(line, col, 'the INCLUDE file "'//name//'" includes itself', &
                                                     EXIT_SOURCE_ERROR)
                end do
                if (size(stack) > 64) call die(line, col, 'INCLUDE files are nested too deeply', EXIT_SOURCE_ERROR)
                call add_file(full, src, line, [stack, string_t(full)])
                call add_source_file(path, line, local + 1)
                chunk = j + 1
            else
                line = line + 1
            end if
            i = j + 1
        end do
        src = src//text(chunk:)
    end subroutine add_file

    ! Whether s is an INCLUDE line, INCLUDE 'name' (or "name") alone on the
    ! line, perhaps with a comment; col is the column of INCLUDE.
    logical function include_line(s, name, col) result(yes)
        character(*), intent(in) :: s
        character(:), allocatable, intent(out) :: name
        integer, intent(out) :: col
        character(:), allocatable :: rest
        character(1) :: q
        integer :: i
        yes = .false.
        name = ''
        col = verify(s, ' '//achar(9))
        if (col == 0) return
        if (len(s) - col + 1 < 8) return
        if (lower(s(col:col + 6)) /= 'include') return
        rest = adjustl(s(col + 7:))
        if (len_trim(rest) == 0) return
        q = rest(1:1)
        if (q /= "'" .and. q /= '"') return
        i = 2
        do
            if (i > len(rest)) return
            if (rest(i:i) == q) then
                if (i < len(rest)) then
                    if (rest(i + 1:i + 1) == q) then
                        name = name//q
                        i = i + 2
                        cycle
                    end if
                end if
                exit
            end if
            name = name//rest(i:i)
            i = i + 1
        end do
        rest = adjustl(rest(i + 1:))
        if (len_trim(rest) > 0) then
            if (rest(1:1) /= '!') return
        end if
        yes = len(name) > 0
    end function include_line

    ! The file an INCLUDE names: in the directory of the including file, then
    ! in that of the source file given to sfort (where gfortran looks), then
    ! as given (relative to the current directory).
    function included_path(name, from, main) result(p)
        character(*), intent(in) :: name, from, main
        character(:), allocatable :: p
        p = in_dir_of(from)
        if (p == name) p = in_dir_of(main)
    contains
        function in_dir_of(f) result(q)
            character(*), intent(in) :: f
            character(:), allocatable :: q
            integer :: k
            logical :: exists
            q = name
            if (name(1:1) == '/' .or. name(1:1) == '\') return
            if (len(name) >= 2) then
                if (name(2:2) == ':') return
            end if
            do k = len(f), 1, -1
                if (f(k:k) == '/' .or. f(k:k) == '\') then
                    inquire (file=f(1:k)//name, exist=exists)
                    if (exists) q = f(1:k)//name
                    return
                end if
            end do
        end function in_dir_of
    end function included_path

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
