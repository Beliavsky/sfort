! SPDX-License-Identifier: MIT
! Command-line driver: read a source file, compile it to bytecode and run it.
module sf_driver
    use, intrinsic :: iso_fortran_env, only: output_unit, error_unit
    use sf_base
    use sf_parser, only: parse_source
    use sf_compiler, only: compile_program, implicit_typing, repl_skip_line, repl_storage, add_native_module
    use sf_native, only: scan_native, native_verbose, make_dir, cache_dir, get_env, windows, sep, show_file, hash_hex
    use sf_typing, only: type_file
    use sf_emit_fortran, only: emit_fortran, dump_types
    use sf_vm, only: vm_run, program_name, program_args, repl_names, repl_isarr, repl_bank, repl_id, repl_kind, repl_restore_file, repl_save, &
                     repl_show
    use sf_bytecode, only: string_t, prog
    use sf_format, only: strip_output, discard_output
    use sf_repl, only: repl_main
    use sf_preproc, only: cpp_reset, cpp_define, cpp_undef, cpp_line, cpp_begin_file, cpp_end_file
    implicit none
    private
    public :: run_command_line, SFORT_VERSION

    character(*), parameter :: SFORT_VERSION = '0.1.0'

    ! --no-native: modules marked !$sfort native are interpreted.
    logical :: no_native = .false.

    ! The Fortran backend: --emit-fortran writes the generated source (to -o
    ! or standard output); --compile builds an executable from it with fc
    ! (--fc, or SFORT_FC; gfortran by default).
    logical :: emit_only = .false., compile_exe = .false., keep_generated = .false., want_types = .false.
    character(:), allocatable :: out_path, fc_name

    ! A REPL step: where to save the state when the program stops; where to
    ! write the compile and run times ('' for nowhere), and the clock.
    character(:), allocatable :: step_state_out, step_time_file

    ! The preprocessor: cpp_mode 1 for -cpp, -1 for -nocpp, 0 to preprocess
    ! the files gfortran preprocesses (.F90, .F, ...); the -D and -U options
    ! in order ("D" or "U" then the text); the -I directories.
    integer :: cpp_mode = 0
    type(string_t), allocatable :: cpp_opts(:), inc_dirs(:)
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
            case ('-cpp')
                cpp_mode = 1
            case ('-nocpp')
                cpp_mode = -1
            case ('-D', '-U', '-I')
                if (i == n) then
                    write (error_unit, '(a)') 'sfort: '//arg//' needs a value'
                    call quit(EXIT_SOURCE_ERROR)
                end if
                block
                    character(:), allocatable :: v
                    integer :: ln
                    call get_command_argument(i + 1, length=ln)
                    allocate (character(ln) :: v)
                    call get_command_argument(i + 1, v)
                    call add_cpp_option(arg(2:2), v)
                end block
                i = i + 1
            case ('--emit-fortran')
                emit_only = .true.
            case ('--compile')
                compile_exe = .true.
            case ('--keep-generated')
                keep_generated = .true.
            case ('--dump-types')
                want_types = .true.
            case ('-o', '--fc')
                if (i == n) then
                    write (error_unit, '(a)') 'sfort: '//arg//' needs a value'
                    call quit(EXIT_SOURCE_ERROR)
                end if
                block
                    character(:), allocatable :: v
                    integer :: ln
                    call get_command_argument(i + 1, length=ln)
                    allocate (character(ln) :: v)
                    call get_command_argument(i + 1, v)
                    if (arg == '-o') then
                        out_path = v
                    else
                        fc_name = v
                    end if
                end block
                i = i + 1
            case default
                if (len(arg) > 2) then
                    if (arg(1:2) == '-D' .or. arg(1:2) == '-U' .or. arg(1:2) == '-I') then
                        call add_cpp_option(arg(2:2), arg(3:))
                        deallocate (arg)
                        cycle
                    end if
                end if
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
        if (emit_only .or. compile_exe .or. want_types) then
            call backend(paths(1)%s, src)
            call quit(0)
        end if
        call register_native(src)
        call compile_program(parse_source(src))
        if (dump) call dump_bytecode()
        if (check_only) call quit(0)
        call vm_run(1, .false.)
        call quit(0)
    end subroutine run_command_line

    ! The Fortran backend. The program is first compiled to bytecode, which
    ! reports any error as running it would; the tree the backend uses is a
    ! second parse, since compiling rewrites the tree it compiles.
    subroutine backend(srcname, src)
        character(*), intent(in) :: srcname, src
        integer :: root
        character(:), allocatable :: text, summary
        call register_native(src)
        call compile_program(parse_source(src))
        root = parse_source(src)
        call type_file(root)
        if (want_types) call dump_types(error_unit)
        call emit_fortran(root, src, srcname, text, summary)
        if (native_verbose) write (error_unit, '(a)', advance='no') summary
        if (compile_exe) then
            call build_executable(srcname, text)
        else if (emit_only) then
            if (allocated(out_path)) then
                call write_text(out_path, text)
            else
                write (output_unit, '(a)', advance='no') text
            end if
        end if
    end subroutine backend

    ! --compile: the generated source compiled with fc into the executable
    ! (-o, or the source's name without its extension). The source and the
    ! compiler's module files go to a build directory under the native
    ! modules' cache, removed after a successful build; --keep-generated
    ! writes the source beside the executable instead, as name.sfort.f90.
    subroutine build_executable(srcname, text)
        character(*), intent(in) :: srcname, text
        character(:), allocatable :: exe, dir, gen, log, cmd, flags
        integer :: es, cs, k
        if (allocated(out_path)) then
            exe = out_path
        else
            exe = srcname
            k = index(exe, '.', back=.true.)
            if (k > max(index(exe, '/', back=.true.), index(exe, '\', back=.true.)) + 1) exe = exe(1:k - 1)
            if (windows()) exe = exe//'.exe'
        end if
        if (.not. allocated(fc_name)) call get_env('SFORT_FC', 'gfortran', fc_name)
        call get_env('SFORT_FC_FLAGS', '-O2', flags)
        dir = cache_dir()//sep()//'build_'//hash_hex(text//fc_name//flags)
        call make_dir(dir)
        if (keep_generated) then
            gen = exe
            k = index(gen, '.exe', back=.true.)
            if (k > 0 .and. k == len(gen) - 3) gen = gen(1:k - 1)
            gen = gen//'.sfort.f90'
            call write_text(gen, text)
        end if
        call write_text(dir//sep()//'program.f90', text)
        log = dir//sep()//'build.log'
        ! (Built in dir, where gfortran finds the modules of the program
        ! itself, not stale ones of the same names in the current
        ! directory, which it searches first; then moved to exe.
        ! -fcoarray=single: coarray units are copied as written, and run on
        ! one image, as sfort runs them.)
        if (windows()) then
            cmd = 'cd /d "'//dir//'" && '
        else
            cmd = 'cd "'//dir//'" && '
        end if
        cmd = cmd//fc_name//' '//flags//' -ffree-line-length-none -fcoarray=single -o program.exe program.f90 '// &
              '> build.log 2>&1'
        if (native_verbose) write (error_unit, '(a)') 'sfort: '//cmd
        if (windows()) cmd = '"'//cmd//'"'
        call execute_command_line(cmd, exitstat=es, cmdstat=cs)
        if (cs /= 0 .or. es /= 0) then
            if (.not. keep_generated) gen = dir//sep()//'program.f90'
            write (error_unit, '(a)') 'sfort: '//fc_name//' could not compile the generated source '//gen// &
                '; its messages follow'
            call show_file(log)
            call quit(EXIT_SOURCE_ERROR)
        end if
        if (windows()) then
            cmd = 'move /y "'//dir//sep()//'program.exe" "'//exe//'" > nul'
        else
            cmd = 'mv -f "'//dir//sep()//'program.exe" "'//exe//'"'
        end if
        call execute_command_line(cmd, exitstat=es, cmdstat=cs)
        if (cs /= 0 .or. es /= 0) then
            write (error_unit, '(a)') 'sfort: cannot write the executable '//exe
            call quit(EXIT_SOURCE_ERROR)
        end if
        ! (Kept after a failure, for its messages and source; removed now.)
        if (windows()) then
            cmd = 'rmdir /s /q "'//dir//'"'
        else
            cmd = 'rm -rf "'//dir//'"'
        end if
        call execute_command_line(cmd, exitstat=es, cmdstat=cs)
    end subroutine build_executable

    subroutine write_text(path, text)
        character(*), intent(in) :: path, text
        integer :: u, ios
        open (newunit=u, file=path, status='replace', action='write', access='stream', form='unformatted', &
              iostat=ios)
        if (ios /= 0) then
            write (error_unit, '(a)') 'sfort: cannot write "'//path//'"'
            call quit(EXIT_SOURCE_ERROR)
        end if
        write (u) text
        close (u)
    end subroutine write_text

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
        write (output_unit, '(a)') '  -cpp, -nocpp       preprocess (#if, #define, ...) every file, or none (by default'
        write (output_unit, '(a)') '                     .F90, .F and the other suffixes gfortran preprocesses)'
        write (output_unit, '(a)') '  -DNAME[=VALUE]     define a preprocessor macro; -UNAME undefines one'
        write (output_unit, '(a)') '  -Idir              look for #include and INCLUDE files in dir too'
        write (output_unit, '(a)') '  --emit-fortran     write Fortran generated from the program (to -o file, or standard output)'
        write (output_unit, '(a)') '  --compile          build an executable (-o file) from the generated Fortran with gfortran'
        write (output_unit, '(a)') '                     (--fc compiler or SFORT_FC; flags from SFORT_FC_FLAGS, default -O2)'
        write (output_unit, '(a)') '  --keep-generated   with --compile, keep the generated source as name.sfort.f90'
        write (output_unit, '(a)') '  --dump-types       write the type of each expression to standard error (for developing sfort)'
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
    subroutine add_cpp_option(what, v)
        character(*), intent(in) :: what, v
        if (.not. allocated(cpp_opts)) allocate (cpp_opts(0), inc_dirs(0))
        if (what == 'I') then
            inc_dirs = [inc_dirs, string_t(v)]
        else
            cpp_opts = [cpp_opts, string_t(what//v)]
        end if
    end subroutine add_cpp_option

    ! Whether to preprocess file path: with -cpp, or for the suffixes
    ! gfortran preprocesses.
    logical function preprocessed(path)
        character(*), intent(in) :: path
        integer :: k
        preprocessed = cpp_mode == 1
        if (cpp_mode /= 0) return
        k = index(path, '.', back=.true.)
        if (k == 0) return
        select case (path(k + 1:))
        case ('F', 'FOR', 'FTN', 'FPP', 'fpp', 'F90', 'F95', 'F03', 'F08', 'F18', 'F23')
            preprocessed = .true.
        end select
    end function preprocessed

    subroutine read_sources(paths, src)
        type(string_t), intent(in) :: paths(:)
        character(:), allocatable, intent(out) :: src
        integer :: k, line, j
        src = ''
        line = 1
        call set_source_name(paths(1)%s)
        if (.not. allocated(cpp_opts)) allocate (cpp_opts(0), inc_dirs(0))
        do k = 1, size(paths)
            if (preprocessed(paths(k)%s)) then
                ! (Each file starts with only the predefined and -D macros, as
                ! gfortran compiles each file by itself.)
                call cpp_reset()
                do j = 1, size(cpp_opts)
                    if (cpp_opts(j)%s(1:1) == 'D') then
                        call cpp_define(cpp_opts(j)%s(2:))
                    else
                        call cpp_undef(cpp_opts(j)%s(2:))
                    end if
                end do
                call add_file(paths(k)%s, src, line, [string_t(paths(k)%s)], 1)
            else
                call add_file(paths(k)%s, src, line, [string_t(paths(k)%s)], 0)
            end if
        end do
    end subroutine read_sources

    ! Append the text of file path to src, line being the line of the text
    ! where it starts; INCLUDE lines are replaced by the files they name.
    ! stack holds the files being included, to catch one that includes itself.
    ! mode: 1 preprocessed (#include lines are replaced too), 2 a file an
    ! INCLUDE line of a preprocessed file names, which gfortran does not
    ! preprocess, 0 neither.
    recursive subroutine add_file(path, src, line, stack, mode)
        character(*), intent(in) :: path
        character(:), allocatable, intent(inout) :: src
        integer, intent(inout) :: line
        type(string_t), intent(in) :: stack(:)
        integer, intent(in) :: mode
        character(:), allocatable :: text, name, full
        integer :: i, j, local, chunk, col, k
        logical :: exists
        call read_source(path, text)
        call add_source_file(path, line, 1)
        if (mode == 1) then
            call add_preprocessed(path, text, src, line, stack)
            return
        end if
        local = 0
        chunk = 1
        i = 1
        do while (i <= len(text))
            j = index(text(i:), achar(10))
            if (j == 0) j = len(text) - i + 2
            j = i + j - 1
            local = local + 1
            if (mode == 2 .and. j > i) then
                k = verify(text(i:j - 1), ' '//achar(9))
                if (k > 0) then
                    if (text(i + k - 1:i + k - 1) == '#') call die(line, k, 'a file named by INCLUDE is not '// &
                                                                   'preprocessed (gfortran ignores this line); '// &
                                                                   'use #include', EXIT_SOURCE_ERROR)
                end if
            end if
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
                call add_file(full, src, line, [stack, string_t(full)], mode)
                call add_source_file(path, line, local + 1)
                chunk = j + 1
            else
                line = line + 1
            end if
            i = j + 1
        end do
        src = src//text(chunk:)
    end subroutine add_file

    ! add_file for a preprocessed file, of text: each line through the
    ! preprocessor, #include and INCLUDE lines replaced by their files.
    recursive subroutine add_preprocessed(path, text, src, line, stack)
        character(*), intent(in) :: path, text
        character(:), allocatable, intent(inout) :: src
        integer, intent(inout) :: line
        type(string_t), intent(in) :: stack(:)
        character(:), allocatable :: buf, out, inc, name, full
        integer :: i, j, local, nbuf, col, d, kind
        d = cpp_begin_file()
        allocate (character(len(text) + 1024) :: buf)
        nbuf = 0
        local = 0
        i = 1
        do while (i <= len(text))
            j = index(text(i:), achar(10))
            if (j == 0) j = len(text) - i + 2
            j = i + j - 1
            local = local + 1
            call cpp_line(text(i:j - 1), line, local, path, out, inc)
            kind = 0
            if (len(inc) > 0) then
                kind = 1
                name = inc
                col = 1
            else if (include_line(out, name, col)) then
                kind = 2
            end if
            if (kind > 0) then
                src = src//buf(1:nbuf)
                nbuf = 0
                full = find_include(name, path, stack(1)%s, line, col)
                call add_file(full, src, line, [stack, string_t(full)], kind)
                call add_source_file(path, line, local + 1)
            else
                call put(out//achar(10))
                line = line + 1
            end if
            i = j + 1
        end do
        call cpp_end_file(d)
        src = src//buf(1:nbuf)
    contains
        subroutine put(s)
            character(*), intent(in) :: s
            character(:), allocatable :: tmp
            if (nbuf + len(s) > len(buf)) then
                allocate (character(2*len(buf) + len(s)) :: tmp)
                tmp(1:nbuf) = buf(1:nbuf)
                call move_alloc(tmp, buf)
            end if
            buf(nbuf + 1:nbuf + len(s)) = s
            nbuf = nbuf + len(s)
        end subroutine put

        ! The file to read for an INCLUDE or #include of name: where an
        ! INCLUDE looks, then in the -I directories.
        function find_include(name, from, main, line, col) result(full)
            character(*), intent(in) :: name, from, main
            integer, intent(in) :: line, col
            character(:), allocatable :: full
            logical :: exists
            integer :: k
            full = included_path(name, from, main)
            inquire (file=full, exist=exists)
            if (.not. exists) then
                do k = 1, size(inc_dirs)
                    inquire (file=inc_dirs(k)%s//'/'//name, exist=exists)
                    if (exists) then
                        full = inc_dirs(k)%s//'/'//name
                        exit
                    end if
                end do
            end if
            if (.not. exists) call die(line, col, 'cannot find the include file "'//name//'"', EXIT_SOURCE_ERROR)
            do k = 1, size(stack)
                if (stack(k)%s == full) call die(line, col, 'the include file "'//name//'" includes itself', &
                                                 EXIT_SOURCE_ERROR)
            end do
            if (size(stack) > 64) call die(line, col, 'include files are nested too deeply', EXIT_SOURCE_ERROR)
        end function find_include
    end subroutine add_preprocessed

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
