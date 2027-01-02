! SPDX-License-Identifier: MIT
!> Command-line driver: read a source file, compile it to bytecode and run it.
module sf_driver
    use, intrinsic :: iso_fortran_env, only: output_unit, error_unit
    use sf_base
    use sf_parser, only: parse_source
    use sf_std, only: std_set, std_level, std_name
    use sf_compiler, only: compile_program, skip_unreached, implicit_typing, complex_as_real, allow_undefined, repl_skip_line, repl_storage, repl_module_listing, add_native_module, &
        probe_name, probe_decl, &
                           native_probe, native_external, name_t
    use sf_native, only: scan_native, native_verbose, make_dir, cache_dir, get_env, windows, sep, show_file, hash_hex, process_tag, &
                         build_libraries
    use sf_typing, only: type_file, typing_implicit, typing_undefined, dp_kinds
    use sf_emit_fortran, only: emit_fortran, dump_types, external_modules, keep_unused, use_specifics, keep_goto, keep_common, &
                               keep_if_chains, keep_sections, keep_allocates, keep_blank_writes, keep_intrinsic_args, &
                               keep_external, partial_head, partial_tail, module_name_opt, lib_module_t, lib_modules, use_interfaces, no_pure, &
                               intent_level, proc_iface_level, inone_external, &
                               elemental_level, join_elements, default_private, keep_rules, keep_specific, keep_results, share_constants, named_constants, rename_intrinsics, sentence_comments, no_comments, spaced_products, simple_notes, keep_stmt_fns, error_stop, one_line_ifs, keep_relations, assumed_shape, shape_wrappers, callback_assumed, newunit_level
    use sf_vm, only: vm_run, wrap_ints, program_name, program_args, repl_names, repl_isarr, repl_bank, repl_id, repl_kind, repl_restore_file, repl_save, &
                     repl_show, repl_value_text
    use sf_bytecode, only: string_t, prog, finit_int, finit_real, finit_log, finit_char, finit_ival, finit_rval, &
                           finit_lval, finit_cval, no_automatic
    use sf_format, only: strip_output, discard_output
    use sf_repl, only: repl_main
    use sf_preproc, only: cpp_reset, cpp_define, cpp_undef, cpp_line, cpp_begin_file, cpp_end_file, cpp_set_mode, &
                          cpp_set_form
    use sf_fixed, only: fixed_to_free
    use sf_build_info, only: sfort_version_text
    use sf_cinterfaces, only: c_interfaces
    use sf_warnings, only: tree_warnings
    use sf_modfile, only: mod_stub, mstring_t => string_t
    use sf_fpm, only: toml_entry_t, toml_read, toml_get, toml_count, toml_keys, toml_has_table, ARRAY_SEP
    implicit none
    private
    public :: run_command_line

    !> `--no-native`: modules marked !$sfort native are interpreted.
    logical :: no_native = .false.

    !> The Fortran backend: --emit-fortran writes the generated source (to -o
    !> or standard output); --compile builds an executable from it with fc
    !> (--fc, or SFORT_FC; gfortran by default; the flags by its family,
    !> fc_family).
    logical :: emit_only = .false., compile_exe = .false., keep_generated = .false., want_types = .false.
    !> `--partial`: units sfort rejects copied as written into the Fortran
    !> written for the rest (partial_units); partial_skip, the lines of the
    !> units left out (`--partial-skip`, in a run by --partial).
    logical :: partial = .false.
    character(:), allocatable :: partial_skip
    !> -std=legacy was given: --compile passes it on to gfortran, which then
    !> accepts what old code does across units (arguments that do not match
    !> their dummies) once the translation puts the units in one file.
    logical :: std_legacy = .false.
    character(:), allocatable :: out_path, fc_name
    !> `--compile`: the C sources given (file.c), compiled with cc_name (--cc,
    !> or SFORT_CC; gcc by default) and linked with the program, which calls
    !> them through BIND(C) interfaces.
    character(:), allocatable :: cc_name
    type(string_t), allocatable :: c_files(:)
    !> `--c-interfaces file.c`: write a module of interfaces to its C
    !> functions (see sf_cinterfaces) instead of running a program.
    logical :: c_ifaces = .false.
    !> `--library-module NAME=FILE`, by option: NAME, and FILE.
    type(string_t), allocatable :: lib_names(:), lib_files(:)

    !> A REPL step: where to save the state when the program stops; where to
    !> write the compile and run times ('' for nowhere), and the clock.
    character(:), allocatable :: step_state_out, step_time_file

    !> The preprocessor: cpp_mode 1 for -cpp, -1 for -nocpp, 0 to preprocess
    !> the files gfortran preprocesses (.F90, .F, ...); the -D and -U options
    !> in order ("D" or "U" then the text); the -I directories.
    integer :: cpp_mode = 0
    type(string_t), allocatable :: cpp_opts(:), inc_dirs(:)

    !> Fixed source form: form_mode 1 for -ffixed-form, -1 for -ffree-form,
    !> 0 by the suffix (.f, .for, .ftn, .f77, .fpp, any case); the line length
    !> (-ffixed-line-length-n, 0 for none); whether the file being read is in
    !> fixed form (INCLUDE files take the form of the file including them).
    integer :: form_mode = 0, fixed_len = 72
    !> `-std`: the first line longer than the standard allows (0 for none).
    integer :: long_line = 0

    !> Modules of gfortran module files (.mod, found in the -I directories,
    !> read as stubs; see sf_modfile): their names, the directories of their
    !> .mod files, and by procedure the name a wrapper calls. link_opts: the
    !> -L, -l options and the object and library files given, for building
    !> their wrappers.
    type :: ext_mod_t
        !> (stub: the file of its stub in the cache; shown, the module file,
        !> which messages about the stub name.)
        character(:), allocatable :: name, dir, stub, shown
        type(name_t), allocatable :: specs(:), calls(:)
    end type ext_mod_t
    type(ext_mod_t), allocatable :: ext_mods(:)
    character(:), allocatable :: link_opts
    !> The -finit-... and -fno-automatic options given, for the compiler that
    !> --compile runs and the sfort runs of --fpm.
    character(:), allocatable :: init_flags
    logical :: fixed_now = .false.

    !> `--dep`: the files of the modules the program uses are found (in the
    !> directory of the program, then the -I directories) and read before it;
    !> --deps-list writes their order instead of running the program.
    logical :: want_dep = .false., deps_list = .false.

    !> A file --dep may read: the modules and submodules it defines ("m",
    !> "m:s"), those it needs (USEd modules; the parent of a submodule), the
    !> parent keys of its submodules, whether it has a main program, the
    !> search group it is in (0 a file given to sfort, k the k-th directory)
    !> and its state (0 not seen, 1 being resolved, 2 placed).
    type :: dep_file_t
        character(:), allocatable :: path
        type(string_t), allocatable :: provides(:), needs(:), parents(:)
        logical :: program = .false.
        integer :: group = 0, state = 0
    end type dep_file_t
    type(dep_file_t), allocatable :: dfiles(:)
    integer :: ndfiles = 0

    ! Where --dep looks for modules, if not the program's directory and the
    ! -I ones (--fpm sets them): each directory and its search group.
    type(string_t), allocatable :: dep_dirs(:)
    integer, allocatable :: dep_groups(:)

    !> `--fpm`: the program of an fpm package (an executable, or with --test or
    !> --example one of those), with what fpm.toml says.
    logical :: want_fpm = .false.
    character(8) :: fpm_kind = 'exe'
    integer(i8) :: clock_rate = 1, clock_start = 0, clock_compiled = 0

contains

    !> sfort's main program: reads the command-line options and source files,
    !> then checks, compiles and runs the program, dumps it, writes it as
    !> Fortran (--emit-fortran, --compile), or starts the REPL when no source
    !> file is given.
    subroutine run_command_line()
        integer :: i, n, length, j, k
        character(:), allocatable :: arg, src, prompt
        type(string_t), allocatable :: paths(:)
        logical :: check_only, nologo, dump, background_compile
        background_compile = .false.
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
            case ('--mod-stub')
                ! (For developing sfort: the stub module sfort makes of a
                ! gfortran module file.)
                if (i == n) then
                    write (error_unit, '(a)') 'sfort: --mod-stub needs a .mod file'
                    call quit(EXIT_SOURCE_ERROR)
                end if
                block
                    character(:), allocatable :: v, stub, why
                    type(mstring_t), allocatable :: specs(:), calls(:)
                    integer :: ln, q
                    logical :: ok
                    call get_command_argument(i + 1, length=ln)
                    allocate (character(ln) :: v)
                    call get_command_argument(i + 1, v)
                    q = max(index(v, '/', back=.true.), index(v, '\', back=.true.))
                    call mod_stub(v, lower(v(q + 1:len(v) - 4)), stub, specs, calls, ok, why)
                    if (.not. ok) then
                        write (error_unit, '(a)') 'sfort: '//why
                        call quit(EXIT_SOURCE_ERROR)
                    end if
                    write (output_unit, '(a)', advance='no') stub
                    do q = 1, size(specs)
                        write (output_unit, '(a)') '! '//specs(q)%s//' -> '//calls(q)%s
                    end do
                    call quit(0)
                end block
            case ('--nologo')
                nologo = .true.
            case ('--background-compile')
                background_compile = .true.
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
                write (output_unit, '(a)') sfort_version_text()
                call quit(0)
            case ('--check')
                check_only = .true.
            case ('--native-probe')
                ! (The REPL: can the native modules stand in for the
                ! interpreted procedures? Their libraries are built.)
                native_probe = .true.
                check_only = .true.
            case ('--dep', '--deps')
                want_dep = .true.
            case ('--deps-list')
                want_dep = .true.
                deps_list = .true.
            case ('--fpm')
                want_fpm = .true.
            case ('--test')
                want_fpm = .true.
                fpm_kind = 'test'
            case ('--example')
                want_fpm = .true.
                fpm_kind = 'example'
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
            case ('-fwrapv')
                wrap_ints = .true.
            case ('-finit-local-zero')
                finit_int = .true.; finit_ival = 0
                finit_real = .true.; finit_rval = 0
                finit_log = .true.; finit_lval = .false.
                finit_char = .true.; finit_cval = 0
                call add_init_flag(arg)
            case ('-fno-automatic')
                no_automatic = .true.
                call add_init_flag(arg)
            case ('--complex-as-real')
                complex_as_real = .true.
            case ('--allow-undefined')
                allow_undefined = .true.
            case ('--reached-only')
                skip_unreached = .true.
            case ('--keep-unused')
                keep_unused = .true.
            case ('--keep-goto')
                keep_goto = .true.
            case ('--keep-if-chains')
                keep_if_chains = .true.
            case ('--keep-sections')
                keep_sections = .true.
            case ('--keep-allocates')
                keep_allocates = .true.
            case ('--keep-intrinsic-args')
                keep_intrinsic_args = .true.
            case ('--keep-blank-writes')
                keep_blank_writes = .true.
            case ('--partial')
                partial = .true.
            case ('--keep-common')
                keep_common = .true.
            case ('--keep-external')
                keep_external = .true.
            case ('--interfaces')
                use_interfaces = .true.
            case ('--no-pure')
                no_pure = .true.
            case ('--intents=none')
                intent_level = 0
            case ('--intents=sure')
                intent_level = 1
            case ('--intents=all')
                intent_level = 2
            case ('--intents=every')
                intent_level = 3
            case ('--procedure-interfaces=none')
                proc_iface_level = 0
            case ('--procedure-interfaces=passed')
                proc_iface_level = 1
            case ('--procedure-interfaces=all')
                proc_iface_level = 2
            case ('--procedure-interfaces=functions')
                proc_iface_level = 3
            case ('--elemental', '--elemental=pure')
                elemental_level = 1
            case ('--elemental=impure')
                elemental_level = 2
            case ('--elemental=none')
                elemental_level = 0
            case ('--error-stop')
                error_stop = .true.
            case ('--keep-statement-functions')
                keep_stmt_fns = .true.
            case ('--simple=comment')
                simple_notes = .true.
            case ('--no-comments')
                no_comments = .true.
            case ('--one-line-ifs')
                one_line_ifs = .true.
            case ('--keep-if-constructs')
                one_line_ifs = .false.
            case ('--keep-relations')
                keep_relations = .true.
            case ('--assumed-shape')
                assumed_shape = .true.
            case ('--assumed-shape-wrappers')
                shape_wrappers = .true.
            case ('--callback-shape=assumed')
                callback_assumed = .true.
            case ('--callback-shape=explicit')
                callback_assumed = .false.
            case ('--newunit')
                newunit_level = 1
            case ('--tight-products')
                spaced_products = .false.
            case ('--sentence-case-comments')
                sentence_comments = .true.
            case ('--rename-intrinsic-names')
                rename_intrinsics = .true.
            case ('--share-constants')
                share_constants = .true.
            case ('--named-constants')
                named_constants = .true.
            case ('--keep-function-results')
                keep_results = .true.
            case ('--keep-specific-names')
                keep_specific = .true.
            case ('--keep-rule-comments')
                keep_rules = .true.
            case ('--no-private')
                default_private = .false.
            case ('--keep-element-assignments')
                join_elements = .false.
            case ('--double-precision=keep')
                dp_kinds = .false.
            case ('--double-precision=dp')
                dp_kinds = .true.
            case ('--implicit-none=type')
                inone_external = .false.
            case ('--implicit-none=external')
                inone_external = .true.
            case ('--specifics')
                use_specifics = .true.
            case ('-ffixed-form')
                form_mode = 1
            case ('-ffree-form')
                form_mode = -1
            case ('-ffixed-line-length-none', '-ffixed-line-length-0')
                fixed_len = 0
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
            case ('--c-interfaces')
                c_ifaces = .true.
            case ('--keep-generated')
                keep_generated = .true.
            case ('--dump-types')
                want_types = .true.
            case ('-o', '--fc', '--cc', '--module-name', '--library-module')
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
                    else if (arg == '--module-name') then
                        module_name_opt = v
                    else if (arg == '--library-module') then
                        if (index(v, '=') < 2 .or. index(v, '=') == len(v)) then
                            write (error_unit, '(a)') 'sfort: --library-module needs NAME=FILE'
                            call quit(EXIT_SOURCE_ERROR)
                        end if
                        if (.not. allocated(lib_names)) allocate (lib_names(0), lib_files(0))
                        lib_names = [lib_names, string_t(lower(v(1:index(v, '=') - 1)))]
                        lib_files = [lib_files, string_t(v(index(v, '=') + 1:))]
                    else if (arg == '--cc') then
                        cc_name = v
                    else
                        fc_name = v
                    end if
                end block
                i = i + 1
            case default
                if (len(arg) > 5) then
                    if (arg(1:5) == '-std=' .or. (len(arg) > 6 .and. arg(1:min(6, len(arg))) == '--std=')) then
                        std_legacy = arg(index(arg, '=') + 1:) == 'legacy'
                        if (.not. std_set(arg(index(arg, '=') + 1:))) then
                            write (error_unit, '(a)') 'sfort: unknown standard in '//arg//'; use f90, f95, f2003, '// &
                                'f2008, f2018, f2023, f2028 or legacy'
                            call quit(EXIT_SOURCE_ERROR)
                        end if
                        deallocate (arg)
                        cycle
                    end if
                end if
                if (len(arg) > 16) then
                    if (arg(1:16) == '--partial-probe=') then
                        partial_probe = arg(17:)
                        if (len(partial_probe) > 1) then
                            if (partial_probe(1:1) == '"') partial_probe = partial_probe(2:len(partial_probe) - 1)
                        end if
                        deallocate (arg)
                        cycle
                    end if
                end if
                if (len(arg) > 15) then
                    if (arg(1:15) == '--partial-skip=') then
                        partial_skip = arg(16:)
                        deallocate (arg)
                        cycle
                    end if
                end if
                if (len(arg) > 20) then
                    if (arg(1:20) == '-ffixed-line-length-') then
                        block
                            integer :: ios
                            read (arg(21:), *, iostat=ios) fixed_len
                            if (ios /= 0 .or. fixed_len < 0) then
                                write (error_unit, '(a)') 'sfort: bad line length in '//arg
                                call quit(EXIT_SOURCE_ERROR)
                            end if
                        end block
                        deallocate (arg)
                        cycle
                    end if
                end if
                if (len(arg) > 2) then
                    if (arg(1:2) == '-L' .or. arg(1:2) == '-l') then
                        call add_link_opt(arg(1:2)//'"'//arg(3:)//'"')
                        deallocate (arg)
                        cycle
                    end if
                    if (arg(1:2) == '-D' .or. arg(1:2) == '-U' .or. arg(1:2) == '-I') then
                        call add_cpp_option(arg(2:2), arg(3:))
                        deallocate (arg)
                        cycle
                    end if
                end if
                if (index(arg, '-finit-') == 1 .and. index(arg, '=') > 0) then
                    if (.not. finit_option(arg)) then
                        write (error_unit, '(a)') 'sfort: bad value in '//arg//'; see --help'
                        call quit(EXIT_SOURCE_ERROR)
                    end if
                    call add_init_flag(arg)
                    deallocate (arg)
                    cycle
                end if
                if (len(arg) > 2) then
                    if (arg(1:2) == '-W') then
                        if (.not. warning_option(arg)) then
                            write (error_unit, '(a)') 'sfort: unknown warning in '//arg//'; see --help for the '// &
                                'warnings'
                            call quit(EXIT_SOURCE_ERROR)
                        end if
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
                else if (link_file(arg)) then
                    ! (An object or library file, for the module files'
                    ! procedures.)
                    call add_link_opt('"'//arg//'"')
                else if (c_source(arg)) then
                    if (.not. allocated(c_files)) allocate (c_files(0))
                    c_files = [c_files, string_t(arg)]
                else
                    paths = [paths, string_t(arg)]
                end if
            end select
            deallocate (arg)
        end do
        if (c_ifaces) then
            if (.not. allocated(c_files)) then
                write (error_unit, '(a)') 'sfort: --c-interfaces needs a C source or header file (file.c, file.h)'
                call quit(EXIT_SOURCE_ERROR)
            end if
            if (size(c_files) > 1 .or. size(paths) > 0) then
                write (error_unit, '(a)') 'sfort: --c-interfaces takes one C file'
                call quit(EXIT_SOURCE_ERROR)
            end if
            if (.not. allocated(cc_name)) call get_env('SFORT_CC', 'gcc', cc_name)
            if (.not. allocated(out_path)) out_path = ''
            if (.not. allocated(module_name_opt)) module_name_opt = ''
            call c_interfaces(c_files(1)%s, module_name_opt, out_path, cc_name)
            call quit(0)
        end if
        if (allocated(c_files)) then
            ! (A header: only for --c-interfaces.)
            do j = 1, size(c_files)
                if (c_files(j)%s(len(c_files(j)%s) - 1:) == '.h') then
                    write (error_unit, '(a)') 'sfort: the C header '//c_files(j)%s//' is used only with --c-interfaces'
                    call quit(EXIT_SOURCE_ERROR)
                end if
            end do
            ! (sfort calls no C functions: C sources only for the executable.)
            if (.not. compile_exe) then
                write (error_unit, '(a)') 'sfort: the C source '//c_files(1)%s//' is used only with --compile; '// &
                    'sfort cannot call C functions when it runs a program itself'
                call quit(EXIT_SOURCE_ERROR)
            end if
            if (size(paths) == 0) then
                write (error_unit, '(a)') 'sfort: --compile needs a Fortran source besides the C sources'
                call quit(EXIT_SOURCE_ERROR)
            end if
        end if
        if (want_fpm) call fpm_setup(paths)
        if (size(paths) == 0) then
            ! No source file: the interactive REPL.
            call repl_main(implicit_typing, nologo, prompt, background_compile, child_options())
        end if
        program_name = paths(1)%s
        if (.not. allocated(program_args)) allocate (program_args(0))
        if (.not. allocated(cpp_opts)) allocate (cpp_opts(0), inc_dirs(0))
        if (want_dep) call resolve_deps(paths)
        call read_sources(paths, src)
        ! (Modules used and not given, from gfortran module files: their stubs
        ! first, and the sources read again.)
        if (add_module_stubs(src, paths)) call read_sources(paths, src)
        if (emit_only .or. compile_exe .or. want_types) then
            ! (Named after the first file that is not a library's.)
            k = 1
            if (allocated(lib_files)) then
                do while (k < size(paths))
                    if (.not. any([(lib_files(j)%s == paths(k)%s, j=1, size(lib_files))])) exit
                    k = k + 1
                end do
            end if
            call backend(paths(k)%s, src)
            call quit(0)
        end if
        call register_native(src)
        ! (--reached-only: when running, the procedures nothing reaches
        ! need no code; --check and --dump see them all.)
        if (check_only .or. dump .or. native_probe) skip_unreached = .false.
        call compile_program(parse_source(src))
        call warnings_of(src)
        call report_long_line()
        if (dump) call dump_bytecode()
        if (native_probe) call build_libraries()
        if (check_only) call quit(0)
        call vm_run(1, .false.)
        call quit(0)
    end subroutine run_command_line

    !> The warnings asked for (-W) of the program in src, compiled: of its
    !> tree parsed again and typed, as the backend does, since compiling
    !> rewrites the tree it compiles. (The second parse leaves out -std=
    !> checks, which the first reported.)
    subroutine warnings_of(src)
        character(*), intent(in) :: src
        integer :: root, saved_std
        if (.not. any_warnings()) return
        saved_std = std_level
        std_level = 0
        root = parse_source(src)
        std_level = saved_std
        typing_implicit = implicit_typing
        typing_undefined = allow_undefined
        call type_file(root)
        call tree_warnings(root)
        call flush_warnings()
    end subroutine warnings_of

    !> The Fortran backend. The program is first compiled to bytecode, which
    !> reports any error as running it would; the tree the backend uses is a
    !> second parse, since compiling rewrites the tree it compiles.
    subroutine backend(srcname, src0)
        character(*), intent(in) :: srcname, src0
        integer :: root, k
        character(:), allocatable :: text, summary, src, head, tail
        src = src0
        if (allocated(partial_skip)) src = skipped_source(src, partial_skip)
        if (partial .and. .not. allocated(partial_probe)) then
            call partial_units(src, head, tail)
            if (len(head) + len(tail) > 0) then
                partial_head = head
                partial_tail = tail
            end if
        end if
        if (allocated(partial_skip) .or. allocated(partial_head)) then
            ! (Calls of the units left out, external procedures.)
            allow_undefined = .true.
            keep_external = .true.
        end if
        call register_native(src)
        ! (With --emit-fortran, procedures with no main program: a library,
        ! written as the module of its procedures; with --keep-unused, all.)
        call compile_program(parse_source(src, emit_only .and. .not. compile_exe))
        if (allocated(partial_probe)) call quit(0)
        call report_long_line()
        root = parse_source(src, emit_only .and. .not. compile_exe)
        typing_implicit = implicit_typing
        typing_undefined = allow_undefined
        if (allocated(ext_mods)) then
            allocate (external_modules(size(ext_mods)))
            do k = 1, size(ext_mods)
                external_modules(k) = ext_mods(k)%name
            end do
        end if
        call type_file(root)
        if (any_warnings()) call tree_warnings(root)
        call flush_warnings()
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

    !> `--compile`: the generated source compiled with fc into the executable
    !> (-o, or the source's name without its extension). The source and the
    !> compiler's module files go to a build directory under the native
    !> modules' cache, removed after a successful build; --keep-generated
    !> writes the source beside the executable instead, as name.sfort.f90.
    subroutine build_executable(srcname, text)
        character(*), intent(in) :: srcname, text
        character(:), allocatable :: exe, dir, gen, log, cmd, flags, cobjs, family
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
        family = fc_family(fc_name)
        call get_env('SFORT_FC_FLAGS', fc_default_flags(family), flags)
        if (std_legacy .and. family == 'gfortran') flags = flags//' -std=legacy'
        if (allocated(init_flags)) flags = flags//fc_init_flags(family, init_flags)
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
        ! (Modules of gfortran module files: their directories, and the link
        ! options, after the source.)
        if (allocated(ext_mods)) then
            do k = 1, size(ext_mods)
                flags = flags//' -I"'//absolute_dir(ext_mods(k)%dir)//'"'
            end do
        end if
        if (.not. allocated(link_opts)) link_opts = ''
        cobjs = c_objects(dir)
        cmd = cmd//fc_name//' '//flags//fc_fixed_flags(family)//' -o program.exe program.f90 '// &
              cobjs//absolute_links(link_opts)//' '// &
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

    !> The C sources given, compiled with the C compiler (--cc, or SFORT_CC;
    !> gcc by default; its flags from SFORT_CC_FLAGS, -O2 by default) into
    !> object files in the build directory dir: their names, for the link.
    function c_objects(dir) result(objs)
        character(*), intent(in) :: dir
        character(:), allocatable :: objs, cflags, cmd, obj
        integer :: k, es, cs
        objs = ''
        if (.not. allocated(c_files)) return
        if (.not. allocated(cc_name)) call get_env('SFORT_CC', 'gcc', cc_name)
        call get_env('SFORT_CC_FLAGS', '-O2', cflags)
        do k = 1, size(c_files)
            obj = 'c'//int_str(int(k, kind=i8))//'.o'
            if (windows()) then
                cmd = 'cd /d "'//dir//'" && '
            else
                cmd = 'cd "'//dir//'" && '
            end if
            cmd = cmd//cc_name//' '//cflags//' -c "'//absolute_dir(c_files(k)%s)//'" -o '//obj//' > cbuild.log 2>&1'
            if (native_verbose) write (error_unit, '(a)') 'sfort: '//cmd
            if (windows()) cmd = '"'//cmd//'"'
            call execute_command_line(cmd, exitstat=es, cmdstat=cs)
            if (cs /= 0 .or. es /= 0) then
                write (error_unit, '(a)') 'sfort: '//cc_name//' could not compile '//c_files(k)%s//'; its messages follow'
                call show_file(dir//sep()//'cbuild.log')
                call quit(EXIT_SOURCE_ERROR)
            end if
            objs = objs//obj//' '
        end do
    end function c_objects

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

    !> Modules marked "!$sfort native" in the source (none with --no-native).
    subroutine register_native(src)
        character(*), intent(in) :: src
        type(string_t), allocatable :: names(:), prefixes(:), bodies(:), tails(:)
        integer :: k
        if (no_native) return
        call scan_native(src, names, prefixes, bodies, tails)
        do k = 1, size(names)
            call add_native_module(names(k)%s, prefixes(k)%s//bodies(k)%s, tails(k)%s)
        end do
        ! (Those of gfortran module files: libraries that use the real ones.)
        if (.not. allocated(ext_mods)) return
        if (.not. allocated(link_opts)) link_opts = ''
        do k = 1, size(ext_mods)
            call native_external(ext_mods(k)%name, '-I"'//ext_mods(k)%dir//'" '//link_opts, ext_mods(k)%specs, &
                                 ext_mods(k)%calls)
        end do
    end subroutine register_native

    !> The name messages give file path: for the stub of a module file, the
    !> module file.
    function shown_name(path) result(s)
        character(*), intent(in) :: path
        character(:), allocatable :: s
        integer :: k
        s = path
        if (.not. allocated(ext_mods)) return
        do k = 1, size(ext_mods)
            if (ext_mods(k)%stub == path) s = ext_mods(k)%shown
        end do
    end function shown_name

    !> ",a,b" as the names a and b.
    subroutine split_names(s, list)
        character(*), intent(in) :: s
        type(mstring_t), allocatable, intent(out) :: list(:)
        integer :: i, j
        allocate (list(0))
        i = 1
        do while (i <= len(s))
            j = index(s(i:), ',')
            if (j == 0) j = len(s) - i + 2
            if (j > 1) list = [list, mstring_t(s(i:i + j - 2))]
            i = i + j
        end do
    end subroutine split_names

    !> The stubs of the modules of gfortran module files that the REPL's
    !> program src uses, put before it; skip, the line from which statements
    !> run, shifted with it.
    subroutine repl_stubs(src, skip)
        character(:), allocatable, intent(inout) :: src
        integer, intent(inout) :: skip
        type(string_t), allocatable :: paths(:)
        character(:), allocatable :: all, t
        integer :: k, line, j
        if (.not. allocated(cpp_opts)) allocate (cpp_opts(0), inc_dirs(0))
        allocate (paths(1))
        paths(1)%s = 'repl'
        if (.not. add_module_stubs(src, paths)) return
        all = ''
        line = 1
        do k = 1, size(paths) - 1
            call read_source(paths(k)%s, t)
            call add_source_file(shown_name(paths(k)%s), line, 1)
            all = all//t
            do j = 1, len(t)
                if (t(j:j) == achar(10)) line = line + 1
            end do
        end do
        call add_source_file('repl', line, 1)
        src = all//src
        if (skip > 0 .and. skip < huge(1)/2) skip = skip + line - 1
    end subroutine repl_stubs

    !> The options a REPL's child sforts need: the -I directories and the
    !> link options (modules of gfortran module files, and their libraries).
    function child_options() result(s)
        character(:), allocatable :: s
        integer :: k
        s = ''
        if (allocated(inc_dirs)) then
            do k = 1, size(inc_dirs)
                s = s//' -I"'//absolute_dir(inc_dirs(k)%s)//'"'
            end do
        end if
        if (allocated(link_opts)) then
            if (len(link_opts) > 0) s = s//' '//absolute_links(link_opts)
        end if
    end function child_options

    !> (The build runs in its own directory: relative paths are made
    !> relative to the current one by the shell's cd /d of the build dir.)
    function absolute_dir(d) result(r)
        character(*), intent(in) :: d
        character(:), allocatable :: r
        r = d
        if (is_absolute(d)) return
        r = current_dir()//sep()//d
    end function absolute_dir

    !> The link options, with relative paths of files and -L made absolute.
    function absolute_links(opts) result(r)
        character(*), intent(in) :: opts
        character(:), allocatable :: r, w, inner
        integer :: i, j
        r = ''
        i = 1
        do while (i <= len(opts))
            if (opts(i:i) == ' ') then
                i = i + 1
                cycle
            end if
            j = index(opts(i:), '" ')
            if (j == 0) then
                j = len(opts)
            else
                j = i + j - 1
            end if
            w = opts(i:j)
            ! "file", -L"dir", -l"name"
            if (w(1:1) == '"') then
                inner = w(2:len(w) - 1)
                w = '"'//absolute_dir(inner)//'"'
            else if (len(w) > 3 .and. w(1:2) == '-L') then
                inner = w(4:len(w) - 1)
                w = '-L"'//absolute_dir(inner)//'"'
            end if
            if (len(r) > 0) r = r//' '
            r = r//w
            i = j + 1
        end do
    end function absolute_links

    logical function is_absolute(p)
        character(*), intent(in) :: p
        is_absolute = .false.
        if (len(p) == 0) return
        is_absolute = p(1:1) == '/' .or. p(1:1) == '\'
        if (len(p) >= 2) is_absolute = is_absolute .or. p(2:2) == ':'
    end function is_absolute

    !> The current directory, by the shell.
    function current_dir() result(d)
        character(:), allocatable :: d, tmp, text
        integer :: es, cs, k
        call make_dir(cache_dir())
        tmp = cache_dir()//sep()//'cwd_'//process_tag()//'.txt'
        if (windows()) then
            call execute_command_line('cd > "'//tmp//'"', exitstat=es, cmdstat=cs)
        else
            call execute_command_line('pwd > "'//tmp//'"', exitstat=es, cmdstat=cs)
        end if
        call read_source(tmp, text)
        d = trim(text)
        k = len(d)
        if (k > 0) then
            if (d(k:k) == achar(10)) d = d(1:k - 1)
        end if
        open (newunit=k, file=tmp, status='old', iostat=es)
        if (es == 0) close (k, status='delete')
    end function current_dir

    !> A C source file (file.c), which --compile compiles and links, or a
    !> header (file.h), for --c-interfaces.
    logical function c_source(arg)
        character(*), intent(in) :: arg
        c_source = .false.
        if (len(arg) < 3) return
        c_source = arg(len(arg) - 1:) == '.c' .or. arg(len(arg) - 1:) == '.h'
    end function c_source

    logical function link_file(arg)
        character(*), intent(in) :: arg
        integer :: k
        link_file = .false.
        k = index(arg, '.', back=.true.)
        if (k == 0) return
        select case (lower(arg(k + 1:)))
        case ('o', 'obj', 'a', 'lib', 'so', 'dll')
            link_file = .true.
        end select
    end function link_file

    !> The kind of Fortran compiler fc names, by its file name: 'gfortran',
    !> 'intel' (ifx, ifort), 'flang' (flang, flang-new) or 'other'.
    function fc_family(fc) result(f)
        character(*), intent(in) :: fc
        character(:), allocatable :: f, b
        integer :: k
        b = lower(trim(fc))
        k = max(index(b, '/', back=.true.), index(b, '\', back=.true.))
        b = b(k + 1:)
        if (len(b) > 4) then
            if (b(len(b) - 3:) == '.exe') b = b(1:len(b) - 4)
        end if
        if (index(b, 'gfortran') > 0) then
            f = 'gfortran'
        else if (starts(b, 'ifx') .or. starts(b, 'ifort')) then
            f = 'intel'
        else if (starts(b, 'flang')) then
            f = 'flang'
        else
            f = 'other'
        end if
    contains
        logical function starts(s, p)
            character(*), intent(in) :: s, p
            starts = .false.
            if (len(s) >= len(p)) starts = s(1:len(p)) == p
        end function starts
    end function fc_family

    !> The flags --compile builds with when SFORT_FC_FLAGS is not set:
    !> optimized, without contracting a*b + c into a fused multiply-add,
    !> which can change results in the last bit (sfort does not contract).
    function fc_default_flags(family) result(s)
        character(*), intent(in) :: family
        character(:), allocatable :: s
        select case (family)
        case ('gfortran', 'flang')
            s = '-O2 -ffp-contract=off'
        case ('intel')
            if (windows()) then
                s = '/O2 /fp:precise'
            else
                s = '-O2 -fp-model=precise'
            end if
        case default
            s = '-O2'
        end select
    end function fc_default_flags

    !> The flags --compile always gives the compiler: lines of any length
    !> (gfortran; units copied as written keep theirs), and coarrays on one
    !> image, as sfort runs them (gfortran, ifx and ifort; ifx's needs Intel
    !> MPI's run-time library where a program uses coarrays).
    function fc_fixed_flags(family) result(s)
        character(*), intent(in) :: family
        character(:), allocatable :: s
        select case (family)
        case ('gfortran')
            s = ' -ffree-line-length-none -fcoarray=single'
        case ('intel')
            if (windows()) then
                s = ' /Qcoarray:single'
            else
                s = ' -coarray=single'
            end if
        case default
            s = ''
        end select
    end function fc_fixed_flags

    !> Options flags (gfortran's -finit-... and -fno-automatic) as the
    !> compiler of family takes them: ifx's and ifort's equivalents of
    !> -finit-local-zero and -fno-automatic; an option without an equivalent
    !> is left out, with a warning, since the program may then differ.
    function fc_init_flags(family, flags) result(s)
        character(*), intent(in) :: family, flags
        character(:), allocatable :: s, opt
        integer :: k, e
        if (family == 'gfortran') then
            s = flags
            return
        end if
        s = ''
        k = 1
        do while (k <= len(flags))
            if (flags(k:k) == ' ') then
                k = k + 1
                cycle
            end if
            e = index(flags(k:), ' ')
            if (e == 0) then
                e = len(flags)
            else
                e = k + e - 2
            end if
            opt = flags(k:e)
            k = e + 1
            if (family == 'intel' .and. opt == '-finit-local-zero') then
                if (windows()) then
                    s = s//' /Qinit:zero /Qinit:arrays'
                else
                    s = s//' -init=zero,arrays'
                end if
            else if (family == 'intel' .and. opt == '-fno-automatic') then
                if (windows()) then
                    s = s//' /Qsave'
                else
                    s = s//' -save'
                end if
            else if (family == 'flang' .and. opt == '-fno-automatic') then
                s = s//' -fno-automatic'
            else
                write (error_unit, '(a)') 'sfort: warning: '//opt//' is left out: the compiler has no '// &
                    'equivalent that sfort knows'
            end if
        end do
    end function fc_init_flags

    !> Option opt (-finit-... or -fno-automatic) in init_flags.
    subroutine add_init_flag(opt)
        character(*), intent(in) :: opt
        if (.not. allocated(init_flags)) init_flags = ''
        init_flags = init_flags//' '//opt
    end subroutine add_init_flag

    !> -finit-integer=n, -finit-real=zero|inf|-inf|nan|snan,
    !> -finit-logical=true|false or -finit-character=n, as in gfortran: the
    !> value local variables of that type start with. False if opt is none of
    !> these or its value is bad.
    logical function finit_option(opt) result(ok)
        use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan, ieee_signaling_nan, &
                                                 ieee_positive_inf, ieee_negative_inf
        character(*), intent(in) :: opt
        character(:), allocatable :: key, v
        integer :: ios
        integer(i8) :: n
        ok = .false.
        key = opt(1:index(opt, '='))
        v = opt(index(opt, '=') + 1:)
        if (len(v) == 0) return
        select case (key)
        case ('-finit-integer=')
            read (v, *, iostat=ios) n
            if (ios /= 0 .or. verify(v, '+-0123456789') /= 0) return
            finit_int = .true.
            finit_ival = n
        case ('-finit-real=')
            select case (v)
            case ('zero'); finit_rval = 0
            case ('inf'); finit_rval = ieee_value(finit_rval, ieee_positive_inf)
            case ('-inf'); finit_rval = ieee_value(finit_rval, ieee_negative_inf)
            case ('nan'); finit_rval = ieee_value(finit_rval, ieee_quiet_nan)
            case ('snan'); finit_rval = ieee_value(finit_rval, ieee_signaling_nan)
            case default; return
            end select
            finit_real = .true.
        case ('-finit-logical=')
            select case (v)
            case ('true'); finit_lval = .true.
            case ('false'); finit_lval = .false.
            case default; return
            end select
            finit_log = .true.
        case ('-finit-character=')
            read (v, *, iostat=ios) n
            if (ios /= 0 .or. verify(v, '0123456789') /= 0 .or. n > 255) return
            finit_char = .true.
            finit_cval = int(n)
        case default
            return
        end select
        ok = .true.
    end function finit_option

    subroutine add_link_opt(s)
        character(*), intent(in) :: s
        if (.not. allocated(link_opts)) link_opts = ''
        if (len(link_opts) > 0) link_opts = link_opts//' '
        link_opts = link_opts//s
    end subroutine add_link_opt

    !> The modules src uses and does not define, that are not intrinsic, and
    !> of which a gfortran module file is found (in the -I directories, then
    !> the current one): their stubs, written to the cache, go before the
    !> source files in paths. True if there are any.
    logical function add_module_stubs(src, paths) result(any_added)
        character(*), intent(in) :: src
        type(string_t), allocatable, intent(inout) :: paths(:)
        type(string_t), allocatable :: defined(:), used(:), dirs(:), stubs(:)
        ! By module used: the names its ONLY lists give, and whether a USE of
        ! it has none (all of it is used).
        type(mstring_t), allocatable :: onlys(:), onlyl(:)
        logical, allocatable :: all_of(:)
        type(ext_mod_t), allocatable :: tmp(:)
        character(:), allocatable :: ln, st, w, rest, stub, why, path, file, nm
        type(mstring_t), allocatable :: specs(:), calls(:)
        integer :: i, j, k, q, u, ios
        logical :: there, ok
        any_added = .false.
        allocate (defined(0), used(0), stubs(0), onlys(0), all_of(0))
        if (.not. allocated(ext_mods)) allocate (ext_mods(0))
        i = 1
        do while (i <= len(src))
            j = index(src(i:), achar(10))
            if (j == 0) j = len(src) - i + 2
            ln = lower(strip_comment(src(i:i + j - 2)))
            i = i + j
            ! (A statement continued with &: its lines joined.)
            do while (len_trim(ln) > 0 .and. i <= len(src))
                if (ln(len_trim(ln):len_trim(ln)) /= '&') exit
                j = index(src(i:), achar(10))
                if (j == 0) j = len(src) - i + 2
                st = adjustl(lower(strip_comment(src(i:i + j - 2))))
                if (len(st) > 0) then
                    if (st(1:1) == '&') st = st(2:)
                end if
                ln = ln(1:len_trim(ln) - 1)//' '//st
                i = i + j
            end do
            st = trim(adjustl(ln))
            w = name_at(st)
            if (len(w) == 0) cycle
            rest = trim(adjustl(st(len(w) + 1:)))
            select case (w)
            case ('module')
                if (len(rest) > 0) then
                    if (len(name_at(rest)) == len_trim(rest) .and. rest /= 'procedure') &
                        defined = [defined, string_t(trim(rest))]
                end if
            case ('use')
                if (len(rest) == 0) cycle
                if (rest(1:1) == ',') then
                    q = index(rest, '::')
                    if (q == 0) cycle
                    if (index(rest(1:q), 'non_intrinsic') == 0 .and. index(rest(1:q), 'intrinsic') > 0) cycle
                    rest = adjustl(rest(q + 2:))
                else if (len(rest) >= 2) then
                    if (rest(1:2) == '::') rest = adjustl(rest(3:))
                end if
                nm = name_at(rest)
                if (len(nm) == 0) cycle
                if (.not. has(used, nm)) then
                    used = [used, string_t(nm)]
                    onlys = [onlys, mstring_t('')]
                    all_of = [all_of, .false.]
                end if
                do q = 1, size(used)
                    if (used(q)%s == nm) exit
                end do
                ! (use m, only: a, b => c: names a and c.)
                rest = adjustl(rest(len(nm) + 1:))
                if (len(rest) > 0) then
                    if (rest(1:1) == ',') rest = adjustl(rest(2:))
                end if
                if (index(rest, 'only') == 1 .and. index(rest, ':') > 0) then
                    rest = rest(index(rest, ':') + 1:)
                    do while (len_trim(rest) > 0)
                        j = index(rest, ',')
                        if (j == 0) j = len(rest) + 1
                        st = trim(adjustl(rest(1:j - 1)))
                        if (index(st, '=>') > 0) st = trim(adjustl(st(index(st, '=>') + 2:)))
                        if (len(st) > 0) onlys(q)%s = onlys(q)%s//','//st
                        if (j > len(rest)) exit
                        rest = rest(j + 1:)
                    end do
                else
                    all_of(q) = .true.
                end if
            end select
        end do
        allocate (dirs(0))
        do k = 1, size(inc_dirs)
            ! (In steps: see dir_tree.)
            block
                character(:), allocatable :: w
                w = with_sep(inc_dirs(k)%s)
                dirs = [dirs, string_t(w)]
            end block
        end do
        dirs = [dirs, string_t('')]
        do k = 1, size(used)
            if (has(defined, used(k)%s) .or. intrinsic_module(used(k)%s)) cycle
            do q = 1, size(ext_mods)
                if (ext_mods(q)%name == used(k)%s) exit
            end do
            if (q <= size(ext_mods)) cycle
            do q = 1, size(dirs)
                path = dirs(q)%s//used(k)%s//'.mod'
                inquire (file=path, exist=there)
                if (there) exit
            end do
            if (.not. there) cycle
            if (all_of(k)) then
                call mod_stub(path, used(k)%s, stub, specs, calls, ok, why)
            else
                call split_names(onlys(k)%s, onlyl)
                call mod_stub(path, used(k)%s, stub, specs, calls, ok, why, onlyl)
            end if
            if (.not. ok) then
                write (error_unit, '(a)') 'sfort: '//why
                call quit(EXIT_SOURCE_ERROR)
            end if
            call make_dir(cache_dir())
            file = cache_dir()//sep()//'modstub_'//used(k)%s//'_'//hash_hex(stub)//'.f90'
            inquire (file=file, exist=there)
            if (.not. there) then
                open (newunit=u, file=file, status='replace', action='write', access='stream', form='unformatted', &
                      iostat=ios)
                if (ios /= 0) then
                    write (error_unit, '(a)') 'sfort: cannot write '//file
                    call quit(EXIT_SOURCE_ERROR)
                end if
                write (u) stub
                close (u)
            end if
            stubs = [stubs, string_t(file)]
            allocate (tmp(size(ext_mods) + 1))
            tmp(1:size(ext_mods)) = ext_mods
            tmp(size(tmp))%name = used(k)%s
            tmp(size(tmp))%stub = file
            tmp(size(tmp))%shown = path
            if (len(path) > 2) then
                if (path(1:1) == '.' .and. scan(path(2:2), '/'//achar(92)) > 0) tmp(size(tmp))%shown = path(3:)
            end if
            ! (Without its last separator: "dir\" would escape the quote.)
            tmp(size(tmp))%dir = dirs(q)%s
            if (len(tmp(size(tmp))%dir) == 0) tmp(size(tmp))%dir = '.'
            if (len(tmp(size(tmp))%dir) > 1) then
                if (scan(tmp(size(tmp))%dir(len(tmp(size(tmp))%dir):), '/\') > 0) &
                    tmp(size(tmp))%dir = tmp(size(tmp))%dir(1:len(tmp(size(tmp))%dir) - 1)
            end if
            allocate (tmp(size(tmp))%specs(size(specs)), tmp(size(tmp))%calls(size(calls)))
            do q = 1, size(specs)
                tmp(size(tmp))%specs(q)%s = specs(q)%s
                tmp(size(tmp))%calls(q)%s = calls(q)%s
            end do
            call move_alloc(tmp, ext_mods)
            any_added = .true.
        end do
        if (any_added) paths = [stubs, paths]
    end function add_module_stubs

    !> `--dump`: the bytecode, one instruction a line (for developing sfort).
    subroutine dump_bytecode()
        integer :: i
        do i = 1, prog%nc
            write (error_unit, '(i6,a,i4,5i8,a,i0)') i, ':', prog%op(i), prog%d(i), prog%a(i), prog%b(i), &
                prog%c(i), prog%k(i), '  line ', prog%line(i)
        end do
    end subroutine dump_bytecode

    !> The text of sfort --help.
    subroutine usage()
        write (output_unit, '(a)') 'Usage: sfort [--check] [--implicit-typing] [--no-native] [--verbose] source.f90|@list.txt ...'
        write (output_unit, '(a)') '       sfort [--implicit-typing] [--nologo] [--prompt text] [--background-compile]   (the REPL)'
        write (output_unit, '(a)') '  @list.txt          read the source files, in compilation order, from list.txt'
        write (output_unit, '(a)') '  --check            compile only; report errors without running'
        write (output_unit, '(a)') '  --dump             write the bytecode to standard error (for developing sfort)'
        write (output_unit, '(a)') '  --no-native        interpret modules marked !$sfort native instead of compiling them'
        write (output_unit, '(a)') '  --verbose          report on standard error how native modules are built or loaded'
        write (output_unit, '(a)') '  --implicit-typing  allow implicit typing (by default every scope is IMPLICIT NONE)'
        write (output_unit, '(a)') '  -fwrapv            INTEGER overflow wraps around, as with gfortran -fwrapv (by default'
        write (output_unit, '(a)') '                     it is an error)'
        write (output_unit, '(a)') '  -finit-local-zero  local variables start as zero (.FALSE., NUL characters) instead of'
        write (output_unit, '(a)') '                     undefined, as with gfortran; -finit-integer=n, -finit-real=zero|inf|'
        write (output_unit, '(a)') '                     -inf|nan|snan, -finit-logical=true|false, -finit-character=n set'
        write (output_unit, '(a)') '                     one type. Dummies, components and ALLOCATE are still checked'
        write (output_unit, '(a)') '  -fno-automatic     local variables keep their values between calls, as if SAVE'
        write (output_unit, '(a)') '                     (not in RECURSIVE or PURE procedures), as with gfortran'
        write (output_unit, '(a)') '  -Wall              turn on the warnings below but unnamed-optional and'
        write (output_unit, '(a)') '                     attribute-statement, of style (all are off by default);'
        write (output_unit, '(a)') '                     -Wextra turns on all'
        write (output_unit, '(a)') '  -W<name>           turn on a warning; -Wno-<name> turns it off; -Werror=<name> makes it'
        write (output_unit, '(a)') '                     an error, -Werror all that are on. The warnings:'
        write (output_unit, '(a)') '    implicit-save         a variable of a procedure initialized in its declaration, which'
        write (output_unit, '(a)') '                          gives it SAVE: it is not set again on each call'
        write (output_unit, '(a)') '    integer-division      an INTEGER quotient converted to REAL (x = n/m), or a'
        write (output_unit, '(a)') '                          constant one truncated (1/2)'
        write (output_unit, '(a)') '    precision-loss        a default REAL constant that is not exact, such as 0.1,'
        write (output_unit, '(a)') '                          converted to a higher kind'
        write (output_unit, '(a)') '    character-truncation  a CHARACTER value of known length truncated by an'
        write (output_unit, '(a)') '                          assignment or initializer'
        write (output_unit, '(a)') '    short-circuit         x tested in the first operand of .and. or .or. and used in'
        write (output_unit, '(a)') '                          the second (allocated(x) .and. size(x) > 0): both may run'
        write (output_unit, '(a)') '    merge-guard           a MERGE source that uses what its mask tests: both run'
        write (output_unit, '(a)') '    format-reversion      more scalar output items than data edit descriptors in the'
        write (output_unit, '(a)') '                          format, the last record part filled'
        write (output_unit, '(a)') '    format-unused         data edit descriptors of a format that no output item reaches'
        write (output_unit, '(a)') '    maybe-uninitialized   a variable read where some path has not set it'
        write (output_unit, '(a)') '    intent-out-unset      an INTENT(OUT) dummy or function result some path leaves unset'
        write (output_unit, '(a)') '    unused                a local variable nothing refers to (also -Wunused-variable);'
        write (output_unit, '(a)') '                          the backend leaves such variables out'
        write (output_unit, '(a)') '    unused-parameter      a local named constant nothing refers to (in -Wextra, not'
        write (output_unit, '(a)') '                          -Wall); the backend leaves such constants out'
        write (output_unit, '(a)') '    unused-but-set-variable  a local variable only assigned, allocated or read'
        write (output_unit, '(a)') '                          (READ), its value never used'
        write (output_unit, '(a)') '    unused-dummy-argument  a dummy argument the procedure never uses (not of a'
        write (output_unit, '(a)') '                          procedure bound to a type or passed as an argument)'
        write (output_unit, '(a)') '    unused-private        a PRIVATE module entity the module never uses: dead'
        write (output_unit, '(a)') '                          code, or a missing PUBLIC'
        write (output_unit, '(a)') '    unused-label          a statement label nothing branches to (nor a DO loop ends at,'
        write (output_unit, '(a)') '                          nor a READ or WRITE uses as its format)'
        write (output_unit, '(a)') '    unused-only           a name of the ONLY list of a USE statement nothing refers to'
        write (output_unit, '(a)') '    missing-intent        a dummy argument with no INTENT, and the one it can have (in'
        write (output_unit, '(a)') '                          -Wextra, not -Wall)'
        write (output_unit, '(a)') '    could-be-intent-in    an INTENT(INOUT) dummy argument nothing changes'
        write (output_unit, '(a)') '    could-be-intent-out   an INTENT(INOUT) dummy argument whose value on entry is never'
        write (output_unit, '(a)') '                          used'
        write (output_unit, '(a)') '    conversion            an assignment that may change a value: REAL to INTEGER, a'
        write (output_unit, '(a)') '                          lower kind, COMPLEX to REAL (as gfortran''s)'
        write (output_unit, '(a)') '    implicit-open         READ or WRITE on a unit no OPEN statement opens (fort.N)'
        write (output_unit, '(a)') '    unreachable           a statement after RETURN, STOP, GO TO, EXIT or CYCLE with'
        write (output_unit, '(a)') '                          no label'
        write (output_unit, '(a)') '    zerotrip              a DO loop whose constant limits give no iteration (as'
        write (output_unit, '(a)') '                          gfortran''s)'
        write (output_unit, '(a)') '    shadow                a local variable of a module procedure with the name of a'
        write (output_unit, '(a)') '                          variable or constant of its module, which it hides'
        write (output_unit, '(a)') '    unguarded-optional    an OPTIONAL dummy argument used where no IF has tested'
        write (output_unit, '(a)') '                          PRESENT (in -Wextra, not -Wall)'
        write (output_unit, '(a)') '    could-be-assumed-shape  an explicit-shape dummy of rank 1 that every call passes an'
        write (output_unit, '(a)') '                          array, used only by elements and bounded sections: x(:)'
        write (output_unit, '(a)') '                          would do (in -Wextra, not -Wall)'
        write (output_unit, '(a)') '    repeated-if           successive IF constructs testing the same condition, which'
        write (output_unit, '(a)') '                          nothing changes: one would do (in -Wextra, not -Wall)'
        write (output_unit, '(a)') '    unnamed-optional      an argument of an OPTIONAL dummy of a procedure of the program'
        write (output_unit, '(a)') '                          given by position, not with its keyword'
        write (output_unit, '(a)') '    attribute-statement   an attribute given by a statement of its own (OPTIONAL :: x)'
        write (output_unit, '(a)') '                          to an entity with a type declaration that could give it'
        write (output_unit, '(a)') '  --complex-as-real  pass a COMPLEX array to a REAL dummy array as twice as many REALs'
        write (output_unit, '(a)') '                     (real and imaginary parts), and a REAL one to a COMPLEX dummy'
        write (output_unit, '(a)') '                     as half as many COMPLEX values, as old programs do'
        write (output_unit, '(a)') '  --allow-undefined  accept a CALL of a subroutine no source file defines, as an'
        write (output_unit, '(a)') '                     external procedure the program using the code supplies (a'
        write (output_unit, '(a)') '                     library''s callback by name); reaching it is a run-time error'
        write (output_unit, '(a)') '  --reached-only     compile only the external procedures the program can reach (named'
        write (output_unit, '(a)') '                     by the main program, a module or a procedure reached): faster'
        write (output_unit, '(a)') '                     with a large library, but errors in the others are not reported'
        write (output_unit, '(a)') '  -cpp, -nocpp       preprocess (#if, #define, ...) every file, or none (by default'
        write (output_unit, '(a)') '                     .F90, .F and the other suffixes gfortran preprocesses;'
        write (output_unit, '(a)') '                     every file, with Fortran 2028''s preprocessor, with -std=f2028)'
        write (output_unit, '(a)') '  -DNAME[=VALUE]     define a preprocessor macro; -UNAME undefines one'
        write (output_unit, '(a)') '  -std=f2008         check the program against a standard (f90, f95, f2003, f2008, f2018,'
        write (output_unit, '(a)') '                     f2023, f2028 as in its draft): later features and extensions are'
        write (output_unit, '(a)') '                     errors'
        write (output_unit, '(a)') '                     (legacy: no checks, and --compile gives gfortran -std=legacy)'
        write (output_unit, '(a)') '  -ffixed-form, -ffree-form  the source form of every file (by default, fixed for'
        write (output_unit, '(a)') '                     .f, .for, .ftn, .f77 and .fpp); -ffixed-line-length-n (72, or none)'
        write (output_unit, '(a)') '  -Idir              look for #include and INCLUDE files, gfortran module files (.mod), and'
        write (output_unit, '(a)') '                     with --dep module sources, in dir too'
        write (output_unit, '(a)') '  -Ldir, -lname, file.o, lib.a  objects and libraries of modules used through .mod files'
        write (output_unit, '(a)') '  --dep              read the files of the modules the program uses (found in its directory,'
        write (output_unit, '(a)') '                     then the -I directories) before it, in the order they need'
        write (output_unit, '(a)') '  --deps-list        with --dep, write the files in that order (an @list) instead of running'
        write (output_unit, '(a)') '  --fpm [name]       run a program of the fpm package in the current directory (the'
        write (output_unit, '(a)') '                     executable name, or the only one), its modules found as --dep finds them'
        write (output_unit, '(a)') '  --test [name]      run a test of the package (all of them without a name); --example too'
        write (output_unit, '(a)') '  --emit-fortran     write Fortran generated from the program (to -o file, or standard output)'
        write (output_unit, '(a)') '  --compile          build an executable (-o file) from the generated Fortran'
        write (output_unit, '(a)') '                     (--fc compiler or SFORT_FC: gfortran, ifx, ifort, flang or another; flags'
        write (output_unit, '(a)') '                     from SFORT_FC_FLAGS, default -O2 -ffp-contract=off, for ifx /O2 /fp:precise)'
        write (output_unit, '(a)') '  file.c             with --compile, a C source compiled and linked with the program, which'
        write (output_unit, '(a)') '                     calls it through BIND(C) interfaces (--cc compiler or SFORT_CC, gcc by'
        write (output_unit, '(a)') '                     default; flags from SFORT_CC_FLAGS, default -O2)'
        write (output_unit, '(a)') '  --c-interfaces file.c  write a module of BIND(C) interfaces to the functions of a C source'
        write (output_unit, '(a)') '                     or header (file.h), with types for its structures (-o file, or standard'
        write (output_unit, '(a)') '                     output; --module-name, or file_c); lines marked "check" need a look'
        write (output_unit, '(a)') '  --keep-generated   with --compile, keep the generated source as name.sfort.f90'
        write (output_unit, '(a)') '  --keep-unused      with --emit-fortran or --compile, keep procedures and modules that'
        write (output_unit, '(a)') '                     nothing refers to, and unused local variables (by default they'
        write (output_unit, '(a)') '                     are left out)'
        write (output_unit, '(a)') '  --keep-goto        with --emit-fortran or --compile, keep GO TO statements, arithmetic IFs'
        write (output_unit, '(a)') '                     and computed GO TOs as written (by default those that form loops'
        write (output_unit, '(a)') '                     and branches become DO, IF and SELECT CASE constructs)'
        write (output_unit, '(a)') '  --keep-if-chains   with --emit-fortran or --compile, keep IF constructs that test one'
        write (output_unit, '(a)') '                     variable against constants as written (by default those with three'
        write (output_unit, '(a)') '                     or more tests become SELECT CASE constructs)'
        write (output_unit, '(a)') '  --keep-sections    with --emit-fortran or --compile, keep a section that is all of an'
        write (output_unit, '(a)') '                     array, x(1:n) of x(n), as written (by default it becomes x)'
        write (output_unit, '(a)') '  --keep-intrinsic-args  with --emit-fortran or --compile, keep arguments of intrinsics as'
        write (output_unit, '(a)') '                     written (by default dim=, kind=, mask=, back=, ncopies= are written)'
        write (output_unit, '(a)') '  --keep-allocates   with --emit-fortran or --compile, keep successive ALLOCATE and'
        write (output_unit, '(a)') '                     DEALLOCATE statements apart (by default joined where they can be)'
        write (output_unit, '(a)') '  --keep-blank-writes  with --emit-fortran or --compile, keep WRITEs of an empty line'
        write (output_unit, '(a)') '                     next to a formatted WRITE (by default / in its format)'
        write (output_unit, '(a)') '  --keep-common      with --emit-fortran or --compile, keep COMMON blocks as written (by'
        write (output_unit, '(a)') '                     default a block laid out alike in every unit becomes a module)'
        write (output_unit, '(a)') '  --keep-external    with --emit-fortran or --compile, keep external procedures as written'
        write (output_unit, '(a)') '                     (by default they become the procedures of one module, named after'
        write (output_unit, '(a)') '                     the first file with _procs, so that every call has an interface)'
        write (output_unit, '(a)') '  --interfaces       keep external procedures external, and write a module of interfaces'
        write (output_unit, '(a)') '                     for them instead (named with _interfaces), which their callers USE'
        write (output_unit, '(a)') '  --module-name NAME the name of that module'
        write (output_unit, '(a)') '  --library-module NAME=FILE  with --emit-fortran or --compile, the external'
        write (output_unit, '(a)') '                     procedures of source file FILE are those of a module NAME (written'
        write (output_unit, '(a)') '                     by --emit-fortran --keep-unused --module-name NAME FILE): they'
        write (output_unit, '(a)') '                     are left out, and the units calling them USE NAME'
        write (output_unit, '(a)') '  --intents=all      with --emit-fortran or --compile, the INTENTs given dummies without:'
        write (output_unit, '(a)') '                     none; sure (IN, OUT, and INOUT where every call changes one); all'
        write (output_unit, '(a)') '                     (the default: also INOUT for one changed only sometimes, unless a'
        write (output_unit, '(a)') '                     call passes it a constant or expression; sure where there is no'
        write (output_unit, '(a)') '                     main program); every (also INOUT for one a library changes only'
        write (output_unit, '(a)') '                     sometimes, its users'' calls passing a copy of a constant)'
        write (output_unit, '(a)') '  --procedure-interfaces=passed'
        write (output_unit, '(a)') '                     with --emit-fortran or --compile, the dummy procedures given an'
        write (output_unit, '(a)') '                     abstract interface, PROCEDURE(name): none; passed (the default:'
        write (output_unit, '(a)') '                     those the file passes only its own procedures, alike); all (also'
        write (output_unit, '(a)') '                     those no call of the file reaches, given a PURE interface assumed'
        write (output_unit, '(a)') '                     from how they are called, which the procedures passed must match);'
        write (output_unit, '(a)') '                     functions (instead of all, for a library whose users pass their'
        write (output_unit, '(a)') '                     own procedures: an interface that is not PURE, a function''s'
        write (output_unit, '(a)') '                     arguments INTENT(IN) scalars, a subroutine''s IN where what is'
        write (output_unit, '(a)') '                     passed cannot be changed, else INOUT, arrays only whole ones whose'
        write (output_unit, '(a)') '                     bounds are constants or passed too; with --library-module, the'
        write (output_unit, '(a)') '                     procedures passed to them take those INTENTs)'
        write (output_unit, '(a)') '  --error-stop       with --emit-fortran or --compile, write a STOP outside the main'
        write (output_unit, '(a)') '                     program as ERROR STOP, the constant message printed just before'
        write (output_unit, '(a)') '                     it as its code where it has none or 1 (--verbose lists them)'
        write (output_unit, '(a)') '  --partial          with --emit-fortran or --compile, where sfort rejects some program'
        write (output_unit, '(a)') '                     units, write Fortran for the rest and copy those as written (each'
        write (output_unit, '(a)') '                     reported, with the error; the procedures are kept external)'
        write (output_unit, '(a)') '  --keep-statement-functions  with --emit-fortran or --compile, keep statement'
        write (output_unit, '(a)') '                     functions rather than make them internal functions'
        write (output_unit, '(a)') '  --simple=comment   with --emit-fortran or --compile, mark "! could be simple" the'
        write (output_unit, '(a)') '                     external procedures that could be SIMPLE (F2023), which compilers'
        write (output_unit, '(a)') '                     do not accept yet (--verbose lists why others could not)'
        write (output_unit, '(a)') '  --no-comments      with --emit-fortran or --compile, leave out the source''s comments'
        write (output_unit, '(a)') '                     (not directives such as !$omp)'
        write (output_unit, '(a)') '  --newunit          with --emit-fortran or --compile, open a file with NEWUNIT= where'
        write (output_unit, '(a)') '                     a free-unit search (a subroutine setting its argument from an'
        write (output_unit, '(a)') '                     INQUIRE (UNIT=, OPENED=) loop) is called just before, and leave'
        write (output_unit, '(a)') '                     the call out'
        write (output_unit, '(a)') '  --assumed-shape    with --emit-fortran or --compile, declare an explicit-shape dummy'
        write (output_unit, '(a)') '                     of rank 1 assumed shape, x(:) for x(n), where every call in the'
        write (output_unit, '(a)') '                     program passes an array of rank 1 (not an element) and the'
        write (output_unit, '(a)') '                     procedure uses only its elements and bounded sections'
        write (output_unit, '(a)') '  --callback-shape=assumed  with --procedure-interfaces=functions, an array a'
        write (output_unit, '(a)') '                     library passes a dummy procedure without its bounds, call f(t, y, dy),'
        write (output_unit, '(a)') '                     is assumed shape in the interface, y(:), and the program''s procedures'
        write (output_unit, '(a)') '                     passed declare theirs so (the library''s users must too); default explicit,'
        write (output_unit, '(a)') '                     which leaves the dummy procedure EXTERNAL'
        write (output_unit, '(a)') '  --assumed-shape-wrappers  with --emit-fortran or --compile, add a module <module>_as'
        write (output_unit, '(a)') '                     of wrappers taking explicit-shape arrays assumed shape, total(x, s)'
        write (output_unit, '(a)') '                     for total(n, x, s) with x(n), n = size(x), and a generic of both'
        write (output_unit, '(a)') '  --keep-relations   with --emit-fortran or --compile, keep a relation with a constant'
        write (output_unit, '(a)') '                     on the left as written (by default 0.0 < m is written m > 0.0,'
        write (output_unit, '(a)') '                     but not in a range, 0.0 < t .and. t < 1.0)'
        write (output_unit, '(a)') '  --keep-if-constructs  with --emit-fortran or --compile, keep an IF construct with no'
        write (output_unit, '(a)') '                     ELSE and one statement in its body (by default written as an IF'
        write (output_unit, '(a)') '                     statement, if (c) x = 1, where that fits on a line)'
        write (output_unit, '(a)') '  --tight-products   with --emit-fortran or --compile, write a * b * f(x) at the top of'
        write (output_unit, '(a)') '                     an expression without blanks, as a*b*f(x)'
        write (output_unit, '(a)') '  --sentence-case-comments  with --emit-fortran or --compile, write comments in'
        write (output_unit, '(a)') '                     capitals only in sentence case'
        write (output_unit, '(a)') '  --rename-intrinsic-names  with --emit-fortran or --compile, rename a variable or'
        write (output_unit, '(a)') '                     named constant with the name of an intrinsic function (sum as'
        write (output_unit, '(a)') '                     sum_; --verbose lists them either way)'
        write (output_unit, '(a)') '  --share-constants  with --emit-fortran or --compile, define once, in a module'
        write (output_unit, '(a)') '                     sfort_constants, named constants that several units define'
        write (output_unit, '(a)') '                     alike (--verbose lists them either way)'
        write (output_unit, '(a)') '  --named-constants  with --emit-fortran or --compile, write as named constants the'
        write (output_unit, '(a)') '                     local variables given a value once, by an initializer or by'
        write (output_unit, '(a)') '                     an assignment at the start of the executable part, that'
        write (output_unit, '(a)') '                     nothing changes (without it, only those with an initializer'
        write (output_unit, '(a)') '                     whose uses gfortran folds alike as it compiles)'
        write (output_unit, '(a)') '  --keep-function-results  with --emit-fortran or --compile, write functions without'
        write (output_unit, '(a)') '                     RESULT as written, not with RESULT(name_res)'
        write (output_unit, '(a)') '  --keep-specific-names  with --emit-fortran or --compile, keep specific names of'
        write (output_unit, '(a)') '                     intrinsics (FLOAT, DSQRT, AMAX1) rather than their generics'
        write (output_unit, '(a)') '  --keep-rule-comments  with --emit-fortran or --compile, keep comment lines with no'
        write (output_unit, '(a)') '                     letter or digit, such as !--------'
        write (output_unit, '(a)') '  --no-private       with --emit-fortran or --compile, leave modules PUBLIC by default'
        write (output_unit, '(a)') '                     rather than PRIVATE with PUBLIC for what other units use'
        write (output_unit, '(a)') '  --keep-element-assignments'
        write (output_unit, '(a)') '                     with --emit-fortran or --compile, write assignments to'
        write (output_unit, '(a)') '                     consecutive elements of an array one by one rather than as'
        write (output_unit, '(a)') '                     one assignment to a section, a(1:3) = [x, y, z]'
        write (output_unit, '(a)') '  --double-precision=dp|keep'
        write (output_unit, '(a)') '                     with --emit-fortran or --compile: dp (the default) writes DOUBLE'
        write (output_unit, '(a)') '                     PRECISION, REAL(8) and REAL*8 as REAL(KIND=dp), DOUBLE COMPLEX'
        write (output_unit, '(a)') '                     and COMPLEX*16 as COMPLEX(KIND=dp), DBLE(x) as REAL(x, KIND=dp),'
        write (output_unit, '(a)') '                     with dp = KIND(1.0D0) in a module sfort_kinds; keep, as written'
        write (output_unit, '(a)') '  --elemental[=pure|impure|none]'
        write (output_unit, '(a)') '                     with --emit-fortran or --compile, declare ELEMENTAL each external'
        write (output_unit, '(a)') '                     procedure that may be: pure (the same as --elemental) those that'
        write (output_unit, '(a)') '                     are PURE, impure also the others (IMPURE ELEMENTAL); none, the'
        write (output_unit, '(a)') '                     default, none'
        write (output_unit, '(a)') '  --implicit-none=external'
        write (output_unit, '(a)') '                     with --emit-fortran or --compile, IMPLICIT NONE as written: external'
        write (output_unit, '(a)') '                     (the default) IMPLICIT NONE (TYPE, EXTERNAL), F2018, with EXTERNAL'
        write (output_unit, '(a)') '                     for each procedure called without an interface; type, plain'
        write (output_unit, '(a)') '                     IMPLICIT NONE, for compilers without F2018'
        write (output_unit, '(a)') '  --no-pure          with --emit-fortran or --compile, declare no procedure PURE that is'
        write (output_unit, '(a)') '                     not so in the source (by default an external procedure is where'
        write (output_unit, '(a)') '                     it may be: no side effects, its dummies with INTENT)'
        write (output_unit, '(a)') '  --specifics        with --emit-fortran or --compile, write references to generic procedures'
        write (output_unit, '(a)') '                     and operators of modules as calls of the specific procedures they resolve'
        write (output_unit, '(a)') '                     to, leaving out generic interfaces no longer used'
        write (output_unit, '(a)') '  --dump-types       write the type of each expression to standard error (for developing sfort)'
        write (output_unit, '(a)') '  --version          print the version'
        write (output_unit, '(a)') 'Exit status: 0 success (or the STOP code), 1 source error, 2 runtime error.'
    end subroutine usage

    !> A step of the REPL, in a child process: arguments k.. are the program
    !> file, the state to restore and the state to save ('-' for none), the
    !> line from which statements run, the mode (run, query, vars, shapes or
    !> sizes) and, for vars, the names to show.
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
        if (mode /= 'vars' .and. mode /= 'shapes' .and. mode /= 'sizes' .and. mode /= 'module' .and. size(a) >= 6) &
            step_time_file = trim(a(6))
        call system_clock(clock_start, clock_rate)
        call set_source_name('repl')
        call read_source(trim(a(1)), src)
        ! (Modules of gfortran module files: their stubs first, as files of
        ! their own, the buffer's lines shifted by their length.)
        call repl_stubs(src, skip)
        repl_skip_line = skip
        call register_native(src)
        ! (LET and CONST: the type of the probe's selector, into file a(3);
        ! nothing runs.)
        if (mode == 'type') probe_name = 'sfort_probe_'
        call compile_program(parse_source(src))
        if (mode == 'type') then
            if (.not. allocated(probe_decl)) probe_decl = ''
            open (newunit=i, file=trim(a(3)), status='replace', action='write')
            write (i, '(a)') probe_decl
            close (i)
            call quit(0)
        end if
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
        if (mode == 'module') then
            call show_module(trim(a(6)))
            call quit(0)
        end if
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

    !> The REPL's .module m: what USE m makes accessible, with the current
    !> values of its named constants and variables.
    subroutine show_module(mname)
        character(*), intent(in) :: mname
        type(string_t), allocatable :: lines(:)
        logical, allocatable :: isarr(:)
        integer, allocatable :: banks(:), ids(:), kinds(:)
        logical :: found
        integer :: i
        call repl_module_listing(mname, found, lines, isarr, banks, ids, kinds)
        if (.not. found) then
            write (error_unit, '(a)') 'repl: no module "'//mname//'" in the session (.load its file, or enter it)'
            return
        end if
        if (size(lines) == 0) write (output_unit, '(a)') 'module '//mname//' makes nothing accessible'
        do i = 1, size(lines)
            if (banks(i) /= 0) then
                write (output_unit, '(a)') lines(i)%s//repl_value_text(isarr(i), banks(i), ids(i), kinds(i))
            else
                write (output_unit, '(a)') lines(i)%s
            end if
        end do
    end subroutine show_module

    !> At the end of a step (normal, or STOP): the times, then the state.
    subroutine save_step()
        integer(i8) :: clock_end
        integer :: u
        call system_clock(clock_end)
        if (len(step_time_file) > 0) then
            open (newunit=u, file=step_time_file, status='replace', action='write')
            write (u, '(es24.16, 1x, es24.16)') real(clock_compiled - clock_start, kind=dp)/real(clock_rate, kind=dp), &
                real(clock_end - clock_compiled, kind=dp)/real(clock_rate, kind=dp)
            close (u)
        end if
        if (step_state_out /= '-') call repl_save(step_state_out)
    end subroutine save_step

    !> @manifest: a file listing source files in compilation order, one a line,
    !> appended to paths. Blank lines and lines starting with # or ! are
    !> ignored; a relative path is relative to the manifest's directory.
    !> --dep: paths, the files given, become the files the program needs in
    !> the order they need: each after the files of the modules it uses and
    !> before its submodules.
    subroutine resolve_deps(paths)
        type(string_t), allocatable, intent(inout) :: paths(:)
        type(string_t), allocatable :: dirs(:), names(:), order(:)
        character(:), allocatable :: d
        integer :: k, j, g
        ndfiles = 0
        allocate (dfiles(16), order(0))
        do k = 1, size(paths)
            call add_dep_file(paths(k)%s, 0)
        end do
        if (.not. allocated(dep_dirs)) then
            ! (The directory of the first file, as written; then the -I ones,
            ! each its own search group.)
            d = paths(1)%s
            do k = len(d), 1, -1
                if (d(k:k) == '/' .or. d(k:k) == '\') exit
            end do
            dep_dirs = [string_t(d(1:k))]
            do k = 1, size(inc_dirs)
                dep_dirs = [dep_dirs, string_t(inc_dirs(k)%s)]
            end do
            dep_groups = [(k, k = 1, size(dep_dirs))]
        end if
        allocate (dirs(0))
        do k = 1, size(dep_dirs)
            d = with_sep(dep_dirs(k)%s)
            dirs = [dirs, string_t(d)]
            call list_sources(d, names)
            do j = 1, size(names)
                if (dep_index(d//names(j)%s) == 0) call add_dep_file(d//names(j)%s, dep_groups(k))
            end do
        end do
        do k = 1, ndfiles
            if (dfiles(k)%group == 0) call place(k)
        end do
        if (deps_list) then
            do k = 1, size(order)
                write (output_unit, '(a)') order(k)%s
            end do
            call quit(0)
        end if
        paths = order
    contains
        recursive subroutine place(f)
            integer, intent(in) :: f
            integer :: q, h, c
            if (dfiles(f)%state == 2) return
            dfiles(f)%state = 1
            do q = 1, size(dfiles(f)%needs)
                h = provider(dfiles(f)%needs(q)%s, f)
                if (h == 0 .or. h == f) cycle
                if (dfiles(h)%state == 1) call dep_fail('the modules of '//dfiles(f)%path//' and '//dfiles(h)%path// &
                                                        ' depend on each other')
                call place(h)
            end do
            dfiles(f)%state = 2
            order = [order, string_t(dfiles(f)%path)]
            ! Then the submodules of what f defines.
            do q = 1, size(dfiles(f)%provides)
                do c = 1, ndfiles
                    if (dfiles(c)%program .or. dfiles(c)%state /= 0) cycle
                    if (has(dfiles(c)%parents, dfiles(f)%provides(q)%s)) call place(c)
                end do
            end do
        end subroutine place

        !> The file that defines module (or submodule) key, needed by file f:
        !> a file given to sfort, else the first directory that has one.
        integer function provider(key, f) result(h)
            character(*), intent(in) :: key
            integer, intent(in) :: f
            integer :: g, c
            if (has(dfiles(f)%provides, key)) then
                h = f
                return
            end if
            if (intrinsic_module(key)) then
                h = 0
                return
            end if
            do g = 0, maxval([0, dep_groups])
                h = 0
                do c = 1, ndfiles
                    if (dfiles(c)%group /= g .or. dfiles(c)%program .and. g > 0) cycle
                    if (.not. has(dfiles(c)%provides, key)) cycle
                    if (h /= 0) call dep_fail(what(key)//' is defined in both '//dfiles(h)%path//' and '// &
                                              dfiles(c)%path)
                    h = c
                end do
                if (h /= 0) return
            end do
            call dep_fail(what(key)//', which '//dfiles(f)%path//' uses, is not defined in any file in '// &
                          where_searched())
        end function provider

        function what(key) result(w)
            character(*), intent(in) :: key
            character(:), allocatable :: w
            if (index(key, ':') > 0) then
                w = 'submodule "'//key(index(key, ':') + 1:)//'" of module "'//key(1:index(key, ':') - 1)//'"'
            else
                w = 'module "'//key//'"'
            end if
        end function what

        function where_searched() result(w)
            character(:), allocatable :: w
            integer :: g
            w = ''
            do g = 1, size(dirs)
                if (g > 1) w = w//', '
                if (len(dirs(g)%s) == 0) then
                    w = w//'.'
                else
                    w = w//dirs(g)%s
                end if
            end do
        end function where_searched
    end subroutine resolve_deps

    !> d, ending with a separator unless empty.
    function with_sep(d) result(r)
        character(*), intent(in) :: d
        character(:), allocatable :: r
        r = d
        if (len(r) == 0) return
        if (r(len(r):len(r)) /= '/' .and. r(len(r):len(r)) /= '\') r = r//sep()
    end function with_sep

    !> The files (or with dirs, the subdirectories) in directory d ('' the
    !> current one).
    subroutine list_dir(d, names, dirs)
        character(*), intent(in) :: d
        type(string_t), allocatable, intent(out) :: names(:)
        logical, intent(in) :: dirs
        character(:), allocatable :: tmp, cmd, text, nm, dd
        integer :: es, cs, i, j, k
        logical :: there
        allocate (names(0))
        dd = d
        if (len(dd) == 0) dd = '.'
        call make_dir(cache_dir())
        tmp = cache_dir()//sep()//'dir_'//hash_hex(dd//merge('d', 'f', dirs))//'_'//process_tag()//'.txt'
        if (windows()) then
            cmd = '"dir /b '//merge('/ad ', '/a-d', dirs)//' "'//dd//'" > "'//tmp//'" 2> nul"'
        else
            ! (LC_ALL=C: in byte order, as on Linux, not the locale's, which on
            ! macOS puts util_copy.f90 before util.f90.)
            cmd = 'LC_ALL=C ls -1 -p "'//dd//'" > "'//tmp//'" 2> /dev/null'
        end if
        call execute_command_line(cmd, exitstat=es, cmdstat=cs)
        inquire (file=tmp, exist=there)
        if (.not. there) return
        call read_source(tmp, text)
        open (newunit=k, file=tmp, status='old', iostat=es)
        if (es == 0) close (k, status='delete')
        i = 1
        do while (i <= len(text))
            j = index(text(i:), achar(10))
            if (j == 0) j = len(text) - i + 2
            nm = trim(text(i:i + j - 2))
            i = i + j
            if (len(nm) == 0) cycle
            if (.not. windows()) then
                ! (ls -p marks directories with a "/".)
                if ((nm(len(nm):len(nm)) == '/') .neqv. dirs) cycle
                if (dirs) nm = nm(1:len(nm) - 1)
            end if
            names = [names, string_t(nm)]
        end do
    end subroutine list_dir

    !> d and its subdirectories, at any depth.
    recursive subroutine dir_tree(d, all)
        character(*), intent(in) :: d
        type(string_t), allocatable, intent(inout) :: all(:)
        type(string_t), allocatable :: subs(:)
        character(:), allocatable :: top
        integer :: k
        ! (In steps: gfortran 16.2 fails with an internal error on a function
        ! result of deferred length in the constructor.)
        top = with_sep(d)
        all = [all, string_t(top)]
        call list_dir(d, subs, .true.)
        do k = 1, size(subs)
            call dir_tree(with_sep(d)//subs(k)%s, all)
        end do
    end subroutine dir_tree

    logical function is_dir(d)
        character(*), intent(in) :: d
        integer :: u, ios
        ! (A directory is one that a file can be looked for in: "d/.".)
        inquire (file=with_sep(d)//'.', exist=is_dir)
        if (is_dir) return
        open (newunit=u, file=with_sep(d)//'sfort_probe.tmp', status='new', iostat=ios)
        if (ios == 0) then
            close (u, status='delete')
            is_dir = .true.
        end if
    end function is_dir

    !> `--fpm`: the program to run and where --dep looks for its modules, from
    !> fpm.toml and those of the package's dependencies. paths holds the name
    !> given, if any.
    subroutine fpm_setup(paths)
        type(string_t), allocatable, intent(inout) :: paths(:)
        type(toml_entry_t), allocatable :: e(:)
        type(string_t), allocatable :: tnames(:), tmains(:), tdirs(:), pkg_dirs(:), pkg_names(:), found(:), tree(:)
        character(:), allocatable :: pkg, version, want, kind_table, default_dir, sdir, m, nm, v, dep_dir
        character(256) :: deps(256)
        integer :: n, k, j, q, ndeps, t, p, pass
        logical :: auto
        call toml_read('fpm.toml', e, n)
        pkg = toml_get(e, n, '', 0, 'name', '')
        if (len(pkg) == 0) call fpm_fail('fpm.toml has no name')
        version = toml_get(e, n, '', 0, 'version', '0.0.0')
        want = ''
        if (size(paths) > 1) call fpm_fail('give one program name')
        if (size(paths) == 1) want = paths(1)%s
        select case (fpm_kind)
        case ('test')
            kind_table = 'test'
            default_dir = 'test'
        case ('example')
            kind_table = 'example'
            default_dir = 'example'
        case default
            kind_table = 'executable'
            default_dir = 'app'
        end select
        ! The programs: those fpm.toml lists, then (unless auto-... is
        ! false) those found in the default directory, named after their
        ! files (main.f90: the package, or package-test, package-example).
        allocate (tnames(0), tmains(0), tdirs(0))
        do k = 1, toml_count(e, n, kind_table)
            nm = toml_get(e, n, kind_table, k, 'name', '')
            sdir = toml_get(e, n, kind_table, k, 'source-dir', default_dir)
            m = toml_get(e, n, kind_table, k, 'main', 'main.f90')
            tnames = [tnames, string_t(nm)]
            tdirs = [tdirs, string_t(sdir)]
            ! (In steps: see dir_tree.)
            block
                character(:), allocatable :: w
                w = with_sep(sdir)//m
                tmains = [tmains, string_t(w)]
            end block
        end do
        auto = toml_get(e, n, 'build', 0, 'auto-'//trim(kind_table)//'s', 'true') == 'true'
        if (kind_table == 'executable') auto = toml_get(e, n, 'build', 0, 'auto-executables', 'true') == 'true'
        if (auto .and. is_dir(default_dir)) then
            allocate (tree(0))
            call dir_tree(default_dir, tree)
            do q = 1, size(tree)
                call list_sources(tree(q)%s, found)
                do j = 1, size(found)
                    m = tree(q)%s//found(j)%s
                    if (has(tmains, m)) cycle
                    if (.not. has_program(m)) cycle
                    nm = found(j)%s(1:index(found(j)%s, '.', back=.true.) - 1)
                    if (nm == 'main') then
                        nm = pkg
                        if (fpm_kind /= 'exe') nm = pkg//'-'//trim(fpm_kind)
                    end if
                    tnames = [tnames, string_t(nm)]
                    tdirs = [tdirs, string_t(default_dir)]
                    tmains = [tmains, string_t(m)]
                end do
            end do
        end if
        if (size(tnames) == 0) call fpm_fail('the package has no '//trim(merge('executable', fpm_kind//'  ', &
                                             fpm_kind == 'exe'))//' programs')
        t = 0
        if (len(want) > 0) then
            do k = 1, size(tnames)
                if (tnames(k)%s == want) t = k
            end do
            if (t == 0) call fpm_fail('the package has no '//trim(kind_table)//' named "'//want//'"; it has '// &
                                      joined(tnames))
        else if (size(tnames) == 1) then
            t = 1
        else if (fpm_kind == 'exe') then
            call fpm_fail('the package has several executables, '//joined(tnames)//'; name one: sfort --fpm NAME')
        else
            call run_each(tnames)
        end if
        ! Where modules are looked for: the program's directory, the
        ! package's library, then each dependency's (dev-dependencies too for
        ! tests and examples), in the order met; each with its
        ! subdirectories.
        allocate (dep_dirs(0), dep_groups(0), pkg_dirs(0), pkg_names(0))
        call add_group(tdirs(t)%s, 1)
        call add_library('', e, n, 2)
        pkg_dirs = [string_t('')]
        pkg_names = [string_t(pkg)]
        p = 0
        do while (p < size(pkg_dirs))
            p = p + 1
            if (p > 1) call toml_read(with_sep(pkg_dirs(p)%s)//'fpm.toml', e, n)
            do pass = 1, merge(2, 1, p == 1 .and. fpm_kind /= 'exe')
                call toml_keys(e, n, trim(merge('dependencies    ', 'dev-dependencies', pass == 1)), deps, ndeps)
                do k = 1, ndeps
                    nm = trim(deps(k))
                    if (has(pkg_names, nm)) cycle
                    v = toml_get(e, n, trim(merge('dependencies    ', 'dev-dependencies', pass == 1)), 0, &
                                 nm//'.path', '')
                    if (len(v) > 0) then
                        dep_dir = tidy_path(with_sep(pkg_dirs(p)%s)//v)
                    else
                        ! (Fetched by fpm: git and registry dependencies.)
                        dep_dir = 'build/dependencies/'//nm
                        if (.not. is_dir(dep_dir)) call fpm_fail('dependency "'//nm//'" is not in '//dep_dir// &
                                                                 '; run "fpm build" (or "fpm update") once to '// &
                                                                 'fetch it')
                        dep_dir = tidy_path(dep_dir)
                    end if
                    pkg_dirs = [pkg_dirs, string_t(dep_dir)]
                    pkg_names = [pkg_names, string_t(nm)]
                end do
            end do
            if (p > 1) call add_library(pkg_dirs(p)%s, e, n, p + 1)
        end do
        ! The settings of the package itself.
        call toml_read('fpm.toml', e, n)
        if (toml_get(e, n, 'fortran', 0, 'implicit-typing', 'false') == 'true') implicit_typing = .true.
        if (toml_get(e, n, 'fortran', 0, 'source-form', 'free') == 'fixed') &
            call fpm_fail('fixed source form is not supported')
        if (toml_has_table(e, n, 'preprocess.cpp')) then
            v = toml_get(e, n, 'preprocess', 0, 'cpp.suffixes', toml_get(e, n, 'preprocess.cpp', 0, 'suffixes', ''))
            if (index(ARRAY_SEP//v//ARRAY_SEP, ARRAY_SEP//'f90'//ARRAY_SEP) > 0) cpp_mode = 1
            v = toml_get(e, n, 'preprocess', 0, 'cpp.macros', toml_get(e, n, 'preprocess.cpp', 0, 'macros', ''))
            k = 1
            do while (len(v) > 0)
                j = index(v, ARRAY_SEP)
                if (j == 0) j = len(v) + 1
                m = replace_all(v(1:j - 1), '{version}', version)
                call add_cpp_option('D', m)
                if (j > len(v)) exit
                v = v(j + 1:)
            end do
        end if
        paths = [string_t(tmains(t)%s)]
        want_dep = .true.
        if (.not. allocated(out_path) .and. compile_exe) then
            out_path = tnames(t)%s
            if (windows()) out_path = out_path//'.exe'
        end if
    contains
        subroutine add_group(d, g)
            character(*), intent(in) :: d
            integer, intent(in) :: g
            type(string_t), allocatable :: all(:)
            integer :: q
            if (.not. is_dir(d)) return
            allocate (all(0))
            call dir_tree(d, all)
            do q = 1, size(all)
                dep_dirs = [dep_dirs, all(q)]
                dep_groups = [dep_groups, g]
            end do
        end subroutine add_group

        !> The library of the package in directory root (its manifest e):
        !> search group g, and its include directories.
        subroutine add_library(root, e, n, g)
            character(*), intent(in) :: root
            type(toml_entry_t), intent(in) :: e(:)
            integer, intent(in) :: n, g
            character(:), allocatable :: s, inc
            integer :: j
            s = toml_get(e, n, 'library', 0, 'source-dir', 'src')
            call add_group(with_sep(root)//s, g)
            inc = toml_get(e, n, 'library', 0, 'include-dir', 'include')
            do while (len(inc) > 0)
                j = index(inc, ARRAY_SEP)
                if (j == 0) j = len(inc) + 1
                if (is_dir(with_sep(root)//inc(1:j - 1))) call add_cpp_option('I', with_sep(root)//inc(1:j - 1))
                if (j > len(inc)) exit
                inc = inc(j + 1:)
            end do
        end subroutine add_library

        function joined(list) result(r)
            type(string_t), intent(in) :: list(:)
            character(:), allocatable :: r
            integer :: q
            r = ''
            do q = 1, size(list)
                if (q > 1) r = r//', '
                r = r//list(q)%s
            end do
        end function joined
    end subroutine fpm_setup

    !> --test or --example without a name: each program in turn, in a child
    !> sfort; then the count of those that failed.
    subroutine run_each(names)
        type(string_t), intent(in) :: names(:)
        character(:), allocatable :: self, cmd, failed
        integer :: k, es, cs, ln, nfail
        call get_command_argument(0, length=ln)
        allocate (character(ln) :: self)
        call get_command_argument(0, self)
        failed = ''
        nfail = 0
        do k = 1, size(names)
            cmd = '"'//self//'" --'//trim(fpm_kind)//' '//names(k)%s
            if (implicit_typing) cmd = cmd//' --implicit-typing'
            if (wrap_ints) cmd = cmd//' -fwrapv'
            if (complex_as_real) cmd = cmd//' --complex-as-real'
            if (allow_undefined) cmd = cmd//' --allow-undefined'
            if (allocated(init_flags)) cmd = cmd//init_flags
            if (windows()) cmd = '"'//cmd//'"'
            flush (output_unit)
            call execute_command_line(cmd, exitstat=es, cmdstat=cs)
            if (cs /= 0 .or. es /= 0) then
                nfail = nfail + 1
                if (len(failed) > 0) failed = failed//', '
                failed = failed//names(k)%s
            end if
        end do
        if (nfail > 0) then
            write (error_unit, '(a)') 'sfort: '//int_str(int(nfail, kind=i8))//' of '//int_str(int(size(names), kind=i8))// &
                ' '//trim(fpm_kind)//' programs failed: '//failed
            call quit(1)
        end if
        call quit(0)
    end subroutine run_each

    logical function has_program(path)
        character(*), intent(in) :: path
        type(dep_file_t) :: f
        call scan_units(path, f)
        has_program = f%program
    end function has_program

    function replace_all(s, a, b) result(r)
        character(*), intent(in) :: s, a, b
        character(:), allocatable :: r
        integer :: k
        r = s
        do
            k = index(r, a)
            if (k == 0) exit
            r = r(1:k - 1)//b//r(k + len(a):)
        end do
    end function replace_all

    !> Path p with one kind of separator and "d/.." and "./" taken out.
    function tidy_path(p) result(r)
        character(*), intent(in) :: p
        character(:), allocatable :: r, part
        type(string_t), allocatable :: parts(:)
        integer :: i, j, k
        allocate (parts(0))
        i = 1
        do while (i <= len(p))
            j = scan(p(i:), '/\')
            if (j == 0) j = len(p) - i + 2
            part = p(i:i + j - 2)
            i = i + j
            if (part == '.' .or. len(part) == 0) cycle
            k = size(parts)
            if (part == '..' .and. k > 0) then
                if (parts(k)%s /= '..') then
                    parts = parts(1:k - 1)
                    cycle
                end if
            end if
            parts = [parts, string_t(part)]
        end do
        r = ''
        if (len(p) > 0) then
            if (p(1:1) == '/' .or. p(1:1) == '\') r = sep()
        end if
        do k = 1, size(parts)
            if (k > 1) r = r//sep()
            r = r//parts(k)%s
        end do
    end function tidy_path

    subroutine fpm_fail(msg)
        character(*), intent(in) :: msg
        write (error_unit, '(a)') 'sfort: --fpm: '//msg
        call quit(EXIT_SOURCE_ERROR)
    end subroutine fpm_fail

    logical function intrinsic_module(name)
        character(*), intent(in) :: name
        select case (name)
        case ('iso_fortran_env', 'iso_c_binding', 'ieee_arithmetic', 'ieee_exceptions', 'ieee_features', &
              'omp_lib', 'omp_lib_kinds', 'openacc')
            intrinsic_module = .true.
        case default
            intrinsic_module = .false.
        end select
    end function intrinsic_module

    logical function has(list, s)
        type(string_t), intent(in) :: list(:)
        character(*), intent(in) :: s
        integer :: k
        has = .false.
        do k = 1, size(list)
            if (list(k)%s == s) then
                has = .true.
                return
            end if
        end do
    end function has

    subroutine dep_fail(msg)
        character(*), intent(in) :: msg
        write (error_unit, '(a)') 'sfort: --dep: '//msg
        call quit(EXIT_SOURCE_ERROR)
    end subroutine dep_fail

    integer function dep_index(path) result(k)
        character(*), intent(in) :: path
        do k = 1, ndfiles
            if (dfiles(k)%path == path) return
        end do
        k = 0
    end function dep_index

    !> Record file path of search group g, with what it defines and needs.
    subroutine add_dep_file(path, g)
        character(*), intent(in) :: path
        integer, intent(in) :: g
        type(dep_file_t), allocatable :: tmp(:)
        if (ndfiles == size(dfiles)) then
            allocate (tmp(2*ndfiles))
            tmp(1:ndfiles) = dfiles(1:ndfiles)
            call move_alloc(tmp, dfiles)
        end if
        ndfiles = ndfiles + 1
        dfiles(ndfiles)%path = path
        dfiles(ndfiles)%group = g
        call scan_units(path, dfiles(ndfiles))
    end subroutine add_dep_file

    !> The source files (by suffix) in directory dir ('' the current one).
    subroutine list_sources(dir, names)
        character(*), intent(in) :: dir
        type(string_t), allocatable, intent(out) :: names(:)
        type(string_t), allocatable :: all(:)
        integer :: j, k
        call list_dir(dir, all, .false.)
        allocate (names(0))
        do j = 1, size(all)
            k = index(all(j)%s, '.', back=.true.)
            if (k == 0) cycle
            select case (lower(all(j)%s(k + 1:)))
            case ('f90', 'f95', 'f03', 'f08', 'f18', 'f23', 'f', 'for', 'ftn', 'f77', 'fpp')
                names = [names, all(j)]
            end select
        end do
    end subroutine list_sources

    !> What file path defines and needs: its MODULE, SUBMODULE, PROGRAM and
    !> USE statements, after preprocessing if it is preprocessed.
    subroutine scan_units(path, f)
        character(*), intent(in) :: path
        type(dep_file_t), intent(inout) :: f
        character(:), allocatable :: text, ln, out, inc, st, w, rest
        integer :: i, j, local, k, p, q
        logical :: pp
        allocate (f%provides(0), f%needs(0), f%parents(0))
        inquire (file=path, exist=pp)
        if (.not. pp) call dep_fail('cannot find '//path)
        call read_source(path, text)
        pp = preprocessed(path)
        if (fixed_form(path) .and. .not. pp) text = fixed_to_free(text, fixed_len)
        if (pp) then
            call set_source_name(path)
            call start_cpp(fixed_form(path))
        end if
        local = 0
        i = 1
        do while (i <= len(text))
            j = index(text(i:), achar(10))
            if (j == 0) j = len(text) - i + 2
            j = i + j - 1
            local = local + 1
            ln = text(i:j - 1)
            i = j + 1
            if (pp) then
                call cpp_line(ln, local, local, path, out, inc)
                ln = out
            end if
            ln = lower(strip_comment(ln))
            ! (Statements separated by semicolons.)
            do while (len_trim(ln) > 0)
                k = index(ln, ';')
                if (k == 0) k = len(ln) + 1
                st = trim(adjustl(ln(1:k - 1)))
                if (k > len(ln)) then
                    ln = ''
                else
                    ln = ln(k + 1:)
                end if
                call words(st, w, rest)
                select case (w)
                case ('use')
                    if (len(rest) == 0) cycle
                    if (rest(1:1) == ',') then
                        ! use, intrinsic :: m (or non_intrinsic)
                        p = index(rest, '::')
                        if (p == 0) cycle
                        if (index(rest(1:p), 'non_intrinsic') == 0 .and. index(rest(1:p), 'intrinsic') > 0) cycle
                        rest = adjustl(rest(p + 2:))
                    else if (len(rest) >= 2) then
                        if (rest(1:2) == '::') rest = adjustl(rest(3:))
                    end if
                    rest = name_at(rest)
                    if (len(rest) > 0 .and. .not. has(f%needs, rest)) f%needs = [f%needs, string_t(rest)]
                case ('module')
                    ! (MODULE name alone: not MODULE PROCEDURE or FUNCTION.)
                    if (len(rest) == 0) cycle
                    if (len(name_at(rest)) /= len_trim(rest)) cycle
                    if (rest == 'procedure') cycle
                    f%provides = [f%provides, string_t(trim(rest))]
                case ('submodule')
                    ! submodule (m[:p]) s: needs m (or m:p), provides m:s.
                    p = index(rest, '(')
                    q = index(rest, ')')
                    if (p /= 1 .or. q == 0) cycle
                    st = rest(p + 1:q - 1)
                    w = name_at(adjustl(rest(q + 1:)))
                    k = index(st, ':')
                    if (k > 0) then
                        rest = trim(adjustl(st(1:k - 1)))
                        st = rest//':'//trim(adjustl(st(k + 1:)))
                    else
                        rest = trim(adjustl(st))
                        st = rest
                    end if
                    f%needs = [f%needs, string_t(st)]
                    f%parents = [f%parents, string_t(st)]
                    f%provides = [f%provides, string_t(rest//':'//w)]
                case ('program')
                    if (len(rest) > 0) f%program = .true.
                end select
            end do
        end do
    contains
        subroutine words(s, w, rest)
            character(*), intent(in) :: s
            character(:), allocatable, intent(out) :: w, rest
            w = name_at(s)
            rest = adjustl(s(len(w) + 1:))
            rest = trim(rest)
            if (len(w) < len(s)) then
                ! ("use" must be followed by a blank, a comma or "::".)
                if (index(' ,:', s(len(w) + 1:len(w) + 1)) == 0) w = ''
            end if
        end subroutine words
    end subroutine scan_units

    !> The name at the start of s.
    function name_at(s) result(nm)
        character(*), intent(in) :: s
        character(:), allocatable :: nm
        integer :: k
        k = verify(s, 'abcdefghijklmnopqrstuvwxyz0123456789_')
        if (k == 0) k = len(s) + 1
        nm = s(1:k - 1)
    end function name_at

    !> Line s without its comment.
    function strip_comment(s) result(r)
        character(*), intent(in) :: s
        character(:), allocatable :: r
        character(1) :: q
        integer :: k
        q = ' '
        do k = 1, len(s)
            if (q /= ' ') then
                if (s(k:k) == q) q = ' '
            else if (s(k:k) == '"' .or. s(k:k) == "'") then
                q = s(k:k)
            else if (s(k:k) == '!') then
                r = s(1:k - 1)
                return
            end if
        end do
        r = s
    end function strip_comment

    !> @manifest on the command line: the source files the file manifest lists
    !> (one a line; lines starting with # or ! are comments), relative paths
    !> taken relative to its directory, appended to paths.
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

    !> The program is the source files in the order given, as one text; the
    !> lines where each starts are recorded so that messages name the file.
    subroutine add_cpp_option(what, v)
        character(*), intent(in) :: what, v
        if (.not. allocated(cpp_opts)) allocate (cpp_opts(0), inc_dirs(0))
        if (what == 'I') then
            inc_dirs = [inc_dirs, string_t(v)]
        else
            cpp_opts = [cpp_opts, string_t(what//v)]
        end if
    end subroutine add_cpp_option

    !> The preprocessor at the start of a file (in fixed form if fixed):
    !> only the predefined and -D macros, as gfortran compiles each file by
    !> itself; the Fortran 2028 preprocessor with -std=f2028.
    subroutine start_cpp(fixed)
        logical, intent(in) :: fixed
        integer :: j
        call cpp_set_mode(std_level >= 2028)
        call cpp_set_form(fixed)
        call cpp_reset()
        do j = 1, size(cpp_opts)
            if (cpp_opts(j)%s(1:1) == 'D') then
                call cpp_define(cpp_opts(j)%s(2:))
            else
                call cpp_undef(cpp_opts(j)%s(2:))
            end if
        end do
    end subroutine start_cpp

    !> Whether to preprocess file path: with -cpp, or for the suffixes
    !> gfortran preprocesses; every file with -std=f2028, whose
    !> preprocessor is part of the language (but not with -nocpp).
    logical function preprocessed(path)
        character(*), intent(in) :: path
        integer :: k
        preprocessed = cpp_mode == 1 .or. (cpp_mode == 0 .and. std_level >= 2028)
        if (cpp_mode /= 0 .or. preprocessed) return
        k = index(path, '.', back=.true.)
        if (k == 0) return
        select case (path(k + 1:))
        case ('F', 'FOR', 'FTN', 'FPP', 'fpp', 'F90', 'F95', 'F03', 'F08', 'F18', 'F23')
            preprocessed = .true.
        end select
    end function preprocessed

    !> `-std`: a line of n characters in free form, at most 132 (10000 from
    !> Fortran 2023). The first one too long is reported once the program
    !> is compiled, so that an error before it comes first.
    subroutine check_line_length(n, line)
        integer, intent(in) :: n, line
        if (long_line > 0) return
        if (n > merge(10000, 132, std_level >= 2023)) long_line = line
    end subroutine check_line_length

    subroutine report_long_line()
        integer :: limit
        if (long_line == 0) return
        limit = merge(10000, 132, std_level >= 2023)
        call die(long_line, limit + 1, 'a line longer than '//int_str(int(limit, kind=i8))//' characters is not '// &
                 'allowed by '//std_name(std_level), EXIT_SOURCE_ERROR)
    end subroutine report_long_line

    !> Whether file path is in fixed form: by -ffixed-form or -ffree-form, or
    !> by its suffix, as gfortran tells.
    logical function fixed_form(path)
        character(*), intent(in) :: path
        integer :: k
        fixed_form = form_mode == 1
        if (form_mode /= 0) return
        k = index(path, '.', back=.true.)
        if (k == 0) return
        select case (lower(path(k + 1:)))
        case ('f', 'for', 'ftn', 'f77', 'fpp')
            fixed_form = .true.
        end select
    end function fixed_form

    subroutine read_sources(paths, src)
        type(string_t), intent(in) :: paths(:)
        character(:), allocatable, intent(out) :: src
        integer :: k, line, j, first
        src = ''
        line = 1
        call set_source_name(paths(1)%s)
        if (.not. allocated(cpp_opts)) allocate (cpp_opts(0), inc_dirs(0))
        do k = 1, size(paths)
            fixed_now = fixed_form(paths(k)%s)
            first = line
            if (preprocessed(paths(k)%s)) then
                call start_cpp(fixed_now)
                call add_file(paths(k)%s, src, line, [string_t(paths(k)%s)], 1)
            else
                call add_file(paths(k)%s, src, line, [string_t(paths(k)%s)], 0)
            end if
            if (fixed_now) call add_fixed_range(first, line)
            ! (Lines first to line - 1 are the file's: a library module's?)
            if (allocated(lib_names)) then
                if (.not. allocated(lib_modules)) allocate (lib_modules(0))
                do j = 1, size(lib_files)
                    if (lib_files(j)%s == paths(k)%s) &
                        lib_modules = [lib_modules, lib_module_t(lib_names(j)%s, first, line - 1)]
                end do
            end if
        end do
        if (allocated(lib_names)) then
            if (size(lib_modules) < size(lib_names)) then
                write (error_unit, '(a)') 'sfort: the FILE of --library-module NAME=FILE must be one of the source files'
                call quit(EXIT_SOURCE_ERROR)
            end if
        end if
    end subroutine read_sources

    !> Append the text of file path to src, line being the line of the text
    !> where it starts; INCLUDE lines are replaced by the files they name.
    !> stack holds the files being included, to catch one that includes itself.
    !> mode: 1 preprocessed (#include lines are replaced too), 2 a file an
    !> INCLUDE line of a preprocessed file names, which gfortran does not
    !> preprocess, 0 neither.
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
        call add_source_file(shown_name(path), line, 1)
        if (mode == 1) then
            call add_preprocessed(path, text, src, line, stack)
            return
        end if
        if (fixed_now) text = fixed_to_free(text, fixed_len)
        local = 0
        chunk = 1
        i = 1
        do while (i <= len(text))
            j = index(text(i:), achar(10))
            if (j == 0) j = len(text) - i + 2
            j = i + j - 1
            local = local + 1
            if (std_level > 0 .and. .not. fixed_now) call check_line_length(j - i, line)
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
                if (.not. exists .and. allocated(inc_dirs)) then
                    ! (Then the -I directories, as gfortran looks.)
                    do k = 1, size(inc_dirs)
                        inquire (file=with_sep(inc_dirs(k)%s)//name, exist=exists)
                        if (exists) then
                            full = with_sep(inc_dirs(k)%s)//name
                            exit
                        end if
                    end do
                end if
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

    !> add_file for a preprocessed file, of text: each line through the
    !> preprocessor, #include and INCLUDE lines replaced by their files.
    recursive subroutine add_preprocessed(path, text, src, line, stack)
        character(*), intent(in) :: path, text
        character(:), allocatable, intent(inout) :: src
        integer, intent(inout) :: line
        type(string_t), intent(in) :: stack(:)
        character(:), allocatable :: buf, out, inc, name, full, pname, lfile
        integer :: i, j, local, nbuf, col, d, kind, delta, lnum
        d = cpp_begin_file()
        ! (After #line, the presumed file pname, and line local + delta.)
        pname = path
        delta = 0
        allocate (character(len(text) + 1024) :: buf)
        nbuf = 0
        local = 0
        i = 1
        do while (i <= len(text))
            j = index(text(i:), achar(10))
            if (j == 0) j = len(text) - i + 2
            j = i + j - 1
            local = local + 1
            if (std_level > 0 .and. .not. fixed_now) call check_line_length(j - i, line)
            call cpp_line(text(i:j - 1), line, local + delta, pname, out, inc, lnum, lfile)
            kind = 0
            if (len(inc) > 0) then
                kind = 1
                name = inc
                col = 1
            else if (include_line(out, name, col)) then
                ! (With -std=f2028 an INCLUDE file is preprocessed too, with
                ! the same macros.)
                kind = merge(1, 2, std_level >= 2028)
            end if
            if (kind > 0) then
                call flush_buf()
                nbuf = 0
                full = find_include(name, path, stack(1)%s, line, col)
                call add_file(full, src, line, [stack, string_t(full)], kind)
                call add_source_file(shown(), line, local + delta + 1)
            else
                call put(out//achar(10))
                line = line + 1
            end if
            if (lnum > 0) then
                ! (#line: the next line is line lnum of file lfile.)
                delta = lnum - local - 1
                if (len(lfile) > 0) pname = lfile
                call add_source_file(shown(), line, lnum)
            end if
            i = j + 1
        end do
        call cpp_end_file(d)
        call flush_buf()
    contains
        !> The name of the file for messages: as #line gives it, or as given.
        function shown() result(s)
            character(:), allocatable :: s
            if (pname == path) then
                s = shown_name(path)
            else
                s = pname
            end if
        end function shown

        !> (The lines so far, in free form if the file is fixed form: after the
        !> preprocessor, as gfortran does.)
        subroutine flush_buf()
            if (fixed_now) then
                src = src//fixed_to_free(buf(1:nbuf), fixed_len)
            else
                src = src//buf(1:nbuf)
            end if
        end subroutine flush_buf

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

        !> The file to read for an INCLUDE or #include of name: where an
        !> INCLUDE looks, then in the -I directories.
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
                    inquire (file=with_sep(inc_dirs(k)%s)//name, exist=exists)
                    if (exists) then
                        full = with_sep(inc_dirs(k)%s)//name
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

    !> Whether s is an INCLUDE line, INCLUDE 'name' (or "name") alone on the
    !> line, perhaps with a comment; col is the column of INCLUDE.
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

    !> The file an INCLUDE names: in the directory of the including file, then
    !> in that of the source file given to sfort (where gfortran looks), then
    !> as given (relative to the current directory).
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

    !> Read the whole file, dropping a UTF-8 byte-order mark and CR characters.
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
        ! (The CRs dropped in place, then one copy: src = src(1:j) would make
        ! a copy on the stack, which a file of megabytes overflows.)
        j = 0
        do while (i <= len(raw))
            if (raw(i:i) /= achar(13)) then
                j = j + 1
                raw(j:j) = raw(i:i)
            end if
            i = i + 1
        end do
        src = raw(1:j)
        if (j > 0) then
            if (raw(j:j) /= achar(10)) src = src//achar(10)
        end if
    end subroutine read_source

    !> `--partial`: the program units of src that sfort rejects, found by
    !> running sfort on src again (`--partial-probe`, which compiles and
    !> stops), each time without the units found so far, until the rest
    !> compiles or an error is outside any unit (then reported, as without
    !> --partial). Each rejected unit is blanked in src (its lines kept, so
    !> that line numbers hold) and its text, as written, returned in head
    !> (modules, which the units using them must follow) or tail.
    subroutine partial_units(src, head, tail)
        character(:), allocatable, intent(inout) :: src
        character(:), allocatable, intent(out) :: head, tail
        type(string_t), allocatable :: ln(:)
        integer, allocatable :: ustart(:), uend(:)
        logical, allocatable :: skip(:)
        character(:), allocatable :: self, dir, probe, log, cmd, list, msg, first
        integer :: k, j, st, line, u, ios, q, n
        head = ''
        tail = ''
        call split_lines(src, ln)
        call unit_ranges(ln, ustart, uend)
        allocate (skip(size(ustart)))
        skip = .false.
        allocate (character(4096) :: self)
        call get_command(self)
        self = trim(self)
        dir = cache_dir()
        call make_dir(dir)
        dir = dir//sep()//'partial_'//hash_hex(src)
        call make_dir(dir)
        probe = dir//sep()//'probe.txt'
        log = dir//sep()//'probe.log'
        do k = 1, size(ustart) + 1
            list = ''
            do j = 1, size(ustart)
                if (.not. skip(j)) cycle
                if (len(list) > 0) list = list//','
                list = list//int_str(int(ustart(j), kind=i8))//'-'//int_str(int(uend(j), kind=i8))
            end do
            open (newunit=u, file=probe, status='replace', action='write')
            close (u, status='delete')
            cmd = self//' --partial-probe='//quoted(probe)
            if (len(list) > 0) cmd = cmd//' --partial-skip='//list
            call execute_command_line(cmd//' < '//null_device()//' > '//quoted(log)//' 2>&1', exitstat=st)
            if (st == 0) exit
            ! (The line of the error, and the message.)
            line = 0
            msg = ''
            open (newunit=u, file=probe, status='old', action='read', iostat=ios)
            if (ios == 0) then
                read (u, *, iostat=ios) line
                if (ios == 0) then
                    allocate (character(2048) :: first)
                    read (u, '(a)', iostat=ios) first
                    if (ios == 0) msg = trim(first)
                    deallocate (first)
                end if
                close (u)
            end if
            j = 0
            do q = 1, size(ustart)
                if (line >= ustart(q) .and. line <= uend(q) .and. .not. skip(q)) j = q
            end do
            if (j == 0) then
                ! (Not in a unit that can go: the error as it is.)
                call show_file(log)
                call quit(EXIT_SOURCE_ERROR)
            end if
            skip(j) = .true.
            write (error_unit, '(a)') 'sfort: --partial: '//unit_title(ln(ustart(j))%s)// &
                ' copied as written, for '//msg
        end do
        n = count(skip)
        if (n == 0) return
        do j = 1, size(ustart)
            if (.not. skip(j)) cycle
            cmd = lower(trim(adjustl(ln(ustart(j))%s)))
            first = '! sfort --partial: copied as written (sfort rejects it).'//achar(10)
            do q = ustart(j), uend(j)
                first = first//ln(q)%s//achar(10)
                ln(q)%s = ''
            end do
            if (starts_unit(cmd, 'module') .or. starts_unit(cmd, 'submodule')) then
                head = head//first//achar(10)
            else
                tail = tail//achar(10)//first
            end if
        end do
        src = ''
        do q = 1, size(ln)
            src = src//ln(q)%s//achar(10)
        end do
    contains
        !> Whether x starts with word w, then a blank.
        logical function starts_unit(x, w)
            character(*), intent(in) :: x, w
            starts_unit = .false.
            if (len(x) <= len(w)) return
            starts_unit = x(1:len(w)) == w .and. x(len(w) + 1:len(w) + 1) == ' '
        end function starts_unit
        !> The first line of a unit, as "subroutine name" and the like.
        function unit_title(x) result(t)
            character(*), intent(in) :: x
            character(:), allocatable :: t
            t = trim(adjustl(x))
            if (index(t, '(') > 0) t = t(1:index(t, '(') - 1)
            t = trim(t)
        end function unit_title
        !> Text x quoted for the command line.
        function quoted(x) result(t)
            character(*), intent(in) :: x
            character(:), allocatable :: t
            t = '"'//x//'"'
        end function quoted
        !> The null device.
        function null_device() result(t)
            character(:), allocatable :: t
            if (sep() == achar(92)) then
                t = 'nul'
            else
                t = '/dev/null'
            end if
        end function null_device
    end subroutine partial_units

    !> The lines of text t.
    subroutine split_lines(t, ln)
        character(*), intent(in) :: t
        type(string_t), allocatable, intent(out) :: ln(:)
        integer :: p, q, n
        n = 0
        do p = 1, len(t)
            if (t(p:p) == achar(10)) n = n + 1
        end do
        if (len(t) > 0) then
            if (t(len(t):len(t)) /= achar(10)) n = n + 1
        end if
        allocate (ln(n))
        p = 1
        n = 0
        do while (p <= len(t))
            q = index(t(p:), achar(10))
            if (q == 0) q = len(t) - p + 2
            n = n + 1
            ln(n)%s = t(p:p + q - 2)
            if (len(ln(n)%s) > 0) then
                if (ln(n)%s(len(ln(n)%s):len(ln(n)%s)) == achar(13)) ln(n)%s = ln(n)%s(1:len(ln(n)%s) - 1)
            end if
            p = p + q
        end do
    end subroutine split_lines

    !> The first and last lines of the program units of free-form source
    !> lines ln (programs, modules, submodules, external procedures, block
    !> data), by their first and END statements: a unit's statements up to
    !> the END that closes it, interface bodies and internal procedures
    !> within it counted in turn.
    subroutine unit_ranges(ln, us, ue)
        type(string_t), intent(in) :: ln(:)
        integer, allocatable, intent(out) :: us(:), ue(:)
        integer :: i, depth, at
        logical :: cont
        character(:), allocatable :: x
        allocate (us(0), ue(0))
        depth = 0
        at = 0
        cont = .false.
        do i = 1, size(ln)
            x = lower(trim(adjustl(ln(i)%s)))
            if (len(x) == 0) cycle
            if (x(1:1) == '!' .or. x(1:1) == '#') cycle
            if (cont) then
                cont = ends_amp(x)
                cycle
            end if
            cont = ends_amp(x)
            ! (A statement label.)
            if (verify(x(1:1), '0123456789') == 0) then
                x = adjustl(x(verify(x, '0123456789'):))
                x = trim(x)
                if (len(x) == 0) cycle
            end if
            if (is_unit_end(x)) then
                depth = depth - 1
                if (depth == 0 .and. at > 0) then
                    us = [us, at]
                    ue = [ue, i]
                    at = 0
                end if
                if (depth < 0) depth = 0
            else if (is_unit_start(x)) then
                if (depth == 0) at = i
                depth = depth + 1
            end if
        end do
    contains
        !> Whether statement x ends with "&" (before a comment).
        logical function ends_amp(x)
            character(*), intent(in) :: x
            character(:), allocatable :: y
            integer :: b
            y = x
            b = index(y, '!')
            if (b > 0) y = y(1:b - 1)
            y = trim(y)
            ends_amp = .false.
            if (len(y) > 0) ends_amp = y(len(y):len(y)) == '&'
        end function ends_amp
        !> Whether x is END, or END PROGRAM, END SUBROUTINE and the like.
        logical function is_unit_end(x)
            character(*), intent(in) :: x
            character(:), allocatable :: y
            integer :: b
            is_unit_end = .false.
            if (len(x) < 3) return
            if (x(1:3) /= 'end') return
            y = x(4:)
            b = index(y, '!')
            if (b > 0) y = y(1:b - 1)
            y = trim(adjustl(y))
            if (len(y) == 0) then
                is_unit_end = .true.
                return
            end if
            is_unit_end = word_first(y, 'program') .or. word_first(y, 'module') .or. &
                          word_first(y, 'submodule') .or. word_first(y, 'function') .or. &
                          word_first(y, 'subroutine') .or. word_first(y, 'procedure') .or. &
                          word_first(y, 'blockdata') .or. (word_first(y, 'block') .and. index(y, 'data') > 0)
        end function is_unit_end
        !> Whether x starts a program unit, an interface body or an internal
        !> or module procedure.
        logical function is_unit_start(x)
            character(*), intent(in) :: x
            character(:), allocatable :: y
            integer :: b
            logical :: again
            character(16), parameter :: prefixes(15) = [character(16) :: 'pure', 'impure', 'elemental', &
                'recursive', 'non_recursive', 'module', 'integer', 'real', 'complex', 'logical', 'character', &
                'doubleprecision', 'double precision', 'double complex', 'type']
            is_unit_start = .false.
            y = x
            if (word_first(y, 'program') .or. word_first(y, 'submodule') .or. word_first(y, 'blockdata')) then
                is_unit_start = .true.
                return
            end if
            if (word_first(y, 'block')) then
                is_unit_start = index(y, 'data') > 0
                return
            end if
            if (word_first(y, 'module')) then
                y = adjustl(y(7:))
                if (word_first(y, 'procedure')) return
                if (.not. (word_first(y, 'function') .or. word_first(y, 'subroutine') .or. &
                           word_first(y, 'pure') .or. word_first(y, 'elemental') .or. &
                           word_first(y, 'recursive') .or. word_first(y, 'impure'))) then
                    is_unit_start = .true.
                    return
                end if
            end if
            ! (Prefixes, a type, then FUNCTION or SUBROUTINE.)
            again = .true.
            do while (again)
                again = .false.
                do b = 1, size(prefixes)
                    if (word_first(y, trim(prefixes(b)))) then
                        y = adjustl(y(len_trim(prefixes(b)) + 1:))
                        ! (A kind or length, (...) or *n.)
                        if (len(y) > 0) then
                            if (y(1:1) == '(') y = adjustl(y(close_paren(y) + 1:))
                        end if
                        if (len(y) > 0) then
                            if (y(1:1) == '*') then
                                y = adjustl(y(2:))
                                if (len(y) > 0) then
                                    if (y(1:1) == '(') then
                                        y = adjustl(y(close_paren(y) + 1:))
                                    else
                                        y = adjustl(y(max(verify(y, '0123456789'), 1):))
                                    end if
                                end if
                            end if
                        end if
                        again = .true.
                        exit
                    end if
                end do
            end do
            is_unit_start = word_first(y, 'function') .or. word_first(y, 'subroutine')
        end function is_unit_start
        !> Whether y starts with word w and then not a name character.
        logical function word_first(y, w)
            character(*), intent(in) :: y, w
            character :: c
            word_first = .false.
            if (len(y) < len(w)) return
            if (y(1:len(w)) /= w) return
            if (len(y) == len(w)) then
                word_first = .true.
                return
            end if
            c = y(len(w) + 1:len(w) + 1)
            word_first = .not. (c >= 'a' .and. c <= 'z' .or. c >= '0' .and. c <= '9' .or. c == '_')
        end function word_first
        !> The position of the parenthesis closing the one y starts with.
        integer function close_paren(y) result(e)
            character(*), intent(in) :: y
            integer :: lvl
            lvl = 0
            do e = 1, len(y)
                if (y(e:e) == '(') lvl = lvl + 1
                if (y(e:e) == ')') lvl = lvl - 1
                if (lvl == 0) return
            end do
            e = len(y)
        end function close_paren
    end subroutine unit_ranges

    !> Source src with the lines of ranges list ("a-b,c-d", `--partial-skip`)
    !> blank.
    function skipped_source(src, list) result(r)
        character(*), intent(in) :: src, list
        character(:), allocatable :: r, rest, one
        type(string_t), allocatable :: ln(:)
        integer :: c, a, b, q, ios
        call split_lines(src, ln)
        rest = list//','
        do while (len(rest) > 0)
            c = index(rest, ',')
            one = rest(1:c - 1)
            rest = rest(c + 1:)
            if (index(one, '-') == 0) cycle
            read (one(1:index(one, '-') - 1), *, iostat=ios) a
            if (ios /= 0) cycle
            read (one(index(one, '-') + 1:), *, iostat=ios) b
            if (ios /= 0) cycle
            do q = max(a, 1), min(b, size(ln))
                ln(q)%s = ''
            end do
        end do
        r = ''
        do q = 1, size(ln)
            r = r//ln(q)%s//achar(10)
        end do
    end function skipped_source

end module sf_driver
