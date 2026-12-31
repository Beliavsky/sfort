! SPDX-License-Identifier: MIT
!> Native modules: a module marked with a "!$sfort native" comment is compiled
!> by gfortran into a shared library, which sfort loads and calls instead of
!> interpreting the module's procedures.
!>
!> The source of each library is the native module, preceded by the modules
!> the file defines before it (which it may use), with a wrapper procedure
!> for each module procedure inserted before END MODULE. The compiler writes
!> the wrappers; this module finds the directives, builds the library (cached
!> by a hash of its source and the compile command) and calls the wrappers.
!>
!> Loading a library is done by sf_dl.c (LoadLibrary or dlopen).
module sf_native
    use, intrinsic :: iso_c_binding, only: c_ptr, c_funptr, c_null_ptr, c_null_funptr, c_associated, &
                                           c_f_procpointer, c_char, c_null_char, c_int, c_int64_t
    use, intrinsic :: iso_fortran_env, only: error_unit, output_unit
    use sf_base
    use sf_bytecode, only: prog, string_t
    implicit none
    private
    public :: scan_native, native_call, native_verbose, build_libraries
    ! (Also used by the Fortran backend's --compile.)
    public :: make_dir, cache_dir, get_env, windows, sep, show_file, hash_hex, process_tag

    !> `--verbose`: report the compile commands run and the libraries loaded.
    logical :: native_verbose = .false.

    !> The entry of a wrapper: the addresses of the arguments' storage, and
    !> the extents of the array arguments.
    abstract interface
        subroutine entry_proc(argv, dims) bind(c)
            import :: c_ptr, c_int64_t
            type(c_ptr), intent(in) :: argv(*)
            integer(c_int64_t), intent(in) :: dims(*)
        end subroutine entry_proc
    end interface

    interface
        function os_open(path) result(h) bind(c, name='sf_dl_open')
            import :: c_ptr, c_char
            character(kind=c_char), intent(in) :: path(*)
            type(c_ptr) :: h
        end function os_open
        function os_symbol(h, name) result(f) bind(c, name='sf_dl_sym')
            import :: c_ptr, c_funptr, c_char
            type(c_ptr), value :: h
            character(kind=c_char), intent(in) :: name(*)
            type(c_funptr) :: f
        end function os_symbol
        function os_windows() result(w) bind(c, name='sf_dl_windows')
            import :: c_int
            integer(c_int) :: w
        end function os_windows
    end interface


    ! Loaded libraries (by library number) and wrapper entries (by native
    ! procedure number).
    type(c_ptr), allocatable :: handles(:)
    type(c_funptr), allocatable :: entries(:)

contains

    !> Find the "!$sfort native" directives of source src: each must come right
    !> before a MODULE statement. For each native module: its name, the text
    !> of the modules before it, its own text up to its END MODULE line, and
    !> that line.
    subroutine scan_native(src, names, prefixes, bodies, tails)
        character(*), intent(in) :: src
        type(string_t), allocatable, intent(out) :: names(:), prefixes(:), bodies(:), tails(:)
        type(string_t), allocatable :: lines(:)
        integer, allocatable :: mstart(:), mend(:)
        logical, allocatable :: mnative(:)
        character(:), allocatable :: t, w1, w2
        integer :: n, i, j, k, nm, pending_line
        logical :: pending, in_mod
        call split_lines(src, lines)
        n = size(lines)
        allocate (mstart(0), mend(0), mnative(0))
        allocate (names(0), prefixes(0), bodies(0), tails(0))
        pending = .false.
        pending_line = 0
        in_mod = .false.
        do i = 1, n
            t = lower(trim(adjustl(lines(i)%s)))
            if (len(t) == 0) cycle
            if (len(t) >= 7) then
                if (t(1:7) == '!$sfort') then
                    call words(t(8:), w1, w2)
                    if (w1 /= 'native') call die(i, 1, 'unknown !$sfort directive "'//trim(adjustl(lines(i)%s))// &
                                                 '"', EXIT_SOURCE_ERROR)
                    pending = .true.
                    pending_line = i
                    cycle
                end if
            end if
            if (t(1:1) == '!') cycle
            call words(t, w1, w2)
            if (.not. in_mod .and. w1 == 'module' .and. w2 /= 'procedure' .and. len(w2) > 0) then
                mstart = [mstart, i]
                mend = [mend, 0]
                mnative = [mnative, pending]
                in_mod = .true.
                pending = .false.
                cycle
            end if
            if (pending) call die(pending_line, 1, '!$sfort native must come right before a MODULE statement', &
                                  EXIT_SOURCE_ERROR)
            if (in_mod) then
                if (w1 == 'endmodule' .or. (w1 == 'end' .and. w2 == 'module')) then
                    mend(size(mend)) = i
                    in_mod = .false.
                end if
            end if
        end do
        if (pending) call die(pending_line, 1, '!$sfort native must come right before a MODULE statement', &
                              EXIT_SOURCE_ERROR)
        nm = size(mstart)
        do k = 1, nm
            if (.not. mnative(k)) cycle
            if (mend(k) == 0) call die(mstart(k), 1, 'a native module must end with END MODULE', EXIT_SOURCE_ERROR)
            call words(lower(trim(adjustl(lines(mstart(k))%s))), w1, w2)
            names = [names, string_t(w2)]
            t = ''
            do j = 1, k - 1
                if (mend(j) == 0) cycle
                do i = mstart(j), mend(j)
                    t = t//lines(i)%s//new_line('a')
                end do
            end do
            prefixes = [prefixes, string_t(t)]
            t = ''
            do i = mstart(k), mend(k) - 1
                t = t//lines(i)%s//new_line('a')
            end do
            bodies = [bodies, string_t(t)]
            tails = [tails, string_t(lines(mend(k))%s//new_line('a'))]
        end do
    end subroutine scan_native

    subroutine split_lines(src, lines)
        character(*), intent(in) :: src
        type(string_t), allocatable, intent(out) :: lines(:)
        integer :: i, start, n
        n = 0
        do i = 1, len(src)
            if (src(i:i) == new_line('a')) n = n + 1
        end do
        allocate (lines(n + 1))
        n = 0
        start = 1
        do i = 1, len(src)
            if (src(i:i) == new_line('a')) then
                n = n + 1
                lines(n)%s = strip_cr(src(start:i - 1))
                start = i + 1
            end if
        end do
        n = n + 1
        lines(n)%s = strip_cr(src(start:))
        lines = lines(1:n)
    contains
        function strip_cr(s) result(r)
            character(*), intent(in) :: s
            character(:), allocatable :: r
            r = s
            if (len(r) > 0) then
                if (r(len(r):) == achar(13)) r = r(1:len(r) - 1)
            end if
        end function strip_cr
    end subroutine split_lines

    !> The first two words of t (letters, digits and underscores).
    subroutine words(t, w1, w2)
        character(*), intent(in) :: t
        character(:), allocatable, intent(out) :: w1, w2
        integer :: i
        i = 1
        call next_word(w1)
        call next_word(w2)
    contains
        subroutine next_word(w)
            character(:), allocatable, intent(out) :: w
            integer :: j
            do while (i <= len(t))
                if (t(i:i) /= ' ') exit
                i = i + 1
            end do
            j = i
            do while (i <= len(t))
                if (.not. (is_alnum(t(i:i)) .or. t(i:i) == '_')) exit
                i = i + 1
            end do
            w = t(j:i - 1)
        end subroutine next_word
        logical function is_alnum(ch)
            character, intent(in) :: ch
            is_alnum = (ch >= 'a' .and. ch <= 'z') .or. (ch >= '0' .and. ch <= '9')
        end function is_alnum
    end subroutine words

    !> Call native procedure idx with the given arguments, loading (and if
    !> need be building) its library first.
    subroutine native_call(idx, argv, dims)
        integer, intent(in) :: idx
        type(c_ptr), intent(in) :: argv(*)
        integer(c_int64_t), intent(in) :: dims(*)
        procedure(entry_proc), pointer :: f
        if (.not. allocated(entries)) then
            allocate (entries(prog%nnative), handles(prog%nlibs))
            entries = c_null_funptr
            handles = c_null_ptr
        end if
        if (.not. c_associated(entries(idx))) then
            if (.not. c_associated(handles(prog%natives(idx)%lib))) call load_library(prog%natives(idx)%lib)
            if (.not. c_associated(entries(idx))) &
                call fatal('the library of native module "'//prog%libs(prog%natives(idx)%lib)%name// &
                           '" has no entry "'//prog%natives(idx)%symbol//'"')
        end if
        call c_f_procpointer(entries(idx), f)
        ! Output so far comes first: the library has its own run-time library.
        flush (output_unit)
        call f(argv, dims)
    end subroutine native_call

    !> Every native library loaded, built first if not in the cache
    !> (--native-probe, which builds them for the REPL ahead of its steps).
    subroutine build_libraries()
        integer :: lib
        if (.not. allocated(entries)) then
            allocate (entries(prog%nnative), handles(prog%nlibs))
            entries = c_null_funptr
            handles = c_null_ptr
        end if
        do lib = 1, prog%nlibs
            call load_library(lib)
        end do
    end subroutine build_libraries

    !> Native module library lib: built with SFORT_NATIVE_FC (gfortran by
    !> default) and SFORT_NATIVE_FLAGS unless the cache has it (its file name
    !> holds a hash of the source, compiler and options), then loaded.
    subroutine load_library(lib)
        integer, intent(in) :: lib
        character(:), allocatable :: dir, base, path, fc, flags, extra
        integer :: i
        logical :: there
        call get_env('SFORT_NATIVE_FC', 'gfortran', fc)
        if (windows()) then
            call get_env('SFORT_NATIVE_FLAGS', '-O2 -ffp-contract=off', flags)
        else
            call get_env('SFORT_NATIVE_FLAGS', '-O2 -ffp-contract=off -fPIC', flags)
        end if
        dir = cache_dir()
        ! (A module of a gfortran module file: -I its directory and the link
        ! options, which go after the source; part of the library's name.)
        extra = ''
        if (allocated(prog%libs(lib)%flags)) extra = prog%libs(lib)%flags
        base = 'sfn_'//prog%libs(lib)%name//'_'//hash_hex(prog%libs(lib)%source//fc//' '//flags//' '//extra)
        path = dir//sep()//base//lib_ext()
        inquire (file=path, exist=there)
        if (there) then
            call note('using the cached library of native module "'//prog%libs(lib)%name//'": '//path)
        else
            call build(lib, dir, base, fc, flags, extra)
        end if
        handles(lib) = open_library(path)
        if (.not. c_associated(handles(lib))) &
            call fatal('cannot load the library of native module "'//prog%libs(lib)%name//'" ('//path//')')
        ! (The library of a module file has the wrappers of the procedures
        ! the program calls only: a missing one is an error when called.)
        do i = 1, prog%nnative
            if (prog%natives(i)%lib /= lib) cycle
            entries(i) = os_symbol(handles(lib), prog%natives(i)%symbol//c_null_char)
        end do
    end subroutine load_library

    !> Compile the library with fc into dir: to a temporary name, then renamed,
    !> so that an interrupted or concurrent build leaves no partial library.
    subroutine build(lib, dir, base, fc, flags, extra)
        integer, intent(in) :: lib
        character(*), intent(in) :: dir, base, fc, flags, extra
        character(:), allocatable :: src, tmp, log, cmd
        integer :: unit, es, cs, ios
        integer(i8) :: tick
        call make_dir(dir)
        call system_clock(tick)
        src = dir//sep()//base//'.f90'
        log = dir//sep()//base//'.log'
        tmp = dir//sep()//base//'_'//int_str(mod(tick, 1000000_i8))//lib_ext()
        open (newunit=unit, file=src, status='replace', action='write', form='formatted', iostat=ios)
        if (ios /= 0) call fatal('cannot write "'//src//'" for native module "'//prog%libs(lib)%name//'"')
        write (unit, '(a)', advance='no') prog%libs(lib)%source
        close (unit)
        cmd = fc//' '//flags//' -shared -ffree-line-length-none -J "'//dir//'" -o "'//tmp//'" "'//src//'" '//extra// &
              ' > "'// &
              log//'" 2>&1'
        call note('compiling native module "'//prog%libs(lib)%name//'": '//cmd)
        if (windows()) cmd = '"'//cmd//'"'
        call execute_command_line(cmd, exitstat=es, cmdstat=cs)
        if (cs /= 0 .or. es /= 0) then
            flush (output_unit)
            write (error_unit, '(a)') 'error: compiling native module "'//prog%libs(lib)%name//'" with '//fc// &
                ' failed; its source is '//src//' and the messages follow'
            call show_file(log)
            failing = .true.
            call quit(EXIT_SOURCE_ERROR)
        end if
        call rename(tmp, dir//sep()//base//lib_ext())
        call note('built '//dir//sep()//base//lib_ext())
    end subroutine build

    !> A --verbose message on standard error.
    subroutine note(msg)
        character(*), intent(in) :: msg
        if (.not. native_verbose) return
        flush (output_unit)
        write (error_unit, '(a)') 'sfort: '//msg
        flush (error_unit)
    end subroutine note

    subroutine show_file(path)
        character(*), intent(in) :: path
        character(1000) :: line
        integer :: unit, ios, n
        open (newunit=unit, file=path, status='old', action='read', iostat=ios)
        if (ios /= 0) return
        n = 0
        do
            read (unit, '(a)', iostat=ios) line
            if (ios /= 0 .or. n >= 40) exit
            write (error_unit, '(a)') trim(line)
            n = n + 1
        end do
        close (unit)
    end subroutine show_file

    subroutine fatal(msg)
        character(*), intent(in) :: msg
        flush (output_unit)
        write (error_unit, '(a)') 'error: '//msg
        failing = .true.
        call quit(EXIT_RUNTIME_ERROR)
    end subroutine fatal

    type(c_ptr) function open_library(path) result(h)
        character(*), intent(in) :: path
        h = os_open(path//c_null_char)
    end function open_library

    subroutine make_dir(dir)
        character(*), intent(in) :: dir
        integer :: es, cs
        if (windows()) then
            call execute_command_line('if not exist "'//dir//'" mkdir "'//dir//'"', exitstat=es, cmdstat=cs)
        else
            call execute_command_line('mkdir -p "'//dir//'"', exitstat=es, cmdstat=cs)
        end if
    end subroutine make_dir

    !> The directory for built libraries: SFORT_CACHE, or sfort_native in the
    !> system's temporary directory.
    function cache_dir() result(dir)
        character(:), allocatable :: dir, t
        call get_env('SFORT_CACHE', '', dir)
        if (len(dir) > 0) return
        call get_env('TEMP', '', t)
        if (len(t) == 0) call get_env('TMPDIR', '', t)
        if (len(t) == 0) then
            if (windows()) then
                t = '.'
            else
                t = '/tmp'
            end if
        end if
        dir = t//sep()//'sfort_native'
    end function cache_dir

    subroutine get_env(name, default, value)
        character(*), intent(in) :: name, default
        character(:), allocatable, intent(out) :: value
        integer :: n, st
        call get_environment_variable(name, length=n, status=st)
        if (st /= 0 .or. n == 0) then
            value = default
            return
        end if
        allocate (character(n) :: value)
        call get_environment_variable(name, value)
    end subroutine get_env

    !> A 64-bit hash of s (two 32-bit FNV-1a hashes), as 16 hexadecimal digits.
    function hash_hex(s) result(h)
        character(*), intent(in) :: s
        character(:), allocatable :: h
        integer(i8), parameter :: MASK = 4294967295_i8, PRIME = 16777619_i8
        integer(i8) :: a, b
        integer :: i
        character(16) :: buf
        a = 2166136261_i8
        b = 3735928559_i8
        do i = 1, len(s)
            a = iand(ieor(a, int(iachar(s(i:i)), kind=i8))*PRIME, MASK)
            b = iand(ieor(b, int(iachar(s(i:i)), kind=i8) + 7_i8)*PRIME, MASK)
        end do
        write (buf, '(z8.8,z8.8)') a, b
        h = lower(buf)
    end function hash_hex

    !> A tag for this run of sfort, the same for each call: part of the names
    !> of temporary files in the cache directory, which runs of sfort at the
    !> same time share: from the clock's count and the time of day (not the
    !> random numbers, which the program being run may rely on).
    function process_tag() result(tag)
        character(:), allocatable :: tag
        character(:), allocatable, save :: saved
        integer(i8) :: count
        integer :: v(8)
        character(80) :: buf
        if (.not. allocated(saved)) then
            call system_clock(count)
            call date_and_time(values=v)
            write (buf, '(i0,8("_",i0))') count, v
            saved = hash_hex(trim(buf))
        end if
        tag = saved
    end function process_tag

    logical function windows()
        windows = os_windows() == 1
    end function windows

    function sep() result(c)
        character(1) :: c
        c = merge('\', '/', windows())
    end function sep

    function lib_ext() result(e)
        character(:), allocatable :: e
        if (windows()) then
            e = '.dll'
        else
            e = '.so'
        end if
    end function lib_ext

end module sf_native
