!> `sfix`: small, local rewrites of Fortran source that keep the rest of the
!> file as written (comments, layout, case). It shares sfort's lexer and
!> parser; each transformation proposes edits of the text, checked against
!> it, and those that do not fit are left out (--verbose says which).
program sfix
    use, intrinsic :: iso_fortran_env, only: output_unit, error_unit
    use sf_base, only: set_source_name, add_fixed_range
    use sf_parser, only: parse_source
    use sf_fixed, only: fixed_to_free
    use sfix_edits
    use sfix_passes, only: fix_enddo, fix_double_colon, fix_intrinsic_keywords, prune_unreached
    use sf_typing, only: type_file, unit_ok, unit_why, unit_why_node
    use sf_ast, only: nodes
    implicit none
    character(len=4096) :: arg
    character(:), allocatable :: path, out_path, text, src, result, context, ctext
    logical :: want_enddo, want_colon, want_kw, want_prune, list_only, verbose, fixed, any_fix, cfixed
    integer :: i, n, root, form, g, off

    want_enddo = .false.
    want_colon = .false.
    want_kw = .false.
    want_prune = .false.
    list_only = .false.
    context = ''
    verbose = .false.
    form = 0
    path = ''
    n = command_argument_count()
    i = 0
    do while (i < n)
        i = i + 1
        call get_command_argument(i, arg)
        select case (trim(arg))
        case ('--enddo')
            want_enddo = .true.
        case ('--double-colon')
            want_colon = .true.
        case ('--intrinsic-keywords')
            want_kw = .true.
        case ('--prune')
            want_prune = .true.
        case ('--list')
            list_only = .true.
        case ('--context')
            if (i == n) call usage('--context needs a file name')
            i = i + 1
            call get_command_argument(i, arg)
            call read_file(trim(arg), ctext)
            ! (Joined as the parser reads it: INCLUDE lines blanked, fixed
            ! form made free, its lines marked so.)
            cfixed = fixed_name(trim(arg))
            ctext = without_cr(ctext)
            if (len(ctext) > 0) then
                if (ctext(len(ctext):) /= achar(10)) ctext = ctext//achar(10)
            end if
            ctext = blank_includes(ctext, cfixed)
            if (cfixed) then
                call add_fixed_range(count_lines(context) + 1, count_lines(context) + count_lines(ctext))
                ctext = fixed_to_free(ctext, 72)
            end if
            context = context//ctext
        case ('--all')
            want_enddo = .true.
            want_colon = .true.
            want_kw = .true.
        case ('--verbose')
            verbose = .true.
        case ('-ffixed-form')
            form = 1
        case ('-ffree-form')
            form = -1
        case ('-o')
            if (i == n) call usage('-o needs a file name')
            i = i + 1
            call get_command_argument(i, arg)
            out_path = trim(arg)
        case ('-h', '--help')
            call help()
            stop
        case default
            if (arg(1:1) == '-') call usage('unknown option '//trim(arg))
            if (len(path) > 0) call usage('give one source file')
            path = trim(arg)
        end select
    end do
    if (len(path) == 0) call usage('no source file')
    if (list_only .and. .not. want_prune) call usage('--list goes with --prune')
    any_fix = want_enddo .or. want_colon .or. want_kw .or. want_prune
    if (.not. any_fix) call usage('no transformation chosen (--enddo, --double-colon, --intrinsic-keywords, --prune, --all)')

    call read_file(path, text)
    fixed = fixed_name(path)
    if (form /= 0) fixed = form == 1
    call load_lines(text, fixed)
    ! The text sfort's parser reads: INCLUDE lines blanked (their files are
    ! not edited, and lines keep their numbers), fixed form made free.
    src = parse_text()
    call set_source_name(path)
    ! (Free-form files of the modules it uses before the file's own lines,
    ! as typing needs a module before its users; their lines are taken off
    ! the nodes' after typing, so that the file's are its own, and the
    ! context's 0 or less, never edited.)
    off = count_lines(context)
    if (fixed) then
        call add_fixed_range(off + 1, off + nlines() + 1)
        src = fixed_to_free(src, 72)
    end if
    if (off > 0) src = context//src
    root = parse_source(src, library=.true.)
    if (want_kw) call type_file(root)
    if (off > 0) then
        do g = 1, size(nodes)
            nodes(g)%line = nodes(g)%line - off
            if (nodes(g)%end_line > 0) nodes(g)%end_line = nodes(g)%end_line - off
        end do
    end if

    if (want_prune) then
        if (.not. prune_unreached(root, nlines(), list_only)) &
            call usage('--prune needs the main program (give the files of the program with --context)')
        if (list_only) stop
    end if
    if (want_enddo) call fix_enddo(root)
    if (want_colon) call fix_double_colon(root)
    if (want_kw) then
        call fix_intrinsic_keywords(root, nlines())
        if (verbose) then
            ! (Units typing could not follow: their calls stay as written.)
            do g = 1, size(unit_ok)
                if (unit_ok(g)) cycle
                if (nodes(g)%line < 1 .or. nodes(g)%line > nlines()) cycle
                write (error_unit, '(a)') 'not typed  line '//itoa(nodes(g)%line)//' '//nodes(g)%name// &
                    ': '//unit_why(g)
            end do
        end if
    end if
    result = apply_edits()
    if (verbose) then
        do g = 1, ngroups
            write (error_unit, '(a)') group_what(g)
        end do
    end if
    if (allocated(out_path)) then
        call write_file(out_path, result)
    else
        write (output_unit, '(a)', advance='no') result
    end if

contains

    function parse_text() result(s)
        character(:), allocatable :: s
        character(:), allocatable :: t
        integer :: k, m, total
        ! (Into a buffer of the whole length: joining line by line would
        ! take time growing with the square of the file's size.)
        total = 0
        do k = 1, nlines()
            total = total + len(line_text(k)) + 1
        end do
        allocate (character(total) :: s)
        m = 0
        do k = 1, nlines()
            t = adjustl(line_text(k))
            if (fixed .and. len(line_text(k)) > 0) then
                if (scan(line_text(k), 'cC*!') == 1) t = ''
            end if
            if (len(t) >= 7) then
                if (lowercase(t(1:7)) == 'include' .and. scan(t(8:), '''"') > 0) then
                    m = m + 1
                    s(m:m) = achar(10)
                    cycle
                end if
            end if
            t = line_text(k)
            s(m + 1:m + len(t)) = t
            m = m + len(t) + 1
            s(m:m) = achar(10)
        end do
        call shorten(s, m)
    end function parse_text

    !> Text t (with LF line ends) with its INCLUDE lines blank, as the
    !> parser does not read the files they name.
    function blank_includes(t, fx) result(s)
        character(*), intent(in) :: t
        logical, intent(in) :: fx
        character(:), allocatable :: s, ln, a
        integer :: k, j, m
        allocate (character(len(t) + 1) :: s)
        m = 0
        k = 1
        do while (k <= len(t))
            j = index(t(k:), achar(10))
            if (j == 0) j = len(t) - k + 2
            ln = t(k:k + j - 2)
            a = adjustl(ln)
            if (fx .and. len(ln) > 0) then
                if (scan(ln(1:1), 'cC*!') == 1) a = ''
            end if
            if (len(a) >= 7) then
                if (lowercase(a(1:7)) == 'include' .and. scan(a(8:), '''"') > 0) ln = ''
            end if
            s(m + 1:m + len(ln)) = ln
            m = m + len(ln) + 1
            s(m:m) = achar(10)
            k = k + j
        end do
        call shorten(s, m)
    end function blank_includes

    !> s cut to its first m characters (s = s(1:m), whose temporary copy
    !> gfortran makes on the stack, overflows it for a large file).
    subroutine shorten(s, m)
        character(:), allocatable, intent(inout) :: s
        integer, intent(in) :: m
        character(:), allocatable :: r
        allocate (character(m) :: r)
        r(1:m) = s(1:m)
        call move_alloc(r, s)
    end subroutine shorten

    !> The number of line ends in t.
    integer function count_lines(t) result(k)
        character(*), intent(in) :: t
        integer :: q
        k = 0
        do q = 1, len(t)
            if (t(q:q) == achar(10)) k = k + 1
        end do
    end function count_lines

    function itoa(k) result(s)
        integer, intent(in) :: k
        character(:), allocatable :: s
        character(len=12) :: b
        write (b, '(i0)') k
        s = trim(b)
    end function itoa

    !> Text t without carriage returns (CRLF line ends made LF).
    function without_cr(t) result(s)
        character(*), intent(in) :: t
        character(:), allocatable :: s
        integer :: k, m
        allocate (character(len(t)) :: s)
        m = 0
        do k = 1, len(t)
            if (t(k:k) == achar(13)) cycle
            m = m + 1
            s(m:m) = t(k:k)
        end do
        call shorten(s, m)
    end function without_cr

    logical function fixed_name(p)
        character(*), intent(in) :: p
        integer :: d
        character(:), allocatable :: ext
        d = index(p, '.', back=.true.)
        ext = ''
        if (d > 0) ext = lowercase(p(d + 1:))
        fixed_name = ext == 'f' .or. ext == 'for' .or. ext == 'f77' .or. ext == 'ftn' .or. ext == 'fpp'
    end function fixed_name

    function lowercase(s) result(r)
        character(*), intent(in) :: s
        character(len(s)) :: r
        integer :: k
        r = s
        do k = 1, len(s)
            if (s(k:k) >= 'A' .and. s(k:k) <= 'Z') r(k:k) = achar(iachar(s(k:k)) + 32)
        end do
    end function lowercase

    subroutine read_file(p, t)
        character(*), intent(in) :: p
        character(:), allocatable, intent(out) :: t
        integer :: u, sz, ios
        open (newunit=u, file=p, access='stream', form='unformatted', status='old', iostat=ios)
        if (ios /= 0) call usage('cannot open '//p)
        inquire (unit=u, size=sz)
        allocate (character(sz) :: t)
        if (sz > 0) read (u) t
        close (u)
    end subroutine read_file

    subroutine write_file(p, t)
        character(*), intent(in) :: p, t
        integer :: u, ios
        open (newunit=u, file=p, access='stream', form='unformatted', status='replace', iostat=ios)
        if (ios /= 0) call usage('cannot write '//p)
        write (u) t
        close (u)
    end subroutine write_file

    subroutine usage(msg)
        character(*), intent(in) :: msg
        write (error_unit, '(a)') 'sfix: '//msg
        write (error_unit, '(a)') 'usage: sfix [options] file   (sfix --help for the options)'
        error stop 1
    end subroutine usage

    subroutine help()
        write (output_unit, '(a)') 'usage: sfix [options] file'
        write (output_unit, '(a)') 'Rewrites a Fortran source file, keeping everything else as written, and'
        write (output_unit, '(a)') 'writes the result to standard output (or -o FILE).'
        write (output_unit, '(a)') '  --enddo          DO loops ended by a labeled statement (DO 10 ... 10 CONTINUE)'
        write (output_unit, '(a)') '                   written with END DO'
        write (output_unit, '(a)') '  --double-colon   "::" in type declarations without it (REAL X -> REAL :: X)'
        write (output_unit, '(a)') '  --intrinsic-keywords  arguments of intrinsics such as DIM, KIND, MASK and BACK given'
        write (output_unit, '(a)') '                   by position written with their keywords (SUM(A, 1) -> SUM(A, DIM=1))'
        write (output_unit, '(a)') '  --prune          external procedures that nothing reached from the main program'
        write (output_unit, '(a)') '                   calls or names removed, with the comments before them (not'
        write (output_unit, '(a)') '                   part of --all); give the program''s other files with --context'
        write (output_unit, '(a)') '  --list           with --prune: write the procedures kept and removed, and'
        write (output_unit, '(a)') '                   change nothing'
        write (output_unit, '(a)') '  --context FILE   another file of the program (not changed): the modules the'
        write (output_unit, '(a)') '                   source uses, for --intrinsic-keywords, or the other files,'
        write (output_unit, '(a)') '                   for --prune; may be repeated, in the order of compilation'
        write (output_unit, '(a)') '  --all            all of the above but --prune'
        write (output_unit, '(a)') '  -o FILE          write the result to FILE'
        write (output_unit, '(a)') '  -ffixed-form, -ffree-form   the source form (by default from the extension)'
        write (output_unit, '(a)') '  --verbose        say what was changed, and why not where something was not'
    end subroutine help
end program sfix
