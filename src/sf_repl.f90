! SPDX-License-Identifier: MIT
!> The interactive REPL, started by sfort without a source file.
!>
!> The session is a buffer of Fortran source in five sections: modules, USE
!> and IMPLICIT statements, declarations, executable statements and contained
!> procedures, which make up "program repl_session". Each step (a statement,
!> a completed construct, a declaration, a procedure, a module, or a bare
!> expression to show) runs in a child sfort process, which compiles the whole
!> buffer, so that an error rejects the entry and leaves the session as it
!> was. The child restores the values kept from the earlier steps, runs only
!> the new statements (the earlier ones are compiled but jumped over), and
!> saves the values again; so earlier output is not repeated.
module sf_repl
    use, intrinsic :: iso_fortran_env, only: input_unit, output_unit, error_unit
    use, intrinsic :: iso_c_binding, only: c_int, c_char, c_null_char
    use sf_base
    use sf_native, only: hash_hex
    implicit none
    private
    public :: repl_main

    interface
        subroutine sleep_ms(ms) bind(c, name='sf_sleep_ms')
            import :: c_int
            integer(c_int), value :: ms
        end subroutine sleep_ms
        subroutine c_setenv(name, value) bind(c, name='sf_setenv')
            import :: c_char
            character(kind=c_char), intent(in) :: name(*), value(*)
        end subroutine c_setenv
    end interface

    !> Background compilation (.compile on, or --background-compile): after
    !> each entry the program of the buffer is built in the background by
    !> "sfort --compile" (with bounds checking), one build at a time; .run
    !> runs the executable when the values kept are those of the buffer, and
    !> .time also times it. Each build is named by the hash of its program:
    !> files bg_base_<hash>.f90, .exe, .log and the marker .ok or .fail.
    logical :: bg_on = .false.
    character(:), allocatable :: bg_busy
    !> Options for the child sforts (-I, -L, -l, library files).
    character(:), allocatable :: child_opts
    !> Native procedures: the procedures entered (with the USE and IMPLICIT
    !> lines) are also tried as a native module, repl_native, which the
    !> program uses, by "sfort --native-probe" in the background (files
    !> bg_base_n<key>..., key the hash of the modules, USE lines and
    !> procedures). Once that succeeds, every step and expression runs with
    !> the procedures compiled, while the values kept stay in the session.
    character(:), allocatable :: bg_nbusy

    type :: line_t
        character(:), allocatable :: s
    end type line_t

    !> Sections of the buffer.
    integer, parameter :: S_MOD = 1, S_USE = 2, S_SPEC = 3, S_EXEC = 4, S_PROC = 5
    type :: section_t
        type(line_t), allocatable :: l(:)
        integer :: n = 0
    end type section_t
    type(section_t) :: sec(5)

    !> Executable lines already run; whether the buffer must run again from
    !> the start (after an edit or a load).
    integer :: ndone = 0
    logical :: needs_run = .false.
    !> Files of the session: the state kept, the next state, the program for
    !> the child, its error output.
    character(:), allocatable :: st_cur, st_new, src_file, err_file, exe, prompt, time_file, probe_file
    logical :: have_state = .false., implicit_mode = .false.

    ! A construct being entered over several lines.
    type(line_t), allocatable :: pend(:)
    integer :: npend = 0, depth = 0, pend_sect = 0
    integer :: labels(64), nlabels = 0

    ! Notes about declarations replaced by the entry being added.
    type(line_t), allocatable :: notes(:)
    integer :: nnotes = 0
    !> The number of lines of the entry being added (its messages are shown
    !> without a line number).
    integer :: nnew = huge(1)

    !> .time: the next step is timed (and its times reported unless quiet,
    !> when its output is discarded); the times of the last timed step.
    logical :: timing = .false., quiet = .false., report_each = .true.
    real(dp) :: last_compile = 0, last_run = 0

    !> The generated program: for each of its lines, the buffer line shown by
    !> .list (0 for the wrapper), and the first line of the new entry.
    integer, allocatable :: gen_map(:)

contains

    !> The interactive REPL: read lines until a statement or construct is
    !> complete, then compile and run the session's program with it (in the
    !> background with background), or run a dot command (.vars, .del, ...).
    subroutine repl_main(implicit_typing, nologo, prompt_text, background, options)
        logical, intent(in) :: implicit_typing, nologo
        character(*), intent(in) :: prompt_text
        logical, intent(in), optional :: background
        ! (Options for the child sforts: -I, -L, -l, library files.)
        character(*), intent(in), optional :: options
        character(:), allocatable :: line
        logical :: eof
        integer :: k
        implicit_mode = implicit_typing
        prompt = prompt_text
        bg_busy = ''
        bg_nbusy = ''
        child_opts = ''
        if (present(options)) child_opts = options
        if (present(background)) bg_on = background
        if (bg_on) call bg_environment()
        call session_files()
        do k = 1, 5
            allocate (sec(k)%l(16))
        end do
        allocate (pend(16))
        if (.not. nologo) write (output_unit, '(a)') 'sfort REPL. Enter Fortran declarations, statements and '// &
            'expressions; .help lists the commands.'
        do
            if (npend > 0) then
                if (len(prompt) > 0) call show_prompt('... ')
            else
                ! (While the next line is typed, the program is built.)
                call bg_kick()
                call show_prompt(prompt)
            end if
            call read_line(line, eof)
            if (eof) then
                if (npend > 0) write (error_unit, '(a)') 'error: input ended inside an unfinished construct'
                exit
            end if
            if (index(line, '@') > 0 .and. .not. is_command(line)) line = matrix_ops(line)
            if (npend > 0) then
                call add_pending(line)
                cycle
            end if
            if (len_trim(line) == 0) cycle
            if (first_char(line) == '!') cycle
            if (is_command(line)) then
                if (.not. command(trim(adjustl(line)))) exit
                cycle
            end if
            if (shorthand(line)) cycle
            call enter(line)
        end do
        call cleanup()
        call quit(0)
    end subroutine repl_main

    ! ---------------------------------------------------------------- input
    subroutine show_prompt(p)
        character(*), intent(in) :: p
        write (output_unit, '(a)', advance='no') p
        flush (output_unit)
    end subroutine show_prompt

    subroutine read_line(line, eof)
        character(:), allocatable, intent(out) :: line
        logical, intent(out) :: eof
        character(256) :: buf
        integer :: ios, sz
        line = ''
        eof = .false.
        do
            read (input_unit, '(a)', advance='no', size=sz, iostat=ios) buf
            line = line//buf(1:sz)
            if (is_iostat_eor(ios)) exit
            if (ios /= 0) then
                eof = len(line) == 0
                exit
            end if
        end do
        ! A CR from a Windows line end.
        if (len(line) > 0) then
            if (line(len(line):len(line)) == achar(13)) line = line(1:len(line) - 1)
        end if
    end subroutine read_line

    logical function is_command(line) result(yes)
        character(*), intent(in) :: line
        character(:), allocatable :: t
        t = trim(adjustl(line))
        yes = .false.
        if (len(t) == 0) return
        ! (?name: .module name. No statement begins with "?".)
        if (t(1:1) == '?') then
            yes = .true.
            return
        end if
        if (t(1:1) /= '.') return
        if (len(t) == 1) then
            yes = .true.
        else
            yes = is_letter(t(2:2))
        end if
    end function is_command

    !> A new entry, or the first line of a construct.
    subroutine enter(line)
        character(*), intent(in) :: line
        integer :: sct
        sct = classify(line)
        depth = 0
        nlabels = 0
        call block_delta(line, depth)
        if (depth > 0) then
            pend_sect = sct
            npend = 0
            call push_pending(line)
            return
        end if
        call entry_done([line_t(line)], sct)
    end subroutine enter

    subroutine add_pending(line)
        character(*), intent(in) :: line
        call push_pending(line)
        call block_delta(line, depth)
        if (depth <= 0) then
            call entry_done(pend(1:npend), pend_sect)
            npend = 0
            depth = 0
        end if
    end subroutine add_pending

    subroutine push_pending(line)
        character(*), intent(in) :: line
        type(line_t), allocatable :: tmp(:)
        if (npend == size(pend)) then
            allocate (tmp(2*npend))
            tmp(1:npend) = pend(1:npend)
            call move_alloc(tmp, pend)
        end if
        npend = npend + 1
        pend(npend)%s = line
    end subroutine push_pending

    !> A complete entry (one or more lines) for section sct.
    subroutine entry_done(lines, sct, accepted)
        type(line_t), intent(in) :: lines(:)
        integer, intent(in) :: sct
        logical, intent(out), optional :: accepted
        integer :: k, n0, pos
        logical :: ok
        type(section_t) :: backup
        if (present(accepted)) accepted = .false.
        if (sct == S_EXEC .and. size(lines) == 1) then
            if (is_query(lines(1)%s)) then
                call query(trim(adjustl(lines(1)%s)))
                return
            end if
        end if
        ! A declaration, type, procedure or module given again replaces the
        ! earlier one (restored if the entry is rejected).
        backup = sec(sct)
        nnotes = 0
        pos = 0
        if (sct /= S_EXEC .and. sct /= S_USE) call replace_earlier(lines, sct, pos)
        if (pos > 0) then
            ! (In the place of what it replaces, so that the lines after it,
            ! which may use it, still come after it.)
            n0 = pos - 1
            call insert_at(sct, pos, lines)
        else
            n0 = sec(sct)%n
            do k = 1, size(lines)
                call append(sct, lines(k)%s)
            end do
        end if
        nnew = size(lines)
        ok = run_step(sct == S_EXEC, n0, sct)
        nnew = huge(1)
        if (.not. ok) then
            ! Rejected: the session is as it was.
            sec(sct) = backup
            return
        end if
        if (present(accepted)) accepted = .true.
        do k = 1, nnotes
            write (output_unit, '(a)') notes(k)%s
        end do
        if (nnotes > 0 .and. ndone > 0 .and. sct == S_SPEC) &
            write (output_unit, '(a)') 'warning: '//int_str(int(ndone, kind=i8))//' executable line'// &
                trim(merge('s ', '  ', ndone > 1))//' already ran with the earlier declaration (a value that '// &
                'no longer fits is now undefined); "." runs the buffer again'
    end subroutine entry_done

    !> The shorthands of the prompt (as in ofort), stored as standard Fortran:
    !>   let x = expr        a declaration of x with the type, kind and rank of
    !>                       expr (an array ALLOCATABLE, a CHARACTER value not a
    !>                       literal of deferred length), then x = expr
    !>   const n = expr      a named constant: type, PARAMETER :: n = expr (an
    !>                       array of implied shape, a CHARACTER one len=*)
    !>   reconst n = expr    the same, replacing the declaration of the named
    !>                       constant n, in its place
    !> x(3) or n(2,2) gives the shape. The type is the compiler's, of an
    !> ASSOCIATE of expr (a child step of mode "type"). False if line is not
    !> one of these.
    logical function shorthand(line) result(yes)
        character(*), intent(in) :: line
        character(:), allocatable :: t, kw, nm, shape, rhs, decl, ty, dims, low
        integer :: i, d, rank, rc, bar
        logical :: ok, is_param
        type(section_t) :: backup
        yes = .false.
        t = trim(adjustl(line))
        low = lower(t)
        kw = ''
        if (starts_with(low, 'let ')) kw = 'let'
        if (starts_with(low, 'const ')) kw = 'const'
        if (starts_with(low, 'reconst ')) kw = 'reconst'
        if (len(kw) == 0) return
        ! The name, the shape if given, "=", the value.
        i = len(kw) + 1
        do while (i <= len(t))
            if (t(i:i) /= ' ') exit
            i = i + 1
        end do
        if (i > len(t)) return
        if (.not. is_letter(t(i:i))) return
        d = i
        do while (i <= len(t))
            if (.not. is_name_char(t(i:i))) exit
            i = i + 1
        end do
        nm = lower(t(d:i - 1))
        shape = ''
        if (i <= len(t)) then
            if (t(i:i) == '(') then
                d = 0
                bar = i
                do while (i <= len(t))
                    if (t(i:i) == '(') d = d + 1
                    if (t(i:i) == ')') d = d - 1
                    i = i + 1
                    if (d == 0) exit
                end do
                if (d /= 0) return
                shape = t(bar:i - 1)
            end if
        end if
        do while (i <= len(t))
            if (t(i:i) /= ' ') exit
            i = i + 1
        end do
        if (i >= len(t)) return
        if (t(i:i) /= '=' .or. t(i + 1:i + 1) == '=') return
        rhs = trim(adjustl(without_comment(t(i + 1:))))
        if (len(rhs) == 0) return
        yes = .true.
        ! (What the name is now.)
        is_param = .false.
        ok = .false.
        call find_declared(nm, ok, is_param)
        if (kw == 'let' .and. ok) then
            write (error_unit, '(a)') 'error: LET variable "'//nm//'" already exists; use assignment: '//nm//' = ...'
            return
        else if (kw == 'const' .and. ok) then
            write (error_unit, '(a)') 'error: CONST name "'//nm//'" already exists; use reconst '//nm// &
                ' = ... to replace a named constant'
            return
        else if (kw == 'reconst' .and. .not. is_param) then
            if (ok) then
                write (error_unit, '(a)') 'error: RECONST name "'//nm//'" exists but is not a named constant'
            else
                write (error_unit, '(a)') 'error: RECONST name "'//nm//'" is not an existing named constant'
            end if
            return
        end if
        ! The type of the value.
        call probe_value(rhs, ty, rank, rc)
        if (rc /= 0) then
            call report_errors(0, 0)
            return
        end if
        if (len(ty) == 0) then
            write (error_unit, '(a)') 'error: cannot infer the type for '//kw//'; use an explicit declaration'
            return
        end if
        dims = ''
        do i = 1, rank
            if (i > 1) dims = dims//','
            dims = dims//merge(':', '*', kw == 'let')
        end do
        if (rank > 0) dims = '('//dims//')'
        if (len(shape) > 0) dims = shape
        if (kw == 'let') then
            if (ty == 'character') then
                if (literal_length(rhs) >= 0) then
                    ty = 'character(len='//int_str(int(literal_length(rhs), kind=i8))//')'
                else if (len(shape) > 0) then
                    write (error_unit, '(a)') 'error: cannot infer the length for let '//nm//shape// &
                        '; use an explicit declaration'
                    return
                else
                    ty = 'character(:)'
                    if (rank == 0) ty = ty//', allocatable'
                end if
            end if
            if (rank > 0 .and. len(shape) == 0) ty = ty//', allocatable'
            backup = sec(S_SPEC)
            call append(S_SPEC, ty//' :: '//nm//dims)
            call entry_done([line_t(nm//' = '//rhs)], S_EXEC, ok)
            if (.not. ok) sec(S_SPEC) = backup
        else
            if (ty == 'character') ty = 'character(len=*)'
            call entry_done([line_t(ty//', parameter :: '//nm//dims//' = '//rhs)], S_SPEC)
        end if
    contains
        !> Whether name n is declared (found), and as a named constant.
        subroutine find_declared(n, found, param)
            character(*), intent(in) :: n
            logical, intent(out) :: found, param
            type(line_t), allocatable :: ents(:)
            integer :: j, k, start, depth_at
            found = .false.
            param = .false.
            ! (Not the components of a type definition, nor what an
            ! interface block declares: lines inside blocks.)
            depth_at = 0
            do j = 1, sec(S_SPEC)%n
                k = depth_at
                call block_delta(sec(S_SPEC)%l(j)%s, depth_at)
                if (k > 0) cycle
                call decl_entities(sec(S_SPEC)%l(j)%s, ents, start)
                do k = 1, size(ents)
                    if (entity_name(ents(k)%s) /= n) cycle
                    found = .true.
                    param = index(lower(sec(S_SPEC)%l(j)%s(1:start - 1)), 'parameter') > 0
                end do
            end do
        end subroutine find_declared
    end function shorthand

    !> The type-spec (without length) and rank of expression expr in the
    !> session's program, from the compiler (a child step of mode "type",
    !> compiled, not run, an ASSOCIATE with expr); rc, the child's exit
    !> status; ty empty when it gives none.
    subroutine probe_value(expr, ty, rank, rc)
        character(*), intent(in) :: expr
        character(:), allocatable, intent(out) :: ty
        integer, intent(out) :: rank, rc
        character(:), allocatable :: text
        character(256) :: buf
        integer :: skip, u, ios, bar
        ty = ''
        rank = -1
        text = program_text(sec(S_EXEC)%n + 1, 'associate (sfort_probe_ => '//expr//'); end associate', skip, &
                            .false.)
        call write_file(src_file, text)
        call delete_file(probe_file)
        call run_child('type', skip, .true., rc)
        if (rc /= 0) return
        open (newunit=u, file=probe_file, status='old', action='read', iostat=ios)
        if (ios == 0) then
            read (u, '(a)', iostat=ios) buf
            if (ios == 0) ty = trim(buf)
            close (u)
        end if
        call delete_file(probe_file)
        bar = index(ty, '|')
        if (bar == 0) then
            ty = ''
            return
        end if
        read (ty(bar + 1:), *, iostat=ios) rank
        if (ios /= 0) then
            ty = ''
            return
        end if
        ty = ty(1:bar - 1)
    end subroutine probe_value

    !> The matrix product operator of the prompt (as NumPy's), stored as
    !> standard Fortran: a @ b is matmul(a, b), or dot_product(a, b) when
    !> both are of rank 1 (which for COMPLEX conjugates a, unlike NumPy).
    !> @ binds as * does, from the left: 2*a @ b is matmul(2*a, b), -a @ b
    !> is -matmul(a, b), a @ b @ c is matmul(matmul(a, b), c), and its right
    !> operand is a primary, or one raised to a power. A prefix @ (F2023's
    !> multiple subscript, a(@v)) is left alone. The ranks are the
    !> compiler's (probe_value); in a construct being entered, a name
    !> declared in it has the rank declared there (a dummy, a local); where
    !> no rank is found, matmul, whose arguments the compiler then checks.
    !> Shown, at a prompt, as it is stored.
    function matrix_ops(line) result(t)
        character(*), intent(in) :: line
        character(:), allocatable :: t, lhs, rhs, fn
        integer, allocatable :: m(:)
        integer :: i, at, l0, r1, rl, rr
        ! (The products made, and their ranks, -1 if not known.)
        type(line_t), allocatable :: made(:)
        integer, allocatable :: made_rank(:)
        allocate (made(0), made_rank(0))
        t = line
        do
            call mark(t, m)
            ! (The first binary @ whose operands have none.)
            at = 0
            do i = 1, len(t)
                if (m(i) /= 0 .or. t(i:i) /= '@') cycle
                if (.not. binary_at(i)) cycle
                l0 = left_start(i - 1)
                r1 = right_end(i + 1)
                if (l0 == 0 .or. r1 == 0) cycle
                if (has_at(l0, i - 1) .or. has_at(i + 1, r1)) cycle
                at = i
                exit
            end do
            if (at == 0) exit
            ! (Without parentheses enclosing a whole operand, which the
            ! argument does not need.)
            lhs = unparen(t(l0:at - 1))
            rhs = unparen(t(at + 1:r1))
            fn = 'matmul'
            rl = rank_of(lhs)
            rr = -1
            if (rl == 1 .or. (rl >= 0 .and. npend > 0)) rr = rank_of(rhs)
            if (rl == 1 .and. rr == 1) fn = 'dot_product'
            made = [made, line_t(fn//'('//lhs//', '//rhs//')')]
            if (fn == 'dot_product') then
                made_rank = [made_rank, 0]
            else if (rl >= 0 .and. rr >= 0) then
                made_rank = [made_rank, rl + rr - 2]
            else
                made_rank = [made_rank, -1]
            end if
            t = t(1:l0 - 1)//made(size(made))%s//t(r1 + 1:)
        end do
        if (t /= line .and. len(prompt) > 0) write (output_unit, '(a)') '! '//trim(adjustl(t))
    contains
        !> The rank of expression e: a product made here, a name declared in
        !> the construct being entered, or the compiler's; -1 if not known.
        integer function rank_of(e) result(r)
            character(*), intent(in) :: e
            character(:), allocatable :: x, ty
            integer :: j, rc
            x = unparen(e)
            do j = 1, size(made)
                if (made(j)%s == x) then
                    r = made_rank(j)
                    return
                end if
            end do
            if (npend > 0 .and. is_name(x)) then
                r = declared_rank(lower(x))
                if (r >= 0) return
            end if
            call probe_value(x, ty, r, rc)
            if (rc /= 0 .or. len(ty) == 0) r = -1
        end function rank_of

        !> Expression e without blanks around it and parentheses enclosing
        !> it ((/ ... /) is kept).
        function unparen(e) result(x)
            character(*), intent(in) :: e
            character(:), allocatable :: x
            x = trim(adjustl(e))
            do while (len(x) > 2)
                if (x(1:1) /= '(' .or. x(2:2) == '/' .or. x(len(x):len(x)) /= ')') exit
                if (closing(x) /= len(x)) exit
                x = trim(adjustl(x(2:len(x) - 1)))
            end do
        end function unparen

        !> The position of the parenthesis closing the one that starts x.
        integer function closing(x) result(j)
            character(*), intent(in) :: x
            integer :: d
            d = 0
            do j = 1, len(x)
                if (x(j:j) == '(') d = d + 1
                if (x(j:j) == ')') d = d - 1
                if (d == 0) return
            end do
            j = 0
        end function closing

        !> The rank declared for name n by a line of the construct being
        !> entered (its shape, or a DIMENSION attribute), or -1.
        integer function declared_rank(n) result(r)
            character(*), intent(in) :: n
            type(line_t), allocatable :: ents(:)
            character(:), allocatable :: e, attrs
            integer :: j, k, start, p
            r = -1
            do j = 1, npend
                call decl_entities(pend(j)%s, ents, start)
                do k = 1, size(ents)
                    if (entity_name(ents(k)%s) /= n) cycle
                    e = trim(adjustl(ents(k)%s))
                    e = adjustl(e(len(n) + 1:))
                    if (len_trim(e) > 0) then
                        if (e(1:1) == '(') then
                            r = shape_rank(e)
                            return
                        end if
                    end if
                    attrs = lower(pend(j)%s(1:max(start - 1, 0)))
                    p = index(attrs, 'dimension')
                    r = 0
                    if (p > 0) then
                        attrs = adjustl(attrs(p + 9:))
                        if (len(attrs) > 0) then
                            if (attrs(1:1) == '(') r = shape_rank(attrs)
                        end if
                    end if
                    return
                end do
            end do
        end function declared_rank

        !> The rank of the array spec that starts s: its commas at depth 1,
        !> plus 1.
        integer function shape_rank(s) result(r)
            character(*), intent(in) :: s
            integer :: j, d
            r = 1
            d = 0
            do j = 1, len(s)
                if (s(j:j) == '(' .or. s(j:j) == '[') d = d + 1
                if (s(j:j) == ')' .or. s(j:j) == ']') d = d - 1
                if (d == 1 .and. s(j:j) == ',') r = r + 1
                if (d == 0) return
            end do
        end function shape_rank

        !> For each character of s: 0 code, 1 in a character literal, 2 in
        !> a comment.
        subroutine mark(s, k)
            character(*), intent(in) :: s
            integer, allocatable, intent(out) :: k(:)
            integer :: j
            character :: q
            allocate (k(len(s)))
            k = 0
            q = ' '
            do j = 1, len(s)
                if (q /= ' ') then
                    k(j) = 1
                    if (s(j:j) == q) q = ' '
                    cycle
                end if
                if (s(j:j) == '"' .or. s(j:j) == "'") then
                    q = s(j:j)
                    k(j) = 1
                else if (s(j:j) == '!') then
                    k(j:) = 2
                    exit
                end if
            end do
        end subroutine mark

        !> Whether the @ at j is binary: it follows an operand, not "(" or
        !> "," (a multiple subscript) nor the start.
        logical function binary_at(j) result(yes)
            integer, intent(in) :: j
            integer :: k
            k = back_blank(j - 1)
            yes = .false.
            if (k < 1) return
            yes = index('(,[=', t(k:k)) == 0
        end function binary_at

        logical function has_at(a, b) result(yes)
            integer, intent(in) :: a, b
            integer :: j
            yes = .false.
            do j = a, b
                if (m(j) == 0 .and. t(j:j) == '@') then
                    if (binary_at(j)) yes = .true.
                end if
            end do
        end function has_at

        !> The last non-blank character at or before j (0 if none).
        integer function back_blank(j) result(k)
            integer, intent(in) :: j
            k = j
            do while (k >= 1)
                if (t(k:k) /= ' ') exit
                k = k - 1
            end do
        end function back_blank

        !> The first non-blank character at or after j (len(t) + 1 if none).
        integer function fwd_blank(j) result(k)
            integer, intent(in) :: j
            k = j
            do while (k <= len(t))
                if (t(k:k) /= ' ') exit
                k = k + 1
            end do
        end function fwd_blank

        !> The start of the left operand of an @ just after e: primaries
        !> joined by *, / and ** (0 if there is none).
        integer function left_start(e) result(s)
            integer, intent(in) :: e
            integer :: k, b
            s = 0
            k = back_blank(e)
            do
                if (k < 1) exit
                b = prim_start(k)
                if (b == 0) exit
                s = b
                k = back_blank(b - 1)
                if (k < 1) exit
                if (t(k:k) == '*') then
                    k = k - 1
                    if (k >= 1) then
                        if (t(k:k) == '*') k = k - 1
                    end if
                else if (t(k:k) == '/' .and. k > 1) then
                    if (t(k - 1:k - 1) == '/' .or. t(k - 1:k - 1) == '(') exit
                    k = k - 1
                else
                    exit
                end if
                k = back_blank(k)
            end do
        end function left_start

        !> The start of the primary (with its subscripts and components)
        !> ending at k, or 0.
        integer function prim_start(k) result(b)
            integer, intent(in) :: k
            integer :: j
            b = 0
            if (m(k) == 1) then
                b = k
                do while (b > 1)
                    if (m(b - 1) /= 1) exit
                    b = b - 1
                end do
                return
            end if
            j = k
            do
                if (t(j:j) == ')' .or. t(j:j) == ']') then
                    j = match_back(j)
                    if (j == 0) return
                else
                    j = word_back(j)
                    if (j == 0) return
                end if
                b = j
                if (j == 1) return
                ! (A name before (...), (...) before (...), a component.)
                if (t(b:b) == '(' .and. (is_name_char(t(j - 1:j - 1)) .or. t(j - 1:j - 1) == ')')) then
                    j = j - 1
                else if (t(j - 1:j - 1) == '%' .and. j > 2) then
                    j = j - 2
                else
                    return
                end if
            end do
        end function prim_start

        !> The bracket opening the one at k, or 0.
        integer function match_back(k) result(j)
            integer, intent(in) :: k
            integer :: d
            d = 0
            do j = k, 1, -1
                if (m(j) /= 0) cycle
                if (t(j:j) == ')' .or. t(j:j) == ']') d = d + 1
                if (t(j:j) == '(' .or. t(j:j) == '[') d = d - 1
                if (d == 0) return
            end do
            j = 0
        end function match_back

        !> The start of the name or literal constant ending at k, or 0.
        integer function word_back(k) result(b)
            integer, intent(in) :: k
            character :: c
            b = k
            do while (b >= 1)
                c = t(b:b)
                if (is_name_char(c)) then
                    b = b - 1
                else if (c == '.' .and. digit_next_to(b)) then
                    b = b - 1
                else if ((c == '+' .or. c == '-') .and. exponent_sign(b)) then
                    b = b - 1
                else
                    exit
                end if
            end do
            b = b + 1
            if (b > k) b = 0
        end function word_back

        logical function digit_next_to(j) result(yes)
            integer, intent(in) :: j
            yes = .false.
            if (j > 1) yes = is_digit(t(j - 1:j - 1))
            if (j < len(t)) yes = yes .or. is_digit(t(j + 1:j + 1))
        end function digit_next_to

        !> Whether the sign at j is that of the exponent of a REAL literal
        !> (1.5e-3).
        logical function exponent_sign(j) result(yes)
            integer, intent(in) :: j
            integer :: k
            yes = .false.
            if (j < 3 .or. j >= len(t)) return
            if (.not. is_digit(t(j + 1:j + 1))) return
            if (index('eEdDqQ', t(j - 1:j - 1)) == 0) return
            k = j - 2
            if (.not. (is_digit(t(k:k)) .or. t(k:k) == '.')) return
            do while (k >= 1)
                if (.not. (is_digit(t(k:k)) .or. t(k:k) == '.')) exit
                k = k - 1
            end do
            yes = .true.
            if (k >= 1) yes = .not. is_name_char(t(k:k))
        end function exponent_sign

        !> The end of the right operand of an @ just before s: a primary,
        !> or one raised to a power (0 if there is none).
        integer function right_end(s) result(e)
            integer, intent(in) :: s
            integer :: k
            e = 0
            k = fwd_blank(s)
            do
                if (k > len(t)) return
                k = prim_end(k)
                if (k == 0) return
                e = k
                k = fwd_blank(k + 1)
                if (k + 1 > len(t)) return
                if (t(k:k + 1) /= '**') return
                k = fwd_blank(k + 2)
            end do
        end function right_end

        !> The end of the primary (with its subscripts and components)
        !> starting at k, or 0.
        integer function prim_end(k) result(e)
            integer, intent(in) :: k
            integer :: j
            e = 0
            if (m(k) == 1) then
                e = k
                do while (e < len(t))
                    if (m(e + 1) /= 1) exit
                    e = e + 1
                end do
                return
            end if
            j = k
            do
                if (t(j:j) == '(' .or. t(j:j) == '[') then
                    j = match_fwd(j)
                else
                    j = word_fwd(j)
                end if
                if (j == 0) return
                e = j
                if (j == len(t)) return
                if (t(j + 1:j + 1) == '(') then
                    j = j + 1
                else if (t(j + 1:j + 1) == '%' .and. j + 2 <= len(t)) then
                    j = j + 2
                else
                    return
                end if
            end do
        end function prim_end

        !> The bracket closing the one at k, or 0.
        integer function match_fwd(k) result(j)
            integer, intent(in) :: k
            integer :: d
            d = 0
            do j = k, len(t)
                if (m(j) /= 0) cycle
                if (t(j:j) == '(' .or. t(j:j) == '[') d = d + 1
                if (t(j:j) == ')' .or. t(j:j) == ']') d = d - 1
                if (d == 0) return
            end do
            j = 0
        end function match_fwd

        !> The end of the name or literal constant starting at k, or 0.
        integer function word_fwd(k) result(e)
            integer, intent(in) :: k
            character :: c
            logical :: number
            number = is_digit(t(k:k)) .or. t(k:k) == '.'
            e = k
            do while (e <= len(t))
                c = t(e:e)
                if (is_name_char(c)) then
                    e = e + 1
                else if (c == '.' .and. digit_next_to(e)) then
                    e = e + 1
                else if ((c == '+' .or. c == '-') .and. number .and. e > k .and. e < len(t)) then
                    if (index('eEdDqQ', t(e - 1:e - 1)) == 0 .or. .not. is_digit(t(e + 1:e + 1))) exit
                    e = e + 1
                else
                    exit
                end if
            end do
            e = e - 1
            if (e < k) e = 0
        end function word_fwd
    end function matrix_ops

    !> Text t up to a comment (! outside quotes).
    function without_comment(t) result(r)
        character(*), intent(in) :: t
        character(:), allocatable :: r
        integer :: i
        character :: q
        q = ' '
        r = t
        do i = 1, len(t)
            if (q /= ' ') then
                if (t(i:i) == q) q = ' '
                cycle
            end if
            if (t(i:i) == '"' .or. t(i:i) == "'") q = t(i:i)
            if (t(i:i) == '!') then
                r = t(1:i - 1)
                return
            end if
        end do
    end function without_comment

    !> The length of the value of t if it is one character literal, or -1.
    integer function literal_length(t) result(n)
        character(*), intent(in) :: t
        integer :: i
        character :: q
        n = -1
        if (len(t) < 2) return
        q = t(1:1)
        if (q /= '"' .and. q /= "'") return
        if (t(len(t):len(t)) /= q) return
        n = 0
        i = 2
        do while (i < len(t))
            if (t(i:i) == q) then
                ! (Only a doubled quote inside.)
                if (t(i + 1:i + 1) /= q .or. i + 1 == len(t)) then
                    n = -1
                    return
                end if
                i = i + 1
            end if
            n = n + 1
            i = i + 1
        end do
    end function literal_length

    !> Lines inserted into section sct before line pos.
    subroutine insert_at(sct, pos, lines)
        integer, intent(in) :: sct, pos
        type(line_t), intent(in) :: lines(:)
        integer :: k, n
        n = size(lines)
        do k = 1, n
            call append(sct, '')
        end do
        sec(sct)%l(pos + n:sec(sct)%n) = sec(sct)%l(pos:sec(sct)%n - n)
        do k = 1, n
            sec(sct)%l(pos + k - 1)%s = lines(k)%s
        end do
    end subroutine insert_at

    !> Removes from section sct what the new entry declares again: entities
    !> of a declaration (from the lines declaring them, or those lines), or a
    !> type definition, procedure or module of the same name; pos is where
    !> the entry goes (the first line it replaced, or before the first line
    !> it took names from; 0 for the end). Notes are kept to show if the
    !> entry is accepted.
    subroutine replace_earlier(lines, sct, pos)
        type(line_t), intent(in) :: lines(:)
        integer, intent(in) :: sct
        integer, intent(out) :: pos
        type(line_t), allocatable :: new(:), old(:), keep(:)
        character(:), allocatable :: prefix, name, rebuilt
        integer :: j, k, m, first, last, start
        logical :: gone
        pos = 0
        ! A block: a type definition, procedure or module.
        name = block_name(lines(1)%s, sct)
        if (len(name) > 0) then
            call find_block(sct, name, first, last)
            if (first > 0) then
                pos = first
                call add_note('note: '//name//' replaces the earlier definition (line '// &
                              int_str(int(offset(sct) + first, kind=i8))//')')
                sec(sct)%l(first:sec(sct)%n - (last - first + 1)) = sec(sct)%l(last + 1:sec(sct)%n)
                sec(sct)%n = sec(sct)%n - (last - first + 1)
            end if
            return
        end if
        if (size(lines) /= 1) return
        call decl_entities(lines(1)%s, new, start)
        if (size(new) == 0) return
        do j = sec(sct)%n, 1, -1
            call decl_entities(sec(sct)%l(j)%s, old, start)
            if (size(old) == 0) cycle
            allocate (keep(0))
            do k = 1, size(old)
                gone = .false.
                do m = 1, size(new)
                    if (entity_name(old(k)%s) == entity_name(new(m)%s)) gone = .true.
                end do
                if (gone) then
                    call add_note('note: '//entity_name(old(k)%s)//' was '//declared_as(sec(sct)%l(j)%s, &
                                  old(k)%s)//' (line '//int_str(int(offset(sct) + j, kind=i8))//'), now '// &
                                  declared_as(lines(1)%s, matching(new, entity_name(old(k)%s))))
                else
                    keep = [keep, old(k)]
                end if
            end do
            if (size(keep) < size(old)) then
                ! (The lowest such line; earlier ones shift nothing above.)
                pos = j
                if (size(keep) == 0) then
                    sec(sct)%l(j:sec(sct)%n - 1) = sec(sct)%l(j + 1:sec(sct)%n)
                    sec(sct)%n = sec(sct)%n - 1
                else
                    prefix = sec(sct)%l(j)%s(1:start - 1)
                    rebuilt = trim(prefix)
                    if (rebuilt(len(rebuilt):) /= ':') rebuilt = rebuilt//' ::'
                    rebuilt = rebuilt//' '//trim(adjustl(keep(1)%s))
                    do k = 2, size(keep)
                        rebuilt = rebuilt//', '//trim(adjustl(keep(k)%s))
                    end do
                    sec(sct)%l(j)%s = rebuilt
                end if
            end if
            deallocate (keep)
        end do
    end subroutine replace_earlier

    !> The first display line number of section sct, less one.
    integer function offset(sct) result(n)
        integer, intent(in) :: sct
        integer :: k
        n = 0
        do k = 1, sct - 1
            n = n + sec(k)%n
        end do
    end function offset

    subroutine add_note(text)
        character(*), intent(in) :: text
        type(line_t), allocatable :: tmp(:)
        if (.not. allocated(notes)) allocate (notes(4))
        if (nnotes == size(notes)) then
            allocate (tmp(2*nnotes))
            tmp(1:nnotes) = notes(1:nnotes)
            call move_alloc(tmp, notes)
        end if
        nnotes = nnotes + 1
        notes(nnotes)%s = text
    end subroutine add_note

    !> The entity of list ents named nm.
    function matching(ents, nm) result(e)
        type(line_t), intent(in) :: ents(:)
        character(*), intent(in) :: nm
        character(:), allocatable :: e
        integer :: k
        e = nm
        do k = 1, size(ents)
            if (entity_name(ents(k)%s) == nm) e = ents(k)%s
        end do
    end function matching

    !> How entity e is declared by line: its value for a named constant (as
    !> "10"), otherwise the type and the entity (as "real :: x(3)").
    function declared_as(line, e) result(s)
        character(*), intent(in) :: line, e
        character(:), allocatable :: s, t
        integer :: p, start
        type(line_t), allocatable :: ents(:)
        t = trim(adjustl(e))
        p = index(t, '=')
        if (index(lower(line), 'parameter') > 0 .and. p > 0) then
            s = trim(adjustl(t(p + 1:)))
            return
        end if
        call decl_entities(line, ents, start)
        s = trim(adjustl(line(1:start - 1)))
        if (s(len(s):) /= ':') s = s//' ::'
        s = s//' '//t
    end function declared_as

    !> The entities declared by a type declaration line (as written, one per
    !> element), and where they start; none for other lines.
    subroutine decl_entities(line, ents, start)
        character(*), intent(in) :: line
        type(line_t), allocatable, intent(out) :: ents(:)
        integer, intent(out) :: start
        character(:), allocatable :: t, w1, w2
        integer :: i, d, p
        character :: q
        allocate (ents(0))
        start = 0
        t = lower(line)
        call words(trim(adjustl(t)), w1, w2)
        select case (w1)
        case ('integer', 'real', 'double', 'doubleprecision', 'complex', 'character', 'logical', 'class', &
              'procedure', 'type')
        case default
            return
        end select
        p = top_level_colons(t)
        if (p > 0) then
            start = p + 2
        else
            ! "real x(3)" or "real(8) x": after the type.
            i = index(t, w1) + len(w1)
            if (w1 == 'double') then
                i = index(t(i:), 'precision') + i - 1 + len('precision')
            end if
            do while (i <= len(t))
                if (t(i:i) /= ' ') exit
                i = i + 1
            end do
            if (i <= len(t)) then
                if (t(i:i) == '(') then
                    d = 0
                    do while (i <= len(t))
                        if (t(i:i) == '(') d = d + 1
                        if (t(i:i) == ')') d = d - 1
                        i = i + 1
                        if (d == 0) exit
                    end do
                else if (t(i:i) == '*') then
                    i = i + 1
                    do while (i <= len(t))
                        if (.not. is_digit(t(i:i))) exit
                        i = i + 1
                    end do
                end if
            end if
            if (w1 == 'type' .or. w1 == 'class' .or. w1 == 'procedure') then
                if (index(t, '(') == 0) return
            end if
            start = i
        end if
        ! The entities: split at the commas outside parentheses and quotes.
        d = 0
        q = ' '
        p = start
        do i = start, len(line)
            if (q /= ' ') then
                if (line(i:i) == q) q = ' '
                cycle
            end if
            select case (line(i:i))
            case ('"', "'"); q = line(i:i)
            case ('(', '['); d = d + 1
            case (')', ']'); d = d - 1
            case ('!'); exit
            case (',')
                if (d == 0) then
                    ents = [ents, line_t(line(p:i - 1))]
                    p = i + 1
                end if
            end select
        end do
        if (i > len(line)) i = len(line) + 1
        if (len_trim(line(p:i - 1)) > 0) ents = [ents, line_t(line(p:i - 1))]
    end subroutine decl_entities

    integer function top_level_colons(t) result(p)
        character(*), intent(in) :: t
        integer :: i, d
        d = 0
        p = 0
        do i = 1, len(t) - 1
            if (t(i:i) == '(') d = d + 1
            if (t(i:i) == ')') d = d - 1
            if (d == 0 .and. t(i:i + 1) == '::') then
                p = i
                return
            end if
        end do
    end function top_level_colons

    !> The name of an entity as written ("x(3) = 0" gives "x").
    function entity_name(e) result(nm)
        character(*), intent(in) :: e
        character(:), allocatable :: nm, t
        integer :: i
        t = lower(trim(adjustl(e)))
        i = 0
        do while (i < len(t))
            if (.not. is_name_char(t(i + 1:i + 1))) exit
            i = i + 1
        end do
        nm = t(1:i)
    end function entity_name

    !> The name defined by a block entry: a type definition (in the
    !> declarations), a procedure or a module; '' otherwise.
    function block_name(line, sct) result(nm)
        character(*), intent(in) :: line
        integer, intent(in) :: sct
        character(:), allocatable :: nm, t, w1, w2
        integer :: p
        nm = ''
        t = lower(trim(adjustl(line)))
        call words(t, w1, w2)
        select case (sct)
        case (S_MOD)
            if (w1 == 'module' .or. w1 == 'submodule') nm = w2
        case (S_PROC)
            p = word_pos(t, 'function')
            if (p == 0 .or. (word_pos(t, 'subroutine') > 0 .and. word_pos(t, 'subroutine') < p)) &
                p = word_pos(t, 'subroutine')
            if (p > 0) then
                if (t(p:p) == 'f') then
                    nm = entity_name(t(p + 8:))
                else
                    nm = entity_name(t(p + 10:))
                end if
            end if
        case (S_SPEC)
            if (w1 /= 'type') return
            if (starts_with(adjustl(t(5:)), '(') .or. w2 == 'is') return
            p = top_level_colons(t)
            if (p > 0) then
                nm = entity_name(t(p + 2:))
            else
                nm = w2
            end if
        end select
    end function block_name

    !> The lines first:last of the block of section sct named name (0 if none).
    subroutine find_block(sct, name, first, last)
        integer, intent(in) :: sct
        character(*), intent(in) :: name
        integer, intent(out) :: first, last
        integer :: j, d, keep_n, keep_labels(64)
        first = 0
        last = 0
        keep_n = nlabels
        keep_labels = labels
        j = 0
        do while (j < sec(sct)%n)
            j = j + 1
            d = 0
            nlabels = 0
            call block_delta(sec(sct)%l(j)%s, d)
            if (d <= 0) cycle
            if (block_name(sec(sct)%l(j)%s, sct) == name) first = j
            do while (d > 0 .and. j < sec(sct)%n)
                j = j + 1
                call block_delta(sec(sct)%l(j)%s, d)
            end do
            if (first > 0) then
                last = j
                exit
            end if
        end do
        nlabels = keep_n
        labels = keep_labels
    end subroutine find_block

    subroutine append(sct, text)
        integer, intent(in) :: sct
        character(*), intent(in) :: text
        type(line_t), allocatable :: tmp(:)
        if (sec(sct)%n == size(sec(sct)%l)) then
            allocate (tmp(2*sec(sct)%n))
            tmp(1:sec(sct)%n) = sec(sct)%l(1:sec(sct)%n)
            call move_alloc(tmp, sec(sct)%l)
        end if
        sec(sct)%n = sec(sct)%n + 1
        sec(sct)%l(sec(sct)%n)%s = text
    end subroutine append

    ! ---------------------------------------------------------------- classifying lines
    !> The section for the first line of an entry.
    integer function classify(line) result(sct)
        character(*), intent(in) :: line
        character(:), allocatable :: t, w1, w2
        t = lower(trim(adjustl(line)))
        call words(t, w1, w2)
        sct = S_EXEC
        if (w1 == 'module' .and. w2 /= 'procedure') then
            sct = S_MOD
        else if (w1 == 'submodule') then
            sct = S_MOD
        else if (is_procedure_start(t)) then
            sct = S_PROC
        else if (w1 == 'use' .or. w1 == 'implicit') then
            sct = S_USE
        else if (is_spec_start(t, w1, w2)) then
            sct = S_SPEC
        end if
    end function classify

    logical function is_spec_start(t, w1, w2) result(yes)
        character(*), intent(in) :: t, w1, w2
        character(:), allocatable :: rest
        yes = .false.
        select case (w1)
        case ('integer', 'real', 'double', 'doubleprecision', 'complex', 'character', 'logical', 'class', &
              'procedure', 'parameter', 'dimension', 'allocatable', 'save', 'external', 'intrinsic', 'target', &
              'pointer', 'data', 'interface', 'abstract', 'enum', 'public', 'private', 'protected', 'optional', &
              'namelist', 'common', 'equivalence', 'type', 'enumeration')
            ! Not an assignment to a variable of that name.
            rest = adjustl(t(len(w1) + 1:))
            if (len(rest) > 0) then
                if (rest(1:1) == '=' .and. .not. starts_with(rest, '==')) return
            end if
            if (w1 == 'type' .and. w2 == 'is') return
            yes = .true.
        end select
    end function is_spec_start

    !> FUNCTION or SUBROUTINE after prefixes and a type, as in
    !> "pure real(8) function f(x)".
    logical function is_procedure_start(t) result(yes)
        character(*), intent(in) :: t
        integer :: p, q
        yes = .false.
        if (starts_with(t, 'end')) then
            if (len(t) == 3) return
            if (.not. is_name_char(t(4:4))) return
        end if
        p = word_pos(t, 'function')
        q = word_pos(t, 'subroutine')
        if (p == 0 .or. (q > 0 .and. q < p)) p = q
        if (p == 0) return
        if (index(t(1:p - 1), '=') > 0 .or. index(t(1:p - 1), '"') > 0 .or. index(t(1:p - 1), "'") > 0) return
        if (index(t(1:p - 1), '%') > 0) return
        yes = .true.
    end function is_procedure_start

    !> Change of construct depth made by a line (and labeled DO loops ended
    !> by their labels).
    !> Change of construct depth made by a line: by each of its statements.
    subroutine block_delta(line, d)
        character(*), intent(in) :: line
        integer, intent(inout) :: d
        integer :: i, start
        character :: q
        q = ' '
        start = 1
        do i = 1, len(line)
            if (q /= ' ') then
                if (line(i:i) == q) q = ' '
                cycle
            end if
            select case (line(i:i))
            case ('"', "'"); q = line(i:i)
            case ('!'); exit
            case (';')
                call stmt_delta(line(start:i - 1), d)
                start = i + 1
            end select
        end do
        call stmt_delta(line(start:), d)
    end subroutine block_delta

    !> The change of construct depth d made by one statement, line: +1 for a
    !> statement that opens a construct (DO, IF ... THEN, SELECT, BLOCK, a type
    !> definition, ...), -1 for one that closes it, for the REPL to know when
    !> the input is complete.
    subroutine stmt_delta(line, d)
        character(*), intent(in) :: line
        integer, intent(inout) :: d
        character(:), allocatable :: t, w1, w2
        integer :: i, lab, ios
        t = lower(trim(adjustl(line)))
        if (len(t) == 0) return
        if (t(1:1) == '!') return
        ! A statement label: it may end labeled DO loops.
        i = 0
        do while (i < len(t))
            if (.not. is_digit(t(i + 1:i + 1))) exit
            i = i + 1
        end do
        if (i > 0) then
            read (t(1:i), *, iostat=ios) lab
            t = adjustl(t(i + 1:))
            do while (nlabels > 0)
                if (labels(nlabels) /= lab) exit
                nlabels = nlabels - 1
                d = d - 1
            end do
        end if
        ! A construct name, as in "outer: do".
        i = index(t, ':')
        if (i > 1 .and. index(t, '::') /= i) then
            if (is_name(t(1:i - 1))) t = adjustl(t(i + 1:))
        end if
        if (len(t) == 0) return
        call words(t, w1, w2)
        if (has_assignment(t) .and. w1 /= 'do' .and. w1 /= 'if' .and. w1 /= 'forall' .and. w1 /= 'where') return
        select case (w1)
        case ('end', 'enddo', 'endif', 'endselect', 'endblock', 'endassociate', 'endwhere', 'endforall', &
              'endtype', 'endinterface', 'endmodule', 'endsubmodule', 'endfunction', 'endsubroutine', &
              'endprogram', 'endenum', 'endenumeration')
            d = d - 1
        case ('do')
            if (len(w2) > 0) then
                if (is_digit(w2(1:1))) then
                    read (w2, *, iostat=ios) lab
                    if (nlabels < size(labels)) then
                        nlabels = nlabels + 1
                        labels(nlabels) = lab
                    end if
                end if
            end if
            d = d + 1
        case ('if')
            if (ends_with_word(t, 'then')) d = d + 1
        case ('select', 'selectcase', 'selecttype', 'associate', 'enum', 'interface', 'submodule')
            d = d + 1
        case ('enumeration')
            if (w2 == 'type') d = d + 1
        case ('block')
            if (w2 /= 'data') d = d + 1
        case ('abstract')
            if (w2 == 'interface') d = d + 1
        case ('where', 'forall')
            if (nothing_after_parens(t, len(w1) + 1)) d = d + 1
        case ('type')
            ! A definition, not TYPE(t) :: x or TYPE IS.
            if (.not. starts_with(adjustl(t(5:)), '(') .and. w2 /= 'is') d = d + 1
        case ('module')
            if (w2 /= 'procedure') d = d + 1
        case default
            if (is_procedure_start(t)) d = d + 1
        end select
    end subroutine stmt_delta

    !> Whether a single executable line is an expression to show, rather than
    !> a statement.
    logical function is_query(line) result(yes)
        character(*), intent(in) :: line
        character(:), allocatable :: t, w1, w2
        t = lower(trim(adjustl(line)))
        yes = .false.
        call words(t, w1, w2)
        if (has_assignment(t) .or. index(t, '=>') > 0) return
        select case (w1)
        case ('allocate', 'deallocate', 'nullify', 'print', 'write', 'read', 'open', 'close', 'inquire', &
              'rewind', 'backspace', 'endfile', 'flush', 'call', 'stop', 'error', 'exit', 'cycle', 'return', &
              'continue', 'go', 'goto', 'if', 'do', 'select', 'case', 'else', 'elseif', 'where', 'forall', &
              'block', 'associate', 'format', 'end', 'enddo', 'endif', 'wait', 'pause', 'entry')
            return
        end select
        if (is_digit(t(1:1))) then
            ! A labeled statement, unless it is a number.
            if (index(t, ' ') > 0) then
                if (is_letter(adjustl(t(index(t, ' '):)))) return
            end if
        end if
        yes = .true.
    end function is_query

    !> An "=" at the top level that is not part of ==, /=, <=, >= or =>.
    logical function has_assignment(t) result(yes)
        character(*), intent(in) :: t
        integer :: i, d
        character :: q
        yes = .false.
        d = 0
        q = ' '
        do i = 1, len(t)
            if (q /= ' ') then
                if (t(i:i) == q) q = ' '
                cycle
            end if
            select case (t(i:i))
            case ('"', "'"); q = t(i:i)
            case ('(', '['); d = d + 1
            case (')', ']'); d = d - 1
            case ('!'); return
            case ('=')
                if (d /= 0) cycle
                if (i > 1) then
                    if (index('=/<>', t(i - 1:i - 1)) > 0) cycle
                end if
                if (i < len(t)) then
                    if (t(i + 1:i + 1) == '=' .or. t(i + 1:i + 1) == '>') cycle
                end if
                yes = .true.
                return
            end select
        end do
    end function has_assignment

    logical function nothing_after_parens(t, from) result(yes)
        character(*), intent(in) :: t
        integer, intent(in) :: from
        integer :: i, d
        yes = .false.
        d = 0
        do i = from, len(t)
            if (t(i:i) == '(') d = d + 1
            if (t(i:i) == ')') then
                d = d - 1
                if (d == 0) then
                    yes = len_trim(t(i + 1:)) == 0
                    if (.not. yes) yes = first_char(t(i + 1:)) == '!'
                    return
                end if
            end if
        end do
    end function nothing_after_parens

    subroutine words(t, w1, w2)
        character(*), intent(in) :: t
        character(:), allocatable, intent(out) :: w1, w2
        integer :: i, j
        i = 0
        do while (i < len(t))
            if (.not. is_name_char(t(i + 1:i + 1))) exit
            i = i + 1
        end do
        w1 = t(1:i)
        j = i
        do while (j < len(t))
            if (t(j + 1:j + 1) /= ' ') exit
            j = j + 1
        end do
        i = j
        do while (i < len(t))
            if (.not. is_name_char(t(i + 1:i + 1))) exit
            i = i + 1
        end do
        w2 = t(j + 1:i)
    end subroutine words

    !> Position of word w in t (as a whole word), or 0.
    integer function word_pos(t, w) result(p)
        character(*), intent(in) :: t, w
        integer :: start, k
        start = 1
        p = 0
        do
            k = index(t(start:), w)
            if (k == 0) return
            k = k + start - 1
            if (k > 1) then
                if (is_name_char(t(k - 1:k - 1))) then
                    start = k + 1
                    cycle
                end if
            end if
            if (k + len(w) <= len(t)) then
                if (is_name_char(t(k + len(w):k + len(w)))) then
                    start = k + 1
                    cycle
                end if
            end if
            p = k
            return
        end do
    end function word_pos

    logical function ends_with_word(t, w) result(yes)
        character(*), intent(in) :: t, w
        character(:), allocatable :: s
        integer :: n
        s = t
        n = index(s, '!')
        if (n > 0) s = s(1:n - 1)
        s = trim(s)
        yes = .false.
        if (len(s) < len(w)) return
        if (s(len(s) - len(w) + 1:) /= w) return
        if (len(s) == len(w)) then
            yes = .true.
        else
            yes = .not. is_name_char(s(len(s) - len(w):len(s) - len(w)))
        end if
    end function ends_with_word

    !> The first nonblank character of s (blank if none).
    character function first_char(s) result(c)
        character(*), intent(in) :: s
        integer :: i
        c = ' '
        do i = 1, len(s)
            if (s(i:i) /= ' ') then
                c = s(i:i)
                return
            end if
        end do
    end function first_char

    logical function starts_with(t, p)
        character(*), intent(in) :: t, p
        starts_with = .false.
        if (len(t) >= len(p)) starts_with = t(1:len(p)) == p
    end function starts_with

    logical function is_letter(c)
        character(*), intent(in) :: c
        is_letter = .false.
        if (len(c) == 0) return
        is_letter = (c(1:1) >= 'a' .and. c(1:1) <= 'z') .or. (c(1:1) >= 'A' .and. c(1:1) <= 'Z')
    end function is_letter

    logical function is_digit(c)
        character, intent(in) :: c
        is_digit = c >= '0' .and. c <= '9'
    end function is_digit

    logical function is_name_char(c)
        character, intent(in) :: c
        is_name_char = is_letter(c) .or. is_digit(c) .or. c == '_'
    end function is_name_char

    logical function is_name(t)
        character(*), intent(in) :: t
        integer :: i
        is_name = len(t) > 0
        if (.not. is_name) return
        is_name = is_letter(t(1:1))
        do i = 2, len(t)
            if (.not. is_name_char(t(i:i))) is_name = .false.
        end do
    end function is_name

    ! ---------------------------------------------------------------- running
    !> The program of the buffer (with an expression to show, if given):
    !> returns its text, and the generated line of executable line first_new
    !> (or of the expression).
    function program_text(first_new, extra, skip_at, native) result(text)
        integer, intent(in) :: first_new
        character(*), intent(in) :: extra
        integer, intent(out) :: skip_at
        logical, intent(in), optional :: native
        character(:), allocatable :: text
        integer :: k, j, g, shown, base
        logical :: nat
        logical, allocatable :: mv(:)
        text = ''
        g = 0
        shown = 0
        nat = .false.
        if (present(native)) nat = native .and. sec(S_PROC)%n > 0
        if (allocated(gen_map)) deallocate (gen_map)
        allocate (gen_map(2*total_lines() + 16))
        skip_at = 0
        do k = 1, 5
            if (k == S_USE .and. nat) then
                ! The procedures (and the USE lines) as the native module
                ! repl_native, which the program uses.
                call add_line('!$sfort native', 0)
                call add_line('module repl_native', 0)
                do j = 1, sec(S_USE)%n
                    call add_line(sec(S_USE)%l(j)%s, sec(S_MOD)%n + j)
                end do
                ! (So that a procedure using a variable of the program is
                ! an error to gfortran, not a new variable: it is then
                ! interpreted.)
                if (.not. has_implicit()) call add_line('implicit none', 0)
                ! The named constants and derived types of the program
                ! (moved: the program has them through USE).
                mv = moved_spec()
                do j = 1, sec(S_SPEC)%n
                    if (mv(j)) call add_line(sec(S_SPEC)%l(j)%s, sec(S_MOD)%n + sec(S_USE)%n + j)
                end do
                call add_line('contains', 0)
                base = sec(S_MOD)%n + sec(S_USE)%n + sec(S_SPEC)%n + sec(S_EXEC)%n
                do j = 1, sec(S_PROC)%n
                    call add_line(sec(S_PROC)%l(j)%s, base + j)
                end do
                call add_line('end module repl_native', 0)
            end if
            if (k == S_USE) call add_line('program repl_session', 0)
            if (k == S_USE .and. nat) call add_line('use repl_native', 0)
            if (k == S_PROC .and. nat) exit
            if (k == S_PROC .and. sec(S_PROC)%n > 0) call add_line('contains', 0)
            do j = 1, sec(k)%n
                shown = shown + 1
                if (k == S_EXEC .and. j == first_new) skip_at = g + 1
                if (nat .and. k == S_SPEC) then
                    if (mv(j)) cycle
                end if
                call add_line(sec(k)%l(j)%s, shown)
            end do
            if (k == S_EXEC .and. len(extra) > 0) then
                skip_at = g + 1
                call add_line(extra, -1)
            end if
        end do
        call add_line('end program repl_session', 0)
    contains
        subroutine add_line(s, m)
            character(*), intent(in) :: s
            integer, intent(in) :: m
            integer, allocatable :: tmp(:)
            g = g + 1
            if (g > size(gen_map)) then
                allocate (tmp(2*size(gen_map)))
                tmp(1:size(gen_map)) = gen_map
                call move_alloc(tmp, gen_map)
            end if
            gen_map(g) = m
            text = text//s//achar(10)
        end subroutine add_line
    end function program_text

    !> The lines of the declarations that the native module takes from the
    !> program: declarations with the PARAMETER attribute, and derived type
    !> definitions (TYPE ... END TYPE). Their procedures may then be native.
    function moved_spec() result(mv)
        logical, allocatable :: mv(:)
        character(:), allocatable :: t, attrs
        integer :: j, p
        logical :: in_type
        allocate (mv(sec(S_SPEC)%n))
        mv = .false.
        in_type = .false.
        do j = 1, sec(S_SPEC)%n
            t = lower(trim(adjustl(sec(S_SPEC)%l(j)%s)))
            if (in_type) then
                mv(j) = .true.
                if (starts_with(t, 'endtype') .or. starts_with(t, 'end type')) in_type = .false.
                cycle
            end if
            if (is_type_start(t)) then
                mv(j) = .true.
                in_type = .true.
                cycle
            end if
            p = top_level_colons(t)
            if (p == 0) cycle
            attrs = t(1:p - 1)
            if (index(attrs, '=') > 0) cycle
            mv(j) = has_word(attrs, 'parameter')
        end do
        ! (An unfinished type definition stays: the buffer is not complete.)
        if (in_type) mv = .false.
    contains
        !> TYPE [, attributes] [::] name, not TYPE(name) :: entities.
        logical function is_type_start(s) result(yes)
            character(*), intent(in) :: s
            character(:), allocatable :: rest
            yes = .false.
            if (.not. starts_with(s, 'type')) return
            if (len(s) < 5) return
            if (index(' ,:', s(5:5)) == 0) return
            rest = adjustl(s(5:))
            if (starts_with(rest, 'is ') .or. starts_with(rest, 'is(')) return
            yes = .true.
        end function is_type_start

        logical function has_word(s, w) result(yes)
            character(*), intent(in) :: s, w
            integer :: k, e
            yes = .false.
            k = index(s, w)
            if (k == 0) return
            e = k + len(w)
            if (k > 1) then
                if (is_name_char(s(k - 1:k - 1))) return
            end if
            if (e <= len(s)) then
                if (is_name_char(s(e:e))) return
            end if
            yes = .true.
        end function has_word
    end function moved_spec

    !> Whether the USE section has an IMPLICIT statement.
    logical function has_implicit() result(yes)
        integer :: j
        yes = .false.
        do j = 1, sec(S_USE)%n
            if (starts_with(lower(adjustl(sec(S_USE)%l(j)%s)), 'implicit')) yes = .true.
        end do
    end function has_implicit

    integer function total_lines() result(n)
        integer :: k
        n = 0
        do k = 1, 5
            n = n + sec(k)%n
        end do
    end function total_lines

    !> A step: the buffer is compiled; if exec, the executable lines after
    !> ndone run (all of them, from a fresh state, when needs_run). n0 lines
    !> of section sct were there before the entry. True if it succeeded.
    logical function run_step(exec, n0, sct) result(ok)
        logical, intent(in) :: exec
        integer, intent(in) :: n0, sct
        integer :: skip, first, rc
        logical :: fresh
        character(:), allocatable :: text
        fresh = needs_run
        if (fresh .and. exec) then
            if (.not. timing) write (output_unit, '(a)') '(running the edited buffer from the start)'
            first = 1
        else if (exec) then
            first = ndone + 1
        else
            first = huge(1)
        end if
        text = program_text(first, '', skip, native_ready())
        if (.not. exec .or. (fresh .and. .not. exec)) skip = huge(1)/2
        if (fresh .and. exec) skip = 0
        call write_file(src_file, text)
        call delete_file(st_new)
        if (quiet) then
            call run_child('quiet', skip, fresh, rc)
        else
            call run_child('run', skip, fresh, rc)
        end if
        ok = exists(st_new)
        call report_errors(sct, n0)
        if (ok) then
            call adopt_state()
            if (exec) ndone = sec(S_EXEC)%n
            if (fresh .and. exec) needs_run = .false.
            call took()
        end if
    end function run_step

    !> The times of a timed step, read from the child's file (and shown for
    !> a single step).
    subroutine took()
        integer :: u, ios
        if (.not. timing) return
        last_compile = -1
        last_run = -1
        open (newunit=u, file=time_file, status='old', action='read', iostat=ios)
        if (ios /= 0) return
        read (u, *, iostat=ios) last_compile, last_run
        close (u)
        if (ios /= 0) last_run = -1
        if (report_each .and. last_run >= 0) write (output_unit, '(a)') 'compile '//secs(last_compile)// &
            ', run '//secs(last_run)
    end subroutine took

    !> Seconds, to a microsecond.
    function secs(t) result(s)
        real(dp), intent(in) :: t
        character(:), allocatable :: s
        character(32) :: buf
        write (buf, '(f0.6)') t
        s = trim(buf)
        if (s(1:1) == '.') s = '0'//s
        s = s//' s'
    end function secs

    subroutine query(expr)
        character(*), intent(in) :: expr
        integer :: skip, rc
        character(:), allocatable :: text
        if (needs_run) then
            write (error_unit, '(a)') 'the buffer was edited: run it with "." before showing values'
            return
        end if
        text = program_text(sec(S_EXEC)%n + 1, 'print *, '//expr, skip, native_ready())
        call write_file(src_file, text)
        call delete_file(time_file)
        call run_child('query', skip, .false., rc)
        call report_errors(0, 0)
        if (exists(time_file)) call took()
    end subroutine query

    !> Runs the child sfort on the program file.
    subroutine run_child(mode, skip, fresh, rc, names)
        character(*), intent(in) :: mode
        integer, intent(in) :: skip
        logical, intent(in) :: fresh
        integer, intent(out) :: rc
        character(*), intent(in), optional :: names
        character(:), allocatable :: cmd, sin, sout
        character(16) :: buf
        sin = '-'
        if (have_state .and. .not. fresh) sin = st_cur
        sout = '-'
        if (mode == 'run' .or. mode == 'quiet') sout = st_new
        if (mode == 'type') sout = probe_file
        write (buf, '(i0)') skip
        cmd = quoted(exe)
        if (implicit_mode) cmd = cmd//' --implicit-typing'
        cmd = cmd//child_opts
        cmd = cmd//' --repl-step '//quoted(src_file)//' '//quoted(sin)//' '//quoted(sout)//' '//trim(buf)//' '//mode
        if (present(names)) cmd = cmd//' '//names
        if (timing .and. .not. present(names)) then
            call delete_file(time_file)
            cmd = cmd//' '//quoted(time_file)
        end if
        cmd = cmd//' 2>'//quoted(err_file)
        if (on_windows()) cmd = '"'//cmd//'"'
        flush (output_unit)
        call execute_command_line(cmd, exitstat=rc)
    end subroutine run_child

    !> The child's messages, with their lines given as lines of the buffer
    !> (none for the entry being added: sct, from line n0 + 1 of it).
    subroutine report_errors(sct, n0)
        integer, intent(in) :: sct, n0
        integer :: u, ios, p1, p2, gl, ln, first_new
        character(:), allocatable :: line, rest
        logical :: eof
        integer :: k
        open (newunit=u, file=err_file, status='old', action='read', iostat=ios)
        if (ios /= 0) return
        ! The display number of the first new line.
        first_new = 0
        if (sct > 0) then
            first_new = n0 + 1
            do k = 1, sct - 1
                first_new = first_new + sec(k)%n
            end do
        end if
        do
            call read_unit_line(u, line, eof)
            if (eof) exit
            if (starts_with(line, 'repl:')) then
                rest = line(6:)
                p1 = index(rest, ':')
                if (p1 > 0) then
                    read (rest(1:p1 - 1), *, iostat=ios) gl
                    p2 = index(rest(p1 + 1:), ':')
                    if (ios == 0 .and. p2 > 0) then
                        rest = adjustl(rest(p1 + p2 + 1:))
                        ln = 0
                        if (gl >= 1 .and. gl <= size(gen_map)) ln = gen_map(gl)
                        if (ln <= 0 .or. (first_new > 0 .and. ln >= first_new .and. ln - first_new < nnew)) then
                            write (error_unit, '(a)') rest
                        else
                            write (error_unit, '(a)') 'line '//int_str(int(ln, kind=i8))//': '//rest
                        end if
                        cycle
                    end if
                end if
            end if
            write (error_unit, '(a)') line
        end do
        close (u)
        flush (error_unit)
    end subroutine report_errors

    subroutine read_unit_line(u, line, eof)
        integer, intent(in) :: u
        character(:), allocatable, intent(out) :: line
        logical, intent(out) :: eof
        character(256) :: buf
        integer :: ios, sz
        line = ''
        eof = .false.
        do
            read (u, '(a)', advance='no', size=sz, iostat=ios) buf
            line = line//buf(1:sz)
            if (is_iostat_eor(ios)) exit
            if (ios /= 0) then
                eof = len(line) == 0
                exit
            end if
        end do
    end subroutine read_unit_line

    subroutine adopt_state()
        integer :: st
        call delete_file(st_cur)
        call rename(st_new, st_cur, st)
        have_state = st == 0
    end subroutine adopt_state

    ! ---------------------------------------------------------------- commands
    !> Runs a dot command; false to leave the REPL.
    logical function command(line) result(more)
        character(*), intent(in) :: line
        character(:), allocatable :: cmd, arg
        integer :: p
        more = .true.
        p = index(line, ' ')
        arg = trim(adjustl(line))
        if (index(arg, '?') == 1) then
            cmd = '.module'
            arg = trim(adjustl(arg(2:)))
        else if (p == 0) then
            cmd = lower(line)
            arg = ''
        else
            cmd = lower(line(1:p - 1))
            arg = trim(adjustl(line(p + 1:)))
        end if
        select case (cmd)
        case ('.', '.run')
            call run_all()
        case ('.help')
            call help()
        case ('.list')
            call list(arg == '-n')
        case ('.clear')
            do p = 1, 5
                sec(p)%n = 0
            end do
            ndone = 0
            needs_run = .false.
            call delete_file(st_cur)
            have_state = .false.
        case ('.del')
            call delete_lines(arg)
        case ('.ins')
            call insert_line(arg, .false.)
        case ('.rep')
            call insert_line(arg, .true.)
        case ('.save')
            call save(arg)
        case ('.load')
            call load(arg)
        case ('.time')
            call time_command(arg)
        case ('.compile')
            call compile_command(arg)
        case ('.vars', '.info')
            call show('vars', arg)
        case ('.module')
            call show_module(arg)
        case ('.shapes')
            call show('shapes', arg)
        case ('.sizes')
            call show('sizes', arg)
        case ('.quit', '.q')
            if (total_lines() > 0) call save('')
            more = .false.
        case ('.quit!', '.q!')
            more = .false.
        case default
            write (error_unit, '(a)') 'unknown command "'//cmd//'"; .help lists the commands'
        end select
    end function command

    subroutine help()
        write (output_unit, '(a)') 'Enter Fortran declarations, statements, constructs (over several lines),'
        write (output_unit, '(a)') 'procedures and modules. A statement runs when entered; an expression on its'
        write (output_unit, '(a)') 'own line shows its value. "let x = value" declares x with the type, kind and'
        write (output_unit, '(a)') 'rank of the value and assigns it; "const n = value" declares a named constant;'
        write (output_unit, '(a)') '"reconst n = value" replaces one. a @ b is matmul(a, b), or dot_product(a, b)'
        write (output_unit, '(a)') 'for two vectors. Commands:'
        write (output_unit, '(a)') '  . or .run       run the whole buffer from the start'
        write (output_unit, '(a)') '  .list [-n]      show the buffer (-n: the whole program, without numbers)'
        write (output_unit, '(a)') '  .del n[:m]      delete lines (also :m and n:)'
        write (output_unit, '(a)') '  .ins n text     insert a line before line n'
        write (output_unit, '(a)') '  .rep n text     replace line n'
        write (output_unit, '(a)') '  .time [n]       run the buffer from the start (n times) and show the times'
        write (output_unit, '(a)') '  .time stmt      run a statement (or show an expression) and show the times'
        write (output_unit, '(a)') '  .compile [on|off|wait]  build the program in the background, for .run and .time,'
        write (output_unit, '(a)') '                  and its procedures as native code, for every line'
        write (output_unit, '(a)') '  .vars [names]   show variables (.shapes, .sizes for arrays)'
        write (output_unit, '(a)') '  .module name    (or ?name) show what USE name makes accessible: types, constants,'
        write (output_unit, '(a)') '                  variables (with their values), interfaces and procedures'
        write (output_unit, '(a)') '  .save [file]    save the program (default: an unused main*.f90)'
        write (output_unit, '(a)') '  .load file      load a program or a list of lines'
        write (output_unit, '(a)') '  .clear          empty the buffer and forget the values'
        write (output_unit, '(a)') '  .quit           save to an unused main*.f90 and leave; .quit! leaves'
    end subroutine help

    !> .time: the whole buffer from the start (n times: output shown for the
    !> first run only), or one statement or expression.
    subroutine time_command(arg)
        character(*), intent(in) :: arg
        integer :: n, ios, k, d
        real(dp), allocatable :: t(:)
        real(dp) :: tc
        logical :: ok
        n = 1
        ios = 0
        if (len_trim(arg) > 0) read (arg, *, iostat=ios) n
        if (len_trim(arg) > 0 .and. (ios /= 0 .or. verify(trim(arg), '0123456789') /= 0)) then
            ! A statement or an expression.
            d = 0
            nlabels = 0
            call block_delta(arg, d)
            if (d /= 0 .or. classify(arg) /= S_EXEC) then
                write (error_unit, '(a)') '.time takes a count, or one executable statement or expression'
                return
            end if
            timing = .true.
            call entry_done([line_t(arg)], S_EXEC)
            timing = .false.
            return
        end if
        if (n < 1) then
            write (error_unit, '(a)') 'usage: .time [n], or .time statement'
            return
        end if
        allocate (t(n))
        timing = .true.
        report_each = n == 1
        tc = 0
        do k = 1, n
            quiet = k > 1
            needs_run = .true.
            ok = run_step(.true., sec(S_EXEC)%n, 0)
            if (.not. ok .or. last_run < 0) exit
            t(k) = last_run
            tc = tc + last_compile
        end do
        timing = .false.
        quiet = .false.
        report_each = .true.
        if (.not. ok .or. last_run < 0) then
            needs_run = .true.
            return
        end if
        if (n > 1) write (output_unit, '(a)') 'run over '//int_str(int(n, kind=i8))//' runs: mean '//secs(sum(t)/n)// &
            ', min '//secs(minval(t))//', max '//secs(maxval(t))//' (compile '//secs(tc/n)//')'
        ! The compiled program, with its output discarded: wall-clock times,
        ! process start included.
        if (bg_ready()) then
            do k = 1, n
                call run_compiled(.true., t(k))
            end do
            if (n == 1) then
                write (output_unit, '(a)') 'compiled run '//secs(t(1))//' (wall clock, process start included)'
            else
                write (output_unit, '(a)') 'compiled, over '//int_str(int(n, kind=i8))//' runs: mean '//secs(sum(t)/n)// &
                    ', min '//secs(minval(t))//' (wall clock, process start included)'
            end if
        end if
    end subroutine time_command

    subroutine run_all()
        logical :: ok
        ! (The compiled program, when the values kept are those the buffer
        ! leaves: running it from the start ends where the session is.)
        if (bg_ready()) then
            call run_compiled(.false.)
            return
        end if
        needs_run = .true.
        ok = run_step(.true., sec(S_EXEC)%n, 0)
        if (.not. ok) needs_run = .true.
    end subroutine run_all

    ! ------------------------------------------------------- background builds
    !> The program of the buffer, and its hash.
    subroutine bg_program(text, h)
        character(:), allocatable, intent(out) :: text, h
        integer :: skip
        text = program_text(huge(1), '', skip)
        h = hash_hex(text)
    end subroutine bg_program

    function bg_file(h, ext) result(f)
        character(*), intent(in) :: h, ext
        character(:), allocatable :: f
        f = src_file(1:len(src_file) - 4)//'_bg_'//h//ext
    end function bg_file

    !> Starts a build of the buffer's program, unless it is built (or failed)
    !> already, or another build is running (the next prompt or .run starts
    !> it then).
    subroutine bg_kick()
        character(:), allocatable :: text, h, flags
        if (.not. bg_on) return
        if (total_lines() == 0) return
        call native_kick()
        if (len(bg_busy) > 0) then
            if (.not. exists(bg_file(bg_busy, '.ok')) .and. .not. exists(bg_file(bg_busy, '.fail'))) return
            bg_busy = ''
        end if
        call bg_program(text, h)
        if (exists(bg_file(h, '.ok')) .or. exists(bg_file(h, '.fail'))) return
        call write_file(bg_file(h, '.f90'), text)
        flags = child_opts//' --compile'
        if (implicit_mode) flags = ' --implicit-typing'//flags
        call start_script(h, quoted(exe)//flags//' '//quoted(bg_file(h, '.f90'))//' -o '//quoted(bg_file(h, '.exe')))
        bg_busy = h
    end subroutine bg_kick

    !> The key of the native module of the buffer: the hash of its modules,
    !> USE lines, the declarations it takes (see moved_spec) and procedures.
    function native_key() result(h)
        character(:), allocatable :: h, t
        integer :: k, j
        logical, allocatable :: mv(:)
        t = ''
        mv = moved_spec()
        do k = 1, 5
            if (k /= S_MOD .and. k /= S_USE .and. k /= S_PROC .and. k /= S_SPEC) cycle
            do j = 1, sec(k)%n
                if (k == S_SPEC) then
                    if (.not. mv(j)) cycle
                end if
                t = t//sec(k)%l(j)%s//achar(10)
            end do
            t = t//'---'//achar(10)
        end do
        h = 'n'//hash_hex(t)
    end function native_key

    !> Whether the steps can use the procedures as a native module.
    logical function native_ready()
        native_ready = .false.
        if (.not. bg_on .or. sec(S_PROC)%n == 0 .or. implicit_mode) return
        native_ready = exists(bg_file(native_key(), '.ok'))
    end function native_ready

    !> Starts the probe of the native module of the buffer, if it has
    !> procedures and none has been tried with them (one probe at a time).
    subroutine native_kick()
        character(:), allocatable :: text, h, flags
        integer :: skip
        ! (With implicit typing, a variable of the program used in a
        ! procedure cannot be told from a new one: no native procedures.)
        if (sec(S_PROC)%n == 0 .or. implicit_mode) return
        if (len(bg_nbusy) > 0) then
            if (.not. exists(bg_file(bg_nbusy, '.ok')) .and. .not. exists(bg_file(bg_nbusy, '.fail'))) return
            bg_nbusy = ''
        end if
        h = native_key()
        if (exists(bg_file(h, '.ok')) .or. exists(bg_file(h, '.fail'))) return
        text = program_text(huge(1), '', skip, .true.)
        call write_file(bg_file(h, '.f90'), text)
        flags = ' --native-probe'
        if (implicit_mode) flags = ' --implicit-typing'//flags
        call start_script(h, quoted(exe)//flags//' '//quoted(bg_file(h, '.f90')))
        bg_nbusy = h
    end subroutine native_kick

    !> Runs command in the background: its output to the build's log, then the
    !> marker .ok or .fail; its standard input is not the REPL's, which it
    !> would read from.
    subroutine start_script(h, command)
        character(*), intent(in) :: h, command
        character(:), allocatable :: script, cmd
        integer :: rc
        if (on_windows()) then
            script = bg_file(h, '.bat')
            call write_file(script, '@echo off'//achar(13)//achar(10)// &
                command//' < nul > '//quoted(bg_file(h, '.log'))//' 2>&1'//achar(13)//achar(10)// &
                'if errorlevel 1 (type nul > '//quoted(bg_file(h, '.fail'))//') else (type nul > '// &
                quoted(bg_file(h, '.ok'))//')'//achar(13)//achar(10))
            cmd = '"start "" /b '//quoted(script)//' < nul > nul 2>&1"'
        else
            script = bg_file(h, '.sh')
            call write_file(script, command//' < /dev/null > '//quoted(bg_file(h, '.log'))//' 2>&1 && : > '// &
                quoted(bg_file(h, '.ok'))//' || : > '//quoted(bg_file(h, '.fail'))//achar(10))
            cmd = 'sh '//quoted(script)//' < /dev/null > /dev/null 2>&1 &'
        end if
        call execute_command_line(cmd, exitstat=rc)
    end subroutine start_script

    !> The options of the native libraries, the same for the probes and the
    !> steps, since they are part of the libraries' names in the cache: with
    !> bounds checking, unless SFORT_NATIVE_FLAGS is set.
    subroutine bg_environment()
        character(256) :: buf
        integer :: n, st
        ! (The compiled program: with bounds checking too.)
        call get_environment_variable('SFORT_FC_FLAGS', buf, n, st)
        if (st /= 0 .or. n == 0) call c_setenv('SFORT_FC_FLAGS'//c_null_char, '-O2 -ffp-contract=off -fcheck=bounds'//c_null_char)
        call get_environment_variable('SFORT_NATIVE_FLAGS', buf, n, st)
        if (st == 0 .and. n > 0) return
        if (on_windows()) then
            call c_setenv('SFORT_NATIVE_FLAGS'//c_null_char, '-O2 -ffp-contract=off -fcheck=bounds'//c_null_char)
        else
            call c_setenv('SFORT_NATIVE_FLAGS'//c_null_char, '-O2 -ffp-contract=off -fPIC -fcheck=bounds'//c_null_char)
        end if
    end subroutine bg_environment

    !> Whether .run can run the compiled program: background builds are on,
    !> the values kept are those of the buffer, and its build succeeds
    !> (waited for, if it is running).
    logical function bg_ready() result(ok)
        character(:), allocatable :: text, h
        integer :: k
        ok = .false.
        if (.not. bg_on .or. needs_run .or. total_lines() == 0) return
        call bg_kick()
        call bg_program(text, h)
        ! (Up to 5 minutes; .compile tells how a build went.)
        do k = 1, 6000
            if (exists(bg_file(h, '.ok')) .or. exists(bg_file(h, '.fail'))) exit
            call sleep_ms(50_c_int)
            ! (A build of an older buffer may finish first.)
            if (len(bg_busy) > 0 .and. bg_busy /= h) call bg_kick()
        end do
        ok = exists(bg_file(h, '.ok')) .and. exists(bg_file(h, '.exe'))
    end function bg_ready

    !> Runs the compiled program (with its output discarded if quiet), and
    !> returns the wall-clock time, process start included.
    subroutine run_compiled(quiet_run, t)
        logical, intent(in) :: quiet_run
        real(dp), intent(out), optional :: t
        character(:), allocatable :: text, h, cmd
        integer(i8) :: c0, c1, rate
        integer :: rc
        call bg_program(text, h)
        cmd = quoted(bg_file(h, '.exe'))
        if (quiet_run) then
            if (on_windows()) then
                cmd = cmd//' > nul'
            else
                cmd = cmd//' > /dev/null'
            end if
        end if
        if (on_windows()) cmd = '"'//cmd//'"'
        flush (output_unit)
        call system_clock(c0, rate)
        call execute_command_line(cmd, exitstat=rc)
        call system_clock(c1)
        if (present(t)) t = real(c1 - c0, kind=dp)/real(rate, kind=dp)
    end subroutine run_compiled

    !> .compile on / off, or the state of the build of the buffer.
    subroutine compile_command(arg)
        character(*), intent(in) :: arg
        character(:), allocatable :: text, h, line
        integer :: u, ios, k
        logical :: eof
        select case (lower(arg))
        case ('on')
            bg_on = .true.
            call bg_environment()
            call bg_kick()
        case ('off')
            bg_on = .false.
        case ('wait')
            ! (For scripts: the builds of the buffer, done.)
            if (.not. bg_on) return
            call bg_kick()
            do k = 1, 6000
                call bg_kick()
                if (built(bg_program_key()) .and. (sec(S_PROC)%n == 0 .or. built(native_key()))) exit
                call sleep_ms(50_c_int)
            end do
        case ('')
            if (.not. bg_on) then
                write (output_unit, '(a)') 'background compilation is off (.compile on starts it)'
                return
            end if
            call bg_program(text, h)
            if (total_lines() == 0) then
                write (output_unit, '(a)') 'background compilation is on; the buffer is empty'
            else if (exists(bg_file(h, '.ok'))) then
                if (needs_run) then
                    write (output_unit, '(a)') 'the compiled program is ready: .run runs it once the edited '// &
                        'buffer has run with "."'
                else
                    write (output_unit, '(a)') 'the compiled program is ready: .run runs it'
                end if
            else if (exists(bg_file(h, '.fail'))) then
                write (output_unit, '(a)') 'the program could not be compiled, so .run interprets it:'
                open (newunit=u, file=bg_file(h, '.log'), status='old', action='read', iostat=ios)
                if (ios == 0) then
                    do
                        call read_unit_line(u, line, eof)
                        if (eof) exit
                        ! (sfort's errors, and gfortran's.)
                        if (index(line, 'error:') == 0 .and. index(line, 'Error:') == 0) cycle
                        write (output_unit, '(a)') '  '//without_place(line)
                    end do
                    close (u)
                end if
            else
                write (output_unit, '(a)') 'the program is being compiled'
            end if
            if (sec(S_PROC)%n > 0) then
                h = native_key()
                if (exists(bg_file(h, '.ok'))) then
                    write (output_unit, '(a)') 'the procedures run compiled (as a native module)'
                else if (exists(bg_file(h, '.fail'))) then
                    write (output_unit, '(a)') 'the procedures are interpreted:'
                    open (newunit=u, file=bg_file(h, '.log'), status='old', action='read', iostat=ios)
                    if (ios == 0) then
                        do
                            call read_unit_line(u, line, eof)
                            if (eof) exit
                            ! (sfort's errors, and gfortran's.)
                            if (index(line, 'error:') == 0 .and. index(line, 'Error:') == 0) cycle
                            write (output_unit, '(a)') '  '//without_place(line)
                        end do
                        close (u)
                    end if
                else
                    write (output_unit, '(a)') 'the procedures are being compiled'
                end if
            end if
        case default
            write (error_unit, '(a)') 'usage: .compile [on | off | wait]'
        end select
    contains
        logical function built(key)
            character(*), intent(in) :: key
            built = exists(bg_file(key, '.ok')) .or. exists(bg_file(key, '.fail'))
        end function built

        function bg_program_key() result(key)
            character(:), allocatable :: key, t
            call bg_program(t, key)
        end function bg_program_key
    end subroutine compile_command

    !> A message of a build without its file, line and column (those of a
    !> temporary file).
    function without_place(line) result(r)
        character(*), intent(in) :: line
        character(:), allocatable :: r
        integer :: k
        r = line
        if (index(line, 'error: compiling native module') > 0) then
            r = 'error: gfortran cannot compile them as a module:'
            return
        end if
        k = index(line, ': error: ')
        if (k > 0) r = line(k + 2:)
    end function without_place

    !> The files of the background builds.
    subroutine bg_cleanup()
        character(:), allocatable :: cmd
        integer :: rc, k
        ! (A build still running: up to 10 s for it to end, so that its files
        ! go too.)
        do k = 1, 200
            if (finished(bg_busy) .and. finished(bg_nbusy)) exit
            call sleep_ms(50_c_int)
        end do
        if (on_windows()) then
            cmd = '"del /q "'//src_file(1:len(src_file) - 4)//'_bg_*" > nul 2>&1"'
        else
            cmd = 'rm -f "'//src_file(1:len(src_file) - 4)//'_bg_"* 2> /dev/null'
        end if
        call execute_command_line(cmd, exitstat=rc)
    contains
        logical function finished(h)
            character(*), intent(in) :: h
            finished = .true.
            if (len(h) > 0) finished = exists(bg_file(h, '.ok')) .or. exists(bg_file(h, '.fail'))
        end function finished
    end subroutine bg_cleanup

    subroutine list(plain)
        logical, intent(in) :: plain
        integer :: k, j, shown, skip
        character(:), allocatable :: text
        if (plain) then
            text = program_text(huge(1), '', skip)
            write (output_unit, '(a)', advance='no') text
            return
        end if
        shown = 0
        do k = 1, 5
            do j = 1, sec(k)%n
                shown = shown + 1
                write (output_unit, '(i4,a)') shown, '  '//sec(k)%l(j)%s
            end do
        end do
    end subroutine list

    !> Display line number n: its section and index.
    subroutine locate_line(n, sct, j)
        integer, intent(in) :: n
        integer, intent(out) :: sct, j
        integer :: k, m
        m = n
        do k = 1, 5
            if (m <= sec(k)%n) then
                sct = k
                j = m
                return
            end if
            m = m - sec(k)%n
        end do
        sct = 0
        j = 0
    end subroutine locate_line

    subroutine delete_lines(arg)
        character(*), intent(in) :: arg
        integer :: a, b, p, ios, n, sct, j, k
        n = total_lines()
        p = index(arg, ':')
        a = 1
        b = n
        ios = 0
        if (p == 0) then
            read (arg, *, iostat=ios) a
            b = a
        else
            if (p > 1) read (arg(1:p - 1), *, iostat=ios) a
            if (ios == 0 .and. len_trim(arg(p + 1:)) > 0) read (arg(p + 1:), *, iostat=ios) b
        end if
        if (ios /= 0 .or. len_trim(arg) == 0 .or. a < 1 .or. b > n .or. a > b) then
            write (error_unit, '(a)') 'usage: .del n, .del n:m, .del :m or .del n: (lines 1 to '// &
                int_str(int(n, kind=i8))//')'
            return
        end if
        do k = b, a, -1
            call locate_line(k, sct, j)
            sec(sct)%l(j:sec(sct)%n - 1) = sec(sct)%l(j + 1:sec(sct)%n)
            sec(sct)%n = sec(sct)%n - 1
        end do
        call edited()
    end subroutine delete_lines

    !> The REPL's .ins n text (insert text before line n of the session) or
    !> .rep n text (replace line n).
    subroutine insert_line(arg, replace)
        character(*), intent(in) :: arg
        logical, intent(in) :: replace
        integer :: p, n, ios, sct, j, k
        character(:), allocatable :: text
        p = index(arg, ' ')
        ios = 1
        if (p > 1) read (arg(1:p - 1), *, iostat=ios) n
        if (ios /= 0) then
            write (error_unit, '(a)') 'usage: '//merge('.rep n text', '.ins n text', replace)
            return
        end if
        text = trim(adjustl(arg(p + 1:)))
        if (replace) then
            call locate_line(n, sct, j)
            if (sct == 0) then
                write (error_unit, '(a)') 'there is no line '//int_str(int(n, kind=i8))
                return
            end if
            sec(sct)%l(j)%s = text
        else
            if (n == total_lines() + 1) then
                call append(classify(text), text)
                call edited()
                return
            end if
            call locate_line(n, sct, j)
            if (sct == 0) then
                write (error_unit, '(a)') 'there is no line '//int_str(int(n, kind=i8))
                return
            end if
            call append(sct, '')
            do k = sec(sct)%n, j + 1, -1
                sec(sct)%l(k)%s = sec(sct)%l(k - 1)%s
            end do
            sec(sct)%l(j)%s = text
        end if
        call edited()
    end subroutine insert_line

    subroutine edited()
        needs_run = .true.
        ndone = 0
        write (output_unit, '(a)') '(the buffer was edited; "." runs it from the start)'
    end subroutine edited

    !> .save [file]: the program, to an unused main*.f90 by default; an
    !> existing file is not replaced.
    subroutine save(arg)
        character(*), intent(in) :: arg
        character(:), allocatable :: name, text
        integer :: k, skip
        if (len_trim(arg) > 0) then
            name = trim(arg)
            if (exists(name)) then
                write (error_unit, '(a)') '"'//name//'" exists; choose another name'
                return
            end if
        else
            name = 'main.f90'
            k = 0
            do while (exists(name))
                k = k + 1
                name = 'main'//int_str(int(k, kind=i8))//'.f90'
            end do
        end if
        text = program_text(huge(1), '', skip)
        call write_file(name, text)
        write (output_unit, '(a)') 'saved '//name
    end subroutine save

    !> .load file: a program (its parts go to their sections) or a list of
    !> REPL lines; it is run with ".".
    subroutine load(arg)
        character(*), intent(in) :: arg
        integer :: u, ios, sct, d, k
        character(:), allocatable :: line, t, w1, w2
        logical :: eof, in_program, in_contains
        if (len_trim(arg) == 0) then
            write (error_unit, '(a)') 'usage: .load file'
            return
        end if
        open (newunit=u, file=trim(arg), status='old', action='read', iostat=ios)
        if (ios /= 0) then
            write (error_unit, '(a)') 'cannot open "'//trim(arg)//'"'
            return
        end if
        do k = 1, 5
            sec(k)%n = 0
        end do
        in_program = .false.
        in_contains = .false.
        d = 0
        nlabels = 0
        sct = 0
        do
            call read_unit_line(u, line, eof)
            if (eof) exit
            t = lower(trim(adjustl(line)))
            if (len(t) == 0) cycle
            call words(t, w1, w2)
            if (d == 0) then
                if (w1 == 'program') then
                    in_program = .true.
                    cycle
                end if
                if (in_program .and. (w1 == 'contains')) then
                    in_contains = .true.
                    cycle
                end if
                if (in_program .and. (w1 == 'endprogram' .or. (w1 == 'end' .and. (w2 == 'program' .or. &
                                                                                  len(w2) == 0)))) then
                    in_program = .false.
                    cycle
                end if
                if (w1 == 'implicit' .and. w2 == 'none') cycle
                if (in_contains) then
                    sct = S_PROC
                else
                    sct = classify(line)
                end if
            end if
            call block_delta(line, d)
            call append(sct, line)
            if (d < 0) d = 0
        end do
        close (u)
        call edited()
    end subroutine load

    subroutine show(mode, names)
        character(*), intent(in) :: mode, names
        integer :: rc, skip
        character(:), allocatable :: text
        if (needs_run) then
            write (error_unit, '(a)') 'the buffer was edited: run it with "." first'
            return
        end if
        if (.not. have_state) return
        ! (The program the values were kept by.)
        text = program_text(huge(1), '', skip, native_ready())
        call write_file(src_file, text)
        call run_child(mode, huge(1)/2, .false., rc, lower(names))
        call report_errors(0, 0)
    end subroutine show

    !> .module m: what USE m makes accessible, with the values of its named
    !> constants and variables (their initial values when the buffer has not
    !> run since it was edited).
    subroutine show_module(name)
        character(*), intent(in) :: name
        integer :: rc, skip
        character(:), allocatable :: text
        if (len_trim(name) == 0 .or. index(trim(name), ' ') > 0) then
            write (error_unit, '(a)') 'usage: .module name'
            return
        end if
        text = program_text(huge(1), '', skip, native_ready())
        call write_file(src_file, text)
        call run_child('module', huge(1)/2, needs_run .or. .not. have_state, rc, lower(trim(name)))
        call report_errors(0, 0)
    end subroutine show_module

    ! ---------------------------------------------------------------- files
    subroutine session_files()
        character(:), allocatable :: dir
        character(1024) :: buf
        integer :: n, st, vals(8)
        integer(i8) :: clock
        call get_command_argument(0, buf, n)
        exe = trim(buf)
        call get_environment_variable('TEMP', buf, n, st)
        if (st /= 0 .or. n == 0) call get_environment_variable('TMPDIR', buf, n, st)
        if (st /= 0 .or. n == 0) then
            dir = '.'
        else
            dir = trim(buf)
        end if
        call date_and_time(values=vals)
        call system_clock(clock)
        dir = dir//sep()//'sfort_repl_'//int_str(int(vals(5)*3600 + vals(6)*60 + vals(7), kind=i8))//'_'// &
              int_str(mod(clock, 1000000_i8))
        st_cur = dir//'_state.bin'
        st_new = dir//'_next.bin'
        src_file = dir//'.f90'
        err_file = dir//'_err.txt'
        time_file = dir//'_time.txt'
        probe_file = dir//'_type.txt'
    end subroutine session_files

    subroutine cleanup()
        call bg_cleanup()
        call delete_file(st_cur)
        call delete_file(st_new)
        call delete_file(src_file)
        call delete_file(err_file)
        call delete_file(time_file)
    end subroutine cleanup

    function sep() result(c)
        character :: c
        c = '/'
        if (on_windows()) c = '\'
    end function sep

    logical function on_windows()
        character(32) :: buf
        integer :: n, st
        call get_environment_variable('OS', buf, n, st)
        on_windows = st == 0 .and. buf(1:min(n, 32)) == 'Windows_NT'
    end function on_windows

    function quoted(s) result(q)
        character(*), intent(in) :: s
        character(:), allocatable :: q
        q = '"'//s//'"'
    end function quoted

    logical function exists(name)
        character(*), intent(in) :: name
        inquire (file=name, exist=exists)
    end function exists

    subroutine delete_file(name)
        character(*), intent(in) :: name
        integer :: u, ios
        if (.not. exists(name)) return
        open (newunit=u, file=name, status='old', iostat=ios)
        if (ios == 0) close (u, status='delete')
    end subroutine delete_file

    subroutine write_file(name, text)
        character(*), intent(in) :: name, text
        integer :: u
        open (newunit=u, file=name, status='replace', action='write', access='stream', form='unformatted')
        write (u) text
        close (u)
    end subroutine write_file

end module sf_repl
