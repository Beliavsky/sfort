! SPDX-License-Identifier: MIT
! The interactive REPL, started by sfort without a source file.
!
! The session is a buffer of Fortran source in five sections: modules, USE
! and IMPLICIT statements, declarations, executable statements and contained
! procedures, which make up "program repl_session". Each step (a statement,
! a completed construct, a declaration, a procedure, a module, or a bare
! expression to show) runs in a child sfort process, which compiles the whole
! buffer, so that an error rejects the entry and leaves the session as it
! was. The child restores the values kept from the earlier steps, runs only
! the new statements (the earlier ones are compiled but jumped over), and
! saves the values again; so earlier output is not repeated.
module sf_repl
    use, intrinsic :: iso_fortran_env, only: input_unit, output_unit, error_unit
    use sf_base
    implicit none
    private
    public :: repl_main

    type :: line_t
        character(:), allocatable :: s
    end type line_t

    ! Sections of the buffer.
    integer, parameter :: S_MOD = 1, S_USE = 2, S_SPEC = 3, S_EXEC = 4, S_PROC = 5
    type :: section_t
        type(line_t), allocatable :: l(:)
        integer :: n = 0
    end type section_t
    type(section_t) :: sec(5)

    ! Executable lines already run; whether the buffer must run again from
    ! the start (after an edit or a load).
    integer :: ndone = 0
    logical :: needs_run = .false.
    ! Files of the session: the state kept, the next state, the program for
    ! the child, its error output.
    character(:), allocatable :: st_cur, st_new, src_file, err_file, exe, prompt
    logical :: have_state = .false., implicit_mode = .false.

    ! A construct being entered over several lines.
    type(line_t), allocatable :: pend(:)
    integer :: npend = 0, depth = 0, pend_sect = 0
    integer :: labels(64), nlabels = 0

    ! The generated program: for each of its lines, the buffer line shown by
    ! .list (0 for the wrapper), and the first line of the new entry.
    integer, allocatable :: gen_map(:)

contains

    subroutine repl_main(implicit_typing, nologo, prompt_text)
        logical, intent(in) :: implicit_typing, nologo
        character(*), intent(in) :: prompt_text
        character(:), allocatable :: line
        logical :: eof
        integer :: k
        implicit_mode = implicit_typing
        prompt = prompt_text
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
                call show_prompt(prompt)
            end if
            call read_line(line, eof)
            if (eof) then
                if (npend > 0) write (error_unit, '(a)') 'error: input ended inside an unfinished construct'
                exit
            end if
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
        if (t(1:1) /= '.') return
        if (len(t) == 1) then
            yes = .true.
        else
            yes = is_letter(t(2:2))
        end if
    end function is_command

    ! A new entry, or the first line of a construct.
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

    ! A complete entry (one or more lines) for section sct.
    subroutine entry_done(lines, sct)
        type(line_t), intent(in) :: lines(:)
        integer, intent(in) :: sct
        integer :: k, n0
        if (sct == S_EXEC .and. size(lines) == 1) then
            if (is_query(lines(1)%s)) then
                call query(trim(adjustl(lines(1)%s)))
                return
            end if
        end if
        n0 = sec(sct)%n
        do k = 1, size(lines)
            call append(sct, lines(k)%s)
        end do
        if (.not. run_step(sct == S_EXEC, n0, sct)) then
            ! Rejected: the session is as it was.
            sec(sct)%n = n0
        end if
    end subroutine entry_done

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
    ! The section for the first line of an entry.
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
              'namelist', 'common', 'equivalence', 'type')
            ! Not an assignment to a variable of that name.
            rest = adjustl(t(len(w1) + 1:))
            if (len(rest) > 0) then
                if (rest(1:1) == '=' .and. .not. starts_with(rest, '==')) return
            end if
            if (w1 == 'type' .and. w2 == 'is') return
            yes = .true.
        end select
    end function is_spec_start

    ! FUNCTION or SUBROUTINE after prefixes and a type, as in
    ! "pure real(8) function f(x)".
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

    ! Change of construct depth made by a line (and labeled DO loops ended
    ! by their labels).
    subroutine block_delta(line, d)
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
              'endprogram', 'endenum')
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
    end subroutine block_delta

    ! Whether a single executable line is an expression to show, rather than
    ! a statement.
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

    ! An "=" at the top level that is not part of ==, /=, <=, >= or =>.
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

    ! Position of word w in t (as a whole word), or 0.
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

    ! The first nonblank character of s (blank if none).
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
    ! The program of the buffer (with an expression to show, if given):
    ! returns its text, and the generated line of executable line first_new
    ! (or of the expression).
    function program_text(first_new, extra, skip_at) result(text)
        integer, intent(in) :: first_new
        character(*), intent(in) :: extra
        integer, intent(out) :: skip_at
        character(:), allocatable :: text
        integer :: k, j, g, shown
        text = ''
        g = 0
        shown = 0
        if (allocated(gen_map)) deallocate (gen_map)
        allocate (gen_map(total_lines() + 8))
        skip_at = 0
        do k = 1, 5
            if (k == S_USE) call add_line('program repl_session', 0)
            if (k == S_PROC .and. sec(S_PROC)%n > 0) call add_line('contains', 0)
            do j = 1, sec(k)%n
                shown = shown + 1
                if (k == S_EXEC .and. j == first_new) skip_at = g + 1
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

    integer function total_lines() result(n)
        integer :: k
        n = 0
        do k = 1, 5
            n = n + sec(k)%n
        end do
    end function total_lines

    ! A step: the buffer is compiled; if exec, the executable lines after
    ! ndone run (all of them, from a fresh state, when needs_run). n0 lines
    ! of section sct were there before the entry. True if it succeeded.
    logical function run_step(exec, n0, sct) result(ok)
        logical, intent(in) :: exec
        integer, intent(in) :: n0, sct
        integer :: skip, first, rc
        logical :: fresh
        character(:), allocatable :: text
        fresh = needs_run
        if (fresh .and. exec) then
            write (output_unit, '(a)') '(running the edited buffer from the start)'
            first = 1
        else if (exec) then
            first = ndone + 1
        else
            first = huge(1)
        end if
        text = program_text(first, '', skip)
        if (.not. exec .or. (fresh .and. .not. exec)) skip = huge(1)/2
        if (fresh .and. exec) skip = 0
        call write_file(src_file, text)
        call delete_file(st_new)
        call run_child('run', skip, fresh, rc)
        ok = exists(st_new)
        call report_errors(sct, n0)
        if (ok) then
            call adopt_state()
            if (exec) ndone = sec(S_EXEC)%n
            if (fresh .and. exec) needs_run = .false.
        end if
    end function run_step

    subroutine query(expr)
        character(*), intent(in) :: expr
        integer :: skip, rc
        character(:), allocatable :: text
        if (needs_run) then
            write (error_unit, '(a)') 'the buffer was edited: run it with "." before showing values'
            return
        end if
        text = program_text(sec(S_EXEC)%n + 1, 'print *, '//expr, skip)
        call write_file(src_file, text)
        call run_child('query', skip, .false., rc)
        call report_errors(0, 0)
    end subroutine query

    ! Runs the child sfort on the program file.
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
        if (mode == 'run') sout = st_new
        write (buf, '(i0)') skip
        cmd = quoted(exe)
        if (implicit_mode) cmd = cmd//' --implicit-typing'
        cmd = cmd//' --repl-step '//quoted(src_file)//' '//quoted(sin)//' '//quoted(sout)//' '//trim(buf)//' '//mode
        if (present(names)) cmd = cmd//' '//names
        cmd = cmd//' 2>'//quoted(err_file)
        if (on_windows()) cmd = '"'//cmd//'"'
        flush (output_unit)
        call execute_command_line(cmd, exitstat=rc)
    end subroutine run_child

    ! The child's messages, with their lines given as lines of the buffer
    ! (none for the entry being added: sct, from line n0 + 1 of it).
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
                        if (ln <= 0 .or. (first_new > 0 .and. ln >= first_new)) then
                            write (error_unit, '(a)') rest
                        else
                            write (error_unit, '(a)') 'line '//int_str(int(ln, i8))//': '//rest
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
    ! Runs a dot command; false to leave the REPL.
    logical function command(line) result(more)
        character(*), intent(in) :: line
        character(:), allocatable :: cmd, arg
        integer :: p
        more = .true.
        p = index(line, ' ')
        if (p == 0) then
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
        case ('.vars', '.info')
            call show('vars', arg)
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
        write (output_unit, '(a)') 'own line shows its value. Commands:'
        write (output_unit, '(a)') '  . or .run       run the whole buffer from the start'
        write (output_unit, '(a)') '  .list [-n]      show the buffer (-n: the whole program, without numbers)'
        write (output_unit, '(a)') '  .del n[:m]      delete lines (also :m and n:)'
        write (output_unit, '(a)') '  .ins n text     insert a line before line n'
        write (output_unit, '(a)') '  .rep n text     replace line n'
        write (output_unit, '(a)') '  .vars [names]   show variables (.shapes, .sizes for arrays)'
        write (output_unit, '(a)') '  .save [file]    save the program (default: an unused main*.f90)'
        write (output_unit, '(a)') '  .load file      load a program or a list of lines'
        write (output_unit, '(a)') '  .clear          empty the buffer and forget the values'
        write (output_unit, '(a)') '  .quit           save to an unused main*.f90 and leave; .quit! leaves'
    end subroutine help

    subroutine run_all()
        logical :: ok
        needs_run = .true.
        ok = run_step(.true., sec(S_EXEC)%n, 0)
        if (.not. ok) needs_run = .true.
    end subroutine run_all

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

    ! Display line number n: its section and index.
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
                int_str(int(n, i8))//')'
            return
        end if
        do k = b, a, -1
            call locate_line(k, sct, j)
            sec(sct)%l(j:sec(sct)%n - 1) = sec(sct)%l(j + 1:sec(sct)%n)
            sec(sct)%n = sec(sct)%n - 1
        end do
        call edited()
    end subroutine delete_lines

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
                write (error_unit, '(a)') 'there is no line '//int_str(int(n, i8))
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
                write (error_unit, '(a)') 'there is no line '//int_str(int(n, i8))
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

    ! .save [file]: the program, to an unused main*.f90 by default; an
    ! existing file is not replaced.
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
                name = 'main'//int_str(int(k, i8))//'.f90'
            end do
        end if
        text = program_text(huge(1), '', skip)
        call write_file(name, text)
        write (output_unit, '(a)') 'saved '//name
    end subroutine save

    ! .load file: a program (its parts go to their sections) or a list of
    ! REPL lines; it is run with ".".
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
        text = program_text(huge(1), '', skip)
        call write_file(src_file, text)
        call run_child(mode, huge(1)/2, .false., rc, lower(names))
        call report_errors(0, 0)
    end subroutine show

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
        dir = dir//sep()//'sfort_repl_'//int_str(int(vals(5)*3600 + vals(6)*60 + vals(7), i8))//'_'// &
              int_str(mod(clock, 1000000_i8))
        st_cur = dir//'_state.bin'
        st_new = dir//'_next.bin'
        src_file = dir//'.f90'
        err_file = dir//'_err.txt'
    end subroutine session_files

    subroutine cleanup()
        call delete_file(st_cur)
        call delete_file(st_new)
        call delete_file(src_file)
        call delete_file(err_file)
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
