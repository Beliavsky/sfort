!> sfix's transformations. Each walks the syntax tree of the file and
!> proposes edits of its text (sfix_edits), checking first that the text
!> at each place is what it expects; where it is not, or where the change
!> would not be safe, it leaves the code as written and says why.
module sfix_passes
    use sf_ast, only: nodes, nkids, kid
    use sf_ast, only: N_DO, N_DO_WHILE, N_DO_FOREVER, N_FUNCTION, N_GOTO, N_ARITH_IF, N_KWARG, N_INT, &
                      N_ASSIGN, N_DECL, N_ACCESS, N_PROGRAM, N_MODULE, N_CALL
    use sf_typing, only: ann, CALLEE_INTRINSIC, TT_NONE, intrinsic_keyword
    use sfix_edits
    use, intrinsic :: iso_fortran_env, only: output_unit
    implicit none
    private
    public :: fix_enddo, fix_double_colon, fix_intrinsic_keywords, prune_unreached

contains

    ! ------------------------------------------------------------ END DO

    !> DO loops ended by a labeled statement (DO 10 I = 1, N ... 10 CONTINUE)
    !> rewritten as DO ... END DO: the label goes from the DO statement; a
    !> CONTINUE that ends the loop becomes END DO, another statement keeps
    !> its place and an END DO follows it; loops ending on one statement
    !> each get their own END DO. The label stays where something branches
    !> to it (a GO TO in the loop to "10 END DO" is a CYCLE), unless loops
    !> share it or the branch comes from outside the loop.
    subroutine fix_enddo(root)
        integer, intent(in) :: root
        call walk(root, 0, 0)
    contains
        recursive subroutine walk(n, unit, chain)
            integer, intent(in) :: n, unit, chain
            integer :: j, u, l, last
            if (n <= 0) return
            u = unit
            ! (The scoping unit, whose labels these are.)
            if (nodes(n)%kind == N_FUNCTION .or. nodes(n)%kind == N_PROGRAM .or. nodes(n)%kind == N_MODULE) u = n
            l = 0
            if (is_loop(n)) then
                l = do_label(n)
                if (l > 0 .and. l /= chain) call loop_chain(n, l, u)
            end if
            last = nkids(n)
            do j = 1, nkids(n)
                if (j == last .and. l > 0 .and. is_loop(kid(n, j))) then
                    call walk(kid(n, j), u, l)
                else
                    call walk(kid(n, j), u, 0)
                end if
            end do
        end subroutine walk
    end subroutine fix_enddo

    logical function is_loop(n)
        integer, intent(in) :: n
        is_loop = .false.
        if (n <= 0) return
        is_loop = nodes(n)%kind == N_DO .or. nodes(n)%kind == N_DO_WHILE .or. nodes(n)%kind == N_DO_FOREVER
    end function is_loop

    !> The label of DO statement n (DO 10 ...), from its text; 0 for none.
    integer function do_label(n) result(l)
        integer, intent(in) :: n
        integer :: c, c1, c2
        character(:), allocatable :: t
        l = 0
        call label_span(n, c, c1, c2)
        if (c1 == 0) return
        t = line_text(nodes(n)%line)
        read (t(c1:c2), *) l
    end function do_label

    !> Where the DO keyword of loop n is (c), and the label after it (c1:c2),
    !> on its first line; c1 = 0 for none.
    subroutine label_span(n, c, c1, c2)
        integer, intent(in) :: n
        integer, intent(out) :: c, c1, c2
        character(:), allocatable :: t
        c1 = 0
        c2 = 0
        t = line_text(nodes(n)%line)
        c = do_column(t, nodes(n)%col)
        if (c == 0) return
        c1 = c + 2
        do while (c1 <= len(t))
            if (t(c1:c1) /= ' ') exit
            c1 = c1 + 1
        end do
        c2 = c1 - 1
        do while (c2 < len(t))
            if (scan(t(c2 + 1:c2 + 1), '0123456789') == 0) exit
            c2 = c2 + 1
        end do
        if (c2 < c1 .or. c1 == c + 2) then
            c1 = 0
            c2 = 0
        end if
    end subroutine label_span

    !> The column of the DO keyword in line t, the statement starting at
    !> column col (perhaps with a construct name, "outer: do"); 0 if not
    !> found.
    integer function do_column(t, col) result(c)
        character(*), intent(in) :: t
        integer, intent(in) :: col
        integer :: k
        c = 0
        if (col < 1 .or. col + 1 > len(t)) return
        k = col
        if (.not. lower(t(k:k + 1)) == 'do') then
            k = index(t(col:), ':')
            if (k == 0) return
            k = col + k
            do while (k <= len(t))
                if (t(k:k) /= ' ') exit
                k = k + 1
            end do
            if (k + 1 > len(t)) return
            if (lower(t(k:k + 1)) /= 'do') return
        end if
        if (k + 2 <= len(t)) then
            if (scan(lower(t(k + 2:k + 2)), 'abcdefghijklmnopqrstuvwxyz_') > 0) return
        end if
        c = k
    end function do_column

    !> The loops ending on the statement labeled l, from loop n (the
    !> outermost of them) in unit u: each rewritten with END DO.
    subroutine loop_chain(n, l, u)
        integer, intent(in) :: n, l, u
        integer, allocatable :: chain(:)
        integer :: cur, t, g, j, c, c1, c2, tcol, tline, last, indent, refs, inside
        character(:), allocatable :: tt, word, kw, what
        logical :: keep
        chain = [n]
        cur = n
        do
            if (nkids(cur) == 0) exit
            t = kid(cur, nkids(cur))
            if (.not. is_loop(t)) exit
            if (do_label(t) /= l) exit
            chain = [chain, t]
            cur = t
        end do
        what = 'DO '//itoa(l)//' at line '//itoa(nodes(n)%line)
        g = new_group('enddo      '//what)
        if (nkids(cur) == 0) then
            call drop_group(g, 'no statement ends it')
            return
        end if
        t = kid(cur, nkids(cur))
        if (nodes(t)%label /= l) then
            call drop_group(g, 'its last statement is not labeled '//itoa(l))
            return
        end if
        ! Branches to the label: none, or (one loop) only from inside it.
        refs = count_refs(u, l, .true.)
        inside = count_refs(n, l, .false.)
        keep = refs > 0
        if (keep .and. (size(chain) > 1 .or. inside /= refs)) then
            if (size(chain) > 1) then
                call drop_group(g, 'a branch to '//itoa(l)//', which loops share')
            else
                call drop_group(g, 'a branch to '//itoa(l)//' from outside the loop')
            end if
            return
        end if
        ! The DO statements lose the label.
        do j = 1, size(chain)
            call label_span(chain(j), c, c1, c2)
            if (c1 == 0) then
                call drop_group(g, 'the label of a DO statement was not found')
                return
            end if
            tt = line_text(nodes(chain(j))%line)
            ! (And a comma after it: DO 10, I = 1, N.)
            c2 = c2 + 1
            do while (c2 <= len(tt))
                if (tt(c2:c2) /= ' ') exit
                c2 = c2 + 1
            end do
            if (c2 <= len(tt)) then
                if (tt(c2:c2) == ',') then
                    c2 = c2 + 1
                    do while (c2 <= len(tt))
                        if (tt(c2:c2) /= ' ') exit
                        c2 = c2 + 1
                    end do
                end if
            end if
            call add_edit(g, nodes(chain(j))%line, c + 2, c2 - c - 2, ' ')
        end do
        kw = line_text(nodes(n)%line)
        kw = kw(do_column(kw, nodes(n)%col):do_column(kw, nodes(n)%col) + 1)
        ! The statement ending them.
        tline = nodes(t)%line
        tt = line_text(tline)
        ! (In fixed form, what follows column 72 is not the statement's.)
        if (is_fixed .and. len(tt) > 72) tt = tt(1:72)
        tcol = nodes(t)%col
        word = ''
        if (tcol >= 1 .and. tcol <= len(tt)) word = lower(tt(tcol:min(len(tt), tcol + 7)))
        last = stmt_last_line(tline)
        indent = do_column(line_text(nodes(cur)%line), nodes(cur)%col) - 1
        if (word == 'continue' .and. trailing_ok(tt, tcol + 8)) then
            if (keep) then
                call add_edit(g, tline, tcol, 8, cased('end do', tt(tcol:tcol + 7)))
            else
                ! (Under its DO.)
                call add_edit(g, tline, 1, tcol - 1, repeat(' ', indent))
                call add_edit(g, tline, tcol, 8, cased('end do', tt(tcol:tcol + 7)))
            end if
        else if (word(1:min(5, len(word))) == 'enddo' .or. word(1:min(6, len(word))) == 'end do') then
            if (.not. keep) call blank_label(g, tline, tcol)
        else
            if (.not. keep) call blank_label(g, tline, tcol)
            call add_line_after(g, last, lead(indent)//cased('end do', kw))
        end if
        ! (The END DO of each enclosing loop sharing it, inside out.)
        do j = size(chain) - 1, 1, -1
            indent = do_column(line_text(nodes(chain(j))%line), nodes(chain(j))%col) - 1
            call add_line_after(g, last, lead(indent)//cased('end do', kw))
        end do
    end subroutine loop_chain

    !> Whether what follows column c of t is blank or a comment.
    logical function trailing_ok(t, c)
        character(*), intent(in) :: t
        integer, intent(in) :: c
        character(:), allocatable :: a
        trailing_ok = .true.
        if (c > len(t)) return
        a = adjustl(t(c:))
        trailing_ok = len_trim(a) == 0
        if (.not. trailing_ok) trailing_ok = a(1:1) == '!'
    end function trailing_ok

    !> Blank the label in front of column c of line k.
    subroutine blank_label(g, k, c)
        integer, intent(in) :: g, k, c
        character(:), allocatable :: t
        integer :: i
        t = line_text(k)
        do i = 1, min(c - 1, len(t))
            if (scan(t(i:i), '0123456789') > 0) call add_edit(g, k, i, 1, ' ')
        end do
    end subroutine blank_label

    !> Indentation of a new line under a statement at column indent+1.
    function lead(indent) result(s)
        integer, intent(in) :: indent
        character(:), allocatable :: s
        if (is_fixed) then
            s = repeat(' ', max(6, indent))
        else
            s = repeat(' ', max(0, indent))
        end if
    end function lead

    !> The branches to label l in the tree at n (a unit: not its internal
    !> procedures, which have their own labels, when whole_unit).
    recursive integer function count_refs(n, l, whole_unit) result(k)
        integer, intent(in) :: n, l
        logical, intent(in) :: whole_unit
        integer :: j, b
        k = 0
        if (n <= 0 .or. n > size(nodes)) return
        select case (nodes(n)%kind)
        case (N_GOTO)
            if (nodes(n)%op /= 1 .and. nodes(n)%ival == l) k = k + 1
            do j = 1, nkids(n)
                if (nodes(kid(n, j))%ival == l) k = k + 1
            end do
        case (N_ARITH_IF)
            do j = 1, nkids(n)
                if (nodes(kid(n, j))%ival == l) k = k + 1
            end do
        case (N_KWARG)
            select case (nodes(n)%name)
            case ('err', 'end', 'eor')
                if (nodes(n)%ival == l) k = k + 1
                b = nodes(n)%a
                if (b > 0) then
                    if (nodes(b)%kind == N_INT) then
                        if (nodes(b)%name == itoa(l)) k = k + 1
                    end if
                end if
            end select
        case (N_ASSIGN)
            ! (ASSIGN 10 TO K.)
            if (index(lower(line_text(nodes(n)%line)), 'assign') > 0) then
                b = nodes(n)%b
                if (b > 0) then
                    if (nodes(b)%kind == N_INT) then
                        if (nodes(b)%name == itoa(l)) k = k + 1
                    end if
                end if
            end if
        end select
        b = nodes(n)%branches
        if (b > 0 .and. nodes(n)%kind /= N_ACCESS) k = k + count_refs(b, l, .false.)
        k = k + count_refs(nodes(n)%a, l, .false.) + count_refs(nodes(n)%b, l, .false.) + &
            count_refs(nodes(n)%c, l, .false.) + count_refs(nodes(n)%d, l, .false.)
        do j = 1, nkids(n)
            ! (Internal and module procedures have labels of their own.)
            if (nodes(kid(n, j))%kind == N_FUNCTION) cycle
            k = k + count_refs(kid(n, j), l, .false.)
        end do
    end function count_refs

    ! ------------------------------------------------------------ ::

    !> Type declarations without "::" given it: REAL X, Y(10) becomes
    !> REAL :: X, Y(10) (also in derived types and interface bodies).
    subroutine fix_double_colon(root)
        integer, intent(in) :: root
        !> The declarations, and the statements they come from (line*1000 +
        !> column): the parser may make several of one statement.
        integer, allocatable :: decls(:), keys(:)
        integer :: i, j, first
        allocate (decls(0), keys(0))
        call walk(root)
        do i = 1, size(decls)
            if (any(keys(1:i - 1) == keys(i))) cycle
            ! (Of those of this statement, the one with the first entity.)
            first = i
            do j = i + 1, size(decls)
                if (keys(j) /= keys(i)) cycle
                if (before(kid(decls(j), 1), kid(decls(first), 1))) first = j
            end do
            call decl(decls(first))
        end do
    contains
        recursive subroutine walk(n)
            integer, intent(in) :: n
            integer :: k
            if (n <= 0) return
            if (nodes(n)%kind == N_DECL .and. nkids(n) > 0) then
                decls = [decls, n]
                keys = [keys, nodes(n)%line*1000 + nodes(n)%col]
            end if
            do k = 1, nkids(n)
                call walk(kid(n, k))
            end do
        end subroutine walk

        logical function before(x, y)
            integer, intent(in) :: x, y
            before = nodes(x)%line < nodes(y)%line .or. &
                     (nodes(x)%line == nodes(y)%line .and. nodes(x)%col < nodes(y)%col)
        end function before
    end subroutine fix_double_colon

    subroutine decl(d)
        integer, intent(in) :: d
        integer :: e, g, k, c
        character(:), allocatable :: t, between
        if (nkids(d) == 0) return
        e = kid(d, 1)
        t = line_text(nodes(d)%line)
        if (nodes(d)%col < 1 .or. nodes(d)%col > len(t)) return
        if (.not. type_keyword(lower(t(nodes(d)%col:)))) return
        ! (The text from the type to the first entity, on one line.)
        if (nodes(e)%line /= nodes(d)%line) then
            between = t(nodes(d)%col:)
        else
            between = t(nodes(d)%col:min(len(t), nodes(e)%col - 1))
        end if
        if (index(between, '::') > 0) return
        g = new_group('::         line '//itoa(nodes(d)%line))
        k = nodes(e)%line
        t = line_text(k)
        c = nodes(e)%col
        if (c < 1 .or. c > len(t)) then
            call drop_group(g, 'the first entity was not found')
            return
        end if
        if (lower(t(c:min(len(t), c + len(nodes(e)%name) - 1))) /= nodes(e)%name) then
            call drop_group(g, 'the first entity was not found')
            return
        end if
        if (c > 1) then
            if (t(c - 1:c - 1) == ' ') then
                call add_edit(g, k, c, 0, ':: ')
                return
            end if
        end if
        call add_edit(g, k, c, 0, ' :: ')
    end subroutine decl

    !> Whether text t starts with a type in a type declaration.
    logical function type_keyword(t) result(yes)
        character(*), intent(in) :: t
        character(:), allocatable :: s
        integer :: i
        s = ''
        do i = 1, min(len(t), 40)
            if (t(i:i) /= ' ') s = s//t(i:i)
        end do
        yes = starts(s, 'integer') .or. starts(s, 'real') .or. starts(s, 'doubleprecision') .or. &
              starts(s, 'complex') .or. starts(s, 'logical') .or. starts(s, 'character') .or. &
              starts(s, 'type(') .or. starts(s, 'class(') .or. starts(s, 'doublecomplex')
        if (yes) yes = .not. (index(s, 'function') > 0 .and. index(s, '(') > index(s, 'function'))
    end function type_keyword

    logical function starts(a, b)
        character(*), intent(in) :: a, b
        starts = .false.
        if (len(a) >= len(b)) starts = a(1:len(b)) == b
    end function starts

    ! ------------------------------------------------------------ intrinsic keywords

    !> Arguments of intrinsics given by position that name what they are
    !> (DIM, KIND, MASK, BACK, NCOPIES, BOUNDARY), and those after them,
    !> written with their keywords: SUM(A, 1) becomes SUM(A, DIM=1), INT(X, 8)
    !> INT(X, KIND=8). The tree must be typed (sf_typing's type_file), which
    !> tells an intrinsic from a function or array of that name, and a MASK
    !> given second from a DIM; a call whose arguments' types are not known
    !> is left as written. Only calls on lines 1 to last (the file's own,
    !> not the context files after it).
    subroutine fix_intrinsic_keywords(root, last)
        integer, intent(in) :: root, last
        !> Nodes seen (a node's fields a to d are not all node numbers).
        logical, allocatable :: seen(:)
        allocate (seen(size(nodes)))
        seen = .false.
        call walk(root)
    contains
        recursive subroutine walk(n)
            integer, intent(in) :: n
            integer :: k
            if (n <= 0 .or. n > size(seen)) return
            if (seen(n)) return
            seen(n) = .true.
            if (nodes(n)%kind == N_CALL .and. n <= size(ann)) then
                if (ann(n)%callee == CALLEE_INTRINSIC .and. nodes(n)%line >= 1 .and. nodes(n)%line <= last) &
                    call keywords(n)
            end if
            call walk(nodes(n)%a)
            call walk(nodes(n)%b)
            call walk(nodes(n)%c)
            call walk(nodes(n)%d)
            do k = 1, nkids(n)
                call walk(kid(n, k))
            end do
        end subroutine walk
    end subroutine fix_intrinsic_keywords

    !> The keywords for intrinsic reference e, as one group of edits.
    subroutine keywords(e)
        integer, intent(in) :: e
        integer :: j, x, g, ln, c
        logical :: mask_first, typed
        character(:), allocatable :: kw, t, nm
        g = 0
        mask_first = .false.
        nm = nodes(e)%name
        t = line_text(nodes(e)%line)
        ! (Where the parser saw the name: not a call it rewrote, as
        ! gfortran's DBLE.)
        c = nodes(e)%col
        if (c < 1 .or. c + len(nm) - 1 > len(t)) return
        if (lower(t(c:c + len(nm) - 1)) /= nm) return
        do j = 1, nkids(e)
            x = kid(e, j)
            if (nodes(x)%kind == N_KWARG) exit
            kw = intrinsic_keyword(nm, j, x, mask_first)
            if (len(kw) == 0) cycle
            if (g == 0) g = new_group('keywords   line '//itoa(nodes(e)%line)//': '//nm)
            ! (A MASK given second is told from a DIM by its type.)
            typed = .true.
            if (x <= size(ann)) then
                typed = ann(x)%ty /= TT_NONE
            else
                typed = .false.
            end if
            if (.not. typed .and. (kw == 'dim' .or. kw == 'mask')) then
                call drop_group(g, 'the type of argument '//itoa(j)//' is not known')
                return
            end if
            call arg_start(x, ln, c)
            if (ln == 0) then
                call drop_group(g, 'argument '//itoa(j)//' was not found')
                return
            end if
            call add_edit(g, ln, c, 0, cased(kw, t(nodes(e)%col:nodes(e)%col + len(nm) - 1))//'=')
        end do
    end subroutine keywords

    !> Where argument x starts in the text (line ln, column c), or ln = 0:
    !> the first of its nodes, before any parentheses around it, just after
    !> the comma before it (and the blanks after that) or at the start of a
    !> continuation line.
    subroutine arg_start(x, ln, c)
        integer, intent(in) :: x
        integer, intent(out) :: ln, c
        integer :: k
        character(:), allocatable :: t
        ln = huge(1)
        c = huge(1)
        call first_of(x)
        if (ln == huge(1)) then
            ln = 0
            return
        end if
        t = line_text(ln)
        if (c > len(t) + 1) then
            ln = 0
            return
        end if
        k = c - 1
        do while (k >= 1)
            if (t(k:k) /= ' ' .and. t(k:k) /= '(') exit
            k = k - 1
        end do
        if (k >= 1) then
            if (t(k:k) /= ',' .and. .not. (t(k:k) == '&' .and. len_trim(t(1:k - 1)) == 0)) then
                ln = 0
                return
            end if
        end if
        c = k + 1
        do while (c <= len(t))
            if (t(c:c) /= ' ') exit
            c = c + 1
        end do
    contains
        recursive subroutine first_of(n)
            integer, intent(in) :: n
            integer :: q
            if (n <= 0) return
            if (nodes(n)%line >= 1) then
                if (nodes(n)%line < ln .or. (nodes(n)%line == ln .and. nodes(n)%col < c)) then
                    ln = nodes(n)%line
                    c = nodes(n)%col
                end if
            end if
            call first_of(nodes(n)%a)
            call first_of(nodes(n)%b)
            call first_of(nodes(n)%c)
            call first_of(nodes(n)%d)
            do q = 1, nkids(n)
                call first_of(kid(n, q))
            end do
        end subroutine first_of
    end subroutine arg_start

    ! ------------------------------------------------------------ text

    function lower(s) result(r)
        character(*), intent(in) :: s
        character(len(s)) :: r
        integer :: i
        r = s
        do i = 1, len(s)
            if (s(i:i) >= 'A' .and. s(i:i) <= 'Z') r(i:i) = achar(iachar(s(i:i)) + 32)
        end do
    end function lower

    !> Keyword text w (lower case) in the case of model m: all upper case,
    !> all lower, or capitalized words.
    function cased(w, m) result(r)
        character(*), intent(in) :: w, m
        character(:), allocatable :: r
        integer :: i
        r = w
        if (m == lower(m)) return
        if (index(m, achar(iachar(m(1:1)) + 32)) == 0 .and. lower(m) /= m .and. &
            verify(m, 'ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789 _') == 0) then
            do i = 1, len(r)
                if (r(i:i) >= 'a' .and. r(i:i) <= 'z') r(i:i) = achar(iachar(r(i:i)) - 32)
            end do
            return
        end if
        do i = 1, len(r)
            if (i == 1) then
                r(i:i) = achar(iachar(r(i:i)) - 32)
            else if (r(i - 1:i - 1) == ' ' .and. r(i:i) >= 'a' .and. r(i:i) <= 'z') then
                r(i:i) = achar(iachar(r(i:i)) - 32)
            end if
        end do
    end function cased

    function itoa(i) result(s)
        integer, intent(in) :: i
        character(:), allocatable :: s
        character(len=12) :: b
        write (b, '(i0)') i
        s = trim(b)
    end function itoa
    ! ------------------------------------------------------------ PRUNE

    !> External procedures that nothing in the program can call removed
    !> from the file (lines 1 to last; units of the --context files have
    !> lines of 0 or less and are never edited, but count in deciding what
    !> is reached). A procedure is reached when a unit reached mentions its
    !> name anywhere (a call, a reference, an argument, an EXTERNAL
    !> statement); the roots are the main program, every module and BLOCK
    !> DATA. Mentions by name are conservative: a variable of the same name
    !> keeps a procedure, never the reverse. The comments and blank lines
    !> between the previous unit and a removed one go with it (for the
    !> file's first unit, those from the last blank line), as they are
    !> usually its description. With list, the procedures kept and removed
    !> are written instead, and nothing is edited. False when the program
    !> has no main program, without which nothing can be decided.
    logical function prune_unreached(root, last, list) result(ok)
        integer, intent(in) :: root, last
        logical, intent(in) :: list
        character(len=:), allocatable :: names(:)
        integer, allocatable :: at(:), work(:)
        logical, allocatable :: reach(:), seen(:), top(:)
        integer :: n, i, j, u, nw, ln, nn, unit_now, g, first, prev
        logical :: have_main
        n = nkids(root)
        allocate (reach(n), at(n), work(n))
        reach = .false.
        have_main = .false.
        ln = 1
        do i = 1, n
            u = kid(root, i)
            if (nodes(u)%kind == N_FUNCTION .and. allocated(nodes(u)%name)) ln = max(ln, len(nodes(u)%name))
            if (nodes(u)%kind == N_PROGRAM) have_main = .true.
        end do
        ok = have_main
        if (.not. ok) return
        allocate (character(len=ln) :: names(n))
        nn = 0
        do i = 1, n
            u = kid(root, i)
            if (nodes(u)%kind /= N_FUNCTION) then
                reach(i) = .true.
            else if (.not. allocated(nodes(u)%name)) then
                reach(i) = .true.
            else if (scan(nodes(u)%name, ' $') > 0) then
                ! (BLOCK DATA, named "block data n", and generated units.)
                reach(i) = .true.
            else
                nn = nn + 1
                names(nn) = nodes(u)%name
                at(nn) = i
            end if
        end do
        call sort_names()
        nw = 0
        do i = 1, n
            if (reach(i)) then
                nw = nw + 1
                work(nw) = i
            end if
        end do
        allocate (seen(size(nodes)), top(size(nodes)))
        seen = .false.
        ! (The program units, which the walk of one does not go into.)
        top = .false.
        top(root) = .true.
        do i = 1, n
            top(kid(root, i)) = .true.
        end do
        do while (nw > 0)
            i = work(nw)
            nw = nw - 1
            unit_now = kid(root, i)
            call mentions(unit_now)
        end do
        ! (The file's units, in order: what to remove, or the list.)
        prev = 0
        do i = 1, n
            u = kid(root, i)
            if (nodes(u)%line < 1 .or. nodes(u)%line > last) cycle
            if (nodes(u)%kind == N_FUNCTION .and. .not. reach(i)) then
                if (list) then
                    write (output_unit, '(a)') 'remove '//nodes(u)%name//' '//span(u)
                else
                    first = nodes(u)%line
                    do while (first - 1 > prev)
                        if (.not. gap_line(line_text(first - 1))) exit
                        first = first - 1
                        ! (Before the file's first unit, up to a blank line.)
                        if (prev == 0 .and. len_trim(line_text(first)) == 0) exit
                    end do
                    g = new_group('removed '//nodes(u)%name//', not reached from the main program')
                    call delete_lines(g, first, nodes(u)%end_line)
                end if
            else if (list .and. nodes(u)%kind == N_FUNCTION) then
                write (output_unit, '(a)') 'keep   '//nodes(u)%name//' '//span(u)
            end if
            prev = nodes(u)%end_line
        end do
    contains
        !> Sorts names(1:nn) with at, by insertion.
        subroutine sort_names()
            integer :: p, q, ta
            character(len=ln) :: tn
            do p = 2, nn
                tn = names(p)
                ta = at(p)
                q = p - 1
                do while (q >= 1)
                    if (names(q) <= tn) exit
                    names(q + 1) = names(q)
                    at(q + 1) = at(q)
                    q = q - 1
                end do
                names(q + 1) = tn
                at(q + 1) = ta
            end do
        end subroutine sort_names

        !> Notes the names node x and what it holds mention (not going into
        !> another unit, which a field may refer to).
        recursive subroutine mentions(x)
            integer, value :: x
            integer :: q
            if (x <= 0 .or. x > size(seen)) return
            if (seen(x)) return
            seen(x) = .true.
            if (top(x) .and. x /= unit_now) return
            if (allocated(nodes(x)%name)) call note(nodes(x)%name)
            call mentions(nodes(x)%a)
            call mentions(nodes(x)%b)
            call mentions(nodes(x)%c)
            call mentions(nodes(x)%d)
            do q = 1, nkids(x)
                call mentions(kid(x, q))
            end do
        end subroutine mentions

        subroutine note(nm)
            character(*), intent(in) :: nm
            integer :: lo, hi, mid
            if (len(nm) == 0 .or. len(nm) > ln .or. nn == 0) return
            lo = 1
            hi = nn
            do while (lo <= hi)
                mid = (lo + hi) / 2
                if (names(mid) == nm) then
                    if (.not. reach(at(mid))) then
                        reach(at(mid)) = .true.
                        nw = nw + 1
                        work(nw) = at(mid)
                    end if
                    return
                else if (names(mid) < nm) then
                    lo = mid + 1
                else
                    hi = mid - 1
                end if
            end do
        end subroutine note

        !> "lines first-last" of unit x.
        function span(x) result(s)
            integer, intent(in) :: x
            character(:), allocatable :: s
            character(len=30) :: b
            write (b, '(a, i0, a, i0)') 'lines ', nodes(x)%line, '-', nodes(x)%end_line
            s = trim(b)
        end function span

        !> A line between units that goes with the next: blank, or a comment.
        logical function gap_line(s)
            character(*), intent(in) :: s
            character(len(s)) :: a
            gap_line = .true.
            if (len_trim(s) == 0) return
            if (is_fixed) then
                if (scan(s(1:1), 'cC*!') > 0) return
            end if
            a = adjustl(s)
            gap_line = a(1:1) == '!'
        end function gap_line
    end function prune_unreached

end module sfix_passes
