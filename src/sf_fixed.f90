! SPDX-License-Identifier: MIT
!> Fixed source form (FORTRAN 77 and older), turned into free form line for
!> line before the lexer sees it, so that line and column numbers stay those
!> of the file:
!>   - a C, c, *, D, d or ! in column 1, or a blank line, is a comment;
!>   - columns 1-5 hold a label, column 6 marks a continuation line (any
!>     character but a blank or 0), the statement is in columns 7 to 72
!>     (the line length; what follows is ignored, as gfortran ignores it);
!>   - a tab in the first six columns ends them: the statement follows it,
!>     and a digit 1-9 right after the tab marks a continuation line;
!>   - a continuation line becomes "     &" and its statement text, and the
!>     line it continues gets an "&" at its end, before any ! comment; when
!>     a character string is open there, after blanks up to column 72, which
!>     belong to the string.
!> Blanks are kept as they are: they are significant, as in free form, so
!> "DO 10 I = 1, N" works but "DO10I=1,N" does not; except between the
!> digits of a number, which old code groups, .70710 67811 86547 D0.
!> A Hollerith edit descriptor in a FORMAT statement, 5HHELLO (deleted in
!> F95), becomes the quoted string 'HELLO': the statement, its continuation
!> lines joined, is then on its first line, the others left blank.
module sf_fixed
    use sf_std, only: std_deleted
    implicit none
    private
    public :: fixed_to_free

contains

    !> Fixed-form source text, with lines of line_len columns (0: no limit),
    !> rewritten as free form for the lexer: comment lines (C, *, !) become !
    !> comments, labels stay in front, columns past line_len are dropped, and a
    !> continuation line (a character in column 6) is joined with & at the end
    !> of the line it continues. Line numbers stay the same.
    function fixed_to_free(text, line_len) result(out)
        character(*), intent(in) :: text
        integer, intent(in) :: line_len
        character(:), allocatable :: out
        type :: line_t
            character(:), allocatable :: s
        end type line_t
        type(line_t), allocatable :: lines(:)
        !> Lines rewritten whole (format_holleriths), longer than line_len.
        logical, allocatable :: whole(:)
        character(1), allocatable :: qstart(:)
        character(1) :: q
        character(:), allocatable :: s, label, body, cont, stmt, rest, moved
        integer :: n, i, j, k, last, width, tabpos
        logical :: comment
        ! The lines.
        n = 0
        do i = 1, len(text)
            if (text(i:i) == achar(10)) n = n + 1
        end do
        if (len(text) > 0) then
            if (text(len(text):len(text)) /= achar(10)) n = n + 1
        end if
        allocate (lines(n), qstart(n), whole(n))
        whole = .false.
        k = 1
        do i = 1, n
            j = index(text(k:), achar(10))
            if (j == 0) then
                lines(i)%s = text(k:)
                k = len(text) + 1
            else
                lines(i)%s = text(k:k + j - 2)
                k = k + j
            end if
        end do
        call format_holleriths()
        qstart = ' '
        last = 0
        q = ' '
        do i = 1, n
            s = lines(i)%s
            ! (A tab in the first six columns: the label before it.)
            tabpos = index(s(1:min(len(s), 6)), achar(9))
            if (tabpos > 0) then
                label = s(1:tabpos - 1)
                cont = ' '
                body = s(tabpos + 1:)
                if (len(body) > 0) then
                    if (index('123456789', body(1:1)) > 0) then
                        cont = body(1:1)
                        body = body(2:)
                    end if
                end if
                s = pad(label, 5)//cont//body
            end if
            comment = .false.
            if (len(s) > 0) then
                ! (A preprocessor line, left for the preprocessor.)
                if (s(1:1) == '#') cycle
            end if
            if (len_trim(s) == 0) then
                comment = .true.
            else if (index('Cc*Dd!', s(1:1)) > 0) then
                comment = .true.
            else if (s(1:min(len(s), 6)) == repeat(' ', min(len(s), 6))) then
                ! (Only a ! comment after blank columns 1-6.)
                if (len(s) > 6) then
                    body = adjustl(s(7:))
                    if (len_trim(body) == 0) then
                        comment = .true.
                    else if (body(1:1) == '!') then
                        comment = .true.
                    end if
                else
                    comment = .true.
                end if
            end if
            if (comment) then
                if (len_trim(s) == 0) then
                    lines(i)%s = ''
                else if (s(1:1) == '!') then
                    lines(i)%s = s
                else if (index('Cc*Dd', s(1:1)) > 0) then
                    lines(i)%s = '!'//s(2:)
                end if
                cycle
            end if
            width = len(s)
            if (line_len > 0 .and. .not. whole(i)) width = min(width, line_len)
            s = s(1:width)
            label = pad(s(1:min(width, 5)), 5)
            cont = ' '
            if (width >= 6) cont = s(6:6)
            body = ''
            if (width >= 7) body = s(7:)
            if (cont /= ' ' .and. cont /= '0' .and. last > 0) then
                body = joined_digits(body, q)
            else
                body = joined_digits(body, ' ')
            end if
            if (cont /= ' ' .and. cont /= '0' .and. last > 0) then
                ! A continuation: an & ends the line it continues.
                if (q /= ' ') then
                    ! (Inside a string: its blanks up to the line length.)
                    if (line_len > 0) lines(last)%s = pad(lines(last)%s, line_len)
                    lines(last)%s = lines(last)%s//'&'
                else
                    ! (Right after its last character. A token split between
                    ! the lines, such as 12 and 34.5D0, moves to the
                    ! continuation line whole, since the lexer does not join
                    ! tokens across lines.)
                    k = comment_start(lines(last)%s, qstart(last))
                    if (k == 0) then
                        stmt = trim(lines(last)%s)
                        rest = ''
                    else
                        stmt = trim(lines(last)%s(1:k - 1))
                        rest = repeat(' ', k - 1 - len(stmt))//lines(last)%s(k:)
                    end if
                    moved = ''
                    if (len(body) > 0 .and. len(stmt) > 6) then
                        if (word_char(body(1:1)) .and. word_char(stmt(len(stmt):len(stmt)))) then
                            j = len(stmt)
                            do while (j > 7)
                                if (.not. word_char(stmt(j - 1:j - 1))) exit
                                j = j - 1
                            end do
                            moved = stmt(j:)
                            stmt = stmt(1:j - 1)
                        end if
                    end if
                    ! (A number cut after its exponent letter or sign, 7.3E- and
                    ! 3 on the next line: moved too, without the blanks.)
                    if (len(moved) == 0 .and. len_trim(body) > 0 .and. len(stmt) > 6) then
                        j = partial_real(stmt(7:))
                        if (j > 0) then
                            if (index('+-0123456789', body(verify(body, ' '):verify(body, ' '))) > 0) then
                                moved = stmt(6 + j:)
                                stmt = stmt(1:5 + j)
                                body = body(verify(body, ' '):)
                            end if
                        end if
                    end if
                    ! (A literal closed before the line's last column, then one
                    ! opened on this line: the blanks up to that column come
                    ! between them, so the two quotes do not make one ''.)
                    if (len(stmt) > 0 .and. len(body) > 0 .and. len(moved) == 0) then
                        if ((stmt(len(stmt):len(stmt)) == "'" .or. stmt(len(stmt):len(stmt)) == '"') .and. &
                            body(1:1) == stmt(len(stmt):len(stmt)) .and. &
                            (line_len == 0 .or. len(stmt) < line_len)) stmt = stmt//' '
                    end if
                    lines(last)%s = stmt//'&'//rest
                    body = moved//body
                end if
                lines(i)%s = '     &'//body
                qstart(i) = q
                q = end_quote(lines(i)%s(7:), q)
            else
                lines(i)%s = label//' '//body
                qstart(i) = ' '
                q = end_quote(body, ' ')
            end if
            last = i
        end do
        k = 0
        do i = 1, n
            k = k + len(lines(i)%s) + 1
        end do
        allocate (character(k) :: out)
        k = 0
        do i = 1, n
            out(k + 1:k + len(lines(i)%s) + 1) = lines(i)%s//achar(10)
            k = k + len(lines(i)%s) + 1
        end do
    contains
        !> Each FORMAT statement with a Hollerith edit descriptor: its text
        !> (columns 7 to the line length, of its first line and continuation
        !> lines, blanks up to the line length counting in a Hollerith that
        !> goes on), rewritten with quoted strings, on its first line.
        subroutine format_holleriths()
            integer :: i, j, w, nxt
            character(:), allocatable :: t, u, lab
            logical :: changed
            w = line_len
            if (w == 0) w = 72
            i = 1
            do while (i <= n)
                if (.not. format_start(lines(i)%s)) then
                    i = i + 1
                    cycle
                end if
                t = text_of(lines(i)%s)
                j = i
                ! (Its continuation lines, comment lines between them.)
                nxt = i + 1
                do while (nxt <= n)
                    if (fixed_comment(lines(nxt)%s)) then
                        nxt = nxt + 1
                        cycle
                    end if
                    if (len(lines(nxt)%s) < 6) exit
                    if (lines(nxt)%s(6:6) == ' ' .or. lines(nxt)%s(6:6) == '0') exit
                    if (index(lines(nxt)%s(1:6), achar(9)) > 0) exit
                    t = pad_to(t, w - 6)//text_of(lines(nxt)%s)
                    j = nxt
                    nxt = nxt + 1
                end do
                u = unhollerith(t, i, changed)
                if (changed) then
                    lab = pad_to(lines(i)%s(1:min(len(lines(i)%s), 6)), 6)
                    lines(i)%s = lab//u
                    whole(i) = .true.
                    do nxt = i + 1, j
                        if (.not. fixed_comment(lines(nxt)%s)) lines(nxt)%s = ''
                    end do
                end if
                i = j + 1
            end do
        end subroutine format_holleriths

        !> Columns 7 to the line length of line s.
        function text_of(s) result(t)
            character(*), intent(in) :: s
            character(:), allocatable :: t
            integer :: e
            e = len(s)
            if (line_len > 0) e = min(e, line_len)
            t = ''
            if (e >= 7) t = s(7:e)
        end function text_of

        !> Whether line s begins a labelled FORMAT statement.
        logical function format_start(s) result(yes)
            character(*), intent(in) :: s
            character(:), allocatable :: b
            yes = .false.
            if (len(s) < 7) return
            if (index(s(1:6), achar(9)) > 0) return
            if (fixed_comment(s)) return
            if (len_trim(s(1:5)) == 0 .or. verify(trim(adjustl(s(1:5))), '0123456789') /= 0) return
            if (s(6:6) /= ' ' .and. s(6:6) /= '0') return
            b = adjustl(text_of(s))
            if (len(b) < 7) return
            if (lower(b(1:6)) /= 'format') return
            b = adjustl(b(7:))
            if (len(b) == 0) return
            yes = b(1:1) == '('
        end function format_start

        !> Format text t (of line ln) with each Hollerith edit descriptor nH...
        !> (a count after "(", ",", "/" or ":") a quoted string; changed when
        !> it has one.
        function unhollerith(t, ln, changed) result(r)
            character(*), intent(in) :: t
            integer, intent(in) :: ln
            logical, intent(out) :: changed
            character(:), allocatable :: r
            character(1) :: q, prev
            integer :: k, d, cnt, h
            changed = .false.
            r = ''
            q = ' '
            prev = ' '
            k = 1
            do while (k <= len(t))
                if (q /= ' ') then
                    if (t(k:k) == q) q = ' '
                    r = r//t(k:k)
                    k = k + 1
                    cycle
                end if
                if (t(k:k) == '"' .or. t(k:k) == "'") then
                    q = t(k:k)
                else if (t(k:k) == '!') then
                    r = r//t(k:)
                    return
                else if (is_digit(t(k:k)) .and. index('(,/:', prev) > 0) then
                    d = k
                    do while (d <= len(t))
                        if (.not. is_digit(t(d:d))) exit
                        d = d + 1
                    end do
                    if (d <= len(t)) then
                        if (t(d:d) == 'H' .or. t(d:d) == 'h') then
                            read (t(k:d - 1), *) cnt
                            h = d + 1
                            if (cnt > 0 .and. h + cnt - 1 <= len(t)) then
                                call std_deleted(1995, 'the H edit descriptor', ln, 6 + k)
                                r = r//"'"//doubled(t(h:h + cnt - 1))//"'"
                                changed = .true.
                                ! (Another may follow it directly: a comma
                                ! between, or the two strings would make
                                ! one with a quote.)
                                prev = ','
                                k = h + cnt
                                d = verify(t(k:), ' ')
                                if (d > 0) then
                                    if (index(',/:)', t(k + d - 1:k + d - 1)) == 0) r = r//','
                                end if
                                cycle
                            end if
                        end if
                    end if
                end if
                r = r//t(k:k)
                if (t(k:k) /= ' ') prev = t(k:k)
                k = k + 1
            end do
        end function unhollerith

        !> s with each ' doubled.
        function doubled(s) result(r)
            character(*), intent(in) :: s
            character(:), allocatable :: r
            integer :: k
            r = ''
            do k = 1, len(s)
                r = r//s(k:k)
                if (s(k:k) == "'") r = r//"'"
            end do
        end function doubled

        function pad_to(t, w) result(r)
            character(*), intent(in) :: t
            integer, intent(in) :: w
            character(:), allocatable :: r
            r = t
            if (len(r) < w) r = r//repeat(' ', w - len(r))
        end function pad_to

        function pad(t, w) result(r)
            character(*), intent(in) :: t
            integer, intent(in) :: w
            character(:), allocatable :: r
            r = t
            if (len(r) < w) r = r//repeat(' ', w - len(r))
        end function pad
    end function fixed_to_free

    !> Whether fixed-form line s is a comment line (or blank).
    logical function fixed_comment(s) result(yes)
        character(*), intent(in) :: s
        character(:), allocatable :: b
        yes = .true.
        if (len_trim(s) == 0) return
        if (index('Cc*Dd!', s(1:1)) > 0) return
        if (len(s) > 6 .and. index(s(1:6), achar(9)) == 0) then
            if (len_trim(s(1:6)) == 0) then
                ! (Only a ! comment after blank columns 1-6.)
                b = adjustl(s(7:))
                if (b(1:1) == '!') return
            end if
        end if
        yes = .false.
    end function fixed_comment

    logical function word_char(c)
        character, intent(in) :: c
        word_char = (c >= 'a' .and. c <= 'z') .or. (c >= 'A' .and. c <= 'Z') .or. (c >= '0' .and. c <= '9') .or. &
                    c == '_' .or. c == '.'
    end function word_char

    !> Statement text t (from a line that starts with quote q0 open) with the
    !> blanks between two digits of a number removed: blanks are not
    !> significant in fixed form, and old code groups digits, as in
    !> 3.14159 26535 89793D0. Not in character literals or a ! comment, nor
    !> after digits that end a name (X1 2 is left to be an error).
    function joined_digits(t, q0) result(r)
        character(*), intent(in) :: t
        character(1), intent(in) :: q0
        character(:), allocatable :: r
        character(1) :: q
        integer :: i, j, k
        logical :: numeric
        r = ''
        q = q0
        i = 1
        do while (i <= len(t))
            if (q /= ' ') then
                if (t(i:i) == q) q = ' '
            else if (t(i:i) == '"' .or. t(i:i) == "'") then
                q = t(i:i)
            else if (t(i:i) == '!') then
                r = r//t(i:)
                return
            else if (t(i:i) == ' ' .and. len(r) > 0) then
                j = i
                do while (j <= len(t))
                    if (t(j:j) /= ' ') exit
                    j = j + 1
                end do
                ! (A REAL's exponent letter or its sign and the digits after
                ! blanks, 0.7745966692E 00; the letters of an operator and
                ! its closing point, L .EQ .NA.)
                if (j <= len(t)) then
                    if (index('+-0123456789', t(j:j)) > 0 .and. exponent_end(r)) then
                        i = j
                        cycle
                    end if
                    if (t(j:j) == '.' .and. operator_end(r)) then
                        i = j
                        cycle
                    end if
                end if
                if (is_digit(r(len(r):len(r)))) then
                    ! (The digits and points before: a number if what comes
                    ! before them is not part of a name.)
                    k = len(r)
                    do while (k > 1)
                        if (.not. is_digit(r(k - 1:k - 1)) .and. r(k - 1:k - 1) /= '.') exit
                        k = k - 1
                    end do
                    numeric = .true.
                    if (k > 1) numeric = .not. word_char(r(k - 1:k - 1)) .or. r(k - 1:k - 1) == '.'
                    j = i
                    do while (j <= len(t))
                        if (t(j:j) /= ' ') exit
                        j = j + 1
                    end do
                    if (numeric .and. j <= len(t)) then
                        if (is_digit(t(j:j))) then
                            i = j
                            cycle
                        end if
                        ! (The exponent of a REAL, ... 007 D+2, after a number
                        ! with a point: not DO 10 D1 = ...)
                        if (index(r(k:), '.') > 0 .and. index('dDeEqQ', t(j:j)) > 0 .and. j < len(t)) then
                            if (index('+-0123456789', t(j + 1:j + 1)) > 0) then
                                i = j
                                cycle
                            end if
                        end if
                    end if
                end if
            end if
            r = r//t(i:i)
            i = i + 1
        end do
    end function joined_digits

    logical function is_digit(c)
        character, intent(in) :: c
        is_digit = c >= '0' .and. c <= '9'
    end function is_digit

    !> Where the number that ends t, cut off after its exponent letter or the
    !> sign that follows it (1.5E, 2.D-), begins: 0 if t does not end so. The
    !> number has a point or begins after something not part of a name.
    integer function partial_real(t) result(k)
        character(*), intent(in) :: t
        integer :: j, points
        logical :: digits
        k = 0
        j = len(t)
        if (j < 2) return
        if (index('+-', t(j:j)) > 0) j = j - 1
        if (j < 2) return
        if (index('dDeEqQ', t(j:j)) == 0) return
        j = j - 1
        points = 0
        digits = .false.
        do while (j >= 1)
            if (is_digit(t(j:j))) then
                digits = .true.
            else if (t(j:j) == '.' .and. points == 0) then
                points = 1
            else
                exit
            end if
            j = j - 1
        end do
        if (.not. digits) return
        if (j >= 1) then
            if (word_char(t(j:j))) return
        end if
        k = j + 1
    end function partial_real

    !> Whether t ends with a number cut off after its exponent letter or the
    !> sign after it.
    logical function exponent_end(t)
        character(*), intent(in) :: t
        exponent_end = partial_real(t) > 0
    end function exponent_end

    !> Whether t ends with a point and the letters of an operator, .EQ, .AND.
    logical function operator_end(t)
        character(*), intent(in) :: t
        integer :: j
        operator_end = .false.
        j = len(t)
        do while (j >= 1)
            if (.not. ((t(j:j) >= 'a' .and. t(j:j) <= 'z') .or. (t(j:j) >= 'A' .and. t(j:j) <= 'Z'))) exit
            j = j - 1
        end do
        if (j < 1 .or. j == len(t)) return
        if (t(j:j) /= '.') return
        select case (lower(t(j + 1:)))
        case ('eq', 'ne', 'lt', 'le', 'gt', 'ge', 'and', 'or', 'not', 'eqv', 'neqv')
            operator_end = .true.
        end select
    end function operator_end

    !> t in lower case.
    function lower(t) result(r)
        character(*), intent(in) :: t
        character(len(t)) :: r
        integer :: i
        r = t
        do i = 1, len(t)
            if (r(i:i) >= 'A' .and. r(i:i) <= 'Z') r(i:i) = achar(iachar(r(i:i)) + 32)
        end do
    end function lower

    !> The quote open at the end of t (' ' for none), starting with q open.
    function end_quote(t, q0) result(q)
        character(*), intent(in) :: t
        character(1), intent(in) :: q0
        character(1) :: q
        integer :: i
        q = q0
        do i = 1, len(t)
            if (q /= ' ') then
                if (t(i:i) == q) q = ' '
            else if (t(i:i) == '"' .or. t(i:i) == "'") then
                q = t(i:i)
            else if (t(i:i) == '!') then
                return
            end if
        end do
    end function end_quote

    !> Where the ! comment of line t begins (0 for none), from column 7 (the
    !> line starting with quote q0 open).
    integer function comment_start(t, q0) result(k)
        character(*), intent(in) :: t
        character(1), intent(in) :: q0
        character(1) :: q
        integer :: i
        k = 0
        q = q0
        do i = 7, len(t)
            if (q /= ' ') then
                if (t(i:i) == q) q = ' '
            else if (t(i:i) == '"' .or. t(i:i) == "'") then
                q = t(i:i)
            else if (t(i:i) == '!') then
                k = i
                return
            end if
        end do
    end function comment_start

end module sf_fixed
