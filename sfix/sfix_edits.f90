!> sfix's edits of a source file: the file's lines as written, and the
!> changes the transformations propose to them, each at a line and column
!> of the original text. Edits come in groups (one DO loop, one
!> declaration), applied whole or not at all: a group is dropped when a
!> line it changes would no longer fit (in fixed form, past column 72,
!> where sequence numbers may follow).
module sfix_edits
    implicit none
    private
    public :: load_lines, nlines, line_text, is_fixed, new_group, add_edit, add_line_after, apply_edits, &
              drop_group, group_dropped, ngroups, group_what, eol, stmt_last_line, note, delete_lines

    !> A line of the source, as written (without its line ending).
    type :: line_t
        character(:), allocatable :: s
    end type line_t
    !> Replace del characters at column col of line with ins; or, with
    !> after, add the line ins after line (in the order added).
    type :: edit_t
        integer :: line = 0, col = 0, del = 0, group = 0
        character(:), allocatable :: ins
        logical :: after = .false.
    end type edit_t
    type(line_t), allocatable :: lines(:)
    type(edit_t), allocatable :: edits(:)
    integer :: nedits = 0
    !> By line: the group that deletes it (delete_lines), or 0.
    integer, allocatable :: gone(:)
    !> What each group does (for --verbose), and whether it was dropped.
    type(line_t), allocatable :: whats(:)
    logical, allocatable :: dropped(:)
    integer :: ngroups = 0
    logical :: is_fixed = .false.
    !> The line ending of the file (LF or CRLF, from its first line).
    character(:), allocatable :: eol
    !> The report (--verbose).
    character(:), allocatable :: note

contains

    !> Split text into lines; fixed form or not.
    subroutine load_lines(text, fixed)
        character(*), intent(in) :: text
        logical, intent(in) :: fixed
        integer :: i, j, n
        is_fixed = fixed
        eol = achar(10)
        i = index(text, achar(10))
        if (i > 1) then
            if (text(i - 1:i - 1) == achar(13)) eol = achar(13)//achar(10)
        end if
        n = 0
        do i = 1, len(text)
            if (text(i:i) == achar(10)) n = n + 1
        end do
        if (len(text) > 0) then
            if (text(len(text):len(text)) /= achar(10)) n = n + 1
        end if
        allocate (lines(n), edits(16), whats(16), dropped(16), gone(n))
        gone = 0
        n = 0
        i = 1
        do while (i <= len(text))
            j = index(text(i:), achar(10))
            if (j == 0) then
                j = len(text) + 1
            else
                j = i + j - 1
            end if
            n = n + 1
            lines(n)%s = text(i:j - 1)
            if (len(lines(n)%s) > 0) then
                if (lines(n)%s(len(lines(n)%s):) == achar(13)) lines(n)%s = lines(n)%s(1:len(lines(n)%s) - 1)
            end if
            i = j + 1
        end do
        note = ''
    end subroutine load_lines

    integer function nlines()
        nlines = 0
        if (allocated(lines)) nlines = size(lines)
    end function nlines

    !> Line k as written ('' past the end).
    function line_text(k) result(s)
        integer, intent(in) :: k
        character(:), allocatable :: s
        s = ''
        if (k >= 1 .and. k <= nlines()) s = lines(k)%s
    end function line_text

    !> A new group of edits, what saying what it does; its number.
    integer function new_group(what) result(g)
        character(*), intent(in) :: what
        type(line_t), allocatable :: tw(:)
        logical, allocatable :: td(:)
        if (ngroups == size(whats)) then
            allocate (tw(2*ngroups), td(2*ngroups))
            tw(1:ngroups) = whats
            td(1:ngroups) = dropped
            call move_alloc(tw, whats)
            call move_alloc(td, dropped)
        end if
        ngroups = ngroups + 1
        g = ngroups
        whats(g)%s = what
        dropped(g) = .false.
    end function new_group

    function group_what(g) result(s)
        integer, intent(in) :: g
        character(:), allocatable :: s
        s = whats(g)%s
    end function group_what

    logical function group_dropped(g)
        integer, intent(in) :: g
        group_dropped = dropped(g)
    end function group_dropped

    !> Drop group g, why saying why (for --verbose).
    subroutine drop_group(g, why)
        integer, intent(in) :: g
        character(*), intent(in) :: why
        if (dropped(g)) return
        dropped(g) = .true.
        whats(g)%s = whats(g)%s//': not done, '//why
    end subroutine drop_group

    subroutine push(e)
        type(edit_t), intent(in) :: e
        type(edit_t), allocatable :: t(:)
        if (nedits == size(edits)) then
            allocate (t(2*nedits))
            t(1:nedits) = edits(1:nedits)
            call move_alloc(t, edits)
        end if
        nedits = nedits + 1
        edits(nedits) = e
    end subroutine push

    !> In group g, replace del characters at column col of line with ins.
    subroutine add_edit(g, line, col, del, ins)
        integer, intent(in) :: g, line, col, del
        character(*), intent(in) :: ins
        call push(edit_t(line, col, del, g, ins, .false.))
    end subroutine add_edit

    !> In group g, delete lines first to last (with the lines added after
    !> them).
    subroutine delete_lines(g, first, last)
        integer, intent(in) :: g, first, last
        integer :: k
        do k = max(first, 1), min(last, nlines())
            gone(k) = g
        end do
    end subroutine delete_lines

    !> In group g, add the line s after line (after those added before).
    subroutine add_line_after(g, line, s)
        integer, intent(in) :: g, line
        character(*), intent(in) :: s
        call push(edit_t(line, 0, 0, g, s, .true.))
    end subroutine add_line_after

    !> The last line of the statement that starts on line k: in free form
    !> while a line ends with & (before any comment), in fixed form while
    !> the next noncomment line is a continuation.
    integer function stmt_last_line(k) result(last)
        integer, intent(in) :: k
        integer :: j
        character(:), allocatable :: t
        last = k
        if (is_fixed) then
            j = k + 1
            do while (j <= nlines())
                t = lines(j)%s
                if (comment_line(t)) then
                    j = j + 1
                    cycle
                end if
                if (len(t) < 6) exit
                if (t(6:6) == ' ' .or. t(6:6) == '0' .or. scan(t(1:5), achar(9)) > 0) exit
                last = j
                j = j + 1
            end do
        else
            do while (last <= nlines())
                t = trim(code_part(lines(last)%s))
                if (len(t) == 0) exit
                if (t(len(t):len(t)) /= '&') exit
                last = last + 1
                do while (last <= nlines())
                    if (len_trim(code_part(lines(last)%s)) > 0) exit
                    last = last + 1
                end do
            end do
            last = min(last, nlines())
        end if
    end function stmt_last_line

    logical function comment_line(t)
        character(*), intent(in) :: t
        character(len(t)) :: a
        comment_line = .true.
        if (len_trim(t) == 0) return
        if (scan(t(1:1), 'cC*!') > 0) return
        a = adjustl(t)
        if (a(1:1) == '!') return
        comment_line = .false.
    end function comment_line

    !> Free-form line t without its comment (a ! outside quotes).
    function code_part(t) result(r)
        character(*), intent(in) :: t
        character(:), allocatable :: r
        integer :: i
        character :: q
        q = ' '
        r = t
        do i = 1, len(t)
            if (q /= ' ') then
                if (t(i:i) == q) q = ' '
            else if (t(i:i) == '"' .or. t(i:i) == "'") then
                q = t(i:i)
            else if (t(i:i) == '!') then
                r = t(1:i - 1)
                return
            end if
        end do
    end function code_part

    !> The text with every group's edits that fit; groups whose lines do
    !> not fit are dropped (and the text made again without them).
    function apply_edits() result(text)
        character(:), allocatable :: text
        type(line_t), allocatable :: out(:)
        integer :: k, m, total
        logical :: again
        allocate (out(nlines()))
        do
            again = .false.
            do k = 1, nlines()
                out(k)%s = ''
                if (gone(k) > 0) then
                    if (.not. dropped(gone(k))) cycle
                end if
                out(k)%s = edited(k, again)//eol
            end do
            if (.not. again) exit
        end do
        ! (Joined in a buffer of the whole length, in time proportional to
        ! it.)
        total = 0
        do k = 1, nlines()
            total = total + len(out(k)%s)
        end do
        allocate (character(total) :: text)
        m = 0
        do k = 1, nlines()
            text(m + 1:m + len(out(k)%s)) = out(k)%s
            m = m + len(out(k)%s)
        end do
    end function apply_edits

    !> Line k with its edits (and the lines added after it), each line
    !> joined with eol; again set when a group had to be dropped.
    function edited(k, again) result(r)
        integer, intent(in) :: k
        logical, intent(inout) :: again
        character(:), allocatable :: r, s
        integer, allocatable :: idx(:)
        integer :: e, j, q, t, lim
        s = lines(k)%s
        ! (This line's edits, right to left.)
        allocate (idx(0))
        do e = 1, nedits
            if (edits(e)%line /= k .or. edits(e)%after) cycle
            if (dropped(edits(e)%group)) cycle
            idx = [idx, e]
        end do
        do j = 1, size(idx)
            do q = j + 1, size(idx)
                if (edits(idx(q))%col > edits(idx(j))%col) then
                    t = idx(j)
                    idx(j) = idx(q)
                    idx(q) = t
                end if
            end do
        end do
        if (size(idx) > 0) then
            if (is_fixed .and. scan(s, achar(9)) > 0) then
                ! (A tab moves the columns the lexer saw.)
                call drop_all('a tab on line '//itoa(k))
                r = lines(k)%s
                return
            end if
            do j = 1, size(idx)
                e = idx(j)
                if (edits(e)%col < 1 .or. edits(e)%col + edits(e)%del - 1 > len(s) .or. &
                    (j > 1 .and. edits(e)%col + edits(e)%del > edits(idx(max(j - 1, 1)))%col)) then
                    call drop_all('overlapping edits on line '//itoa(k))
                    r = lines(k)%s
                    return
                end if
                s = s(1:edits(e)%col - 1)//edits(e)%ins//s(edits(e)%col + edits(e)%del:)
            end do
            if (is_fixed) then
                if (.not. fit_fixed(lines(k)%s, s)) then
                    call drop_all('line '//itoa(k)//' would pass column 72')
                    r = lines(k)%s
                    return
                end if
            else
                lim = 132
                if (len_trim(s) > lim .and. len_trim(s) > len_trim(lines(k)%s)) then
                    call drop_all('line '//itoa(k)//' would pass column 132')
                    r = lines(k)%s
                    return
                end if
            end if
        end if
        r = s
        do e = 1, nedits
            if (edits(e)%line /= k .or. .not. edits(e)%after) cycle
            if (dropped(edits(e)%group)) cycle
            r = r//eol//edits(e)%ins
        end do
    contains
        subroutine drop_all(why)
            character(*), intent(in) :: why
            integer :: z
            do z = 1, size(idx)
                call drop_group(edits(idx(z))%group, why)
            end do
            again = .true.
        end subroutine drop_all
    end function edited

    !> Fixed-form line s, edited from o, fitted to the statement field of
    !> columns 1-72, and what follows column 72 in o (sequence numbers)
    !> kept in its columns; false where it cannot be.
    logical function fit_fixed(o, s) result(ok)
        character(*), intent(in) :: o
        character(:), allocatable, intent(inout) :: s
        character(:), allocatable :: tail
        ok = .true.
        if (len(o) <= 72) then
            if (len(s) > 72) then
                if (len_trim(s) > 72) then
                    ok = .false.
                    return
                end if
                s = s(1:72)
            end if
            return
        end if
        tail = o(73:)
        ! (The edited statement field is s without the tail.)
        if (len(s) < len(tail)) then
            ok = .false.
            return
        end if
        if (s(len(s) - len(tail) + 1:) /= tail) then
            ok = .false.
            return
        end if
        s = s(1:len(s) - len(tail))
        if (len(s) > 72) then
            if (len_trim(s) > 72) then
                ok = .false.
                return
            end if
            s = s(1:72)
        else
            s = s//repeat(' ', 72 - len(s))
        end if
        s = s//tail
    end function fit_fixed

    function itoa(i) result(s)
        integer, intent(in) :: i
        character(:), allocatable :: s
        character(len=12) :: b
        write (b, '(i0)') i
        s = trim(b)
    end function itoa
end module sfix_edits
