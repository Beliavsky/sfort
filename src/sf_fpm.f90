! SPDX-License-Identifier: MIT
!> A reader for fpm.toml, the manifest of an fpm package: the TOML that fpm
!> manifests use (tables, arrays of tables, dotted keys, strings, booleans,
!> numbers, arrays and inline tables). Each value becomes an entry: its table
!> ("" for the top, "executable", "preprocess.cpp", ...), the number of the
!> table in an array of tables ([[test]]: 1, 2, ...; 0 otherwise), its key
!> relative to the table, with the keys of inline tables joined by dots
!> ("minpack.git"), and its value: a string, or for an array its elements
!> separated by achar(1).
module sf_fpm
    use sf_base
    implicit none
    private
    public :: toml_entry_t, toml_read, toml_get, toml_count, toml_keys, toml_has_table, ARRAY_SEP

    character(1), parameter :: ARRAY_SEP = achar(1)

    type :: toml_entry_t
        character(:), allocatable :: table, key, value
        integer :: idx = 0
    end type toml_entry_t

    type :: str_t
        character(:), allocatable :: s
    end type str_t

contains

    !> The entries of the manifest at path (n of them).
    subroutine toml_read(path, e, n)
        character(*), intent(in) :: path
        type(toml_entry_t), allocatable, intent(out) :: e(:)
        integer, intent(out) :: n
        character(:), allocatable :: text, ln, table, key, stmt
        type(str_t), allocatable :: arrays(:)
        integer, allocatable :: counts(:)
        integer :: i, j, lineno, idx, k, start_line, u, ios, sz
        logical :: exists
        inquire (file=path, exist=exists, size=sz)
        if (.not. exists) then
            write (error_unit_(), '(a)') 'sfort: --fpm: cannot find '//path
            call quit(EXIT_SOURCE_ERROR)
        end if
        allocate (character(max(sz, 0)) :: text)
        if (sz > 0) then
            open (newunit=u, file=path, access='stream', form='unformatted', action='read', iostat=ios)
            read (u, iostat=ios) text
            close (u)
        end if
        n = 0
        allocate (e(32), arrays(0), counts(0))
        table = ''
        idx = 0
        lineno = 0
        i = 1
        stmt = ''
        start_line = 0
        do while (i <= len(text))
            j = index(text(i:), achar(10))
            if (j == 0) j = len(text) - i + 2
            ln = text(i:i + j - 2)
            i = i + j
            lineno = lineno + 1
            if (len(ln) > 0) then
                if (ln(len(ln):len(ln)) == achar(13)) ln = ln(1:len(ln) - 1)
            end if
            if (len(stmt) == 0) then
                start_line = lineno
                stmt = strip_comment(ln)
            else
                stmt = stmt//achar(10)//strip_comment(ln)
            end if
            ! (A value continued on the next lines: an open array, inline
            ! table or multi-line string.)
            if (open_value(stmt)) cycle
            stmt = trim(adjustl(stmt))
            if (len(stmt) == 0) then
                stmt = ''
                cycle
            end if
            if (stmt(1:1) == '[') then
                if (len(stmt) >= 4 .and. stmt(1:2) == '[[') then
                    k = index(stmt, ']]')
                    if (k == 0) call bad('missing "]]"')
                    table = unquote_key(stmt(3:k - 1))
                    do k = 1, size(arrays)
                        if (arrays(k)%s == table) exit
                    end do
                    if (k > size(arrays)) then
                        arrays = [arrays, str_t(table)]
                        counts = [counts, 0]
                    end if
                    counts(k) = counts(k) + 1
                    idx = counts(k)
                else
                    k = index(stmt, ']')
                    if (k == 0) call bad('missing "]"')
                    table = unquote_key(stmt(2:k - 1))
                    idx = 0
                    ! ([a.b] inside an array of tables [[a]]: its last one.)
                    do k = 1, size(arrays)
                        if (index(table, arrays(k)%s//'.') == 1) idx = counts(k)
                    end do
                end if
                stmt = ''
                cycle
            end if
            k = index(stmt, '=')
            if (k == 0) call bad('expected "key = value"')
            key = unquote_key(stmt(1:k - 1))
            call value(adjustl(stmt(k + 1:)), key)
            stmt = ''
        end do
    contains
        subroutine bad(msg)
            character(*), intent(in) :: msg
            write (error_unit_(), '(a)') path//':'//int_str(int(start_line, kind=i8))//': error: '//msg
            call quit(EXIT_SOURCE_ERROR)
        end subroutine bad

        subroutine add(key, v)
            character(*), intent(in) :: key, v
            type(toml_entry_t), allocatable :: tmp(:)
            if (n == size(e)) then
                allocate (tmp(2*n))
                tmp(1:n) = e(1:n)
                call move_alloc(tmp, e)
            end if
            n = n + 1
            e(n)%table = table
            e(n)%idx = idx
            e(n)%key = key
            e(n)%value = v
        end subroutine add

        !> The value v of key: an inline table adds an entry for each of its
        !> keys.
        recursive subroutine value(v, key)
            character(*), intent(in) :: v, key
            character(:), allocatable :: s, items, part
            integer :: p, q
            s = trim(v)
            if (len(s) == 0) call bad('a value is missing after "'//key//' ="')
            select case (s(1:1))
            case ('{')
                if (s(len(s):len(s)) /= '}') call bad('missing "}"')
                items = s(2:len(s) - 1)
                ! (An empty one, cpp = {}, is there all the same.)
                if (len_trim(items) == 0) call add(key, '')
                p = 1
                do while (p <= len(items))
                    q = item_end(items, p)
                    part = trim(adjustl(items(p:q - 1)))
                    p = q + 1
                    if (len(part) == 0) cycle
                    q = index(part, '=')
                    if (q == 0) call bad('expected "key = value" in an inline table')
                    call value(adjustl(part(q + 1:)), key//'.'//unquote_key(part(1:q - 1)))
                end do
            case ('[')
                if (s(len(s):len(s)) /= ']') call bad('missing "]"')
                items = s(2:len(s) - 1)
                s = ''
                p = 1
                do while (p <= len(items))
                    q = item_end(items, p)
                    part = trim(adjustl(items(p:q - 1)))
                    p = q + 1
                    if (len(part) == 0) cycle
                    if (len(s) > 0) s = s//ARRAY_SEP
                    s = s//scalar(part)
                end do
                call add(key, s)
            case default
                call add(key, scalar(s))
            end select
        end subroutine value

        !> A string (its text), or a boolean or number (as written).
        function scalar(t) result(r)
            character(*), intent(in) :: t
            character(:), allocatable :: r
            integer :: k
            if (len(t) >= 6) then
                if (t(1:3) == '"""' .or. t(1:3) == "'''") then
                    r = t(4:len(t) - 3)
                    if (len(r) > 0) then
                        if (r(1:1) == achar(10)) r = r(2:)
                    end if
                    return
                end if
            end if
            if (t(1:1) == "'") then
                k = index(t(2:), "'")
                if (k == 0) call bad('missing "''"')
                r = t(2:k)
                return
            end if
            if (t(1:1) == '"') then
                r = ''
                k = 2
                do while (k <= len(t))
                    if (t(k:k) == '"') return
                    if (t(k:k) == '\' .and. k < len(t)) then
                        k = k + 1
                        select case (t(k:k))
                        case ('n'); r = r//achar(10)
                        case ('t'); r = r//achar(9)
                        case default; r = r//t(k:k)
                        end select
                    else
                        r = r//t(k:k)
                    end if
                    k = k + 1
                end do
                call bad('missing ''"''')
            end if
            r = trim(t)
        end function scalar
    end subroutine toml_read

    function error_unit_() result(u)
        integer :: u
        u = 0
    end function error_unit_

    !> Where the item of a list (array or inline table) starting at p ends:
    !> at its top-level comma, or past the end.
    integer function item_end(s, p) result(q)
        character(*), intent(in) :: s
        integer, intent(in) :: p
        integer :: lev
        character(1) :: quote
        lev = 0
        quote = ' '
        q = p
        do while (q <= len(s))
            if (quote /= ' ') then
                if (s(q:q) == quote) quote = ' '
            else
                select case (s(q:q))
                case ('"', "'")
                    quote = s(q:q)
                case ('[', '{')
                    lev = lev + 1
                case (']', '}')
                    lev = lev - 1
                case (',')
                    if (lev == 0) return
                end select
            end if
            q = q + 1
        end do
    end function item_end

    !> Whether statement s has a value not finished yet.
    logical function open_value(s)
        character(*), intent(in) :: s
        integer :: k, lev, eq
        character(1) :: quote
        open_value = .false.
        eq = index(s, '=')
        if (eq == 0) return
        k = verify(s(eq + 1:), ' ')
        if (k == 0) return
        k = eq + k
        if (len(s) - k >= 2) then
            if (s(k:k + 2) == '"""' .or. s(k:k + 2) == "'''") then
                open_value = index(s(k + 3:), s(k:k + 2)) == 0
                return
            end if
        end if
        lev = 0
        quote = ' '
        do k = k, len(s)
            if (quote /= ' ') then
                if (s(k:k) == quote) quote = ' '
            else
                select case (s(k:k))
                case ('"', "'")
                    quote = s(k:k)
                case ('[', '{')
                    lev = lev + 1
                case (']', '}')
                    lev = lev - 1
                end select
            end if
        end do
        open_value = lev > 0
    end function open_value

    !> Line s without its comment (# outside strings).
    function strip_comment(s) result(r)
        character(*), intent(in) :: s
        character(:), allocatable :: r
        character(1) :: quote
        integer :: k
        quote = ' '
        do k = 1, len(s)
            if (quote /= ' ') then
                if (s(k:k) == quote) quote = ' '
            else if (s(k:k) == '"' .or. s(k:k) == "'") then
                quote = s(k:k)
            else if (s(k:k) == '#') then
                r = s(1:k - 1)
                return
            end if
        end do
        r = s
    end function strip_comment

    !> A key as written (a.b, "a".b) with its parts unquoted.
    function unquote_key(t) result(r)
        character(*), intent(in) :: t
        character(:), allocatable :: r
        integer :: k
        r = ''
        do k = 1, len(t)
            if (t(k:k) == '"' .or. t(k:k) == "'" .or. t(k:k) == ' ' .or. t(k:k) == achar(9)) cycle
            r = r//t(k:k)
        end do
    end function unquote_key

    !> The value of key in table (array element idx), or default.
    function toml_get(e, n, table, idx, key, default) result(v)
        type(toml_entry_t), intent(in) :: e(:)
        integer, intent(in) :: n, idx
        character(*), intent(in) :: table, key, default
        character(:), allocatable :: v
        integer :: k
        v = default
        do k = 1, n
            if (e(k)%table == table .and. e(k)%idx == idx .and. e(k)%key == key) v = e(k)%value
        end do
    end function toml_get

    !> The number of tables of the array of tables [[table]].
    integer function toml_count(e, n, table) result(c)
        type(toml_entry_t), intent(in) :: e(:)
        integer, intent(in) :: n
        character(*), intent(in) :: table
        integer :: k
        c = 0
        do k = 1, n
            if (e(k)%table == table) c = max(c, e(k)%idx)
        end do
    end function toml_count

    !> Whether there is a table [table] (or a key of the form table.x at the
    !> top, or in a table that table is inside).
    logical function toml_has_table(e, n, table) result(yes)
        type(toml_entry_t), intent(in) :: e(:)
        integer, intent(in) :: n
        character(*), intent(in) :: table
        integer :: k
        yes = .false.
        do k = 1, n
            if (e(k)%table == table .or. index(e(k)%table, table//'.') == 1) yes = .true.
            if (index(e(k)%table//'.'//e(k)%key//'.', table//'.') == 1) yes = .true.
            if (e(k)%table == '' .and. index(e(k)%key//'.', table//'.') == 1) yes = .true.
        end do
    end function toml_has_table

    !> The first parts of the keys of [table], each once (the names of the
    !> dependencies in [dependencies]).
    subroutine toml_keys(e, n, table, names, count)
        type(toml_entry_t), intent(in) :: e(:)
        integer, intent(in) :: n
        character(*), intent(in) :: table
        character(len=256), intent(out) :: names(:)
        integer, intent(out) :: count
        character(:), allocatable :: nm
        integer :: k, d, q
        count = 0
        do k = 1, n
            if (e(k)%table /= table) cycle
            d = index(e(k)%key, '.')
            if (d == 0) d = len(e(k)%key) + 1
            nm = e(k)%key(1:d - 1)
            do q = 1, count
                if (names(q) == nm) exit
            end do
            if (q <= count) cycle
            if (count == size(names)) exit
            count = count + 1
            names(count) = nm
        end do
    end subroutine toml_keys

end module sf_fpm
