! SPDX-License-Identifier: MIT
!> Module files written by gfortran (.mod, format version 16): read, so that
!> a program can use a module compiled by gfortran whose source sfort does not
!> have. A .mod file is gzip-compressed text: a header line, then S-expressions,
!> of which the program uses three: the generic interfaces (section 2), the
!> symbols (section 6, records of six items: id, name, module, binding label,
!> namespace and a list with the rest) and the public names (section 7).
!>
!> The module becomes the source of a stub module of the same name, which
!> sfort compiles as a native module: its named constants with their values,
!> its derived types (of intrinsic-type components), its generic interfaces,
!> and each of its procedures with the declarations of its dummies and result
!> and no body. Calls of them go through wrappers in a library that uses the
!> real module (see sf_native); the name a wrapper calls (callname) is the
!> specific's own when it is public, else that of a generic that has it.
!> Procedures that cannot be written so (a kind sfort lacks, a derived type of
!> another module, a bound it cannot read) are left out.
module sf_modfile
    use, intrinsic :: iso_c_binding, only: c_long, c_char
    implicit none
    private
    public :: mod_stub, string_t

    type :: string_t
        character(:), allocatable :: s
    end type string_t

    interface
        integer(c_long) function c_gunzip_size(in, inlen) bind(c, name='sf_gunzip_size')
            import :: c_long, c_char
            character(kind=c_char), intent(in) :: in(*)
            integer(c_long), value :: inlen
        end function c_gunzip_size
        integer(c_long) function c_gunzip(in, inlen, out, outcap) bind(c, name='sf_gunzip')
            import :: c_long, c_char
            character(kind=c_char), intent(in) :: in(*)
            integer(c_long), value :: inlen, outcap
            character(kind=c_char), intent(out) :: out(*)
        end function c_gunzip
    end interface

    !> The S-expressions: by node, its kind (K_LIST, K_ATOM, K_STR), for an
    !> atom or string its text (first, last in txt), for a list its first
    !> child; and for each node its next sibling.
    integer, parameter :: K_LIST = 1, K_ATOM = 2, K_STR = 3
    character(:), allocatable :: txt
    integer, allocatable :: nkind(:), nfirst(:), nlast(:), nchild1(:), nnext(:)
    integer :: nn = 0

    ! The derived types the stub defines (lower-case names).
    type(string_t), allocatable :: stub_types(:)

    !> The symbol records, and by symbol id its record (0 for none).
    integer, allocatable :: rec_of(:), rid(:), rrest(:), rns(:)
    type(string_t), allocatable :: rname(:), rmod(:)
    integer :: nrec = 0

contains

    !> The stub source of the module file at path (ok false, and why, if it
    !> cannot be read), and for each procedure it has, its name and the name
    !> a wrapper calls.
    subroutine mod_stub(path, modname, src, specs, callnames, ok, why, only)
        character(*), intent(in) :: path, modname
        character(:), allocatable, intent(out) :: src, why
        type(string_t), allocatable, intent(out) :: specs(:), callnames(:)
        logical, intent(out) :: ok
        ! (The names the program uses, if it names them all in ONLY lists: the
        ! procedures and generics of others are left out, which makes the
        ! stub of a big module far smaller.)
        type(string_t), intent(in), optional :: only(:)
        character(:), allocatable :: raw, hdr, consts, types, ifaces, procs, publics, nl, d, p
        integer :: root, sec(8), j, k, g, q, gen_list, pub_list, rest, id
        type(string_t), allocatable :: pubnames(:), included(:)
        logical, allocatable :: done(:)
        nl = new_line('a')
        ok = .false.
        allocate (specs(0), callnames(0))
        src = ''
        why = ''
        call read_bytes(path, raw)
        if (len(raw) == 0) then
            why = 'cannot read '//path
            return
        end if
        if (.not. gunzip(raw, txt)) then
            why = path//' is not a gfortran module file (not gzip data)'
            return
        end if
        j = index(txt, new_line('a'))
        if (j == 0) then
            why = path//' is not a gfortran module file'
            return
        end if
        hdr = txt(1:j - 1)
        if (index(hdr, 'GFORTRAN module version') /= 1) then
            why = path//' is not a gfortran module file'
            return
        end if
        if (index(hdr, "'16'") == 0 .and. index(hdr, "'15'") == 0) then
            why = path//': '//hdr//'; sfort reads module files of versions 15 and 16 (gfortran 8 to 17)'
            return
        end if
        call parse(j + 1, root)
        ! The top-level items: the sections.
        k = 0
        q = nchild1(root)
        do while (q /= 0 .and. k < 8)
            k = k + 1
            sec(k) = q
            q = nnext(q)
        end do
        if (k < 8) then
            why = path//': unexpected contents'
            return
        end if
        call index_records(sec(7))
        gen_list = sec(3)
        pub_list = sec(8)
        ! The public names.
        allocate (pubnames(0))
        q = nchild1(pub_list)
        do while (q /= 0)
            ! (Through a variable: gfortran 17 fails on text_of(q) here.)
            p = text_of(q)
            pubnames = [pubnames, string_t(p)]
            q = nnext(nnext(nnext(q)))
        end do
        allocate (done(nrec), included(0))
        done = .false.
        consts = ''
        types = ''
        ifaces = ''
        procs = ''
        publics = ''
        ! The derived types first (those of other components before those
        ! that use them: repeated until no more can be written), so that the
        ! procedures can tell which they can use.
        if (allocated(stub_types)) deallocate (stub_types)
        allocate (stub_types(0))
        do
            q = size(stub_types)
            do j = 1, size(pubnames)
                id = public_id(pubnames(j)%s)
                if (id <= 0 .or. id > size(rec_of)) cycle
                k = rec_of(id)
                if (k == 0) cycle
                if (flavor(rrest(k)) /= 'DERIVED' .or. rmod(k)%s /= modname) cycle
                ! (Through a variable: gfortran 17 fails on lower(...) here.)
                p = pubnames(j)%s
                p = lower(p)
                if (stub_has_type(p)) cycle
                d = type_def(k, p)
                if (len(d) == 0) cycle
                types = types//d
                publics = add_public(publics, p)
                stub_types = [stub_types, string_t(p)]
            end do
            if (size(stub_types) == q) exit
        end do
        ! Named constants among the public names, and procedures that are
        ! not specifics of a generic.
        do j = 1, size(pubnames)
            id = public_id(pubnames(j)%s)
            if (id == 0) cycle
            k = rec_of(id)
            if (k == 0) cycle
            rest = rrest(k)
            select case (flavor(rest))
            case ('PARAMETER')
                d = constant_decl(k, pubnames(j)%s)
                if (len(d) > 0) then
                    consts = consts//'    '//d//nl
                    publics = add_public(publics, pubnames(j)%s)
                end if
            case ('DERIVED')
                continue
            case ('PROCEDURE')
                if (rmod(k)%s /= modname) cycle
                if (.not. wanted(pubnames(j)%s)) cycle
                p = procedure_text(k, pubnames(j)%s)
                if (len(p) > 0) then
                    procs = procs//p
                    publics = add_public(publics, pubnames(j)%s)
                    specs = [specs, string_t(pubnames(j)%s)]
                    callnames = [callnames, string_t(pubnames(j)%s)]
                end if
                done(k) = .true.
            end select
        end do
        ! The generic interfaces, with the specifics that can be written.
        g = nchild1(gen_list)
        do while (g /= 0)
            call one_generic(g)
            g = nnext(g)
        end do
        src = '!$sfort native'//nl//'module '//modname//nl//'    implicit none'//nl//'    private'//nl
        if (len(publics) > 0) src = src//wrapped('    public :: '//publics)
        src = src//consts//types//ifaces//'contains'//nl//procs//'end module '//modname//nl
        ok = .true.
    contains
        !> For mod_stub: generic name gn of the module file (not an operator or
        !> assignment, nor an intrinsic module's): an INTERFACE block of its
        !> specific procedures in the stub.
        subroutine one_generic(gn)
            integer, intent(in) :: gn
            character(:), allocatable :: gname, list, pt
            integer :: c, sid, sk
            c = nchild1(gn)
            gname = text_of(c)
            ! (Section 2 has the module's public generic names; a type's own
            ! name there is its structure constructor.)
            if (index(gname, 'operator') == 1 .or. index(gname, 'assign') == 1 .or. index(gname, '(') > 0) return
            if (index(gname, '__') == 1) return
            if (.not. wanted(gname)) return
            c = nnext(nnext(c))
            list = ''
            do while (c /= 0)
                sid = int_of(c)
                c = nnext(c)
                if (sid <= 0 .or. sid > size(rec_of)) cycle
                sk = rec_of(sid)
                if (sk == 0) cycle
                if (flavor(rrest(sk)) /= 'PROCEDURE') cycle
                ! (Not those of intrinsic modules, such as IEEE_IS_NAN's.)
                if (rmod(sk)%s(1:min(1, len(rmod(sk)%s))) == '(' .or. rname(sk)%s(1:min(1, len(rname(sk)%s))) == '_') cycle
                if (.not. done(sk)) then
                    pt = procedure_text(sk, rname(sk)%s)
                    done(sk) = .true.
                    if (len(pt) == 0) cycle
                    procs = procs//pt
                    specs = [specs, string_t(rname(sk)%s)]
                    if (public_id_index(rname(sk)%s) > 0) then
                        callnames = [callnames, string_t(rname(sk)%s)]
                    else
                        callnames = [callnames, string_t(gname)]
                    end if
                    included = [included, string_t(rname(sk)%s)]
                else if (.not. was_included(rname(sk)%s)) then
                    cycle
                end if
                if (len(list) > 0) list = list//', '
                list = list//rname(sk)%s
            end do
            if (len(list) == 0) return
            ifaces = ifaces//'    interface '//gname//nl//'        module procedure '//list//nl// &
                     '    end interface '//gname//nl
            publics = add_public(publics, gname)
        end subroutine one_generic

        !> A long line, broken after commas into continued lines.
        function wrapped(line) result(r)
            character(*), intent(in) :: line
            character(:), allocatable :: r
            integer :: st, k2, cut
            r = ''
            st = 1
            do while (len(line) - st + 1 > 100)
                cut = 0
                do k2 = st + 90, st + 20, -1
                    if (line(k2:k2) == ',') then
                        cut = k2
                        exit
                    end if
                end do
                if (cut == 0) exit
                r = r//line(st:cut)//' &'//nl//'        '
                st = cut + 2
            end do
            r = r//line(st:)//nl
        end function wrapped

        logical function wanted(nm)
            character(*), intent(in) :: nm
            integer :: q2
            character(:), allocatable :: ln
            wanted = .true.
            if (.not. present(only)) return
            ln = lower(nm)
            wanted = .false.
            do q2 = 1, size(only)
                if (only(q2)%s == ln) wanted = .true.
            end do
        end function wanted

        logical function was_included(nm)
            character(*), intent(in) :: nm
            integer :: q2
            was_included = .false.
            do q2 = 1, size(specs)
                if (specs(q2)%s == nm) was_included = .true.
            end do
        end function was_included

        !> The symbol id of public name nm (0 if none).
        integer function public_id(nm) result(r)
            character(*), intent(in) :: nm
            integer :: q2
            character(:), allocatable :: t2
            r = 0
            q2 = nchild1(pub_list)
            do while (q2 /= 0)
                t2 = text_of(q2)
                if (t2 == nm) then
                    r = int_of(nnext(nnext(q2)))
                    return
                end if
                q2 = nnext(nnext(nnext(q2)))
            end do
        end function public_id

        integer function public_id_index(nm) result(r)
            character(*), intent(in) :: nm
            integer :: q2
            r = 0
            do q2 = 1, size(pubnames)
                if (pubnames(q2)%s == nm) r = q2
            end do
        end function public_id_index

        function add_public(list, nm) result(r)
            character(*), intent(in) :: list, nm
            character(:), allocatable :: r
            if (index(','//list//',', ','//lower(nm)//',') > 0 .or. &
                index(list, ' '//lower(nm)//',') > 0) then
                r = list
                return
            end if
            if (len(list) == 0) then
                r = lower(nm)
            else
                r = list//', '//lower(nm)
            end if
        end function add_public
    end subroutine mod_stub

    ! ------------------------------------------------------------------ reading
    subroutine read_bytes(path, raw)
        character(*), intent(in) :: path
        character(:), allocatable, intent(out) :: raw
        integer :: u, ios, sz
        raw = ''
        open (newunit=u, file=path, access='stream', form='unformatted', status='old', action='read', iostat=ios)
        if (ios /= 0) return
        inquire (unit=u, size=sz)
        if (sz > 0) then
            deallocate (raw)
            allocate (character(sz) :: raw)
            read (u, iostat=ios) raw
            if (ios /= 0) raw = ''
        end if
        close (u)
    end subroutine read_bytes

    logical function gunzip(raw, out) result(ok)
        character(*), intent(in) :: raw
        character(:), allocatable, intent(out) :: out
        integer(c_long) :: n, got
        character(kind=c_char), allocatable :: inb(:), outb(:)
        integer :: i
        ok = .false.
        allocate (inb(len(raw)))
        do i = 1, len(raw)
            inb(i) = raw(i:i)
        end do
        n = c_gunzip_size(inb, int(len(raw), kind=c_long))
        if (n < 0) return
        allocate (outb(max(n, 1_c_long)))
        got = c_gunzip(inb, int(len(raw), kind=c_long), outb, n)
        if (got /= n) return
        allocate (character(n) :: out)
        do i = 1, int(n)
            out(i:i) = outb(i)
        end do
        ok = .true.
    end function gunzip

    !> The S-expressions of txt from position start: root, a list of them.
    subroutine parse(start, root)
        integer, intent(in) :: start
        integer, intent(out) :: root
        integer :: i, n, j, stack(256), last(256), depth, x
        character(1) :: c
        nn = 0
        ! (Each module file afresh.)
        if (allocated(nkind)) deallocate (nkind, nfirst, nlast, nchild1, nnext)
        allocate (nkind(1024), nfirst(1024), nlast(1024), nchild1(1024), nnext(1024))
        root = new_node(K_LIST, 0, 0)
        depth = 1
        stack(1) = root
        last(1) = 0
        n = len(txt)
        i = start
        do while (i <= n)
            c = txt(i:i)
            if (c == '(') then
                x = new_node(K_LIST, 0, 0)
                call link(x)
                depth = depth + 1
                stack(depth) = x
                last(depth) = 0
                i = i + 1
            else if (c == ')') then
                depth = max(depth - 1, 1)
                i = i + 1
            else if (c == "'") then
                ! A string, '' for a quote inside it.
                j = i + 1
                do while (j <= n)
                    if (txt(j:j) == "'") then
                        if (j < n) then
                            if (txt(j + 1:j + 1) == "'") then
                                j = j + 2
                                cycle
                            end if
                        end if
                        exit
                    end if
                    j = j + 1
                end do
                x = new_node(K_STR, i + 1, j - 1)
                call link(x)
                i = j + 1
            else if (c == ' ' .or. c == achar(10) .or. c == achar(13) .or. c == achar(9)) then
                i = i + 1
            else
                j = i
                do while (j <= n)
                    if (index(" ()'"//achar(10)//achar(13)//achar(9), txt(j:j)) > 0) exit
                    j = j + 1
                end do
                x = new_node(K_ATOM, i, j - 1)
                call link(x)
                i = j
            end if
        end do
    contains
        subroutine link(y)
            integer, intent(in) :: y
            if (last(depth) == 0) then
                nchild1(stack(depth)) = y
            else
                nnext(last(depth)) = y
            end if
            last(depth) = y
        end subroutine link
    end subroutine parse

    integer function new_node(kind, first, lst) result(x)
        integer, intent(in) :: kind, first, lst
        if (nn == size(nkind)) then
            call grow(nkind)
            call grow(nfirst)
            call grow(nlast)
            call grow(nchild1)
            call grow(nnext)
        end if
        nn = nn + 1
        x = nn
        nkind(x) = kind
        nfirst(x) = first
        nlast(x) = lst
        nchild1(x) = 0
        nnext(x) = 0
    contains
        subroutine grow(a)
            integer, allocatable, intent(inout) :: a(:)
            integer, allocatable :: b(:)
            allocate (b(2*size(a)))
            b(1:size(a)) = a
            call move_alloc(b, a)
        end subroutine grow
    end function new_node

    !> The text of an atom or string (a string's '' as ').
    function text_of(x) result(s)
        integer, intent(in) :: x
        character(:), allocatable :: s
        integer :: k
        s = ''
        if (x == 0) return
        if (nkind(x) == K_LIST) return
        if (nkind(x) /= K_STR) then
            s = txt(nfirst(x):nlast(x))
            return
        end if
        k = nfirst(x)
        do while (k <= nlast(x))
            s = s//txt(k:k)
            if (txt(k:k) == "'") k = k + 1
            k = k + 1
        end do
    end function text_of

    integer function int_of(x) result(v)
        integer, intent(in) :: x
        integer :: ios
        v = 0
        if (x == 0) return
        if (nkind(x) == K_LIST) return
        read (txt(nfirst(x):nlast(x)), *, iostat=ios) v
        if (ios /= 0) v = 0
    end function int_of

    !> Child i (1-based) of list x, or 0.
    integer function child(x, i) result(c)
        integer, intent(in) :: x, i
        integer :: k
        c = 0
        if (x == 0) return
        if (nkind(x) /= K_LIST) return
        c = nchild1(x)
        do k = 2, i
            if (c == 0) return
            c = nnext(c)
        end do
    end function child

    integer function nchildren(x) result(n)
        integer, intent(in) :: x
        integer :: c
        n = 0
        if (x == 0) return
        if (nkind(x) /= K_LIST) return
        c = nchild1(x)
        do while (c /= 0)
            n = n + 1
            c = nnext(c)
        end do
    end function nchildren

    !> Whether list x has the atom a among its children.
    logical function has_atom(x, a) result(yes)
        integer, intent(in) :: x
        character(*), intent(in) :: a
        integer :: c
        yes = .false.
        if (x == 0) return
        c = nchild1(x)
        do while (c /= 0)
            if (nkind(c) == K_ATOM) then
                if (txt(nfirst(c):nlast(c)) == a) then
                    yes = .true.
                    return
                end if
            end if
            c = nnext(c)
        end do
    end function has_atom

    !> For mod_stub: index the symbol records of the module file (their ids,
    !> names and modules), so that a symbol can be found by its id.
    subroutine index_records(symbols)
        integer, intent(in) :: symbols
        integer :: c, k, maxid, id
        nrec = 0
        k = nchildren(symbols)/6
        if (allocated(rid)) deallocate (rid, rrest, rns, rname, rmod, rec_of)
        allocate (rid(k), rrest(k), rns(k), rname(k), rmod(k))
        maxid = 0
        c = nchild1(symbols)
        do while (c /= 0)
            nrec = nrec + 1
            id = int_of(c)
            rid(nrec) = id
            maxid = max(maxid, id)
            c = nnext(c)
            rname(nrec)%s = text_of(c)
            c = nnext(c)
            rmod(nrec)%s = text_of(c)
            c = nnext(c)
            c = nnext(c)
            rns(nrec) = int_of(c)
            c = nnext(c)
            rrest(nrec) = c
            c = nnext(c)
            if (nrec == k) exit
        end do
        allocate (rec_of(max(maxid, 1)))
        rec_of = 0
        do k = 1, nrec
            if (rid(k) > 0) rec_of(rid(k)) = k
        end do
    end subroutine index_records

    !> The flavor of a symbol's rest list: PARAMETER, PROCEDURE, ...
    function flavor(rest) result(f)
        integer, intent(in) :: rest
        character(:), allocatable :: f
        f = text_of(child(child(rest, 1), 1))
    end function flavor

    ! ------------------------------------------------------------------ writing
    !> A type spec (TYPE KIND ... CHARACTER (len)) as Fortran; '' if sfort
    !> cannot have it.
    function type_text(ts, ns) result(s)
        integer, intent(in) :: ts, ns
        character(:), allocatable :: s, t, k, l
        integer :: cl, dk
        s = ''
        t = text_of(child(ts, 1))
        k = text_of(child(ts, 2))
        select case (t)
        case ('INTEGER')
            if (k /= '4' .and. k /= '8') return
            s = 'integer('//k//')'
        case ('REAL')
            if (k /= '4' .and. k /= '8') return
            s = 'real('//k//')'
        case ('COMPLEX')
            if (k /= '4' .and. k /= '8') return
            s = 'complex('//k//')'
        case ('LOGICAL')
            s = 'logical('//k//')'
        case ('CHARACTER')
            if (k /= '1') return
            cl = child(child(ts, 7), 1)
            ! (An empty length, (), is assumed: len=*.)
            if (cl == 0) then
                s = 'character(len=*)'
            else if (nkind(cl) == K_LIST .and. nchild1(cl) == 0) then
                s = 'character(len=*)'
            else
                l = expr_text(cl, ns)
                if (len(l) == 0) return
                s = 'character(len='//l//')'
            end if
        case ('DERIVED')
            ! (Only a type the stub defines.)
            dk = int_of(child(ts, 2))
            if (dk <= 0 .or. dk > size(rec_of)) return
            if (rec_of(dk) == 0) return
            if (.not. stub_has_type(lower(rname(rec_of(dk))%s))) return
            s = 'type('//lower(rname(rec_of(dk))%s)//')'
        end select
    end function type_text

    !> An expression of a bound or length, as Fortran ('' if not one sfort
    !> writes): constants, dummies, + - * / and intrinsic calls.
    recursive function expr_text(e, ns) result(s)
        integer, intent(in) :: e, ns
        character(:), allocatable :: s, a1, a2, op, fname, args
        integer :: id, c, arg
        s = ''
        if (e == 0) return
        select case (text_of(child(e, 1)))
        case ('CONSTANT')
            select case (text_of(child(child(e, 2), 1)))
            case ('INTEGER')
                s = text_of(child(e, 4))
            case ('LOGICAL')
                s = merge('.false.', '.true. ', text_of(child(e, 4)) == '0')
                s = trim(s)
            end select
        case ('VARIABLE')
            id = int_of(child(e, 4))
            if (id <= 0 .or. id > size(rec_of)) return
            if (rec_of(id) == 0) return
            s = rname(rec_of(id))%s
        case ('OP')
            op = text_of(child(e, 4))
            a1 = expr_text(child(e, 5), ns)
            if (len(a1) == 0) return
            select case (op)
            case ('UMINUS')
                s = '(-'//a1//')'
                return
            case ('UPLUS', 'PARENTHESES')
                s = '('//a1//')'
                return
            case ('NOT')
                s = '(.not. '//a1//')'
                return
            end select
            a2 = expr_text(child(e, 6), ns)
            if (len(a2) == 0) return
            select case (op)
            case ('PLUS'); s = '('//a1//' + '//a2//')'
            case ('MINUS'); s = '('//a1//' - '//a2//')'
            case ('TIMES'); s = '('//a1//'*'//a2//')'
            case ('DIVIDE'); s = '('//a1//'/'//a2//')'
            case ('POWER'); s = '('//a1//'**'//a2//')'
            case ('EQ_SIGN', 'EQ'); s = '('//a1//' == '//a2//')'
            case ('NE_SIGN', 'NE'); s = '('//a1//' /= '//a2//')'
            case ('LT_SIGN', 'LT'); s = '('//a1//' < '//a2//')'
            case ('LE_SIGN', 'LE'); s = '('//a1//' <= '//a2//')'
            case ('GT_SIGN', 'GT'); s = '('//a1//' > '//a2//')'
            case ('GE_SIGN', 'GE'); s = '('//a1//' >= '//a2//')'
            case ('AND'); s = '('//a1//' .and. '//a2//')'
            case ('OR'); s = '('//a1//' .or. '//a2//')'
            case ('EQV'); s = '('//a1//' .eqv. '//a2//')'
            case ('NEQV'); s = '('//a1//' .neqv. '//a2//')'
            end select
        case ('FUNCTION')
            ! (FUNCTION ts 0 id ((name expr) ...) 'specific' 0 'name' ...)
            fname = text_of(child(e, 8))
            ! (An intrinsic's name; a module procedure is given by its id.)
            if (len(fname) == 0) return
            if (verify(fname, '0123456789') == 0) return
            args = ''
            c = nchild1(child(e, 5))
            do while (c /= 0)
                arg = child(c, 2)
                a1 = ''
                if (arg /= 0) then
                    if (nkind(arg) == K_LIST) a1 = expr_text(arg, ns)
                end if
                if (len(a1) == 0) then
                    if (arg /= 0) then
                        if (nkind(arg) == K_LIST) then
                            if (nchild1(arg) /= 0) return
                        end if
                    end if
                else
                    if (len(args) > 0) args = args//', '
                    if (len(text_of(child(c, 1))) > 0) args = args//text_of(child(c, 1))//'='
                    args = args//a1
                end if
                c = nnext(c)
            end do
            s = fname//'('//args//')'
        end select
    end function expr_text

    !> The dimensions of an array spec ((rank corank kind lo hi ...)), as
    !> "(:, :)" or "(n, 3)"; '' for a scalar; '?' if they cannot be written.
    function dims_text(as, ns) result(s)
        integer, intent(in) :: as, ns
        character(:), allocatable :: s, kind, lo, hi
        integer :: r, i
        s = ''
        if (as == 0) return
        if (nchild1(as) == 0) return
        r = int_of(child(as, 1))
        if (r == 0) return
        kind = text_of(child(as, 3))
        s = '('
        do i = 1, r
            if (i > 1) s = s//', '
            select case (kind)
            case ('ASSUMED_SHAPE', 'DEFERRED')
                s = s//':'
            case ('ASSUMED_SIZE')
                if (i == r) then
                    s = s//'*'
                else
                    hi = expr_text(child(as, 3 + 2*i), ns)
                    if (len(hi) == 0) then
                        s = '?'
                        return
                    end if
                    s = s//hi
                end if
            case ('EXPLICIT')
                lo = expr_text(child(as, 2 + 2*i), ns)
                hi = expr_text(child(as, 3 + 2*i), ns)
                if (len(hi) == 0 .or. len(lo) == 0) then
                    s = '?'
                    return
                end if
                if (lo == '1') then
                    s = s//hi
                else
                    s = s//lo//':'//hi
                end if
            case default
                s = '?'
                return
            end select
        end do
        s = s//')'
    end function dims_text

    !> A named constant: "integer(4), parameter :: dp = 8" ('' if not one of
    !> a scalar of intrinsic type).
    function constant_decl(k, nm) result(s)
        integer, intent(in) :: k
        character(*), intent(in) :: nm
        character(:), allocatable :: s, t, v, ty
        integer :: rest, val
        s = ''
        rest = rrest(k)
        ! (A PARAMETER's record has its value before its array spec.)
        if (nchild1(child(rest, 8)) /= 0) return
        t = type_text(child(rest, 3), rns(k))
        if (len(t) == 0) return
        val = child(rest, 7)
        if (text_of(child(val, 1)) /= 'CONSTANT') return
        ty = text_of(child(child(val, 2), 1))
        v = text_of(child(val, 4))
        select case (ty)
        case ('INTEGER')
            continue
        case ('REAL')
            ! (gfortran writes 'mantissa@exponent' in hexadecimal: written as
            ! a value only for those that are integers; others are left out.)
            v = real_value(v)
            if (len(v) == 0) return
            v = v//'_'//text_of(child(child(val, 2), 2))
        case ('LOGICAL')
            if (v == '0') then
                v = '.false.'
            else
                v = '.true.'
            end if
        case ('CHARACTER')
            v = "'"//replace_quotes(text_of(child(val, 5)))//"'"
        case default
            return
        end select
        s = t//', parameter :: '//lower(nm)//' = '//v
    end function constant_decl

    !> A REAL constant of a module file, mantissa@exponent with the
    !> mantissa a hexadecimal fraction ("0.10000000000000@1" is 1.0): as a
    !> decimal literal.
    function real_value(v) result(s)
        character(*), intent(in) :: v
        character(:), allocatable :: s, m
        integer :: at, e, i, d, ios, dot
        real(kind(1d0)) :: x, place
        character(40) :: buf
        logical :: neg
        s = ''
        at = index(v, '@')
        if (at == 0) return
        m = v(1:at - 1)
        read (v(at + 1:), *, iostat=ios) e
        if (ios /= 0) return
        neg = .false.
        if (len(m) > 0) then
            if (m(1:1) == '-') then
                neg = .true.
                m = m(2:)
            end if
        end if
        dot = index(m, '.')
        if (dot == 0) return
        x = 0
        place = 1
        do i = dot + 1, len(m)
            d = index('0123456789abcdef', lower(m(i:i))) - 1
            if (d < 0) return
            place = place/16
            x = x + d*place
        end do
        ! (16**e as 2**(4e), applied to the exponent: no overflow on the way.)
        x = scale(x, 4*e)
        if (neg) x = -x
        if (.not. (abs(x) <= huge(x))) return
        write (buf, '(es25.17e3)') x
        s = trim(adjustl(buf))
        i = index(s, 'E')
        if (i > 0) s = s(1:i - 1)//'d'//s(i + 1:)
        i = index(s, 'd')
        if (i > 0) s = s(1:i - 1)//'e'//s(i + 1:)
    end function real_value

    !> A constant (CONSTANT ts 0 value ...) as Fortran, '' if not one written.
    function init_text(val) result(v)
        integer, intent(in) :: val
        character(:), allocatable :: v
        v = ''
        if (val == 0) return
        if (text_of(child(val, 1)) /= 'CONSTANT') return
        v = text_of(child(val, 4))
        select case (text_of(child(child(val, 2), 1)))
        case ('INTEGER')
            v = v//'_'//text_of(child(child(val, 2), 2))
        case ('REAL')
            v = real_value(v)
            if (len(v) > 0) v = v//'_'//text_of(child(child(val, 2), 2))
        case ('LOGICAL')
            v = merge('.false.', '.true. ', v == '0')
            v = trim(v)
        case default
            v = ''
        end select
    end function init_text

    function replace_quotes(t) result(r)
        character(*), intent(in) :: t
        character(:), allocatable :: r
        integer :: i
        r = ''
        do i = 1, len(t)
            r = r//t(i:i)
            if (t(i:i) == "'") r = r//"'"
        end do
    end function replace_quotes

    !> A derived type of intrinsic-type components: its definition ('' if it
    !> has others, or type-bound procedures sfort could not call).
    function type_def(k, nm) result(s)
        integer, intent(in) :: k
        character(*), intent(in) :: nm
        character(:), allocatable :: s, t, dm, nl, attrs, iv
        integer :: rest, comps, c, cr
        nl = new_line('a')
        s = ''
        rest = rrest(k)
        comps = child(rest, 2)
        s = '    type :: '//lower(nm)//nl
        c = nchild1(comps)
        do while (c /= 0)
            ! (id 'name' ts array-spec ... attrs access init)
            cr = c
            t = type_text(child(cr, 3), rns(k))
            if (len(t) == 0) then
                s = ''
                return
            end if
            dm = dims_text(child(cr, 4), rns(k))
            if (dm == '?') then
                s = ''
                return
            end if
            attrs = ''
            if (has_atom(child(cr, 7), 'ALLOCATABLE')) attrs = ', allocatable'
            if (has_atom(child(cr, 7), 'POINTER')) attrs = ', pointer'
            s = s//'        '//t//attrs//' :: '//text_of(child(cr, 2))//dm
            ! (A default value, if a constant.)
            iv = init_text(child(cr, 9))
            if (len(iv) > 0) s = s//' = '//iv
            s = s//nl
            c = nnext(c)
        end do
        s = s//'    end type '//lower(nm)//nl
    end function type_def

    logical function stub_has_type(nm) result(yes)
        character(*), intent(in) :: nm
        integer :: q
        yes = .false.
        if (.not. allocated(stub_types)) return
        do q = 1, size(stub_types)
            if (stub_types(q)%s == nm) yes = .true.
        end do
    end function stub_has_type

    !> A procedure with the declarations of its dummies and result and no
    !> body ('' if one of them cannot be written).
    function procedure_text(k, nm) result(s)
        integer, intent(in) :: k
        character(*), intent(in) :: nm
        character(:), allocatable :: s, nl, head, decls, args, prefix, rn, d
        integer :: rest, attrs, c, a, ar, res, ns
        logical :: is_fn
        nl = new_line('a')
        s = ''
        rest = rrest(k)
        attrs = child(rest, 1)
        is_fn = has_atom(attrs, 'FUNCTION')
        if (.not. is_fn .and. .not. has_atom(attrs, 'SUBROUTINE')) return
        ns = rid(k)
        prefix = ''
        if (has_atom(attrs, 'ELEMENTAL')) then
            prefix = 'elemental '
        else if (has_atom(attrs, 'PURE')) then
            prefix = 'pure '
        end if
        if (has_atom(attrs, 'RECURSIVE')) prefix = prefix//'recursive '
        args = ''
        decls = ''
        c = nchild1(child(rest, 6))
        do while (c /= 0)
            a = int_of(c)
            c = nnext(c)
            if (a <= 0 .or. a > size(rec_of)) return
            ar = rec_of(a)
            if (ar == 0) return
            d = dummy_decl(ar, .false.)
            if (len(d) == 0) return
            if (len(args) > 0) args = args//', '
            args = args//rname(ar)%s
            decls = decls//'        '//d//nl
        end do
        rn = ''
        if (is_fn) then
            res = int_of(child(rest, 8))
            if (res > 0 .and. res <= size(rec_of) .and. res /= rid(k)) then
                if (rec_of(res) == 0) return
                d = dummy_decl(rec_of(res), .true.)
                if (len(d) == 0) return
                rn = rname(rec_of(res))%s
                decls = decls//'        '//d//nl
            else
                d = type_text(child(rest, 3), ns)
                if (len(d) == 0) return
                rn = 'sfort_r'
                d = d//dims_attr(child(rest, 7), ns, has_atom(attrs, 'ALLOCATABLE'), has_atom(attrs, 'POINTER'))
                if (index(d, '?') > 0) return
                decls = decls//'        '//d//' :: sfort_r'//nl
            end if
            head = '    '//prefix//'function '//nm//'('//args//') result('//rn//')'
        else
            head = '    '//prefix//'subroutine '//nm//'('//args//')'
        end if
        s = head//nl//decls//'    end '//merge('function  ', 'subroutine', is_fn)
        s = trim(s)//' '//nm//nl
    end function procedure_text

    !> The declaration of dummy or result record ar.
    function dummy_decl(ar, is_result) result(s)
        integer, intent(in) :: ar
        logical, intent(in) :: is_result
        character(:), allocatable :: s, t, dm
        integer :: rest, attrs
        s = ''
        rest = rrest(ar)
        attrs = child(rest, 1)
        if (text_of(child(attrs, 1)) == 'PROCEDURE') return
        t = type_text(child(rest, 3), rns(ar))
        if (len(t) == 0) return
        dm = dims_attr(child(rest, 7), rns(ar), has_atom(attrs, 'ALLOCATABLE'), has_atom(attrs, 'POINTER'))
        if (index(dm, '?') > 0) return
        s = t//dm
        if (.not. is_result) then
            select case (text_of(child(attrs, 2)))
            case ('IN'); s = s//', intent(in)'
            case ('OUT'); s = s//', intent(out)'
            case ('INOUT'); s = s//', intent(inout)'
            end select
            if (has_atom(attrs, 'OPTIONAL')) s = s//', optional'
            if (has_atom(attrs, 'VALUE')) s = s//', value'
        end if
        s = s//' :: '//rname(ar)%s
    end function dummy_decl

    function dims_attr(as, ns, alloc, ptr) result(s)
        integer, intent(in) :: as, ns
        logical, intent(in) :: alloc, ptr
        character(:), allocatable :: s, dm
        s = ''
        if (alloc) s = s//', allocatable'
        if (ptr) s = s//', pointer'
        dm = dims_text(as, ns)
        if (dm == '?') then
            s = '?'
        else if (len(dm) > 0) then
            s = s//', dimension'//dm
        end if
    end function dims_attr

    pure function lower(s) result(r)
        character(*), intent(in) :: s
        character(len(s)) :: r
        integer :: i
        r = s
        do i = 1, len(s)
            if (s(i:i) >= 'A' .and. s(i:i) <= 'Z') r(i:i) = achar(iachar(s(i:i)) + 32)
        end do
    end function lower

end module sf_modfile
