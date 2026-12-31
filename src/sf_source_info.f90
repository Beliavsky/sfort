! SPDX-License-Identifier: MIT
!> The source location functions of ISO_FORTRAN_ENV (Fortran 2028):
!> PROCEDURE_NAME ([CONTEXT]), SOURCE_FILE ([CONTEXT]) and SOURCE_LINE ().
!> Each reference has a value known where it appears, so the compiler and
!> the Fortran backend's typing pass replace it by a literal (or, for a
!> CONTEXT that is not a constant, by a choice between two literals); a
!> reference may then appear in a constant expression, as the standard
!> allows. scan_units records, for each node of the tree, the names
!> PROCEDURE_NAME gives in its program unit; source_ref computes a
!> reference's values.
module sf_source_info
    use sf_base, only: place, i8, int_str
    use sf_ast
    implicit none
    private
    public :: scan_units, source_ref, source_literal, quoted
    public :: ENV_PROCEDURE_NAME, ENV_SOURCE_FILE, ENV_SOURCE_LINE, ENV_NAMES

    !> Which function a reference is.
    integer, parameter :: ENV_PROCEDURE_NAME = 1, ENV_SOURCE_FILE = 2, ENV_SOURCE_LINE = 3
    character(*), parameter :: ENV_NAMES(3) = [character(14) :: 'procedure_name', 'source_file', 'source_line']

    !> The values of PROCEDURE_NAME in a scoping unit: without CONTEXT (the
    !> innermost subprogram or program unit) and with CONTEXT true (the path
    !> of units, as module:procedure.internal or program.internal).
    type :: unit_names_t
        character(:), allocatable :: short, full
    end type unit_names_t
    type(unit_names_t), allocatable :: unames(:)
    integer :: nunames = 0
    !> By node: the entry of unames for the scoping unit it is in, or 0.
    integer, allocatable :: unit_at(:)

contains

    !> Record the PROCEDURE_NAME values of each program unit and procedure
    !> of the tree at root (an N_FILE, or a single unit), for every node in
    !> it. Procedures of a submodule are named as of their module: the
    !> parser merges submodules into their modules.
    subroutine scan_units(root)
        integer, value :: root
        if (allocated(unames)) deallocate (unames)
        if (allocated(unit_at)) deallocate (unit_at)
        allocate (unames(16), unit_at(size(nodes)))
        nunames = 0
        unit_at = 0
        if (root <= 0) return
        call top_unit(root)
    end subroutine scan_units

    !> A unit at the top of the file (or the file itself).
    recursive subroutine top_unit(u)
        integer, value :: u
        integer :: j, id
        character(:), allocatable :: nm
        select case (nodes(u)%kind)
        case (N_FILE)
            do j = 1, nkids(u)
                call top_unit(kid(u, j))
            end do
        case (N_MODULE)
            nm = upper(nodes(u)%name)
            id = add_names(nm, nm//':')
            unit_at(u) = id
            do j = 1, nkids(u)
                if (nodes(kid(u, j))%kind == N_FUNCTION) then
                    call procedure(kid(u, j), nm//':')
                else
                    call mark(kid(u, j), id, '')
                end if
            end do
        case (N_PROGRAM)
            nm = upper(nodes(u)%name)
            if (len(nm) == 0) nm = 'MAIN PROGRAM'
            id = add_names(nm, nm)
            unit_at(u) = id
            do j = 1, nkids(u)
                call mark(kid(u, j), id, nm)
            end do
        case (N_FUNCTION)
            call procedure(u, '')
        end select
    end subroutine top_unit

    !> Procedure f: external (prefix '') or of a module (prefix "M:"); BLOCK
    !> DATA too. Its internal procedures are named after it.
    recursive subroutine procedure(f, prefix)
        integer, value :: f
        character(*), intent(in) :: prefix
        integer :: j, id
        character(:), allocatable :: nm, full, bind
        if (nodes(f)%op == 1 .and. index(nodes(f)%name, 'block data ') == 1) then
            nm = 'BLOCK DATA'
            if (nodes(f)%modes > 0) nm = upper(nodes(nodes(f)%modes)%name)
            full = nm
        else
            nm = upper(nodes(f)%name)
            full = prefix//nm
        end if
        bind = ''
        if (iand(int(nodes(f)%ival), FN_BIND) /= 0 .and. nodes(f)%modes > 0) then
            if (nodes(nodes(f)%modes)%kind == N_STR) bind = nodes(nodes(f)%modes)%name
        end if
        if (len(bind) > 0) then
            id = add_names(nm, full//'='//bind)
        else
            id = add_names(nm, full)
        end if
        unit_at(f) = id
        call mark(nodes(f)%a, id, full)
        do j = 1, nkids(f)
            call mark(kid(f, j), id, full)
        end do
    end subroutine procedure

    !> Node n and those below it are in the scoping unit of entry id, whose
    !> internal procedures are named host.internal (host is the unit's path).
    !> An interface body is a scoping unit of its own.
    recursive subroutine mark(n, id, host)
        integer, value :: n, id
        character(*), intent(in) :: host
        integer :: j, f, q
        character(:), allocatable :: nm
        if (n <= 0 .or. n > size(unit_at)) return
        if (unit_at(n) /= 0) return
        select case (nodes(n)%kind)
        case (N_FUNCTION)
            ! (An interface body.)
            call procedure(n, '')
            return
        case (N_CONTAINS)
            unit_at(n) = id
            do j = 1, nkids(n)
                f = kid(n, j)
                if (nodes(f)%kind /= N_FUNCTION) cycle
                nm = upper(nodes(f)%name)
                q = add_names(nm, host//'.'//nm)
                unit_at(f) = q
                call mark(nodes(f)%a, q, host//'.'//nm)
                call mark_kids(f, q, host//'.'//nm)
            end do
            return
        end select
        unit_at(n) = id
        call mark(nodes(n)%a, id, host)
        call mark(nodes(n)%b, id, host)
        ! (Fields that are not nodes: N_TYPEDEF's c and d, N_USE's c.)
        if (nodes(n)%kind /= N_TYPEDEF .and. nodes(n)%kind /= N_USE) call mark(nodes(n)%c, id, host)
        if (nodes(n)%kind /= N_TYPEDEF) call mark(nodes(n)%d, id, host)
        call mark(nodes(n)%modes, id, host)
        call mark(nodes(n)%branches, id, host)
        call mark_kids(n, id, host)
    end subroutine mark

    recursive subroutine mark_kids(n, id, host)
        integer, value :: n, id
        character(*), intent(in) :: host
        integer :: j
        do j = 1, nkids(n)
            call mark(kid(n, j), id, host)
        end do
    end subroutine mark_kids

    integer function add_names(short, full) result(id)
        character(*), intent(in) :: short, full
        type(unit_names_t), allocatable :: tmp(:)
        if (nunames == size(unames)) then
            allocate (tmp(2*nunames))
            tmp(1:nunames) = unames
            call move_alloc(tmp, unames)
        end if
        nunames = nunames + 1
        unames(nunames)%short = short
        unames(nunames)%full = full
        id = nunames
    end function add_names

    !> Reference n (an N_CALL) of function which (ENV_*): its values. For
    !> PROCEDURE_NAME and SOURCE_FILE, short (without CONTEXT, or CONTEXT
    !> false) and full (CONTEXT true); for SOURCE_LINE, line. ctx is the
    !> CONTEXT expression (0 if absent), known its value when it is a
    !> LOGICAL literal (then value). unit is the node of the unit to use for a
    !> node made after scan_units (from a statement function), or 0. msg is
    !> '' or what is wrong with the reference.
    subroutine source_ref(n, which, unit, short, full, line, ctx, known, value, msg)
        integer, value :: n, which, unit
        character(:), allocatable, intent(out) :: short, full, msg
        integer, intent(out) :: line, ctx
        logical, intent(out) :: known, value
        character(:), allocatable :: where
        integer :: id, k
        short = ''
        full = ''
        msg = ''
        line = 0
        ctx = 0
        known = .true.
        value = .false.
        call place(nodes(n)%line, where, line)
        if (which == ENV_SOURCE_LINE) then
            if (nkids(n) > 0) msg = 'SOURCE_LINE takes no arguments'
            return
        end if
        if (nkids(n) > 1) then
            msg = trim(upper(ENV_NAMES(which)))//' takes at most one argument, CONTEXT'
            return
        end if
        if (nkids(n) == 1) then
            ctx = kid(n, 1)
            if (nodes(ctx)%kind == N_KWARG) then
                if (nodes(ctx)%name /= 'context') then
                    msg = 'no argument "'//nodes(ctx)%name//'" of '//trim(upper(ENV_NAMES(which)))// &
                          '; its argument is CONTEXT'
                    return
                end if
                ctx = nodes(ctx)%a
            end if
            select case (nodes(ctx)%kind)
            case (N_LOGIC)
                value = nodes(ctx)%ival /= 0
            case (N_INT, N_REAL, N_STR, N_CPLX, N_BOZ)
                msg = 'CONTEXT of '//trim(upper(ENV_NAMES(which)))//' must be a LOGICAL scalar'
                return
            case default
                known = .false.
            end select
        end if
        if (which == ENV_SOURCE_FILE) then
            k = max(index(where, '/', back=.true.), index(where, '\', back=.true.))
            short = where(k + 1:)
            full = absolute(where)
            return
        end if
        id = 0
        if (n <= size(unit_at)) id = unit_at(n)
        if (id == 0 .and. unit > 0 .and. unit <= size(unit_at)) id = unit_at(unit)
        if (id == 0) then
            msg = 'PROCEDURE_NAME is not supported here'
            return
        end if
        short = unames(id)%short
        full = unames(id)%full
    end subroutine source_ref

    !> Rewrite reference n, in place, as the literal text (CHARACTER) or, for
    !> SOURCE_LINE, the INTEGER line: no new nodes, for passes whose tables
    !> are by node.
    subroutine source_literal(n, which, text, line)
        integer, value :: n, which
        character(*), intent(in) :: text
        integer, intent(in) :: line
        if (which == ENV_SOURCE_LINE) then
            nodes(n)%kind = N_INT
            nodes(n)%name = int_str(int(line, kind=i8))
        else
            nodes(n)%kind = N_STR
            nodes(n)%name = text
            nodes(n)%b = 0
        end if
        nodes(n)%nk = 0
    end subroutine source_literal

    !> s as a Fortran character literal, in apostrophes.
    function quoted(s) result(r)
        character(*), intent(in) :: s
        character(:), allocatable :: r
        integer :: i
        r = "'"
        do i = 1, len(s)
            r = r//s(i:i)
            if (s(i:i) == "'") r = r//"'"
        end do
        r = r//"'"
    end function quoted

    !> Path p made absolute: in the current directory, if it is relative.
    function absolute(p) result(r)
        character(*), intent(in) :: p
        character(:), allocatable :: r
        character(4096) :: buf
        integer :: st
        logical :: abs
        abs = .false.
        if (len(p) > 0) abs = p(1:1) == '/' .or. p(1:1) == '\'
        if (len(p) >= 2) abs = abs .or. p(2:2) == ':'
        r = p
        if (abs) return
        call getcwd(buf, st)
        if (st /= 0) return
        if (index(buf, '\') > 0) then
            r = trim(buf)//'\'//p
        else
            r = trim(buf)//'/'//p
        end if
    end function absolute

    pure function upper(s) result(r)
        character(*), intent(in) :: s
        character(len(s)) :: r
        integer :: i, c
        r = s
        do i = 1, len(s)
            c = iachar(s(i:i))
            if (c >= iachar('a') .and. c <= iachar('z')) r(i:i) = achar(c - 32)
        end do
    end function upper
end module sf_source_info
