! SPDX-License-Identifier: MIT
!> Local variables and named constants that nothing refers to, from the
!> syntax tree: for the -Wunused and -Wunused-parameter warnings
!> (sf_warnings) and for the Fortran backend, which leaves them out
!> (sf_emit_fortran); and variables only set, never used
!> (-Wunused-but-set).
module sf_unused
    use sf_base, only: i8
    use sf_ast
    implicit none
    private
    public :: unused_locals, set_only_locals, block_scopes
    !> The state of a scan of a scope (scan_scope): the candidates and their
    !> declarations; the names referring to anything (names, nnames); with
    !> track, the last reference only setting each candidate and how.
    integer, allocatable :: cand(:), cdecl(:), set_at(:), set_how(:)
    logical, allocatable :: is_cand(:), visited(:)
    character(:), allocatable :: names
    integer :: nnames = 0
    logical :: track = .false.
contains
    !> The local variables and named constants of scope u (a main program, a
    !> procedure, internal ones too, or a BLOCK construct) that no name in u
    !> refers to: ents are their N_ENTITY nodes, decls their N_DECL
    !> statements, constant whether each is a named constant. A local entity
    !> is one declared in u's specification part that is not a dummy
    !> argument, the function result, a procedure, or EXTERNAL, BIND(C) or
    !> VOLATILE; a reference is any name in u (its statements, the other
    !> declarations' kinds, shapes and initializers, the kinds of literals
    !> such as 1.5_dp, COMMON, EQUIVALENCE, DATA, NAMELIST, and its internal
    !> procedures, which see it by host association). By name, so a
    !> component, keyword or a declaration of an internal procedure with the
    !> same name counts as a reference: never too many. BLOCK DATA units
    !> have none.
    subroutine unused_locals(u, ents, decls, constant)
        integer, value :: u
        integer, allocatable, intent(out) :: ents(:), decls(:)
        logical, allocatable, intent(out) :: constant(:)
        integer :: k
        allocate (ents(0), decls(0), constant(0))
        call scan_scope(u, .false., 0)
        do k = 1, size(cand)
            if (named(nodes(cand(k))%name)) cycle
            ents = [ents, cand(k)]
            decls = [decls, cdecl(k)]
            constant = [constant, iand(nodes(cdecl(k))%ival, int(DECL_PARAMETER, i8)) /= 0]
        end do
    end subroutine unused_locals

    !> The local variables of scope u (as for unused_locals) that u only
    !> sets, never using their values: every reference is the whole or a
    !> part (element, substring, component) of the variable as the target of
    !> an assignment (how 1), an object of ALLOCATE (2) or an item of a READ
    !> statement (3), as gfortran's -Wunused-but-set-variable and
    !> -Wunused-read. at is the last such reference. Anything else is a use:
    !> an actual argument, a DO variable, a pointer assignment, x = x + 1.
    !> Not POINTER or TARGET variables, which may be read through a
    !> pointer.
    subroutine set_only_locals(u, ents, at, how)
        integer, value :: u
        integer, allocatable, intent(out) :: ents(:), at(:), how(:)
        integer :: k
        allocate (ents(0), at(0), how(0))
        call scan_scope(u, .true., DECL_PARAMETER + DECL_POINTER + DECL_TARGET)
        do k = 1, size(cand)
            if (set_at(k) == 0 .or. named(nodes(cand(k))%name)) cycle
            ents = [ents, cand(k)]
            at = [at, set_at(k)]
            how = [how, set_how(k)]
        end do
    end subroutine set_only_locals

    !> The candidates of scope u (cand, cdecl: the entities of its
    !> declarations without the attributes of SKIP, nor those of skip_more)
    !> and the names u refers to them by (names); with sets, the references
    !> that only set a variable kept apart (set_at, set_how).
    subroutine scan_scope(u, sets, skip_more)
        integer, value :: u
        logical, intent(in) :: sets
        integer, intent(in) :: skip_more
        integer, parameter :: SKIP = DECL_INTENT_IN + DECL_INTENT_OUT + DECL_INTENT_INOUT + &
                                     DECL_OPTIONAL + DECL_VALUE + DECL_EXTERNAL + DECL_BIND + DECL_VOLATILE
        integer :: k, st, e
        cand = [integer ::]
        cdecl = [integer ::]
        if (allocated(names)) deallocate (names)
        allocate (character(4096) :: names)
        names(1:1) = '|'
        nnames = 1
        if (u <= 0) return
        select case (nodes(u)%kind)
        case (N_PROGRAM, N_FUNCTION)
            if (index(nodes(u)%name, ' ') > 0) return
        case (N_BLOCK)
        case default
            return
        end select
        do k = 1, nkids(u)
            st = kid(u, k)
            if (nodes(st)%kind /= N_DECL) cycle
            if (iand(nodes(st)%ival, int(SKIP + skip_more, i8)) /= 0) cycle
            if (nodes(st)%op == BASE_PROCEDURE) cycle
            do e = 1, nkids(st)
                cand = [cand, kid(st, e)]
                cdecl = [cdecl, st]
            end do
        end do
        if (size(cand) == 0) return
        if (allocated(is_cand)) deallocate (is_cand, visited)
        allocate (is_cand(size(nodes)), visited(size(nodes)))
        is_cand = .false.
        is_cand(cand) = .true.
        visited = .false.
        set_at = [(0, k = 1, size(cand))]
        set_how = set_at
        track = sets
        call walk(u)
        track = .false.
    end subroutine scan_scope

    !> Whether names holds nm.
    logical function named(nm)
        character(*), intent(in) :: nm
        named = index(names(1:nnames), '|'//nm//'|') > 0
    end function named

    !> The names of n and the nodes under it, but a candidate's own name
    !> (its declaration, not a reference) and the value of a CHARACTER
    !> literal; of a numeric literal, its kind (dp of 1.5_dp). With track,
    !> the targets of assignments, ALLOCATE objects and READ items are sets
    !> (set_target), not names.
    recursive subroutine walk(n)
        integer, value :: n
        integer :: j, x
        if (n <= 0 .or. n > size(nodes)) return
        if (visited(n)) return
        visited(n) = .true.
        if (track) then
            select case (nodes(n)%kind)
            case (N_ASSIGN)
                call set_target(nodes(n)%a, 1)
                call walk(nodes(n)%b)
                return
            case (N_ALLOCATE)
                do j = 1, nkids(n)
                    x = kid(n, j)
                    if (nodes(x)%kind == N_KWARG) then
                        call walk(x)
                    else
                        call set_target(x, 2)
                    end if
                end do
                call walk(nodes(n)%a)
                call walk(nodes(n)%b)
                return
            case (N_READ)
                do j = 1, nkids(n)
                    call read_item(kid(n, j))
                end do
                call walk(nodes(n)%a)
                call walk(nodes(n)%b)
                call walk(nodes(n)%c)
                call walk(nodes(n)%d)
                call walk(nodes(n)%branches)
                call walk(nodes(n)%modes)
                call walk(int(nodes(n)%ival))
                call walk(nodes(n)%op)
                return
            end select
        end if
        if (allocated(nodes(n)%name) .and. .not. is_cand(n)) then
            select case (nodes(n)%kind)
            case (N_STR)
            case (N_INT, N_REAL)
                j = index(nodes(n)%name, '_', back=.true.)
                if (j > 0) call add(nodes(n)%name(j + 1:))
            case default
                if (len(nodes(n)%name) > 0) call add(nodes(n)%name)
            end select
        end if
        call walk(nodes(n)%a)
        call walk(nodes(n)%b)
        ! (Not the fields that are not nodes: a function's prefix base
        ! type, N_USE c, a BIND(C) type's d, an enumeration's number.)
        if (nodes(n)%kind /= N_FUNCTION .and. nodes(n)%kind /= N_USE) call walk(nodes(n)%c)
        if (nodes(n)%kind /= N_TYPEDEF) call walk(nodes(n)%d)
        if (nodes(n)%kind /= N_ENUM_TYPE) call walk(nodes(n)%branches)
        call walk(nodes(n)%modes)
        ! (The SIZE= and IOMSG= variables of READ, IOMSG= of WRITE.)
        if (nodes(n)%kind == N_READ) call walk(int(nodes(n)%ival))
        if (nodes(n)%kind == N_READ .or. nodes(n)%kind == N_PRINT) call walk(nodes(n)%op)
        do j = 1, nkids(n)
            call walk(kid(n, j))
        end do
    end subroutine walk

    !> An item of a READ: a variable set (how 3), or an implied DO whose
    !> items are; its DO variable and bounds are uses.
    recursive subroutine read_item(x)
        integer, value :: x
        integer :: j
        if (nodes(x)%kind == N_IMPLIED_DO) then
            visited(x) = .true.
            call walk(nodes(x)%a)
            call walk(nodes(x)%b)
            call walk(nodes(x)%c)
            call walk(nodes(x)%d)
            do j = 1, nkids(x)
                call read_item(kid(x, j))
            end do
        else
            call set_target(x, 3)
        end if
    end subroutine read_item

    !> Designator t set as a whole or in part: its variable is set (how),
    !> its subscripts and substring bounds are uses; anything else is a use.
    recursive subroutine set_target(t, how)
        integer, value :: t, how
        integer :: j, k
        if (t <= 0) return
        select case (nodes(t)%kind)
        case (N_NAME, N_CALL)
            visited(t) = .true.
            do k = 1, size(cand)
                if (nodes(cand(k))%name == nodes(t)%name) then
                    set_at(k) = t
                    set_how(k) = how
                end if
            end do
            ! (A name set that is no candidate: a reference like any.)
            if (.not. any([(nodes(cand(k))%name == nodes(t)%name, k = 1, size(cand))])) call add(nodes(t)%name)
            do j = 1, nkids(t)
                call walk(kid(t, j))
            end do
            call walk(nodes(t)%a)
            call walk(nodes(t)%b)
        case (N_COMPONENT)
            visited(t) = .true.
            call set_target(nodes(t)%a, how)
            do j = 1, nkids(t)
                call walk(kid(t, j))
            end do
        case (N_SUBSTR)
            visited(t) = .true.
            call set_target(nodes(t)%a, how)
            call walk(nodes(t)%b)
        case default
            call walk(t)
        end select
    end subroutine set_target

    subroutine add(nm)
        character(*), intent(in) :: nm
        character(:), allocatable :: tmp
        do while (nnames + len(nm) + 1 > len(names))
            allocate (character(2*len(names)) :: tmp)
            tmp(1:nnames) = names(1:nnames)
            call move_alloc(tmp, names)
        end do
        names(nnames + 1:nnames + len(nm) + 1) = nm//'|'
        nnames = nnames + len(nm) + 1
    end subroutine add

    !> The BLOCK constructs of program unit u, nested ones too, but not
    !> those of its internal procedures or interface bodies (scopes of their
    !> own); outer ones first.
    subroutine block_scopes(u, blocks)
        integer, value :: u
        integer, allocatable, intent(out) :: blocks(:)
        allocate (blocks(0))
        call find(u)
    contains
        recursive subroutine find(n)
            integer, value :: n
            integer :: j, s
            do j = 1, nkids(n)
                s = kid(n, j)
                select case (nodes(s)%kind)
                case (N_CONTAINS, N_INTERFACE, N_FUNCTION, N_DECL, N_TYPEDEF)
                    cycle
                case (N_BLOCK)
                    blocks = [blocks, s]
                end select
                call find(s)
            end do
        end subroutine find
    end subroutine block_scopes
end module sf_unused
