! SPDX-License-Identifier: MIT
!> Local variables and named constants that nothing refers to, from the
!> syntax tree: for the -Wunused and -Wunused-parameter warnings
!> (sf_warnings) and for the Fortran backend, which leaves them out
!> (sf_emit_fortran).
module sf_unused
    use sf_base, only: i8
    use sf_ast
    implicit none
    private
    public :: unused_locals, block_scopes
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
        integer, parameter :: SKIP = DECL_INTENT_IN + DECL_INTENT_OUT + DECL_INTENT_INOUT + &
                                     DECL_OPTIONAL + DECL_VALUE + DECL_EXTERNAL + DECL_BIND + DECL_VOLATILE
        integer, allocatable :: cand(:), cdecl(:)
        logical, allocatable :: is_cand(:), visited(:)
        character(:), allocatable :: names
        integer :: k, st, e, nnames
        allocate (ents(0), decls(0), constant(0), cand(0), cdecl(0))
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
            if (iand(nodes(st)%ival, int(SKIP, i8)) /= 0) cycle
            if (nodes(st)%op == BASE_PROCEDURE) cycle
            do e = 1, nkids(st)
                cand = [cand, kid(st, e)]
                cdecl = [cdecl, st]
            end do
        end do
        if (size(cand) == 0) return
        allocate (is_cand(size(nodes)), visited(size(nodes)))
        is_cand = .false.
        is_cand(cand) = .true.
        visited = .false.
        allocate (character(4096) :: names)
        names(1:1) = '|'
        nnames = 1
        call walk(u)
        do k = 1, size(cand)
            if (index(names(1:nnames), '|'//nodes(cand(k))%name//'|') > 0) cycle
            ents = [ents, cand(k)]
            decls = [decls, cdecl(k)]
            constant = [constant, iand(nodes(cdecl(k))%ival, int(DECL_PARAMETER, i8)) /= 0]
        end do
    contains
        !> The names of n and the nodes under it, but a candidate's own name
        !> (its declaration, not a reference) and the value of a CHARACTER
        !> literal; of a numeric literal, its kind (dp of 1.5_dp).
        recursive subroutine walk(n)
            integer, value :: n
            integer :: j
            if (n <= 0 .or. n > size(nodes)) return
            if (visited(n)) return
            visited(n) = .true.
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
            do j = 1, nkids(n)
                call walk(kid(n, j))
            end do
        end subroutine walk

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
    end subroutine unused_locals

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
