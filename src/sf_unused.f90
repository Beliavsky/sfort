! SPDX-License-Identifier: MIT
!> Local variables that nothing refers to, from the syntax tree: for the
!> -Wunused warning (sf_warnings) and for the Fortran backend, which leaves
!> them out (sf_emit_fortran).
module sf_unused
    use sf_base, only: i8
    use sf_ast
    implicit none
    private
    public :: unused_locals
contains
    !> The local variables of program unit u (a main program, or a procedure,
    !> internal ones too) that no name in u refers to: ents are their
    !> N_ENTITY nodes, decls their N_DECL statements. A local variable is one
    !> declared in u's specification part that is not a dummy argument, the
    !> function result, a named constant, a procedure, or EXTERNAL, BIND(C)
    !> or VOLATILE; a reference is any name in u (its statements, the other
    !> declarations' kinds, shapes and initializers, COMMON, EQUIVALENCE,
    !> DATA, NAMELIST, and its internal procedures, which see it by host
    !> association). By name, so a component, keyword or a declaration of an
    !> internal procedure with the same name counts as a reference: never
    !> too many. BLOCK DATA units have none.
    subroutine unused_locals(u, ents, decls)
        integer, value :: u
        integer, allocatable, intent(out) :: ents(:), decls(:)
        integer, parameter :: SKIP = DECL_PARAMETER + DECL_INTENT_IN + DECL_INTENT_OUT + DECL_INTENT_INOUT + &
                                     DECL_OPTIONAL + DECL_VALUE + DECL_EXTERNAL + DECL_BIND + DECL_VOLATILE
        integer, allocatable :: cand(:), cdecl(:)
        logical, allocatable :: is_cand(:), visited(:)
        character(:), allocatable :: names
        integer :: k, st, e, nnames
        allocate (ents(0), decls(0), cand(0), cdecl(0))
        if (u <= 0) return
        if (nodes(u)%kind /= N_PROGRAM .and. nodes(u)%kind /= N_FUNCTION) return
        if (index(nodes(u)%name, ' ') > 0) return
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
        end do
    contains
        !> The names of n and the nodes under it, but a candidate's own name
        !> (its declaration, not a reference) and the value of a CHARACTER
        !> literal.
        recursive subroutine walk(n)
            integer, value :: n
            integer :: j
            if (n <= 0 .or. n > size(nodes)) return
            if (visited(n)) return
            visited(n) = .true.
            if (allocated(nodes(n)%name) .and. .not. is_cand(n) .and. nodes(n)%kind /= N_STR) then
                if (len(nodes(n)%name) > 0) call add(nodes(n)%name)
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
end module sf_unused
