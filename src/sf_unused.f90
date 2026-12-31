! SPDX-License-Identifier: MIT
!> Local variables and named constants that nothing refers to, from the
!> syntax tree: for the -Wunused and -Wunused-parameter warnings
!> (sf_warnings) and for the Fortran backend, which leaves them out
!> (sf_emit_fortran); variables only set, never used
!> (-Wunused-but-set-variable); dummy arguments never used
!> (-Wunused-dummy-argument); PRIVATE module entities the module never uses
!> (-Wunused-private); variables named only by DATA (the backend); labels
!> nothing branches to (-Wunused-label); and names of ONLY lists nothing
!> refers to (-Wunused-only).
module sf_unused
    use sf_base, only: i8
    use sf_ast
    implicit none
    private
    public :: unused_locals, set_only_locals, block_scopes, unused_dummies, fixed_interfaces, &
              unused_private, data_only_locals, unused_labels, unused_only
    !> The state of a scan of a scope (scan_scope): the candidates and their
    !> declarations; the names referring to anything (names, nnames); with
    !> track, the last reference only setting each candidate and how.
    integer, allocatable :: cand(:), cdecl(:), set_at(:), set_how(:)
    logical, allocatable :: is_cand(:), visited(:)
    character(:), allocatable :: names
    integer :: nnames = 0
    logical :: track = .false.
    !> `owner`: the name of the module procedure being walked, which is no
    !> reference to it there (its result, a recursive call); skip_access:
    !> PUBLIC and PRIVATE statements are no references; split_data: the
    !> objects of DATA statements go to dnames instead of names.
    character(:), allocatable :: owner, dnames
    integer :: ndnames = 0
    logical :: skip_access = .false., split_data = .false., skip_use = .false.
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
            constant = [constant, iand(nodes(cdecl(k))%ival, int(DECL_PARAMETER, kind=i8)) /= 0]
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
            if (iand(nodes(st)%ival, int(SKIP + skip_more, kind=i8)) /= 0) cycle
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
        integer :: j, k, x
        if (n <= 0 .or. n > size(nodes)) return
        if (visited(n)) return
        visited(n) = .true.
        if (skip_access .and. nodes(n)%kind == N_ACCESS) return
        if (skip_use .and. nodes(n)%kind == N_USE) return
        if (split_data .and. nodes(n)%kind == N_DATA) then
            do j = 1, nkids(n)
                x = kid(n, j)
                visited(x) = .true.
                if (nodes(x)%a > 0) then
                    visited(nodes(x)%a) = .true.
                    do k = 1, nkids(nodes(x)%a)
                        call data_object(kid(nodes(x)%a, k))
                    end do
                end if
                call walk(nodes(x)%b)
            end do
            return
        end if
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

    !> An object of a DATA statement: its variable's name to dnames; its
    !> subscripts, and an implied DO's variable and bounds, are uses.
    recursive subroutine data_object(x)
        integer, value :: x
        integer :: j
        if (x <= 0) return
        visited(x) = .true.
        select case (nodes(x)%kind)
        case (N_NAME, N_CALL)
            dnames = dnames//nodes(x)%name//'|'
            do j = 1, nkids(x)
                call walk(kid(x, j))
            end do
        case (N_IMPLIED_DO)
            call walk(nodes(x)%a)
            call walk(nodes(x)%b)
            call walk(nodes(x)%c)
            call walk(nodes(x)%d)
            do j = 1, nkids(x)
                call data_object(kid(x, j))
            end do
        case (N_COMPONENT)
            call data_object(nodes(x)%a)
            do j = 1, nkids(x)
                call walk(kid(x, j))
            end do
        case (N_SUBSTR)
            call data_object(nodes(x)%a)
            call walk(nodes(x)%b)
        case default
            visited(x) = .false.
            call walk(x)
        end select
    end subroutine data_object

    !> The local variables of unit u (as for unused_locals) named only by
    !> its DATA statements, and the declarations, for the backend: such a
    !> variable, with its DATA set, does nothing.
    subroutine data_only_locals(u, ents, decls)
        integer, value :: u
        integer, allocatable, intent(out) :: ents(:), decls(:)
        integer :: k
        allocate (ents(0), decls(0))
        dnames = '|'
        split_data = .true.
        call scan_scope(u, .false., DECL_PARAMETER)
        split_data = .false.
        do k = 1, size(cand)
            if (named(nodes(cand(k))%name)) cycle
            if (index(dnames, '|'//nodes(cand(k))%name//'|') == 0) cycle
            ents = [ents, cand(k)]
            decls = [decls, cdecl(k)]
        end do
    end subroutine data_only_locals

    !> The dummy arguments of procedure u that nothing in it refers to
    !> (their declarations, and an interface body for a dummy procedure,
    !> are no references), as gfortran's -Wunused-dummy-argument: at, their
    !> places in the argument list. Not those of a procedure named in fixed
    !> (one bound to a type, passed as an actual argument or the target of a
    !> procedure pointer, whose interface others fix), of a separate module
    !> procedure (whose interface body fixes it), an alternate return (*),
    !> nor an INTENT(OUT) dummy that is ALLOCATABLE, polymorphic or of
    !> derived type.
    subroutine unused_dummies(u, fixed, at)
        integer, value :: u
        character(*), intent(in) :: fixed
        integer, allocatable, intent(out) :: at(:)
        integer :: k, j, st, args
        allocate (at(0))
        if (u <= 0) return
        if (nodes(u)%kind /= N_FUNCTION .or. .not. allocated(nodes(u)%name)) return
        if (index(nodes(u)%name, ' ') > 0) return
        if (iand(nodes(u)%ival, int(FN_MODULE + FN_MODPROC + FN_SEPARATE + FN_FROMSUB, kind=i8)) /= 0) return
        if (index(fixed, '|'//nodes(u)%name//'|') > 0) return
        args = nodes(u)%a
        if (args <= 0) return
        if (nkids(args) == 0) return
        cand = [integer ::]
        do k = 1, nkids(args)
            if (nodes(kid(args, k))%name == '*') cycle
            cand = [cand, kid(args, k)]
        end do
        if (size(cand) == 0) return
        if (allocated(is_cand)) deallocate (is_cand, visited)
        allocate (is_cand(size(nodes)), visited(size(nodes)))
        is_cand = .false.
        visited = .false.
        is_cand(cand) = .true.
        ! (Their declarations, and interface bodies of dummy procedures.)
        do k = 1, nkids(u)
            st = kid(u, k)
            select case (nodes(st)%kind)
            case (N_DECL)
                ! (An INTENT(OUT) dummy that is ALLOCATABLE, polymorphic or
                ! of derived type does something on entry: it is
                ! deallocated, or default-initialized.)
                if (iand(nodes(st)%ival, int(DECL_INTENT_OUT, kind=i8)) /= 0 .and. &
                    (iand(nodes(st)%ival, int(DECL_ALLOCATABLE + DECL_CLASS, kind=i8)) /= 0 .or. &
                     nodes(st)%op == BASE_DERIVED)) then
                    do j = 1, nkids(st)
                        call drop(nodes(kid(st, j))%name)
                    end do
                    cycle
                end if
                do j = 1, nkids(st)
                    call mark(kid(st, j))
                end do
            case (N_INTERFACE)
                if (len(nodes(st)%name) > 0) cycle
                do j = 1, nkids(st)
                    call mark(kid(st, j))
                end do
            end select
        end do
        if (allocated(names)) deallocate (names)
        allocate (character(4096) :: names)
        names(1:1) = '|'
        nnames = 1
        call walk(u)
        do k = 1, size(cand)
            if (named(nodes(cand(k))%name)) cycle
            at = [at, cand(k)]
        end do
    contains
        subroutine drop(nm)
            character(*), intent(in) :: nm
            integer :: q
            do q = 1, size(cand)
                if (nodes(cand(q))%name == nm) is_cand(cand(q)) = .false.
            end do
        end subroutine drop

        subroutine mark(x)
            integer, value :: x
            integer :: q
            do q = 1, size(cand)
                if (nodes(cand(q))%name == nodes(x)%name) is_cand(x) = .true.
            end do
        end subroutine mark
    end subroutine unused_dummies

    !> The names of the procedures of the program whose interfaces others fix, as
    !> "|a|b|": bound to a type, passed as an actual argument, the target of
    !> a procedure pointer (assigned, or as its initializer).
    function fixed_interfaces() result(fixed)
        character(:), allocatable :: fixed
        integer :: n, j, x
        fixed = '|'
        do n = 1, size(nodes)
            select case (nodes(n)%kind)
            case (N_BINDING)
                if (nodes(n)%a > 0) then
                    call put(nodes(n)%a)
                else if (allocated(nodes(n)%name)) then
                    fixed = fixed//nodes(n)%name//'|'
                end if
                do j = 1, nkids(n)
                    call put(kid(n, j))
                end do
            case (N_PTR_ASSIGN)
                call put(nodes(n)%b)
            case (N_CALL, N_CALL_STMT)
                do j = 1, nkids(n)
                    x = kid(n, j)
                    if (nodes(x)%kind == N_KWARG) x = nodes(x)%a
                    call put(x)
                end do
            case (N_DECL)
                if (nodes(n)%op /= BASE_PROCEDURE) cycle
                do j = 1, nkids(n)
                    call put(nodes(kid(n, j))%a)
                end do
            end select
        end do
    contains
        subroutine put(x)
            integer, value :: x
            if (x <= 0 .or. x > size(nodes)) return
            if (nodes(x)%kind /= N_NAME) return
            if (.not. allocated(nodes(x)%name)) return
            fixed = fixed//nodes(x)%name//'|'
        end subroutine put
    end function fixed_interfaces

    !> The PRIVATE entities of module m that nothing in m refers to (a
    !> PRIVATE or PUBLIC statement is no reference, nor a procedure's own
    !> name inside it): ents are their nodes (N_ENTITY of a variable or
    !> named constant, N_FUNCTION, N_TYPEDEF, N_INTERFACE of a generic name,
    !> N_ARGLIST of a namelist group), what says which ('variable',
    !> 'named constant', 'procedure', 'type', 'generic interface',
    !> 'namelist'). PRIVATE by an attribute, a PRIVATE statement naming it,
    !> or a PRIVATE statement for the module's default; not separate module
    !> procedures, operators and assignments.
    subroutine unused_private(m, ents, what)
        integer, value :: m
        integer, allocatable, intent(out) :: ents(:)
        character(17), allocatable, intent(out) :: what(:)
        character(17), allocatable :: cwhat(:)
        character(:), allocatable :: priv, pub
        logical :: default_private
        integer :: k, j, x, e
        allocate (ents(0), what(0), cwhat(0))
        cand = [integer ::]
        if (m <= 0) return
        if (nodes(m)%kind /= N_MODULE) return
        default_private = .false.
        priv = '|'
        pub = '|'
        do k = 1, nkids(m)
            x = kid(m, k)
            if (nodes(x)%kind /= N_ACCESS) cycle
            if (nkids(x) == 0) then
                if (nodes(x)%ival == 1) default_private = .true.
            end if
            do j = 1, nkids(x)
                if (nodes(x)%ival == 1) then
                    priv = priv//nodes(kid(x, j))%name//'|'
                else
                    pub = pub//nodes(kid(x, j))%name//'|'
                end if
            end do
        end do
        do k = 1, nkids(m)
            x = kid(m, k)
            select case (nodes(x)%kind)
            case (N_DECL)
                if (nodes(x)%op == BASE_PROCEDURE) cycle
                if (iand(nodes(x)%ival, int(DECL_BIND, kind=i8)) /= 0) cycle
                do j = 1, nkids(x)
                    e = kid(x, j)
                    if (iand(nodes(x)%ival, int(DECL_PUBLIC, kind=i8)) /= 0) cycle
                    if (iand(nodes(x)%ival, int(DECL_PRIVATE, kind=i8)) == 0 .and. .not. is_priv(nodes(e)%name)) cycle
                    if (iand(nodes(x)%ival, int(DECL_PARAMETER, kind=i8)) /= 0) then
                        call put(e, 'named constant')
                    else
                        call put(e, 'variable')
                    end if
                end do
            case (N_FUNCTION)
                if (iand(nodes(x)%ival, int(FN_MODULE + FN_MODPROC, kind=i8)) /= 0) cycle
                if (is_priv(nodes(x)%name)) call put(x, 'procedure')
            case (N_TYPEDEF)
                if (nodes(x)%ival == 2) cycle
                if (nodes(x)%ival == 1 .or. is_priv(nodes(x)%name)) call put(x, 'type')
            case (N_INTERFACE)
                if (len(nodes(x)%name) == 0 .or. index(nodes(x)%name, '(') > 0) cycle
                if (is_priv(nodes(x)%name)) call put(x, 'generic interface')
            case (N_NAMELIST)
                do j = 1, nkids(x)
                    if (is_priv(nodes(kid(x, j))%name)) call put(kid(x, j), 'namelist')
                end do
            end select
        end do
        if (size(cand) == 0) return
        if (allocated(is_cand)) deallocate (is_cand, visited)
        allocate (is_cand(size(nodes)), visited(size(nodes)))
        is_cand = .false.
        is_cand(cand) = .true.
        visited = .false.
        if (allocated(names)) deallocate (names)
        allocate (character(4096) :: names)
        names(1:1) = '|'
        nnames = 1
        skip_access = .true.
        visited(m) = .true.
        do k = 1, nkids(m)
            x = kid(m, k)
            owner = ''
            if (nodes(x)%kind == N_FUNCTION) owner = nodes(x)%name
            call walk(x)
        end do
        owner = ''
        skip_access = .false.
        do k = 1, size(cand)
            if (named(nodes(cand(k))%name)) cycle
            ents = [ents, cand(k)]
            what = [what, cwhat(k)]
        end do
    contains
        logical function is_priv(nm)
            character(*), intent(in) :: nm
            if (index(pub, '|'//nm//'|') > 0) then
                is_priv = .false.
            else
                is_priv = default_private .or. index(priv, '|'//nm//'|') > 0
            end if
        end function is_priv

        subroutine put(x, w)
            integer, value :: x
            character(*), intent(in) :: w
            cand = [cand, x]
            cwhat = [character(17) :: cwhat, w]
        end subroutine put
    end subroutine unused_private

    !> The labeled statements of program unit u (its BLOCK constructs too,
    !> not its internal procedures, whose labels are their own) that no
    !> statement of u refers to: no GO TO, computed GO TO, arithmetic IF,
    !> ERR=, END= or EOR=, nor a DO loop it ends (do_ends); as gfortran's
    !> -Wunused-label. (An assigned GO TO is a SELECT CASE of GO TOs; FORMAT
    !> statements are the parser's, see unused_formats.)
    subroutine unused_labels(u, stmts)
        integer, value :: u
        integer, allocatable, intent(out) :: stmts(:)
        integer, allocatable :: defs(:)
        logical, allocatable :: used(:)
        integer :: k
        allocate (stmts(0), defs(0), used(99999))
        used = .false.
        if (u <= 0) return
        do k = 1, nkids(u)
            call scan(kid(u, k))
        end do
        do k = 1, ndo_ends
            if (do_ends(k) < 1 .or. do_ends(k) > size(nodes)) cycle
            if (nodes(do_ends(k))%label > 0 .and. nodes(do_ends(k))%label <= 99999) &
                used(nodes(do_ends(k))%label) = used(nodes(do_ends(k))%label) .or. any(defs == do_ends(k))
        end do
        do k = 1, size(defs)
            if (.not. used(nodes(defs(k))%label)) stmts = [stmts, defs(k)]
        end do
    contains
        recursive subroutine scan(n)
            integer, value :: n
            integer :: j, b, ios
            integer(i8) :: l
            if (n <= 0 .or. n > size(nodes)) return
            select case (nodes(n)%kind)
            case (N_FUNCTION, N_CONTAINS, N_INTERFACE, N_TYPEDEF, N_ENUM_TYPE, N_USE)
                return
            case (N_GOTO)
                if (nodes(n)%op /= 1) call use(nodes(n)%ival)
                do j = 1, nkids(n)
                    call use(nodes(kid(n, j))%ival)
                end do
                if (nodes(n)%label > 0) defs = [defs, n]
                return
            case (N_ARITH_IF)
                do j = 1, nkids(n)
                    call use(nodes(kid(n, j))%ival)
                end do
                if (nodes(n)%label > 0) defs = [defs, n]
                return
            case (N_KWARG)
                select case (nodes(n)%name)
                case ('err', 'end', 'eor')
                    b = nodes(n)%a
                    if (b > 0 .and. b <= size(nodes)) then
                        if (nodes(b)%kind == N_INT) then
                            read (nodes(b)%name, *, iostat=ios) l
                            if (ios == 0) call use(l)
                            call use(nodes(b)%ival)
                        end if
                    end if
                end select
            end select
            if (nodes(n)%label > 0 .and. nodes(n)%label <= 99999) defs = [defs, n]
            b = nodes(n)%branches
            if (nodes(n)%kind /= N_ACCESS .and. b > 0 .and. b <= size(nodes)) then
                if (nodes(b)%kind == N_ARGLIST) then
                    do j = 1, nkids(b)
                        call use(nodes(kid(b, j))%ival)
                    end do
                end if
            end if
            do j = 1, nkids(n)
                call scan(kid(n, j))
            end do
        end subroutine scan

        subroutine use(l)
            integer(i8), intent(in) :: l
            if (l >= 1 .and. l <= 99999) used(l) = .true.
        end subroutine use
    end subroutine unused_labels

    !> The names of the ONLY lists of the USE statements of unit u (a main
    !> program, procedure or module) that nothing in u, its internal or
    !> module procedures included, refers to: ents are their N_NAME nodes
    !> (the local name of a rename), uses their USE statements. Not defined
    !> operators and assignment; in a module, not the names it makes PUBLIC
    !> (its default, or a PUBLIC statement), which it passes on to its users.
    !> By name, as unused_locals.
    subroutine unused_only(u, ents, uses)
        integer, value :: u
        integer, allocatable, intent(out) :: ents(:), uses(:)
        integer, allocatable :: cuse(:)
        character(:), allocatable :: priv, pub
        logical :: default_private
        integer :: k, j, x, e
        allocate (ents(0), uses(0), cuse(0))
        cand = [integer ::]
        if (u <= 0) return
        select case (nodes(u)%kind)
        case (N_PROGRAM, N_FUNCTION, N_MODULE)
        case default
            return
        end select
        default_private = .false.
        priv = '|'
        pub = '|'
        if (nodes(u)%kind == N_MODULE) then
            do k = 1, nkids(u)
                x = kid(u, k)
                if (nodes(x)%kind /= N_ACCESS) cycle
                if (nkids(x) == 0 .and. nodes(x)%ival == 1) default_private = .true.
                do j = 1, nkids(x)
                    if (nodes(x)%ival == 1) then
                        priv = priv//nodes(kid(x, j))%name//'|'
                    else
                        pub = pub//nodes(kid(x, j))%name//'|'
                    end if
                end do
            end do
        end if
        do k = 1, nkids(u)
            x = kid(u, k)
            if (nodes(x)%kind /= N_USE) cycle
            if (nodes(x)%ival /= 1) cycle
            do j = 1, nkids(x)
                e = kid(x, j)
                if (index(nodes(e)%name, '(') > 0) cycle
                if (nodes(u)%kind == N_MODULE) then
                    if (index(pub, '|'//nodes(e)%name//'|') > 0) cycle
                    if (.not. default_private .and. index(priv, '|'//nodes(e)%name//'|') == 0) cycle
                end if
                cand = [cand, e]
                cuse = [cuse, x]
            end do
        end do
        if (size(cand) == 0) return
        if (allocated(is_cand)) deallocate (is_cand, visited)
        allocate (is_cand(size(nodes)), visited(size(nodes)))
        is_cand = .false.
        is_cand(cand) = .true.
        visited = .false.
        if (allocated(names)) deallocate (names)
        allocate (character(4096) :: names)
        names(1:1) = '|'
        nnames = 1
        owner = ''
        skip_use = .true.
        skip_access = .true.
        call walk(u)
        skip_use = .false.
        skip_access = .false.
        do k = 1, size(cand)
            if (named(nodes(cand(k))%name)) cycle
            ents = [ents, cand(k)]
            uses = [uses, cuse(k)]
        end do
    end subroutine unused_only

    subroutine add(nm)
        character(*), intent(in) :: nm
        character(:), allocatable :: tmp
        if (allocated(owner)) then
            if (len(owner) > 0 .and. nm == owner) return
        end if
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
