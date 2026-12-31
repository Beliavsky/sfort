! SPDX-License-Identifier: MIT
!> Part of the compiler (see sf_compiler.f90): references.
submodule (sf_compiler) sf_compiler_references
    implicit none
    !> The IS_CONTIGUOUS call whose keyword argument is being canonicalized.
    integer :: contig_call = 0

contains

    ! ------------------------------------------------------------ derived types: references
    !> Resolve designator n (a variable of derived type, an element of one, or
    !> a component reference) into sr. On return sr%dt is the type when the
    !> designator is a structure, or 0 when it is a leaf (sr%leaf_ty etc.).
    module recursive subroutine resolve(n, sr, found)
        integer, value :: n
        type(sref_t), intent(out) :: sr
        logical, intent(out) :: found
        integer :: id, c, dt, k
        type(sref_t) :: parent
        logical :: pfound
        found = .false.
        sr%dt = 0
        select case (nodes(n)%kind)
        case (N_NAME, N_CALL)
            id = lookup(nodes(n)%name)
            if (id == 0) return
            if (syms(id)%ty /= TY_DT .or. syms(id)%proc > 0) return
            found = .true.
            sr%dt = syms(id)%dt
            sr%path = nodes(n)%name
            sr%nlev = 1
            sr%lev_rank(1) = syms(id)%rank
            sr%lev_node(1) = 0
            if (nodes(n)%kind == N_CALL) sr%lev_node(1) = n
            sr%base = id
        case (N_COMPONENT)
            call resolve(nodes(n)%a, parent, pfound)
            ! (z%re and z%im of COMPLEX z are not components: complex_part.)
            if (complex_base(nodes(n)%a, parent, pfound)) return
            if (.not. pfound .or. parent%dt == 0) then
                ! (The result of a function is a value, not a variable.)
                if (nodes(nodes(n)%a)%kind == N_CALL .and. .not. pfound) then
                    id = lookup(nodes(nodes(n)%a)%name)
                    if (id == 0) then
                        k = 1
                    else if (syms(id)%proc > 0) then
                        k = 1
                    else
                        k = 0
                    end if
                    if (k == 1) call error_at(n, 'a component of a function result, as in f(x)%'// &
                        nodes(n)%name//', is not Fortran; name the value first: associate (t => f(x)) ... t%'// &
                        nodes(n)%name//' ... end associate')
                end if
                call error_at(n, 'only a variable of derived type has components, such as "%'//nodes(n)%name//'"')
            end if
            dt = parent%dt
            c = 0
            do k = 1, dtypes(dt)%ncomp
                if (dtypes(dt)%comps(k)%name == nodes(n)%name) c = k
            end do
            ! An inherited component: through the parent component(s).
            do while (c == 0 .and. dtypes(dt)%parent /= 0)
                if (component_path_len(dt, nodes(n)%name) == 0) exit
                if (parent%nlev == size(parent%lev_node)) call error_at(n, 'components are nested too deeply')
                parent%nlev = parent%nlev + 1
                parent%path = parent%path//'%'//dtypes(dt)%comps(1)%name
                parent%lev_rank(parent%nlev) = 0
                parent%lev_node(parent%nlev) = 0
                dt = dtypes(dt)%parent
                parent%dt = dt
                do k = 1, dtypes(dt)%ncomp
                    if (dtypes(dt)%comps(k)%name == nodes(n)%name) c = k
                end do
            end do
            if (c == 0) call error_at(n, dt_name(dt)//' has no component "'//nodes(n)%name//'"')
            if (hidden_component(dt, c)) call error_at(n, 'component "'//nodes(n)%name//'" of '//dt_name(dt)// &
                                                       ' is PRIVATE to its module')
            sr = parent
            found = .true.
            if (sr%nlev == size(sr%lev_node)) call error_at(n, 'components are nested too deeply')
            sr%nlev = sr%nlev + 1
            sr%path = sr%path//'%'//nodes(n)%name
            sr%lev_rank(sr%nlev) = dtypes(dt)%comps(c)%rank
            sr%lev_node(sr%nlev) = 0
            if (nkids(n) > 0) sr%lev_node(sr%nlev) = n
            sr%dt = dtypes(dt)%comps(c)%dt
            sr%leaf_ty = dtypes(dt)%comps(c)%ty
            ! A CHARACTER scalar component with one range is a substring: p%name(1:3).
            sr%substring = 0
            if (sr%dt == 0 .and. sr%leaf_ty == TY_STR .and. dtypes(dt)%comps(c)%rank == 0 .and. nkids(n) == 1) then
                if (nodes(kid(n, 1))%kind == N_RANGE) then
                    sr%substring = kid(n, 1)
                    sr%lev_node(sr%nlev) = 0
                end if
            end if
        end select
    contains
        !> Whether n is z%re or z%im of COMPLEX z (base b, resolved as
        !> parent if pfound).
        logical function complex_base(b, parent, pfound) result(yes)
            integer, value :: b
            type(sref_t), intent(in) :: parent
            logical, intent(in) :: pfound
            integer :: id
            yes = .false.
            if (nodes(n)%name /= 're' .and. nodes(n)%name /= 'im') return
            if (nkids(n) > 0) return
            select case (nodes(b)%kind)
            case (N_NAME, N_CALL)
                id = lookup(nodes(b)%name)
                if (id == 0) return
                yes = syms(id)%proc == 0 .and. is_complex(syms(id)%ty)
            case (N_COMPONENT)
                yes = pfound .and. parent%dt == 0 .and. is_complex(parent%leaf_ty)
            end select
        end function complex_base
    end subroutine resolve

    !> Reference to leaf m of structure sr (or, with m = 0, to the leaf sr
    !> itself): the hidden variable with subscripts for every dimension.
    module function leaf_node(sr, m) result(e)
        type(sref_t), intent(in) :: sr
        integer, value :: m
        integer :: e, lev, j, inner, sub
        logical :: explicit
        character(:), allocatable :: full
        full = sr%path
        inner = 0
        if (m > 0) then
            full = full//'%'//dtypes(sr%dt)%leaves(m)%path
            inner = dtypes(sr%dt)%leaves(m)%rank
        end if
        explicit = .false.
        do lev = 1, sr%nlev
            if (sr%lev_node(lev) /= 0) then
                explicit = .true.
                if (nkids(sr%lev_node(lev)) /= sr%lev_rank(lev)) &
                    call error_at(sr%lev_node(lev), 'this has rank '//int_str(int(sr%lev_rank(lev), kind=i8))// &
                                  ', but '//int_str(int(nkids(sr%lev_node(lev)), kind=i8))//' subscripts are given')
            end if
        end do
        if (.not. explicit) then
            e = new_node(N_NAME, at_line, at_col)
            nodes(e)%name = full
        else
            e = new_node(N_CALL, at_line, at_col)
            nodes(e)%name = full
            do j = 1, inner
                sub = new_node(N_RANGE, at_line, at_col)
                ! (The whole component: its bounds are its own.)
                nodes(sub)%op = 1
                call add_kid(e, sub)
            end do
            do lev = sr%nlev, 1, -1
                if (sr%lev_node(lev) /= 0) then
                    do j = 1, nkids(sr%lev_node(lev))
                        call add_kid(e, kid(sr%lev_node(lev), j))
                    end do
                else
                    do j = 1, sr%lev_rank(lev)
                        sub = new_node(N_RANGE, at_line, at_col)
                        ! (The rightmost part, whole: its bounds are its own.)
                        if (lev == sr%nlev .and. m == 0) nodes(sub)%op = 1
                        call add_kid(e, sub)
                    end do
                end if
            end do
        end if
        if (.not. raw_leaf) then
            ! A leaf that is an ALLOCATABLE array of each element: a window.
            j = lookup(full)
            if (j > 0) then
                if (syms(j)%ragged) e = ragged_ref(e, j)
            end if
        end if
        if (m == 0 .and. sr%substring /= 0) then
            if (nodes(e)%kind == N_NAME) then
                nodes(e)%kind = N_CALL
                call add_kid(e, sr%substring)
            else
                sub = new_node(N_SUBSTR, at_line, at_col)
                nodes(sub)%a = e
                nodes(sub)%b = sr%substring
                e = sub
            end if
        end if
    end function leaf_node

    !> Expression e of a declaration (a bound or a length) canonicalized, as
    !> statements are, so that generic calls in it are resolved: its node.
    module recursive integer function canon_expr(e) result(r)
        integer, value :: e
        logical :: keep
        r = e
        if (e <= 0) return
        keep = canonicalizing
        canonicalizing = .true.
        call canon_tree(e)
        r = canon_leaf(e)
        canonicalizing = keep
    end function canon_expr

    ! ------------------------------------------------------------ implied DOs over boxes
    !> An array constructor whose implied DO uses an ALLOCATABLE component of
    !> an element of an array of structures, [(a(i)%c, i = 1, n)], which a
    !> window (bound once for a statement) cannot follow, is built before its
    !> statement in a hidden array h, item by item: h = [h, item], the implied
    !> DO a DO loop. Before a statement is canonicalized (which also turns the
    !> components in the statements inside it into windows), mark = .true.
    !> marks such constructors in it and its statements and renames each
    !> implied-DO variable to a hidden one (the loop's, so that the program's
    !> variable of that name is untouched and the windows index with it);
    !> afterwards, mark = .false. builds those of the statement itself and
    !> replaces them by h.
    module recursive subroutine lower_box_implied_dos(s, mark)
        integer, value :: s
        logical, intent(in) :: mark
        integer :: i, k
        if (.not. mark .and. nmarked_cons == 0) return
        if (mark) then
            call sec_walk(s, .true.)
            call walk_all(s, .false.)
            return
        end if
        call walk(nodes(s)%a)
        call walk(nodes(s)%b)
        call walk(nodes(s)%c)
        call walk(nodes(s)%d)
        do i = 1, nkids(s)
            k = kid(s, i)
            if (nodes(k)%kind == N_ARM) then
                call walk(nodes(k)%a)
            else if (.not. is_statement(k)) then
                call walk(k)
            end if
        end do
    contains
        !> Sections x(lo:hi:st) of a rank-1 array of structures with ALLOCATABLE
        !> components (each element's own arrays, in boxes), where they are
        !> values (not targets, nor arguments that may be changed), become
        !> [(x($k), $k = lo, hi, st)]: the elements, which the array
        !> constructors of structures take.
        recursive subroutine sec_walk(n, allowed)
            integer, value :: n
            logical, intent(in) :: allowed
            integer :: j, k
            if (n <= 0) return
            if (is_statement(n)) then
                select case (nodes(n)%kind)
                case (N_ASSIGN)
                    call sec_walk(nodes(n)%a, .false.)
                    call sec_walk(nodes(n)%b, .true.)
                case (N_PTR_ASSIGN, N_ALLOCATE, N_DEALLOCATE, N_NULLIFY, N_READ, N_DECL)
                    return
                case (N_CALL_STMT)
                    do j = 1, nkids(n)
                        call sec_walk(kid(n, j), intent_in_arg(n, j))
                    end do
                case default
                    call sec_walk(nodes(n)%b, .true.)
                    call sec_walk(nodes(n)%c, .true.)
                    call sec_walk(nodes(n)%d, .true.)
                    if (nodes(n)%kind /= N_DO) call sec_walk(nodes(n)%a, .true.)
                    do j = 1, nkids(n)
                        k = kid(n, j)
                        if (nodes(k)%kind == N_ARM) then
                            call sec_walk(nodes(k)%a, .true.)
                            call sec_kids(k)
                        else
                            call sec_walk(k, .true.)
                        end if
                    end do
                end select
                return
            end if
            if (nodes(n)%kind == N_CALL) then
                if (allowed .and. box_section(n)) then
                    call section_elements(n)
                    return
                end if
                ! (Subscripts and arguments are values.)
                do j = 1, nkids(n)
                    call sec_walk(kid(n, j), .true.)
                end do
                return
            end if
            if (nodes(n)%kind == N_COMPONENT) then
                ! (Not the parent of a component: x(2:3)%c.)
                call sec_walk(nodes(n)%a, .false.)
                do j = 1, nkids(n)
                    call sec_walk(kid(n, j), .true.)
                end do
                return
            end if
            if (nodes(n)%kind == N_KWARG) then
                call sec_walk(nodes(n)%a, allowed)
                return
            end if
            call sec_walk(nodes(n)%a, allowed)
            call sec_walk(nodes(n)%b, allowed)
            call sec_walk(nodes(n)%c, allowed)
            call sec_walk(nodes(n)%d, allowed)
            do j = 1, nkids(n)
                call sec_walk(kid(n, j), allowed)
            end do
        end subroutine sec_walk

        recursive subroutine sec_kids(n)
            integer, value :: n
            integer :: j
            do j = 1, nkids(n)
                call sec_walk(kid(n, j), .true.)
            end do
        end subroutine sec_kids

        !> Whether argument j of CALL c is an INTENT(IN) dummy of the
        !> subroutine (a specific one, not a generic: then not known yet).
        logical function intent_in_arg(c, j) result(yes)
            integer, value :: c, j
            integer :: id, pid, a, e, pos, q
            yes = .false.
            id = lookup(nodes(c)%name)
            if (id == 0) return
            if (syms(id)%proc <= 0) return
            pid = syms(id)%proc
            if (.not. allocated(procs(pid)%oname)) return
            a = kid(c, j)
            if (nodes(a)%kind == N_KWARG) then
                do e = 1, procs(pid)%ono
                    if (procs(pid)%oname(e)%s == nodes(a)%name) yes = procs(pid)%ointent(e) == INTENT_IN
                end do
                return
            end if
            pos = 0
            do q = 1, j
                if (nodes(kid(c, q))%kind /= N_KWARG) pos = pos + 1
            end do
            if (pos >= 1 .and. pos <= procs(pid)%ono) yes = procs(pid)%ointent(pos) == INTENT_IN
        end function intent_in_arg

        !> Whether n is a section x(lo:hi:st) of a rank-1 array of structures
        !> whose type has ALLOCATABLE components of intrinsic type.
        logical function box_section(n) result(yes)
            integer, value :: n
            integer :: id, m, dt
            yes = .false.
            if (nkids(n) /= 1) return
            if (nodes(kid(n, 1))%kind /= N_RANGE) return
            id = lookup(nodes(n)%name)
            if (id == 0) return
            if (syms(id)%ty /= TY_DT .or. syms(id)%proc /= 0 .or. syms(id)%rank /= 1 .or. syms(id)%ptr_leaves) return
            dt = syms(id)%dt
            if (dt <= 0) return
            do m = 1, dtypes(dt)%nleaf
                if (dtypes(dt)%leaves(m)%alloc .and. dtypes(dt)%leaves(m)%ptr_dt == 0) yes = .true.
            end do
        end function box_section

        !> Section n becomes [(x($k), $k = lo, hi, st)].
        subroutine section_elements(n)
            integer, value :: n
            integer :: r, v, ido, el, x, lo, hi, one
            character(:), allocatable :: xname
            xname = nodes(n)%name
            r = kid(n, 1)
            nhidden = nhidden + 1
            v = add_symbol('$k'//int_str(int(nhidden, kind=i8)), TY_I8, new_slot(BANK_INT, '', .false.), .false.)
            lo = nodes(r)%a
            if (lo == 0) lo = bound_of('lbound', xname, n)
            hi = nodes(r)%b
            if (hi == 0) hi = bound_of('ubound', xname, n)
            ido = new_node(N_IMPLIED_DO, nodes(n)%line, nodes(n)%col)
            el = new_node(N_CALL, nodes(n)%line, nodes(n)%col)
            nodes(el)%name = xname
            x = new_node(N_NAME, nodes(n)%line, nodes(n)%col)
            nodes(x)%name = syms(v)%name
            call add_kid(el, x)
            call add_kid(ido, el)
            x = new_node(N_NAME, nodes(n)%line, nodes(n)%col)
            nodes(x)%name = syms(v)%name
            nodes(ido)%a = x
            nodes(ido)%b = lo
            nodes(ido)%c = hi
            nodes(ido)%d = nodes(r)%c
            one = 0
            nodes(n)%kind = N_ARRAY_CONS
            nodes(n)%name = ''
            nodes(n)%op = 0
            nodes(n)%nk = 0
            call add_kid(n, ido)
        end subroutine section_elements

        integer function bound_of(fn, xname, at) result(e)
            character(*), intent(in) :: fn, xname
            integer, value :: at
            integer :: x, one
            e = new_node(N_CALL, nodes(at)%line, nodes(at)%col)
            nodes(e)%name = fn
            x = new_node(N_NAME, nodes(at)%line, nodes(at)%col)
            nodes(x)%name = xname
            call add_kid(e, x)
            one = new_node(N_INT, nodes(at)%line, nodes(at)%col)
            nodes(one)%name = '1'
            nodes(one)%ival = 1
            call add_kid(e, one)
        end function bound_of

        !> The constructors in the tree at n: those of the statement itself
        !> (nested = .false.) built now, before it is canonicalized (generic
        !> calls are resolved then), those of the statements in it marked.
        recursive subroutine walk_all(n, nested)
            integer, value :: n
            logical, intent(in) :: nested
            integer :: j, x, v, m
            logical :: found, inner
            character(:), allocatable :: var
            if (n <= 0) return
            inner = nested .or. (n /= s .and. is_statement(n))
            if (nodes(n)%kind == N_PTR_ASSIGN) call early_alias(n)
            if (nodes(n)%kind == N_ARRAY_CONS) then
                found = .false.
                do j = 1, nkids(n)
                    x = kid(n, j)
                    if (nodes(x)%kind /= N_IMPLIED_DO) cycle
                    if (.not. uses_box(x)) cycle
                    found = .true.
                    ! (The loop's variable, hidden.)
                    var = nodes(nodes(x)%a)%name
                    nhidden = nhidden + 1
                    v = add_symbol('$k'//int_str(int(nhidden, kind=i8)), TY_I8, new_slot(BANK_INT, '', .false.), .false.)
                    do m = 1, nkids(x)
                        call rename(kid(x, m), var, syms(v)%name)
                    end do
                    nodes(nodes(x)%a)%name = syms(v)%name
                end do
                if (found .and. .not. inner) then
                    call lower_cons(n, .true.)
                    return
                end if
                if (found) then
                    if (.not. allocated(marked_cons)) allocate (marked_cons(16))
                    if (nmarked_cons == size(marked_cons)) call grow_marked()
                    nmarked_cons = nmarked_cons + 1
                    marked_cons(nmarked_cons) = n
                end if
            end if
            call walk_all(nodes(n)%a, inner)
            call walk_all(nodes(n)%b, inner)
            call walk_all(nodes(n)%c, inner)
            call walk_all(nodes(n)%d, inner)
            do j = 1, nkids(n)
                call walk_all(kid(n, j), inner)
            end do
        end subroutine walk_all

        !> p => x(i), for a pointer p to a type that is aliasable (with
        !> ALLOCATABLE components) and x a rank-1 array of the type: p points into x, known
        !> before the statements around it are canonicalized (which
        !> dereference p). gen_dt_ptr_assign checks the assignment itself.
        subroutine early_alias(n)
            integer, value :: n
            integer :: t, v, hid, aid, dt
            t = nodes(n)%a
            v = nodes(n)%b
            if (t <= 0 .or. v <= 0) return
            if (nodes(t)%kind /= N_NAME .or. nodes(v)%kind /= N_CALL) return
            hid = lookup(nodes(t)%name//'$h')
            if (hid == 0) return
            dt = syms(hid)%ptr_dt
            if (dt == 0) return
            if (.not. aliasable(dt) .or. syms(hid)%alias_of /= 0) return
            aid = lookup(nodes(v)%name)
            if (aid == 0) return
            if (syms(aid)%dt /= dt .or. syms(aid)%rank /= 1 .or. syms(aid)%ty /= TY_DT) return
            if (nkids(v) /= 1) return
            if (nodes(kid(v, 1))%kind == N_RANGE .or. nodes(kid(v, 1))%kind == N_KWARG) return
            syms(hid)%alias_of = aid
        end subroutine early_alias

        subroutine grow_marked()
            integer, allocatable :: tmp(:)
            allocate (tmp(2*size(marked_cons)))
            tmp(1:nmarked_cons) = marked_cons(1:nmarked_cons)
            call move_alloc(tmp, marked_cons)
        end subroutine grow_marked

        !> Build the marked constructors among the expressions at n.
        recursive subroutine walk(n)
            integer, value :: n
            integer :: j
            if (n <= 0) return
            if (is_statement(n)) return
            if (nodes(n)%kind == N_ARRAY_CONS) then
                do j = 1, nmarked_cons
                    if (marked_cons(j) == n) then
                        marked_cons(j) = marked_cons(nmarked_cons)
                        nmarked_cons = nmarked_cons - 1
                        call lower_cons(n, .false.)
                        return
                    end if
                end do
            end if
            call walk(nodes(n)%a)
            call walk(nodes(n)%b)
            call walk(nodes(n)%c)
            call walk(nodes(n)%d)
            do j = 1, nkids(n)
                call walk(kid(n, j))
            end do
        end subroutine walk

        !> Whether n refers to an ALLOCATABLE component of an element of an
        !> array of structures, as in a(i)%c.
        recursive logical function uses_box(n) result(yes)
            integer, value :: n
            integer :: j, base, id, c
            yes = .false.
            if (n <= 0) return
            if (nodes(n)%kind == N_COMPONENT) then
                base = nodes(n)%a
                if (base > 0) then
                    if (nodes(base)%kind == N_CALL) then
                        id = lookup(nodes(base)%name)
                        if (id > 0) then
                            if (syms(id)%dt > 0 .and. syms(id)%rank > 0) then
                                do c = 1, dtypes(syms(id)%dt)%ncomp
                                    if (dtypes(syms(id)%dt)%comps(c)%name /= nodes(n)%name) cycle
                                    ! (Of derived type: the component's flag; otherwise its leaf's.)
                                    if (dtypes(syms(id)%dt)%comps(c)%alloc) yes = .true.
                                    if (dtypes(syms(id)%dt)%comps(c)%dt == 0) then
                                        if (dtypes(syms(id)%dt)%leaves(dtypes(syms(id)%dt)%comps(c)%leaf0)%alloc) &
                                            yes = .true.
                                    end if
                                end do
                                if (yes) return
                            end if
                        end if
                    end if
                end if
            end if
            yes = uses_box(nodes(n)%a) .or. uses_box(nodes(n)%b) .or. uses_box(nodes(n)%c) .or. &
                  uses_box(nodes(n)%d)
            if (yes) return
            do j = 1, nkids(n)
                if (uses_box(kid(n, j))) then
                    yes = .true.
                    return
                end if
            end do
        end function uses_box

        !> Build constructor cons in a hidden array, which then replaces it;
        !> raw: cons is not canonicalized yet.
        recursive subroutine lower_cons(cons, raw)
            integer, value :: cons
            logical, intent(in) :: raw
            integer :: j, m, x, item, dt, ty, v, loop, asg, app, al, ref, zero, e, shp, rng, keep_clen, &
                       keep_len_node, pc, lid
            logical :: keep, hidden_do
            character(:), allocatable :: h
            call locate(cons)
            ! The type of the elements: that of the first item.
            item = kid(cons, 1)
            if (nodes(item)%kind == N_IMPLIED_DO) item = kid(item, 1)
            if (raw) then
                ! (A copy of it canonicalized, components becoming leaves,
                ! windows not bound; inside a constructor, since canonicalizing
                ! replaces the kids of a node.)
                e = new_node(N_ARRAY_CONS, nodes(cons)%line, nodes(cons)%col)
                item = copy_tree(item)
                call add_kid(e, item)
                keep = canonicalizing
                canonicalizing = .true.
                call canon_tree(e)
                canonicalizing = keep
                item = kid(e, 1)
            end if
            if (is_struct(item, dt)) then
                h = hidden_struct(dt, 1)
                ! (Freed first: a statement in a loop builds it again.)
                do m = 1, dtypes(dt)%nleaf
                    lid = lookup(h//'%'//dtypes(dt)%leaves(m)%path)
                    if (lid > 0) then
                        if (syms(lid)%arr > 0) pc = emit(OP_AFREE, 0, syms(lid)%arr, 0, 0, 0, at_line, at_col)
                    end if
                end do
            else
                ty = value_type(item)
                if (ty == TY_NONE .or. ty == TY_DT) &
                    call error_at(item, 'this item of an array constructor is not supported in an implied DO yet')
                nhidden = nhidden + 1
                h = '$lc'//int_str(int(nhidden, kind=i8))
                e = new_node(N_ENTITY, at_line, at_col)
                nodes(e)%name = h
                shp = new_node(N_SHAPE, at_line, at_col)
                rng = new_node(N_RANGE, at_line, at_col)
                call add_kid(shp, rng)
                keep = static_decl
                keep_clen = decl_clen
                keep_len_node = decl_len_node
                static_decl = .false.
                decl_clen = -1
                decl_len_node = 0
                call declare_array(e, h, ty, shp, .false., .true.)
                static_decl = keep
                decl_clen = keep_clen
                decl_len_node = keep_len_node
                pc = emit(OP_AFREE, 0, syms(lookup(h))%arr, 0, 0, 0, at_line, at_col)
            end if
            ! ALLOCATE (h(0))
            al = new_node(N_ALLOCATE, nodes(cons)%line, nodes(cons)%col)
            ref = new_node(N_CALL, nodes(cons)%line, nodes(cons)%col)
            nodes(ref)%name = h
            zero = new_node(N_INT, nodes(cons)%line, nodes(cons)%col)
            nodes(zero)%name = '0'
            nodes(zero)%ival = 0
            call add_kid(ref, zero)
            call add_kid(al, ref)
            call gen_allocate(al)
            do j = 1, nkids(cons)
                x = kid(cons, j)
                app = new_node(N_ARRAY_CONS, nodes(x)%line, nodes(x)%col)
                v = name_nd(h, x)
                call add_kid(app, v)
                asg = new_node(N_ASSIGN, nodes(x)%line, nodes(x)%col)
                e = name_nd(h, x)
                nodes(asg)%a = e
                nodes(asg)%b = app
                hidden_do = .false.
                if (nodes(x)%kind == N_IMPLIED_DO) hidden_do = index(nodes(nodes(x)%a)%name, '$k') == 1
                if (hidden_do) then
                    ! DO $k = start, end, step: h = [h, items]
                    do m = 1, nkids(x)
                        call add_kid(app, kid(x, m))
                    end do
                    loop = new_node(N_DO, nodes(x)%line, nodes(x)%col)
                    nodes(loop)%name = ''
                    e = name_nd(nodes(nodes(x)%a)%name, x)
                    nodes(loop)%a = e
                    nodes(loop)%b = nodes(x)%b
                    nodes(loop)%c = nodes(x)%c
                    nodes(loop)%d = nodes(x)%d
                    call add_kid(loop, asg)
                    call gen_stmt(loop)
                else
                    call add_kid(app, x)
                    call gen_stmt(asg)
                end if
            end do
            call locate(cons)
            ! The constructor becomes a reference to h.
            nodes(cons)%kind = N_NAME
            nodes(cons)%name = h
            nodes(cons)%nk = 0
            nodes(cons)%op = 0
        end subroutine lower_cons

        integer function name_nd(nm, at) result(e)
            character(*), intent(in) :: nm
            integer, value :: at
            e = new_node(N_NAME, nodes(at)%line, nodes(at)%col)
            nodes(e)%name = nm
        end function name_nd

        !> Names old in tree n become new (an implied-DO variable).
        recursive subroutine rename(n, old, new)
            integer, value :: n
            character(*), intent(in) :: old, new
            integer :: j
            if (n <= 0) return
            if (nodes(n)%kind == N_NAME) then
                if (nodes(n)%name == old) nodes(n)%name = new
                return
            end if
            call rename(nodes(n)%a, old, new)
            call rename(nodes(n)%b, old, new)
            call rename(nodes(n)%c, old, new)
            call rename(nodes(n)%d, old, new)
            do j = 1, nkids(n)
                call rename(kid(n, j), old, new)
            end do
        end subroutine rename

        logical function is_statement(n)
            integer, value :: n
            select case (nodes(n)%kind)
            case (N_ASSIGN, N_IF, N_DO, N_DO_WHILE, N_DO_FOREVER, N_EXIT, N_CYCLE, N_PRINT, N_STOP, N_CONTINUE, &
                  N_CALL_STMT, N_ALLOCATE, N_DEALLOCATE, N_RETURN, N_SELECT, N_READ, N_WHERE, N_IOCTL, N_BLOCK, &
                  N_ASSOCIATE, N_PTR_ASSIGN, N_NULLIFY, N_SELECT_TYPE, N_GOTO, N_ARITH_IF, N_FORALL, N_DO_CONCURRENT, &
                  N_FORALL_PUSH, N_DECL)
                is_statement = .true.
            case default
                is_statement = .false.
            end select
        end function is_statement
    end subroutine lower_box_implied_dos

    ! ------------------------------------------------------------ windows on boxes
    !> Reference e (built by leaf_node) to ragged leaf sid: an element's box
    !> seen through a window, a new array whose subscripts are those of e
    !> that index the box; the others pick the element (they must be scalars).
    module recursive integer function ragged_ref(e, sid) result(r)
        integer, value :: e, sid
        integer :: nb, no, j, idx, w, k
        logical :: whole
        r = e
        if (nodes(e)%kind /= N_CALL) return
        nb = syms(sid)%box_rank
        no = syms(sid)%rank
        if (nkids(e) /= nb + no) return
        idx = new_node(N_CALL, nodes(e)%line, nodes(e)%col)
        nodes(idx)%name = syms(sid)%name
        do j = nb + 1, nb + no
            k = kid(e, j)
            if (nodes(k)%kind == N_RANGE) call error_at(k, 'a section of an array of structures with ALLOCATABLE '// &
                                                         'components is not supported yet; use one element at a time')
            call add_kid(idx, k)
        end do
        whole = .true.
        do j = 1, nb
            k = kid(e, j)
            if (nodes(k)%kind /= N_RANGE) then
                whole = .false.
            else if (nodes(k)%a /= 0 .or. nodes(k)%b /= 0 .or. nodes(k)%c /= 0) then
                whole = .false.
            end if
        end do
        w = new_window(syms(sid)%name, nb, syms(sid)%box_ty, syms(sid)%box_clen, syms(sid)%arr, idx)
        ! (A window on an ALLOCATABLE scalar component is one too.)
        syms(w)%alloc_scalar = syms(sid)%box_scalar
        syms(w)%own_lengths = syms(sid)%box_own
        syms(w)%is_any = syms(sid)%box_any
        syms(w)%ptr_dt = syms(sid)%box_ptr_dt
        syms(w)%own_handles = syms(sid)%box_ptr_dt > 0
        if (syms(sid)%box_hdt > 0) then
            ! (Handles of a CLASS or POINTER component of the elements.)
            syms(w)%ptr_dt = syms(sid)%box_hdt
            syms(w)%is_class = syms(sid)%box_class
        end if
        ! (A component of an object in a heap, one allocated through a pointer
        ! or a CLASS dummy's object, can be a target: its storage is the
        ! box's, which the window shares.)
        syms(w)%is_target = index(syms(sid)%name, '$heap#') == 1
        prog%arrays(syms(w)%arr)%is_scalar = syms(sid)%box_scalar
        if (whole) then
            r = new_node(N_NAME, nodes(e)%line, nodes(e)%col)
            nodes(r)%name = syms(w)%name
        else
            r = new_node(N_CALL, nodes(e)%line, nodes(e)%col)
            nodes(r)%name = syms(w)%name
            do j = 1, nb
                call add_kid(r, kid(e, j))
            end do
        end if
        if (.not. canonicalizing) call bind_window(w)
    contains
        integer function new_window(base, rank, ty, clen, h, at) result(id)
            character(*), intent(in) :: base
            integer, value :: rank, ty, clen, h, at
            integer :: arr
            character(:), allocatable :: wname
            nwindows = nwindows + 1
            wname = '$win'//int_str(int(nwindows, kind=i8))//'('//base//')'
            ! (Messages name the component, not the window.)
            arr = new_array(base, rank)
            call set_array_type(arr, ty)
            if (ty == TY_STR) prog%arrays(arr)%clen = clen
            prog%arrays(arr)%is_allocatable = .true.
            id = add_symbol(wname, ty, 0, .false.)
            syms(id)%rank = rank
            syms(id)%arr = arr
            syms(id)%is_alloc = .true.
            syms(id)%win_h = h
            syms(id)%win_idx = at
        end function new_window
    end function ragged_ref

    !> Component sr of an element of an array of structures, an ALLOCATABLE
    !> array of derived type: a window object, a variable of that type whose
    !> leaves are windows on the element's boxes.
    module recursive integer function window_object(sr) result(r)
        type(sref_t), intent(in) :: sr
        integer :: e1, dt, m, nb1, inner1, no, j, k, idx, wo, w, arr, cr
        logical :: whole
        character(:), allocatable :: wname
        dt = sr%dt
        raw_leaf = .true.
        e1 = leaf_node(sr, 1)
        raw_leaf = .false.
        k = lookup(sr%path//'%'//dtypes(dt)%leaves(1)%path)
        nb1 = syms(k)%box_rank
        no = syms(k)%rank
        inner1 = dtypes(dt)%leaves(1)%rank
        cr = nb1 - inner1
        idx = new_node(N_CALL, at_line, at_col)
        nodes(idx)%name = syms(k)%name
        do j = nb1 + 1, nb1 + no
            if (nodes(kid(e1, j))%kind == N_RANGE) &
                call error_at(kid(e1, j), 'a section of an array of structures with ALLOCATABLE components is '// &
                              'not supported yet; use one element at a time')
            call add_kid(idx, kid(e1, j))
        end do
        nwindows = nwindows + 1
        wname = '$wo'//int_str(int(nwindows, kind=i8))
        wo = add_symbol(wname, TY_DT, 0, .false.)
        syms(wo)%dt = dt
        syms(wo)%rank = cr
        syms(wo)%is_alloc = .true.
        do m = 1, dtypes(dt)%nleaf
            k = lookup(sr%path//'%'//dtypes(dt)%leaves(m)%path)
            arr = new_array(syms(k)%name, syms(k)%box_rank)
            call set_array_type(arr, syms(k)%box_ty)
            if (syms(k)%box_ty == TY_STR) prog%arrays(arr)%clen = syms(k)%box_clen
            prog%arrays(arr)%is_allocatable = .true.
            w = add_symbol(wname//'%'//dtypes(dt)%leaves(m)%path, syms(k)%box_ty, 0, .false.)
            syms(w)%rank = syms(k)%box_rank
            syms(w)%arr = arr
            syms(w)%is_alloc = .true.
            syms(w)%win_h = syms(k)%arr
            syms(w)%win_idx = idx
            syms(w)%alloc_scalar = syms(k)%box_scalar
            syms(w)%own_lengths = syms(k)%box_own
            prog%arrays(arr)%is_scalar = syms(k)%box_scalar
            if (.not. canonicalizing) call bind_window(w)
        end do
        whole = .true.
        do j = inner1 + 1, nb1
            k = kid(e1, j)
            if (nodes(k)%kind /= N_RANGE) then
                whole = .false.
            else if (nodes(k)%a /= 0 .or. nodes(k)%b /= 0 .or. nodes(k)%c /= 0) then
                whole = .false.
            end if
        end do
        if (whole) then
            r = new_node(N_NAME, at_line, at_col)
            nodes(r)%name = wname
        else
            r = new_node(N_CALL, at_line, at_col)
            nodes(r)%name = wname
            do j = inner1 + 1, nb1
                call add_kid(r, kid(e1, j))
            end do
        end if
    end function window_object

    !> Bind window w (a symbol) to the box of its element, until the end of
    !> the statement being compiled.
    module recursive subroutine bind_window(w)
        integer, value :: w
        integer :: i, h, pc, sid
        integer, allocatable :: tmp(:)
        do i = 1, nbound
            if (bound_win(i) == w) return
        end do
        if (.not. allocated(bound_win)) allocate (bound_win(64), bound_idx(64))
        if (nbound == size(bound_win)) then
            allocate (tmp(2*nbound))
            tmp(1:nbound) = bound_win(1:nbound)
            call move_alloc(tmp, bound_win)
            allocate (tmp(2*nbound))
            tmp(1:nbound) = bound_idx(1:nbound)
            call move_alloc(tmp, bound_idx)
        end if
        ! (Its element may be chosen through other windows, as in
        ! t%kids(1)%kids(1)%kids for a type's own type: those first.)
        call bind_used(syms(w)%win_idx)
        sid = lookup(nodes(syms(w)%win_idx)%name)
        h = gen_index(syms(w)%win_idx, sid)
        pc = emit(OP_BOX_BIND, syms(w)%arr, syms(w)%win_h, h, 0, 0, at_line, at_col)
        nbound = nbound + 1
        bound_win(nbound) = w
        bound_idx(nbound) = h
    contains
        recursive subroutine bind_used(n)
            integer, value :: n
            integer :: j, id
            if (n <= 0) return
            if (nodes(n)%kind == N_NAME .or. nodes(n)%kind == N_CALL) then
                if (index(nodes(n)%name, '$win') == 1) then
                    id = lookup(nodes(n)%name)
                    if (id > 0 .and. id /= w) call bind_window(id)
                end if
            end if
            call bind_used(nodes(n)%a)
            call bind_used(nodes(n)%b)
            call bind_used(nodes(n)%c)
            do j = 1, nkids(n)
                call bind_used(kid(n, j))
            end do
        end subroutine bind_used
    end subroutine bind_window

    !> Write back the windows bound since mark (the latest first).
    module subroutine unbind_windows(mark)
        integer, value :: mark
        integer :: i, w, pc
        do i = nbound, mark + 1, -1
            w = bound_win(i)
            pc = emit(OP_BOX_UNBIND, syms(w)%arr, syms(w)%win_h, bound_idx(i), 0, 0, at_line, at_col)
        end do
        nbound = mark
    end subroutine unbind_windows

    !> Bind the windows that statement s itself uses (not those of the
    !> statements inside it, which bind their own).
    module recursive subroutine bind_statement_windows(s)
        integer, value :: s
        integer :: i, k
        select case (nodes(s)%kind)
        case (N_DO_WHILE)
            if (uses_window(nodes(s)%a)) call error_at(s, 'a DO WHILE condition that uses an ALLOCATABLE '// &
                                                       'component of an element of an array of structures is '// &
                                                       'not supported yet; assign it to a variable first')
            return
        case (N_WHERE)
            call bind_in(s, .true.)
            return
        end select
        call bind_in(nodes(s)%a, .false.)
        call bind_in(nodes(s)%b, .false.)
        call bind_in(nodes(s)%c, .false.)
        call bind_in(nodes(s)%d, .false.)
        do i = 1, nkids(s)
            k = kid(s, i)
            if (nodes(k)%kind == N_ARM) then
                call bind_in(nodes(k)%a, .false.)
            else if (.not. is_statement(k)) then
                call bind_in(k, .false.)
            end if
        end do
    contains
        !> For bind_statement_windows: bind the windows used under n (everything:
        !> also in statements nested in n).
        recursive subroutine bind_in(n, everything)
            integer, value :: n
            logical, intent(in) :: everything
            integer :: j, id, m
            if (n <= 0) return
            if (.not. everything .and. is_statement(n)) return
            if (nodes(n)%kind == N_NAME .or. nodes(n)%kind == N_CALL) then
                if (index(nodes(n)%name, '$win') == 1) then
                    id = lookup(nodes(n)%name)
                    if (id > 0) call bind_window(id)
                else if (index(nodes(n)%name, '$wo') == 1 .and. index(nodes(n)%name, '%') == 0) then
                    id = lookup(nodes(n)%name)
                    if (id > 0) then
                        do m = 1, dtypes(syms(id)%dt)%nleaf
                            call bind_window(lookup(nodes(n)%name//'%'//dtypes(syms(id)%dt)%leaves(m)%path))
                        end do
                    end if
                end if
            end if
            if (nodes(n)%kind == N_IMPLIED_DO) then
                if (uses_window(n)) call error_at(n, 'an ALLOCATABLE component of an element of an array of '// &
                                                  'structures in an implied DO is not supported yet')
            end if
            if (nodes(n)%kind == N_CASE) return
            call bind_in(nodes(n)%a, everything)
            call bind_in(nodes(n)%b, everything)
            call bind_in(nodes(n)%c, everything)
            call bind_in(nodes(n)%d, everything)
            do j = 1, nkids(n)
                call bind_in(kid(n, j), everything)
            end do
        end subroutine bind_in

        recursive logical function uses_window(n) result(yes)
            integer, value :: n
            integer :: j
            yes = .false.
            if (n <= 0) return
            if (nodes(n)%kind == N_NAME .or. nodes(n)%kind == N_CALL) then
                if (index(nodes(n)%name, '$w') == 1) yes = .true.
            end if
            if (uses_window(nodes(n)%a) .or. uses_window(nodes(n)%b)) yes = .true.
            do j = 1, nkids(n)
                if (uses_window(kid(n, j))) yes = .true.
            end do
        end function uses_window

        logical function is_statement(n)
            integer, value :: n
            select case (nodes(n)%kind)
            case (N_ASSIGN, N_IF, N_DO, N_DO_WHILE, N_DO_FOREVER, N_EXIT, N_CYCLE, N_PRINT, N_STOP, N_CONTINUE, &
                  N_CALL_STMT, N_ALLOCATE, N_DEALLOCATE, N_RETURN, N_SELECT, N_READ, N_WHERE, N_IOCTL, N_BLOCK, &
                  N_ASSOCIATE, N_PTR_ASSIGN, N_NULLIFY, N_SELECT_TYPE, N_GOTO, N_ARITH_IF, N_FORALL, N_DO_CONCURRENT, &
                  N_FORALL_PUSH, N_DECL)
                is_statement = .true.
            case default
                is_statement = .false.
            end select
        end function is_statement
    end subroutine bind_statement_windows

    !> Rank of the structure designated by sr (its outer, non-component dimensions).
    module integer function struct_rank(sr) result(r)
        type(sref_t), intent(in) :: sr
        integer :: lev, j, k
        r = 0
        do lev = 1, sr%nlev
            if (sr%lev_node(lev) == 0) then
                r = r + sr%lev_rank(lev)
            else
                do j = 1, nkids(sr%lev_node(lev))
                    k = kid(sr%lev_node(lev), j)
                    if (nodes(k)%kind == N_RANGE) then
                        r = r + 1
                    else if (rank_of(k) > 0) then
                        r = r + 1
                    end if
                end do
            end if
        end do
    end function struct_rank

    !> A copy of the tree at n.
    module recursive integer function copy_tree(n) result(c)
        integer, value :: n
        integer :: j, x
        c = 0
        if (n <= 0) return
        c = new_node(nodes(n)%kind, nodes(n)%line, nodes(n)%col)
        nodes(c) = nodes(n)
        x = copy_tree(nodes(n)%a)
        nodes(c)%a = x
        x = copy_tree(nodes(n)%b)
        nodes(c)%b = x
        x = copy_tree(nodes(n)%c)
        nodes(c)%c = x
        x = copy_tree(nodes(n)%d)
        nodes(c)%d = x
        do j = 1, nkids(n)
            x = copy_tree(kid(n, j))
            nodes(c)%kids(j) = x
        end do
    end function copy_tree

    !> Complex part designators (F2008): z%re and z%im of a COMPLEX variable,
    !> element, section or component z. As a value, node n becomes REAL(z) or
    !> AIMAG(z), which have z's kind and are elemental. As the target of
    !> assignment n, z%re = e becomes z = CMPLX(e, AIMAG(z), KIND(z)) and
    !> z%im = e becomes z = CMPLX(REAL(z), e, KIND(z)), which for an array z
    !> assigns each element's part.
    module recursive subroutine complex_part(n)
        integer, value :: n
        integer :: t, z, zc, part, other, kw, k, ty, j
        logical :: re
        if (nodes(n)%kind == N_ASSIGN) then
            t = nodes(n)%a
            if (.not. is_complex_part(t, ty)) return
            call std_require(2008, 'the complex part designator %'//nodes(t)%name, nodes(t)%line, nodes(t)%col)
            re = nodes(t)%name == 're'
            z = nodes(t)%a
            ! The other part, of a copy of z (the tree is not shared).
            zc = copy_tree(z)
            other = new_node(N_CALL, nodes(t)%line, nodes(t)%col)
            nodes(other)%name = merge('aimag', 'real ', re)
            nodes(other)%name = trim(nodes(other)%name)
            nodes(other)%ival = INTRINSIC_CALL
            call add_kid(other, zc)
            part = new_node(N_CALL, nodes(t)%line, nodes(t)%col)
            nodes(part)%name = 'cmplx'
            nodes(part)%ival = INTRINSIC_CALL
            if (re) then
                call add_kid(part, nodes(n)%b)
                call add_kid(part, other)
            else
                call add_kid(part, other)
                call add_kid(part, nodes(n)%b)
            end if
            kw = new_node(N_KWARG, nodes(t)%line, nodes(t)%col)
            nodes(kw)%name = 'kind'
            k = int_node(int(kind_of(ty), kind=i8))
            nodes(kw)%a = k
            call add_kid(part, kw)
            nodes(n)%a = z
            nodes(n)%b = part
            return
        end if
        if (nodes(n)%kind == N_CALL_STMT .or. nodes(n)%kind == N_READ) then
            ! (An actual argument of a subroutine may be changed by it, and a
            ! READ item is defined: not the value of the part.)
            do j = 1, nkids(n)
                k = kid(n, j)
                if (nodes(k)%kind == N_KWARG) k = nodes(k)%a
                if (k <= 0) cycle
                if (.not. is_complex_part(k, ty)) cycle
                if (nodes(n)%kind == N_CALL_STMT) then
                    call error_at(k, 'the complex part designator %'//nodes(k)%name//' as an actual argument '// &
                                  'of a subroutine is not supported yet')
                else
                    call error_at(k, 'the complex part designator %'//nodes(k)%name//' as an input item is not '// &
                                  'supported yet')
                end if
            end do
            return
        end if
        if (.not. is_complex_part(n, ty)) return
        call std_require(2008, 'the complex part designator %'//nodes(n)%name, nodes(n)%line, nodes(n)%col)
        z = nodes(n)%a
        nodes(n)%kind = N_CALL
        nodes(n)%name = merge('real ', 'aimag', nodes(n)%name == 're')
        nodes(n)%name = trim(nodes(n)%name)
        nodes(n)%ival = INTRINSIC_CALL
        nodes(n)%a = 0
        nodes(n)%c = 0
        nodes(n)%nk = 0
        call add_kid(n, z)
    contains
        !> Whether x is z%re or z%im of a COMPLEX designator z (not a
        !> component named re or im of a structure); ty is z's type.
        logical function is_complex_part(x, ty) result(yes)
            integer, value :: x
            integer, intent(out) :: ty
            integer :: b, id
            type(sref_t) :: sr
            logical :: found
            yes = .false.
            ty = 0
            if (nodes(x)%kind /= N_COMPONENT) return
            if (nodes(x)%c /= 0 .or. nkids(x) > 0) return
            if (nodes(x)%name /= 're' .and. nodes(x)%name /= 'im') return
            b = nodes(x)%a
            select case (nodes(b)%kind)
            case (N_NAME, N_CALL)
                id = lookup(nodes(b)%name)
                if (id == 0) return
                if (syms(id)%proc > 0) return
                ty = syms(id)%ty
            case (N_COMPONENT)
                call resolve(b, sr, found)
                if (.not. found .or. sr%dt /= 0) return
                ty = sr%leaf_ty
            case default
                return
            end select
            yes = is_complex(ty)
        end function is_complex_part
    end subroutine complex_part

    !> MAXLOC, MINLOC or FINDLOC reference n whose BACK argument is not a
    !> constant: MERGE(f(..., BACK=.TRUE.), f(..., BACK=.FALSE.), back), as
    !> the location functions take a constant BACK.
    subroutine back_variable(n)
        integer, value :: n
        integer :: j, ib, b, c1, c2
        if (all(nodes(n)%name /= [character(7) :: 'maxloc', 'minloc', 'findloc'])) return
        if (lookup(nodes(n)%name) /= 0) return
        ib = 0
        do j = 1, nkids(n)
            if (nodes(kid(n, j))%kind == N_KWARG) then
                if (nodes(kid(n, j))%name == 'back') ib = j
            else if (j == merge(6, 5, nodes(n)%name == 'findloc')) then
                ib = j
            end if
        end do
        if (ib == 0) return
        b = kid(n, ib)
        if (nodes(b)%kind == N_KWARG) b = nodes(b)%a
        if (nodes(b)%kind == N_LOGIC) return
        if (is_const_scalar(b)) return
        c1 = copy_with(.true.)
        c2 = copy_with(.false.)
        do while (nkids(n) > 0)
            call drop_kid(n, nkids(n))
        end do
        call set_name(n, 'merge')
        call add_kid(n, c1)
        call add_kid(n, c2)
        call add_kid(n, b)
    contains
        !> The reference with BACK= the constant v.
        integer function copy_with(v) result(c)
            logical, intent(in) :: v
            integer :: k, kw, lit
            c = new_node(N_CALL, nodes(n)%line, nodes(n)%col)
            call set_name(c, nodes(n)%name)
            do k = 1, nkids(n)
                if (k /= ib) then
                    call add_kid(c, kid(n, k))
                    cycle
                end if
                lit = new_node(N_LOGIC, nodes(n)%line, nodes(n)%col)
                nodes(lit)%ival = merge(1, 0, v)
                nodes(lit)%name = ''
                kw = new_node(N_KWARG, nodes(n)%line, nodes(n)%col)
                call set_name(kw, 'back')
                nodes(kw)%a = lit
                call add_kid(c, kw)
            end do
        end function copy_with
    end subroutine back_variable

    !> Rewrite component references in the tree of statement s into references
    !> to leaf variables; references to whole structures are left as they are.
    module recursive subroutine canon_tree(n)
        integer, value :: n
        integer :: i, k, r, comp
        if (n == 0) return
        ! (-std: an intrinsic procedure of a later standard.)
        if (std_level > 0) then
            if (nodes(n)%kind == N_CALL .or. nodes(n)%kind == N_CALL_STMT) then
                if (len(nodes(n)%name) > 0) then
                    if (nodes(n)%name(1:1) /= '$' .and. lookup(nodes(n)%name) == 0) &
                        call std_intrinsic(nodes(n)%name, nodes(n)%line, nodes(n)%col)
                end if
            end if
        end if
        ! (gfortran's extensions with a standard equivalent: that equivalent,
        ! where the name is not the program's own.)
        if (nodes(n)%kind == N_CALL .or. nodes(n)%kind == N_CALL_STMT) then
            if (len(nodes(n)%name) > 0) then
                if (nodes(n)%name(1:1) /= '$' .and. lookup(nodes(n)%name) == 0) call gnu_standard_form(n)
            end if
        end if
        call stmt_function_expand(n)
        call ieee_resolve(n)
        ! Coarrays, run on one image: coindexed objects as the objects, and
        ! the coarray inquiries as their values.
        call caf_rewrite(n)
        ! z%re and z%im of COMPLEX z: values and assignments of the parts.
        call complex_part(n)
        if (nodes(n)%kind == N_NAME .or. nodes(n)%kind == N_CALL) call check_simple_ref(n)
        ! BESSEL_JN(N1, N2, X) and BESSEL_YN: an array, unlike the elemental
        ! two-argument forms.
        if (nodes(n)%kind == N_CALL .and. nkids(n) == 3) then
            if ((nodes(n)%name == 'bessel_jn' .or. nodes(n)%name == 'bessel_yn') .and. lookup(nodes(n)%name) == 0) &
                nodes(n)%name = '$'//nodes(n)%name//'3'
        end if
        if (nodes(n)%kind == N_CALL) call back_variable(n)
        ! Multiple subscripts (F2023): as ordinary ones.
        if (nodes(n)%kind == N_CALL) call expand_multi(n)
        ! A structure constructor of a parameterized type: of its instance.
        if (nodes(n)%kind == N_CALL) call resolve_pdt_decl(n)
        ! A reference into a heap of objects is already canonical: its last
        ! subscript is a handle, not a pointer to dereference.
        if (nodes(n)%kind == N_CALL) then
            if (len(nodes(n)%name) > 6) then
                if (nodes(n)%name(1:6) == '$heap#') return
            end if
            ! (So is the object x(handle) of a pointer into array x.)
            if (nodes(n)%ival == -2) return
        end if
        ! Their statements are canonicalized as they are compiled, once the
        ! construct's own names exist.
        if (nodes(n)%kind == N_BLOCK .or. nodes(n)%kind == N_DO_CONCURRENT) return
        if (nodes(n)%kind == N_SELECT_TYPE) then
            ! The selector, but not the blocks, whose names come later.
            if (len(nodes(n)%name) < 0) continue
            ! (A function reference's arguments are values as anywhere else.)
            keep_pointers = .true.
            if (nodes(nodes(n)%a)%kind == N_CALL) then
                i = lookup(nodes(nodes(n)%a)%name)
                if (i > 0) then
                    if (syms(i)%proc > 0 .or. (syms(i)%gen > 0 .and. syms(i)%rank == 0)) keep_pointers = .false.
                end if
            end if
            call canon_tree(nodes(n)%a)
            r = canon_leaf(nodes(n)%a)
            nodes(n)%a = r
            keep_pointers = .false.
            return
        end if
        if (nodes(n)%kind == N_PTR_ASSIGN .or. nodes(n)%kind == N_NULLIFY .or. nodes(n)%kind == N_ALLOCATE .or. &
            nodes(n)%kind == N_DEALLOCATE .or. (nodes(n)%kind == N_CALL .and. nodes(n)%name == 'associated') .or. &
            (nodes(n)%kind == N_CALL .and. nodes(n)%name == 'allocated') .or. &
            (nodes(n)%kind == N_CALL_STMT .and. nodes(n)%name == 'move_alloc')) then
            ! The pointers themselves, not their targets (but SOURCE=, MOLD=
            ! and the like of ALLOCATE are values).
            if (nodes(n)%kind == N_ALLOCATE) then
                ! Array bounds (F2023): allocate (a(lo:hi)).
                do i = 1, nkids(n)
                    if (nodes(kid(n, i))%kind == N_CALL) call expand_bounds(kid(n, i))
                end do
            end if
            if (nodes(n)%kind == N_ALLOCATE .or. nodes(n)%kind == N_DEALLOCATE) then
                do i = 1, nkids(n)
                    k = kid(n, i)
                    if (nodes(k)%kind /= N_KWARG) cycle
                    if (nodes(k)%name /= 'source' .and. nodes(k)%name /= 'mold') cycle
                    call canon_tree(nodes(k)%a)
                    r = canon_leaf(nodes(k)%a)
                    nodes(k)%a = r
                end do
            end if
            keep_pointers = .true.
            call canon_fields(n)
            keep_pointers = .false.
            ! (ALLOCATED and ASSOCIATED may be extended by generics.)
            if (nodes(n)%kind == N_CALL .and. (ngenerics > 0 .or. ntgens_total > 0)) call resolve_generic_use(n)
            return
        end if
        if (nodes(n)%kind == N_ASSOCIATE) then
            do i = 1, nkids(nodes(n)%a)
                k = kid(nodes(n)%a, i)
                call canon_tree(nodes(k)%a)
                r = canon_leaf(nodes(k)%a)
                nodes(k)%a = r
            end do
            return
        end if
        if (nodes(n)%kind == N_CALL_STMT .and. nodes(n)%a /= 0) then
            comp = nodes(n)%a
            call canon_tree(nodes(comp)%a)
            call set_a(comp, struct_parent(nodes(comp)%a))
            if (ppc_call(n, comp)) then
                call canon_tree(n)
                return
            end if
            if (.not. is_binding_ref(comp)) &
                call error_at(comp, '"'//nodes(comp)%name//'" is not a type-bound procedure of the object')
            call rewrite_binding_call(n, comp, .true.)
        else if (nodes(n)%kind == N_COMPONENT .and. nodes(n)%c == 0) then
            ! The parent first (a pointer becomes its object), so that a
            ! binding can be told from a component.
            call canon_tree(nodes(n)%a)
            call set_a(n, struct_parent(nodes(n)%a))
            if (nkids(n) > 0 .or. nodes(n)%ival == -6) then
                comp = new_node(N_COMPONENT, nodes(n)%line, nodes(n)%col)
                nodes(comp) = nodes(n)
                if (ppc_call(n, comp)) then
                    call canon_tree(n)
                    return
                end if
            end if
        end if
        if (is_binding_ref(n)) then
            comp = new_node(N_COMPONENT, nodes(n)%line, nodes(n)%col)
            nodes(comp) = nodes(n)
            nodes(n)%kind = N_CALL
            call rewrite_binding_call(n, comp, .false.)
        end if
        if (nodes(n)%kind == N_COMPONENT) then
            if (nodes(n)%c /= 0) return
            call canon_tree(nodes(n)%a)
            ! The object of a pointer: p%x is the x of the object p points to.
            call set_a(n, struct_parent(nodes(n)%a))
            ! Subscripts may themselves be components: a%x(a%n).
            do i = 1, nkids(n)
                k = kid(n, i)
                call canon_tree(k)
                r = canon_leaf(k)
                nodes(n)%kids(i) = r
            end do
            return
        end if
        if (nodes(n)%a /= 0) then
            call canon_tree(nodes(n)%a)
            if (nodes(n)%kind == N_KWARG .and. contig_call /= 0) call component_contiguity(contig_call, nodes(n)%a)
            r = canon_leaf(nodes(n)%a)
            nodes(n)%a = r
        end if
        if (nodes(n)%b /= 0) then
            call canon_tree(nodes(n)%b)
            r = canon_leaf(nodes(n)%b)
            nodes(n)%b = r
        end if
        if (nodes(n)%c /= 0) then
            call canon_tree(nodes(n)%c)
            r = canon_leaf(nodes(n)%c)
            nodes(n)%c = r
        end if
        if (nodes(n)%d /= 0) then
            call canon_tree(nodes(n)%d)
            r = canon_leaf(nodes(n)%d)
            nodes(n)%d = r
        end if
        do i = 1, nkids(n)
            k = kid(n, i)
            if (nodes(n)%kind == N_CALL .and. nodes(n)%name == 'is_contiguous') then
                ! (A keyword argument's value is marked as it is canonicalized.)
                contig_call = n
                call canon_tree(k)
                contig_call = 0
                call component_contiguity(n, k)
            else
                call canon_tree(k)
            end if
            r = canon_leaf(k)
            nodes(n)%kids(i) = r
        end do
        if (implicit_pid > 0 .and. (nodes(n)%kind == N_CALL .or. &
                                    (nodes(n)%kind == N_CALL_STMT .and. nodes(n)%a == 0))) then
            i = lookup(nodes(n)%name)
            if (i > 0) then
                if (syms(i)%pslot > 0 .and. syms(i)%proc == implicit_pid) call implicit_call(n, i)
            end if
        end if
        if (ngenerics > 0 .or. ntgens_total > 0) call resolve_generic_use(n)
    end subroutine canon_tree

    !> IS_CONTIGUOUS of a component taken across an array of structures,
    !> as in a%x for an array a: never contiguous in gfortran (its stride is
    !> the size of the type). Marked on the call (ival = IS_CONTIG_NO).
    subroutine component_contiguity(call, arg)
        integer, value :: call, arg
        type(sref_t) :: sr
        logical :: found
        integer :: lev, j, q, ra
        q = arg
        if (nodes(q)%kind == N_KWARG) q = nodes(q)%a
        if (nodes(q)%kind /= N_COMPONENT .or. nodes(q)%c /= 0) return
        call resolve(q, sr, found)
        if (.not. found) return
        do lev = 1, sr%nlev - 1
            if (sr%lev_node(lev) == 0) then
                ra = sr%lev_rank(lev)
            else
                ra = 0
                do j = 1, nkids(sr%lev_node(lev))
                    if (nodes(kid(sr%lev_node(lev), j))%kind == N_RANGE .or. &
                        rank_of(kid(sr%lev_node(lev), j)) > 0) ra = ra + 1
                end do
            end if
            if (ra > 0) nodes(call)%ival = IS_CONTIG_NO
        end do
    end subroutine component_contiguity

    module recursive subroutine canon_fields(n)
        integer, value :: n
        integer :: i, k, r
        if (nodes(n)%a /= 0) then
            call canon_tree(nodes(n)%a)
            r = canon_leaf(nodes(n)%a)
            nodes(n)%a = r
        end if
        if (nodes(n)%b /= 0) then
            call canon_tree(nodes(n)%b)
            r = canon_leaf(nodes(n)%b)
            nodes(n)%b = r
        end if
        do i = 1, nkids(n)
            k = kid(n, i)
            call canon_tree(k)
            r = canon_leaf(k)
            nodes(n)%kids(i) = r
        end do
    end subroutine canon_fields

    !> A structure component such as a%k may have at most one part of nonzero
    !> rank (a whole array, or one with a section or vector subscript).
    subroutine check_one_ranked_part(n, sr)
        integer, value :: n
        type(sref_t), intent(in) :: sr
        integer :: lev, j, nranked, sub
        logical :: ranked
        nranked = 0
        do lev = 1, sr%nlev
            if (sr%lev_rank(lev) == 0) cycle
            ranked = sr%lev_node(lev) == 0
            if (.not. ranked) then
                do j = 1, nkids(sr%lev_node(lev))
                    sub = kid(sr%lev_node(lev), j)
                    if (nodes(sub)%kind == N_RANGE) ranked = .true.
                    if (nodes(sub)%kind /= N_RANGE .and. nodes(sub)%kind /= N_KWARG) then
                        if (rank_of(sub) > 0) ranked = .true.
                    end if
                end do
            end if
            if (ranked) nranked = nranked + 1
        end do
        if (nranked > 1) call error_at(n, 'two or more parts of this reference have nonzero rank; '// &
                                       'only one part may be an array (or a section)')
    end subroutine check_one_ranked_part

    !> Reference n rewritten for the leaf storage of derived types: a component
    !> reference x%a%b becomes the node of the hidden variable "x%a%b" (with
    !> its subscripts), a type parameter inquiry its value, a component of an
    !> element of an array of structures a window.
    module recursive integer function canon_leaf(n) result(r)
        integer, value :: n
        type(sref_t) :: sr
        logical :: found
        integer :: k
        r = n
        if (nodes(n)%kind == N_COMPONENT) then
            if (nodes(n)%c /= 0) then
                r = nodes(n)%c
            else
                call locate(n)
                ! x%p, a type parameter of x's (parameterized) type: its value.
                k = tparam_inquiry(n)
                if (k /= 0) then
                    r = k
                    nodes(n)%c = r
                    return
                end if
                call resolve(n, sr, found)
                ! A component of an element of an array of structures that is
                ! an ALLOCATABLE array of derived type: a window object.
                if (sr%dt /= 0 .and. dtypes(max(sr%dt, 1))%nleaf > 0) then
                    k = lookup(sr%path//'%'//dtypes(sr%dt)%leaves(1)%path)
                    if (k > 0) then
                        ! (Only when the component's own dimensions are those of the
                        ! boxes, not when it is itself the array of structures.)
                        if (syms(k)%ragged .and. sr%nlev > 0 .and. &
                            syms(k)%box_rank > dtypes(sr%dt)%leaves(1)%rank) then
                            if (any(sr%lev_node(1:sr%nlev) /= 0)) then
                                r = window_object(sr)
                                nodes(n)%c = r
                                return
                            end if
                        end if
                    end if
                end if
                call check_one_ranked_part(n, sr)
                ! An ALLOCATABLE array component of derived type has a symbol.
                if (sr%dt /= 0 .and. lookup(sr%path) == 0) return
                r = leaf_node(sr, 0)
                ! (x%n of an assumed type parameter: marked, see tparam_inquiry.)
                if (nodes(n)%op == -7) nodes(r)%op = -7
                nodes(n)%c = r
            end if
        end if
        if (.not. keep_pointers) then
            r = deref(r)
            r = dt_deref(r)
        end if
    end function canon_leaf

    !> The parent of a component reference: a pointer to a derived type (or a
    !> pointer component) becomes the object it points to.
    module recursive integer function struct_parent(a) result(r)
        integer, value :: a
        type(sref_t) :: sr
        logical :: found
        r = a
        if (nodes(a)%kind == N_COMPONENT) then
            if (nodes(a)%c /= 0) then
                r = nodes(a)%c
            else
                call resolve(a, sr, found)
                if (sr%dt /= 0) return
                r = leaf_node(sr, 0)
                nodes(a)%c = r
            end if
        end if
        if (nodes(r)%kind == N_CALL .and. nodes(r)%ival == 0) then
            ! f(x)%c: a function's result, a pointer say, is not a variable
            ! whose components can be referenced (F2018 C910, R911).
            if (is_function_ref(r)) call error_at(r, 'the leftmost part of a component reference cannot be '// &
                                                  'a function reference')
        end if
        r = dt_deref(r)
        if (nodes(r)%kind /= N_CALL .or. nodes(r)%ival > -2) r = a
    contains
        logical function is_function_ref(c) result(yes)
            integer, value :: c
            integer :: id
            yes = .false.
            id = lookup(nodes(c)%name)
            if (id == 0) return
            yes = syms(id)%proc > 0 .and. syms(id)%rank == 0
            if (yes) yes = procs(syms(id)%proc)%rptr_dt > 0
        end function is_function_ref
    end function struct_parent

    !> A use of scalar pointer n becomes a reference to its element, marked
    !> (ival = -1) so that the pointer itself can be recovered.
    module recursive integer function deref(n) result(r)
        integer, value :: n
        integer :: id, one
        r = n
        if (nodes(n)%kind == N_CALL .and. nodes(n)%ival /= -1) then
            ! s(i:j) of a CHARACTER scalar pointer: a substring of its element.
            id = lookup(nodes(n)%name)
            if (id == 0) return
            if (.not. (syms(id)%ptr_scalar .or. syms(id)%alloc_scalar)) return
            if (syms(id)%ty /= TY_STR .or. nkids(n) /= 1) &
                call error_at(n, 'scalar "'//syms(id)%name//'" cannot have subscripts')
            if (nodes(kid(n, 1))%kind /= N_RANGE) &
                call error_at(n, 'scalar "'//syms(id)%name//'" cannot have subscripts')
            r = new_node(N_SUBSTR, nodes(n)%line, nodes(n)%col)
            nodes(r)%b = kid(n, 1)
            one = new_node(N_NAME, nodes(n)%line, nodes(n)%col)
            nodes(one)%name = nodes(n)%name
            call set_a(r, deref(one))
            return
        end if
        if (nodes(n)%kind /= N_NAME) return
        id = lookup(nodes(n)%name)
        if (id == 0) return
        if (.not. (syms(id)%ptr_scalar .or. syms(id)%alloc_scalar)) return
        r = new_node(N_CALL, nodes(n)%line, nodes(n)%col)
        nodes(r)%name = nodes(n)%name
        nodes(r)%ival = -1
        one = new_node(N_INT, nodes(n)%line, nodes(n)%col)
        nodes(one)%name = '1'
        nodes(one)%ival = 1
        call add_kid(r, one)
    end function deref

    !> The pointer symbol named by n (a pointer, or a dereferenced scalar one), or 0.
    module integer function pointer_of(n) result(id)
        integer, value :: n
        id = 0
        if (nodes(n)%kind == N_NAME .or. (nodes(n)%kind == N_CALL .and. nodes(n)%ival == -1)) &
            id = lookup(nodes(n)%name)
        if (id > 0) then
            if (.not. syms(id)%is_pointer .or. syms(id)%target_dummy) id = 0
        end if
    end function pointer_of

    !> Actual argument k of TARGET dummy array i of pid, when it is a
    !> variable whose storage the dummy can share, so that pointers to the
    !> dummy point to the actual (F2018 15.5.2.4): a temporary array that
    !> shares it, else 0. A scalar variable or array element (for an
    !> assumed-rank dummy) is shared as a pointer to it is; a section of an
    !> array variable (ss, its subscripts) when it turns out contiguous at
    !> run time (OP_SEC_GETX with k = 1), else copied, as for other dummies.
    module recursive integer function shared_actual(k, pid, i, ss) result(t)
        integer, value :: k, pid, i
        type(subs_t), intent(out) :: ss
        integer :: vid, ipc
        t = 0
        if (nodes(k)%kind /= N_NAME .and. nodes(k)%kind /= N_CALL) return
        if (nodes(k)%kind == N_CALL .and. nodes(k)%ival == -1) return
        if (index(nodes(k)%name, '%') /= 0) return
        vid = lookup(nodes(k)%name)
        if (vid == 0) return
        if (syms(vid)%ty /= procs(pid)%dty(i) .or. syms(vid)%is_param .or. syms(vid)%proc /= 0) return
        if (syms(vid)%ty == TY_DT .or. is_enum(syms(vid)%ty) .or. syms(vid)%ptr_scalar) return
        if (rank_of(k) == 0) then
            if (.not. procs(pid)%dassumed_rank(i)) return
            if (nodes(k)%kind == N_NAME) then
                if (syms(vid)%rank /= 0 .or. syms(vid)%slot <= 0) return
                t = new_temp_array(0, syms(vid)%ty)
                if (syms(vid)%ty == TY_STR) prog%arrays(t)%clen = -1
                call locate(k)
                ipc = emit(OP_PASSOC_SLOT, t, syms(vid)%slot, bank_of(syms(vid)%ty), 0, 0, at_line, at_col)
            else
                if (syms(vid)%rank == 0 .or. syms(vid)%arr <= 0) return
                t = new_temp_array(0, syms(vid)%ty)
                if (syms(vid)%ty == TY_STR) prog%arrays(t)%clen = prog%arrays(syms(vid)%arr)%clen
                ipc = gen_index(k, vid)
                call locate(k)
                ipc = emit(OP_PASSOC_ELEM, t, syms(vid)%arr, ipc, 0, 0, at_line, at_col)
            end if
            return
        end if
        ! (A whole array is bound to the dummy as it is.)
        if (nodes(k)%kind /= N_CALL .or. procs(pid)%dshape(i) /= 0) return
        if (syms(vid)%rank == 0 .or. syms(vid)%arr <= 0) return
        if (.not. procs(pid)%dassumed_rank(i) .and. rank_of(k) /= procs(pid)%drank(i)) return
        ss = eval_subscripts(k, vid)
        t = new_temp_array(rank_of(k), syms(vid)%ty)
        call locate(k)
        call emit_section(syms(vid)%arr, ss)
        ipc = emit(OP_SEC_GETX, t, 0, 0, 0, 1, at_line, at_col)
    end function shared_actual

    !> Actual argument k of scalar TARGET dummy i of pid: the storage the
    !> dummy is to point to. kind 1: slot tgt (of bank tidx); 2: element of
    !> array tgt at the index in slot tidx; 3: the target of scalar pointer
    !> tgt. A value that is not a variable is put in a slot of its own.
    module subroutine target_actual(k, pid, i, what, kind, tgt, tidx)
        integer, value :: k, pid, i
        character(*), intent(in) :: what
        integer, intent(out) :: kind, tgt, tidx
        integer :: id, ty, ipc
        type(val_t) :: v, z
        call locate(k)
        if (rank_of(k) /= 0) call error('argument "'//procs(pid)%dname(i)%s//'" of '//what//' must be a scalar')
        ty = value_type(k)
        if (ty /= procs(pid)%dty(i)) &
            call error('argument "'//procs(pid)%dname(i)%s//'" of '//what//' must be '// &
                       type_name(procs(pid)%dty(i))//', not '//type_name(ty))
        ! (A variable, also one the procedure may not define, such as an
        ! INTENT(IN) dummy or an active DO variable: the pointer is to it.)
        id = 0
        if (nodes(k)%kind == N_NAME .or. nodes(k)%kind == N_CALL) id = lookup(nodes(k)%name)
        if (id > 0) then
            if (syms(id)%proc /= 0 .or. syms(id)%ty /= ty .or. syms(id)%is_param .or. syms(id)%is_type) id = 0
        end if
        if (id > 0) then
            if (syms(id)%is_pointer .and. syms(id)%ptr_scalar .and. &
                (nodes(k)%kind == N_NAME .or. nodes(k)%ival == -1)) then
                kind = 3
                tgt = syms(id)%arr
                tidx = 0
                return
            end if
            if (nodes(k)%kind == N_NAME .and. syms(id)%rank == 0 .and. syms(id)%slot > 0) then
                kind = 1
                tgt = syms(id)%slot
                tidx = bank_of(ty)
                return
            end if
            if (nodes(k)%kind == N_CALL .and. syms(id)%rank > 0 .and. syms(id)%arr > 0) then
                kind = 2
                tgt = syms(id)%arr
                if (nodes(k)%ival == -1) then
                    ! (An ALLOCATABLE scalar: its one element.)
                    z = constant_int(0_i8, TY_I8)
                    tidx = z%slot
                else
                    tidx = gen_index(k, id)
                end if
                return
            end if
        end if
        ! A value: in a slot of its own.
        v = gen_expr(k)
        call locate(k)
        z = temp(ty)
        ipc = emit(mov_op(ty), z%slot, v%slot, 0, 0, 0, at_line, at_col)
        kind = 1
        tgt = z%slot
        tidx = bank_of(ty)
    end subroutine target_actual

    !> Scalar TARGET dummy i of pid associated with the storage that
    !> target_actual found.
    module subroutine pass_target(pid, i, kind, tgt, tidx)
        integer, value :: pid, i, kind, tgt, tidx
        integer :: ipc
        select case (kind)
        case (1)
            ipc = emit(OP_PASSOC_SLOT, procs(pid)%xstore(i), tgt, tidx, 0, 0, at_line, at_col)
        case (2)
            ipc = emit(OP_PASSOC_ELEM, procs(pid)%xstore(i), tgt, tidx, 0, 0, at_line, at_col)
        case default
            ipc = emit(OP_PASSOC, procs(pid)%xstore(i), tgt, 0, 0, 0, at_line, at_col)
        end select
    end subroutine pass_target

    !> Node n is a value of derived type: a variable, element, component,
    !> constructor or function result. dt is its type.
    !> Whether n is the intrinsic MERGE with a structure as its first argument.
    module recursive logical function struct_merge(n) result(yes)
        integer, value :: n
        yes = struct_intrinsic(n, 'merge')
    end function struct_merge

    !> Whether n is a call of intrinsic fn (such as PACK) with a structure as
    !> its first argument.
    module recursive logical function struct_intrinsic(n, fn) result(yes)
        integer, value :: n
        character(*), intent(in) :: fn
        integer :: d
        yes = .false.
        if (nodes(n)%kind /= N_CALL .or. nodes(n)%name /= fn) return
        if (lookup(fn) > 0 .or. nkids(n) < 1) return
        yes = is_struct(kid_value(kid(n, 1)), d)
    end function struct_intrinsic

    !> An argument node without its keyword.
    module integer function kid_value(k) result(v)
        integer, value :: k
        v = k
        if (nodes(k)%kind == N_KWARG) v = nodes(k)%a
    end function kid_value

    !> Whether expression n is a structure (a variable, component, function
    !> result, constructor, (x), MERGE or PACK of them, or an array
    !> constructor of them); dt gets its derived type.
    module recursive logical function is_struct(n, dt) result(yes)
        integer, value :: n
        integer, intent(out) :: dt
        type(sref_t) :: sr
        logical :: found
        integer :: id
        yes = .false.
        dt = 0
        if (struct_merge(n) .or. struct_intrinsic(n, 'pack')) then
            yes = is_struct(kid_value(kid(n, 1)), dt)
            return
        end if
        if (nodes(n)%kind == N_UNARY) then
            ! (x): the value of a structure.
            if (nodes(n)%ival == 1) yes = is_struct(nodes(n)%a, dt)
            return
        end if
        if (nodes(n)%kind == N_ARRAY_CONS) then
            ! [t :: ...]: of type t (not an enumeration type's).
            if (nodes(n)%op == BASE_DERIVED) then
                if (enum_decl_type(nodes(n)%name) == 0) then
                    dt = find_type(nodes(n)%name)
                    yes = dt > 0
                    return
                end if
            end if
            ! An array constructor of structures, judged by its first item
            ! (an implied DO's first one).
            if (nkids(n) == 0) return
            if (nodes(kid(n, 1))%kind == N_IMPLIED_DO) then
                if (nkids(kid(n, 1)) == 0) return
                yes = is_struct(kid(kid(n, 1), 1), dt)
                return
            end if
            yes = is_struct(kid(n, 1), dt)
            return
        end if
        select case (nodes(n)%kind)
        case (N_NAME, N_CALL, N_COMPONENT)
            if (nodes(n)%kind == N_CALL) then
                id = lookup(nodes(n)%name)
                if (id > 0) then
                    if (syms(id)%is_type) then
                        yes = .true.
                        dt = syms(id)%dt
                        return
                    end if
                    if (syms(id)%proc > 0) then
                        if (procs(syms(id)%proc)%rty == TY_DT) then
                            yes = .true.
                            dt = procs(syms(id)%proc)%rdt
                        end if
                        return
                    end if
                end if
            end if
            call resolve(n, sr, found)
            if (found .and. sr%dt /= 0) then
                yes = .true.
                dt = sr%dt
            end if
        end select
    end function is_struct

    !> A designator for the structure value n: n itself when it is a variable
    !> or part of one, otherwise a hidden variable holding the value.
    module recursive subroutine struct_ref(n, sr)
        integer, value :: n
        type(sref_t), intent(out) :: sr
        logical :: found
        integer :: dt, nm
        character(:), allocatable :: name
        type(val_t) :: v
        integer :: id
        call resolve(n, sr, found)
        if (found .and. sr%dt /= 0) return
        if (.not. is_struct(n, dt)) call error_at(n, 'a value of derived type is required here')
        id = 0
        if (nodes(n)%kind == N_CALL) id = lookup(nodes(n)%name)
        if (id > 0) then
            if (syms(id)%proc > 0) then
                if (procs(syms(id)%proc)%elemental .and. rank_of(n) > 0) then
                    ! An elemental function of arrays: its results element by element.
                    nm = new_node(N_NAME, nodes(n)%line, nodes(n)%col)
                    call set_name(nm, elemental_results(n, syms(id)%proc))
                    call resolve(nm, sr, found)
                    return
                end if
                v = gen_user_call(n, syms(id)%proc)
                nm = new_node(N_NAME, nodes(n)%line, nodes(n)%col)
                nodes(nm)%name = last_hidden
                call resolve(nm, sr, found)
                return
            end if
        end if
        if (nodes(n)%kind == N_UNARY) then
            ! (x): a copy of structure x, in a hidden variable.
            block
                type(sref_t) :: xs
                integer :: m, r
                call struct_ref(nodes(n)%a, xs)
                r = struct_rank(xs)
                if (r > 0) then
                    name = hidden_struct(xs%dt, r)
                else
                    name = hidden_struct(xs%dt)
                end if
                nm = new_node(N_NAME, nodes(n)%line, nodes(n)%col)
                nodes(nm)%name = name
                call resolve(nm, sr, found)
                do m = 1, dtypes(xs%dt)%nleaf
                    call assign_leaf(leaf_node(sr, m), leaf_node(xs, m), dtypes(xs%dt)%leaves(m))
                end do
            end block
            return
        end if
        if (nodes(n)%kind == N_ARRAY_CONS) then
            ! An array constructor of structures: a hidden array.
            name = hidden_struct(dt, 1)
            nm = new_node(N_NAME, nodes(n)%line, nodes(n)%col)
            nodes(nm)%name = name
            call assign_struct_constructor(nm, n, dt)
            call resolve(nm, sr, found)
            return
        end if
        if (struct_intrinsic(n, 'pack')) then
            name = hidden_struct(dt, 1)
        else
            name = hidden_struct(dt)
        end if
        nm = new_node(N_NAME, nodes(n)%line, nodes(n)%col)
        nodes(nm)%name = name
        call resolve(nm, sr, found)
        call assign_struct(sr, n)
    end subroutine struct_ref

    !> Call n of elemental function pid, of derived type, with array arguments
    !> (whole arrays of rank 1): a hidden array of the results, filled by
    !> h(k) = f(x(lbound(x, 1) + k - 1), ...) for each k.
    module recursive function elemental_results(n, pid) result(name)
        integer, value :: n, pid
        character(:), allocatable :: name
        integer :: i, a, arg, first, loop, asg, e, el, al, sz, one, c2, kw
        character(:), allocatable :: kname
        call locate(n)
        if (rank_of(n) /= 1) call error('elemental functions of derived type are only supported yet with arrays '// &
                                        'of rank 1')
        first = 0
        ! Array arguments that are not whole variables are evaluated first,
        ! into hidden arrays (with a copy of the call that names them).
        c2 = new_node(N_CALL, nodes(n)%line, nodes(n)%col)
        nodes(c2)%name = nodes(n)%name
        do i = 1, nkids(n)
            arg = kid(n, i)
            kw = 0
            if (nodes(arg)%kind == N_KWARG) then
                kw = arg
                arg = nodes(arg)%a
            end if
            if (rank_of(arg) > 0 .and. nodes(arg)%kind /= N_NAME) then
                if (rank_of(arg) /= 1) call error_at(arg, 'elemental functions of derived type are only supported '// &
                                                     'yet with arrays of rank 1')
                arg = hidden_value(arg)
            end if
            if (kw /= 0) then
                el = new_node(N_KWARG, nodes(kw)%line, nodes(kw)%col)
                nodes(el)%name = nodes(kw)%name
                nodes(el)%a = arg
                call add_kid(c2, el)
            else
                call add_kid(c2, arg)
            end if
            if (rank_of(arg) > 0 .and. first == 0) first = arg
        end do
        name = hidden_struct(procs(pid)%rdt, 1)
        ! (Freed first: a statement in a loop allocates it again.)
        do i = 1, dtypes(procs(pid)%rdt)%nleaf
            a = lookup(name//'%'//dtypes(procs(pid)%rdt)%leaves(i)%path)
            if (a > 0) then
                if (syms(a)%arr > 0) el = emit(OP_AFREE, 0, syms(a)%arr, 0, 0, 0, at_line, at_col)
            end if
        end do
        ! ALLOCATE (h(size(x)))
        al = new_node(N_ALLOCATE, nodes(n)%line, nodes(n)%col)
        e = new_node(N_CALL, nodes(n)%line, nodes(n)%col)
        nodes(e)%name = name
        sz = new_node(N_CALL, nodes(n)%line, nodes(n)%col)
        nodes(sz)%name = 'size'
        call add_kid(sz, name_ref(nodes(first)%name))
        call add_kid(e, sz)
        call add_kid(al, e)
        call gen_allocate(al)
        ! DO k = 1, size(h): h(k) = f(...)
        nhidden = nhidden + 1
        kname = '$e'//int_str(int(nhidden, kind=i8))
        a = add_symbol(kname, TY_I8, new_slot(BANK_INT, '', .false.), .false.)
        loop = new_node(N_DO, nodes(n)%line, nodes(n)%col)
        call set_a(loop, name_ref(kname))
        one = int_ref(1)
        nodes(loop)%b = one
        sz = new_node(N_CALL, nodes(n)%line, nodes(n)%col)
        nodes(sz)%name = 'size'
        call add_kid(sz, name_ref(name))
        nodes(loop)%c = sz
        e = new_node(N_CALL, nodes(n)%line, nodes(n)%col)
        nodes(e)%name = nodes(n)%name
        do i = 1, nkids(c2)
            arg = kid(c2, i)
            if (nodes(arg)%kind == N_KWARG) then
                if (rank_of(nodes(arg)%a) > 0) then
                    el = new_node(N_KWARG, nodes(arg)%line, nodes(arg)%col)
                    nodes(el)%name = nodes(arg)%name
                    call set_a(el, element_of(nodes(arg)%a))
                    call add_kid(e, el)
                else
                    call add_kid(e, arg)
                end if
            else if (rank_of(arg) > 0) then
                call add_kid(e, element_of(arg))
            else
                call add_kid(e, arg)
            end if
        end do
        el = new_node(N_CALL, nodes(n)%line, nodes(n)%col)
        nodes(el)%name = name
        call add_kid(el, name_ref(kname))
        asg = new_node(N_ASSIGN, nodes(n)%line, nodes(n)%col)
        nodes(asg)%a = el
        nodes(asg)%b = e
        call add_kid(loop, asg)
        call gen_stmt(loop)
    contains
        !> A name for the value of array expression x, held in a hidden array.
        recursive integer function hidden_value(x) result(nm)
            integer, value :: x
            integer :: d, m, hid, hs_node
            type(sref_t) :: sr, hs
            type(val_t) :: av
            logical :: found
            nm = new_node(N_NAME, nodes(x)%line, nodes(x)%col)
            if (nodes(x)%kind == N_ARRAY_CONS .and. is_struct(x, d)) then
                ! [a, b] of structures: assigned to the hidden array, as
                ! constructors are (element by element).
                call set_name(nm, hidden_struct(d, 1))
                hs_node = new_node(N_NAME, nodes(x)%line, nodes(x)%col)
                nodes(hs_node)%name = nodes(nm)%name
                call emit_assignment(hs_node, x)
            else if (is_struct(x, d)) then
                call struct_ref(x, sr)
                call set_name(nm, hidden_struct(sr%dt, 1))
                call resolve(nm, hs, found)
                do m = 1, dtypes(sr%dt)%nleaf
                    call assign_leaf(leaf_node(hs, m), leaf_node(sr, m), dtypes(sr%dt)%leaves(m))
                end do
            else
                av = gen_array(x, TY_NONE)
                nhidden = nhidden + 1
                hid = add_symbol('$a'//int_str(int(nhidden, kind=i8)), av%ty, 0, .false.)
                syms(hid)%rank = prog%arrays(av%slot)%rank
                syms(hid)%arr = av%slot
                nodes(nm)%name = syms(hid)%name
            end if
        end function hidden_value

        !> x(lbound(x, 1) + k - 1)
        integer function element_of(x) result(r)
            integer, value :: x
            integer :: lb, plus, minus
            lb = new_node(N_CALL, nodes(x)%line, nodes(x)%col)
            nodes(lb)%name = 'lbound'
            call add_kid(lb, name_ref(nodes(x)%name))
            call add_kid(lb, int_ref(1))
            plus = new_node(N_BINARY, nodes(x)%line, nodes(x)%col)
            nodes(plus)%op = OP_ADD
            nodes(plus)%a = lb
            call set_b(plus, name_ref(kname))
            minus = new_node(N_BINARY, nodes(x)%line, nodes(x)%col)
            nodes(minus)%op = OP_SUB
            nodes(minus)%a = plus
            call set_b(minus, int_ref(1))
            r = new_node(N_CALL, nodes(x)%line, nodes(x)%col)
            nodes(r)%name = nodes(x)%name
            call add_kid(r, minus)
        end function element_of

        integer function name_ref(nm) result(r)
            character(*), intent(in) :: nm
            r = new_node(N_NAME, nodes(n)%line, nodes(n)%col)
            nodes(r)%name = nm
        end function name_ref

        integer function int_ref(v) result(r)
            integer, value :: v
            r = new_node(N_INT, nodes(n)%line, nodes(n)%col)
            nodes(r)%name = int_str(int(v, kind=i8))
            nodes(r)%ival = v
        end function int_ref
    end function elemental_results

    module function hidden_struct(dt, rank) result(name)
        integer, value :: dt
        ! An ALLOCATABLE array of this rank, to receive an array result.
        integer, intent(in), optional :: rank
        character(:), allocatable :: name
        integer :: shp, i, rng
        nhidden = nhidden + 1
        name = '$s'//int_str(int(nhidden, kind=i8))
        static_decl = cur_proc == 0
        if (present(rank)) then
            shp = new_node(N_SHAPE, at_line, at_col)
            do i = 1, rank
                rng = new_node(N_RANGE, at_line, at_col)
                call add_kid(shp, rng)
            end do
            call declare_dt_var(name, dt, shp, .true.)
            return
        end if
        call declare_dt_var(name, dt, 0, .false.)
    end function hidden_struct

    module subroutine emit_assignment(t, v)
        integer, value :: t, v
        integer :: a
        a = new_node(N_ASSIGN, nodes(t)%line, nodes(t)%col)
        nodes(a)%a = t
        nodes(a)%b = v
        call gen_assign(a)
    end subroutine emit_assignment

    !> x = v for a CLASS allocatable x (t, its dereferenced object): x gets a new
    !> object of v's type. False when x is not such a variable.
    module recursive logical function assign_polymorphic(t, v) result(done)
        integer, value :: t, v
        integer :: h, id, vdt, pc, hd, ddt, tdt, q, bid, z
        logical :: cls, by_user
        character(:), allocatable :: nm, tname
        type(val_t) :: old
        done = .false.
        by_user = assign_user
        h = kid(t, 1)
        if (nodes(h)%kind /= N_NAME .and. .not. (nodes(h)%kind == N_CALL .and. nodes(h)%ival == -1)) return
        id = lookup(nodes(h)%name)
        if (id == 0) return
        ! (The element of a pointer: a component of a TARGET structure dummy,
        ! the actual's handle.)
        if (nodes(h)%kind == N_CALL .and. .not. (syms(id)%ptr_scalar .and. syms(id)%target_dummy)) return
        nm = nodes(h)%name
        tdt = 0
        cls = .false.
        if (len(nm) > 2) then
            if (nm(len(nm) - 1:) == '$h') then
                ! An ALLOCATABLE (or CLASS) variable: its handle.
                id = lookup(nm(1:len(nm) - 2))
                if (id == 0) return
                if (.not. syms(id)%is_alloc) return
                tdt = syms(id)%dt
                cls = syms(id)%is_class
                tname = syms(id)%name
            end if
        end if
        if (tdt == 0) then
            ! An ALLOCATABLE component of derived type: its leaf, the handle.
            q = index(nm, '%')
            if (q == 0) return
            bid = lookup(nm(1:q - 1))
            if (bid == 0) return
            if (syms(bid)%dt <= 0) return
            do z = 1, dtypes(syms(bid)%dt)%nleaf
                if (dtypes(syms(bid)%dt)%leaves(z)%path /= nm(q + 1:)) cycle
                if (.not. dtypes(syms(bid)%dt)%leaves(z)%owned .or. dtypes(syms(bid)%dt)%leaves(z)%is_any) return
                tdt = dtypes(syms(bid)%dt)%leaves(z)%ptr_dt
                cls = dtypes(syms(bid)%dt)%leaves(z)%is_class
            end do
            if (tdt == 0) return
            tname = handle_owner(nm)
        end if
        if (assign_user) then
            ! The user's assignment: the old object is finalized first.
            assign_user = .false.
            if (needs_final(tdt, cls)) then
                call locate(t)
                call finalize_handle(h, tdt, cls)
            end if
        end if
        hd = dt_handle(v, ddt)
        if (hd /= 0) then
            ! A copy of the object, whatever its dynamic type.
            if (.not. extends_type(ddt, tdt)) &
                call error(dt_name(ddt)//' does not extend '//dt_name(tdt))
            if (.not. cls .and. ddt /= tdt) &
                call error('cannot assign a value of '//dt_name(ddt)//' to "'//tname//'" of '// &
                           dt_name(tdt))
            call locate(t)
            if (by_user) then
                ! (The user's assignment: its right side must be allocated.)
                call copy_owned(h, hd, ddt, unset_message())
            else
                call copy_owned(h, hd, ddt)
            end if
            done = .true.
            return
        end if
        if (.not. is_struct(v, vdt)) call error('cannot assign a value that is not of derived type to "'// &
                                                tname//'"')
        if (.not. extends_type(vdt, tdt)) call error(dt_name(vdt)//' does not extend '//dt_name(tdt))
        if (.not. cls .and. vdt /= tdt) &
            call error('cannot assign a value of '//dt_name(vdt)//' to "'//tname//'" of '//dt_name(tdt))
        call locate(t)
        old = gen_expr(h)
        pc = emit(OP_HFREE, 0, dtypes(vdt)%root, old%slot, 0, 0, at_line, at_col)
        call heap_new(h, vdt)
        into_object = .true.
        call emit_assignment(heap_element(vdt, h), v)
        into_object = .false.
        done = .true.
    contains
        !> The message for a right side (its handle node hd) that is not
        !> allocated (or, a pointer, not associated).
        function unset_message() result(msg)
            character(:), allocatable :: msg
            integer :: vid
            character(:), allocatable :: vn
            msg = 'the right side of the assignment is not allocated'
            if (nodes(hd)%kind /= N_NAME .and. nodes(hd)%kind /= N_CALL) return
            vn = handle_owner(nodes(hd)%name)
            if (vn(1:1) == '$') return
            vid = lookup(vn)
            if (vid == 0) return
            if (syms(vid)%proc > 0) then
                if (procs(syms(vid)%proc)%ralloc_cls) then
                    msg = 'the result of function "'//vn//'" is not allocated'
                else
                    msg = 'the result of function "'//vn//'" is not associated'
                end if
            else if (syms(vid)%is_pointer) then
                msg = 'pointer "'//vn//'" is not associated'
            else if (index(vn, '%') > 0) then
                msg = 'ALLOCATABLE component "'//vn//'" is not allocated'
            else
                msg = 'ALLOCATABLE variable "'//vn//'" is not allocated'
            end if
        end function unset_message
    end function assign_polymorphic

    !> t = [s1, s2, (s(i), i = 1, n), ...] for a rank-1 array t of derived
    !> type: element by element, after allocating t to the right size when it
    !> is allocatable.
    module recursive subroutine assign_struct_constructor(t, cons, dt)
        integer, value :: t, cons, dt
        integer :: id, i, j, item, nplain, cnt, idx, al, loop, k, idt, saved_scope, vty
        character(:), allocatable :: hname
        integer(i8) :: n
        call locate(t)
        if (nodes(t)%kind /= N_NAME) then
            ! (A component, x%c = [...], say: built in a hidden array first.)
            hname = hidden_struct(dt, 1)
            k = name_node(hname)
            call assign_struct_constructor(k, cons, dt)
            k = name_node(hname)
            call emit_assignment(t, k)
            return
        end if
        id = lookup(nodes(t)%name)
        if (syms(id)%rank /= 1) call error('an array constructor can only be assigned to an array of rank 1')
        call check_not_intent_in(id)
        if (nodes(cons)%op /= 0) then
            ! [t :: ...]: of the array's type.
            if (nodes(cons)%op /= BASE_DERIVED) call error('an array constructor of '//dt_name(dt)// &
                                                         ' cannot have an intrinsic type-spec')
            if (find_type(nodes(cons)%name) /= dt) call error('the type-spec of this array constructor is not '// &
                                                             'the type of "'//syms(id)%name//'"')
        end if
        if (refers_to(cons, syms(id)%name)) then
            ! The constructor uses its target, as in x = [x, y]: it is built in
            ! a hidden array first.
            call via_temporary()
            return
        end if
        ! An array item that is not a variable (a function result, say) is
        ! evaluated into a hidden array first.
        do i = 1, nkids(cons)
            item = kid(cons, i)
            if (nodes(item)%kind == N_IMPLIED_DO .or. nodes(item)%kind == N_NAME) cycle
            if (rank_of(item) == 0) cycle
            if (.not. is_struct(item, idt)) cycle
            hname = hidden_struct(idt, rank_of(item))
            k = new_node(N_NAME, nodes(item)%line, nodes(item)%col)
            nodes(k)%name = hname
            call emit_assignment(k, item)
            k = new_node(N_NAME, nodes(item)%line, nodes(item)%col)
            nodes(k)%name = hname
            nodes(cons)%kids(i) = k
        end do
        nplain = 0
        do i = 1, nkids(cons)
            item = kid(cons, i)
            if (nodes(item)%kind == N_IMPLIED_DO) then
                do j = 1, nkids(item)
                    call check_item(kid(item, j))
                end do
            else if (rank_of(item) > 0) then
                call check_array_item(item)
            else
                call check_item(item)
                nplain = nplain + 1
            end if
        end do
        ! The number of elements: the plain items plus each implied DO's trips
        ! and the size of each array item.
        cnt = hidden_int()
        call emit_assignment(name_of(cnt), int_node(int(nplain, kind=i8)))
        do i = 1, nkids(cons)
            item = kid(cons, i)
            if (nodes(item)%kind /= N_IMPLIED_DO .and. rank_of(item) > 0) then
                k = new_node(N_CALL, nodes(t)%line, nodes(t)%col)
                nodes(k)%name = 'size'
                call add_kid(k, name_node(nodes(item)%name))
                call emit_assignment(name_of(cnt), add_node(name_of(cnt), k))
                cycle
            end if
            if (nodes(item)%kind /= N_IMPLIED_DO) cycle
            call emit_assignment(name_of(cnt), add_node(name_of(cnt), mul_node(trips_node(item), &
                                                                               int_node(int(nkids(item), kind=i8)))))
        end do
        if (syms(id)%is_alloc) then
            ! Deallocate if allocated, then allocate with the count.
            do k = 1, dtypes(dt)%nleaf
                idt = lookup(syms(id)%name//'%'//dtypes(dt)%leaves(k)%path)
                j = emit(OP_AFREE, 0, syms(idt)%arr, 0, 0, 0, at_line, at_col)
            end do
            al = new_node(N_ALLOCATE, nodes(t)%line, nodes(t)%col)
            k = new_node(N_CALL, nodes(t)%line, nodes(t)%col)
            nodes(k)%name = nodes(t)%name
            call add_kid(k, name_of(cnt))
            call add_kid(al, k)
            call gen_allocate(al)
        else if (nkids(cons) == nplain .and. all_plain()) then
            ! (The structures' dimension is the last; box numbers have no others.)
            j = lookup(syms(id)%name//'%'//dtypes(dt)%leaves(1)%path)
            k = syms(j)%arr
            n = prog%arrays(k)%ext(syms(j)%rank)
            if (prog%arrays(k)%is_static .and. n /= nplain) &
                call error('the array constructor has '//int_str(int(nplain, kind=i8))//' elements, but "'// &
                           syms(id)%name//'" has '//int_str(n))
        end if
        ! The elements, from the lower bound up.
        idx = hidden_int()
        k = new_node(N_CALL, nodes(t)%line, nodes(t)%col)
        nodes(k)%name = 'lbound'
        call add_kid(k, name_node(nodes(t)%name))
        call add_kid(k, int_node(1_i8))
        call emit_assignment(name_of(idx), k)
        do i = 1, nkids(cons)
            item = kid(cons, i)
            if (nodes(item)%kind == N_IMPLIED_DO) then
                loop = new_node(N_DO, nodes(item)%line, nodes(item)%col)
                nodes(loop)%name = ''
                nodes(loop)%a = nodes(item)%a
                nodes(loop)%b = nodes(item)%b
                nodes(loop)%c = nodes(item)%c
                nodes(loop)%d = nodes(item)%d
                do j = 1, nkids(item)
                    call add_kid(loop, element_assign(kid(item, j)))
                    call add_kid(loop, step_assign())
                end do
                ! (The implied-DO variable is a variable of its own, in a
                ! scope of the loop, not the program's variable of that name.)
                saved_scope = cur_scope
                cur_scope = push_scope(cur_scope)
                vty = TY_I4
                k = lookup(nodes(nodes(item)%a)%name)
                if (k > 0) vty = syms(k)%ty
                if (.not. is_int(vty)) vty = TY_I4
                k = add_symbol(nodes(nodes(item)%a)%name, vty, new_slot(BANK_INT, '', .false.), .false.)
                call gen_stmt(loop)
                cur_scope = saved_scope
            else if (rank_of(item) > 0) then
                ! Each element of an array item.
                loop = new_node(N_DO, nodes(item)%line, nodes(item)%col)
                nodes(loop)%name = ''
                j = hidden_int()
                call set_a(loop, name_of(j))
                k = new_node(N_CALL, nodes(t)%line, nodes(t)%col)
                nodes(k)%name = 'lbound'
                call add_kid(k, name_node(nodes(item)%name))
                call add_kid(k, int_node(1_i8))
                nodes(loop)%b = k
                k = new_node(N_CALL, nodes(t)%line, nodes(t)%col)
                nodes(k)%name = 'ubound'
                call add_kid(k, name_node(nodes(item)%name))
                call add_kid(k, int_node(1_i8))
                nodes(loop)%c = k
                k = new_node(N_CALL, nodes(t)%line, nodes(t)%col)
                nodes(k)%name = nodes(item)%name
                call add_kid(k, name_of(j))
                call add_kid(loop, element_assign(k))
                call add_kid(loop, step_assign())
                call gen_stmt(loop)
            else
                call gen_stmt(element_assign(item))
                call gen_stmt(step_assign())
            end if
        end do
    contains
        recursive subroutine via_temporary()
            integer :: shp, rng, tmp, asg, saved
            logical :: saved_static
            character(:), allocatable :: tname
            nhidden = nhidden + 1
            tname = '$s'//int_str(int(nhidden, kind=i8))
            shp = new_node(N_SHAPE, nodes(t)%line, nodes(t)%col)
            rng = new_node(N_RANGE, nodes(t)%line, nodes(t)%col)
            call add_kid(shp, rng)
            saved_static = static_decl
            static_decl = cur_proc == 0
            call declare_dt_var(tname, dt, shp, .true.)
            static_decl = saved_static
            tmp = name_node(tname)
            call assign_struct_constructor(tmp, cons, dt)
            asg = new_node(N_ASSIGN, nodes(t)%line, nodes(t)%col)
            nodes(asg)%a = t
            call set_b(asg, name_node(tname))
            saved = asg
            call gen_stmt(saved)
        end subroutine via_temporary

        logical function all_plain()
            integer :: q
            all_plain = .true.
            do q = 1, nkids(cons)
                if (rank_of(kid(cons, q)) > 0) all_plain = .false.
            end do
        end function all_plain

        subroutine check_array_item(it)
            integer, value :: it
            integer :: idt2, aid
            if (nodes(it)%kind /= N_NAME) call error_at(it, 'an array item in an array constructor of derived '// &
                                                        'type must be a whole array variable')
            aid = lookup(nodes(it)%name)
            if (.not. is_struct(it, idt2)) call error_at(it, 'every item of this array constructor must be of '// &
                                                         dt_name(dt))
            if (idt2 /= dt) call error_at(it, 'every item of this array constructor must be of '//dt_name(dt)// &
                                          ', not '//dt_name(idt2))
            if (syms(aid)%rank /= 1) call error_at(it, 'an array item in an array constructor must have rank 1')
        end subroutine check_array_item

        subroutine check_item(it)
            integer, value :: it
            integer :: idt2
            if (nodes(it)%kind == N_IMPLIED_DO) call error_at(it, 'nested implied DO loops in an array constructor '// &
                                                              'of derived type are not supported yet')
            if (.not. is_struct(it, idt2)) call error_at(it, 'every item of this array constructor must be of '// &
                                                         dt_name(dt))
            if (idt2 /= dt) call error_at(it, 'every item of this array constructor must be of '//dt_name(dt)// &
                                          ', not '//dt_name(idt2))
            if (rank_of(it) > 0) call error_at(it, 'array items in an array constructor of derived type are not '// &
                                               'supported yet')
        end subroutine check_item

        integer function hidden_int() result(hid)
            nhidden = nhidden + 1
            hid = add_symbol('$k'//int_str(int(nhidden, kind=i8)), TY_I8, new_slot(BANK_INT, '', .false.), .false.)
        end function hidden_int

        integer function name_of(hid) result(e)
            integer, value :: hid
            e = name_node(syms(hid)%name)
        end function name_of

        integer function name_node(nm) result(e)
            character(*), intent(in) :: nm
            e = new_node(N_NAME, nodes(t)%line, nodes(t)%col)
            nodes(e)%name = nm
        end function name_node

        integer function int_node(v) result(e)
            integer(i8), intent(in) :: v
            e = new_node(N_INT, nodes(t)%line, nodes(t)%col)
            nodes(e)%name = int_str(v)
            nodes(e)%ival = v
        end function int_node

        integer function add_node(x, y) result(e)
            integer, value :: x, y
            e = new_node(N_BINARY, nodes(t)%line, nodes(t)%col)
            nodes(e)%op = OP_ADD
            nodes(e)%a = x
            nodes(e)%b = y
        end function add_node

        integer function mul_node(x, y) result(e)
            integer, value :: x, y
            e = new_node(N_BINARY, nodes(t)%line, nodes(t)%col)
            nodes(e)%op = OP_MUL
            nodes(e)%a = x
            nodes(e)%b = y
        end function mul_node

        !> max((hi - lo + st) / st, 0) for an implied DO.
        integer function trips_node(it) result(e)
            integer, value :: it
            integer :: st, d, m
            st = nodes(it)%d
            if (st == 0) st = int_node(1_i8)
            d = new_node(N_BINARY, nodes(t)%line, nodes(t)%col)
            nodes(d)%op = OP_SUB
            nodes(d)%a = nodes(it)%c
            nodes(d)%b = nodes(it)%b
            d = add_node(d, st)
            m = new_node(N_BINARY, nodes(t)%line, nodes(t)%col)
            nodes(m)%op = OP_DIV
            nodes(m)%a = d
            nodes(m)%b = st
            e = new_node(N_CALL, nodes(t)%line, nodes(t)%col)
            nodes(e)%name = 'max'
            call add_kid(e, m)
            call add_kid(e, int_node(0_i8))
        end function trips_node

        integer function element_assign(it) result(a)
            integer, value :: it
            integer :: el
            el = new_node(N_CALL, nodes(t)%line, nodes(t)%col)
            nodes(el)%name = nodes(t)%name
            call add_kid(el, name_of(idx))
            a = new_node(N_ASSIGN, nodes(it)%line, nodes(it)%col)
            nodes(a)%a = el
            nodes(a)%b = it
        end function element_assign

        integer function step_assign() result(a)
            a = new_node(N_ASSIGN, nodes(t)%line, nodes(t)%col)
            call set_a(a, name_of(idx))
            call set_b(a, add_node(name_of(idx), int_node(1_i8)))
        end function step_assign
    end subroutine assign_struct_constructor

    !> Assign structure value src to the structure designated by tr.
    module recursive subroutine assign_struct(tr, src)
        type(sref_t), intent(in) :: tr
        integer, value :: src
        integer :: actual3(3)
        type(sref_t) :: sr, sub
        logical :: found
        integer :: dt, id, m, c, v, jf, je, pc
        integer, allocatable :: actual(:)
        character(len=63), allocatable :: cn(:)
        type(val_t) :: mk
        ! (x), the value of a structure, as is_struct takes it.
        do while (nodes(src)%kind == N_UNARY .and. nodes(src)%ival == 1)
            src = nodes(src)%a
        end do
        call locate(src)
        if (struct_merge(src)) then
            ! MERGE(tsource, fsource, mask) of structures: one or the other.
            call match_args(src, [character(7) :: 'tsource', 'fsource', 'mask'], actual3)
            call locate(src)
            if (any(actual3 == 0)) call error('MERGE requires the TSOURCE, FSOURCE and MASK arguments')
            if (rank_of(actual3(3)) > 0) call error('MERGE of structures with an array mask is not supported yet')
            mk = gen_condition(actual3(3))
            jf = emit(OP_JMPF, 0, mk%slot, 0, 0, 0, at_line, at_col)
            call assign_struct(tr, actual3(1))
            je = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
            call patch_target(jf, prog%nc + 1)
            call assign_struct(tr, actual3(2))
            call patch_target(je, prog%nc + 1)
            pc = 0
            return
        end if
        if (struct_intrinsic(src, 'pack')) then
            ! PACK(array, mask, vector) of structures: leaf by leaf.
            call match_args(src, [character(7) :: 'array', 'mask', 'vector'], actual3)
            call locate(src)
            if (actual3(1) == 0 .or. actual3(2) == 0) call error('PACK requires the ARRAY and MASK arguments')
            call struct_ref(actual3(1), sr)
            if (actual3(3) /= 0) call struct_ref(actual3(3), sub)
            dt = sr%dt
            if (dt /= tr%dt) call error('cannot assign a '//dt_name(dt)//' value to a '//dt_name(tr%dt)//' variable')
            do m = 1, dtypes(dt)%nleaf
                if (dtypes(dt)%leaves(m)%alloc .or. dtypes(dt)%leaves(m)%pointer .or. &
                    dtypes(dt)%leaves(m)%rank > 0) then
                    call pack_structs_by_element(tr, src, actual3, dt)
                    return
                end if
            end do
            do m = 1, dtypes(dt)%nleaf
                v = new_node(N_CALL, nodes(src)%line, nodes(src)%col)
                nodes(v)%name = 'pack'
                call add_kid(v, leaf_node(sr, m))
                call add_kid(v, actual3(2))
                if (actual3(3) /= 0) call add_kid(v, leaf_node(sub, m))
                call emit_assignment(leaf_node(tr, m), v)
            end do
            return
        end if
        call check_tree_whole(src)
        if (.not. is_struct(src, dt)) call error('cannot assign a value that is not of derived type to a '// &
                                                 dt_name(tr%dt)//' variable')
        if (dt /= tr%dt) call error('cannot assign a '//dt_name(dt)//' value to a '//dt_name(tr%dt)//' variable')
        if (nodes(src)%kind == N_CALL) then
            id = lookup(nodes(src)%name)
            if (syms(id)%is_type) then
                ! (ival = -9: the parent part of an extension's constructor.)
                if (dtypes(dt)%abstract .and. nodes(src)%ival /= -9) &
                    call error('an ABSTRACT type has no structure constructor')
                if (dtypes(dt)%parent /= 0) then
                    call assign_extended_constructor(tr, src, dt)
                    return
                end if
                ! A structure constructor: components by position or keyword.
                allocate (actual(dtypes(dt)%ncomp), cn(dtypes(dt)%ncomp))
                do c = 1, dtypes(dt)%ncomp
                    cn(c) = dtypes(dt)%comps(c)%name
                end do
                call match_args(src, cn, actual, constructor=.true.)
                call check_ctor_access(dt, actual, 1, src)
                do c = 1, dtypes(dt)%ncomp
                    sub = tr
                    sub%nlev = sub%nlev + 1
                    sub%path = tr%path//'%'//dtypes(dt)%comps(c)%name
                    sub%lev_rank(sub%nlev) = dtypes(dt)%comps(c)%rank
                    sub%lev_node(sub%nlev) = 0
                    sub%dt = dtypes(dt)%comps(c)%dt
                    sub%substring = 0
                    v = actual(c)
                    ! (The hidden LEN parameters of a parameterized type's
                    ! object take their values from the type, not arguments.)
                    if (v /= 0 .and. dtypes(dt)%comps(c)%name(1:1) == '$') &
                        call error_at(v, 'too many arguments to '//dt_name(dt))
                    if (v == 0) then
                        ! The default value of each leaf of the component; an
                        ! omitted ALLOCATABLE component is unallocated.
                        do m = dtypes(dt)%comps(c)%leaf0, dtypes(dt)%comps(c)%leaf0 + dtypes(dt)%comps(c)%nleaf - 1
                            if (dtypes(dt)%leaves(m)%alloc .or. dtypes(dt)%leaves(m)%deferred .or. &
                                dtypes(dt)%leaves(m)%pointer) then
                                call clear_leaf(leaf_node(tr, m), dtypes(dt)%leaves(m))
                                cycle
                            end if
                            if (.not. has_default(dtypes(dt)%leaves(m))) &
                                call error_at(src, 'component "'//dtypes(dt)%comps(c)%name//'" of '//dt_name(dt)// &
                                              ' has no default value, so the constructor must give it')
                            call emit_assignment(leaf_node(tr, m), constant_node(dtypes(dt)%leaves(m)))
                        end do
                    else if (sub%dt == 0 .and. dtypes(dt)%leaves(dtypes(dt)%comps(c)%leaf0)%pointer) then
                        ! A pointer component of a constructor is pointer-assigned.
                        call gen_ptr_assign(leaf_node(sub, 0), v)
                    else if (null_for_alloc(v, dt, c)) then
                        ! NULL() for an ALLOCATABLE component: unallocated.
                        do m = dtypes(dt)%comps(c)%leaf0, dtypes(dt)%comps(c)%leaf0 + dtypes(dt)%comps(c)%nleaf - 1
                            call clear_leaf(leaf_node(tr, m), dtypes(dt)%leaves(m))
                        end do
                    else if (sub%dt == 0 .and. dtypes(dt)%leaves(dtypes(dt)%comps(c)%leaf0)%owned) then
                        call owned_from(leaf_node(sub, 0), v, dtypes(dt)%leaves(dtypes(dt)%comps(c)%leaf0))
                    else if (sub%dt == 0 .and. dtypes(dt)%leaves(dtypes(dt)%comps(c)%leaf0)%alloc_scalar) then
                        call assign_leaf(leaf_node(sub, 0), v, dtypes(dt)%leaves(dtypes(dt)%comps(c)%leaf0))
                    else if (sub%dt == 0 .and. alloc_variable_for(v, dtypes(dt)%leaves(dtypes(dt)%comps(c)%leaf0))) then
                        ! (Its allocation status too: unallocated gives unallocated.)
                        call assign_leaf(leaf_node(sub, 0), v, dtypes(dt)%leaves(dtypes(dt)%comps(c)%leaf0))
                    else if (sub%dt == 0) then
                        ! (Of an array of structures, an array value is that of
                        ! each element's component.)
                        call assign_leaf(leaf_node(sub, 0), v, dtypes(dt)%leaves(dtypes(dt)%comps(c)%leaf0))
                    else
                        call assign_struct(sub, v)
                    end if
                end do
                return
            end if
            if (syms(id)%proc > 0) then
                ! A function result: copied into a hidden variable, then assigned.
                call struct_ref(src, sr)
                do m = 1, dtypes(dt)%nleaf
                    call assign_leaf(leaf_node(tr, m), leaf_node(sr, m), dtypes(dt)%leaves(m))
                end do
                return
            end if
        end if
        call resolve(src, sr, found)
        do m = 1, dtypes(dt)%nleaf
            call assign_leaf(leaf_node(tr, m), leaf_node(sr, m), dtypes(dt)%leaves(m))
        end do
    end subroutine assign_struct

    !> Whether actual v of component c of type dt in a structure constructor
    !> is NULL() given to an ALLOCATABLE component (of an intrinsic type).
    logical function null_for_alloc(v, dt, c) result(yes)
        integer, value :: v, dt, c
        integer :: lf
        yes = .false.
        if (v <= 0) return
        if (nodes(v)%kind /= N_CALL .or. nodes(v)%name /= 'null' .or. nkids(v) /= 0) return
        if (dtypes(dt)%comps(c)%dt /= 0) return
        lf = dtypes(dt)%comps(c)%leaf0
        yes = dtypes(dt)%leaves(lf)%alloc .or. dtypes(dt)%leaves(lf)%deferred .or. &
              dtypes(dt)%leaves(lf)%owned .or. dtypes(dt)%leaves(lf)%alloc_scalar
    end function null_for_alloc

    !> tr = PACK(array, mask [, vector]) for structures with array, ALLOCATABLE
    !> or POINTER components, which are not packed leaf by leaf: the indices of
    !> the selected elements are packed first (so the mask is evaluated once,
    !> before tr changes), then the elements are copied one by one into a
    !> hidden array, which is assigned to tr.
    recursive subroutine pack_structs_by_element(tr, src, actual3, dt)
        type(sref_t), intent(in) :: tr
        integer, value :: src, dt
        integer, intent(in) :: actual3(3)
        integer :: ivar, jvar, cons, ido, k, idx, pk, el, tmp, sz, sav, x
        type(val_t) :: av
        character(:), allocatable :: aname, vname, iname, tname
        call locate(src)
        if (rank_of(actual3(1)) /= 1) &
            call error('PACK of structures with array, ALLOCATABLE or POINTER components is supported only for '// &
                       'an ARRAY of rank 1')
        aname = named_struct(actual3(1))
        vname = ''
        if (actual3(3) /= 0) vname = named_struct(actual3(3))
        ! $idx = pack([(i, i = lbound(array, 1), ubound(array, 1))], mask)
        ivar = hidden_int()
        ido = new_node(N_IMPLIED_DO, nodes(src)%line, nodes(src)%col)
        call add_kid(ido, name_nd(syms(ivar)%name))
        x = name_nd(syms(ivar)%name)
        nodes(ido)%a = x
        x = bound_nd('lbound', aname)
        nodes(ido)%b = x
        x = bound_nd('ubound', aname)
        nodes(ido)%c = x
        cons = new_node(N_ARRAY_CONS, nodes(src)%line, nodes(src)%col)
        call add_kid(cons, ido)
        pk = new_node(N_CALL, nodes(src)%line, nodes(src)%col)
        nodes(pk)%name = 'pack'
        call add_kid(pk, cons)
        call add_kid(pk, actual3(2))
        av = gen_array(pk, TY_NONE)
        nhidden = nhidden + 1
        idx = add_symbol('$a'//int_str(int(nhidden, kind=i8)), av%ty, 0, .false.)
        syms(idx)%rank = 1
        syms(idx)%arr = av%slot
        iname = syms(idx)%name
        ! $tmp = [(array($idx(j)), j = 1, size($idx)),
        !         (vector(lbound(vector, 1) - 1 + j), j = size($idx) + 1, size(vector))]
        cons = new_node(N_ARRAY_CONS, nodes(src)%line, nodes(src)%col)
        jvar = hidden_int()
        ido = new_node(N_IMPLIED_DO, nodes(src)%line, nodes(src)%col)
        k = new_node(N_CALL, nodes(src)%line, nodes(src)%col)
        nodes(k)%name = iname
        call add_kid(k, name_nd(syms(jvar)%name))
        el = new_node(N_CALL, nodes(src)%line, nodes(src)%col)
        nodes(el)%name = aname
        call add_kid(el, k)
        call add_kid(ido, el)
        x = name_nd(syms(jvar)%name)
        nodes(ido)%a = x
        x = int_nd(1)
        nodes(ido)%b = x
        x = size_nd(iname)
        nodes(ido)%c = x
        call add_kid(cons, ido)
        if (vname /= '') then
            ido = new_node(N_IMPLIED_DO, nodes(src)%line, nodes(src)%col)
            k = binary_nd(OP_SUB, bound_nd('lbound', vname), int_nd(1))
            k = binary_nd(OP_ADD, k, name_nd(syms(jvar)%name))
            el = new_node(N_CALL, nodes(src)%line, nodes(src)%col)
            nodes(el)%name = vname
            call add_kid(el, k)
            call add_kid(ido, el)
            x = name_nd(syms(jvar)%name)
            nodes(ido)%a = x
            x = binary_nd(OP_ADD, size_nd(iname), int_nd(1))
            nodes(ido)%b = x
            x = size_nd(vname)
            nodes(ido)%c = x
            call add_kid(cons, ido)
        end if
        tname = hidden_struct(dt, 1)
        tmp = name_nd(tname)
        call assign_struct_constructor(tmp, cons, dt)
        sz = name_nd(tname)
        sav = sz
        call assign_struct(tr, sav)
    contains
        !> A name for structure array x: its own when it is a whole variable,
        !> otherwise a hidden array holding its value.
        recursive function named_struct(x) result(nm)
            integer, value :: x
            character(:), allocatable :: nm
            integer :: d, h
            if (nodes(x)%kind == N_NAME) then
                nm = nodes(x)%name
                return
            end if
            if (.not. is_struct(x, d)) call error_at(x, 'this argument of PACK must be of derived type')
            nm = hidden_struct(d, 1)
            h = name_nd(nm)
            call emit_assignment(h, x)
        end function named_struct

        integer function hidden_int() result(hid)
            nhidden = nhidden + 1
            hid = add_symbol('$k'//int_str(int(nhidden, kind=i8)), TY_I8, new_slot(BANK_INT, '', .false.), .false.)
        end function hidden_int

        integer function name_nd(nm) result(e)
            character(*), intent(in) :: nm
            e = new_node(N_NAME, nodes(src)%line, nodes(src)%col)
            nodes(e)%name = nm
        end function name_nd

        integer function int_nd(v) result(e)
            integer, value :: v
            e = new_node(N_INT, nodes(src)%line, nodes(src)%col)
            nodes(e)%name = int_str(int(v, kind=i8))
            nodes(e)%ival = v
        end function int_nd

        integer function bound_nd(fn, nm) result(e)
            character(*), intent(in) :: fn, nm
            integer :: x
            e = new_node(N_CALL, nodes(src)%line, nodes(src)%col)
            nodes(e)%name = fn
            x = name_nd(nm)
            call add_kid(e, x)
            x = int_nd(1)
            call add_kid(e, x)
        end function bound_nd

        integer function size_nd(nm) result(e)
            character(*), intent(in) :: nm
            integer :: x
            e = new_node(N_CALL, nodes(src)%line, nodes(src)%col)
            nodes(e)%name = 'size'
            x = name_nd(nm)
            call add_kid(e, x)
        end function size_nd

        integer function binary_nd(op, x, y) result(e)
            integer, value :: op, x, y
            e = new_node(N_BINARY, nodes(src)%line, nodes(src)%col)
            nodes(e)%op = op
            nodes(e)%a = x
            nodes(e)%b = y
        end function binary_nd
    end subroutine pack_structs_by_element

    !> t(...) for an extended type t: the components in order are those of the
    !> parent type (given by position or keyword, or all at once by the
    !> parent's name as a keyword) and then t's own; this assigns the parent
    !> component from a constructor of the parent and the rest as usual.
    module recursive subroutine assign_extended_constructor(tr, src, dt)
        type(sref_t), intent(in) :: tr
        integer, value :: src, dt
        integer :: pdt, np, i, a, npos, pc_node, own, whole
        type(sref_t) :: sub
        character(:), allocatable :: pname
        pdt = dtypes(dt)%parent
        pname = dtypes(dt)%comps(1)%name
        np = ctor_count(pdt)
        pc_node = new_node(N_CALL, nodes(src)%line, nodes(src)%col)
        nodes(pc_node)%name = dtypes(pdt)%name
        nodes(pc_node)%ival = -9
        own = new_node(N_CALL, nodes(src)%line, nodes(src)%col)
        nodes(own)%name = nodes(src)%name
        whole = 0
        npos = 0
        do i = 1, nkids(src)
            a = kid(src, i)
            if (nodes(a)%kind == N_KWARG) then
                if (nodes(a)%name == pname) then
                    whole = nodes(a)%a
                else if (in_ctor(pdt, nodes(a)%name)) then
                    call add_kid(pc_node, a)
                else
                    call add_kid(own, a)
                end if
            else
                npos = npos + 1
                if (npos <= np) then
                    call add_kid(pc_node, a)
                else
                    call add_kid(own, a)
                end if
            end if
        end do
        if (whole /= 0 .and. nkids(pc_node) > 0) &
            call error_at(src, 'the parent component "'//pname//'" is given both whole and by its components')
        sub = tr
        sub%nlev = sub%nlev + 1
        sub%path = tr%path//'%'//pname
        sub%lev_rank(sub%nlev) = 0
        sub%lev_node(sub%nlev) = 0
        sub%dt = pdt
        sub%substring = 0
        if (whole /= 0) then
            call assign_struct(sub, whole)
        else
            if (lookup(dtypes(pdt)%name) == 0) call error_at(src, 'type "'//dtypes(pdt)%name//'" is not visible here')
            call assign_struct(sub, pc_node)
        end if
        ! The own components: a constructor of t without the parent's.
        call own_components(tr, own, dt)
    contains
        logical function in_ctor(t, name)
            integer, value :: t
            character(*), intent(in) :: name
            in_ctor = component_path_len(t, name) > 0 .or. name == dtypes(t)%name
        end function in_ctor
    end subroutine assign_extended_constructor

    !> Whether component c of type dt is PRIVATE and the code being compiled
    !> is outside the module that defines the type.
    module logical function hidden_component(dt, c) result(hidden)
        integer, value :: dt, c
        integer :: sc
        hidden = .false.
        if (.not. dtypes(dt)%comps(c)%private) return
        sc = cur_scope
        do while (sc /= 0)
            if (sc == dtypes(dt)%scope) return
            sc = scopes(sc)%parent
        end do
        hidden = .true.
    end function hidden_component

    !> A structure constructor of dt outside its module cannot give a PRIVATE
    !> component: actual(i) is the argument for component first + i - 1.
    module subroutine check_ctor_access(dt, actual, first, n)
        integer, intent(in) :: dt, actual(:), first, n
        integer :: i, c
        do i = 1, size(actual)
            c = first + i - 1
            if (actual(i) == 0) then
                if (.not. hidden_component(dt, c)) cycle
                ! An omitted PRIVATE component needs its default value.
                if (dtypes(dt)%comps(c)%dt == 0 .and. dtypes(dt)%comps(c)%ptr_dt == 0) then
                    if (.not. has_default(dtypes(dt)%leaves(dtypes(dt)%comps(c)%leaf0)) .and. .not. &
                        (dtypes(dt)%leaves(dtypes(dt)%comps(c)%leaf0)%alloc .or. &
                         dtypes(dt)%leaves(dtypes(dt)%comps(c)%leaf0)%deferred .or. &
                         dtypes(dt)%leaves(dtypes(dt)%comps(c)%leaf0)%pointer)) &
                        call error_at(n, 'the structure constructor of '//dt_name(dt)//' cannot be used here: '// &
                                      'its PRIVATE component "'//dtypes(dt)%comps(c)%name//'" has no default value')
                end if
            else if (hidden_component(dt, c)) then
                call error_at(actual(i), 'a structure constructor of '//dt_name(dt)//' outside its module '// &
                              'cannot give its PRIVATE component "'//dtypes(dt)%comps(c)%name//'"')
            end if
        end do
    end subroutine check_ctor_access

    !> The number of components in the constructor order of type t.
    module recursive integer function ctor_count(t) result(n)
        integer, value :: t
        integer :: c
        ! (The placeholder of a type without components is not one.)
        n = 0
        do c = 1, dtypes(t)%ncomp
            if (dtypes(t)%comps(c)%name /= '$empty') n = n + 1
        end do
        if (dtypes(t)%parent /= 0) n = n - 1 + ctor_count(dtypes(t)%parent)
    end function ctor_count

    !> The components of t other than its parent component, from the
    !> arguments of constructor node own (by position from the first own one).
    module recursive subroutine own_components(tr, own, dt)
        type(sref_t), intent(in) :: tr
        integer, value :: own, dt
        integer :: c, m, v, no
        integer, allocatable :: actual(:)
        character(len=63), allocatable :: cn(:)
        type(sref_t) :: sub
        no = dtypes(dt)%ncomp - 1
        allocate (actual(max(no, 1)), cn(max(no, 1)))
        actual = 0
        do c = 2, dtypes(dt)%ncomp
            cn(c - 1) = dtypes(dt)%comps(c)%name
        end do
        if (no > 0) call match_args(own, cn(1:no), actual(1:no), constructor=.true.)
        if (no > 0) call check_ctor_access(dt, actual(1:no), 2, own)
        if (no == 0 .and. nkids(own) > 0) call error_at(own, 'too many arguments to type('//dtypes(dt)%name//')')
        do c = 2, dtypes(dt)%ncomp
            sub = tr
            sub%nlev = sub%nlev + 1
            sub%path = tr%path//'%'//dtypes(dt)%comps(c)%name
            sub%lev_rank(sub%nlev) = dtypes(dt)%comps(c)%rank
            sub%lev_node(sub%nlev) = 0
            sub%dt = dtypes(dt)%comps(c)%dt
            sub%substring = 0
            v = actual(c - 1)
            if (v == 0) then
                do m = dtypes(dt)%comps(c)%leaf0, dtypes(dt)%comps(c)%leaf0 + dtypes(dt)%comps(c)%nleaf - 1
                    if (dtypes(dt)%leaves(m)%alloc .or. dtypes(dt)%leaves(m)%deferred .or. &
                        dtypes(dt)%leaves(m)%pointer) then
                        call clear_leaf(leaf_node(tr, m), dtypes(dt)%leaves(m))
                        cycle
                    end if
                    if (.not. has_default(dtypes(dt)%leaves(m))) &
                        call error_at(own, 'component "'//dtypes(dt)%comps(c)%name//'" of '//dt_name(dt)// &
                                      ' has no default value, so the constructor must give it')
                    call emit_assignment(leaf_node(tr, m), constant_node(dtypes(dt)%leaves(m)))
                end do
            else if (sub%dt == 0 .and. dtypes(dt)%leaves(dtypes(dt)%comps(c)%leaf0)%pointer) then
                call gen_ptr_assign(leaf_node(sub, 0), v)
            else if (null_for_alloc(v, dt, c)) then
                ! NULL() for an ALLOCATABLE component: unallocated.
                do m = dtypes(dt)%comps(c)%leaf0, dtypes(dt)%comps(c)%leaf0 + dtypes(dt)%comps(c)%nleaf - 1
                    call clear_leaf(leaf_node(tr, m), dtypes(dt)%leaves(m))
                end do
            else if (sub%dt == 0 .and. dtypes(dt)%leaves(dtypes(dt)%comps(c)%leaf0)%owned) then
                call owned_from(leaf_node(sub, 0), v, dtypes(dt)%leaves(dtypes(dt)%comps(c)%leaf0))
            else if (sub%dt == 0 .and. dtypes(dt)%leaves(dtypes(dt)%comps(c)%leaf0)%alloc_scalar) then
                call assign_leaf(leaf_node(sub, 0), v, dtypes(dt)%leaves(dtypes(dt)%comps(c)%leaf0))
            else if (sub%dt == 0 .and. alloc_variable_for(v, dtypes(dt)%leaves(dtypes(dt)%comps(c)%leaf0))) then
                call assign_leaf(leaf_node(sub, 0), v, dtypes(dt)%leaves(dtypes(dt)%comps(c)%leaf0))
            else if (sub%dt == 0) then
                call emit_assignment(leaf_node(sub, 0), v)
            else
                call assign_struct(sub, v)
            end if
        end do
    end subroutine own_components

    !> An ALLOCATABLE component (handle t) given by value v in a constructor:
    !> a new object of v's type (a copy of v's object, if polymorphic).
    module recursive subroutine owned_from(t, v, lf)
        integer, value :: t, v
        type(leaf_t), intent(in) :: lf
        integer :: hv, vdt, hid
        if (lf%is_any) then
            call any_store(t, v)
            return
        end if
        hv = dt_handle(v, vdt)
        if (hv /= 0) then
            call copy_owned(t, hv, vdt)
            return
        end if
        if (.not. is_struct(v, vdt)) call error_at(v, 'this component needs a value of '//dt_name(lf%ptr_dt))
        if (.not. extends_type(vdt, lf%ptr_dt)) call error_at(v, dt_name(vdt)//' does not extend '//dt_name(lf%ptr_dt))
        if (vdt /= lf%ptr_dt .and. .not. lf%is_class) &
            call error_at(v, 'this component needs a value of '//dt_name(lf%ptr_dt))
        hid = hidden_handle()
        call new_object(hid, vdt)
        call emit_assignment(heap_element(vdt, name_node_of(hid)), v)
        call emit_assignment(t, name_node_of(hid))
    end subroutine owned_from

    !> An ALLOCATABLE array component of a type's own type (an array of
    !> handles t) given that of another structure (v): t's objects are freed,
    !> then t takes v's allocation status, shape and a copy of each object.
    recursive subroutine assign_handles(t, v, dt)
        integer, value :: t, v, dt
        integer :: it, iv, k, top, jexit, j, hid, pc, jz
        type(val_t) :: c, h, zv
        character(:), allocatable :: tn
        it = 0
        iv = 0
        if (nodes(t)%kind == N_NAME) it = lookup(nodes(t)%name)
        if (nodes(v)%kind == N_NAME) iv = lookup(nodes(v)%name)
        if (it == 0 .or. iv == 0) call error_at(v, 'assignment of a structure with an array component of its '// &
                                                  'own type is supported only between variables yet')
        if (it == iv) return
        call check_not_intent_in(it)
        tn = syms(it)%name
        syms(it)%ptr_dt = 0
        syms(iv)%ptr_dt = 0
        c = gen_expr(allocated_of(tn))
        j = emit(OP_JMPF, 0, c%slot, 0, 0, 0, at_line, at_col)
        call loop_begin(tn, k, top, jexit)
        h = gen_expr(element_of(tn, k))
        pc = emit(OP_HFREE, 0, dtypes(dt)%root, h%slot, 0, 0, at_line, at_col)
        call loop_end(k, top, jexit)
        call alloc_handles(N_DEALLOCATE, tn, 0)
        call patch_target(j, prog%nc + 1)
        c = gen_expr(allocated_of(syms(iv)%name))
        j = emit(OP_JMPF, 0, c%slot, 0, 0, 0, at_line, at_col)
        call emit_assignment(t, v)
        call loop_begin(tn, k, top, jexit)
        ! (An element 0, unallocated, stays 0.)
        h = gen_expr(element_of(tn, k))
        c = temp(TY_L)
        zv = constant_int(0_i8, TY_I8)
        pc = emit(OP_INE, c%slot, h%slot, zv%slot, 0, 0, at_line, at_col)
        jz = emit(OP_JMPF, 0, c%slot, 0, 0, 0, at_line, at_col)
        hid = hidden_handle()
        call clone_object(hid, element_of(tn, k), dt)
        call emit_assignment(element_of(tn, k), name_node_of(hid))
        call patch_target(jz, prog%nc + 1)
        call loop_end(k, top, jexit)
        call patch_target(j, prog%nc + 1)
        syms(it)%ptr_dt = dt
        syms(iv)%ptr_dt = dt
    contains
        integer function allocated_of(nm) result(r)
            character(*), intent(in) :: nm
            integer :: a
            r = new_node(N_CALL, at_line, at_col)
            nodes(r)%name = 'allocated'
            a = new_node(N_NAME, at_line, at_col)
            nodes(a)%name = nm
            call add_kid(r, a)
        end function allocated_of
    end subroutine assign_handles

    !> An error if n is an ALLOCATABLE array component of a type's own type
    !> (or a section of one) used where an array of structures is needed: it
    !> is an array of handles, usable element by element.
    module subroutine check_tree_whole(n)
        integer, value :: n
        integer :: c, id
        c = n
        if (nodes(n)%kind == N_COMPONENT .and. nodes(n)%c /= 0) c = nodes(n)%c
        if (nodes(c)%kind /= N_NAME .and. nodes(c)%kind /= N_CALL) return
        id = lookup(nodes(c)%name)
        if (id == 0) return
        if (.not. (syms(id)%own_handles .and. syms(id)%ptr_dt > 0 .and. syms(id)%rank > 0)) return
        if (nodes(c)%kind == N_CALL .and. rank_of(c) == 0) return
        call error_at(n, 'an array component of '//dt_name(syms(id)%ptr_dt)//' inside '// &
                      dt_name(syms(id)%ptr_dt)//', as a whole array, is not supported yet; use its elements one by one')
    end subroutine check_tree_whole

    !> Assign one leaf of a structure. An ALLOCATABLE component takes the
    !> allocation status of the source (and a deferred-length one its length).
    module recursive subroutine assign_leaf(t, v, lf)
        integer, value :: t, v
        type(leaf_t), intent(in) :: lf
        integer :: pc, it, iv
        if (lf%owned .and. lf%is_any .and. .not. raw_any .and. rank_of(t) > 0) then
            call any_array_assign(t, v)
            return
        end if
        if (lf%owned .and. lf%is_any .and. .not. raw_any) then
            ! A CLASS(*) ALLOCATABLE component: a copy of the value.
            call any_store(t, v)
            return
        end if
        if (lf%is_any .and. .not. lf%owned .and. lf%rank == 0 .and. .not. raw_any) then
            ! A CLASS(*) POINTER component: its association, the value itself.
            raw_any = .true.
            call emit_assignment(t, v)
            raw_any = .false.
            return
        end if
        if (lf%owned_arr .and. .not. ragged_name(t)) then
            call assign_handles(t, v, lf%ptr_dt)
            return
        end if
        if (lf%owned .and. lf%rank > 0 .and. lf%ptr_dt > 0 .and. .not. lf%is_any) then
            ! An ALLOCATABLE CLASS component of the elements of an array
            ! component: each element's object copied (a box of them: by the
            ! box's copy).
            if (.not. ragged_name(t) .and. nodes(t)%kind == N_NAME .and. nodes(v)%kind == N_NAME) then
                call assign_handles(t, v, lf%ptr_dt)
                return
            end if
        else if (lf%owned) then
            ! An ALLOCATABLE component of derived type: a copy of its object.
            call copy_owned(t, v, lf%ptr_dt)
            return
        end if
        if (nodes(t)%kind == N_NAME) then
            it = lookup(nodes(t)%name)
            if (it > 0) then
                if (syms(it)%ragged) then
                    ! The boxes of every element are copied.
                    if (nodes(v)%kind /= N_NAME) call error_at(v, 'only a whole array of structures with '// &
                                                               'ALLOCATABLE components can be assigned to one yet')
                    iv = lookup(nodes(v)%name)
                    call locate(t)
                    call check_not_intent_in(it)
                    pc = emit(OP_BOX_COPY, syms(it)%arr, syms(iv)%arr, 0, 0, 0, at_line, at_col)
                    return
                end if
            end if
        end if
        if (lf%alloc_scalar .and. nodes(t)%kind == N_NAME) then
            ! An ALLOCATABLE scalar component: a copy of another (allocated or
            ! not), or allocated to hold the value.
            it = lookup(nodes(t)%name)
            iv = 0
            ! (An ALLOCATABLE scalar given whole: its use became its element.)
            if (nodes(v)%kind == N_NAME .or. (nodes(v)%kind == N_CALL .and. nodes(v)%ival == -1)) &
                iv = lookup(nodes(v)%name)
            call locate(t)
            call check_not_intent_in(it)
            if (iv > 0) then
                if (syms(iv)%alloc_scalar) then
                    pc = emit(OP_ASSIGN_ALLOC, syms(it)%arr, syms(iv)%arr, 0, 0, 0, at_line, at_col)
                    return
                end if
            end if
            call allocate_scalar_if_needed(it)
            call emit_assignment(deref(t), v)
            return
        end if
        if ((lf%alloc .or. lf%deferred .or. lf%pointer) .and. nodes(t)%kind == N_NAME .and. nodes(v)%kind == N_NAME) then
            it = lookup(nodes(t)%name)
            iv = lookup(nodes(v)%name)
            call locate(t)
            call check_not_intent_in(it)
            if (lf%pointer) then
                ! Assigning a structure copies the association of a pointer.
                pc = emit(OP_PASSOC, syms(it)%arr, syms(iv)%arr, 0, 0, 0, at_line, at_col)
            else if (lf%alloc) then
                pc = emit(OP_ASSIGN_ALLOC, syms(it)%arr, syms(iv)%arr, 0, 0, 0, at_line, at_col)
            else if (syms(it)%rank > 0 .and. syms(iv)%rank == syms(it)%rank .and. syms(iv)%arr /= 0) then
                ! A deferred-length CHARACTER component of an array of
                ! structures: the elements' values and whether each is
                ! allocated (defined).
                pc = emit(OP_ASSIGN_ALLOC, syms(it)%arr, syms(iv)%arr, 0, 0, 0, at_line, at_col)
            else if (syms(it)%rank > 0) then
                call emit_assignment(t, v)
            else
                pc = emit(OP_MOVX, syms(it)%slot, syms(iv)%slot, BANK_CHAR, 0, 0, at_line, at_col)
            end if
            return
        end if
        if (rank_of(v) > 0 .and. rank_of(t) > rank_of(v)) then
            ! (A structure assigned to every element of an array of them: the
            ! value of its array component in each.)
            call emit_assignment(t, every_element(t, v))
            return
        end if
        call emit_assignment(t, v)
    contains
        !> Array value v of a component made the leaf t of an array of
        !> structures, for each element: RESHAPE(SPREAD(v, rank+1,
        !> SIZE(t)/SIZE(v)), SHAPE(t)).
        integer function every_element(t, v) result(r)
            integer, value :: t, v
            integer :: sp, q, x, rv
            sp = new_node(N_CALL, nodes(v)%line, nodes(v)%col)
            nodes(sp)%name = 'spread'
            call add_kid(sp, v)
            x = new_node(N_INT, nodes(v)%line, nodes(v)%col)
            rv = rank_of(v)
            nodes(x)%name = int_str(int(rv + 1, kind=i8))
            call add_kid(sp, x)
            q = new_node(N_BINARY, nodes(v)%line, nodes(v)%col)
            nodes(q)%op = OP_DIV
            x = new_node(N_CALL, nodes(v)%line, nodes(v)%col)
            nodes(x)%name = 'size'
            call add_kid(x, t)
            call set_a(q, x)
            x = new_node(N_CALL, nodes(v)%line, nodes(v)%col)
            nodes(x)%name = 'size'
            call add_kid(x, v)
            call set_b(q, x)
            call add_kid(sp, q)
            r = new_node(N_CALL, nodes(v)%line, nodes(v)%col)
            nodes(r)%name = 'reshape'
            call add_kid(r, sp)
            x = new_node(N_CALL, nodes(v)%line, nodes(v)%col)
            nodes(x)%name = 'shape'
            call add_kid(x, t)
            call add_kid(r, x)
        end function every_element

        !> Whether t names a ragged leaf (the boxes of an array of structures).
        logical function ragged_name(t) result(yes)
            integer, value :: t
            integer :: k
            yes = .false.
            if (nodes(t)%kind /= N_NAME) return
            k = lookup(nodes(t)%name)
            if (k > 0) yes = syms(k)%ragged
        end function ragged_name
    end subroutine assign_leaf

    !> t = v for arrays of CLASS(*) values (a CLASS(*) component of an array
    !> of structures, or a section of one): each value copied, and the
    !> target's old objects freed. The values themselves are moved as
    !> INTEGER(8) arrays, through a hidden array.
    module recursive subroutine any_array_assign(t, v)
        integer, value :: t, v
        integer :: h, o, pc, it
        if (nodes(t)%kind == N_NAME) then
            ! A whole ALLOCATABLE array: given v's shape, or unallocated if
            ! a whole array v is (see any_array_copy).
            if (nodes(v)%kind == N_NAME) then
                h = lookup(nodes(v)%name)
            else
                h = raw_array(v)
            end if
            it = lookup(nodes(t)%name)
            call locate(t)
            call check_not_intent_in(it)
            pc = emit(OP_BOX_COPY, syms(it)%arr, syms(h)%arr, 0, 0, 1, at_line, at_col)
            return
        end if
        h = raw_array(v)
        call locate(t)
        pc = emit(OP_BOX_COPY, syms(h)%arr, syms(h)%arr, 0, 0, 2, at_line, at_col)
        o = raw_array(t)
        call locate(t)
        pc = emit(OP_BOX_COPY, 0, syms(o)%arr, 0, 0, 3, at_line, at_col)
        call raw_store(t, name_node_of(h))
    contains
        !> A hidden ALLOCATABLE INTEGER(8) array holding the values of x.
        integer function raw_array(x) result(id)
            integer, value :: x
            integer :: arr, r
            r = rank_of(x)
            nhidden = nhidden + 1
            arr = new_array('$k'//int_str(int(nhidden, kind=i8)), r)
            call set_array_type(arr, TY_I8)
            prog%arrays(arr)%is_allocatable = .true.
            id = add_symbol('$k'//int_str(int(nhidden, kind=i8)), TY_I8, 0, .false.)
            syms(id)%rank = r
            syms(id)%arr = arr
            syms(id)%is_alloc = .true.
            pc = emit(OP_AFREE, 0, arr, 0, 0, 0, at_line, at_col)
            call raw_store(name_node_of(id), x)
        end function raw_array
    end subroutine any_array_assign

    !> Whether constructor argument v, for a component of leaf lf, is an
    !> ALLOCATABLE array or deferred-length CHARACTER variable for an
    !> ALLOCATABLE (or deferred-length) component, which then gets its
    !> allocation status too (F2008 4.5.10: unallocated gives unallocated).
    module logical function alloc_variable_for(v, lf) result(yes)
        integer, value :: v
        type(leaf_t), intent(in) :: lf
        integer :: id
        yes = .false.
        if (lf%ragged .or. lf%pointer .or. lf%owned .or. lf%ptr_dt /= 0) return
        if (.not. (lf%alloc .or. lf%deferred)) return
        if (nodes(v)%kind /= N_NAME) return
        id = lookup(nodes(v)%name)
        if (id == 0) return
        if (lf%alloc) then
            yes = syms(id)%is_alloc .and. .not. syms(id)%alloc_scalar .and. syms(id)%rank == lf%rank .and. &
                  syms(id)%ty == lf%ty
        else
            yes = syms(id)%cdeferred .and. syms(id)%rank == 0
        end if
    end function alloc_variable_for

    !> An omitted ALLOCATABLE component of a constructor: unallocated, or for
    !> deferred-length CHARACTER undefined.
    module subroutine clear_leaf(t, lf)
        integer, value :: t
        type(leaf_t), intent(in) :: lf
        integer :: pc, it, e
        if (lf%deferred .and. nodes(t)%kind == N_CALL) then
            ! A deferred-length CHARACTER component of an element of an array
            ! of structures (an element of a CHARACTER leaf, which cannot be
            ! marked unallocated, and which ALLOCATED cannot ask about): empty.
            e = new_node(N_STR, nodes(t)%line, nodes(t)%col)
            nodes(e)%name = ''
            call emit_assignment(t, e)
            return
        end if
        it = lookup(nodes(t)%name)
        if (it == 0 .or. nodes(t)%kind /= N_NAME) call error_at(t, 'internal error: unexpected component reference')
        if (lf%pointer) then
            pc = emit(OP_PNULLIFY, 0, syms(it)%arr, 0, 0, 0, at_line, at_col)
        else if (lf%alloc) then
            pc = emit(OP_AFREE, 0, syms(it)%arr, 0, 0, 0, at_line, at_col)
        else
            pc = emit(OP_UNDEF, 0, syms(it)%slot, BANK_CHAR, 0, 0, at_line, at_col)
        end if
    end subroutine clear_leaf

    !> A reference to the default value of leaf lf, as a hidden named constant.
    module function constant_node(lf) result(e)
        type(leaf_t), intent(in) :: lf
        integer :: e, id
        nhidden = nhidden + 1
        id = add_symbol('$c'//int_str(int(nhidden, kind=i8)), lf%ty, lf%init_slot, .true.)
        if (lf%init_arr /= 0) then
            ! (An array default: a named constant array.)
            syms(id)%rank = prog%arrays(lf%init_arr)%rank
            syms(id)%arr = lf%init_arr
        end if
        e = new_node(N_NAME, at_line, at_col)
        nodes(e)%name = syms(id)%name
    end function constant_node

    module logical function has_default(lf)
        type(leaf_t), intent(in) :: lf
        has_default = lf%init_slot /= 0 .or. lf%init_arr /= 0
    end function has_default

    !> The elements of leaf array arr take the default value of leaf lf (a
    !> scalar one in each, or an array one in turn for each object): in the
    !> static data, or by code.
    module subroutine fill_default(arr, lf, static)
        integer, value :: arr
        type(leaf_t), intent(in) :: lf
        logical, intent(in) :: static
        integer :: pc, p
        integer(i8) :: n, np
        if (.not. has_default(lf)) return
        if (.not. static) then
            if (lf%init_arr /= 0) then
                pc = emit(OP_AFILL_PAT, 0, arr, lf%init_arr, 0, 0, at_line, at_col)
            else
                pc = emit(OP_AFILL, 0, arr, lf%init_slot, 0, 0, at_line, at_col)
            end if
            return
        end if
        n = product(prog%arrays(arr)%ext(1:prog%arrays(arr)%rank))
        prog%arrays(arr)%has_init = .true.
        if (lf%init_slot /= 0) then
            select case (bank_of(lf%ty))
            case (BANK_INT); prog%arrays(arr)%iv = spread(prog%iinit(lf%init_slot), dim=1, ncopies=int(n))
            case (BANK_REAL); prog%arrays(arr)%rv = spread(prog%rinit(lf%init_slot), dim=1, ncopies=int(n))
            case (BANK_COMPLEX); prog%arrays(arr)%zv = spread(prog%zinit(lf%init_slot), dim=1, ncopies=int(n))
            case (BANK_CHAR); prog%arrays(arr)%sv = spread(prog%cinit(lf%init_slot), dim=1, ncopies=int(n))
            case default; prog%arrays(arr)%lv = spread(prog%linit(lf%init_slot), dim=1, ncopies=int(n))
            end select
            return
        end if
        p = lf%init_arr
        np = max(1_i8, product(prog%arrays(p)%ext(1:prog%arrays(p)%rank)))
        select case (bank_of(lf%ty))
        case (BANK_INT); prog%arrays(arr)%iv = reshape(spread(prog%arrays(p)%iv, dim=2, ncopies=int(n/np)), [n])
        case (BANK_REAL); prog%arrays(arr)%rv = reshape(spread(prog%arrays(p)%rv, dim=2, ncopies=int(n/np)), [n])
        case (BANK_COMPLEX); prog%arrays(arr)%zv = reshape(spread(prog%arrays(p)%zv, dim=2, ncopies=int(n/np)), [n])
        case (BANK_CHAR); prog%arrays(arr)%sv = reshape(spread(prog%arrays(p)%sv, dim=2, ncopies=int(n/np)), [n])
        case default; prog%arrays(arr)%lv = reshape(spread(prog%arrays(p)%lv, dim=2, ncopies=int(n/np)), [n])
        end select
    end subroutine fill_default

    !> A leaf of a scalar component of array variable id, to stand for it in
    !> SIZE, LBOUND, UBOUND, SHAPE and ALLOCATED.
    module integer function proxy_leaf(id) result(lid)
        integer, value :: id
        integer :: m, dt
        dt = syms(id)%dt
        do m = 1, dtypes(dt)%nleaf
            if (dtypes(dt)%leaves(m)%rank == 0) then
                lid = lookup(syms(id)%name//'%'//dtypes(dt)%leaves(m)%path)
                return
            end if
        end do
        ! Box numbers have the shape of the structures too.
        do m = 1, dtypes(dt)%nleaf
            lid = lookup(syms(id)%name//'%'//dtypes(dt)%leaves(m)%path)
            if (lid == 0) cycle
            if (syms(lid)%ragged .and. syms(lid)%rank == syms(id)%rank) return
        end do
        lid = 0
        call error('inquiries about an array of a type whose components are all arrays are not supported yet')
    end function proxy_leaf

    !> PRINT or READ of a structure: its leaves, in order.
    !> A whole array of derived type as an I/O item: its elements in array
    !> element order, as the implied DO ((a(i, j), i = ...), j = ...).
    module recursive subroutine struct_array_items(n, reading)
        integer, value :: n
        logical, intent(in) :: reading
        integer :: id, r, dm, inner, imp, el, v, b, t
        integer :: idx(MAX_RANK)
        id = lookup(nodes(n)%name)
        r = syms(id)%rank
        el = new_node(N_CALL, nodes(n)%line, nodes(n)%col)
        nodes(el)%name = nodes(n)%name
        do dm = 1, r
            nhidden = nhidden + 1
            idx(dm) = add_symbol('$k'//int_str(int(nhidden, kind=i8)), TY_I8, new_slot(BANK_INT, '', .false.), .false.)
            v = new_node(N_NAME, nodes(n)%line, nodes(n)%col)
            nodes(v)%name = syms(idx(dm))%name
            call add_kid(el, v)
        end do
        inner = el
        do dm = 1, r
            imp = new_node(N_IMPLIED_DO, nodes(n)%line, nodes(n)%col)
            v = new_node(N_NAME, nodes(n)%line, nodes(n)%col)
            nodes(v)%name = syms(idx(dm))%name
            nodes(imp)%a = v
            call set_b(imp, bound_call('lbound', dm))
            call set_c(imp, bound_call('ubound', dm))
            call add_kid(imp, inner)
            inner = imp
        end do
        t = TY_NONE
        call gen_implied_do(inner, merge(3, 1, reading), 0, t, .false.)
    contains
        integer function bound_call(fn, d) result(c)
            character(*), intent(in) :: fn
            integer, value :: d
            c = new_node(N_CALL, nodes(n)%line, nodes(n)%col)
            nodes(c)%name = fn
            b = new_node(N_NAME, nodes(n)%line, nodes(n)%col)
            nodes(b)%name = nodes(n)%name
            call add_kid(c, b)
            b = new_node(N_INT, nodes(n)%line, nodes(n)%col)
            nodes(b)%name = int_str(int(d, kind=i8))
            nodes(b)%ival = d
            call add_kid(c, b)
        end function bound_call
    end subroutine struct_array_items

    !> A section a(..., lo:hi:st, ...) of an array of derived type as an I/O
    !> item: its elements, as the implied DO ((a(..., i, ..., j, ...), i = lo, hi, st), j = ...).
    module recursive subroutine struct_section_items(n, reading)
        integer, value :: n
        logical, intent(in) :: reading
        integer :: el, inner, imp, d, k, v, t, id
        integer :: vars(MAX_RANK)
        el = new_node(N_CALL, nodes(n)%line, nodes(n)%col)
        nodes(el)%name = nodes(n)%name
        vars = 0
        do d = 1, nkids(n)
            k = kid(n, d)
            if (nodes(k)%kind == N_RANGE) then
                nhidden = nhidden + 1
                id = add_symbol('$k'//int_str(int(nhidden, kind=i8)), TY_I8, new_slot(BANK_INT, '', .false.), .false.)
                vars(d) = id
                v = new_node(N_NAME, nodes(n)%line, nodes(n)%col)
                nodes(v)%name = syms(id)%name
                call add_kid(el, v)
            else
                if (rank_of(k) > 0) call error_at(n, 'a section of an array of derived type with a vector '// &
                                                  'subscript cannot be an input item yet')
                call add_kid(el, k)
            end if
        end do
        inner = el
        do d = 1, nkids(n)
            if (vars(d) == 0) cycle
            k = kid(n, d)
            imp = new_node(N_IMPLIED_DO, nodes(n)%line, nodes(n)%col)
            v = new_node(N_NAME, nodes(n)%line, nodes(n)%col)
            nodes(v)%name = syms(vars(d))%name
            nodes(imp)%a = v
            nodes(imp)%b = nodes(k)%a
            if (nodes(imp)%b == 0) call set_b(imp, bound_of('lbound', d))
            nodes(imp)%c = nodes(k)%b
            if (nodes(imp)%c == 0) call set_c(imp, bound_of('ubound', d))
            nodes(imp)%d = nodes(k)%c
            call add_kid(imp, inner)
            inner = imp
        end do
        t = TY_NONE
        call gen_implied_do(inner, merge(3, 1, reading), 0, t, .false.)
    contains
        integer function bound_of(fn, dm) result(c)
            character(*), intent(in) :: fn
            integer, value :: dm
            integer :: b
            c = new_node(N_CALL, nodes(n)%line, nodes(n)%col)
            nodes(c)%name = fn
            b = new_node(N_NAME, nodes(n)%line, nodes(n)%col)
            nodes(b)%name = nodes(n)%name
            call add_kid(c, b)
            b = new_node(N_INT, nodes(n)%line, nodes(n)%col)
            nodes(b)%name = int_str(int(dm, kind=i8))
            nodes(b)%ival = dm
            call add_kid(c, b)
        end function bound_of
    end subroutine struct_section_items

    !> The I/O items of structure n (in a READ if reading, else a PRINT or
    !> WRITE): its leaves in component order.
    module recursive subroutine struct_items(n, reading)
        integer, value :: n
        logical, intent(in) :: reading
        type(sref_t) :: sr
        integer :: m, e
        if (reading) then
            call struct_ref_var(n, sr)
        else
            call struct_ref(n, sr)
        end if
        if (struct_rank(sr) > 0) then
            if (nodes(n)%kind /= N_NAME .and. .not. reading) then
                ! An output section (or array value): copied into a hidden array first.
                block
                    type(sref_t) :: hs
                    logical :: found
                    integer :: nm
                    nm = new_node(N_NAME, nodes(n)%line, nodes(n)%col)
                    call set_name(nm, hidden_struct(sr%dt, struct_rank(sr)))
                    call resolve(nm, hs, found)
                    do m = 1, dtypes(sr%dt)%nleaf
                        call assign_leaf(leaf_node(hs, m), leaf_node(sr, m), dtypes(sr%dt)%leaves(m))
                    end do
                    call struct_array_items(nm, reading)
                end block
                return
            end if
            if (nodes(n)%kind == N_CALL) then
                call struct_section_items(n, reading)
                return
            end if
            if (nodes(n)%kind /= N_NAME) call error_at(n, 'a section of an array of derived type cannot be an '// &
                                                       'input item yet; use its elements in a DO loop')
            call struct_array_items(n, reading)
            return
        end if
        do m = 1, dtypes(sr%dt)%nleaf
            if (dtypes(sr%dt)%leaves(m)%alloc .or. dtypes(sr%dt)%leaves(m)%deferred) &
                call error_at(n, 'a structure with ALLOCATABLE components cannot be an input or output item; '// &
                              'use its components')
            if (dtypes(sr%dt)%leaves(m)%pointer .or. dtypes(sr%dt)%leaves(m)%ptr_dt > 0) &
                call error_at(n, 'a structure with POINTER or ALLOCATABLE components cannot be an input or '// &
                              'output item; use its components')
        end do
        call struct_items_ref(sr, reading)
        if (m < 0 .or. e < 0) continue
    end subroutine struct_items

    !> The components of structure sr in order; a component that is an array
    !> of structures is taken element by element, as Fortran requires.
    module recursive subroutine struct_items_ref(sr, reading)
        type(sref_t), intent(in) :: sr
        logical, intent(in) :: reading
        type(sref_t) :: sub
        integer :: c, dt, cdt, crank, e, dm, args, x, total, k
        integer(i8) :: pos(MAX_RANK)
        dt = sr%dt
        do c = 1, dtypes(dt)%ncomp
            ! (The placeholder of a type without components, and the LEN
            ! parameters of a parameterized type's object, are not items.)
            if (dtypes(dt)%comps(c)%name(1:1) == '$') cycle
            if (hidden_component(dt, c)) &
                call error('an input or output item of '//dt_name(dt)//' cannot be used here: its component "'// &
                           dtypes(dt)%comps(c)%name//'" is PRIVATE to its module')
            cdt = dtypes(dt)%comps(c)%dt
            crank = dtypes(dt)%comps(c)%rank
            sub = sr
            sub%nlev = sr%nlev + 1
            sub%path = sr%path//'%'//dtypes(dt)%comps(c)%name
            sub%lev_rank(sub%nlev) = crank
            sub%lev_node(sub%nlev) = 0
            sub%dt = cdt
            sub%substring = 0
            if (cdt == 0) then
                e = leaf_node(sub, 0)
                if (reading) then
                    call read_target(e)
                else
                    call print_one(e)
                end if
            else if (crank == 0) then
                call struct_items_ref(sub, reading)
            else
                total = int(product(dtypes(dt)%comps(c)%ext(1:crank)))
                if (total > 10000) call error('this structure has too many elements to be an input or output item')
                pos = 0
                do k = 1, total
                    args = new_node(N_ARGLIST, at_line, at_col)
                    do dm = 1, crank
                        x = int_node(dtypes(dt)%comps(c)%lo(dm) + pos(dm))
                        call add_kid(args, x)
                    end do
                    sub%lev_node(sub%nlev) = args
                    call struct_items_ref(sub, reading)
                    do dm = 1, crank
                        pos(dm) = pos(dm) + 1
                        if (pos(dm) < dtypes(dt)%comps(c)%ext(dm)) exit
                        pos(dm) = 0
                    end do
                end do
            end if
        end do
    end subroutine struct_items_ref

    !> A node with the INTEGER constant v.
    module integer function int_node(v) result(e)
        integer(i8), intent(in) :: v
        integer :: lit
        lit = new_node(N_INT, at_line, at_col)
        nodes(lit)%name = int_str(abs(v))
        e = lit
        if (v < 0) then
            e = new_node(N_UNARY, at_line, at_col)
            nodes(e)%op = OP_NEG
            nodes(e)%a = lit
        end if
    end function int_node

    !> A structure that is a variable (for READ and INTENT(OUT) arguments).
    module recursive subroutine struct_ref_var(n, sr)
        integer, value :: n
        type(sref_t), intent(out) :: sr
        logical :: found
        call resolve(n, sr, found)
        if (.not. found .or. sr%dt == 0) call error_at(n, 'a variable of derived type is required here')
    end subroutine struct_ref_var

    !> The preparation table covers every node, including those made while compiling.
    module subroutine grow_prep()
        integer, allocatable :: t1(:), t2(:), t3(:), t4(:)
        integer :: n
        n = size(prep_loop)
        if (n >= size(nodes)) return
        allocate (t1(size(nodes)), t2(size(nodes)), t3(size(nodes)), t4(size(nodes)))
        t1 = 0
        t2 = 0
        t3 = 0
        t4 = 0
        t1(1:n) = prep_loop
        t2(1:n) = prep_kind
        t3(1:n) = prep_slot
        t4(1:n) = prep_ty
        call move_alloc(t1, prep_loop)
        call move_alloc(t2, prep_kind)
        call move_alloc(t3, prep_slot)
        call move_alloc(t4, prep_ty)
    end subroutine grow_prep

    !> Node t (N_CALL) is a substring of a CHARACTER scalar, as in s(i:j).
    module logical function is_char_scalar(t)
        integer, value :: t
        integer :: id
        is_char_scalar = .false.
        id = lookup(nodes(t)%name)
        if (id == 0) return
        if (syms(id)%proc > 0 .or. syms(id)%rank > 0) return
        is_char_scalar = syms(id)%ty == TY_STR
    end function is_char_scalar

    !> Store CHARACTER value v into designator t: a scalar variable, a
    !> substring s(i:j), an array element a(k) or a substring a(k)(i:j).
    module recursive subroutine store_char(t, v)
        integer, value :: t
        type(val_t), intent(in) :: v
        integer :: id, pc, idx, lo, hi, base, mode
        type(val_t) :: e
        if (v%ty /= TY_STR) call error('cannot assign a '//type_name(v%ty)//' value to a CHARACTER variable')
        base = t
        if (nodes(t)%kind == N_SUBSTR) base = nodes(t)%a
        id = lookup(nodes(base)%name)
        if (nodes(base)%kind == N_NAME) id = variable(nodes(base)%name)
        if (id == 0) call error('"'//nodes(base)%name//'" is not declared')
        if (syms(id)%ty /= TY_STR .or. syms(id)%proc > 0) &
            call error('"'//nodes(base)%name//'" is not a CHARACTER variable')
        if (syms(id)%is_param) call error('cannot assign to PARAMETER "'//object_of(syms(id)%name)//'"')
        call check_not_intent_in(id)
        select case (nodes(t)%kind)
        case (N_NAME)
            if (syms(id)%rank > 0) call error('cannot assign a scalar here to the whole array "'//syms(id)%name//'"')
            mode = merge(0, 1, syms(id)%cdeferred)
            pc = emit(OP_CSET, syms(id)%slot, v%slot, mode, 0, 0, at_line, at_col)
        case (N_CALL)
            if (syms(id)%rank == 0) then
                call substring_range(t, lo, hi)
                pc = emit(OP_CSETSUB, syms(id)%slot, v%slot, lo, hi, 0, at_line, at_col)
            else
                if (rank_of(t) > 0) call error('cannot assign a scalar to an array section here')
                idx = gen_index(t, id)
                e = fit_to_array(v, id)
                pc = emit(OP_ASTORE, 0, syms(id)%arr, idx, e%slot, 0, at_line, at_col)
            end if
        case default
            ! a(k)(i:j): read the element (defined or not), change it, store it.
            if (syms(id)%rank == 0) call error('"'//syms(id)%name//'" is not an array')
            if (rank_of(base) > 0) call error('substrings of array sections are not supported yet')
            idx = gen_index(base, id)
            e = temp(TY_STR)
            pc = emit(OP_ALOADX, e%slot, syms(id)%arr, idx, 0, 0, at_line, at_col)
            call substring_range_node(nodes(t)%b, lo, hi)
            pc = emit(OP_CSETSUB, e%slot, v%slot, lo, hi, 0, at_line, at_col)
            pc = emit(OP_ASTORE, 0, syms(id)%arr, idx, e%slot, 0, at_line, at_col)
        end select
    end subroutine store_char

    !> The range of substring reference t = s(i:j): slots of i and j (0 when absent).
    module recursive subroutine substring_range(t, lo, hi)
        integer, value :: t
        integer, intent(out) :: lo, hi
        if (nkids(t) /= 1) call error_at(t, 'a substring has the form s(i:j)')
        call substring_range_node(kid(t, 1), lo, hi)
    end subroutine substring_range

    module recursive subroutine substring_range_node(r, lo, hi)
        integer, value :: r
        integer, intent(out) :: lo, hi
        if (nodes(r)%kind /= N_RANGE) call error_at(r, 'a substring has the form s(i:j)')
        if (nodes(r)%c /= 0) call error_at(r, 'a substring cannot have a stride')
        lo = optional_subscript(nodes(r)%a)
        hi = optional_subscript(nodes(r)%b)
    end subroutine substring_range_node

    !> Inside a pure procedure (every function, and PURE subroutines).
    module logical function in_pure()
        in_pure = .false.
        if (cur_proc > 0) in_pure = procs(cur_proc)%pure
    end function in_pure

    module logical function in_simple()
        in_simple = .false.
        if (cur_proc > 0) in_simple = procs(cur_proc)%simple
    end function in_simple

    !> In a SIMPLE procedure (F2023), name node n may not be a variable of
    !> its host or of a module (named constants are fine).
    module subroutine check_simple_ref(n)
        integer, value :: n
        integer :: id
        if (.not. in_simple()) return
        if (len(nodes(n)%name) == 0) return
        if (nodes(n)%name(1:1) == '$') return
        id = lookup(nodes(n)%name)
        if (id == 0) return
        if (syms(id)%proc > 0 .or. syms(id)%is_type .or. syms(id)%is_param) return
        if (syms(id)%is_global .or. (procs(cur_proc)%host >= 0 .and. syms(id)%scope /= procs(cur_proc)%body_scope &
                                     .and. syms(id)%scope < procs(cur_proc)%body_scope)) &
            call error_at(n, unit_name()//' cannot use "'//syms(id)%name//'", a variable of its host or a module')
    end subroutine check_simple_ref

    module function unit_name() result(s)
        character(:), allocatable :: s
        character(:), allocatable :: kw
        kw = 'pure'
        if (procs(cur_proc)%simple) kw = 'simple'
        if (procs(cur_proc)%is_sub) then
            s = kw//' subroutine "'//procs(cur_proc)%name//'"'
        else
            s = kw//' function "'//procs(cur_proc)%name//'"'
        end if
    end function unit_name

    !> CALL of subroutine pid. INTENT(IN) arguments are passed as for
    !> functions. An INTENT(OUT) or INTENT(INOUT) argument must be a variable:
    !> a scalar is copied in (INOUT) and back out, with whether it is defined;
    !> a whole array shares its storage; an array section is copied into a
    !> temporary and back.
    module recursive subroutine gen_sub_call(s, pid)
        integer, value :: s, pid
        integer :: nd, i, j, k, id, pc, t, mark, jg, jp, jq, src, cons
        integer, allocatable :: actual(:), how(:), target(:), idx(:), cond(:), sublo(:), subhi(:)
        type(val_t), allocatable :: vals(:)
        type(val_t) :: zero, tv, sv
        type(subs_t), allocatable :: ss(:)
        character(len=63), allocatable :: dn(:)
        character(:), allocatable :: sname, dname
        logical :: in_only, goto_check
        goto_check = .false.
        call locate(s)
        sname = procs(pid)%name
        if (in_pure() .and. .not. procs(pid)%pure) &
            call error('"'//sname//'" is not pure, so '//unit_name()//' cannot call it')
        if (in_simple() .and. .not. procs(pid)%simple) &
            call error('"'//sname//'" is not simple, so '//unit_name()//' cannot call it')
        if (concurrent_depth > 0 .and. .not. procs(pid)%pure) &
            call error('"'//sname//'" is not pure, so a DO CONCURRENT construct cannot call it')
        call check_external_interface(s, pid)
        nd = procs(pid)%nd
        allocate (actual(nd), how(nd), target(nd), idx(nd), vals(nd), ss(nd), dn(nd), cond(nd), sublo(nd), subhi(nd))
        mark = ncopyback
        call expand_actuals(s, pid, actual)
        ! How argument i is passed (before the call) and passed back (after):
        !  -2  an OPTIONAL dummy of the caller, passed on present or not
        !  -3  the same, to a dummy that may change it, target = its storage:
        !      a scalar is copied back (an array shares its storage)
        !  -1  absent (an OPTIONAL dummy)
        !   0  a value only: copied in (scalar) or bound (array), nothing back
        !   1  a scalar variable, target = its slot: copied in and back
        !   2  an array element, target = the array, idx = its index slot:
        !      copied in and back
        !   3  a whole array, target = the array: bound, unbound after
        !   4  an array section, target = the array, ss = its subscripts:
        !      copied into temporary vals(i)%slot, and back into the section
        !   5  an ALLOCATABLE or POINTER dummy, target = the actual's array:
        !      moved in and back
        !   6  an array element starting a dummy array (sequence association),
        !      target and idx from element_start: bound from it, unbound after
        !   7  a scalar variable given to an assumed-rank dummy, target = its
        !      slot: in a temporary, element 0 copied back
        !   8  an array element given to an assumed-rank dummy, target = the
        !      array, idx = its index: in a temporary, copied back
        !   9  a scalar passed in only, with whether it is defined (MOVX)
        !  11  an array element passed in only, with whether it is defined:
        !      target = the array, idx = its index slot (ALOADX)
        !  10  (--complex-as-real) a COMPLEX array as REAL or the reverse: a
        !      converted temporary, converted back into target (idx = mode)
        !  12  a scalar TARGET dummy, associated with the actual's storage:
        !      target and idx from target_actual, vals(i)%slot its kind
        !  13  a substring s(i:j) given to a dummy that may change it, target
        !      = the slot of s, sublo and subhi = slots of i and j: copied
        !      into temporary vals(i)%slot, and back into the substring
        !  14  the same for a(k)(i:j), target = the array, idx = k's index
        how = 0
        target = 0
        idx = 0
        cond = 0
        ! (cond(i): for an ALLOCATABLE or POINTER actual of an OPTIONAL dummy,
        ! whether it is allocated, else absent; the code that evaluates it
        ! is skipped when not, to the next argument's: jg.)
        jg = 0
        do i = 1, nd
            if (jg /= 0) call patch_target(jg, prog%nc + 1)
            jg = 0
            k = actual(i)
            ! (A reference to a function with a scalar POINTER result: its
            ! target, a variable the procedure may define.)
            if (k /= 0) then
                if (scalar_pointer_call(k)) then
                    k = pointer_result_target(k)
                    actual(i) = k
                end if
            end if
            dname = procs(pid)%dname(i)%s
            if (k == 0) then
                if (.not. procs(pid)%dopt(i)) &
                    call error_at(s, trim(merge('subroutine', 'function  ', procs(pid)%is_sub))//' "'//sname// &
                                  '" requires the argument "'//dname//'"')
                how(i) = -1
                cycle
            end if
            call locate(k)
            call check_any_array_actual(k, pid, i)
            if (passes_optional(k, pid, i)) then
                how(i) = -2
                if (syms(lookup(nodes(k)%name))%ty /= procs(pid)%dty(i) .and. .not. any_array_dummy(pid, i)) &
                    call error('argument "'//dname//'" of "'//sname//'" must be '//type_name(procs(pid)%dty(i))// &
                               ', not '//type_name(syms(lookup(nodes(k)%name))%ty))
                cycle
            end if
            if (passes_optional_back(k, pid, i)) then
                how(i) = -3
                target(i) = passed_store(k)
                vals(i)%ty = syms(lookup(nodes(k)%name))%ty
                if (vals(i)%ty /= procs(pid)%dty(i)) &
                    call error('argument "'//dname//'" of "'//sname//'" must be '//type_name(procs(pid)%dty(i))// &
                               ', not '//type_name(vals(i)%ty))
                cycle
            end if
            cond(i) = present_actual(k, pid, i)
            if (cond(i) /= 0) jg = emit(OP_JMPF, 0, cond(i), 0, 0, 0, at_line, at_col)
            if (changed_substring(k, i, id)) then
                ! (Its range, and the element's index, now: the call may
                ! change the variables they use.)
                if (nodes(k)%kind == N_CALL) then
                    how(i) = 13
                    target(i) = syms(id)%slot
                    call substring_range(k, sublo(i), subhi(i))
                    sv = val_t(syms(id)%slot, TY_STR)
                else
                    how(i) = 14
                    target(i) = syms(id)%arr
                    idx(i) = gen_index(nodes(k)%a, id)
                    call substring_range_node(nodes(k)%b, sublo(i), subhi(i))
                    sv = temp(TY_STR)
                    call locate(k)
                    pc = emit(OP_ALOADX, sv%slot, target(i), idx(i), 0, 0, at_line, at_col)
                end if
                call locate(k)
                vals(i) = temp(TY_STR)
                pc = emit(OP_SUBSTR, vals(i)%slot, sv%slot, sublo(i), subhi(i), 0, at_line, at_col)
                cycle
            end if
            if (procs(pid)%dtarget(i)) then
                how(i) = 12
                if (procs(pid)%dintent(i) == INTENT_OUT .or. procs(pid)%dintent(i) == INTENT_INOUT) &
                    id = defined_variable(k)
                call target_actual(k, pid, i, trim(merge('subroutine', 'function  ', procs(pid)%is_sub))// &
                                   ' "'//sname//'"', t, target(i), idx(i))
                vals(i) = val_t(t, procs(pid)%dty(i))
                cycle
            end if
            if ((procs(pid)%dalloc(i) .and. procs(pid)%drank(i) > 0) .or. procs(pid)%dpointer(i)) then
                how(i) = 5
                target(i) = alloc_actual(k, pid, i, trim(merge('subroutine', 'function  ', procs(pid)%is_sub))// &
                                         ' "'//sname//'"')
                vals(i) = val_t(target(i), procs(pid)%dty(i))
                cycle
            end if
            ! (Not a deferred-length component of a structure, passed as a leaf.)
            if (procs(pid)%ddefer(i) .and. procs(pid)%drank(i) == 0 .and. index(dname, '%') == 0) then
                ! An ALLOCATABLE CHARACTER scalar (deferred length): the actual
                ! argument must be one too.
                id = 0
                if (nodes(k)%kind == N_NAME) id = lookup(nodes(k)%name)
                if (id > 0) then
                    if (.not. syms(id)%cdeferred .or. syms(id)%rank /= 0 .or. syms(id)%proc /= 0) id = 0
                end if
                if (id == 0) call error('argument "'//dname//'" of "'//sname//'" is an ALLOCATABLE CHARACTER '// &
                                        'scalar of deferred length, so it must be such a variable')
                if (procs(pid)%dintent(i) == INTENT_IN) then
                    ! (Its value and whether it is allocated, as below.)
                    how(i) = 9
                    target(i) = syms(id)%slot
                    vals(i) = val_t(syms(id)%slot, syms(id)%ty)
                    cycle
                end if
            end if
            if (procs(pid)%dtarget_arr(i)) then
                ! A TARGET dummy array: a temporary that shares the actual's
                ! storage, when it can (see shared_actual), copied back
                ! after the call if it was copied after all (a section that
                ! is not contiguous) and the procedure may change it.
                t = shared_actual(k, pid, i, ss(i))
                if (t > 0) then
                    if (procs(pid)%dintent(i) == INTENT_OUT .or. procs(pid)%dintent(i) == INTENT_INOUT) &
                        id = defined_variable(k)
                    vals(i) = val_t(t, procs(pid)%dty(i))
                    if (rank_of(k) > 0 .and. procs(pid)%dintent(i) /= INTENT_IN .and. definable_actual(k)) then
                        how(i) = 4
                        target(i) = syms(lookup(nodes(k)%name))%arr
                    end if
                    cycle
                end if
            end if
            ! An argument without INTENT is passed in and out when the actual
            ! argument is a variable, and only in otherwise.
            in_only = procs(pid)%dintent(i) == INTENT_IN
            if (procs(pid)%dintent(i) == 0) in_only = .not. definable_actual(k) .or. dummy_unchanged(pid, i)
            ! A reference to a function with a POINTER result is a variable
            ! (F2008): the temporary that holds the result shares its target,
            ! which the procedure defines through the dummy.
            if (pointer_result_ref(k)) in_only = .true.
            if (complex_as_real) then
                id = complex_real_actual(k, pid, i)
                if (id > 0) then
                    ! A COMPLEX array as a REAL one (or the reverse): a
                    ! temporary, converted back after the call.
                    t = complex_real_temp(k, id, pid, i, .not. in_only)
                    vals(i) = val_t(t, procs(pid)%dty(i))
                    if (.not. in_only) then
                        if (syms(id)%is_param) call error('cannot pass PARAMETER "'//syms(id)%name// &
                                                          '" to argument "'//dname//'", which may change it')
                        call check_not_intent_in(id)
                        how(i) = 10
                        target(i) = syms(id)%arr
                        idx(i) = merge(2, 4, is_complex(syms(id)%ty))
                    end if
                    cycle
                end if
            end if
            if (in_only) then
                if (procs(pid)%dassumed_rank(i)) then
                    vals(i) = assumed_rank_actual(k)
                else if (procs(pid)%drank(i) == 0) then
                    if (rank_of(k) > 0) call error('argument "'//dname//'" of "'//sname//'" must be a scalar')
                    id = plain_scalar_actual(k, procs(pid)%dty(i))
                    if (id > 0) then
                        ! Its value and whether it is defined: an undefined
                        ! one is an error only where the procedure uses it.
                        how(i) = 9
                        target(i) = syms(id)%slot
                        vals(i) = val_t(syms(id)%slot, syms(id)%ty)
                    else if (deferred_element(k, pid, i, id)) then
                        ! An element of the deferred-length CHARACTER leaf of
                        ! an array of structures: its value and whether it is
                        ! defined (allocated).
                        how(i) = 11
                        target(i) = syms(id)%arr
                        idx(i) = gen_index(k, id)
                        vals(i) = val_t(0, syms(id)%ty)
                    else
                        vals(i) = gen_expr(k)
                    end if
                else if (procs(pid)%dshape(i) /= 0) then
                    if (rank_of(k) == 0 .and. procs(pid)%dty(i) == TY_STR .and. .not. element_actual(k)) then
                        ! A CHARACTER scalar for a CHARACTER array (sequence
                        ! association, F2003 12.4.1.5): an array of one element.
                        cons = new_node(N_ARRAY_CONS, nodes(k)%line, nodes(k)%col)
                        call add_kid(cons, k)
                        vals(i) = gen_array(cons, TY_NONE)
                    else if (rank_of(k) == 0) then
                        how(i) = 6
                        target(i) = element_start(k, idx(i))
                        vals(i) = val_t(target(i), syms(lookup(nodes(k)%name))%ty)
                    else
                        vals(i) = gen_array(k, TY_NONE)
                    end if
                else
                    if (is_assumed_rank_name(k)) call error_at(k, 'an assumed-rank array can only be passed to '// &
                                                                 'an assumed-rank dummy; use SELECT RANK')
                    if (rank_of(k) /= procs(pid)%drank(i)) &
                        call error('argument "'//dname//'" of "'//sname//'" must be an array of rank '// &
                                   int_str(int(procs(pid)%drank(i), kind=i8)))
                    vals(i) = gen_array(k, TY_NONE)
                end if
            else if (procs(pid)%dassumed_rank(i) .and. rank_of(k) == 0) then
                ! A scalar variable that the subroutine may define, through an
                ! assumed-rank dummy: in a temporary, copied back.
                if (nodes(k)%kind /= N_NAME .and. nodes(k)%kind /= N_CALL) call not_variable()
                id = variable(nodes(k)%name)
                if (syms(id)%is_param .or. syms(id)%intent_in .or. syms(id)%proc > 0) call not_variable()
                call check_not_intent_in(id)
                if (nodes(k)%kind == N_NAME) then
                    how(i) = 7
                    target(i) = syms(id)%slot
                else
                    ! An array element.
                    if (syms(id)%rank == 0) call not_variable()
                    how(i) = 8
                    target(i) = syms(id)%arr
                    idx(i) = gen_index(k, id)
                end if
                ! (An INTENT(OUT) dummy: the actual need not be defined.)
                vals(i) = assumed_rank_actual(k, procs(pid)%dintent(i) == INTENT_OUT)
            else
                ! A variable that the subroutine defines.
                id = defined_variable(k)
                if (procs(pid)%dshape(i) /= 0 .and. nodes(k)%kind == N_NAME .and. syms(id)%rank == 0 .and. &
                    syms(id)%ty == TY_STR .and. procs(pid)%dty(i) == TY_STR) then
                    ! A CHARACTER scalar for a CHARACTER array (sequence
                    ! association): an array of one element, copied back.
                    cons = new_node(N_ARRAY_CONS, nodes(k)%line, nodes(k)%col)
                    call add_kid(cons, k)
                    vals(i) = gen_array(cons, TY_NONE)
                    how(i) = 7
                    target(i) = syms(id)%slot
                    goto_check = .true.
                else if (procs(pid)%dshape(i) /= 0 .and. rank_of(k) == 0 .and. nodes(k)%kind == N_CALL) then
                    ! An array element: the dummy array starts there.
                    how(i) = 6
                    target(i) = element_start(k, idx(i))
                    vals(i)%ty = syms(id)%ty
                    vals(i)%slot = target(i)
                    goto_check = .true.
                else if (procs(pid)%dshape(i) /= 0 .and. rank_of(k) > 0) then
                    continue
                else if (procs(pid)%dassumed_rank(i)) then
                    continue
                else if (rank_of(k) /= procs(pid)%drank(i)) then
                    if (is_assumed_rank_name(k)) call error_at(k, 'an assumed-rank array can only be passed to '// &
                                                                 'an assumed-rank dummy; use SELECT RANK')
                    if (procs(pid)%drank(i) == 0) call error('argument "'//dname//'" of "'//sname//'" must be a scalar')
                    call error('argument "'//dname//'" of "'//sname//'" must be an array of rank '// &
                               int_str(int(procs(pid)%drank(i), kind=i8)))
                end if
                if (.not. goto_check) vals(i)%ty = syms(id)%ty
                if (goto_check) then
                    goto_check = .false.
                else if (procs(pid)%drank(i) == 0) then
                    if (nodes(k)%kind == N_NAME) then
                        how(i) = 1
                        target(i) = syms(id)%slot
                    else
                        how(i) = 2
                        target(i) = syms(id)%arr
                        idx(i) = gen_index(k, id)
                    end if
                else if (nodes(k)%kind == N_NAME) then
                    how(i) = 3
                    target(i) = syms(id)%arr
                else
                    how(i) = 4
                    target(i) = syms(id)%arr
                    ss(i) = eval_subscripts(k, id)
                    t = new_temp_array(rank_of(k), syms(id)%ty)
                    call locate(k)
                    call emit_section(target(i), ss(i))
                    pc = emit(OP_SEC_GETX, t, 0, 0, 0, 0, at_line, at_col)
                    vals(i)%slot = t
                end if
                ! A variable passed twice, once to be defined, would alias.
                if (nodes(k)%kind == N_NAME) then
                    do j = 1, nd
                        if (j == i .or. actual(j) == 0) cycle
                        if (nodes(actual(j))%kind == N_NAME .or. nodes(actual(j))%kind == N_CALL) then
                            if (nodes(actual(j))%name == nodes(k)%name .and. .not. harmless_alias(j)) &
                                call error('"'//nodes(k)%name//'" is passed to "'//sname//'" twice, and argument "'// &
                                           dname//'" can change it')
                        end if
                    end do
                end if
            end if
            if (vals(i)%ty /= procs(pid)%dty(i) .and. .not. any_array_dummy(pid, i)) &
                call error('argument "'//dname//'" of "'//sname//'" must be '//type_name(procs(pid)%dty(i))// &
                           ', not '//type_name(vals(i)%ty))
        end do
        if (jg /= 0) call patch_target(jg, prog%nc + 1)
        call locate(s)
        do i = 1, nd
            jp = 0
            if (cond(i) /= 0) jp = emit(OP_JMPF, 0, cond(i), 0, 0, 0, at_line, at_col)
            if (how(i) >= 0) call pass_present(pid, i)
            select case (how(i))
            case (-1)
                call pass_absent(pid, i)
            case (-2, -3)
                call pass_optional(pid, i, actual(i))
            case (0)
                if (procs(pid)%drank(i) == 0) then
                    pc = emit(mov_op(vals(i)%ty), procs(pid)%xstore(i), vals(i)%slot, 0, 0, 0, at_line, at_col)
                else
                    pc = emit(OP_BIND, procs(pid)%xstore(i), vals(i)%slot, 0, 0, 0, at_line, at_col)
                end if
            case (1)
                ! A CHARACTER argument is always copied in, since it brings its length,
                ! a CLASS(*) one, since it brings its dynamic type, the handle
                ! of an ALLOCATABLE scalar of derived type, whose object the
                ! procedure frees, and that of a CLASS(t) dummy, whose object
                ! the procedure defines.
                if (procs(pid)%dintent(i) /= INTENT_OUT .or. vals(i)%ty == TY_STR .or. final_out(pid, i) .or. &
                    procs(pid)%dany(i) .or. (procs(pid)%dalloc(i) .and. procs(pid)%drank(i) == 0) .or. &
                    class_handle(i)) &
                    pc = emit(OP_MOVX, procs(pid)%xstore(i), target(i), bank_of(vals(i)%ty), 0, 0, at_line, at_col)
            case (2)
                if (procs(pid)%dintent(i) /= INTENT_OUT .or. vals(i)%ty == TY_STR .or. final_out(pid, i) .or. &
                    procs(pid)%dany(i) .or. (procs(pid)%dalloc(i) .and. procs(pid)%drank(i) == 0) .or. &
                    class_handle(i)) &
                    pc = emit(OP_ALOADX, procs(pid)%xstore(i), target(i), idx(i), 0, 0, at_line, at_col)
            case (3)
                pc = emit(OP_BIND, procs(pid)%xstore(i), target(i), 0, 0, 0, at_line, at_col)
            case (5)
                pc = emit(OP_AMOVE, procs(pid)%xstore(i), target(i), 0, 0, 0, at_line, at_col)
                ! (A POINTER actual stays associated with the same target during
                ! the call, for references to it by its own name, as a module's.)
                if (procs(pid)%dpointer(i)) pc = emit(OP_PASSOC, target(i), procs(pid)%xstore(i), 0, 0, 0, at_line, at_col)
            case (6)
                pc = emit(OP_BIND_AT, procs(pid)%xstore(i), target(i), idx(i), 0, 0, at_line, at_col)
            case (9)
                pc = emit(OP_MOVX, procs(pid)%xstore(i), target(i), bank_of(vals(i)%ty), 0, 0, at_line, at_col)
            case (11)
                pc = emit(OP_ALOADX, procs(pid)%xstore(i), target(i), idx(i), 0, 0, at_line, at_col)
            case (12)
                call pass_target(pid, i, vals(i)%slot, target(i), idx(i))
            case (13, 14)
                ! (A TARGET dummy points to the temporary.)
                if (procs(pid)%dtarget(i)) then
                    call pass_target(pid, i, 1, vals(i)%slot, BANK_CHAR)
                else
                    pc = emit(mov_op(TY_STR), procs(pid)%xstore(i), vals(i)%slot, 0, 0, 0, at_line, at_col)
                end if
            case default
                pc = emit(OP_BIND, procs(pid)%xstore(i), vals(i)%slot, 0, 0, 0, at_line, at_col)
            end select
            if (jp /= 0) then
                ! (Not allocated: absent.)
                jq = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
                call patch_target(jp, prog%nc + 1)
                call pass_absent(pid, i)
                call patch_target(jq, prog%nc + 1)
            end if
        end do
        call emit_call(s, pid, actual)
        call add_edge(cur_proc, pid)
        do i = 1, nd
            jp = 0
            if (cond(i) /= 0) jp = emit(OP_JMPF, 0, cond(i), 0, 0, 0, at_line, at_col)
            select case (how(i))
            case (-3)
                ! (Absent, the dummy's storage takes an undefined value.)
                if (procs(pid)%drank(i) == 0) &
                    pc = emit(OP_MOVX, target(i), procs(pid)%xstore(i), bank_of(vals(i)%ty), 0, 0, at_line, at_col)
            case (1)
                pc = emit(OP_MOVX, target(i), procs(pid)%xstore(i), bank_of(vals(i)%ty), 0, 0, at_line, at_col)
            case (2)
                pc = emit(OP_ASTOREX, 0, target(i), idx(i), procs(pid)%xstore(i), 0, at_line, at_col)
            case (13)
                src = procs(pid)%xstore(i)
                if (procs(pid)%dtarget(i)) src = vals(i)%slot
                pc = emit(OP_CSETSUB, target(i), src, sublo(i), subhi(i), 0, at_line, at_col)
            case (14)
                src = procs(pid)%xstore(i)
                if (procs(pid)%dtarget(i)) src = vals(i)%slot
                sv = temp(TY_STR)
                pc = emit(OP_ALOADX, sv%slot, target(i), idx(i), 0, 0, at_line, at_col)
                pc = emit(OP_CSETSUB, sv%slot, src, sublo(i), subhi(i), 0, at_line, at_col)
                pc = emit(OP_ASTORE, 0, target(i), idx(i), sv%slot, 0, at_line, at_col)
            case (3)
                pc = emit(OP_UNBIND, procs(pid)%xstore(i), target(i), 0, 0, 0, at_line, at_col)
            case (4)
                pc = emit(OP_UNBIND, procs(pid)%xstore(i), vals(i)%slot, 0, 0, 0, at_line, at_col)
                call emit_section(target(i), ss(i))
                pc = emit(OP_SEC_SETX, 0, vals(i)%slot, 0, 0, 0, at_line, at_col)
            case (5)
                pc = emit(OP_AMOVE, target(i), procs(pid)%xstore(i), 0, 0, 0, at_line, at_col)
            case (6)
                pc = emit(OP_UNBIND_AT, procs(pid)%xstore(i), target(i), 0, 0, 0, at_line, at_col)
            case (7)
                ! The scalar back from its temporary (element 0), with
                ! whether it is defined (an INTENT(OUT) dummy may not be).
                zero = constant_int(0_i8, TY_I8)
                pc = emit(OP_ALOADX, target(i), vals(i)%slot, zero%slot, 0, 0, at_line, at_col)
            case (8)
                ! The array element back from its temporary.
                zero = constant_int(0_i8, TY_I8)
                tv = temp(vals(i)%ty)
                pc = emit(OP_ALOADX, tv%slot, vals(i)%slot, zero%slot, 0, 0, at_line, at_col)
                pc = emit(OP_ASTOREX, 0, target(i), idx(i), tv%slot, 0, at_line, at_col)
            case (10)
                ! (--complex-as-real) The temporary back into the array.
                pc = emit(OP_UNBIND, procs(pid)%xstore(i), vals(i)%slot, 0, 0, 0, at_line, at_col)
                pc = emit(OP_ZASREAL, target(i), vals(i)%slot, 0, 0, idx(i), at_line, at_col)
            end select
            if (jp /= 0) call patch_target(jp, prog%nc + 1)
        end do
        call finish_copies(mark)
    contains

        !> Whether actual k is an element of an array, which an array dummy
        !> takes as the start of its storage.
        logical function element_actual(k) result(yes)
            integer, value :: k
            integer :: eid
            yes = .false.
            if (nodes(k)%kind /= N_CALL) return
            eid = lookup(nodes(k)%name)
            if (eid == 0) return
            yes = syms(eid)%rank > 0 .and. syms(eid)%proc <= 0 .and. nodes(k)%ival /= -1
        end function element_actual

        !> Whether actual j, naming the variable that actual i (which may
        !> change it) names, is harmless, for dummies without INTENT, as in
        !> FORTRAN 77 (with INTENT, the aliasing the standard forbids is an
        !> error): j is passed in only, so not copied back over it, or both
        !> are whole arrays, bound to the same storage as compiled code
        !> passes them. With INTENT too, j may be an element or section of
        !> it, given to an INTENT(IN) dummy: its value is taken at the call,
        !> and the standard forbids the call only if that part is changed
        !> through dummy i, which is known only at run time (a queue push,
        !> push(q, q(k))).
        logical function harmless_alias(j) result(ok)
            integer, value :: j
            ok = nodes(actual(j))%kind == N_CALL .and. procs(pid)%dintent(j) == INTENT_IN
            if (ok) return
            ! Whole arrays and array elements, each to an array dummy, in
            ! either order, with INTENT or without (Lawson and Hanson's CALL
            ! H12(..., A(I,1), ..., A, ...), CALL RFFTB1(N, R, WSAVE,
            ! WSAVE(N+1), ...)): each dummy is bound to the actual's storage,
            ! so the procedure sees what compiled code, passing addresses,
            ! gives it.
            ok = by_reference(i) .and. by_reference(j)
            if (ok) return
            ! A scalar for an INTENT(IN) dummy j, whose value is taken at the
            ! call, and for a dummy i without INTENT that the body does not
            ! assign itself, only passes on (MINPACK's CALL HYBRD(FCN, N, ...,
            ! FJAC, N, ...), N passed to FCN): the results differ from
            ! compiled code only if i is defined, which the standard forbids.
            ok = procs(pid)%dintent(j) == INTENT_IN .and. procs(pid)%dintent(i) == 0 .and. &
                 procs(pid)%drank(i) == 0 .and. procs(pid)%drank(j) == 0
            if (ok) ok = dummy_unchanged(pid, i, direct=.true.)
            if (ok) return
            if (procs(pid)%dintent(i) /= 0 .or. procs(pid)%dintent(j) /= 0) return
            ok = .not. definable_actual(actual(j)) .or. dummy_unchanged(pid, j)
            if (ok) return
            ! Scalars for two dummies without INTENT that the procedure does
            ! not change, only pass to its dummy procedures (MINPACK's CALL
            ! LMDER1(FCN, M, N, X, FVEC, FJAC, M, ...), M passed on to FCN):
            ! the results differ from compiled code only if one is defined,
            ! which the standard forbids.
            ok = procs(pid)%drank(i) == 0 .and. procs(pid)%drank(j) == 0
            if (ok) ok = dummy_unchanged(pid, i, seen_only=.true.) .and. dummy_unchanged(pid, j, seen_only=.true.)
            if (ok) return
            ok = nodes(actual(i))%kind == N_NAME .and. procs(pid)%drank(i) > 0 .and. &
                 nodes(actual(j))%kind == N_NAME .and. procs(pid)%drank(j) > 0
            if (ok) return
            ! A whole array to an array dummy and an element or section of it
            ! (as in LINPACK, CALL S(A, A(1,J))): the parts each defines and
            ! references may be apart, as the standard requires of them; the
            ! array dummy shares the actual's storage.
            ok = nodes(actual(i))%kind == N_NAME .and. procs(pid)%drank(i) > 0 .and. &
                 nodes(actual(j))%kind == N_CALL
        end function harmless_alias

        !> Whether actual k, for dummy k, is passed by its storage: a whole
        !> array (not a POINTER) or an array element, to an explicit-shape
        !> or assumed-size array dummy.
        logical function by_reference(k) result(yes)
            integer, value :: k
            integer :: aid
            yes = .false.
            if (procs(pid)%drank(k) == 0 .or. procs(pid)%dshape(k) == 0) return
            if (nodes(actual(k))%kind /= N_NAME .and. nodes(actual(k))%kind /= N_CALL) return
            aid = lookup(nodes(actual(k))%name)
            if (aid == 0) return
            if (syms(aid)%rank == 0 .or. syms(aid)%proc > 0 .or. syms(aid)%is_pointer) return
            if (nodes(actual(k))%kind == N_NAME) then
                yes = .true.
            else
                yes = rank_of(actual(k)) == 0
            end if
        end function by_reference

        !> Whether dummy j is the handle of a CLASS(t) dummy (not
        !> ALLOCATABLE or a POINTER), which refers to the actual's object.
        logical function class_handle(j) result(yes)
            integer, value :: j
            yes = procs(pid)%dcls(j) .and. procs(pid)%dptr_dt(j) > 0 .and. procs(pid)%drank(j) == 0 .and. &
                  .not. procs(pid)%dalloc(j) .and. .not. procs(pid)%dpointer(j)
        end function class_handle

        !> Whether actual argument k is a reference to a function whose
        !> result is a POINTER array.
        logical function pointer_result_ref(k) result(yes)
            integer, value :: k
            integer :: fid
            yes = .false.
            if (nodes(k)%kind /= N_CALL) return
            fid = lookup(nodes(k)%name)
            if (fid == 0) return
            if (syms(fid)%proc <= 0) return
            yes = procs(syms(fid)%proc)%rpointer
        end function pointer_result_ref

        subroutine not_variable()
            call error('argument "'//dname//'" of "'//sname//'" is INTENT('//intent_word(i)// &
                       '), so it must be a variable')
        end subroutine not_variable

        !> Whether node k is a substring of a variable: s(i:j) of a
        !> CHARACTER scalar, or a(k)(i:j) of an element of a CHARACTER array.
        logical function substring_node(k) result(yes)
            integer, value :: k
            integer :: sid
            yes = .false.
            if (nodes(k)%kind == N_CALL) then
                if (nkids(k) /= 1) return
                if (nodes(kid(k, 1))%kind /= N_RANGE) return
                sid = lookup(nodes(k)%name)
                if (sid == 0) return
                yes = syms(sid)%ty == TY_STR .and. syms(sid)%rank == 0 .and. syms(sid)%proc == 0 .and. &
                      .not. syms(sid)%is_pointer
            else if (nodes(k)%kind == N_SUBSTR) then
                if (nodes(nodes(k)%a)%kind /= N_CALL) return
                sid = lookup(nodes(nodes(k)%a)%name)
                if (sid == 0) return
                yes = syms(sid)%ty == TY_STR .and. syms(sid)%rank > 0 .and. syms(sid)%proc == 0 .and. &
                      .not. syms(sid)%is_pointer .and. rank_of(nodes(k)%a) == 0
            end if
        end function substring_node

        !> The variable reference of substring node k.
        integer function substring_base(k) result(b)
            integer, value :: k
            b = k
            if (nodes(k)%kind == N_SUBSTR) b = nodes(k)%a
        end function substring_base

        !> Whether actual k of dummy i is a substring the call may change (a
        !> scalar CHARACTER dummy that is INTENT(OUT) or INTENT(INOUT), or
        !> without INTENT and changed by the procedure): then id is its
        !> variable. A substring given to a dummy without INTENT that the
        !> procedure does not change, or of a variable it may not define,
        !> is passed as a value.
        logical function changed_substring(k, i, id) result(yes)
            integer, value :: k, i
            integer, intent(out) :: id
            yes = .false.
            id = 0
            if (procs(pid)%dty(i) /= TY_STR .or. procs(pid)%dintent(i) == INTENT_IN) return
            if (procs(pid)%drank(i) /= 0 .and. .not. procs(pid)%dtarget(i)) return
            if (procs(pid)%dalloc(i) .or. procs(pid)%dpointer(i) .or. procs(pid)%dassumed_rank(i)) return
            if (.not. substring_node(k)) return
            if (procs(pid)%dintent(i) == 0) then
                ! (A TARGET dummy may be changed through pointers to it.)
                if (dummy_unchanged(pid, i) .and. .not. procs(pid)%dtarget(i)) return
                id = lookup(nodes(substring_base(k))%name)
                if (syms(id)%is_param .or. syms(id)%intent_in) return
                if (syms(id)%is_global .and. in_pure()) return
            end if
            id = defined_variable(k)
            yes = .true.
        end function changed_substring

        !> The variable that actual argument k of INTENT(OUT) or INTENT(INOUT)
        !> dummy i names: an error if it is not one the call may define.
        integer function defined_variable(k) result(id)
            integer, value :: k
            if (substring_node(k)) then
                ! (A substring s(i:j) or a(k)(i:j): its variable.)
                id = lookup(nodes(substring_base(k))%name)
            else
                if (nodes(k)%kind /= N_NAME .and. nodes(k)%kind /= N_CALL) call not_variable()
                id = lookup(nodes(k)%name)
                if (nodes(k)%kind == N_NAME) id = variable(nodes(k)%name)
                if (id == 0) call not_variable()
                if (syms(id)%proc > 0) call not_variable()
                if (nodes(k)%kind == N_CALL .and. syms(id)%rank == 0) call not_variable()
            end if
            ! (A derived-type object is passed by its components: name the object.)
            if (syms(id)%is_param) call error('cannot pass PARAMETER "'//object_of(syms(id)%name)// &
                                              '" to argument "'//object_of(dname)//'", which is INTENT('// &
                                              intent_word(i)//')')
            if (syms(id)%intent_in) call error('cannot pass INTENT(IN) argument "'//handle_owner(syms(id)%name)// &
                                               '" to argument "'//dname//'", which is INTENT('//intent_word(i)//')')
            if (syms(id)%active_do) call error('cannot pass DO variable "'//syms(id)%name// &
                                               '" to INTENT('//intent_word(i)//') argument "'//dname// &
                                               '" inside its loop')
            call check_not_intent_in(id)
        end function defined_variable

        function intent_word(j) result(w)
            integer, value :: j
            character(:), allocatable :: w
            w = trim(merge('OUT  ', 'INOUT', procs(pid)%dintent(j) == INTENT_OUT))
        end function intent_word
    end subroutine gen_sub_call

    !> (--complex-as-real) The symbol of actual k when it is a whole COMPLEX
    !> array and dummy j of procedure pid a REAL array of its kind
    !> (explicit-shape or assumed-size), or the reverse; otherwise 0.
    module integer function complex_real_actual(k, pid, j) result(aid)
        integer, value :: k, pid, j
        integer :: dty, aty
        aid = 0
        if (.not. complex_as_real) return
        if (nodes(k)%kind /= N_NAME) return
        if (procs(pid)%drank(j) == 0 .or. procs(pid)%dshape(j) == 0) return
        if (procs(pid)%dalloc(j) .or. procs(pid)%dpointer(j) .or. procs(pid)%dproc(j) /= 0) return
        aid = lookup(nodes(k)%name)
        if (aid == 0) return
        if (syms(aid)%rank == 0 .or. syms(aid)%proc /= 0 .or. syms(aid)%arr == 0) then
            aid = 0
            return
        end if
        dty = procs(pid)%dty(j)
        aty = syms(aid)%ty
        if (.not. ((aty == TY_C4 .and. dty == TY_R4) .or. (aty == TY_C8 .and. dty == TY_R8) .or. &
                   (aty == TY_R4 .and. dty == TY_C4) .or. (aty == TY_R8 .and. dty == TY_C8))) aid = 0
    end function complex_real_actual

    !> The array temporary for actual k (symbol aid, from
    !> complex_real_actual) passed to dummy j of pid: aid's array converted
    !> to the dummy's type, recorded for the Fortran backend.
    module integer function complex_real_temp(k, aid, pid, j, back) result(t)
        integer, value :: k, aid, pid, j
        logical, intent(in) :: back
        integer :: pc
        t = new_temp_array(1, procs(pid)%dty(j))
        call locate(k)
        pc = emit(OP_ZASREAL, t, syms(aid)%arr, 0, 0, merge(1, 3, is_complex(syms(aid)%ty)), at_line, at_col)
        call add_zarg(nodes(k)%line, nodes(k)%col, nodes(k)%name, merge(1, 2, is_complex(syms(aid)%ty)), back)
    end function complex_real_temp

    !> The symbol of actual argument k when it is a plain scalar variable of
    !> type ty (not a pointer, an OPTIONAL dummy, a coarray, ...) whose slot
    !> can be copied to an INTENT(IN) dummy with whether it is defined;
    !> otherwise 0.
    module integer function plain_scalar_actual(k, ty) result(id)
        integer, value :: k, ty
        id = 0
        if (nodes(k)%kind /= N_NAME) return
        id = lookup(nodes(k)%name)
        if (id == 0) return
        if (syms(id)%slot <= 0 .or. syms(id)%rank /= 0 .or. syms(id)%ty /= ty .or. syms(id)%is_param .or. &
            syms(id)%proc /= 0 .or. syms(id)%pres /= 0 .or. syms(id)%is_pointer .or. syms(id)%ptr_scalar .or. &
            syms(id)%alloc_scalar .or. syms(id)%cdeferred .or. syms(id)%dt /= 0 .or. syms(id)%coshape /= 0 .or. &
            syms(id)%is_class .or. syms(id)%is_any .or. syms(id)%ieee /= 0 .or. syms(id)%enum /= 0 .or. &
            syms(id)%is_type .or. syms(id)%iface .or. syms(id)%gen /= 0) id = 0
    end function plain_scalar_actual

    !> Variable id may be changed here: not an INTENT(IN) argument, not a
    !> module variable in a pure procedure, not a PROTECTED one outside its module.
    !> The object of heap reference t ($heap#dt%leaf(handle)) may be changed
    !> here: checked through the CLASS variable holding the handle, not
    !> through a pointer, whose target is another object.
    module subroutine check_heap_target(t)
        integer, value :: t
        integer :: h, id
        character(:), allocatable :: nm
        if (nodes(t)%kind /= N_CALL .or. nkids(t) < 1) return
        if (index(nodes(t)%name, '$heap#') /= 1) return
        h = kid(t, 1)
        if (nodes(h)%kind /= N_NAME .and. nodes(h)%kind /= N_CALL) return
        nm = nodes(h)%name
        if (len(nm) > 2) then
            if (nm(len(nm) - 1:) == '$h') nm = nm(:len(nm) - 2)
        end if
        id = lookup(nm)
        if (id == 0) return
        if (.not. syms(id)%is_class .or. syms(id)%is_pointer) return
        call locate(h)
        call check_not_intent_in(id)
    end subroutine check_heap_target

    module subroutine check_not_intent_in(id, association)
        integer, value :: id
        logical, intent(in), optional :: association
        ! (INTENT(IN) of a POINTER keeps its association, not the values of
        ! its target: those an assignment may change.)
        if (syms(id)%intent_in .and. syms(id)%is_pointer .and. present(association)) then
            call error('cannot change the association of INTENT(IN) pointer "'//syms(id)%name//'"')
        else if (syms(id)%intent_in .and. .not. syms(id)%is_pointer) then
            call error('cannot assign to INTENT(IN) argument "'//syms(id)%name//'"')
        end if
        if (syms(id)%assoc_value) call error('cannot change associate name "'//syms(id)%name// &
                                             '": its selector is an expression or cannot be changed')
        if (syms(id)%is_protected) &
            call error('"'//syms(id)%name//'" is PROTECTED, so only its module can change it')
        ! (Not the hidden heap of CLASS objects and pointer targets, nor its
        ! column of dynamic types, $tid#: an object there is checked through
        ! the variable holding its handle. No hidden name is a user's.)
        if (syms(id)%is_global .and. in_pure() .and. syms(id)%name(1:1) /= '$') &
            call error(unit_name()//' cannot change the module variable "'//syms(id)%name//'"')
        if (in_pure() .and. cur_proc > 0) then
            if (procs(cur_proc)%host >= 0 .and. syms(id)%scope /= procs(cur_proc)%body_scope .and. &
                .not. syms(id)%is_global) &
                call error(unit_name()//' cannot change "'//syms(id)%name//'", a variable of its host')
        end if
    end subroutine check_not_intent_in

    !> MOVE_ALLOC(FROM, TO): TO takes over the allocation of FROM, which becomes
    !> unallocated.
    module subroutine gen_move_alloc(s)
        integer, value :: s
        integer :: actual(4), ids(2), j, pc, sid
        character(len=6) :: dn(4)
        type(val_t) :: z
        dn = ['from  ', 'to    ', 'stat  ', 'errmsg']
        call match_args(s, dn, actual)
        do j = 1, 2
            if (actual(j) == 0) call error_at(s, 'MOVE_ALLOC requires the '//upper(trim(dn(j)))//' argument')
            ids(j) = alloc_handle_of(actual(j))
        end do
        if (rank_of(actual(1)) > 0 .and. is_struct(actual(1), j)) then
            call move_structs()
        else if (is_any_node(actual(1)) .or. is_any_node(actual(2))) then
            call move_any()
        else if (ids(1) /= 0 .or. ids(2) /= 0) then
            call move_handles()
        else
            call move_arrays()
        end if
        ! STAT= and ERRMSG= (F2018): MOVE_ALLOC cannot fail here, so STAT is 0
        ! and ERRMSG is unchanged.
        if (actual(4) /= 0) then
            if (arg_type(actual(4)) /= TY_STR) call error_at(actual(4), 'ERRMSG= needs a CHARACTER variable')
        end if
        if (actual(3) /= 0) then
            call locate(actual(3))
            if (nodes(actual(3))%kind /= N_NAME) call error('STAT= needs an INTEGER variable')
            sid = variable(nodes(actual(3))%name)
            if (syms(sid)%rank > 0 .or. .not. is_int(syms(sid)%ty) .or. syms(sid)%is_param) &
                call error('STAT= needs an INTEGER variable')
            call check_not_intent_in(sid, association=.true.)
            z = constant_int(0_i8, syms(sid)%ty)
            pc = emit(OP_MOVI, syms(sid)%slot, z%slot, 0, 0, 0, at_line, at_col)
        end if
    contains
        !> ALLOCATABLE scalars of derived type (handles): TO, if allocated,
        !> is finalized and freed; it takes FROM's object, and FROM becomes
        !> unallocated. A polymorphic FROM needs a polymorphic TO (F2018
        !> 16.9.137).
        subroutine move_handles()
            integer :: hf, ht, zn, dtf, dtt
            do j = 1, 2
                call locate(actual(j))
                if (ids(j) == 0) call error('the '//upper(trim(dn(j)))//' argument of MOVE_ALLOC must be '// &
                                            'an ALLOCATABLE scalar of derived type, as the '// &
                                            upper(trim(dn(3 - j)))//' argument is')
                call check_not_intent_in(ids(j), association=.true.)
            end do
            dtf = syms(ids(1))%ptr_dt
            dtt = syms(ids(2))%ptr_dt
            call locate(s)
            if (syms(ids(1))%is_class .and. .not. syms(ids(2))%is_class) &
                call error('the TO argument of MOVE_ALLOC must be polymorphic (CLASS), since FROM is')
            if (syms(ids(2))%is_class) then
                if (.not. extends_type(dtf, dtt)) &
                    call error('the FROM argument of MOVE_ALLOC must be of '//dt_name(dtt)// &
                               ' or an extension of it, not '//dt_name(dtf))
            else if (dtf /= dtt) then
                call error_at(s, 'the arguments of MOVE_ALLOC must have the same type, kind and rank')
            end if
            hf = name_node_of(lookup(syms(ids(1))%name//'$h'))
            ht = name_node_of(lookup(syms(ids(2))%name//'$h'))
            if (needs_final(dtt, syms(ids(2))%is_class)) call finalize_handle(ht, dtt, syms(ids(2))%is_class)
            z = gen_expr(ht)
            pc = emit(OP_HFREE, 0, dtypes(dtt)%root, z%slot, 0, 0, at_line, at_col)
            call emit_assignment(ht, hf)
            zn = new_node(N_INT, at_line, at_col)
            nodes(zn)%name = '0'
            call emit_assignment(hf, zn)
        end subroutine move_handles

        !> TO is a CLASS(*) scalar (F2018 16.9.137): its object is freed,
        !> and it takes FROM's value: the object itself of a CLASS(*) FROM,
        !> or a copy of an ALLOCATABLE scalar of intrinsic type, which then
        !> becomes unallocated (FROM unallocated: TO unallocated).
        subroutine move_any()
            integer :: zn, q, jf, id
            type(val_t) :: old, c
            integer :: hid, row, w
            call locate(actual(2))
            if (.not. is_any_node(actual(2))) &
                call error('the TO argument of MOVE_ALLOC must be CLASS(*), since FROM is')
            if (nodes(actual(2))%kind == N_NAME) then
                id = lookup(nodes(actual(2))%name)
                if (.not. syms(id)%is_alloc .and. index(syms(id)%name, '%') == 0) &
                    call error('the TO argument of MOVE_ALLOC must be ALLOCATABLE')
                call check_not_intent_in(id, association=.true.)
            end if
            zn = new_node(N_INT, at_line, at_col)
            nodes(zn)%name = '0'
            old = gen_expr(actual(2))
            call locate(actual(2))
            pc = emit(OP_ANY_FREE, 0, old%slot, 0, 0, 0, at_line, at_col)
            call raw_store(actual(2), zn)
            if (is_any_node(actual(1))) then
                if (nodes(actual(1))%kind == N_NAME) call check_not_intent_in(lookup(nodes(actual(1))%name))
                call raw_store(actual(2), actual(1))
                call raw_store(actual(1), zn)
                return
            end if
            id = 0
            if (nodes(actual(1))%kind == N_NAME) id = lookup(nodes(actual(1))%name)
            call locate(actual(1))
            if (id == 0) call error('the FROM argument of MOVE_ALLOC must be ALLOCATABLE')
            if (.not. (syms(id)%alloc_scalar .or. (syms(id)%cdeferred .and. syms(id)%rank == 0)) .or. &
                syms(id)%ty == TY_DT .or. syms(id)%ptr_dt /= 0) &
                call error('MOVE_ALLOC to a CLASS(*) scalar from this is not supported yet; give an ALLOCATABLE '// &
                           'scalar of intrinsic type or CLASS(*)')
            call check_not_intent_in(id, association=.true.)
            ! (Only if FROM is allocated.)
            q = new_node(N_CALL, at_line, at_col)
            nodes(q)%name = 'allocated'
            call add_kid(q, actual(1))
            c = gen_expr(q)
            jf = emit(OP_JMPF, 0, c%slot, 0, 0, 0, at_line, at_col)
            hid = any_value(deref(actual(1)), row, w)
            call raw_store(actual(2), name_node_of(hid))
            q = new_node(N_DEALLOCATE, at_line, at_col)
            call add_kid(q, actual(1))
            call gen_allocate(q)
            call patch_target(jf, prog%nc + 1)
        end subroutine move_any

        !> ALLOCATABLE arrays of derived type: leaf by leaf, each leaf's
        !> storage moved (TO's ALLOCATABLE components released first).
        subroutine move_structs()
            type(sref_t) :: sf, st
            integer :: dtf, dtt, m, fn, tn, fid, tid
            type(leaf_t) :: lf
            call locate(actual(2))
            call check_tree_whole(actual(2))
            if (.not. is_struct(actual(2), dtt)) &
                call error('the arguments of MOVE_ALLOC must have the same type, kind and rank')
            dtf = 0
            if (is_struct(actual(1), dtf)) continue
            if (dtf /= dtt .or. rank_of(actual(1)) /= rank_of(actual(2))) &
                call error_at(s, 'the arguments of MOVE_ALLOC must have the same type, kind and rank')
            call struct_ref(actual(1), sf)
            call struct_ref(actual(2), st)
            do m = 1, dtypes(dtt)%nleaf
                lf = dtypes(dtt)%leaves(m)
                fn = leaf_node(sf, m)
                tn = leaf_node(st, m)
                call locate(actual(2))
                if (nodes(fn)%kind /= N_NAME .or. nodes(tn)%kind /= N_NAME) &
                    call error('MOVE_ALLOC needs whole ALLOCATABLE arrays')
                fid = lookup(nodes(fn)%name)
                tid = lookup(nodes(tn)%name)
                if (fid == 0 .or. tid == 0) call error('MOVE_ALLOC needs whole ALLOCATABLE arrays')
                if (syms(fid)%arr <= 0 .or. syms(tid)%arr <= 0 .or. .not. syms(tid)%is_alloc) &
                    call error('MOVE_ALLOC of arrays of '//dt_name(dtt)//' is not supported yet')
                if (lf%owned .and. .not. lf%is_any) &
                    call error('MOVE_ALLOC of arrays of a type with ALLOCATABLE scalar components of derived '// &
                               'type is not supported yet')
                if (m == 1) then
                    call check_not_intent_in(fid, association=.true.)
                    call check_not_intent_in(tid, association=.true.)
                end if
                call locate(s)
                if (lf%owned .and. lf%is_any) then
                    ! (TO's CLASS(*) values freed.)
                    pc = emit(OP_BOX_COPY, 0, syms(tid)%arr, 0, 0, 3, at_line, at_col)
                else if (syms(tid)%ragged) then
                    ! (TO's boxes released.)
                    pc = emit(OP_BOX_CLEAR, 0, syms(tid)%arr, 0, 0, 0, at_line, at_col)
                end if
                pc = emit(OP_AMOVE, syms(tid)%arr, syms(fid)%arr, 1, 0, 0, at_line, at_col)
            end do
        end subroutine move_structs

        subroutine move_arrays()
            do j = 1, 2
                call locate(actual(j))
                ids(j) = 0
                if (nodes(actual(j))%kind == N_NAME) ids(j) = lookup(nodes(actual(j))%name)
                if (ids(j) == 0) call error('the '//upper(trim(dn(j)))//' argument of MOVE_ALLOC must be '// &
                                            'ALLOCATABLE')
                if (.not. syms(ids(j))%is_alloc .or. syms(ids(j))%rank == 0) &
                    call error('the '//upper(trim(dn(j)))//' argument of MOVE_ALLOC must be ALLOCATABLE')
                call check_not_intent_in(ids(j), association=.true.)
            end do
            if (syms(ids(1))%ty /= syms(ids(2))%ty .or. syms(ids(1))%rank /= syms(ids(2))%rank .or. &
                (syms(ids(1))%alloc_scalar .neqv. syms(ids(2))%alloc_scalar)) &
                call error_at(s, 'the arguments of MOVE_ALLOC must have the same type, kind and rank')
            call locate(s)
            pc = emit(OP_AMOVE, syms(ids(2))%arr, syms(ids(1))%arr, 1, 0, 0, at_line, at_col)
        end subroutine move_arrays
    end subroutine gen_move_alloc

    !> If k designates an ALLOCATABLE scalar variable of derived type (a
    !> handle into its type's heap, maybe already made its heap object), its
    !> symbol; else 0.
    module integer function alloc_handle_of(k) result(id)
        integer, value :: k
        integer :: h
        character(:), allocatable :: nm
        id = 0
        h = k
        if (nodes(k)%kind == N_CALL .and. (nodes(k)%ival == -2 .or. nodes(k)%ival == -3)) h = kid(k, 1)
        if (nodes(h)%kind /= N_NAME) return
        nm = nodes(h)%name
        if (len(nm) > 2) then
            if (nm(len(nm) - 1:) == '$h') nm = nm(:len(nm) - 2)
        end if
        id = lookup(nm)
        if (id == 0) return
        if (syms(id)%ty /= TY_DT .or. syms(id)%ptr_dt == 0 .or. syms(id)%rank /= 0 .or. .not. syms(id)%is_alloc) id = 0
    end function alloc_handle_of

    !> CALL of an intrinsic subroutine. Arguments are matched to dummy names by
    !> position or keyword; each present argument is a variable the call sets.
    module recursive subroutine gen_call_stmt(s)
        integer, value :: s
        character(:), allocatable :: name
        integer :: i, j, n, arg, pos, pc, e, asg
        integer :: actual(5)
        character(len=10) :: dummies(5)
        integer :: ndummy, nrequired
        type(val_t) :: v, v2, b, p, r
        character(len=16) :: os_name
        name = nodes(s)%name
        if (is_ieee_call(name)) then
            call locate(s)
            if (any(name == ['$ieee_get_rounding_mode ', '$ieee_set_rounding_mode ', '$ieee_get_underflow_mode', &
                             '$ieee_set_underflow_mode', '$ieee_get_flag          ', '$ieee_set_flag          ', &
                             '$ieee_get_halting_mode  ', '$ieee_set_halting_mode  ', '$ieee_get_status        ', &
                             '$ieee_set_status        ', '$ieee_get_modes         ', '$ieee_set_modes         '])) &
                call error(upper(name(2:))//' is not supported yet')
            call error(upper(name(2:))//' is a function, not a subroutine')
        end if
        if (name == 'move_alloc') then
            call gen_move_alloc(s)
            return
        end if
        if (name == '$c_f_pointer' .or. name == '$c_f_procpointer') then
            call gen_c_pointer_sub(s)
            return
        end if
        if (any(name == ['$c_loc       ', '$c_associated', '$c_funloc    ', '$c_sizeof    '])) &
            call error(upper(name(2:))//' is a function, not a subroutine')
        if (name == 'tokenize') then
            call gen_tokenize(s)
            return
        end if
        select case (name)
        case ('co_sum', 'co_min', 'co_max', 'co_broadcast', 'co_reduce')
            call gen_collective()
            return
        case ('event_query')
            call gen_event_query()
            return
        end select
        select case (name)
        case ('split')
            dummies(1:4) = [character(10) :: 'string', 'set', 'pos', 'back']
            ndummy = 4; nrequired = 3
        case ('random_number')
            dummies(1) = 'harvest'; ndummy = 1; nrequired = 1
        case ('cpu_time')
            dummies(1) = 'time'; ndummy = 1; nrequired = 1
        case ('random_seed')
            dummies(1) = 'size'; dummies(2) = 'put'; dummies(3) = 'get'
            ndummy = 3; nrequired = 0
        case ('system_clock')
            dummies(1) = 'count'; dummies(2) = 'count_rate'; dummies(3) = 'count_max'
            ndummy = 3; nrequired = 0
        case ('date_and_time')
            dummies(1:4) = [character(10) :: 'date', 'time', 'zone', 'values']
            ndummy = 4; nrequired = 0
        case ('mvbits')
            dummies = [character(10) :: 'from', 'frompos', 'len', 'to', 'topos']
            ndummy = 5; nrequired = 5
        case ('getcwd')
            dummies(1:2) = [character(10) :: 'c', 'status']
            ndummy = 2; nrequired = 1
        case ('get_command_argument')
            dummies(1:4) = [character(10) :: 'number', 'value', 'length', 'status']
            ndummy = 4; nrequired = 1
        case ('get_command')
            dummies(1:3) = [character(10) :: 'command', 'length', 'status']
            ndummy = 3; nrequired = 0
        case ('get_environment_variable')
            dummies = [character(10) :: 'name', 'value', 'length', 'status', 'trim_name']
            ndummy = 5; nrequired = 1
        case ('execute_command_line')
            dummies = [character(10) :: 'command', 'wait', 'exitstat', 'cmdstat', 'cmdmsg']
            ndummy = 5; nrequired = 1
        case ('system')
            ! (gfortran's extension SYSTEM(COMMAND [, STATUS]).)
            dummies(1:2) = [character(10) :: 'command', 'status']
            ndummy = 2; nrequired = 1
            call std_extension('the subroutine SYSTEM', at_line, at_col)
        case ('backtrace')
            ! (gfortran's extension BACKTRACE: the active calls, on standard
            ! error.)
            ndummy = 0; nrequired = 0
            call std_extension('the subroutine BACKTRACE', at_line, at_col)
        case ('srand')
            ! (gfortran's extension SRAND(SEED): seeds RAND and IRAND.)
            dummies(1) = 'seed'; ndummy = 1; nrequired = 1
        case ('etime', 'dtime')
            ! (gfortran's time extensions, here and below: see gen_call.)
            dummies(1:2) = [character(10) :: 'values', 'time']; ndummy = 2; nrequired = 2
        case ('second')
            dummies(1) = 'time'; ndummy = 1; nrequired = 1
        case ('ctime')
            dummies(1:2) = [character(10) :: 'time', 'result']; ndummy = 2; nrequired = 2
        case ('fdate')
            dummies(1) = 'date'; ndummy = 1; nrequired = 1
        case ('itime', 'idate')
            dummies(1) = 'values'; ndummy = 1; nrequired = 1
        case ('ltime', 'gmtime')
            dummies(1:2) = [character(10) :: 'time', 'values']; ndummy = 2; nrequired = 2
        case ('sleep')
            dummies(1) = 'seconds'; ndummy = 1; nrequired = 1
        case ('abort')
            ndummy = 0; nrequired = 0
        case default
            if (index(STANDARD_SUBROUTINES, ' '//name//' ') > 0) &
                call error('the intrinsic subroutine "'//name//'" is not supported yet')
            if (len(gnu_replacement(name)) > 0) &
                call error('the GNU extension "'//name//'" is not supported; the standard has '//gnu_replacement(name))
            if (allow_undefined) then
                ! (An external procedure supplied by the program using the code.)
                pc = emit(OP_FAIL_MSG, 0, new_slot(BANK_CHAR, '', .true., sval='the subroutine "'//name// &
                          '" is defined in no source file'), 0, 0, 0, at_line, at_col)
                return
            end if
            call error('unknown subroutine "'//name//'"; a subroutine from a module needs a USE statement')
        end select

        actual = 0
        n = nkids(s)
        if (n > ndummy) call error('too many arguments to '//name)
        pos = 0
        do i = 1, n
            arg = kid(s, i)
            if (nodes(arg)%kind == N_KWARG) then
                j = findloc(dummies(1:ndummy), nodes(arg)%name, dim=1)
                if (j == 0) call error_at(arg, name//' has no argument named "'//nodes(arg)%name//'"')
                pos = -1
                if (actual(j) /= 0) call error_at(arg, 'argument '//upper(trim(dummies(j)))//' is given twice')
                actual(j) = nodes(arg)%a
            else
                if (pos < 0) call error_at(arg, 'a positional argument cannot follow a keyword argument')
                pos = pos + 1
                j = pos
                actual(j) = arg
            end if
        end do
        do i = 1, nrequired
            if (actual(i) == 0) call error(name//' requires the '//upper(trim(dummies(i)))//' argument')
        end do

        select case (name)
        case ('random_number')
            call set_by_call(actual(1), S_RANDOM_NUMBER, .true.)
        case ('cpu_time')
            call set_by_call(actual(1), S_CPU_TIME, .true.)
        case ('random_seed')
            if (count(actual(1:3) /= 0) > 1) call error('RANDOM_SEED takes at most one argument')
            if (actual(1) /= 0) then
                call set_by_call(actual(1), S_SEED_SIZE, .false.)
            else if (actual(2) /= 0) then
                v = gen_array(actual(2), TY_NONE)
                call locate(actual(2))
                if (rank_of(actual(2)) /= 1 .or. v%ty /= TY_I4) &
                    call error('the PUT argument of RANDOM_SEED must be a default INTEGER array of rank 1')
                pc = emit(OP_CALL_INTRINSIC, v%slot, 0, 0, S_SEED_PUT, 4, at_line, at_col)
            else if (actual(3) /= 0) then
                j = whole_int_array(actual(3), 'the GET argument of RANDOM_SEED')
                pc = emit(OP_CALL_INTRINSIC, j, 0, 0, S_SEED_GET, 4, at_line, at_col)
            else
                pc = emit(OP_CALL_INTRINSIC, 0, 0, 0, S_RANDOM_SEED, 0, at_line, at_col)
            end if
        case ('date_and_time')
            pc = emit(OP_CALL_INTRINSIC, 0, 0, 0, S_DT_NOW, 0, at_line, at_col)
            do i = 1, 3
                if (actual(i) == 0) cycle
                v = temp(TY_STR)
                pc = emit(OP_CALL_INTRINSIC, v%slot, 0, 0, S_DT_DATE + i - 1, 0, at_line, at_col)
                call locate(actual(i))
                call store_char(actual(i), v)
            end do
            if (actual(4) /= 0) then
                j = whole_int_array(actual(4), 'the VALUES argument of DATE_AND_TIME', .true.)
                pc = emit(OP_CALL_INTRINSIC, j, 0, 0, S_DT_VALUES, 0, at_line, at_col)
            end if
        case ('getcwd')
            ! The length of the variable, which the name must fit.
            e = new_node(N_CALL, nodes(s)%line, nodes(s)%col)
            nodes(e)%name = 'len'
            call add_kid(e, actual(1))
            v = gen_expr(e)
            call give(actual(1), TY_STR, S_GETCWD, v%slot)
            call give(actual(2), TY_I8, S_GETCWD_STATUS, v%slot)
        case ('get_command_argument')
            v = gen_expr(actual(1))
            call locate(actual(1))
            if (.not. is_int(v%ty)) call error('the NUMBER argument of GET_COMMAND_ARGUMENT must be INTEGER')
            call give(actual(2), TY_STR, S_ARG_VALUE, v%slot)
            call give(actual(3), TY_I8, S_ARG_LENGTH, v%slot)
            call give(actual(4), TY_I8, S_ARG_STATUS, v%slot)
        case ('get_command')
            call give(actual(1), TY_STR, S_CMD_VALUE, 0)
            call give(actual(2), TY_I8, S_CMD_LENGTH, 0)
            call give(actual(3), TY_I8, S_CMD_STATUS, 0)
        case ('get_environment_variable')
            v = gen_expr(actual(1))
            call locate(actual(1))
            if (v%ty /= TY_STR) call error('the NAME argument of GET_ENVIRONMENT_VARIABLE must be CHARACTER')
            call give(actual(2), TY_STR, S_ENV_VALUE, v%slot)
            call give(actual(3), TY_I8, S_ENV_LENGTH, v%slot)
            call give(actual(4), TY_I8, S_ENV_STATUS, v%slot)
        case ('execute_command_line')
            ! (WAIT= is accepted; the command always runs to its end.)
            v = gen_expr(actual(1))
            call locate(actual(1))
            if (v%ty /= TY_STR) call error('the COMMAND argument of EXECUTE_COMMAND_LINE must be CHARACTER')
            if (actual(2) /= 0) v2 = gen_expr(actual(2))
            call locate(s)
            pc = emit(OP_CALL_INTRINSIC, 0, v%slot, 0, S_EXEC_RUN, merge(1, 0, actual(4) /= 0), at_line, at_col)
            call give(actual(3), TY_I8, S_EXEC_EXIT, 0)
            call give(actual(4), TY_I8, S_EXEC_CMDSTAT, 0)
            call give(actual(5), TY_STR, S_EXEC_MSG, 0)
        case ('system')
            ! As EXECUTE_COMMAND_LINE, STATUS its exit status (as gfortran
            ! gives it: outside Windows, the C library's wait status, the exit
            ! status times 256).
            v = gen_expr(actual(1))
            call locate(actual(1))
            if (v%ty /= TY_STR) call error('the COMMAND argument of SYSTEM must be CHARACTER')
            call locate(s)
            pc = emit(OP_CALL_INTRINSIC, 0, v%slot, 0, S_EXEC_RUN, 1, at_line, at_col)
            call get_environment_variable('OS', os_name)
            call give(actual(2), TY_I8, merge(S_EXEC_EXIT, S_EXEC_WAIT, os_name(1:7) == 'Windows'), 0)
        case ('backtrace')
            call locate(s)
            pc = emit(OP_CALL_INTRINSIC, 0, 0, 0, S_BACKTRACE, 0, at_line, at_col)
        case ('etime', 'dtime', 'second', 'ctime', 'fdate')
            ! The subroutine forms: the last argument = the function of the
            ! others.
            e = new_node(N_CALL, nodes(s)%line, nodes(s)%col)
            nodes(e)%name = name
            do i = 1, ndummy - 1
                call add_kid(e, actual(i))
            end do
            asg = new_node(N_ASSIGN, nodes(s)%line, nodes(s)%col)
            nodes(asg)%a = actual(ndummy)
            nodes(asg)%b = e
            call gen_assign(asg)
        case ('itime', 'idate')
            call locate(s)
            pc = emit(OP_CALL_INTRINSIC, 0, 0, merge(6, 7, name == 'itime'), S_GNU_CLOCK, 0, at_line, at_col)
            call gnu_parts(actual(1), 3, TY_I4)
        case ('ltime', 'gmtime')
            v = gen_expr(actual(1))
            call locate(actual(1))
            if (.not. is_int(v%ty) .or. rank_of(actual(1)) > 0) &
                call error('the TIME argument of '//upper(name)//' must be an INTEGER scalar')
            call locate(s)
            pc = emit(OP_CALL_INTRINSIC, 0, v%slot, merge(4, 5, name == 'ltime'), S_GNU_CLOCK, 0, at_line, at_col)
            call gnu_parts(actual(2), 9, TY_I4)
        case ('sleep')
            v = gen_expr(actual(1))
            call locate(actual(1))
            if (.not. is_int(v%ty) .or. rank_of(actual(1)) > 0) &
                call error('the SECONDS argument of SLEEP must be an INTEGER scalar')
            call locate(s)
            pc = emit(OP_CALL_INTRINSIC, 0, v%slot, 0, S_GNU_SLEEP, 0, at_line, at_col)
        case ('abort')
            call locate(s)
            pc = emit(OP_CALL_INTRINSIC, 0, 0, 0, S_GNU_ABORT, 0, at_line, at_col)
        case ('srand')
            v = gen_expr(actual(1))
            call locate(actual(1))
            if (.not. is_int(v%ty) .or. rank_of(actual(1)) > 0) &
                call error('the SEED argument of SRAND must be an INTEGER scalar')
            call locate(s)
            pc = emit(OP_CALL_INTRINSIC, 0, v%slot, 0, S_SRAND, 0, at_line, at_col)
        case ('mvbits')
            ! to = $mvbits(from, frompos, len, to, topos), an elemental function
            ! of the five arguments, assigned like any other value.
            e = new_node(N_CALL, nodes(s)%line, nodes(s)%col)
            nodes(e)%name = '$mvbits'
            do i = 1, 5
                call add_kid(e, actual(i))
            end do
            asg = new_node(N_ASSIGN, nodes(s)%line, nodes(s)%col)
            nodes(asg)%a = actual(4)
            nodes(asg)%b = e
            call gen_assign(asg)
        case ('split')
            ! POS: the position of the next (or with BACK, previous) delimiter.
            v = gen_expr(actual(1))
            call locate(actual(1))
            if (v%ty /= TY_STR .or. rank_of(actual(1)) > 0) &
                call error('the STRING argument of SPLIT must be a CHARACTER scalar')
            v2 = gen_expr(actual(2))
            call locate(actual(2))
            if (v2%ty /= TY_STR .or. rank_of(actual(2)) > 0) &
                call error('the SET argument of SPLIT must be a CHARACTER scalar')
            j = 0
            if (actual(4) /= 0) then
                b = gen_expr(actual(4))
                call locate(actual(4))
                if (.not. is_logical(b%ty) .or. rank_of(actual(4)) > 0) &
                    call error('the BACK argument of SPLIT must be a LOGICAL scalar')
                j = b%slot
            end if
            p = gen_expr(actual(3))
            call locate(actual(3))
            if (.not. is_int(p%ty) .or. rank_of(actual(3)) > 0) &
                call error('the POS argument of SPLIT must be an INTEGER scalar')
            r = temp(p%ty)
            pc = emit(mov_op(p%ty), r%slot, p%slot, 0, 0, 0, at_line, at_col)
            pc = emit(OP_CFUNC, r%slot, v%slot, v2%slot, CF_SPLIT, j, at_line, at_col)
            nhidden = nhidden + 1
            e = add_symbol('$g'//int_str(int(nhidden, kind=i8)), p%ty, r%slot, .false.)
            asg = new_node(N_NAME, nodes(s)%line, nodes(s)%col)
            nodes(asg)%name = syms(e)%name
            call emit_assignment(actual(3), asg)
        case ('system_clock')
            if (actual(1) /= 0) call set_by_call(actual(1), S_CLOCK_COUNT, .false.)
            if (actual(2) /= 0) call set_by_call(actual(2), S_CLOCK_RATE, .false.)
            if (actual(3) /= 0) call set_by_call(actual(3), S_CLOCK_MAX, .false.)
        end select
    contains
        !> A collective subroutine on one image: A keeps its value (and the
        !> image of CO_BROADCAST must be 1); STAT= becomes 0.
        subroutine gen_collective()
            integer :: q, npos, a, st, img, z, stat_pos
            stat_pos = merge(4, 3, name == 'co_reduce')
            a = 0
            st = 0
            img = 0
            npos = 0
            do q = 1, nkids(s)
                arg = kid(s, q)
                if (nodes(arg)%kind == N_KWARG) then
                    select case (nodes(arg)%name)
                    case ('a'); a = nodes(arg)%a
                    case ('stat'); st = nodes(arg)%a
                    case ('source_image'); img = nodes(arg)%a
                    case ('result_image', 'errmsg', 'operation')
                    case default
                        call error_at(arg, upper(name)//' has no argument named "'//nodes(arg)%name//'"')
                    end select
                else
                    npos = npos + 1
                    if (npos == 1) a = arg
                    if (npos == 2 .and. name == 'co_broadcast') img = arg
                    if (npos == stat_pos) st = arg
                end if
            end do
            call locate(s)
            if (a == 0) call error(upper(name)//' requires the A argument')
            if (nodes(a)%kind /= N_NAME .and. nodes(a)%kind /= N_CALL .and. nodes(a)%kind /= N_COMPONENT) &
                call error_at(a, 'the A argument of '//upper(name)//' must be a variable')
            if (name == 'co_broadcast') then
                if (img == 0) call error('CO_BROADCAST requires SOURCE_IMAGE')
                if (is_const_scalar(img)) then
                    if (const_int(img) /= 1) call error_at(img, 'image '//int_str(const_int(img))// &
                                                           ' does not exist: sfort runs one image')
                end if
            end if
            if (st /= 0) then
                z = new_node(N_INT, nodes(s)%line, nodes(s)%col)
                nodes(z)%name = '0'
                call emit_assignment(st, z)
            end if
        end subroutine gen_collective

        !> EVENT_QUERY(EVENT, COUNT [, STAT]): COUNT becomes the event's count.
        subroutine gen_event_query()
            integer :: q, npos, ev, cnt, st, c, z, edt
            ev = 0
            cnt = 0
            st = 0
            npos = 0
            do q = 1, nkids(s)
                arg = kid(s, q)
                if (nodes(arg)%kind == N_KWARG) then
                    select case (nodes(arg)%name)
                    case ('event'); ev = nodes(arg)%a
                    case ('count'); cnt = nodes(arg)%a
                    case ('stat'); st = nodes(arg)%a
                    case default
                        call error_at(arg, 'EVENT_QUERY has no argument named "'//nodes(arg)%name//'"')
                    end select
                else
                    npos = npos + 1
                    if (npos == 1) ev = arg
                    if (npos == 2) cnt = arg
                    if (npos == 3) st = arg
                end if
            end do
            call locate(s)
            if (ev == 0 .or. cnt == 0) call error('EVENT_QUERY requires EVENT and COUNT')
            if (.not. is_struct(ev, edt)) call error_at(ev, 'EVENT must be of type EVENT_TYPE')
            if (dtypes(edt)%name /= 'event_type') call error_at(ev, 'EVENT must be of type EVENT_TYPE')
            c = new_node(N_COMPONENT, nodes(s)%line, nodes(s)%col)
            nodes(c)%a = ev
            nodes(c)%name = 'sfort_state'
            call canon_tree(c)
            c = canon_leaf(c)
            call emit_assignment(cnt, c)
            if (st /= 0) then
                z = new_node(N_INT, nodes(s)%line, nodes(s)%col)
                nodes(z)%name = '0'
                call emit_assignment(st, z)
            end if
        end subroutine gen_event_query

        recursive subroutine give(act, ty, which, input)
            integer, value :: act, ty, which, input
            type(val_t) :: r
            integer :: hid, nm, ipc
            if (act == 0) return
            r = temp(ty)
            call locate(act)
            ipc = emit(OP_CALL_INTRINSIC, r%slot, input, 0, which, 8, at_line, at_col)
            nhidden = nhidden + 1
            hid = add_symbol('$g'//int_str(int(nhidden, kind=i8)), ty, r%slot, .false.)
            nm = new_node(N_NAME, nodes(act)%line, nodes(act)%col)
            nodes(nm)%name = syms(hid)%name
            call emit_assignment(act, nm)
        end subroutine give
    end subroutine gen_call_stmt

    !> TOKENIZE(STRING, SET, TOKENS [, SEPARATOR]) or TOKENIZE(STRING, SET,
    !> FIRST, LAST) (F2023): each result made in a hidden array, then
    !> assigned to the ALLOCATABLE argument.
    module recursive subroutine gen_tokenize(s)
        integer, value :: s
        integer :: actual(4), i, j, arg, pos, form, pc
        character(len=9) :: dummies(4)
        type(val_t) :: str, set
        actual = 0
        form = 0
        pos = 0
        do i = 1, nkids(s)
            arg = kid(s, i)
            if (nodes(arg)%kind == N_KWARG) then
                select case (nodes(arg)%name)
                case ('string'); j = 1
                case ('set'); j = 2
                case ('tokens'); j = 3; call set_form(1)
                case ('separator'); j = 4; call set_form(1)
                case ('first'); j = 3; call set_form(2)
                case ('last'); j = 4; call set_form(2)
                case default
                    call error_at(arg, 'TOKENIZE has no argument named "'//nodes(arg)%name//'"')
                end select
                pos = -1
                if (actual(j) /= 0) call error_at(arg, 'argument '//upper(nodes(arg)%name)//' is given twice')
                actual(j) = nodes(arg)%a
            else
                if (pos < 0) call error_at(arg, 'a positional argument cannot follow a keyword argument')
                pos = pos + 1
                if (pos > 4) call error_at(arg, 'too many arguments to tokenize')
                actual(pos) = arg
            end if
        end do
        call locate(s)
        if (actual(1) == 0) call error('tokenize requires the STRING argument')
        if (actual(2) == 0) call error('tokenize requires the SET argument')
        if (actual(3) == 0) call error('tokenize requires the TOKENS or FIRST argument')
        if (form == 0) then
            form = merge(2, 1, is_int(value_type(actual(3))))
        end if
        if (form == 2 .and. actual(4) == 0) call error('tokenize requires the LAST argument with FIRST')
        if (form == 1) then
            dummies = [character(9) :: 'STRING', 'SET', 'TOKENS', 'SEPARATOR']
        else
            dummies = [character(9) :: 'STRING', 'SET', 'FIRST', 'LAST']
        end if
        str = gen_expr(actual(1))
        call locate(actual(1))
        if (str%ty /= TY_STR .or. rank_of(actual(1)) > 0) &
            call error('the STRING argument of TOKENIZE must be a CHARACTER scalar')
        set = gen_expr(actual(2))
        call locate(actual(2))
        if (set%ty /= TY_STR .or. rank_of(actual(2)) > 0) &
            call error('the SET argument of TOKENIZE must be a CHARACTER scalar')
        do j = 3, 4
            if (actual(j) /= 0) call result_to(j)
        end do
    contains
        subroutine set_form(f)
            integer, value :: f
            if (form /= 0 .and. form /= f) &
                call error_at(arg, 'TOKENIZE takes TOKENS and SEPARATOR, or FIRST and LAST')
            form = f
        end subroutine set_form

        !> For gen_tokenize: assign the result made in a hidden array to argument j,
        !> which must be an ALLOCATABLE rank-1 array variable.
        recursive subroutine result_to(j)
            integer, value :: j
            integer :: x, id, arr, ty, hid
            x = actual(j)
            call locate(x)
            if (nodes(x)%kind /= N_NAME) call error('the '//trim(dummies(j))//' argument of TOKENIZE must be '// &
                                                     'an ALLOCATABLE array variable')
            id = variable(nodes(x)%name)
            if (.not. syms(id)%is_alloc .or. syms(id)%rank /= 1) &
                call error('the '//trim(dummies(j))//' argument of TOKENIZE must be an ALLOCATABLE array of rank 1')
            call check_not_intent_in(id)
            if (form == 1) then
                ty = TY_STR
                if (syms(id)%ty /= TY_STR) call error('the '//trim(dummies(j))//' argument of TOKENIZE must be '// &
                                                       'CHARACTER')
                if (prog%arrays(syms(id)%arr)%clen >= 0) &
                    call error('the '//trim(dummies(j))//' argument of TOKENIZE must have deferred length (len=:)')
            else
                ty = TY_I4
                if (.not. is_int(syms(id)%ty)) &
                    call error('the '//trim(dummies(j))//' argument of TOKENIZE must be INTEGER')
            end if
            arr = new_array('', 1)
            call set_array_type(arr, ty)
            if (ty == TY_STR) prog%arrays(arr)%clen = -1
            prog%arrays(arr)%is_allocatable = .true.
            nhidden = nhidden + 1
            hid = add_symbol('$tok'//int_str(int(nhidden, kind=i8)), ty, 0, .false.)
            syms(hid)%rank = 1
            syms(hid)%arr = arr
            syms(hid)%is_alloc = .true.
            call locate(x)
            pc = emit(OP_TOKENIZE, arr, str%slot, set%slot, (form - 1)*2 + j - 2, 0, at_line, at_col)
            call emit_assignment(x, name_node_of(hid))
        end subroutine result_to
    end subroutine gen_tokenize

    !> The array of a whole rank-1 INTEGER array variable n, which an
    !> intrinsic subroutine sets: of default kind unless any_kind.
    module integer function whole_int_array(n, what, any_kind) result(arr)
        integer, value :: n
        character(*), intent(in) :: what
        logical, intent(in), optional :: any_kind
        integer :: id
        call locate(n)
        if (nodes(n)%kind /= N_NAME) call error(what//' must be a whole INTEGER array')
        id = variable(nodes(n)%name)
        if (syms(id)%rank /= 1 .or. .not. is_int(syms(id)%ty)) call error(what//' must be an INTEGER array of rank 1')
        if (.not. present(any_kind) .and. syms(id)%ty /= TY_I4) call error(what//' must be of default INTEGER kind')
        if (syms(id)%is_param) call error('cannot pass PARAMETER "'//syms(id)%name//'" as an argument that is set')
        call check_not_intent_in(id)
        arr = syms(id)%arr
    end function whole_int_array

    !> Emit an intrinsic subroutine call that sets the variable named by node n.
    !> RANDOM_NUMBER also accepts an array, an element or a section.
    module recursive subroutine set_by_call(n, which, want_real)
        integer, value :: n, which
        logical, intent(in) :: want_real
        integer :: id, pc, t, idx
        type(val_t) :: v
        type(loop_t) :: lp
        type(subs_t) :: ss
        call locate(n)
        if (nodes(n)%kind == N_CALL) then
            id = lookup(nodes(n)%name)
            if (id == 0) call error('this argument must be a variable')
            if (syms(id)%rank == 0) call error('this argument must be a variable')
        else if (nodes(n)%kind /= N_NAME) then
            call error('this argument must be a variable')
        end if
        id = variable(nodes(n)%name)
        if (syms(id)%rank > 0) then
            ! (An array element is a scalar, for every one of them.)
            if (which /= S_RANDOM_NUMBER .and. rank_of(n) > 0) call error('this argument must be a scalar')
            if (syms(id)%is_param) call error('cannot pass PARAMETER "'//syms(id)%name//'" as an argument that is set')
            if (want_real) then
                if (.not. is_real(syms(id)%ty)) &
                    call error('this argument must be REAL, not '//type_name(syms(id)%ty))
            else if (.not. is_int(syms(id)%ty)) then
                call error('this argument must be INTEGER, not '//type_name(syms(id)%ty))
            end if
            call check_not_intent_in(id)
            v = temp(syms(id)%ty)
            if (nodes(n)%kind == N_NAME) then
                call loop_open(syms(id)%arr, 0, lp)
                pc = emit(OP_CALL_INTRINSIC, v%slot, 0, 0, which, kind_of(v%ty), at_line, at_col)
                pc = emit(OP_ASTORE, 0, syms(id)%arr, cur_idx, v%slot, 0, at_line, at_col)
                call loop_close(lp)
            else if (rank_of(n) == 0) then
                pc = emit(OP_CALL_INTRINSIC, v%slot, 0, 0, which, kind_of(v%ty), at_line, at_col)
                idx = gen_index(n, id)
                pc = emit(OP_ASTORE, 0, syms(id)%arr, idx, v%slot, 0, at_line, at_col)
            else
                ss = eval_subscripts(n, id)
                t = new_temp_array(rank_of(n), syms(id)%ty)
                call emit_section(syms(id)%arr, ss)
                pc = emit(OP_SEC_SHAPE, t, 0, 0, 0, 0, at_line, at_col)
                call loop_open(t, 0, lp)
                pc = emit(OP_CALL_INTRINSIC, v%slot, 0, 0, which, kind_of(v%ty), at_line, at_col)
                pc = emit(OP_ASTORE, 0, t, cur_idx, v%slot, 0, at_line, at_col)
                call loop_close(lp)
                call emit_section(syms(id)%arr, ss)
                pc = emit(OP_SEC_SET, 0, t, 0, 0, 0, at_line, at_col)
            end if
            return
        end if
        if (syms(id)%is_param) call error('cannot pass PARAMETER "'//syms(id)%name//'" as an argument that is set')
        call check_not_intent_in(id)
        if (syms(id)%active_do) call error('cannot pass DO variable "'//syms(id)%name// &
                                           '" as an argument that is set inside its loop')
        if (want_real) then
            if (syms(id)%ty /= TY_R4 .and. syms(id)%ty /= TY_R8) &
                call error('this argument must be a REAL variable, not '//type_name(syms(id)%ty))
        else
            if (.not. is_int(syms(id)%ty)) &
                call error('this argument must be an INTEGER variable, not '//type_name(syms(id)%ty))
        end if
        pc = emit(OP_CALL_INTRINSIC, syms(id)%slot, 0, 0, which, kind_of(syms(id)%ty), at_line, at_col)
    end subroutine set_by_call

    module recursive function gen_condition(n) result(v)
        integer, value :: n
        type(val_t) :: v
        v = gen_expr(n)
        if (.not. is_logical(v%ty)) call error_at(n, 'a LOGICAL condition is required, not '//type_name(v%ty))
    end function gen_condition

    module recursive subroutine gen_if(s)
        integer, value :: s
        integer :: i, arm, jf, pc, nend
        integer :: ends(nkids(s))
        type(val_t) :: c
        nend = 0
        do i = 1, nkids(s)
            arm = kid(s, i)
            jf = 0
            if (nodes(arm)%a /= 0) then
                c = gen_condition(nodes(arm)%a)
                jf = emit(OP_JMPF, 0, c%slot, 0, 0, 0, nodes(arm)%line, nodes(arm)%col)
            end if
            call gen_block(arm)
            if (i < nkids(s)) then
                nend = nend + 1
                ends(nend) = emit(OP_JMP, 0, 0, 0, 0, 0, nodes(arm)%line, nodes(arm)%col)
            end if
            if (jf /= 0) call patch_target(jf, prog%nc + 1)
        end do
        do i = 1, nend
            call patch_target(ends(i), prog%nc + 1)
        end do
        pc = 0
    end subroutine gen_if

    !> SELECT CASE: the selector is evaluated once, then every case value is
    !> tested (they are constants that do not overlap, so order does not
    !> matter); control goes to the matching block, else to CASE DEFAULT.
    module recursive subroutine gen_select(s)
        integer, value :: s
        integer :: i, j, c, items, item, pc, ndefault, def_case, nc, njump, nend, kind_sel
        integer, allocatable :: jumps(:), jump_case(:), ends(:)
        type(val_t) :: sel, lo, hi, t
        ! Case values seen so far, for the overlap check.
        integer(i8), allocatable :: ilo(:), ihi(:)
        type(string_t), allocatable :: slo(:), shi(:)
        logical, allocatable :: has_lo(:), has_hi(:), lval(:)
        integer :: nseen, item_line, item_col, sel_enum
        call locate(s)
        if (rank_of(nodes(s)%a) > 0) call error_at(nodes(s)%a, 'the SELECT CASE expression must be a scalar')
        sel = gen_expr(nodes(s)%a)
        call locate(s)
        sel_enum = 0
        if (is_enum(sel%ty)) then
            ! An enumeration type (F2023): its ordinals, as INTEGER values.
            call check_opaque(sel%ty, 'a SELECT CASE expression')
            sel_enum = sel%ty
            kind_sel = 1
            sel = val_t(sel%slot, TY_I8)
        else if (is_int(sel%ty)) then
            kind_sel = 1
            sel = convert(sel, TY_I8)
        else if (sel%ty == TY_STR) then
            kind_sel = 2
        else if (is_logical(sel%ty)) then
            kind_sel = 3
        else
            call error_at(nodes(s)%a, 'SELECT CASE needs an INTEGER, CHARACTER or LOGICAL expression, not '// &
                          type_name(sel%ty))
        end if
        nc = nkids(s)
        allocate (jumps(64), jump_case(64), ends(nc))
        allocate (ilo(64), ihi(64), slo(64), shi(64), has_lo(64), has_hi(64), lval(64))
        njump = 0
        nseen = 0
        ndefault = 0
        def_case = 0
        do i = 1, nc
            c = kid(s, i)
            call locate(c)
            if (nodes(c)%ival == 1) then
                ndefault = ndefault + 1
                if (ndefault > 1) call error('CASE DEFAULT is given twice')
                def_case = i
                cycle
            end if
            items = nodes(c)%a
            do j = 1, nkids(items)
                item = kid(items, j)
                item_line = nodes(item)%line
                item_col = nodes(item)%col
                call add_seen()
                if (nodes(item)%kind == N_RANGE) then
                    if (kind_sel == 3) call error_at(item, 'a LOGICAL CASE value cannot be a range')
                    if (nodes(item)%a == 0 .and. nodes(item)%b == 0) call error_at(item, 'a CASE range needs a bound')
                    t = temp(TY_L)
                    if (nodes(item)%a /= 0 .and. nodes(item)%b /= 0) then
                        lo = case_value(nodes(item)%a, nseen, .true.)
                        hi = case_value(nodes(item)%b, nseen, .false.)
                        call compare(lo, sel, OP_LE, t)
                        pc = emit(OP_JMPF, 0, t%slot, 0, 0, 0, at_line, at_col)
                        call compare(sel, hi, OP_LE, t)
                        call jump_if_true(t, i)
                        call patch_target(pc, prog%nc + 1)
                    else if (nodes(item)%a /= 0) then
                        lo = case_value(nodes(item)%a, nseen, .true.)
                        call compare(lo, sel, OP_LE, t)
                        call jump_if_true(t, i)
                    else
                        hi = case_value(nodes(item)%b, nseen, .false.)
                        call compare(sel, hi, OP_LE, t)
                        call jump_if_true(t, i)
                    end if
                else
                    lo = case_value(item, nseen, .true.)
                    call copy_bound(nseen)
                    t = temp(TY_L)
                    if (kind_sel == 3) then
                        pc = emit(OP_LEQV, t%slot, sel%slot, lo%slot, 0, 0, at_line, at_col)
                    else
                        call compare(sel, lo, OP_EQ, t)
                    end if
                    call jump_if_true(t, i)
                end if
                call check_overlap(nseen)
            end do
        end do
        ! No case matched: the default block, or the end.
        njump = njump + 1
        if (njump > size(jumps)) call grow_jumps()
        jumps(njump) = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
        jump_case(njump) = def_case
        nend = 0
        do i = 1, nc
            c = kid(s, i)
            do j = 1, njump
                if (jump_case(j) == i) call patch_target(jumps(j), prog%nc + 1)
            end do
            call gen_block(c)
            nend = nend + 1
            ends(nend) = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
        end do
        do j = 1, njump
            if (jump_case(j) == 0) call patch_target(jumps(j), prog%nc + 1)
        end do
        do j = 1, nend
            call patch_target(ends(j), prog%nc + 1)
        end do
    contains
        subroutine add_seen()
            nseen = nseen + 1
            if (nseen > size(ilo)) call grow_seen()
            has_lo(nseen) = .false.
            has_hi(nseen) = .false.
        end subroutine add_seen

        subroutine copy_bound(k)
            integer, value :: k
            has_hi(k) = has_lo(k)
            ihi(k) = ilo(k)
            shi(k) = slo(k)
        end subroutine copy_bound

        !> A constant case value of the selector's type; lower tells which
        !> bound of entry k of the seen list it is.
        recursive function case_value(e, k, lower) result(v)
            integer, value :: e, k
            logical, intent(in) :: lower
            type(val_t) :: v
            integer(i8) :: iv
            integer :: slot
            call locate(e)
            if (rank_of(e) > 0) call error('a CASE value must be a scalar')
            call check_case_type(e)
            select case (kind_sel)
            case (1)
                if (sel_enum /= 0) then
                    slot = const_value(e, sel_enum, '')
                    iv = prog%iinit(slot)
                else
                    iv = const_int(e)
                end if
                v = constant_int(iv, TY_I8)
                if (lower) then
                    ilo(k) = iv
                    has_lo(k) = .true.
                else
                    ihi(k) = iv
                    has_hi(k) = .true.
                end if
            case (2)
                slot = const_value(e, TY_STR, '')
                v = val_t(slot, TY_STR)
                if (lower) then
                    slo(k)%s = prog%cinit(slot)%s
                    has_lo(k) = .true.
                else
                    shi(k)%s = prog%cinit(slot)%s
                    has_hi(k) = .true.
                end if
            case default
                slot = const_value(e, TY_L, '')
                v = val_t(slot, TY_L)
                lval(k) = prog%linit(slot)
                has_lo(k) = .true.
            end select
        end function case_value

        !> A case value must have the selector's type (any INTEGER kind).
        subroutine check_case_type(e)
            integer, value :: e
            integer :: saved, saved_loop
            logical :: saved_mode
            type(val_t) :: probe
            ! Check the type first, so the message names the problem.
            saved = prog%nc
            saved_mode = const_mode
            saved_loop = cur_loop
            const_mode = .true.
            cur_loop = 0
            probe = gen_expr(e)
            call truncate_code(saved)
            const_mode = saved_mode
            cur_loop = saved_loop
            call locate(e)
            select case (kind_sel)
            case (1)
                if (sel_enum /= 0) then
                    if (probe%ty == sel_enum) return
                else if (is_int(probe%ty)) then
                    return
                end if
            case (2); if (probe%ty == TY_STR) return
            case default; if (is_logical(probe%ty)) return
            end select
            call error('a CASE value must have the type of the SELECT CASE expression ('// &
                       sel_type_name()//'), not '//type_name(probe%ty))
        end subroutine check_case_type

        function sel_type_name() result(w)
            character(:), allocatable :: w
            select case (kind_sel)
            case (1)
                w = 'INTEGER'
                if (sel_enum /= 0) w = type_name(sel_enum)
            case (2); w = 'CHARACTER'
            case default; w = 'LOGICAL'
            end select
        end function sel_type_name

        subroutine compare(x, y, op, r)
            type(val_t), intent(in) :: x, y
            integer, value :: op
            type(val_t), intent(in) :: r
            integer :: ipc
            if (kind_sel == 2) then
                ipc = emit(OP_CCMP, r%slot, x%slot, y%slot, op - OP_EQ + 1, 0, at_line, at_col)
            else
                ipc = emit(compare_op(op, .true.), r%slot, x%slot, y%slot, 0, 0, at_line, at_col)
            end if
        end subroutine compare

        subroutine jump_if_true(r, case_index)
            type(val_t), intent(in) :: r
            integer, value :: case_index
            njump = njump + 1
            if (njump > size(jumps)) call grow_jumps()
            jumps(njump) = emit(OP_JMPT, 0, r%slot, 0, 0, 0, at_line, at_col)
            jump_case(njump) = case_index
        end subroutine jump_if_true

        !> The value or range k must not overlap an earlier one.
        subroutine check_overlap(k)
            integer, value :: k
            integer :: m
            logical :: clash
            do m = 1, k - 1
                select case (kind_sel)
                case (1)
                    ! [lo, hi] with missing bounds unlimited; empty ranges match nothing.
                    if (has_lo(k) .and. has_hi(k)) then
                        if (ilo(k) > ihi(k)) return
                    end if
                    if (has_lo(m) .and. has_hi(m)) then
                        if (ilo(m) > ihi(m)) cycle
                    end if
                    clash = .true.
                    if (has_lo(k) .and. has_hi(m)) clash = clash .and. ilo(k) <= ihi(m)
                    if (has_lo(m) .and. has_hi(k)) clash = clash .and. ilo(m) <= ihi(k)
                case (2)
                    if (has_lo(k) .and. has_hi(k)) then
                        if (slo(k)%s > shi(k)%s) return
                    end if
                    if (has_lo(m) .and. has_hi(m)) then
                        if (slo(m)%s > shi(m)%s) cycle
                    end if
                    clash = .true.
                    if (has_lo(k) .and. has_hi(m)) clash = clash .and. slo(k)%s <= shi(m)%s
                    if (has_lo(m) .and. has_hi(k)) clash = clash .and. slo(m)%s <= shi(k)%s
                case default
                    clash = lval(k) .eqv. lval(m)
                end select
                if (clash) call die(item_line, item_col, 'this CASE value overlaps an earlier one', EXIT_SOURCE_ERROR)
            end do
        end subroutine check_overlap

        subroutine grow_jumps()
            integer, allocatable :: t1(:), t2(:)
            allocate (t1(2*size(jumps)), t2(2*size(jumps)))
            t1(1:size(jumps)) = jumps
            t2(1:size(jumps)) = jump_case
            call move_alloc(t1, jumps)
            call move_alloc(t2, jump_case)
        end subroutine grow_jumps

        subroutine grow_seen()
            integer(i8), allocatable :: a1(:), a2(:)
            type(string_t), allocatable :: b1(:), b2(:)
            logical, allocatable :: c1(:), c2(:), c3(:)
            integer :: m
            m = size(ilo)
            allocate (a1(2*m), a2(2*m), b1(2*m), b2(2*m), c1(2*m), c2(2*m), c3(2*m))
            a1(1:m) = ilo; a2(1:m) = ihi; b1(1:m) = slo; b2(1:m) = shi
            c1(1:m) = has_lo; c2(1:m) = has_hi; c3(1:m) = lval
            call move_alloc(a1, ilo); call move_alloc(a2, ihi)
            call move_alloc(b1, slo); call move_alloc(b2, shi)
            call move_alloc(c1, has_lo); call move_alloc(c2, has_hi); call move_alloc(c3, lval)
        end subroutine grow_seen
    end subroutine gen_select

end submodule sf_compiler_references
