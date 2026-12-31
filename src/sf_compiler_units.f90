! SPDX-License-Identifier: MIT
!> Part of the compiler (see sf_compiler.f90): units.
submodule (sf_compiler) sf_compiler_units
    implicit none
    !> Set by dummy_unchanged(seen_only=.true.): changes_dummy counts calls
    !> through the procedure's dummy procedures as leaving their arguments.
    logical :: unseen_keep = .false.
    !> The external procedures of the file (the N_FUNCTION kids of
    !> root_node), by name: a hash table of their nodes, open addressing.
    !> Built for root_node with top_count kids, so that changes_dummy does
    !> not scan a thousand units for each name it meets.
    integer, allocatable :: top_slot(:)
    integer :: top_root = 0, top_count = -1

contains

    !> Compile a file: its modules (with their functions), then the main
    !> program. The code starts with a jump over the functions to the program.
    module subroutine compile_program(root)
        integer, value :: root
        integer :: i, u, pc, main, start
        logical :: more
        logical, allocatable :: reach(:)
        allocate (cstack(64))
        anyfin_slot = 0
        nanyfin = 0
        allocate (prep_loop(size(nodes)), prep_kind(size(nodes)), prep_slot(size(nodes)), prep_ty(size(nodes)))
        prep_loop = 0
        allocate (leaves(256))
        allocate (scopes(16))
        allocate (procs(16), mods(8), edges(4, 64))
        nscopes = 0
        call mark_recursive_cycles(root)
        call note_ptr_targets()
        call find_sequenced_commons(root)
        call scan_units(root)
        root_node = root
        start = emit(OP_JMP, 0, 0, 0, 0, 0, 1, 1)
        ! External procedures are in a scope that encloses all program units.
        ext_scope = push_scope(0)
        cur_scope = ext_scope
        call make_wrappers()
        main = 0
        ! Module specifications and signatures, then those of the external
        ! procedures (which may use modules), then all the bodies.
        do i = 1, nkids(root)
            u = kid(root, i)
            if (nodes(u)%kind == N_MODULE) then
                call compile_module(u, .false.)
            else if (nodes(u)%kind == N_PROGRAM) then
                main = u
            end if
        end do
        do i = 1, nkids(root)
            u = kid(root, i)
            if (nodes(u)%kind == N_FUNCTION) then
                cur_scope = ext_scope
                unit_scope = ext_scope
                cur_proc = 0
                call declare_function(u, ext_scope)
            end if
        end do
        ! (Interface bodies in modules for external procedures declared since.)
        call fix_forward_interfaces()
        do i = 1, nkids(root)
            u = kid(root, i)
            if (nodes(u)%kind == N_MODULE) call compile_module(u, .true.)
        end do
        call reachable_units(root, main, reach)
        do i = 1, nkids(root)
            u = kid(root, i)
            if (nodes(u)%kind /= N_FUNCTION) cycle
            if (.not. reach(i)) cycle
            call compile_function(find_proc(u))
        end do
        call patch_target(start, prog%nc + 1)
        ! (None in a library, which only the Fortran backend compiles: to
        ! report errors, never to run.)
        if (main > 0) call compile_main(main)
        ! (After the main program's end: reached only by its calls.)
        cur_scope = ext_scope
        unit_scope = ext_scope
        cur_proc = 0
        ! (A procedure left out that some code calls after all, which the
        ! search by name should not miss: compiled, so that the call has a
        ! target; and those it calls in turn.)
        more = .not. all(reach)
        do while (more)
            more = .false.
            do i = 1, nkids(root)
                u = kid(root, i)
                if (reach(i) .or. nodes(u)%kind /= N_FUNCTION) cycle
                if (procs(find_proc(u))%npending == 0) cycle
                reach(i) = .true.
                more = .true.
                call compile_function(find_proc(u))
                cur_scope = ext_scope
                unit_scope = ext_scope
                cur_proc = 0
            end do
        end do
        call gen_any_finalizer()
        call check_recursion()
        call check_finals()
        call build_dispatch()
        call resolve_ppc_defaults()
        call build_ptabs()
        call finish_native()
    end subroutine compile_program

    !> The units of root (by position) to compile: all, unless skip_unreached
    !> and there is a main program; then the units other than external
    !> procedures, and the external procedures whose names a unit reached
    !> mentions, from the main program, the modules, BLOCK DATA (named
    !> "block data n") and the generated units (with a `$` in the name).
    subroutine reachable_units(root, main, reach)
        integer, value :: root, main
        logical, allocatable, intent(out) :: reach(:)
        character(len=:), allocatable :: names(:)
        integer, allocatable :: at(:), work(:)
        logical, allocatable :: seen(:), top(:)
        integer :: n, i, j, u, nw, ln, nn, unit_now
        n = nkids(root)
        allocate (reach(n))
        reach = .true.
        if (.not. skip_unreached .or. main == 0) return
        reach = .false.
        ! (The external procedures' names, sorted, for a binary search.)
        ln = 1
        do i = 1, n
            if (nodes(kid(root, i))%kind == N_FUNCTION) ln = max(ln, len(nodes(kid(root, i))%name))
        end do
        allocate (character(len=ln) :: names(n))
        allocate (at(n), work(n))
        j = 0
        do i = 1, n
            u = kid(root, i)
            if (nodes(u)%kind == N_FUNCTION) then
                if (scan(nodes(u)%name, ' $') > 0) then
                    reach(i) = .true.
                else
                    j = j + 1
                    names(j) = nodes(u)%name
                    at(j) = i
                end if
            else
                reach(i) = .true.
            end if
        end do
        nn = j
        call sort_names(nn)
        nw = 0
        do i = 1, n
            if (reach(i)) then
                nw = nw + 1
                work(nw) = i
            end if
        end do
        allocate (seen(size(nodes)), top(size(nodes)))
        seen = .false.
        ! (The program units, which the walk of one does not go into.)
        top = .false.
        top(root) = .true.
        do i = 1, n
            top(kid(root, i)) = .true.
        end do
        do while (nw > 0)
            i = work(nw)
            nw = nw - 1
            unit_now = kid(root, i)
            call mentions(unit_now)
        end do
    contains
        !> Sorts names(1:m) with at, by insertion (m is small enough: a
        !> library's procedures).
        subroutine sort_names(m)
            integer, value :: m
            integer :: p, q, ta
            character(len=ln) :: tn
            do p = 2, m
                tn = names(p)
                ta = at(p)
                q = p - 1
                do while (q >= 1)
                    if (names(q) <= tn) exit
                    names(q + 1) = names(q)
                    at(q + 1) = at(q)
                    q = q - 1
                end do
                names(q + 1) = tn
                at(q + 1) = ta
            end do
        end subroutine sort_names

        !> Marks the external procedures node x and what it holds name.
        recursive subroutine mentions(x)
            integer, value :: x
            integer :: q
            if (x <= 0 .or. x > size(seen)) return
            if (seen(x)) return
            seen(x) = .true.
            ! (Not into another unit, which a field may refer to.)
            if (top(x) .and. x /= unit_now) return
            if (allocated(nodes(x)%name)) call note(nodes(x)%name)
            call mentions(nodes(x)%a)
            call mentions(nodes(x)%b)
            call mentions(nodes(x)%c)
            call mentions(nodes(x)%d)
            do q = 1, nkids(x)
                call mentions(kid(x, q))
            end do
        end subroutine mentions

        subroutine note(nm)
            character(*), intent(in) :: nm
            integer :: lo, hi, mid
            if (len(nm) == 0 .or. len(nm) > ln .or. nn == 0) return
            lo = 1
            hi = nn
            do while (lo <= hi)
                mid = (lo + hi) / 2
                if (names(mid) == nm) then
                    if (.not. reach(at(mid))) then
                        reach(at(mid)) = .true.
                        nw = nw + 1
                        work(nw) = at(mid)
                    end if
                    return
                else if (names(mid) < nm) then
                    lo = mid + 1
                else
                    hi = mid - 1
                end if
            end do
        end subroutine note
    end subroutine reachable_units

    !> `REPL`: the storage to keep from one step to the next, after compiling: the
    !> variables of the main program, of modules and of procedures (by
    !> qualified name), the heaps of derived types and their object counts.
    module subroutine repl_storage(names, isarr, banks, ids, kinds)
        type(string_t), allocatable, intent(out) :: names(:)
        logical, allocatable, intent(out) :: isarr(:)
        integer, allocatable, intent(out) :: banks(:), ids(:), kinds(:)
        integer :: i, n, sc, k, dt
        character(:), allocatable :: label, nm
        allocate (names(nsyms + ndtypes), isarr(nsyms + ndtypes), banks(nsyms + ndtypes), ids(nsyms + ndtypes), &
                  kinds(nsyms + ndtypes))
        n = 0
        do i = 1, nsyms
            if (syms(i)%is_param .or. syms(i)%is_type .or. syms(i)%proc > 0 .or. syms(i)%gen > 0) cycle
            if (syms(i)%slot == 0 .and. syms(i)%arr == 0) cycle
            nm = syms(i)%name
            if (nm(1:1) == '$') then
                if (index(nm, '$heap#') /= 1 .and. index(nm, '$tid#') /= 1) cycle
            end if
            sc = syms(i)%scope
            label = scope_label(sc)
            if (label == '-') cycle
            n = n + 1
            names(n)%s = label//nm
            if (syms(i)%arr > 0 .and. (syms(i)%rank > 0 .or. syms(i)%slot == 0)) then
                isarr(n) = .true.
                ids(n) = syms(i)%arr
                banks(n) = prog%arrays(syms(i)%arr)%bank
                kinds(n) = prog%arrays(syms(i)%arr)%kind
            else
                ! (A structure's storage is its leaves; a handle's is its $h.)
                if (syms(i)%ty == TY_DT .or. syms(i)%ty == TY_NONE) then
                    n = n - 1
                    cycle
                end if
                isarr(n) = .false.
                ids(n) = syms(i)%slot
                banks(n) = bank_of(syms(i)%ty)
                kinds(n) = kind_of(syms(i)%ty)
            end if
            ! The same storage under another name (as by USE) is kept once.
            do k = 1, n - 1
                if ((isarr(k) .eqv. isarr(n)) .and. banks(k) == banks(n) .and. ids(k) == ids(n)) then
                    n = n - 1
                    exit
                end if
            end do
        end do
        do dt = 1, ndtypes
            if (dtypes(dt)%heap_count == 0 .or. dtypes(dt)%root /= dt) cycle
            n = n + 1
            names(n)%s = 'count '//dtypes(dt)%name
            isarr(n) = .false.
            ids(n) = dtypes(dt)%heap_count
            banks(n) = BANK_INT
            kinds(n) = 8
        end do
        names = names(1:n)
        isarr = isarr(1:n)
        banks = banks(1:n)
        ids = ids(1:n)
        kinds = kinds(1:n)
    contains
        function scope_label(s0) result(l)
            integer, value :: s0
            character(:), allocatable :: l
            integer :: j
            ! The main program's variables keep their own names.
            l = ''
            if (s0 == main_scope) return
            do j = 1, nmods
                if (mods(j)%scope == s0) then
                    l = mods(j)%name//'::'
                    return
                end if
            end do
            do j = 1, nprocs
                if (procs(j)%body_scope == s0) then
                    l = procs(j)%name//'::'
                    return
                end if
            end do
            l = '-'
        end function scope_label
    end subroutine repl_storage

    !> The REPL's .module m: what USE m makes accessible (its PUBLIC
    !> entities), a line for each: derived types with their components,
    !> named constants, variables, generic interfaces with their specific
    !> procedures, and procedures with their dummy arguments. For a line that
    !> shows a value (a named constant or variable), its storage: an array
    !> (isarr, ids the array) or a slot (bank, ids the slot, kind); bank 0
    !> for a line without one. found: whether the program has module mname.
    module subroutine repl_module_listing(mname, found, lines, isarr, banks, ids, kinds)
        character(*), intent(in) :: mname
        logical, intent(out) :: found
        type(string_t), allocatable, intent(out) :: lines(:)
        logical, allocatable, intent(out) :: isarr(:)
        integer, allocatable, intent(out) :: banks(:), ids(:), kinds(:)
        integer :: m, sc, i, pass, n
        character(:), allocatable :: nm
        allocate (lines(0), isarr(0), banks(0), ids(0), kinds(0))
        found = .false.
        sc = 0
        do m = 1, nmods
            if (mods(m)%name == lower(mname)) sc = mods(m)%scope
        end do
        if (sc == 0) return
        found = .true.
        ! (By kind of entity, each in the order declared.)
        do pass = 1, 5
            n = size(lines)
            do i = 1, nsyms
                if (syms(i)%scope /= sc .or. syms(i)%is_private .or. syms(i)%intrinsic_name) cycle
                nm = syms(i)%name
                if (index(nm, '$') > 0 .or. index(nm, '%') > 0) cycle
                select case (pass)
                case (1)
                    if (syms(i)%is_type) call add_type(i)
                case (2)
                    if (syms(i)%is_param .and. .not. syms(i)%is_type) call add_value(i, ', parameter', '')
                case (3)
                    if (.not. (syms(i)%is_param .or. syms(i)%is_type .or. syms(i)%gen > 0 .or. &
                               proc_of(i) > 0 .or. syms(i)%proc > 0)) call add_value(i, '', '')
                case (4)
                    if (syms(i)%gen > 0 .and. .not. syms(i)%is_type) call add_generic(i)
                case (5)
                    if (syms(i)%gen == 0 .and. .not. syms(i)%is_type .and. proc_of(i) > 0) call add_proc(proc_of(i))
                end select
            end do
            if (size(lines) > n .and. pass < 5) call add('', .false., 0, 0, 0)
        end do
        ! (No blank line at the end.)
        do while (size(lines) > 0)
            if (len(lines(size(lines))%s) > 0) exit
            lines = lines(1:size(lines) - 1)
            isarr = isarr(1:size(isarr) - 1)
            banks = banks(1:size(banks) - 1)
            ids = ids(1:size(ids) - 1)
            kinds = kinds(1:size(kinds) - 1)
        end do
    contains
        subroutine add(text, arr, bank, id, kind)
            character(*), intent(in) :: text
            logical, intent(in) :: arr
            integer, intent(in) :: bank, id, kind
            lines = [lines, string_t(text)]
            isarr = [isarr, arr]
            banks = [banks, bank]
            ids = [ids, id]
            kinds = [kinds, kind]
        end subroutine add

        !> The module procedure named by symbol s (0 for none).
        integer function proc_of(s) result(p)
            integer, value :: s
            integer :: q
            p = 0
            do q = 1, nprocs
                if (procs(q)%scope == sc .and. procs(q)%name == syms(s)%name) then
                    p = q
                    return
                end if
            end do
        end function proc_of

        !> A type as declared: real(8), type(point), with its rank (for an
        !> array with storage, the shape goes with its value instead).
        function type_text(ty, dt, rank) result(s)
            integer, value :: ty, dt, rank
            character(:), allocatable :: s
            if (ty == TY_DT .and. dt > 0) then
                s = 'type('//dtypes(dt)%name//')'
            else
                s = lower(type_name(ty))
            end if
            if (rank > 0) s = s//', dimension('//repeat(':,', rank - 1)//':)'
        end function type_text

        !> A named constant or variable (attr: ", parameter" or none), indented
        !> by indent; a structure, with the values of its leaves.
        recursive subroutine add_value(s, attr, indent)
            integer, value :: s
            character(*), intent(in) :: attr, indent
            character(:), allocatable :: text
            logical :: stored
            integer :: l
            ! (An array with storage: its shape goes with its value.)
            stored = syms(s)%arr > 0 .and. (syms(s)%rank > 0 .or. syms(s)%slot == 0) .and. &
                     syms(s)%ty /= TY_DT .and. syms(s)%ty /= TY_NONE .and. .not. syms(s)%is_pointer
            text = indent//type_text(syms(s)%ty, syms(s)%dt, merge(0, syms(s)%rank, stored))//attr
            if (syms(s)%is_alloc) text = text//', allocatable'
            if (syms(s)%is_pointer) text = text//', pointer'
            if (syms(s)%is_protected .or. syms(s)%protected_decl) text = text//', protected'
            text = text//' :: '//syms(s)%name
            if (syms(s)%ty == TY_DT .and. .not. syms(s)%is_pointer .and. syms(s)%rank == 0 .and. len(indent) == 0) then
                ! (A structure's storage is its leaves (x%a%b, not x%a): their values.)
                call add(text, .false., 0, 0, 0)
                do l = 1, nsyms
                    if (syms(l)%scope /= sc .or. syms(l)%ty == TY_DT) cycle
                    if (index(syms(l)%name, syms(s)%name//'%') /= 1 .or. index(syms(l)%name, '$') > 0) cycle
                    if (private_path(syms(s)%dt, syms(l)%name(len(syms(s)%name) + 2:))) cycle
                    call add_value(l, '', '    ')
                end do
            else if (syms(s)%ty == TY_DT .or. syms(s)%ty == TY_NONE .or. syms(s)%is_pointer) then
                call add(text, .false., 0, 0, 0)
            else if (stored) then
                call add(text, .true., prog%arrays(syms(s)%arr)%bank, syms(s)%arr, prog%arrays(syms(s)%arr)%kind)
            else if (syms(s)%slot > 0) then
                call add(text, .false., bank_of(syms(s)%ty), syms(s)%slot, kind_of(syms(s)%ty))
            else
                call add(text, .false., 0, 0, 0)
            end if
        end subroutine add_value

        !> Whether component path (a%b of a structure of type dt) goes
        !> through a PRIVATE component, not accessible outside the module.
        logical function private_path(dt0, path) result(yes)
            integer, value :: dt0
            character(*), intent(in) :: path
            integer :: dt, c, k, b
            character(:), allocatable :: part
            yes = .false.
            dt = dt0
            b = 1
            do while (dt > 0 .and. b <= len(path))
                k = index(path(b:), '%')
                if (k == 0) then
                    part = path(b:)
                    b = len(path) + 1
                else
                    part = path(b:b + k - 2)
                    b = b + k
                end if
                do c = 1, dtypes(dt)%ncomp
                    if (dtypes(dt)%comps(c)%name /= part) cycle
                    if (dtypes(dt)%comps(c)%private) then
                        yes = .true.
                        return
                    end if
                    exit
                end do
                if (c > dtypes(dt)%ncomp) return
                dt = dtypes(dt)%comps(c)%dt
            end do
        end function private_path

        subroutine add_type(s)
            integer, value :: s
            integer :: dt, c
            character(:), allocatable :: text
            dt = syms(s)%dt
            text = 'type :: '//syms(s)%name
            if (dt > 0) then
                do c = 1, dtypes(dt)%ncomp
                    if (dtypes(dt)%comps(c)%private) cycle
                    call add(text, .false., 0, 0, 0)
                    text = '    '//type_text(dtypes(dt)%comps(c)%ty, dtypes(dt)%comps(c)%dt, dtypes(dt)%comps(c)%rank)
                    if (dtypes(dt)%comps(c)%alloc) text = text//', allocatable'
                    if (dtypes(dt)%comps(c)%ptr_dt > 0) text = text//', pointer'
                    text = text//' :: '//dtypes(dt)%comps(c)%name
                end do
            end if
            call add(text, .false., 0, 0, 0)
            call add('end type '//syms(s)%name, .false., 0, 0, 0)
        end subroutine add_type

        subroutine add_generic(s)
            integer, value :: s
            integer :: g, k
            character(:), allocatable :: text
            g = syms(s)%gen
            text = 'interface '//syms(s)%name//':'
            ! (The specific procedures, resolved or by name.)
            if (allocated(generics(g)%pids)) then
                do k = 1, size(generics(g)%pids)
                    if (generics(g)%pids(k) > 0) text = text//' '//procs(generics(g)%pids(k))%name
                end do
            end if
            if (allocated(generics(g)%names)) then
                do k = 1, size(generics(g)%names)
                    if (index(text//' ', ' '//generics(g)%names(k)%s//' ') == 0) &
                        text = text//' '//generics(g)%names(k)%s
                end do
            end if
            call add(text, .false., 0, 0, 0)
        end subroutine add_generic

        subroutine add_proc(p)
            integer, value :: p
            integer :: j, f, ty
            character(:), allocatable :: text, args
            args = ''
            do j = 1, procs(p)%ono
                if (j > 1) args = args//', '
                args = args//procs(p)%oname(j)%s
            end do
            if (procs(p)%is_sub) then
                text = 'subroutine '//procs(p)%name//'('//args//')'
            else
                text = 'function '//procs(p)%name//'('//args//') result('// &
                       type_text(procs(p)%rty, procs(p)%rdt, procs(p)%rrank)//')'
            end if
            if (procs(p)%elemental) text = 'elemental '//text
            call add(text, .false., 0, 0, 0)
            do j = 1, procs(p)%ono
                f = procs(p)%ofirst(j)
                if (procs(p)%odt(j) > 0) then
                    ty = TY_DT
                else if (f > 0 .and. f <= procs(p)%nd) then
                    ty = procs(p)%dty(f)
                else
                    ty = TY_NONE
                end if
                text = '    '//procs(p)%oname(j)%s//': '//type_text(ty, procs(p)%odt(j), procs(p)%orank(j))
                select case (procs(p)%ointent(j))
                case (INTENT_IN); text = text//', intent(in)'
                case (INTENT_OUT); text = text//', intent(out)'
                case (INTENT_INOUT); text = text//', intent(inout)'
                end select
                if (f > 0 .and. f <= procs(p)%nd) then
                    if (procs(p)%dopt(f)) text = text//', optional'
                end if
                call add(text, .false., 0, 0, 0)
            end do
        end subroutine add_proc
    end subroutine repl_module_listing

    module integer function push_scope(parent) result(sc)
        integer, value :: parent
        type(scope_t), allocatable :: tmp(:)
        if (nscopes == size(scopes)) then
            allocate (tmp(2*size(scopes)))
            tmp(1:nscopes) = scopes(1:nscopes)
            call move_alloc(tmp, scopes)
        end if
        nscopes = nscopes + 1
        sc = nscopes
        scopes(sc)%parent = parent
        scopes(sc)%implicit_none = .not. implicit_typing
        scopes(sc)%none_stated = .false.
        if (parent > 0) then
            scopes(sc)%implicit_none = scopes(parent)%implicit_none
            scopes(sc)%none_stated = scopes(parent)%none_stated
            scopes(sc)%external_none = scopes(parent)%external_none
            scopes(sc)%imp = scopes(parent)%imp
            ! A program unit of a file in fixed form: implicit typing, as
            ! old code needs (the unit's line is the current one).
            if (parent == ext_scope .and. fixed_line(at_line)) scopes(sc)%implicit_none = .false.
        end if
    end function push_scope

    !> The main program root: a scope of its own, its specification part, its
    !> statements, and its internal procedures.
    module subroutine compile_main(root)
        integer, value :: root
        integer :: i, s, pc, msc, jskip
        logical :: in_spec, seen_decl
        call locate(root)
        cur_scope = push_scope(ext_scope)
        unit_scope = cur_scope
        main_scope = cur_scope
        main_node = root
        jskip = 0
        cur_proc = 0
        call begin_labels()
        ! (Pointers of modules initialized with targets.)
        call module_ptr_inits()
        in_spec = .true.
        npend_common = 0
        seen_decl = .false.
        do i = 1, nkids(root)
            s = kid(root, i)
            call locate(s)
            select case (nodes(s)%kind)
            case (N_USE)
                if (.not. in_spec .or. seen_decl) call error('USE statements must come first')
                call import_use(s)
            case (N_IMPLICIT_NONE)
                if (iand(int(nodes(s)%ival), IMPLICIT_MAP) /= 0) then
                    ! (Several IMPLICIT statements may follow each other.)
                    if (scopes(cur_scope)%none_stated) call implicit_none_stmt(s, cur_scope)
                    if (.not. in_spec .or. seen_decl) call error('IMPLICIT statements must come before other '// &
                                                                 'declarations')
                    call implicit_none_stmt(s, cur_scope)
                    cycle
                end if
                if (.not. in_spec .or. seen_decl) call error('IMPLICIT NONE must come before other declarations')
                call implicit_none_stmt(s, cur_scope)
                seen_decl = .true.
            case (N_ATTR)
                ! (INTRINSIC, the only one kept.)
                if (.not. in_spec) call error('declarations must come before executable statements')
                seen_decl = .true.
                call intrinsic_stmt(s)
            case (N_DECL)
                if (.not. in_spec) call error('declarations must come before executable statements')
                seen_decl = .true.
                call declare(s)
                call note_ptr_inits(s, .false.)
            case (N_TYPEDEF)
                if (.not. in_spec) call error('type definitions must come before executable statements')
                seen_decl = .true.
                call compile_typedef(s)
            case (N_ENUM_TYPE)
                if (.not. in_spec) call error('type definitions must come before executable statements')
                seen_decl = .true.
                call compile_enum_type(s)
            case (N_DATA)
                if (in_spec .and. (npend_common > 0 .or. npend_equiv > 0)) call apply_commons()
                call gen_data(s)
            case (N_EQUIV)
                call pend_equivalence(s)
            case (N_COMMON)
                call pend_common(s)
            case (N_NAMELIST)
                if (.not. in_spec) call error('NAMELIST statements must come before executable statements')
                call declare_namelist(s)
            case (N_INTERFACE)
                call declare_interface(s)
            case (N_CONTAINS)
                exit
            case default
                ! (A statement function is the last of the declarations.)
                if (in_spec) then
                    if (stmt_function_def(s)) cycle
                end if
                ! A copy of cur_scope, which declare_internals changes.
                msc = cur_scope
                if (in_spec) call declare_internals(root, msc)
                if (in_spec) call intrinsic_references(root)
                if (in_spec) call apply_commons()
                if (in_spec) call shadow_externals(root)
                if (in_spec) call flush_ptr_inits()
                if (in_spec) call check_forward_types()
                in_spec = .false.
                if (repl_skip_line > 0) then
                    if (nodes(s)%line < repl_skip_line .and. jskip == 0) then
                        jskip = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
                    else if (nodes(s)%line >= repl_skip_line .and. jskip > 0) then
                        call patch_target(jskip, prog%nc + 1)
                        jskip = -1
                    end if
                end if
                call gen_stmt(s)
            end select
        end do
        msc = cur_scope
        if (in_spec) call declare_internals(root, msc)
        if (in_spec) call apply_commons()
        if (in_spec) call flush_ptr_inits()
        if (in_spec) call check_forward_types()
        call locate(root)
        if (jskip > 0) call patch_target(jskip, prog%nc + 1)
        pc = emit(OP_HALT, 0, 0, 0, 0, 0, at_line, at_col)
        call resolve_labels()
        call compile_internals(root)
        cur_scope = msc
        unit_scope = msc
    end subroutine compile_main

    !> The internal procedures of host (a program or procedure) whose scope is
    !> sc: their signatures, declared in the host's scope when its executable
    !> part begins, and later their bodies, which see the host's entities.
    module subroutine declare_internals(host, sc)
        integer, value :: host, sc
        integer :: c, i, saved_proc
        c = internal_part(host)
        if (c == 0) return
        saved_proc = cur_proc
        do i = 1, nkids(c)
            call declare_function(kid(c, i), sc)
            procs(nprocs)%host = saved_proc
            if (saved_proc > 0) then
                if (procs(saved_proc)%pure .and. .not. procs(nprocs)%pure) &
                    call error_at(kid(c, i), 'internal procedure "'//procs(nprocs)%name//'" of pure '// &
                                  kind_word(saved_proc)//' "'//procs(saved_proc)%name//'" must be PURE')
            end if
        end do
        cur_proc = saved_proc
        cur_scope = sc
        unit_scope = sc
    end subroutine declare_internals

    module recursive subroutine compile_internals(host)
        integer, value :: host
        integer :: c, i
        c = internal_part(host)
        if (c == 0) return
        do i = 1, nkids(c)
            call compile_function(find_proc(kid(c, i)))
        end do
    end subroutine compile_internals

    module integer function internal_part(host) result(c)
        integer, value :: host
        c = 0
        if (nkids(host) == 0) return
        if (nodes(kid(host, nkids(host)))%kind == N_CONTAINS) c = kid(host, nkids(host))
    end function internal_part

    ! ------------------------------------------------------------ modules
    !> A module: with bodies false its specification part and the signatures of
    !> its procedures; with bodies true, the bodies of its procedures.
    !> The pointers of declaration s initialized with targets (=> t): noted,
    !> to be associated (see flush_ptr_inits, module_ptr_inits).
    module subroutine note_ptr_inits(s, is_mod)
        integer, value :: s
        logical, intent(in) :: is_mod
        integer :: j, e
        if (.not. allocated(pinit_e)) allocate (pinit_e(0), pinit_sc(0), pinit_mod(0), pinit_done(0))
        do j = 1, nkids(s)
            e = kid(s, j)
            if (nodes(e)%ival /= 1 .or. nodes(e)%a == 0) cycle
            if (nodes(nodes(e)%a)%kind == N_CALL .and. nodes(nodes(e)%a)%name == 'null') cycle
            pinit_e = [pinit_e, e]
            pinit_sc = [pinit_sc, cur_scope]
            pinit_mod = [pinit_mod, is_mod]
            pinit_done = [pinit_done, .false.]
            npinit = size(pinit_e)
        end do
    end subroutine note_ptr_inits

    !> The names of the variables that are targets of => anywhere in the
    !> program (also of pointer initialization), for heap_target; and those
    !> given to procedures, as whole arguments or as the object of a CALL of
    !> a binding, whose TARGET dummies may point into them (held in a heap,
    !> a CLASS dummy is the object itself, not a copy).
    subroutine note_ptr_targets()
        integer :: k, x, j
        ptr_target_names = '|'
        whole_target_names = '|'
        do k = 1, size(nodes)
            x = 0
            if (nodes(k)%kind == N_PTR_ASSIGN) then
                x = nodes(k)%b
            else if (nodes(k)%kind == N_ENTITY .and. nodes(k)%ival == 1) then
                x = nodes(k)%a
            else if (nodes(k)%kind == N_CALL_STMT .or. nodes(k)%kind == N_CALL) then
                do j = 1, nkids(k)
                    x = kid(k, j)
                    if (nodes(x)%kind == N_KWARG) x = nodes(x)%a
                    if (x > 0) call note(x)
                end do
                x = 0
                if (nodes(k)%kind == N_CALL_STMT) x = nodes(k)%a
            end if
            if (x <= 0) cycle
            if (nodes(x)%kind == N_NAME) then
                if (index(whole_target_names, '|'//nodes(x)%name//'|') == 0) &
                    whole_target_names = whole_target_names//nodes(x)%name//'|'
            end if
            do while (nodes(x)%kind == N_COMPONENT)
                x = nodes(x)%a
            end do
            call note(x)
        end do
        ! (An entity renamed by a USE is a target under its module's name too.)
        do k = 1, size(nodes)
            if (nodes(k)%kind /= N_USE) cycle
            do j = 1, nkids(k)
                x = kid(k, j)
                if (nodes(x)%a <= 0) cycle
                if (index(ptr_target_names, '|'//nodes(x)%name//'|') > 0) call note(nodes(x)%a)
            end do
        end do
    contains
        subroutine note(n)
            integer, value :: n
            if (nodes(n)%kind /= N_NAME) return
            if (index(ptr_target_names, '|'//nodes(n)%name//'|') > 0) return
            ptr_target_names = ptr_target_names//nodes(n)%name//'|'
        end subroutine note
    end subroutine note_ptr_targets

    !> At the end of a specification part: a type that a POINTER component
    !> named before its definition must have been defined in it.
    module subroutine check_forward_types()
        integer :: k
        do k = 1, nfwd
            if (fwd_scopes(k) == cur_scope) call error_at(fwd_nodes(k), '"'//fwd_names(k)%s//'" is not a derived type')
        end do
    end subroutine check_forward_types

    !> The pointers of the unit being compiled initialized with targets,
    !> associated here, at the end of its specification part: in a procedure,
    !> on its first call only (they are SAVEd), as a hidden SAVEd flag
    !> records.
    module subroutine flush_ptr_inits()
        integer :: k, ifn, arm, cond, flag, asg, tru
        do k = 1, npinit
            if (pinit_done(k) .or. pinit_mod(k)) cycle
            pinit_done(k) = .true.
            if (cur_proc == 0) then
                call gen_stmt(ptr_init_stmt(pinit_e(k)))
                cycle
            end if
            call check_saved_target(pinit_e(k))
            nhidden = nhidden + 1
            flag = add_symbol('$pinit'//int_str(int(nhidden, kind=i8)), TY_L, &
                              new_slot(BANK_LOGICAL, '', .true., lval=.false.), .false.)
            ifn = new_node(N_IF, nodes(pinit_e(k))%line, nodes(pinit_e(k))%col)
            arm = new_node(N_ARM, nodes(pinit_e(k))%line, nodes(pinit_e(k))%col)
            cond = new_node(N_UNARY, nodes(pinit_e(k))%line, nodes(pinit_e(k))%col)
            nodes(cond)%op = OP_NOT
            call set_a(cond, new_node(N_NAME, nodes(pinit_e(k))%line, nodes(pinit_e(k))%col))
            nodes(nodes(cond)%a)%name = syms(flag)%name
            nodes(arm)%a = cond
            call add_kid(arm, ptr_init_stmt(pinit_e(k)))
            asg = new_node(N_ASSIGN, nodes(pinit_e(k))%line, nodes(pinit_e(k))%col)
            call set_a(asg, new_node(N_NAME, nodes(pinit_e(k))%line, nodes(pinit_e(k))%col))
            nodes(nodes(asg)%a)%name = syms(flag)%name
            tru = new_node(N_LOGIC, nodes(pinit_e(k))%line, nodes(pinit_e(k))%col)
            nodes(tru)%ival = 1
            nodes(tru)%name = ''
            nodes(asg)%b = tru
            call add_kid(arm, asg)
            call add_kid(ifn, arm)
            call gen_stmt(ifn)
        end do
        call component_targets(.false.)
    end subroutine flush_ptr_inits

    !> The POINTER components initialized with targets of the variables of
    !> modules (mods), or of the unit being compiled: associated (see pcomp_dst).
    subroutine component_targets(mods)
        logical, intent(in) :: mods
        integer :: k, pc
        if (.not. allocated(pcomp_dst)) return
        do k = 1, size(pcomp_dst)
            if (pcomp_done(k) .or. (pcomp_mod(k) .neqv. mods)) cycle
            if (.not. mods .and. pcomp_unit(k) /= unit_scope) cycle
            pcomp_done(k) = .true.
            pc = emit(OP_PASSOC, pcomp_dst(k), pcomp_src(k), 0, 0, 0, at_line, at_col)
        end do
    end subroutine component_targets

    !> The pointers of modules initialized with targets: associated at the
    !> start of the main program, each in its module's scope.
    module subroutine module_ptr_inits()
        integer :: k, saved
        saved = cur_scope
        ! (First the objects of TARGET variables held in a heap, which
        ! the pointers may point to.)
        do k = 1, nhtarget
            cur_scope = htarget_sc(k)
            call heap_new(name_node_of(lookup(htarget_names(k)%s//'$h')), htarget_dt(k))
        end do
        nhtarget = 0
        do k = 1, npinit
            if (pinit_done(k) .or. .not. pinit_mod(k)) cycle
            pinit_done(k) = .true.
            cur_scope = pinit_sc(k)
            call gen_stmt(ptr_init_stmt(pinit_e(k)))
        end do
        cur_scope = saved
        call component_targets(.true.)
    end subroutine module_ptr_inits

    !> The target of pointer entity e, initialized in a procedure: a variable
    !> of the procedure must be SAVEd (by SAVE, or an initial value).
    subroutine check_saved_target(e)
        integer, value :: e
        integer :: x, f, j, d, q
        x = nodes(e)%a
        do while (nodes(x)%kind == N_COMPONENT .or. (nodes(x)%kind == N_CALL .and. nodes(x)%a /= 0))
            x = nodes(x)%a
        end do
        if (nodes(x)%kind /= N_NAME .and. nodes(x)%kind /= N_CALL) return
        f = procs(cur_proc)%node
        if (nodes(f)%a /= 0) then
            ! (A dummy argument is not SAVEd.)
            do j = 1, nkids(nodes(f)%a)
                if (nodes(kid(nodes(f)%a, j))%name == nodes(x)%name) call bad()
            end do
        end if
        do j = 1, nkids(f)
            d = kid(f, j)
            if (nodes(d)%kind /= N_DECL) cycle
            do q = 1, nkids(d)
                if (nodes(kid(d, q))%name /= nodes(x)%name) cycle
                if (iand(nodes(d)%ival, int(DECL_SAVE + DECL_PARAMETER, kind=i8)) /= 0) return
                if (nodes(kid(d, q))%a /= 0) return
                call bad()
            end do
        end do
    contains
        subroutine bad()
            call error_at(nodes(e)%a, 'the target "'//nodes(x)%name//'" of the initial value of pointer "'// &
                          nodes(e)%name//'" must be SAVEd')
        end subroutine bad
    end subroutine check_saved_target

    !> p => t, for entity e (p) declared with initializer => t.
    integer function ptr_init_stmt(e) result(pa)
        integer, value :: e
        pa = new_node(N_PTR_ASSIGN, nodes(e)%line, nodes(e)%col)
        call set_a(pa, new_node(N_NAME, nodes(e)%line, nodes(e)%col))
        nodes(nodes(pa)%a)%name = nodes(e)%name
        nodes(pa)%b = nodes(e)%a
    end function ptr_init_stmt

    !> Module m: in the first pass (bodies false) its specification part
    !> (declarations, types, interfaces, USE, accessibility) and the signatures
    !> of its procedures; in the second, the bodies of its procedures.
    module subroutine compile_module(m, bodies)
        integer, value :: m
        logical, intent(in) :: bodies
        integer :: i, s, sc, first_fn
        type(module_t), allocatable :: tmp(:)
        logical :: seen_decl, default_private, seen_default
        if (bodies) then
            do i = 1, nmods
                if (mods(i)%name == nodes(m)%name) sc = mods(i)%scope
            end do
            do i = 1, nkids(m)
                if (nodes(kid(m, i))%kind /= N_FUNCTION) cycle
                cur_scope = sc
                unit_scope = sc
                native_cur = native_index(nodes(m)%name)
                call compile_function(find_proc(kid(m, i)))
                native_cur = 0
            end do
            cur_scope = sc
            unit_scope = sc
            return
        end if
        do i = 1, nmods
            if (mods(i)%name == nodes(m)%name) call error_at(m, 'module "'//nodes(m)%name//'" is defined twice')
        end do
        call locate(m)
        sc = push_scope(ext_scope)
        cur_scope = sc
        unit_scope = sc
        cur_proc = 0
        if (nmods == size(mods)) then
            allocate (tmp(2*size(mods)))
            tmp(1:nmods) = mods(1:nmods)
            call move_alloc(tmp, mods)
        end if
        nmods = nmods + 1
        mods(nmods)%name = nodes(m)%name
        mods(nmods)%scope = sc
        seen_decl = .false.
        default_private = .false.
        seen_default = .false.
        in_module = .true.
        first_fn = nkids(m) + 1
        do i = 1, nkids(m)
            s = kid(m, i)
            call locate(s)
            select case (nodes(s)%kind)
            case (N_USE)
                if (seen_decl) call error('USE statements must come first')
                call import_use(s)
            case (N_ACCESS)
                seen_decl = .true.
                if (nkids(s) == 0) then
                    if (seen_default) call error('the default accessibility of the module is given twice')
                    seen_default = .true.
                    default_private = nodes(s)%ival == 1
                end if
            case (N_IMPLICIT_NONE)
                if (iand(int(nodes(s)%ival), IMPLICIT_MAP) /= 0) then
                    if (scopes(sc)%none_stated) call implicit_none_stmt(s, sc)
                    if (seen_decl) call error('IMPLICIT statements must come before other declarations')
                    call implicit_none_stmt(s, sc)
                    cycle
                end if
                if (seen_decl) call error('IMPLICIT NONE must come before other declarations')
                call implicit_none_stmt(s, sc)
                seen_decl = .true.
            case (N_TYPEDEF)
                seen_decl = .true.
                call compile_typedef(s)
            case (N_ENUM_TYPE)
                seen_decl = .true.
                call compile_enum_type(s)
            case (N_ATTR)
                ! (INTRINSIC, the only one kept.)
                seen_decl = .true.
                call intrinsic_stmt(s)
            case (N_DECL)
                seen_decl = .true.
                decl_in_module = .true.
                call declare(s)
                decl_in_module = .false.
                call note_ptr_inits(s, .true.)
            case (N_DATA)
                call gen_data(s)
            case (N_EQUIV)
                call locate(s)
                call error('EQUIVALENCE of module variables is not supported yet')
            case (N_COMMON)
                call locate(s)
                call error('COMMON statements in a module are not supported yet')
            case (N_NAMELIST)
                call declare_namelist(s)
            case (N_INTERFACE)
                call declare_interface(s)
            case (N_FUNCTION)
                first_fn = i
                exit
            case default
                call error('executable statements are not allowed in a module')
            end select
        end do
        in_module = .false.
        ! Signatures first, so that the functions may call each other in any order.
        call check_forward_types()
        do i = first_fn, nkids(m)
            call declare_function(kid(m, i), sc)
        end do
        call resolve_access(m, sc, first_fn - 1, default_private)
        if (native_index(nodes(m)%name) > 0) then
            call check_native_module(m, sc)
        else if (native_probe) then
            call check_probe_module(m, sc)
        end if
        cur_scope = sc
        unit_scope = sc
    end subroutine compile_module

    ! ------------------------------------------------------------ native modules
    !> Called before compiling: module name is native, with the text of its
    !> library before and after the wrappers.
    module subroutine add_native_module(name, head, tail)
        character(*), intent(in) :: name, head, tail
        type(native_mod_t), allocatable :: tmp(:)
        integer :: n
        if (.not. allocated(native_mods)) allocate (native_mods(0))
        n = size(native_mods)
        allocate (tmp(n + 1))
        tmp(1:n) = native_mods
        tmp(n + 1)%name = name
        tmp(n + 1)%head = head
        tmp(n + 1)%tail = tail
        tmp(n + 1)%wrappers = ''
        tmp(n + 1)%libmod = name
        tmp(n + 1)%flags = ''
        allocate (tmp(n + 1)%specs(0), tmp(n + 1)%calls(0), tmp(n + 1)%wtext(0), tmp(n + 1)%wpid(0))
        call move_alloc(tmp, native_mods)
    end subroutine add_native_module

    !> Native module name stands for a module of a gfortran module file: its
    !> library's source is a module that uses the real one and holds the
    !> wrappers, which call each procedure (specs) by its name there (calls).
    module subroutine native_external(name, flags, specs, calls)
        character(*), intent(in) :: name, flags
        type(name_t), intent(in) :: specs(:), calls(:)
        integer :: k
        character(:), allocatable :: nl
        nl = new_line('a')
        k = native_index(name)
        if (k == 0) return
        native_mods(k)%libmod = 'sfortx_'//name
        native_mods(k)%head = 'module sfortx_'//name//nl//'    use '//name//nl//'    implicit none'//nl//'contains'//nl
        native_mods(k)%tail = 'end module sfortx_'//name//nl
        native_mods(k)%flags = flags
        native_mods(k)%specs = specs
        native_mods(k)%calls = calls
    end subroutine native_external

    module integer function native_index(name) result(k)
        character(*), intent(in) :: name
        if (allocated(native_mods)) then
            do k = 1, size(native_mods)
                if (native_mods(k)%name == name) return
            end do
        end if
        k = 0
    end function native_index

    !> A native module may not have variables: the library would have its own.
    module subroutine check_native_module(m, sc)
        integer, value :: m, sc
        integer :: id
        do id = 1, nsyms
            if (syms(id)%scope /= sc) cycle
            if (syms(id)%is_param .or. syms(id)%is_type .or. syms(id)%proc > 0 .or. syms(id)%gen > 0) cycle
            if (syms(id)%slot == 0 .and. syms(id)%arr == 0) cycle
            if (syms(id)%name(1:1) == '$') cycle
            call error_at(m, 'native module "'//nodes(m)%name//'" cannot have variables, such as "'// &
                          syms(id)%name//'" (its library would keep its own copy)')
        end do
    end subroutine check_native_module

    !> `--native-probe`: a module that is not native may not have variables
    !> either, since a native procedure using it would see the library's own
    !> copy of them.
    module subroutine check_probe_module(m, sc)
        integer, value :: m, sc
        integer :: id
        do id = 1, nsyms
            if (syms(id)%scope /= sc) cycle
            if (syms(id)%is_param .or. syms(id)%is_type .or. syms(id)%proc > 0 .or. syms(id)%gen > 0) cycle
            if (syms(id)%slot == 0 .and. syms(id)%arr == 0) cycle
            if (syms(id)%name(1:1) == '$') cycle
            call error_at(m, 'module "'//nodes(m)%name//'" has variables, such as "'//syms(id)%name// &
                          '", so the procedures are not built natively')
        end do
    end subroutine check_probe_module

    !> The libraries' sources, once every procedure has its wrapper.
    module subroutine finish_native()
        integer :: k, i, j
        logical, allocatable :: called(:), keep(:)
        if (.not. allocated(native_mods)) return
        ! The procedures the program calls (the targets of its calls), whose
        ! wrappers the libraries of module files get.
        allocate (called(prog%nc + 1), keep(max(prog%nnative, 1)))
        called = .false.
        do i = 1, prog%nc
            if (prog%op(i) == OP_CALL) then
                if (prog%a(i) >= 1 .and. prog%a(i) <= prog%nc) called(prog%a(i)) = .true.
            end if
        end do
        keep = .true.
        do k = 1, size(native_mods)
            if (native_mods(k)%libmod == native_mods(k)%name) cycle
            do j = 1, size(native_mods(k)%wpid)
                if (procs(native_mods(k)%wpid(j))%entry < 1 .or. procs(native_mods(k)%wpid(j))%entry > prog%nc) cycle
                if (.not. called(procs(native_mods(k)%wpid(j))%entry)) cycle
                native_mods(k)%wrappers = native_mods(k)%wrappers//native_mods(k)%wtext(j)%s
            end do
            do i = 1, prog%nnative
                if (prog%natives(i)%lib /= k) cycle
                keep(i) = index(native_mods(k)%wrappers, 'subroutine '//prog%natives(i)%symbol//'(') > 0
            end do
        end do
        prog%nlibs = size(native_mods)
        allocate (prog%libs(prog%nlibs))
        do k = 1, prog%nlibs
            prog%libs(k)%name = native_mods(k)%name
            prog%libs(k)%source = with_public(native_mods(k)%head, k)//native_mods(k)%wrappers//native_mods(k)%tail
            prog%libs(k)%flags = native_mods(k)%flags
        end do
    contains
        !> The wrappers must be PUBLIC: in a module whose default is PRIVATE,
        !> gfortran gives private procedures hidden visibility on ELF systems,
        !> so the library would not export them even with BIND(C). So a PUBLIC
        !> statement naming them goes before the native module's CONTAINS
        !> (the module's own, not that of a type definition).
        function with_public(text, lib) result(r)
            character(*), intent(in) :: text
            integer, value :: lib
            character(:), allocatable :: r, line, w1, list
            integer :: i, j, start, at, depth
            logical :: found
            list = ''
            do i = 1, prog%nnative
                if (prog%natives(i)%lib /= lib) cycle
                if (.not. keep(i)) cycle
                if (len(list) > 0) list = list//', '
                list = list//prog%natives(i)%symbol
            end do
            r = text
            if (len(list) == 0) return
            ! The native module starts at its MODULE statement, the last one
            ! naming it (the modules before it have other names).
            start = 0
            i = 1
            do while (i <= len(text))
                j = index(text(i:), new_line('a'))
                if (j == 0) j = len(text) - i + 2
                line = lower(trim(adjustl(text(i:i + j - 2))))
                if (first_two(line) == 'module '//native_mods(lib)%libmod) start = i
                i = i + j
            end do
            if (start == 0) return
            found = .false.
            depth = 0
            i = start
            do while (i <= len(text))
                j = index(text(i:), new_line('a'))
                if (j == 0) j = len(text) - i + 2
                line = lower(trim(adjustl(text(i:i + j - 2))))
                w1 = first_word(line)
                if (w1 == 'type' .and. .not. starts_with(adjustl(line(5:)), '(')) then
                    depth = depth + 1
                else if (w1 == 'endtype' .or. first_two(line) == 'end type') then
                    depth = depth - 1
                else if (w1 == 'contains' .and. depth == 0) then
                    at = i
                    found = .true.
                    exit
                end if
                i = i + j
            end do
            if (.not. found) return
            r = text(1:at - 1)//'    public :: '//list//new_line('a')//text(at:)
        end function with_public

        function first_word(s) result(w)
            character(*), intent(in) :: s
            character(:), allocatable :: w
            integer :: e
            e = scan(s, ' ,:(!')
            if (e == 0) then
                w = s
            else
                w = s(1:e - 1)
            end if
        end function first_word

        !> The first two words of s, separated by one blank.
        function first_two(s) result(w)
            character(*), intent(in) :: s
            character(:), allocatable :: w, rest
            w = first_word(s)
            rest = adjustl(s(len(w) + 1:))
            w = w//' '//first_word(trim(rest))
        end function first_two

        logical function starts_with(s, p)
            character(*), intent(in) :: s, p
            starts_with = len(s) >= len(p)
            if (starts_with) starts_with = s(1:len(p)) == p
        end function starts_with
    end subroutine finish_native

    !> Why procedure pid cannot be called natively, or ''.
    module function native_unsupported(pid) result(why)
        integer, value :: pid
        character(:), allocatable :: why
        integer :: i
        why = ''
        do i = 1, procs(pid)%ono
            if (procs(pid)%odt(i) /= 0) then
                why = 'argument "'//procs(pid)%oname(i)%s//'" is of derived type'
                return
            end if
        end do
        do i = 1, procs(pid)%nd
            if (procs(pid)%dproc(i) > 0) then
                why = 'argument "'//procs(pid)%dname(i)%s//'" is a procedure'
            else if (procs(pid)%dptr_dt(i) > 0 .or. procs(pid)%dany(i) .or. procs(pid)%dty(i) == TY_DT) then
                why = 'argument "'//procs(pid)%dname(i)%s//'" is of derived type'
            else if (procs(pid)%dty(i) == TY_STR) then
                why = 'argument "'//procs(pid)%dname(i)%s//'" is CHARACTER'
            else if (procs(pid)%dalloc(i)) then
                why = 'argument "'//procs(pid)%dname(i)%s//'" is ALLOCATABLE'
            else if (procs(pid)%dpointer(i)) then
                why = 'argument "'//procs(pid)%dname(i)%s//'" is a POINTER'
            end if
            if (len(why) > 0) return
        end do
        if (procs(pid)%is_sub) return
        if (procs(pid)%rty == TY_STR) then
            why = 'its result is CHARACTER'
        else if (procs(pid)%rty == TY_DT) then
            why = 'its result is of derived type'
        else if (procs(pid)%ralloc .or. (procs(pid)%rrank > 0 .and. procs(pid)%rshape == 0)) then
            why = 'its result is an ALLOCATABLE or POINTER array'
        else if (procs(pid)%rpointer) then
            why = 'its result is a POINTER'
        end if
    end function native_unsupported

    !> The body of procedure pid of native module lib: a call of its wrapper,
    !> which is added to the library's source.
    module subroutine gen_native(pid, lib)
        integer, value :: pid, lib
        character(:), allocatable :: why, name
        type(native_t) :: nt
        type(native_t), allocatable :: tmp(:)
        integer :: i, n, pc, msg
        name = procs(pid)%name
        why = native_unsupported(pid)
        if (native_probe) then
            if (len(why) == 0 .and. has_saved(procs(pid)%node)) why = 'it has SAVE variables'
            if (len(why) > 0) call error('procedure "'//name//'" is not built natively: '//why)
        end if
        if (len(why) > 0) then
            msg = new_string('native procedure "'//name//'" cannot be called from sfort: '//why// &
                             ' (not supported yet)')
            pc = emit(OP_NATIVE, 0, 0, msg, 0, 0, at_line, at_col)
            return
        end if
        nt%name = name
        nt%symbol = 'sfort_w_'//name
        nt%lib = lib
        n = procs(pid)%nd
        if (.not. procs(pid)%is_sub) n = n + 1
        allocate (nt%args(n))
        do i = 1, procs(pid)%nd
            nt%args(i)%name = procs(pid)%dname(i)%s
            nt%args(i)%bank = bank_of(procs(pid)%dty(i))
            nt%args(i)%store = procs(pid)%dstore(i)
            nt%args(i)%rank = procs(pid)%drank(i)
            if (procs(pid)%dopt(i)) nt%args(i)%pres = procs(pid)%dpres(i)
            select case (procs(pid)%dintent(i))
            case (INTENT_IN); nt%args(i)%intent = 1
            case (INTENT_OUT); nt%args(i)%intent = 2
            case default; nt%args(i)%intent = 3
            end select
        end do
        if (.not. procs(pid)%is_sub) then
            nt%args(n)%name = procs(pid)%rname
            nt%args(n)%bank = bank_of(procs(pid)%rty)
            nt%args(n)%store = procs(pid)%rstore
            nt%args(n)%rank = procs(pid)%rrank
            nt%args(n)%intent = 2
        end if
        if (.not. allocated(prog%natives)) allocate (prog%natives(0))
        allocate (tmp(prog%nnative + 1))
        tmp(1:prog%nnative) = prog%natives(1:prog%nnative)
        tmp(prog%nnative + 1) = nt
        call move_alloc(tmp, prog%natives)
        prog%nnative = prog%nnative + 1
        pc = emit(OP_NATIVE, 0, prog%nnative, 0, 0, 0, at_line, at_col)
        ! (With the library's index set, for the names its wrappers call.)
        i = native_cur
        native_cur = lib
        if (native_mods(lib)%libmod /= native_mods(lib)%name) then
            ! (In steps: see dir_tree in sf_driver.)
            block
                character(:), allocatable :: w
                w = native_wrapper(pid)
                native_mods(lib)%wtext = [native_mods(lib)%wtext, name_t(w)]
            end block
            native_mods(lib)%wpid = [native_mods(lib)%wpid, pid]
        else
            native_mods(lib)%wrappers = native_mods(lib)%wrappers//native_wrapper(pid)
        end if
        native_cur = i
    end subroutine gen_native

    !> Whether procedure f (or one inside it) declares a SAVE variable, by the
    !> attribute or an initial value.
    recursive logical function has_saved(f) result(yes)
        integer, value :: f
        integer :: j, k, d
        yes = .false.
        if (f == 0) return
        do j = 1, nkids(f)
            d = kid(f, j)
            select case (nodes(d)%kind)
            case (N_DECL)
                if (iand(int(nodes(d)%ival), DECL_PARAMETER) /= 0) cycle
                if (iand(int(nodes(d)%ival), DECL_SAVE) /= 0) yes = .true.
                do k = 1, nkids(d)
                    if (nodes(kid(d, k))%kind == N_ENTITY .and. nodes(kid(d, k))%a /= 0) yes = .true.
                end do
            case (N_CONTAINS, N_FUNCTION)
                yes = has_saved(d)
            end select
            if (yes) return
        end do
    end function has_saved

    !> The wrapper of procedure pid: a BIND(C) subroutine taking the addresses
    !> of sfort's storage of the arguments and result (8-byte INTEGER, REAL and
    !> COMPLEX, default LOGICAL) and the extents of the arrays, converting to
    !> and from the dummies' kinds where they differ. An absent OPTIONAL
    !> argument has a null address, which gives a disassociated pointer or an
    !> unallocated variable, so it is absent in the call too.
    module function native_wrapper(pid) result(w)
        integer, value :: pid
        character(:), allocatable :: w, call_args, decl, setup, back, p, v, shp, name, nl, callee
        integer :: i, n, r, o, ty, intent
        logical :: conv, is_result
        nl = new_line('a')
        name = procs(pid)%name
        ! (A procedure of a gfortran module file: called by its generic
        ! name when the specific one is private there.)
        callee = name
        if (native_cur > 0) then
            do i = 1, size(native_mods(native_cur)%specs)
                if (native_mods(native_cur)%specs(i)%s == name) callee = native_mods(native_cur)%calls(i)%s
            end do
        end if
        decl = ''
        setup = ''
        back = ''
        call_args = ''
        n = procs(pid)%nd
        if (.not. procs(pid)%is_sub) n = n + 1
        o = 1
        do i = 1, n
            is_result = i > procs(pid)%nd
            if (is_result) then
                ty = procs(pid)%rty
                r = procs(pid)%rrank
                intent = INTENT_OUT
            else
                ty = procs(pid)%dty(i)
                r = procs(pid)%drank(i)
                intent = procs(pid)%dintent(i)
            end if
            p = 'sf_p'//istr(i)
            v = 'sf_v'//istr(i)
            conv = (ty == TY_I4 .or. ty == TY_I1 .or. ty == TY_I2 .or. ty == TY_R4 .or. ty == TY_C4) .and. &
                   .not. is_result
            shp = ''
            if (r > 0) shp = '('//repeat(':,', r - 1)//':)'
            decl = decl//'        '//storage_type(ty)//', pointer :: '//p//shp//nl
            if (conv) decl = decl//'        '//exact_type(ty)//', allocatable :: '//v//shp//nl
            setup = setup//'        nullify ('//p//')'//nl
            setup = setup//'        if (sf_assoc(sf_argv('//istr(i)//'))) then'//nl
            if (r > 0) then
                setup = setup//'            call sf_cfp(sf_argv('//istr(i)//'), '//p//', sf_dims('//istr(o)//':'// &
                        istr(o + r - 1)//'))'//nl
                o = o + r
            else
                setup = setup//'            call sf_cfp(sf_argv('//istr(i)//'), '//p//')'//nl
            end if
            if (conv) setup = setup//'            '//v//' = '//convert_to(ty, p)//nl
            setup = setup//'        end if'//nl
            if (is_result) cycle
            if (len(call_args) > 0) call_args = call_args//', &'//nl//'            '
            if (conv) then
                call_args = call_args//procs(pid)%dname(i)%s//'='//v
                if (intent /= INTENT_IN) back = back//'        if (allocated('//v//')) '//p//' = '//v//nl
            else
                call_args = call_args//procs(pid)%dname(i)%s//'='//p
            end if
        end do
        w = '    subroutine sfort_w_'//name//'(sf_argv, sf_dims) bind(c, name="sfort_w_'//name//'")'//nl// &
            '        use, intrinsic :: iso_c_binding, only: sf_cptr => c_ptr, sf_i64 => c_int64_t, '// &
            'sf_cfp => c_f_pointer, sf_assoc => c_associated'//nl// &
            '        type(sf_cptr), intent(in) :: sf_argv(*)'//nl// &
            '        integer(sf_i64), intent(in) :: sf_dims(*)'//nl//decl//setup
        if (procs(pid)%is_sub) then
            w = w//'        call '//callee//'('//call_args//')'//nl
        else
            w = w//'        sf_p'//istr(n)//' = '//callee//'('//call_args//')'//nl
        end if
        w = w//back//'        flush (6)'//nl//'    end subroutine sfort_w_'//name//nl
    contains
        function istr(k) result(t)
            integer, value :: k
            character(:), allocatable :: t
            t = int_str(int(k, kind=i8))
        end function istr
    end function native_wrapper

    module function storage_type(ty) result(t)
        integer, value :: ty
        character(:), allocatable :: t
        select case (ty)
        case (TY_I4, TY_I8, TY_I1, TY_I2); t = 'integer(8)'
        case (TY_R4, TY_R8); t = 'real(8)'
        case (TY_C4, TY_C8); t = 'complex(8)'
        case default; t = 'logical'
        end select
    end function storage_type

    module function exact_type(ty) result(t)
        integer, value :: ty
        character(:), allocatable :: t
        select case (ty)
        case (TY_I4); t = 'integer(4)'
        case (TY_I1); t = 'integer(1)'
        case (TY_I2); t = 'integer(2)'
        case (TY_R4); t = 'real(4)'
        case default; t = 'complex(4)'
        end select
    end function exact_type

    module function convert_to(ty, x) result(t)
        integer, value :: ty
        character(*), intent(in) :: x
        character(:), allocatable :: t
        select case (ty)
        case (TY_I4); t = 'int('//x//', kind=4)'
        case (TY_I1); t = 'int('//x//', kind=1)'
        case (TY_I2); t = 'int('//x//', kind=2)'
        case (TY_R4); t = 'real('//x//', kind=4)'
        case default; t = 'cmplx('//x//', kind=4)'
        end select
    end function convert_to


    !> Apply the PUBLIC and PRIVATE statements among the first nspec
    !> statements of module m to the entities of its scope sc.
    module subroutine resolve_access(m, sc, nspec, default_private)
        integer, value :: m, sc, nspec
        logical, intent(in) :: default_private
        integer :: i, j, s, id, want, saved
        do id = 1, nsyms
            if (syms(id)%scope == sc) syms(id)%is_private = default_private
        end do
        do id = 1, nsyms
            if (syms(id)%scope /= sc .or. syms(id)%access == 0) cycle
            syms(id)%is_private = syms(id)%access == 2
        end do
        do i = 1, nspec
            s = kid(m, i)
            if (nodes(s)%kind /= N_ACCESS) cycle
            want = merge(2, 1, nodes(s)%ival == 1)
            do j = 1, nkids(s)
                call locate(kid(s, j))
                id = find_in_scope(sc, nodes(kid(s, j))%name)
                ! (A defined operator or assignment the module does not define:
                ! nothing to make PUBLIC or PRIVATE. gfortran accepts it silently;
                ! a warning, since it is likely a mistake.)
                if (id == 0 .and. (index(nodes(kid(s, j))%name, 'operator(') == 1 .or. &
                                   index(nodes(kid(s, j))%name, 'assignment(') == 1)) then
                    call warn(nodes(kid(s, j))%line, nodes(kid(s, j))%col, '"'//nodes(kid(s, j))%name//'" in a '// &
                              trim(merge('PRIVATE', 'PUBLIC ', want == 2))//' statement is not defined in module "'// &
                              nodes(m)%name//'"')
                    cycle
                end if
                ! (An intrinsic procedure the module names in an INTRINSIC
                ! statement: an entity of the module that stands for it.)
                if (id == 0 .and. intrinsic_here(nodes(kid(s, j))%name)) then
                    saved = cur_scope
                    cur_scope = sc
                    id = add_symbol(nodes(kid(s, j))%name, TY_NONE, 0, .false.)
                    syms(id)%intrinsic_name = .true.
                    cur_scope = saved
                end if
                ! (Otherwise, with implicit typing, a variable of the module of
                ! its implicit type.)
                if (id == 0 .and. .not. scopes(sc)%implicit_none) then
                    saved = cur_scope
                    cur_scope = sc
                    id = add_symbol(nodes(kid(s, j))%name, implicit_type(nodes(kid(s, j))%name), &
                                    new_slot(bank_of(implicit_type(nodes(kid(s, j))%name)), nodes(kid(s, j))%name, &
                                             .false.), .false.)
                    cur_scope = saved
                end if
                if (id == 0) call error('"'//nodes(kid(s, j))%name//'" in a '// &
                                        trim(merge('PRIVATE', 'PUBLIC ', want == 2))// &
                                        ' statement is not an entity of module "'//nodes(m)%name//'"')
                if (syms(id)%access /= 0 .and. syms(id)%access /= want) &
                    call error('"'//syms(id)%name//'" is declared both PUBLIC and PRIVATE')
                syms(id)%access = want
                syms(id)%is_private = want == 2
            end do
        end do
        ! (A hidden symbol of an entity, such as the handle name$h of a TARGET
        ! variable held in a heap, is as accessible as the entity.)
        do id = 1, nsyms
            if (syms(id)%scope /= sc) cycle
            j = index(syms(id)%name, '$')
            if (j <= 1) cycle
            i = find_in_scope(sc, syms(id)%name(1:j - 1))
            if (i > 0) syms(id)%is_private = syms(i)%is_private
        end do
    contains
        !> Whether name is in an INTRINSIC statement of the module.
        logical function intrinsic_here(name) result(yes)
            character(*), intent(in) :: name
            integer :: q, r, j2
            yes = .false.
            do q = 1, nspec
                r = kid(m, q)
                if (nodes(r)%kind /= N_ATTR) cycle
                if (nodes(r)%name /= 'intrinsic') cycle
                do j2 = 1, nkids(r)
                    if (nodes(kid(r, j2))%name == name) yes = .true.
                end do
            end do
        end function intrinsic_here
    end subroutine resolve_access

    module logical function in_module_scope(sc)
        integer, value :: sc
        integer :: i
        in_module_scope = .false.
        do i = 1, nmods
            if (mods(i)%scope == sc) in_module_scope = .true.
        end do
    end function in_module_scope

    module integer function find_proc(node) result(pid)
        integer, value :: node
        ! (Not one declared ahead from it, which the procedure replaces: see
        ! forward_external.)
        do pid = 1, nprocs
            if (procs(pid)%node == node .and. .not. procs(pid)%fwd_iface) return
        end do
        pid = 0
    end function find_proc

    module integer function find_in_scope(sc, name) result(id)
        integer, value :: sc
        character(*), intent(in) :: name
        id = find_symbol(sc, name, .true.)
    end function find_in_scope

    !> `USE`: make the module's entities (or those listed in ONLY) visible in the
    !> current scope, under their local names.
    module subroutine import_use(u)
        integer, value :: u
        integer :: msc, i, j, k, id
        character(:), allocatable :: mname, local, remote
        mname = nodes(u)%name
        msc = 0
        do i = 1, nmods
            if (mods(i)%name == mname) msc = mods(i)%scope
        end do
        if (nodes(u)%op == 1 .or. (msc == 0 .and. (mname == 'iso_fortran_env' .or. mname == 'ieee_arithmetic' .or. &
                                                    mname == 'iso_c_binding'))) then
            if (std_level > 0) call std_require(2003, 'intrinsic module '//upper(mname), nodes(u)%line, nodes(u)%col)
            select case (mname)
            case ('iso_fortran_env')
                msc = intrinsic_env()
            case ('iso_c_binding')
                msc = intrinsic_cbind()
            case ('ieee_arithmetic')
                msc = intrinsic_ieee()
            case ('ieee_exceptions', 'ieee_features')
                call error('intrinsic module "'//mname//'" is not supported yet')
            case default
                call error('intrinsic module "'//mname//'" is not supported; only ISO_FORTRAN_ENV, '// &
                           'ISO_C_BINDING and IEEE_ARITHMETIC are')
            end select
        end if
        if (msc == 0) call error('module "'//mname//'" is not defined; a module must come before its use')
        if (nodes(u)%ival == 1) then
            do k = 1, nkids(u)
                j = kid(u, k)
                local = nodes(j)%name
                remote = local
                if (nodes(j)%a /= 0) remote = nodes(nodes(j)%a)%name
                id = find_in_scope(msc, remote)
                if (id == 0) call error_at(j, 'module "'//mname//'" has no entity named "'//remote//'"')
                if (syms(id)%is_private) call error_at(j, '"'//remote//'" is PRIVATE in module "'//mname//'"')
                call import_symbol(id, local)
            end do
        else
            do k = 1, nkids(u)
                j = kid(u, k)
                id = find_in_scope(msc, nodes(nodes(j)%a)%name)
                if (id == 0) &
                    call error_at(j, 'module "'//mname//'" has no entity named "'//nodes(nodes(j)%a)%name//'"')
                if (syms(id)%is_private) &
                    call error_at(j, '"'//nodes(nodes(j)%a)%name//'" is PRIVATE in module "'//mname//'"')
            end do
            do id = 1, nsyms
                if (syms(id)%scope /= msc) cycle
                if (syms(id)%is_private) cycle
                ! Components come with their structure; hidden names stay hidden,
                ! or come with their entity (name$h).
                if (index(syms(id)%name, '%') > 0 .or. syms(id)%name(1:1) == '$') cycle
                if (index(syms(id)%name, '$') > 1) then
                    if (find_in_scope(msc, syms(id)%name(1:index(syms(id)%name, '$') - 1)) > 0) cycle
                end if
                local = syms(id)%name
                do k = 1, nkids(u)
                    j = kid(u, k)
                    if (nodes(nodes(j)%a)%name == syms(id)%name) local = nodes(j)%name
                end do
                call import_symbol(id, local)
            end do
        end if
    end subroutine import_use

    !> Make symbol id (of a module) visible in the current scope as local (USE,
    !> with renaming): a copy of the symbol, merging generic interfaces of the
    !> same name from different modules; a structure variable brings its
    !> leaves with it.
    module recursive subroutine import_symbol(id, local)
        integer, value :: id
        character(*), intent(in) :: local
        type(sym_t) :: s0
        integer :: old, nid, m, lid, n0
        s0 = syms(id)
        old = find_in_scope(cur_scope, local)
        if (old > 0) then
            ! OPERATOR(==) and (/=) of IEEE_ARITHMETIC beside generics of the same name.
            if (s0%ieee > 0 .and. s0%gen == 0 .and. index(s0%name, 'operator(') == 1) return
            if (syms(old)%ieee > 0 .and. syms(old)%gen == 0 .and. s0%gen > 0 .and. &
                index(local, 'operator(') == 1) then
                syms(old)%gen = s0%gen
                return
            end if
            if (syms(old)%gen > 0 .and. s0%gen > 0) then
                ! The same generic name from two modules: one generic with both.
                if (syms(old)%gen /= s0%gen) syms(old)%gen = merged_generic(syms(old)%gen, s0%gen, local)
                return
            end if
            if (syms(old)%proc == s0%proc .and. syms(old)%slot == s0%slot .and. syms(old)%arr == s0%arr .and. &
                syms(old)%dt == s0%dt .and. (syms(old)%is_type .eqv. s0%is_type) .and. &
                syms(old)%enum == s0%enum .and. syms(old)%ieee == s0%ieee .and. &
                syms(old)%pdt_node == s0%pdt_node) return
            ! (Two entities of one name from two modules: allowed, unless the
            ! name is referenced.)
            syms(old)%ambiguous = .true.
            return
        end if
        nid = add_symbol(local, s0%ty, s0%slot, s0%is_param)
        syms(nid)%rank = s0%rank
        syms(nid)%arr = s0%arr
        syms(nid)%ambiguous = s0%ambiguous
        syms(nid)%is_alloc = s0%is_alloc
        syms(nid)%proc = s0%proc
        syms(nid)%dt = s0%dt
        syms(nid)%is_type = s0%is_type
        syms(nid)%enum = s0%enum
        syms(nid)%ieee = s0%ieee
        ! (An intrinsic procedure the module makes PUBLIC: still the intrinsic.)
        syms(nid)%intrinsic_name = s0%intrinsic_name
        syms(nid)%alloc_scalar = s0%alloc_scalar
        syms(nid)%contiguous = s0%contiguous
        syms(nid)%is_global = s0%is_global
        syms(nid)%cdeferred = s0%cdeferred
        syms(nid)%coshape = s0%coshape
        syms(nid)%nml = s0%nml
        syms(nid)%nml_scope = s0%nml_scope
        syms(nid)%is_protected = s0%protected_decl .or. s0%is_protected
        syms(nid)%gen = s0%gen
        ! (An external procedure with an interface block in the module.)
        syms(nid)%iface = s0%iface
        syms(nid)%is_pointer = s0%is_pointer
        syms(nid)%ptr_scalar = s0%ptr_scalar
        syms(nid)%is_target = s0%is_target
        syms(nid)%ptr_dt = s0%ptr_dt
        syms(nid)%is_class = s0%is_class
        syms(nid)%is_any = s0%is_any
        syms(nid)%pslot = s0%pslot
        syms(nid)%ragged = s0%ragged
        syms(nid)%box_rank = s0%box_rank
        syms(nid)%box_scalar = s0%box_scalar
        syms(nid)%box_own = s0%box_own
        syms(nid)%box_any = s0%box_any
        syms(nid)%box_ptr_dt = s0%box_ptr_dt
        syms(nid)%box_hdt = s0%box_hdt
        syms(nid)%box_class = s0%box_class
        syms(nid)%own_handles = s0%own_handles
        syms(nid)%pdt_node = s0%pdt_node
        syms(nid)%pdt_scope = s0%pdt_scope
        syms(nid)%box_ty = s0%box_ty
        syms(nid)%box_clen = s0%box_clen
        ! An entity brings its hidden symbols (such as the handle name$h of a
        ! TARGET variable held in a heap), under the local name.
        if (index(s0%name, '$') == 0) then
            n0 = nsyms
            do lid = 1, n0
                if (syms(lid)%scope /= s0%scope) cycle
                if (index(syms(lid)%name, s0%name//'$') /= 1) cycle
                if (find_in_scope(cur_scope, local//syms(lid)%name(len(s0%name) + 1:)) > 0) cycle
                call import_symbol(lid, local//syms(lid)%name(len(s0%name) + 1:))
            end do
        end if
        ! A structure variable brings its components, under the local name,
        ! and the symbols of its ALLOCATABLE array components of derived type.
        if (s0%ty == TY_DT .and. .not. s0%is_type .and. s0%proc == 0) then
            do m = 1, dtypes(s0%dt)%nleaf
                lid = find_in_scope(s0%scope, s0%name//'%'//dtypes(s0%dt)%leaves(m)%path)
                if (lid > 0) call import_symbol(lid, local//'%'//dtypes(s0%dt)%leaves(m)%path)
            end do
            n0 = nsyms
            do lid = 1, n0
                if (syms(lid)%scope /= s0%scope .or. syms(lid)%ty /= TY_DT) cycle
                if (index(syms(lid)%name, s0%name//'%') /= 1) cycle
                if (find_in_scope(cur_scope, local//syms(lid)%name(len(s0%name) + 1:)) > 0) cycle
                call import_symbol(lid, local//syms(lid)%name(len(s0%name) + 1:))
            end do
        end if
    end subroutine import_symbol

    !> The intrinsic module ISO_FORTRAN_ENV, created on first use.
    module integer function intrinsic_env() result(sc)
        integer :: saved, cid
        if (env_scope == 0) then
            saved = cur_scope
            env_scope = push_scope(0)
            cur_scope = env_scope
            call constant('int8', 1); call constant('int16', 2)
            call constant('int32', 4); call constant('int64', 8)
            call constant('real32', 4); call constant('real64', 8)
            call constant('real128', 16)
            call constant('input_unit', 5); call constant('output_unit', 6); call constant('error_unit', 0)
            call constant('iostat_end', -1); call constant('iostat_eor', -2)
            ! (Storage units in bits, gfortran's values.)
            call constant('character_storage_size', 8); call constant('numeric_storage_size', 32)
            call constant('file_storage_size', 8)
            call constant('logical8', 1); call constant('logical16', 2)
            call constant('logical32', 4); call constant('logical64', 8)
            call constant('real16', -2)
            ! (F2008: the kinds of each type that sfort has.)
            call kind_array('integer_kinds', [1, 2, 4, 8])
            call kind_array('real_kinds', [4, 8, 16])
            call kind_array('logical_kinds', [1, 2, 4, 8])
            call kind_array('character_kinds', [1, 4])
            ! (Coarrays: gfortran's values.)
            call constant('stat_failed_image', 6001); call constant('stat_stopped_image', 6000)
            call constant('stat_locked', 1); call constant('stat_locked_other_image', 2)
            call constant('stat_unlocked', 0)
            ! LOCK_TYPE and EVENT_TYPE: a lock's state (1 locked) and an
            ! event's count, in a component of each.
            call caf_type('lock_type')
            call caf_type('event_type')
            ! COMPILER_VERSION() and COMPILER_OPTIONS(): calls become those
            ! of hidden intrinsics (ieee_resolve).
            cid = add_symbol('compiler_version', TY_STR, 0, .false.)
            syms(cid)%ieee = -100
            cid = add_symbol('compiler_options', TY_STR, 0, .false.)
            syms(cid)%ieee = -101
            ! PROCEDURE_NAME, SOURCE_FILE and SOURCE_LINE (F2028): calls
            ! become their values (env_source_ref).
            if (std_level == 0 .or. std_level >= 2028) then
                cid = add_symbol('procedure_name', TY_STR, 0, .false.)
                syms(cid)%ieee = -102
                cid = add_symbol('source_file', TY_STR, 0, .false.)
                syms(cid)%ieee = -103
                cid = add_symbol('source_line', TY_I4, 0, .false.)
                syms(cid)%ieee = -104
            end if
            cur_scope = saved
        end if
        sc = env_scope
    contains
        subroutine caf_type(name)
            character(*), intent(in) :: name
            integer :: td, dc, en, k, z
            td = new_node(N_TYPEDEF, 1, 1)
            nodes(td)%name = name
            dc = new_node(N_DECL, 1, 1)
            nodes(dc)%op = BASE_INTEGER
            k = new_node(N_INT, 1, 1)
            nodes(k)%name = '8'
            nodes(dc)%a = k
            en = new_node(N_ENTITY, 1, 1)
            nodes(en)%name = 'sfort_state'
            z = new_node(N_INT, 1, 1)
            nodes(z)%name = '0'
            nodes(en)%a = z
            call add_kid(dc, en)
            call add_kid(td, dc)
            call compile_typedef(td)
        end subroutine caf_type

        subroutine constant(name, value)
            character(*), intent(in) :: name
            integer, value :: value
            integer :: cid
            cid = add_symbol(name, TY_I4, new_slot(BANK_INT, name, .true., ival=int(value, kind=i8)), .true.)
        end subroutine constant

        !> A named constant INTEGER array of rank 1: integer, parameter ::
        !> name(size(values)) = [values].
        subroutine kind_array(name, values)
            character(*), intent(in) :: name
            integer, intent(in) :: values(:)
            integer :: dc, en, sh, ac, q, v
            dc = new_node(N_DECL, 1, 1)
            nodes(dc)%op = BASE_INTEGER
            nodes(dc)%ival = DECL_PARAMETER
            en = new_node(N_ENTITY, 1, 1)
            nodes(en)%name = name
            sh = new_node(N_SHAPE, 1, 1)
            v = new_node(N_INT, 1, 1)
            nodes(v)%name = int_str(int(size(values), kind=i8))
            call add_kid(sh, v)
            call set_b(en, sh)
            ac = new_node(N_ARRAY_CONS, 1, 1)
            do q = 1, size(values)
                v = new_node(N_INT, 1, 1)
                nodes(v)%name = int_str(int(values(q), kind=i8))
                call add_kid(ac, v)
            end do
            call set_a(en, ac)
            call add_kid(dc, en)
            call declare(dc)
        end subroutine kind_array
    end function intrinsic_env

    !> The intrinsic module ISO_C_BINDING, created on first use: the kinds of
    !> the C types and the special characters, with gfortran's values (on this
    !> system: C_LONG is 4 on Windows, 8 elsewhere), C_SIZEOF, and C pointers
    !> into sfort's own storage (C_PTR, C_LOC, C_F_POINTER, ...).
    module integer function intrinsic_cbind() result(sc)
        ! (The fast kinds as the C library of this system has them: 8, 8 for
        ! int_fast16_t and int_fast32_t on Linux, 2, 4 on Windows; long double
        ! 10 on x86-64, 8 on ARM macOS.)
        use, intrinsic :: iso_c_binding, only: host_fast16 => c_int_fast16_t, host_fast32 => c_int_fast32_t, &
            host_long_double => c_long_double
        integer :: saved, k, sid
        if (cbind_scope == 0) then
            saved = cur_scope
            cbind_scope = push_scope(0)
            cur_scope = cbind_scope
            call constant('c_int', 4); call constant('c_short', 2)
            call constant('c_long', merge(4, 8, windows_host()))
            call constant('c_long_long', 8); call constant('c_signed_char', 1)
            call constant('c_size_t', 8); call constant('c_intmax_t', 8)
            call constant('c_intptr_t', 8); call constant('c_ptrdiff_t', 8)
            call constant('c_int8_t', 1); call constant('c_int16_t', 2)
            call constant('c_int32_t', 4); call constant('c_int64_t', 8); call constant('c_int128_t', 16)
            call constant('c_int_least8_t', 1); call constant('c_int_least16_t', 2)
            call constant('c_int_least32_t', 4); call constant('c_int_least64_t', 8)
            call constant('c_int_least128_t', 16)
            call constant('c_int_fast8_t', 1); call constant('c_int_fast16_t', host_fast16)
            call constant('c_int_fast32_t', host_fast32); call constant('c_int_fast64_t', 8)
            call constant('c_int_fast128_t', 16)
            call constant('c_float', 4); call constant('c_double', 8)
            call constant('c_long_double', host_long_double); call constant('c_float128', 16)
            call constant('c_float_complex', 4); call constant('c_double_complex', 8)
            call constant('c_long_double_complex', host_long_double); call constant('c_float128_complex', 16)
            call constant('c_bool', 1); call constant('c_char', 1)
            call character_constant('c_null_char', 0); call character_constant('c_alert', 7)
            call character_constant('c_backspace', 8); call character_constant('c_form_feed', 12)
            call character_constant('c_new_line', 10); call character_constant('c_carriage_return', 13)
            call character_constant('c_horizontal_tab', 9); call character_constant('c_vertical_tab', 11)
            do k = 1, size(CBIND_NAMES)
                sid = add_symbol(trim(CBIND_NAMES(k)), TY_NONE, 0, .false.)
                syms(sid)%ieee = -k
            end do
            ! C pointers: opaque values, an address or a procedure's number.
            cptr_eid = add_opaque_type('c_ptr')
            enums(cptr_eid)%c_pointer = .true.
            sid = add_symbol('c_null_ptr', TY_ENUM0 + cptr_eid, new_slot(BANK_INT, 'c_null_ptr', .true., ival=0_i8), &
                             .true.)
            cfunptr_eid = add_opaque_type('c_funptr')
            enums(cfunptr_eid)%c_pointer = .true.
            sid = add_symbol('c_null_funptr', TY_ENUM0 + cfunptr_eid, &
                             new_slot(BANK_INT, 'c_null_funptr', .true., ival=0_i8), .true.)
            cur_scope = saved
        end if
        sc = cbind_scope
    contains
        subroutine constant(name, value)
            character(*), intent(in) :: name
            integer, value :: value
            integer :: cid
            cid = add_symbol(name, TY_I4, new_slot(BANK_INT, name, .true., ival=int(value, kind=i8)), .true.)
        end subroutine constant

        subroutine character_constant(name, code)
            character(*), intent(in) :: name
            integer, value :: code
            integer :: cid
            cid = add_symbol(name, TY_STR, new_slot(BANK_CHAR, name, .true., sval=achar(code)), .true.)
        end subroutine character_constant

        logical function windows_host()
            character(len=16) :: os
            integer :: ln, st
            ! (Windows sets OS to Windows_NT.)
            call get_environment_variable('OS', os, ln, st)
            windows_host = os(1:7) == 'Windows'
        end function windows_host
    end function intrinsic_cbind

    ! ------------------------------------------------------------ statement functions
    !> Statement s, at the end of the declarations: whether it defines a
    !> statement function, f(x, y) = expr, f not an array and the arguments
    !> distinct names; if so it is recorded.
    module logical function stmt_function_def(s) result(yes)
        integer, value :: s
        integer :: t, j, id, k, ty
        type(stmt_fn_t) :: sf
        type(stmt_fn_t), allocatable :: tmp(:)
        character(:), allocatable :: nm
        yes = .false.
        if (nodes(s)%kind /= N_ASSIGN) return
        t = nodes(s)%a
        if (nodes(t)%kind /= N_CALL) return
        do j = 1, nkids(t)
            if (nodes(kid(t, j))%kind /= N_NAME) return
            do k = 1, j - 1
                if (nodes(kid(t, k))%name == nodes(kid(t, j))%name) return
            end do
        end do
        nm = nodes(t)%name
        id = lookup(nm)
        if (id > 0) then
            if (syms(id)%rank /= 0 .or. syms(id)%proc > 0 .or. syms(id)%is_param .or. syms(id)%gen > 0 .or. &
                syms(id)%is_pointer .or. syms(id)%scope /= cur_scope) return
            ty = syms(id)%ty
        else
            call locate(t)
            if (scopes(cur_scope)%implicit_none) call error('statement function "'//nm//'" has no type; '// &
                                                            'declare it'//implicit_hint())
            ty = implicit_type(nm)
        end if
        call locate(t)
        if (ty == TY_STR) call error('CHARACTER statement functions are not supported yet')
        if (.not. is_numeric(ty) .and. .not. is_logical(ty)) &
            call error('statement function "'//nm//'" must be of an intrinsic type')
        if (refers_to(nodes(s)%b)) call error('statement function "'//nm//'" cannot refer to itself')
        sf%name = nm
        sf%scope = cur_scope
        sf%def = s
        sf%ty = ty
        allocate (sf%dty(nkids(t)))
        do j = 1, nkids(t)
            id = lookup(nodes(kid(t, j))%name)
            if (id > 0) then
                sf%dty(j) = syms(id)%ty
            else
                if (scopes(cur_scope)%implicit_none) call error_at(kid(t, j), 'the argument "'// &
                    nodes(kid(t, j))%name//'" of statement function "'//nm//'" has no type; declare it'// &
                    implicit_hint())
                sf%dty(j) = implicit_type(nodes(kid(t, j))%name)
            end if
        end do
        if (.not. allocated(stmt_fns)) allocate (stmt_fns(8))
        if (nstmt_fns == size(stmt_fns)) then
            allocate (tmp(2*nstmt_fns))
            tmp(1:nstmt_fns) = stmt_fns(1:nstmt_fns)
            call move_alloc(tmp, stmt_fns)
        end if
        nstmt_fns = nstmt_fns + 1
        stmt_fns(nstmt_fns) = sf
        yes = .true.
    contains
        recursive logical function refers_to(x) result(r)
            integer, value :: x
            integer :: q
            r = .false.
            if (x == 0) return
            if (nodes(x)%kind == N_CALL .and. nodes(x)%name == nm) then
                r = .true.
                return
            end if
            r = refers_to(nodes(x)%a) .or. refers_to(nodes(x)%b) .or. refers_to(nodes(x)%c)
            do q = 1, nkids(x)
                if (refers_to(kid(x, q))) r = .true.
            end do
        end function refers_to
    end function stmt_function_def

    !> A reference n of a statement function: n becomes its expression, with
    !> the arguments for the dummies, converted to the function's type.
    module recursive subroutine stmt_function_expand(n)
        integer, value :: n
        integer :: k, sc, id, j, e, r, kw, kn, a, at
        character(:), allocatable :: conv
        if (nstmt_fns == 0) return
        if (nodes(n)%kind /= N_CALL) return
        ! (The innermost scope that has one of that name, unless the name is
        ! declared again closer.)
        k = 0
        sc = cur_scope
        do while (sc > 0 .and. k == 0)
            do j = min(nstmt_fns, stmt_fn_limit), 1, -1
                if (stmt_fns(j)%scope == sc .and. stmt_fns(j)%name == nodes(n)%name) then
                    k = j
                    exit
                end if
            end do
            sc = scopes(sc)%parent
        end do
        if (k == 0) return
        id = lookup(nodes(n)%name)
        if (id > 0) then
            if (syms(id)%scope /= stmt_fns(k)%scope) return
        end if
        call locate(n)
        if (nkids(n) /= size(stmt_fns(k)%dty)) call error('statement function "'//nodes(n)%name//'" takes '// &
            int_str(int(size(stmt_fns(k)%dty), kind=i8))//' arguments, not '//int_str(int(nkids(n), kind=i8)))
        do j = 1, nkids(n)
            a = kid(n, j)
            if (nodes(a)%kind == N_KWARG) call error_at(a, 'a statement function takes no keyword arguments')
            ! (References in the argument first.)
            call expand_all(a)
            ! (Canonical, as gen_expr sees it: a scalar held as a pointer, by
            ! EQUIVALENCE, is its element, also in a subscript.)
            at = arg_type(canon_expr(a))
            call locate(n)
            if (at /= stmt_fns(k)%dty(j)) call error_at(a, 'argument '//int_str(int(j, kind=i8))//' of statement '// &
                'function "'//nodes(n)%name//'" must be '//type_name(stmt_fns(k)%dty(j))//', not '//type_name(at))
        end do
        e = copy_subst(nodes(stmt_fns(k)%def)%b)
        ! Converted as by assignment to the function's type.
        select case (stmt_fns(k)%ty)
        case (TY_I4, TY_I8, TY_I1, TY_I2); conv = 'int'
        case (TY_R4, TY_R8); conv = 'real'
        case (TY_C4, TY_C8); conv = 'cmplx'
        case default; conv = 'logical'
        end select
        r = new_node(N_CALL, nodes(n)%line, nodes(n)%col)
        nodes(r)%name = conv
        call add_kid(r, e)
        kn = new_node(N_INT, nodes(n)%line, nodes(n)%col)
        nodes(kn)%name = int_str(int(kind_of(stmt_fns(k)%ty), kind=i8))
        kw = new_node(N_KWARG, nodes(n)%line, nodes(n)%col)
        nodes(kw)%name = 'kind'
        nodes(kw)%a = kn
        call add_kid(r, kw)
        nodes(n) = nodes(r)
        ! (References inside it, to statement functions defined before it.)
        j = stmt_fn_limit
        stmt_fn_limit = k - 1
        call expand_all(e)
        stmt_fn_limit = j
    contains
        !> A copy of the tree at x, with the arguments (copies) for the dummies.
        recursive integer function copy_subst(x) result(c)
            integer, value :: x
            integer :: q, y, lhs
            c = 0
            if (x == 0) return
            if (nodes(x)%kind == N_NAME) then
                lhs = nodes(stmt_fns(k)%def)%a
                do q = 1, nkids(lhs)
                    if (nodes(kid(lhs, q))%name == nodes(x)%name) then
                        c = copy_subst_arg(kid(n, q))
                        return
                    end if
                end do
            end if
            c = new_node(nodes(x)%kind, nodes(x)%line, nodes(x)%col)
            nodes(c) = nodes(x)
            y = copy_subst(nodes(x)%a)
            nodes(c)%a = y
            y = copy_subst(nodes(x)%b)
            nodes(c)%b = y
            y = copy_subst(nodes(x)%c)
            nodes(c)%c = y
            y = copy_subst(nodes(x)%d)
            nodes(c)%d = y
            if (nkids(x) > 0) then
                nodes(c)%kids = nodes(x)%kids
                do q = 1, nkids(x)
                    y = copy_subst(kid(x, q))
                    nodes(c)%kids(q) = y
                end do
            end if
        end function copy_subst

        !> A copy of an argument, in parentheses (a value, not a variable).
        recursive integer function copy_subst_arg(x) result(c)
            integer, value :: x
            integer :: y
            c = new_node(N_UNARY, nodes(x)%line, nodes(x)%col)
            nodes(c)%op = OP_PLUS
            nodes(c)%ival = 1
            y = plain_copy(x)
            nodes(c)%a = y
        end function copy_subst_arg

        recursive integer function plain_copy(x) result(c)
            integer, value :: x
            integer :: q, y
            c = 0
            if (x == 0) return
            c = new_node(nodes(x)%kind, nodes(x)%line, nodes(x)%col)
            nodes(c) = nodes(x)
            y = plain_copy(nodes(x)%a)
            nodes(c)%a = y
            y = plain_copy(nodes(x)%b)
            nodes(c)%b = y
            y = plain_copy(nodes(x)%c)
            nodes(c)%c = y
            y = plain_copy(nodes(x)%d)
            nodes(c)%d = y
            if (nkids(x) > 0) then
                nodes(c)%kids = nodes(x)%kids
                do q = 1, nkids(x)
                    y = plain_copy(kid(x, q))
                    nodes(c)%kids(q) = y
                end do
            end if
        end function plain_copy

        recursive subroutine expand_all(x)
            integer, value :: x
            integer :: q
            if (x == 0) return
            call stmt_function_expand(x)
            call expand_all(nodes(x)%a)
            call expand_all(nodes(x)%b)
            call expand_all(nodes(x)%c)
            do q = 1, nkids(x)
                call expand_all(kid(x, q))
            end do
        end subroutine expand_all
    end subroutine stmt_function_expand

    ! ------------------------------------------------------------ functions
    module logical function is_dummy_or_result(name)
        character(*), intent(in) :: name
        integer :: j
        is_dummy_or_result = .false.
        if (cur_proc == 0) return
        if (.not. procs(cur_proc)%is_sub .and. name == procs(cur_proc)%rname) is_dummy_or_result = .true.
        if (allocated(procs(cur_proc)%oname)) then
            do j = 1, procs(cur_proc)%ono
                if (name == procs(cur_proc)%oname(j)%s) is_dummy_or_result = .true.
            end do
        end if
        do j = 1, procs(cur_proc)%nd
            if (name == procs(cur_proc)%dname(j)%s) is_dummy_or_result = .true.
        end do
    end function is_dummy_or_result

    !> Whether the body of procedure fn may change its dummy argument dn:
    !> assign to it (or to an element or component), read it, write it (an
    !> internal file), use it as a DO
    !> variable, allocate or deallocate it, or pass it to a procedure (unless
    !> that is an external procedure of the program whose body does not
    !> change its dummy, followed a few calls deep). With direct, only
    !> the body's own statements count, not the procedures it calls.
    module recursive logical function changes_dummy(fn, dn, direct) result(yes)
        integer, value :: fn
        character(*), intent(in) :: dn
        logical, intent(in), optional :: direct
        integer :: wk
        logical :: own
        !> How many calls deep changes_dummy follows dummies.
        integer, save :: depth = 0
        wk = walk_begin()
        own = .false.
        if (present(direct)) own = direct
        yes = walk(fn)
        call walk_end(wk)
    contains
        !> For changes_dummy: whether the statements under n may change the dummy.
        recursive logical function walk(n) result(found)
            integer, value :: n
            integer :: q
            found = .false.
            if (n <= 0 .or. n > size(nodes)) return
            if (walk_seen(wk, n)) return
            select case (nodes(n)%kind)
            case (N_ASSIGN, N_PTR_ASSIGN)
                found = base_is(nodes(n)%a)
            case (N_DO)
                found = base_is(nodes(n)%a)
            case (N_READ, N_ALLOCATE, N_DEALLOCATE, N_CALL_STMT, N_NULLIFY)
                do q = 1, nkids(n)
                    if (base_is(kid(n, q))) then
                        if (nodes(n)%kind /= N_CALL_STMT) then
                            found = .true.
                        else if (.not. own .and. .not. callee_keeps(n, q)) then
                            found = .true.
                        end if
                    end if
                end do
                if (nodes(n)%kind == N_READ) found = found .or. base_is(nodes(n)%c) .or. base_is(nodes(n)%op) .or. &
                                                   base_is(int(nodes(n)%ival))
                ! (The object of CALL obj%binding(...), passed to it.)
                if (nodes(n)%kind == N_CALL_STMT .and. nodes(n)%a > 0) found = found .or. base_is(nodes(nodes(n)%a)%a)
            case (N_PRINT)
                ! (An internal file written, IOSTAT= and IOMSG=.)
                found = base_is(nodes(n)%b) .or. base_is(nodes(n)%c) .or. base_is(nodes(n)%op)
            case (N_IOCTL)
                ! (A specifier that may be set: NEWUNIT=, IOSTAT=, the
                ! INQUIRE results, ...)
                do q = 1, nkids(n)
                    if (base_is(kid(n, q))) found = .true.
                end do
            case (N_CALL)
                ! An argument of a function reference, which may change it,
                ! as ran1(idum) does (or a subscript, taken as one), but not
                ! of an elemental intrinsic.
                if (nodes(n)%name /= dn .and. (.not. is_elemental(nodes(n)%name) .or. &
                                               external_named(nodes(n)%name)) .and. &
                    .not. declared_with_shape(nodes(n)%name)) then
                    do q = 1, nkids(n)
                        ! (A POINTER scalar's use, once compiled, is its
                        ! dereference, ival -1; a structure's, its object in
                        ! a heap, -2 or -3.)
                        ! (Or an element of the dummy array, f(u(i)), as
                        ! pink_noise's RAN1F passes to RANH, or a substring
                        ! or component of it.)
                        if (nodes(kid(n, q))%kind == N_NAME .or. nodes(kid(n, q))%kind == N_KWARG .or. &
                            (nodes(kid(n, q))%kind == N_CALL .and. nodes(kid(n, q))%ival <= -1 .and. &
                             nodes(kid(n, q))%ival >= -3) .or. &
                            (nodes(kid(n, q))%kind == N_CALL .and. nodes(kid(n, q))%name == dn .and. &
                             declared_with_shape(dn)) .or. &
                            nodes(kid(n, q))%kind == N_SUBSTR .or. nodes(kid(n, q))%kind == N_COMPONENT) then
                            if (base_is(kid(n, q))) then
                                ! (Not an external function of the program
                                ! that leaves it unchanged.)
                                if (.not. own .and. .not. callee_keeps(n, q)) found = .true.
                            end if
                        end if
                    end do
                end if
            case (N_FUNCTION)
                ! (An internal procedure's own dummy of that name is not it.)
                if (n /= fn) return
            end select
            if (found) return
            found = walk(nodes(n)%a) .or. walk(nodes(n)%b) .or. walk(nodes(n)%d)
            ! (In N_TYPEDEF and N_FUNCTION, c is a flag or a base type.)
            if (.not. found .and. nodes(n)%kind /= N_FUNCTION .and. nodes(n)%kind /= N_TYPEDEF) &
                found = walk(nodes(n)%c)
            if (found) return
            do q = 1, nkids(n)
                if (walk(kid(n, q))) then
                    found = .true.
                    return
                end if
            end do
        end function walk

        !> Whether procedure fn declares name with a shape (an array, so
        !> name(...) is an element, whose subscripts it does not change).
        logical function declared_with_shape(name) result(yes)
            character(*), intent(in) :: name
            integer :: q, e, d
            yes = .false.
            do q = 1, nkids(fn)
                d = kid(fn, q)
                if (nodes(d)%kind /= N_DECL) cycle
                do e = 1, nkids(d)
                    if (nodes(kid(d, e))%name /= name) cycle
                    if (nodes(kid(d, e))%b /= 0 .or. nodes(d)%b /= 0) then
                        yes = .true.
                        return
                    end if
                end do
            end do
        end function declared_with_shape

        !> Whether CALL n (or function reference n) leaves its argument q
        !> unchanged: an external subroutine (or function) of the program,
        !> with a body, that does not change the dummy the argument goes to.
        recursive logical function callee_keeps(n, q) result(keeps)
            integer, value :: n, q
            integer :: f, args, j, v
            character(:), allocatable :: dummy
            keeps = .false.
            if (depth >= 6 .or. root_node <= 0) return
            if (nodes(n)%kind == N_CALL_STMT .and. nodes(n)%a > 0) return
            ! (Not a name an internal procedure of fn may have.)
            do j = 1, nkids(fn)
                if (nodes(kid(fn, j))%kind == N_CONTAINS) return
            end do
            ! (A module procedure fn accesses by USE, before an external
            ! procedure of the same name, which it hides: a wrapper of the
            ! external name calling the module's.)
            f = used_procedure(nodes(n)%name)
            if (f == 0) f = top_unit(nodes(n)%name, merge(1, 2, nodes(n)%kind == N_CALL_STMT))
            ! (With unseen_keep, a procedure that is not one of the program's,
            ! such as a dummy procedure, which a call through it names
            ! $$ifc..., leaves its arguments: what it does is not seen.)
            if (f == 0) then
                keeps = unseen_keep
                return
            end if
            if (.not. has_body(f)) then
                keeps = unseen_keep
                return
            end if
            args = nodes(f)%a
            if (args <= 0) return
            v = kid(n, q)
            if (nodes(v)%kind == N_KWARG) then
                dummy = nodes(v)%name
            else
                ! (Positional, after no keyword.)
                do j = 1, q - 1
                    if (nodes(kid(n, j))%kind == N_KWARG) return
                end do
                if (q > nkids(args)) return
                if (nodes(kid(args, q))%kind /= N_NAME) return
                dummy = nodes(kid(args, q))%name
            end if
            depth = depth + 1
            keeps = .not. changes_dummy(f, dummy)
            depth = depth - 1
        end function callee_keeps

        !> The procedure of a module of the file that the USE statements of fn
        !> make accessible as nm, or 0.
        integer function used_procedure(nm) result(f)
            character(*), intent(in) :: nm
            integer :: j, u, e, m, q
            character(:), allocatable :: want
            f = 0
            do j = 1, nkids(fn)
                u = kid(fn, j)
                if (nodes(u)%kind /= N_USE) cycle
                if (nodes(u)%op == 1) cycle
                want = ''
                if (nodes(u)%ival == 1) then
                    do e = 1, nkids(u)
                        if (nodes(kid(u, e))%name /= nm) cycle
                        want = nm
                        if (nodes(kid(u, e))%a > 0) want = nodes(nodes(kid(u, e))%a)%name
                    end do
                else
                    want = nm
                end if
                if (len(want) == 0) cycle
                do q = 1, nkids(root_node)
                    m = kid(root_node, q)
                    if (nodes(m)%kind /= N_MODULE .or. nodes(m)%name /= nodes(u)%name) cycle
                    do e = 1, nkids(m)
                        if (nodes(kid(m, e))%kind == N_FUNCTION .and. nodes(kid(m, e))%name == want) then
                            f = kid(m, e)
                            return
                        end if
                    end do
                end do
            end do
        end function used_procedure

        !> Whether the program has an external procedure named nm.
        logical function external_named(nm) result(has)
            character(*), intent(in) :: nm
            has = top_unit(nm, 0) > 0
        end function external_named

        recursive logical function base_is(x) result(same)
            integer, value :: x
            same = .false.
            if (x <= 0) return
            select case (nodes(x)%kind)
            case (N_NAME, N_CALL)
                ! (Or a leaf of it, x%v, named so once its procedure has been
                ! compiled; or its object in a heap, by its handle x$h.)
                same = nodes(x)%name == dn .or. index(nodes(x)%name, dn//'%') == 1 .or. nodes(x)%name == dn//'$h'
                if (.not. same .and. nodes(x)%kind == N_CALL .and. (nodes(x)%ival == -2 .or. nodes(x)%ival == -3) .and. &
                    nkids(x) > 0) same = base_is(kid(x, 1))
            case (N_COMPONENT, N_SUBSTR)
                same = base_is(nodes(x)%a)
            case (N_KWARG)
                same = base_is(nodes(x)%a)
            end select
        end function base_is
    end function changes_dummy

    !> The external procedure of the file named nm (an N_FUNCTION kid of
    !> root_node), 0 if none: any (which 0), a subroutine (1) or a function
    !> (2); the last of them, if there are several.
    integer function top_unit(nm, which) result(f)
        character(*), intent(in) :: nm
        integer, value :: which
        integer :: h, v, m
        f = 0
        if (root_node <= 0) return
        if (top_root /= root_node .or. top_count /= nkids(root_node)) call build_top_index()
        m = size(top_slot)
        h = name_hash(nm, m)
        do
            v = top_slot(h)
            if (v == 0) return
            if (nodes(v)%name == nm) then
                if (which == 0 .or. (nodes(v)%op == 1 .eqv. which == 1)) f = max(f, v)
            end if
            h = merge(1, h + 1, h == m)
        end do
    end function top_unit

    !> top_slot for the kids of root_node now.
    subroutine build_top_index()
        integer :: q, v, h, m
        m = 64
        do while (m < 4*nkids(root_node))
            m = 2*m
        end do
        if (allocated(top_slot)) deallocate (top_slot)
        allocate (top_slot(m))
        top_slot = 0
        do q = 1, nkids(root_node)
            v = kid(root_node, q)
            if (nodes(v)%kind /= N_FUNCTION) cycle
            h = name_hash(nodes(v)%name, m)
            do while (top_slot(h) /= 0)
                h = merge(1, h + 1, h == m)
            end do
            top_slot(h) = v
        end do
        top_root = root_node
        top_count = nkids(root_node)
    end subroutine build_top_index

    !> A hash of nm in 1..m.
    integer function name_hash(nm, m) result(h)
        character(*), intent(in) :: nm
        integer, value :: m
        integer :: i
        integer(8) :: x
        x = 5381
        do i = 1, len(nm)
            x = modulo(x*33 + iachar(nm(i:i)), 2147483647_8)
        end do
        h = int(modulo(x, int(m, kind=8))) + 1
    end function name_hash

    !> Whether procedure node f has executable statements (a body), not
    !> only a specification part, as an interface body has.
    module logical function has_body(f) result(yes)
        integer, value :: f
        integer :: q
        yes = .false.
        do q = 1, nkids(f)
            select case (nodes(kid(f, q))%kind)
            case (N_USE, N_IMPLICIT_NONE, N_DECL, N_TYPEDEF, N_ACCESS, N_ATTR, N_DATA, N_INTERFACE, N_ENUM_TYPE, &
                  N_EQUIV, N_COMMON, N_NAMELIST, N_CONTAINS)
            case default
                yes = .true.
                return
            end select
        end do
    end function has_body

    !> Whether dummy i (without INTENT) of procedure pid is never changed by
    !> its body, so that it is passed in only: known when the procedure has a
    !> body (not an interface's), its executable statements. With seen_only,
    !> what the procedures it calls through its dummy procedures do (unseen
    !> here) does not count: for the aliasing error, which needs the change.
    module logical function dummy_unchanged(pid, i, direct, seen_only) result(yes)
        integer, value :: pid, i
        logical, intent(in), optional :: direct, seen_only
        integer :: f, q, at
        character(:), allocatable :: dn
        yes = .false.
        if (present(seen_only)) unseen_keep = seen_only
        if (procs(pid)%dintent(i) /= 0) return
        f = procs(pid)%node
        if (f <= 0) return
        if (nodes(f)%kind /= N_FUNCTION) return
        do q = 1, nkids(f)
            select case (nodes(kid(f, q))%kind)
            case (N_USE, N_IMPLICIT_NONE, N_DECL, N_TYPEDEF, N_ACCESS, N_ATTR, N_DATA, N_INTERFACE, N_ENUM_TYPE, &
                  N_EQUIV, N_COMMON, N_NAMELIST, N_CONTAINS)
            case default
                ! (An executable statement: a body.)
                dn = procs(pid)%dname(i)%s
                at = index(dn, '%')
                if (at > 0) dn = dn(1:at - 1)
                yes = .not. changes_dummy(f, dn, direct)
                unseen_keep = .false.
                return
            end select
        end do
        unseen_keep = .false.
    end function dummy_unchanged

    !> Collect the signature of function f: the types and ranks of its dummy
    !> arguments and result, and their storage. Checks the restrictions on
    !> pure functions that concern declarations.
    module subroutine declare_function(f, msc)
        integer, value :: f, msc
        integer :: pid, args, nd, i, j, k, e, s, shape, ty, attrs, dm, spec, sc, a, id, gen_keep, host
        logical :: use_handle, any_decl, is_ar
        integer(i8), allocatable :: dlo(:, :)
        character(:), allocatable :: fname, nm, what
        !> The types the procedure defines ('|a|b|'): its declarations of
        !> those are of local variables, declared with the body.
        character(:), allocatable :: ltypes
        integer :: sdt, kx, clen_k
        integer, allocatable :: ddt(:)
        type(proc_t), allocatable :: tmp(:)
        integer, allocatable :: pproc(:), pty(:)
        logical, allocatable :: pptr(:)
        call locate(f)
        ! (For this body only, not those of its dummy procedures.)
        host = merge(iface_host, msc, iface_host > 0)
        iface_host = 0
        call declare_dummy_interfaces(f, msc)
        fname = nodes(f)%name
        gen_keep = 0
        id = find_in_scope(msc, fname)
        if (id > 0) then
            if (syms(id)%gen > 0 .and. syms(id)%proc == 0) gen_keep = syms(id)%gen
        end if
        if (id > 0 .and. gen_keep == 0 .and. msc == ext_scope) then
            ! (One declared from an interface body: replaced, see
            ! fix_forward_interfaces.)
            if (syms(id)%proc > 0) then
                if (procs(syms(id)%proc)%fwd_iface) then
                    syms(id)%name = '$fwd$'//fname
                    call index_symbol(id)
                    id = 0
                end if
            end if
        end if
        if (id > 0 .and. gen_keep == 0) then
            if (msc == ext_scope) call error('external procedure "'//fname//'" is defined twice')
            if (in_module_scope(msc)) call error('"'//fname//'" is already declared in this module')
            call error('internal procedure "'//fname//'" has the name of an entity of its host, '// &
                       'declared there or made accessible by USE')
        end if
        if (nprocs == size(procs)) then
            allocate (tmp(2*size(procs)))
            tmp(1:nprocs) = procs(1:nprocs)
            call move_alloc(tmp, procs)
        end if
        nprocs = nprocs + 1
        pid = nprocs
        args = nodes(f)%a
        nd = nkids(args)
        procs(pid)%name = fname
        procs(pid)%node = f
        procs(pid)%scope = msc
        procs(pid)%elemental = iand(int(nodes(f)%ival), FN_ELEMENTAL) /= 0
        procs(pid)%is_sub = nodes(f)%op == 1
        procs(pid)%recursive = iand(int(nodes(f)%ival), FN_RECURSIVE) /= 0
        ! (Fortran 2018 allows a RECURSIVE ELEMENTAL procedure; it is called per
        ! element, each call a frame of its own.)
        if (procs(pid)%recursive .and. iand(int(nodes(f)%ival), FN_ELEMENTAL) /= 0) &
            call std_require(2018, 'a RECURSIVE ELEMENTAL procedure', nodes(f)%line, nodes(f)%col)
        procs(pid)%pure = iand(int(nodes(f)%ival), FN_PURE + FN_ELEMENTAL) /= 0 .and. &
                          iand(int(nodes(f)%ival), FN_IMPURE) == 0
        procs(pid)%simple = iand(int(nodes(f)%ival), FN_SIMPLE) /= 0
        what = 'function "'//fname//'"'
        if (procs(pid)%is_sub) what = 'subroutine "'//fname//'"'
        procs(pid)%nd = nd
        allocate (procs(pid)%dname(nd), procs(pid)%dty(nd), procs(pid)%drank(nd), procs(pid)%dstore(nd), &
                  procs(pid)%dintent(nd), procs(pid)%dopt(nd), procs(pid)%dpres(nd))
        procs(pid)%dintent = 0
        procs(pid)%dopt = .false.
        procs(pid)%dpres = 0
        allocate (procs(pid)%dalloc(nd), procs(pid)%ddefer(nd), procs(pid)%oclass(nd), procs(pid)%dshape(nd))
        procs(pid)%dshape = 0
        allocate (procs(pid)%dlo_shape(nd))
        procs(pid)%dlo_shape = 0
        allocate (procs(pid)%dpointer(nd), procs(pid)%dptr_scalar(nd), procs(pid)%dptr_dt(nd), procs(pid)%dcls(nd))
        procs(pid)%dpointer = .false.
        procs(pid)%dptr_scalar = .false.
        allocate (procs(pid)%dalloc_scalar(nd), procs(pid)%dassumed_rank(nd), procs(pid)%dtarget_arr(nd))
        procs(pid)%dalloc_scalar = .false.
        allocate (procs(pid)%dlen_given(nd))
        procs(pid)%dlen_given = .false.
        procs(pid)%dassumed_rank = .false.
        procs(pid)%dtarget_arr = .false.
        procs(pid)%dptr_dt = 0
        procs(pid)%dcls = .false.
        allocate (procs(pid)%dany(nd), procs(pid)%dany_ptr(nd), procs(pid)%dtarget(nd), procs(pid)%dany_target(nd))
        procs(pid)%dany = .false.
        procs(pid)%dany_ptr = .false.
        procs(pid)%dany_target = .false.
        procs(pid)%dtarget = .false.
        procs(pid)%dalloc = .false.
        procs(pid)%ddefer = .false.
        procs(pid)%oclass = .false.
        allocate (procs(pid)%pending(16), dlo(MAX_RANK, nd), ddt(nd), pproc(nd), pptr(nd), pty(nd))
        ddt = 0
        pproc = 0
        pptr = .false.
        pty = TY_NONE
        procs(pid)%dty = TY_NONE
        procs(pid)%drank = 0
        dlo = 1
        do i = 1, nd
            procs(pid)%dname(i)%s = nodes(kid(args, i))%name
            do j = 1, i - 1
                if (procs(pid)%dname(j)%s == procs(pid)%dname(i)%s) &
                    call error_at(kid(args, i), 'dummy argument "'//procs(pid)%dname(i)%s//'" is listed twice')
            end do
        end do
        procs(pid)%rname = fname
        if (nodes(f)%b /= 0) procs(pid)%rname = nodes(nodes(f)%b)%name
        if (procs(pid)%is_sub) procs(pid)%rname = ''
        do i = 1, nd
            if (procs(pid)%dname(i)%s == procs(pid)%rname) &
                call error_at(kid(args, i), 'the result "'//procs(pid)%rname//'" cannot also be a dummy argument')
        end do
        ! Dummies described by an interface block: procedures.
        do k = 1, nkids(f)
            s = kid(f, k)
            if (nodes(s)%kind /= N_INTERFACE) cycle
            do i = 1, nkids(s)
                e = kid(s, i)
                if (nodes(e)%kind /= N_NAME .or. nodes(e)%branches <= 0) cycle
                do j = 1, nd
                    if (procs(pid)%dname(j)%s == nodes(e)%name) then
                        pproc(j) = nodes(e)%branches
                        procs(pid)%dty(j) = TY_I8
                    end if
                end do
            end do
        end do
        ! A scratch scope holding the function's own PARAMETERs and USEs, which
        ! kind and bound expressions may refer to.
        call locate(f)
        sc = push_scope(host)
        cur_scope = sc
        unit_scope = sc
        do k = 1, nkids(f)
            s = kid(f, k)
            select case (nodes(s)%kind)
            case (N_IMPLICIT_NONE)
                call implicit_none_stmt(s, sc)
            case (N_USE)
                ! A submodule's USE of a module compiled later (one that uses
                ! this procedure's module): for the body only.
                if (nodes(s)%c == 1 .and. .not. module_compiled(nodes(s)%name)) cycle
                call import_use(s)
            case (N_DECL)
                ! (Not one whose values use the dummies, EPS = epsilon(x): no
                ! dummy's declaration can use it; the body declares it.)
                if (iand(int(nodes(s)%ival), DECL_PARAMETER) /= 0) then
                    if (.not. uses_dummies(s)) call declare(s)
                end if
            case (N_ENUM_TYPE)
                ! Its type and enumerators, for the arguments' declarations.
                call compile_enum_type(s)
            case (N_DATA, N_TYPEDEF, N_ACCESS, N_ATTR, N_INTERFACE, N_NAMELIST, N_EQUIV, N_COMMON); cycle
            case default; exit
            end select
        end do
        ! The result's type, whose kind may name the function's own PARAMETERs,
        ! USE entities and imported ones, integer(c_int) function f().
        procs(pid)%rty = TY_NONE
        k = 0
        if (nodes(f)%c == BASE_DERIVED) k = enum_decl_type(nodes(nodes(f)%d)%name)
        if (k /= 0) then
            procs(pid)%rty = k
        else if (nodes(f)%c == BASE_DERIVED) then
            procs(pid)%rty = TY_DT
            procs(pid)%rdt = find_type(nodes(nodes(f)%d)%name)
            if (procs(pid)%rdt == 0) call error_at(nodes(f)%d, 'unknown type "'//nodes(nodes(f)%d)%name//'"')
        else if (nodes(f)%c == BASE_CHARACTER) then
            ! (base_type first: it may declare procedures, moving procs.)
            k = base_type(BASE_CHARACTER, nodes(nodes(f)%d)%a)
            procs(pid)%rty = k
            if (iand(int(nodes(nodes(f)%d)%ival), DECL_LEN_STAR) /= 0) &
                call error_at(nodes(f)%d, 'assumed-length (len=*) function results are not supported; '// &
                              'use len=: with ALLOCATABLE, or give a length')
            if (iand(int(nodes(nodes(f)%d)%ival), DECL_LEN_COLON) /= 0) &
                call error_at(nodes(f)%d, 'a result of deferred length (len=:) must be declared ALLOCATABLE '// &
                              'in the body, not in the FUNCTION statement')
            procs(pid)%rlen_node = nodes(nodes(f)%d)%b
        else if (nodes(f)%c /= 0) then
            k = base_type(nodes(f)%c, nodes(f)%d)
            procs(pid)%rty = k
        end if
        ltypes = '|'
        do k = 1, nkids(f)
            s = kid(f, k)
            if (nodes(s)%kind == N_TYPEDEF) ltypes = ltypes//nodes(s)%name//'|'
            if (nodes(s)%kind == N_IMPLICIT_NONE .or. nodes(s)%kind == N_USE .or. nodes(s)%kind == N_DATA .or. &
                nodes(s)%kind == N_INTERFACE .or. nodes(s)%kind == N_ENUM_TYPE .or. nodes(s)%kind == N_EQUIV .or. &
                nodes(s)%kind == N_COMMON .or. nodes(s)%kind == N_ATTR .or. nodes(s)%kind == N_TYPEDEF .or. &
                nodes(s)%kind == N_NAMELIST .or. nodes(s)%kind == N_ACCESS) cycle
            if (nodes(s)%kind /= N_DECL) exit
            attrs = int(nodes(s)%ival)
            if (iand(attrs, DECL_PARAMETER) /= 0) cycle
            call locate(s)
            if (nodes(s)%op == BASE_PROCEDURE) then
                call procedure_dummies(s)
                cycle
            end if
            sdt = 0
            any_decl = .false.
            call typeof_from_symbol(s)
            if (nodes(s)%op == BASE_DERIVED .and. nodes(s)%name == '*') then
                ! CLASS(*): an INTEGER(8) value.
                ty = TY_I8
                any_decl = .true.
            else if (nodes(s)%op == BASE_DERIVED .and. enum_decl_type(nodes(s)%name) /= 0) then
                ty = enum_decl_type(nodes(s)%name)
            else if (nodes(s)%op == BASE_DERIVED) then
                if (index(ltypes, '|'//nodes(s)%name//'|') > 0) cycle
                pdt_in_signature = .true.
                call resolve_pdt_decl(s)
                pdt_in_signature = .false.
                sdt = find_type(nodes(s)%name)
                ty = TY_DT
            else if (nodes(s)%op == BASE_IMPLICIT) then
                ! Attributes only, as in "intent(in) n": the dummy's implicit type, if allowed.
                ty = TY_NONE
                if (.not. scopes(sc)%implicit_none) ty = implicit_type(nodes(kid(s, 1))%name, sc)
            else
                kx = nodes(s)%a
                if (kx /= 0) then
                    ! A kind that inquires of a variable, kind(x): local
                    ! variables are declared with the body; of a dummy, it
                    ! takes the kind of an earlier declared dummy.
                    if (unknown_names(kx)) then
                        if (.not. declares_interface(s)) cycle
                        kx = dummy_kind(kx)
                    end if
                end if
                ty = base_type(nodes(s)%op, kx)
            end if
            do i = 1, nkids(s)
                e = kid(s, i)
                call locate(e)
                nm = nodes(e)%name
                shape = nodes(e)%b
                if (shape == 0) shape = nodes(s)%b
                j = 0
                do a = 1, nd
                    if (procs(pid)%dname(a)%s == nm) j = a
                end do
                if (j > 0) call check_volatile_contiguous(attrs, shape, nm, .true., &
                                                          procs(pid)%pure)
                if (j > 0 .and. iand(attrs, DECL_CONTIGUOUS) /= 0) then
                    if (.not. allocated(procs(pid)%contig_names)) allocate (procs(pid)%contig_names(0))
                    procs(pid)%contig_names = [procs(pid)%contig_names, name_t(nm)]
                end if
                if (j > 0 .and. iand(attrs, DECL_EXTERNAL) /= 0) then
                    ! A dummy procedure with an implicit interface (a function of
                    ! type ty, or a subroutine or function of unknown type).
                    if (procs(pid)%dty(j) /= TY_NONE) call error('"'//nm//'" is already declared')
                    if (shape /= 0) call error('a procedure cannot be an array')
                    pproc(j) = implicit_proc()
                    pty(j) = ty
                    if (nodes(s)%op == BASE_IMPLICIT) then
                        pty(j) = TY_NONE
                        if (.not. scopes(sc)%implicit_none .and. called_in(f, nm, .false.)) pty(j) = implicit_type(nm, sc)
                    end if
                    if (ty == TY_DT .or. ty == TY_STR) &
                        call error('dummy functions of derived type or CHARACTER with implicit interfaces are not '// &
                                   'supported yet')
                    procs(pid)%dty(j) = TY_I8
                    cycle
                end if
                if (j > 0 .and. iand(attrs, DECL_VALUE) /= 0) then
                    ! VALUE: the procedure gets a copy; to callers it is INTENT(IN).
                    if (iand(attrs, DECL_INTENT_OUT + DECL_INTENT_INOUT) /= 0) &
                        call error('VALUE argument "'//nm//'" cannot be INTENT(OUT) or INTENT(INOUT)')
                    if (iand(attrs, DECL_ALLOCATABLE + DECL_POINTER) /= 0) &
                        call error('VALUE argument "'//nm//'" cannot be ALLOCATABLE or a POINTER')
                    if (shape /= 0) then
                        do dm = 1, nkids(shape)
                            if (nodes(kid(shape, dm))%kind == N_RANGE) then
                                if (nodes(kid(shape, dm))%ival == 1) &
                                    call error('VALUE argument "'//nm//'" cannot be an assumed-size array')
                            end if
                        end do
                    end if
                    if (ty == TY_STR .and. iand(attrs, DECL_LEN_STAR + DECL_LEN_COLON) /= 0) &
                        call error('CHARACTER VALUE argument "'//nm//'" must have a constant length')
                    if (sdt /= 0) then
                        do dm = 1, dtypes(sdt)%nleaf
                            if (dtypes(sdt)%leaves(dm)%alloc .or. &
                                dtypes(sdt)%leaves(dm)%pointer .or. dtypes(sdt)%leaves(dm)%deferred .or. &
                                dtypes(sdt)%leaves(dm)%ptr_dt /= 0) &
                                call error('VALUE arguments of '//dt_name(sdt)//' are not supported yet, since it '// &
                                           'has ALLOCATABLE or POINTER components')
                        end do
                    end if
                    if (.not. allocated(procs(pid)%value_names)) allocate (procs(pid)%value_names(0))
                    procs(pid)%value_names = [procs(pid)%value_names, name_t(nm)]
                    attrs = ior(attrs, DECL_INTENT_IN)
                else if (j == 0 .and. iand(attrs, DECL_VALUE) /= 0) then
                    call error('"'//nm//'" is not a dummy argument, so it cannot have the VALUE attribute')
                end if
                if (j > 0) then
                    if (iand(attrs, DECL_INTENT_IN) /= 0) then
                        procs(pid)%dintent(j) = INTENT_IN
                    else if (iand(attrs, DECL_INTENT_OUT) /= 0) then
                        procs(pid)%dintent(j) = INTENT_OUT
                    else if (iand(attrs, DECL_INTENT_INOUT) /= 0) then
                        procs(pid)%dintent(j) = INTENT_INOUT
                    end if
                    if (.not. procs(pid)%is_sub .and. procs(pid)%dintent(j) /= INTENT_IN .and. &
                        procs(pid)%dintent(j) /= 0 .and. procs(pid)%pure) &
                        call error('dummy argument "'//nm//'" of '//what//' must be INTENT(IN), '// &
                                   'since it is PURE or ELEMENTAL')
                    ! Without INTENT, a function argument is INTENT(IN), unless the
                    ! function (not a pure one) may change it: then, as a
                    ! subroutine's, it is passed in and back out when the actual
                    ! argument is a variable.
                    ! (An interface, with no body to tell, keeps it: the
                    ! procedure it describes may change it, as ran1(idum).)
                    ! (Not a scalar called as a function, a dummy function:
                    ! see below.)
                    if (.not. procs(pid)%is_sub .and. procs(pid)%dintent(j) == 0 .and. &
                        .not. (shape == 0 .and. ty /= TY_STR .and. ty /= TY_DT .and. called_in(f, nm, .false.))) then
                        if (procs(pid)%pure .or. procs(pid)%elemental) then
                            procs(pid)%dintent(j) = INTENT_IN
                        else if (has_body(f)) then
                            if (.not. changes_dummy(f, nm)) procs(pid)%dintent(j) = INTENT_IN
                        end if
                    end if
                    if (iand(attrs, DECL_OPTIONAL) /= 0) then
                        procs(pid)%dopt(j) = .true.
                    end if
                    if (procs(pid)%dintent(j) == 0 .and. procs(pid)%dalloc(j)) &
                        call error('ALLOCATABLE dummy argument "'//nm//'" of '//what//' needs an INTENT')
                    if (iand(attrs, DECL_POINTER) /= 0) then
                        if (procs(pid)%elemental) call error('arguments of ELEMENTAL procedures cannot be pointers')
                        if (sdt /= 0 .and. shape /= 0) then
                            ! An array of pointers to the type: its leaves are
                            ! POINTER arrays (expand_dummies), as for a variable.
                            do dm = 1, dtypes(sdt)%nleaf
                                if (dtypes(sdt)%leaves(dm)%alloc .or. dtypes(sdt)%leaves(dm)%pointer .or. &
                                    dtypes(sdt)%leaves(dm)%deferred .or. dtypes(sdt)%leaves(dm)%ptr_dt /= 0) &
                                    call error('arrays of pointers to '//dt_name(sdt)//' are not supported yet, '// &
                                               'since it has ALLOCATABLE or POINTER components')
                            end do
                            procs(pid)%dpointer(j) = .true.
                        else if (sdt /= 0) then
                            if (dtypes(sdt)%heap == 0) call error('pointers to '//dt_name(sdt)//' are not '// &
                                                                  'supported yet, since it has ALLOCATABLE or POINTER components')
                        else if (any_decl .and. shape == 0) then
                            ! A CLASS(*) scalar pointer: its value (below).
                            procs(pid)%dany_ptr(j) = .true.
                        else
                            procs(pid)%dpointer(j) = .true.
                        end if
                    end if
                    if (iand(attrs, DECL_ALLOCATABLE) /= 0 .and. shape == 0 .and. ty == TY_STR .and. &
                        iand(attrs, DECL_LEN_COLON) /= 0) then
                        ! A deferred-length CHARACTER scalar: passed as a CHARACTER
                        ! scalar of deferred length, its allocation status that of
                        ! its value (defined or not), as for such a variable.
                        if (procs(pid)%elemental) call error('arguments of ELEMENTAL procedures cannot be ALLOCATABLE')
                        procs(pid)%ddefer(j) = .true.
                    else if (iand(attrs, DECL_ALLOCATABLE) /= 0) then
                        ! (An ALLOCATABLE scalar of derived type is a handle, below.)
                        if (shape == 0 .and. sdt == 0 .and. .not. any_decl) then
                            ! An ALLOCATABLE scalar: an array of one element
                            ! (a CLASS(*) one is its value, as other CLASS(*)
                            ! scalars are).
                            procs(pid)%drank(j) = 1
                            procs(pid)%dalloc_scalar(j) = .true.
                        end if
                        if (procs(pid)%elemental) call error('arguments of ELEMENTAL procedures cannot be ALLOCATABLE')
                        procs(pid)%dalloc(j) = .true.
                    end if
                    if (nodes(e)%a /= 0) call error('a dummy argument cannot have an initializer')
                    if (procs(pid)%dty(j) /= TY_NONE) call error('"'//nm//'" is already declared')
                    procs(pid)%dty(j) = ty
                    procs(pid)%dlen_given(j) = ty == TY_STR .and. iand(attrs, DECL_LEN_COLON) == 0
                    ddt(j) = sdt
                    procs(pid)%oclass(j) = iand(attrs, DECL_CLASS) /= 0
                    procs(pid)%dany(j) = any_decl
                    procs(pid)%dany_target(j) = any_decl .and. shape == 0 .and. iand(attrs, DECL_TARGET) /= 0 .and. &
                                                iand(attrs, DECL_POINTER + DECL_ALLOCATABLE) == 0
                    if (any_decl .and. shape /= 0 .and. iand(attrs, DECL_POINTER) /= 0) &
                        call error('POINTER arrays of CLASS(*) are not supported yet')
                    ! A CLASS dummy of a type that cannot be in a heap is passed
                    ! like TYPE(t), without polymorphism.
                    use_handle = iand(attrs, DECL_POINTER) /= 0
                    ! (An array of pointers to TYPE(t): a structure of POINTER
                    ! array leaves, as such a variable is, not handles.)
                    if (sdt /= 0 .and. shape /= 0 .and. iand(attrs, DECL_CLASS) == 0) use_handle = .false.
                    if (sdt /= 0 .and. iand(attrs, DECL_CLASS) /= 0) use_handle = dtypes(sdt)%heap /= 0
                    if (target_handle_dummy()) then
                        ! A scalar TARGET structure that a pointer may target,
                        ! of a type whose array or deferred-length components
                        ! a view cannot hold: the object, by its handle, as a
                        ! CLASS dummy is (the actual's own when it is held in a
                        ! heap).
                        use_handle = .true.
                        attrs = ior(attrs, DECL_CLASS)
                        dtypes(sdt)%target_handles = .true.
                    end if
                    if (sdt /= 0 .and. shape == 0 .and. iand(attrs, DECL_ALLOCATABLE) /= 0) then
                        ! An ALLOCATABLE scalar of derived type, which lives in
                        ! the type's heap as such a variable does: its handle.
                        if (dtypes(sdt)%heap == 0) &
                            call error('ALLOCATABLE scalar arguments of '//dt_name(sdt)//' are not supported yet, '// &
                                       'since it has ALLOCATABLE array or POINTER components')
                        use_handle = .true.
                    end if
                    if (sdt /= 0 .and. use_handle) then
                        ! A pointer to a derived type, a polymorphic (CLASS)
                        ! dummy, or an ALLOCATABLE scalar of derived type, is
                        ! passed as its handle.
                        if (dtypes(sdt)%heap == 0) call error(dt_name(sdt)//' cannot be used with POINTER '// &
                                                              'yet, since it has ALLOCATABLE or POINTER components')
                        if (shape /= 0) then
                            ! An array of handles.
                            if (nkids(shape) /= 1) call error('CLASS arrays of rank above 1 are not supported yet')
                            if (.not. is_assumed_shape(shape)) &
                                call error('CLASS dummy arrays with an explicit shape are not supported yet; give "'// &
                                           nm//'" an assumed shape, such as (:)')
                            if (procs(pid)%elemental) call error('arguments of ELEMENTAL procedures must be scalars')
                        end if
                        procs(pid)%dty(j) = TY_I8
                        ddt(j) = 0
                        procs(pid)%dptr_dt(j) = sdt
                        procs(pid)%dcls(j) = iand(attrs, DECL_CLASS) /= 0
                    end if
                    if (procs(pid)%dpointer(j) .and. shape == 0) then
                        ! A scalar pointer: an array of one element.
                        procs(pid)%drank(j) = 1
                        procs(pid)%dptr_scalar(j) = .true.
                    end if
                    if (iand(attrs, DECL_TARGET) /= 0 .and. shape == 0 .and. sdt == 0 .and. .not. any_decl .and. &
                        iand(attrs, DECL_POINTER + DECL_ALLOCATABLE + DECL_VALUE) == 0 .and. &
                        .not. procs(pid)%elemental .and. (ty /= TY_STR .or. iand(attrs, DECL_LEN_STAR) /= 0)) then
                        ! A scalar TARGET dummy: a scalar pointer to the actual
                        ! argument's storage (CHARACTER: of assumed length).
                        procs(pid)%dtarget(j) = .true.
                        procs(pid)%drank(j) = 1
                        procs(pid)%dptr_scalar(j) = .true.
                    end if
                    if (iand(attrs, DECL_TARGET) /= 0 .and. shape == 0 .and. ddt(j) /= 0 .and. &
                        iand(attrs, DECL_POINTER + DECL_ALLOCATABLE + DECL_VALUE) == 0 .and. &
                        .not. procs(pid)%elemental) then
                        ! A scalar TARGET structure: its scalar components
                        ! become TARGET dummies (expand_dummies).
                        procs(pid)%dtarget(j) = .true.
                    end if
                    if (procs(pid)%dpointer(j) .and. shape /= 0) then
                        if (.not. is_assumed_shape(shape)) &
                            call error('POINTER dummy array "'//nm//'" must have a deferred shape, such as (:)')
                    end if
                    is_ar = .false.
                    if (shape /= 0) is_ar = nodes(shape)%ival == 1
                    if (shape /= 0) procs(pid)%dtarget_arr(j) = iand(attrs, DECL_TARGET) /= 0 .and. &
                        iand(attrs, DECL_POINTER + DECL_ALLOCATABLE) == 0
                    if (is_ar) then
                        ! Assumed rank, x(..): rank 1 for the compiler, which
                        ! uses it only where the rank does not matter (and in
                        ! SELECT RANK); the storage takes the actual's rank.
                        if (procs(pid)%dalloc(j) .or. procs(pid)%dpointer(j)) &
                            call error('ALLOCATABLE and POINTER assumed-rank dummies are not supported yet')
                        if (sdt /= 0 .or. procs(pid)%dptr_dt(j) /= 0 .or. any_decl) &
                            call error('assumed-rank dummies of derived type are not supported yet')
                        if (procs(pid)%elemental) call error('arguments of ELEMENTAL procedures must be scalars')
                        procs(pid)%drank(j) = 1
                        procs(pid)%dassumed_rank(j) = .true.
                    else if (shape /= 0) then
                        procs(pid)%drank(j) = nkids(shape)
                        if (is_assumed_shape(shape)) then
                            do dm = 1, nkids(shape)
                                spec = kid(shape, dm)
                                if (procs(pid)%dalloc(j) .and. nodes(spec)%a /= 0) call error( &
                                    'ALLOCATABLE dummy array "'//nm//'" must have a deferred shape, such as (:)')
                                if (nodes(spec)%a == 0) cycle
                                if (sdt == 0 .and. .not. is_const_scalar(nodes(spec)%a)) then
                                    ! (A lower bound from the other arguments, as
                                    ! a(k:): set on entry.)
                                    procs(pid)%dlo_shape(j) = shape
                                else
                                    dlo(dm, j) = const_int(nodes(spec)%a)
                                end if
                            end do
                        else
                            ! Explicit shape, as in x(n) or x(0:n), or assumed size, as in x(*).
                            if (procs(pid)%dalloc(j)) call error('ALLOCATABLE dummy array "'//nm// &
                                                                 '" must have a deferred shape, such as (:)')
                            if (procs(pid)%elemental) call error('arguments of ELEMENTAL procedures must be scalars')
                            if (sdt /= 0) then
                                ! Of derived type: passed as an assumed-shape
                                ! array (with constant lower bounds), whose
                                ! extents must be the declared ones.
                                call dt_explicit_shape(shape)
                            else
                                do dm = 1, nkids(shape)
                                    spec = kid(shape, dm)
                                    if (nodes(spec)%kind == N_RANGE) then
                                        if (nodes(spec)%ival == 1 .and. dm < nkids(shape)) &
                                            call error('only the last bound of "'//nm//'" can be *')
                                        if (nodes(spec)%ival == 0 .and. nodes(spec)%b == 0) call assumed_only()
                                    end if
                                end do
                                procs(pid)%dshape(j) = shape
                            end if
                        end if
                    end if
                else if (nm == procs(pid)%rname) then
                    if (iand(attrs, DECL_INTENT_IN + DECL_INTENT_OUT + DECL_INTENT_INOUT) /= 0) &
                        call error('INTENT is only for dummy arguments')
                    if (nodes(s)%op == BASE_IMPLICIT .and. procs(pid)%rty /= TY_NONE) then
                        ! (Attributes only, as in "dimension zz(3)", of a result
                        ! whose type the FUNCTION statement gives.)
                        ty = procs(pid)%rty
                        sdt = procs(pid)%rdt
                        procs(pid)%rty = TY_NONE
                    end if
                    if (any_decl) then
                        if (shape /= 0) call error('CLASS(*) array function results are not supported yet')
                        if (iand(attrs, DECL_ALLOCATABLE + DECL_POINTER) == 0) &
                            call error('the CLASS(*) result "'//nm//'" must be ALLOCATABLE or a POINTER')
                        if (procs(pid)%rty /= TY_NONE) call error('the type of "'//nm//'" is given twice')
                        if (nodes(e)%a /= 0) call error('a function result cannot have an initializer')
                        procs(pid)%rty = TY_I8
                        procs(pid)%rany = .true.
                        procs(pid)%rany_ptr = iand(attrs, DECL_POINTER) /= 0
                        cycle
                    end if
                    if ((iand(attrs, DECL_POINTER) /= 0 .or. iand(attrs, DECL_ALLOCATABLE + DECL_CLASS) == &
                         DECL_ALLOCATABLE + DECL_CLASS) .and. shape == 0 .and. sdt /= 0) then
                        ! (A POINTER result of derived type, or an ALLOCATABLE
                        ! CLASS one: a handle into the type's heap.)
                        if (procs(pid)%rty /= TY_NONE) call error('the type of "'//nm//'" is given twice')
                        if (nodes(e)%a /= 0) call error('a function result cannot have an initializer')
                        if (dtypes(sdt)%heap == 0) then
                            if (iand(attrs, DECL_POINTER) /= 0) &
                                call error('pointer function results of '//dt_name(sdt)//' are not supported yet')
                            call error('ALLOCATABLE CLASS function results of '//dt_name(sdt)//' are not supported yet')
                        end if
                        procs(pid)%rty = TY_I8
                        procs(pid)%rptr_dt = sdt
                        procs(pid)%rcls = iand(attrs, DECL_CLASS) /= 0
                        procs(pid)%ralloc_cls = iand(attrs, DECL_POINTER) == 0
                        cycle
                    end if
                    if (iand(attrs, DECL_POINTER) /= 0) then
                        if (sdt /= 0) call error('POINTER array function results of derived type are not supported yet')
                        procs(pid)%rpointer = .true.
                        if (shape == 0) then
                            procs(pid)%rptr_scalar = .true.
                            if (ty == TY_STR) then
                                if (iand(attrs, DECL_LEN_COLON) /= 0) then
                                    procs(pid)%rptr_clen = -1
                                else if (iand(attrs, DECL_LEN_STAR) /= 0) then
                                    call error('assumed-length (len=*) function results are not supported; '// &
                                               'use len=: with POINTER, or give a length')
                                else if (nodes(s)%c /= 0) then
                                    clen_k = int(const_int(nodes(s)%c))
                                    procs(pid)%rptr_clen = clen_k
                                    call locate(e)
                                end if
                            end if
                        end if
                    end if
                    if (nodes(e)%a /= 0) call error('a function result cannot have an initializer')
                    if (procs(pid)%rty /= TY_NONE) call error('the type of "'//nm//'" is given twice')
                    procs(pid)%rty = ty
                    procs(pid)%rdt = sdt
                    if (sdt /= 0 .and. shape /= 0) then
                        ! (ALLOCATABLE components of intrinsic type are boxes
                        ! of each element, as in arrays of the type.)
                        do dm = 1, dtypes(sdt)%nleaf
                            if (dtypes(sdt)%leaves(dm)%pointer .or. dtypes(sdt)%leaves(dm)%ptr_dt /= 0 .or. &
                                dtypes(sdt)%leaves(dm)%ragged) &
                                call error('array results of a type with POINTER components or ALLOCATABLE '// &
                                           'components of derived type are not supported yet')
                        end do
                    end if
                    if (shape /= 0) then
                        procs(pid)%rrank = nkids(shape)
                        procs(pid)%ralloc = iand(attrs, DECL_ALLOCATABLE) /= 0 .or. procs(pid)%rpointer
                        if (.not. procs(pid)%ralloc) procs(pid)%rshape = shape
                        ! (The length of a CHARACTER array result's elements.)
                        if (ty == TY_STR .and. iand(attrs, DECL_LEN_COLON + DECL_LEN_STAR) == 0 .and. &
                            nodes(s)%c /= 0) procs(pid)%rlen_node = nodes(s)%c
                    else if (procs(pid)%rptr_scalar) then
                        continue
                    else if (ty == TY_STR) then
                        if (iand(attrs, DECL_LEN_STAR) /= 0) &
                            call error('assumed-length (len=*) function results are not supported; '// &
                                       'use len=: with ALLOCATABLE, or give a length')
                        if (iand(attrs, DECL_LEN_COLON) /= 0) then
                            if (iand(attrs, DECL_ALLOCATABLE) == 0) &
                                call error('a result of deferred length (len=:) must be ALLOCATABLE')
                            procs(pid)%rcdeferred = .true.
                        else if (nodes(s)%c /= 0) then
                            procs(pid)%rlen_node = nodes(s)%c
                        end if
                    else if (iand(attrs, DECL_ALLOCATABLE) /= 0) then
                        procs(pid)%ralloc_scalar = .true.
                    end if
                else if (iand(attrs, DECL_INTENT_IN + DECL_INTENT_OUT + DECL_INTENT_INOUT) /= 0) then
                    call error('"'//nm//'" is not a dummy argument, so it cannot have INTENT')
                end if
                if (j == 0 .and. iand(attrs, DECL_OPTIONAL) /= 0) &
                    call error('"'//nm//'" is not a dummy argument, so it cannot be OPTIONAL')
            end do
        end do
        ! Dummies without a type that are called (with CALL, or as functions
        ! when typing is implicit): procedures with implicit interfaces.
        do j = 1, nd
            if (procs(pid)%dty(j) /= TY_NONE) cycle
            if (called_in(f, procs(pid)%dname(j)%s, .true.)) then
                pproc(j) = implicit_proc()
                procs(pid)%dty(j) = TY_I8
            else if (.not. scopes(sc)%implicit_none .and. called_in(f, procs(pid)%dname(j)%s, .false.)) then
                pproc(j) = implicit_proc()
                pty(j) = implicit_type(procs(pid)%dname(j)%s)
                procs(pid)%dty(j) = TY_I8
            end if
        end do
        ! A scalar dummy given only a type and referenced as a function
        ! (REAL F, then F(X)): a dummy function with an implicit interface,
        ! as FORTRAN 77 takes it (NSWC's QXRRD, CPSC).
        do j = 1, nd
            if (pproc(j) /= 0) cycle
            if (.not. (is_numeric(procs(pid)%dty(j)) .or. procs(pid)%dty(j) == TY_L)) cycle
            if (procs(pid)%drank(j) /= 0 .or. procs(pid)%dintent(j) /= 0 .or. procs(pid)%dopt(j) .or. &
                procs(pid)%dalloc(j) .or. procs(pid)%dpointer(j) .or. procs(pid)%dtarget(j)) cycle
            if (.not. called_in(f, procs(pid)%dname(j)%s, .false.)) cycle
            pproc(j) = implicit_proc()
            pty(j) = procs(pid)%dty(j)
            procs(pid)%dty(j) = TY_I8
        end do
        do j = 1, nd
            if (procs(pid)%dty(j) == TY_NONE) then
                if (scopes(sc)%implicit_none) &
                    call error_at(kid(args, j), 'dummy argument "'//procs(pid)%dname(j)%s//'" has no type')
                ! Implicitly typed, without INTENT: a function's is INTENT(IN)
                ! unless the function may change it (as for a declared one).
                procs(pid)%dty(j) = implicit_type(procs(pid)%dname(j)%s)
                if (.not. procs(pid)%is_sub) then
                    if (procs(pid)%pure .or. procs(pid)%elemental) then
                        procs(pid)%dintent(j) = INTENT_IN
                    else if (has_body(f)) then
                        if (.not. changes_dummy(f, procs(pid)%dname(j)%s)) procs(pid)%dintent(j) = INTENT_IN
                    end if
                end if
            end if
        end do
        call locate(f)
        if (procs(pid)%rty == TY_NONE .and. .not. procs(pid)%is_sub) then
            if (scopes(sc)%implicit_none) call error('the result "'//procs(pid)%rname//'" of "'//fname//'" has no type')
            procs(pid)%rty = implicit_type(procs(pid)%rname)
        end if
        if (procs(pid)%elemental) then
            if (any(procs(pid)%drank > 0) .or. procs(pid)%rrank > 0) &
                call error('the arguments and result of ELEMENTAL function "'//fname//'" must be scalars')
        end if
        call expand_dummies(pid, ddt, dlo)
        nd = procs(pid)%nd
        allocate (procs(pid)%dproc(nd), procs(pid)%dprocptr(nd), procs(pid)%dprocty(nd))
        procs(pid)%dproc = 0
        procs(pid)%dprocptr = .false.
        procs(pid)%dprocty = TY_NONE
        do j = 1, procs(pid)%ono
            procs(pid)%dproc(procs(pid)%ofirst(j)) = pproc(j)
            procs(pid)%dprocptr(procs(pid)%ofirst(j)) = pptr(j)
            procs(pid)%dprocty(procs(pid)%ofirst(j)) = pty(j)
        end do
        ! Storage for the arguments and the result.
        do j = 1, nd
            ty = procs(pid)%dty(j)
            if (procs(pid)%drank(j) == 0) then
                procs(pid)%dstore(j) = new_slot(bank_of(ty), procs(pid)%dname(j)%s, .false.)
            else
                a = new_array(procs(pid)%dname(j)%s, procs(pid)%drank(j))
                call set_array_type(a, ty)
                prog%arrays(a)%any_type = procs(pid)%dany(j)
                prog%arrays(a)%lo(1:procs(pid)%drank(j)) = dlo(1:procs(pid)%drank(j), j)
                prog%arrays(a)%assumed_rank = procs(pid)%dassumed_rank(j)
                procs(pid)%dstore(j) = a
            end if
            if (procs(pid)%dopt(j)) then
                procs(pid)%dpres(j) = new_slot(BANK_LOGICAL, '', .false.)
                if (procs(pid)%drank(j) == 0) then
                    call add_optional(bank_of(ty), procs(pid)%dstore(j), procs(pid)%dpres(j))
                else
                    call add_optional(0, procs(pid)%dstore(j), procs(pid)%dpres(j))
                end if
            end if
        end do
        ty = procs(pid)%rty
        if (procs(pid)%is_sub) then
            procs(pid)%rstore = 0
        else if (ty == TY_DT) then
            ! The result's leaves; arrays are allocated on entry.
            procs(pid)%rstore = 0
            allocate (procs(pid)%rl_store(dtypes(procs(pid)%rdt)%nleaf))
            do j = 1, dtypes(procs(pid)%rdt)%nleaf
                procs(pid)%rl_store(j) = leaf_storage(procs(pid)%rname//'%'//dtypes(procs(pid)%rdt)%leaves(j)%path, &
                                                      dtypes(procs(pid)%rdt)%leaves(j), procs(pid)%rrank)
            end do
        else if (procs(pid)%rrank == 0 .and. .not. procs(pid)%rptr_scalar) then
            procs(pid)%rstore = new_slot(bank_of(ty), procs(pid)%rname, .false.)
            if (ty == TY_STR .and. .not. procs(pid)%rcdeferred .and. procs(pid)%rlen_node == 0) &
                prog%cinit(procs(pid)%rstore)%s = ' '
        else
            a = new_array(procs(pid)%rname, max(procs(pid)%rrank, 1))
            call set_array_type(a, ty)
            if (procs(pid)%rptr_scalar .and. ty == TY_STR) prog%arrays(a)%clen = procs(pid)%rptr_clen
            prog%arrays(a)%is_allocatable = procs(pid)%ralloc .and. .not. procs(pid)%rpointer
            prog%arrays(a)%is_pointer = procs(pid)%rpointer
            procs(pid)%rstore = a
        end if
        ! The storage that callers bind to.
        procs(pid)%xstore = procs(pid)%dstore
        procs(pid)%xpres = procs(pid)%dpres
        procs(pid)%xrstore = procs(pid)%rstore
        if (allocated(procs(pid)%rl_store)) procs(pid)%xrl = procs(pid)%rl_store
        cur_scope = msc
        unit_scope = msc
        if (gen_keep > 0) then
            ! The procedure shares its name with a generic interface.
            id = find_in_scope(msc, fname)
            syms(id)%ty = procs(pid)%rty
        else
            id = add_symbol(fname, procs(pid)%rty, 0, .false.)
        end if
        syms(id)%proc = pid
        syms(id)%rank = procs(pid)%rrank
    contains
        !> Whether the dummy being declared is a scalar TARGET structure
        !> (TYPE, not POINTER, ALLOCATABLE or VALUE) that some => in the
        !> program targets as a whole (pointers to its components are
        !> pointers to the actual's, as for other TARGET dummies), of a type
        !> with a heap and with array or deferred-length components: passed
        !> as a handle.
        logical function target_handle_dummy() result(yes)
            integer :: m
            yes = .false.
            if (sdt == 0 .or. shape /= 0 .or. procs(pid)%elemental) return
            if (iand(attrs, DECL_TARGET) == 0) return
            if (iand(attrs, DECL_CLASS + DECL_POINTER + DECL_ALLOCATABLE + DECL_VALUE) /= 0) return
            if (dtypes(sdt)%heap == 0 .or. dtypes(sdt)%abstract) return
            if (.not. allocated(whole_target_names)) return
            if (index(whole_target_names, '|'//nm//'|') == 0) return
            do m = 1, dtypes(sdt)%nleaf
                if (dtypes(sdt)%leaves(m)%rank /= 0 .or. dtypes(sdt)%leaves(m)%deferred) yes = .true.
            end do
        end function target_handle_dummy

        !> Whether expression n names a variable not known here (in the
        !> scratch scope of PARAMETERs and USEs).
        recursive logical function unknown_names(n) result(yes)
            integer, value :: n
            integer :: q
            yes = .false.
            if (n == 0) return
            if (nodes(n)%kind == N_NAME) then
                yes = lookup(nodes(n)%name) == 0
                ! (The function's own name or result, kind(f) in its body: a
                ! local, not an external function of that name.)
                if (.not. procs(pid)%is_sub) yes = yes .or. nodes(n)%name == procs(pid)%rname .or. &
                                                   nodes(n)%name == nodes(f)%name
                return
            end if
            if (nodes(n)%kind == N_KWARG) then
                yes = unknown_names(nodes(n)%a)
                return
            end if
            yes = unknown_names(nodes(n)%a) .or. unknown_names(nodes(n)%b)
            do q = 1, nkids(n)
                if (unknown_names(kid(n, q))) yes = .true.
            end do
        end function unknown_names

        !> Whether declaration d declares a dummy or the result of pid.
        logical function declares_interface(d) result(yes)
            integer, value :: d
            integer :: q, r
            yes = .false.
            do q = 1, nkids(d)
                if (.not. procs(pid)%is_sub .and. nodes(kid(d, q))%name == procs(pid)%rname) yes = .true.
                do r = 1, nd
                    if (procs(pid)%dname(r)%s == nodes(kid(d, q))%name) yes = .true.
                end do
            end do
        end function declares_interface

        !> Kind expression n, kind(x) of a dummy x already declared, as a
        !> literal; otherwise n itself.
        integer function dummy_kind(n) result(r)
            integer, value :: n
            integer :: q, x
            r = n
            if (nodes(n)%kind /= N_CALL .or. nodes(n)%name /= 'kind' .or. nkids(n) /= 1) return
            x = kid(n, 1)
            if (nodes(x)%kind /= N_NAME) return
            do q = 1, nd
                if (procs(pid)%dname(q)%s /= nodes(x)%name .or. procs(pid)%dty(q) == TY_NONE) cycle
                if (procs(pid)%dty(q) == TY_DT) return
                r = new_node(N_INT, nodes(n)%line, nodes(n)%col)
                nodes(r)%name = int_str(int(kind_of(procs(pid)%dty(q)), kind=i8))
                return
            end do
        end function dummy_kind

        !> Whether the values in PARAMETER declaration d use a dummy argument.
        logical function uses_dummies(d) result(yes)
            integer, value :: d
            integer :: q, r
            yes = .false.
            do q = 1, nkids(d)
                if (nodes(kid(d, q))%a == 0) cycle
                do r = 1, nkids(nodes(f)%a)
                    if (refers_to(nodes(kid(d, q))%a, nodes(kid(nodes(f)%a, r))%name)) yes = .true.
                end do
                ! (And the result: big = huge(modint) in FUNCTION modint.)
                if (refers_to(nodes(kid(d, q))%a, nodes(f)%name)) yes = .true.
                if (allocated(procs(pid)%rname)) then
                    if (len(procs(pid)%rname) > 0) then
                        if (refers_to(nodes(kid(d, q))%a, procs(pid)%rname)) yes = .true.
                    end if
                end if
            end do
        end function uses_dummies
        subroutine assumed_only()
            call error('the bounds of dummy array "'//nm//'" must all be assumed, as in '//nm// &
                       '(:), or all given, as in '//nm//'(n) or '//nm//'(*)')
        end subroutine assumed_only

        !> Explicit-shape dummy array nm (dummy j) of derived type, with
        !> declared shape shp: received as an assumed-shape array with the
        !> declared (constant) lower bounds; on entry its extents are checked
        !> against the declared ones (sequence association, as with an
        !> array element or an actual of another shape, is not supported).
        subroutine dt_explicit_shape(shp)
            integer, value :: shp
            integer :: d, sp
            integer, allocatable :: ipid(:), inode(:)
            type(name_t), allocatable :: inm(:)
            do d = 1, nkids(shp)
                sp = kid(shp, d)
                if (nodes(sp)%kind == N_RANGE) then
                    if (nodes(sp)%ival == 1) call error('assumed-size dummy arrays of derived type, as in '// &
                                                        nm//'(*), are not supported yet')
                    if (nodes(sp)%a /= 0) then
                        if (.not. is_const_scalar(nodes(sp)%a)) &
                            call error('explicit-shape dummy arrays of derived type are supported only with '// &
                                       'constant lower bounds')
                        dlo(d, j) = const_int(nodes(sp)%a)
                    end if
                end if
            end do
            if (.not. allocated(dt_shape_pid)) then
                allocate (dt_shape_pid(16), dt_shape_node(16), dt_shape_name(16))
            else if (ndt_shape == size(dt_shape_pid)) then
                allocate (ipid(2*ndt_shape), inode(2*ndt_shape), inm(2*ndt_shape))
                ipid(1:ndt_shape) = dt_shape_pid
                inode(1:ndt_shape) = dt_shape_node
                inm(1:ndt_shape) = dt_shape_name
                call move_alloc(ipid, dt_shape_pid)
                call move_alloc(inode, dt_shape_node)
                call move_alloc(inm, dt_shape_name)
            end if
            ndt_shape = ndt_shape + 1
            dt_shape_pid(ndt_shape) = pid
            dt_shape_node(ndt_shape) = shp
            dt_shape_name(ndt_shape)%s = nm
        end subroutine dt_explicit_shape

        !> PROCEDURE(iface) declarations of dummies.
        subroutine procedure_dummies(d)
            integer, value :: d
            integer :: ii, jj, ee, ipid, at
            at = int(nodes(d)%ival)
            do ii = 1, nkids(d)
                ee = kid(d, ii)
                call locate(ee)
                jj = 0
                do a = 1, nd
                    if (procs(pid)%dname(a)%s == nodes(ee)%name) jj = a
                end do
                if (jj == 0) then
                    if (nodes(ee)%name == procs(pid)%rname) &
                        call error('procedure pointer results are not supported yet')
                    cycle
                end if
                if (procs(pid)%dty(jj) /= TY_NONE) call error('"'//nodes(ee)%name//'" is already declared')
                ipid = interface_proc(nodes(d)%name)
                if (iand(at, DECL_INTENT_IN + DECL_INTENT_OUT + DECL_INTENT_INOUT) /= 0 .and. &
                    iand(at, DECL_POINTER) == 0) &
                    call error('dummy procedure "'//nodes(ee)%name//'" cannot have INTENT, unless it is a POINTER')
                if (nodes(ee)%b /= 0 .or. nodes(d)%b /= 0) call error('a procedure cannot be an array')
                if (procs(pid)%elemental) call error('ELEMENTAL procedures cannot have dummy procedures')
                pproc(jj) = ipid
                pptr(jj) = iand(at, DECL_POINTER) /= 0
                procs(pid)%dty(jj) = TY_I8
                if (iand(at, DECL_OPTIONAL) /= 0) procs(pid)%dopt(jj) = .true.
                if (iand(at, DECL_INTENT_IN) /= 0) procs(pid)%dintent(jj) = INTENT_IN
                if (iand(at, DECL_INTENT_OUT) /= 0) procs(pid)%dintent(jj) = INTENT_OUT
                if (iand(at, DECL_INTENT_INOUT) /= 0) procs(pid)%dintent(jj) = INTENT_INOUT
                if (.not. procs(pid)%is_sub .and. procs(pid)%dintent(jj) == 0) procs(pid)%dintent(jj) = INTENT_IN
            end do
        end subroutine procedure_dummies

        logical function module_compiled(name) result(yes)
            character(*), intent(in) :: name
            integer :: q
            yes = .false.
            do q = 1, nmods
                if (mods(q)%name == name) yes = .true.
            end do
        end function module_compiled
    end subroutine declare_function

    !> The procedure whose interface PROCEDURE(name) gives.
    module integer function interface_proc(name) result(ipid)
        character(*), intent(in) :: name
        integer :: id
        if (len(name) == 0) call error('PROCEDURE() without an interface is not supported yet')
        id = lookup(name)
        ipid = 0
        if (id > 0) ipid = syms(id)%proc
        if (ipid == 0) call error('"'//name//'" is not an interface or a procedure with an explicit interface')
    end function interface_proc

    !> A procedure node without a body: name, subroutine or function, its
    !> dummies (names x1, x2, ...) declared by type ty(k), derived type
    !> dt(k) and rank r(k) (101: rank 1, assumed-size), and its result type
    !> rty (for a function).
    module recursive integer function made_proc(name, is_sub, ty, dt, r, rty) result(pid)
        character(*), intent(in) :: name
        logical, intent(in) :: is_sub
        integer, intent(in) :: ty(:), dt(:), r(:), rty
        integer :: f, args, k, nm, saved, usaved, sc
        f = new_node(N_FUNCTION, at_line, at_col)
        nodes(f)%name = name
        if (is_sub) nodes(f)%op = 1
        args = new_node(N_ARGLIST, at_line, at_col)
        nodes(f)%a = args
        do k = 1, size(ty)
            nm = new_node(N_NAME, at_line, at_col)
            nodes(nm)%name = 'x'//int_str(int(k, kind=i8))
            call add_kid(args, nm)
            call add_kid(f, made_decl('x'//int_str(int(k, kind=i8)), ty(k), dt(k), r(k)))
        end do
        if (.not. is_sub) call add_kid(f, made_decl(name, rty, 0, 0))
        saved = cur_scope
        usaved = unit_scope
        sc = push_scope(saved)
        call declare_function(f, sc)
        pid = nprocs
        procs(pid)%abstract_iface = .true.
        cur_scope = saved
        unit_scope = usaved
    contains
        !> For made_proc: an N_DECL declaring dummy ename of type ety (derived type
        !> edt) and rank er; er < 0 for a dummy procedure (EXTERNAL, typed if a
        !> function).
        integer function made_decl(ename, ety, edt, er) result(d)
            character(*), intent(in) :: ename
            integer, value :: ety, edt, er
            integer :: e, kn, sh, dm, rg
            d = new_node(N_DECL, at_line, at_col)
            kn = 0
            if (er < 0) then
                ! (A dummy procedure: EXTERNAL, typed if a function.)
                nodes(d)%ival = DECL_EXTERNAL
                if (ety == TY_NONE) then
                    nodes(d)%op = BASE_IMPLICIT
                    e = new_node(N_ENTITY, at_line, at_col)
                    nodes(e)%name = ename
                    call add_kid(d, e)
                    return
                end if
            end if
            select case (ety)
            case (TY_I4, TY_I8, TY_I1, TY_I2)
                nodes(d)%op = BASE_INTEGER
                kn = kind_of(ety)
            case (TY_R4, TY_R8, TY_R16)
                nodes(d)%op = BASE_REAL
                kn = kind_of(ety)
            case (TY_C4, TY_C8)
                nodes(d)%op = BASE_COMPLEX
                kn = merge(4, 8, ety == TY_C4)
            case (TY_L, TY_L1, TY_L2, TY_L8)
                nodes(d)%op = BASE_LOGICAL
                kn = kind_of(ety)
            case (TY_STR)
                nodes(d)%op = BASE_CHARACTER
                nodes(d)%ival = ior(nodes(d)%ival, int(DECL_LEN_STAR, kind=kind(nodes(d)%ival)))
            case (TY_DT)
                nodes(d)%op = BASE_DERIVED
                nodes(d)%name = dtypes(edt)%name
            case default
                call error('this argument cannot be passed through an implicit interface')
            end select
            if (kn /= 0) then
                call set_a(d, new_node(N_INT, at_line, at_col))
                nodes(nodes(d)%a)%name = int_str(int(kn, kind=i8))
                nodes(nodes(d)%a)%ival = kn
            end if
            e = new_node(N_ENTITY, at_line, at_col)
            nodes(e)%name = ename
            if (er == 101) then
                sh = new_node(N_SHAPE, at_line, at_col)
                rg = new_node(N_RANGE, at_line, at_col)
                nodes(rg)%ival = 1
                call add_kid(sh, rg)
                nodes(e)%b = sh
            else if (er > 0) then
                sh = new_node(N_SHAPE, at_line, at_col)
                do dm = 1, er
                    rg = new_node(N_RANGE, at_line, at_col)
                    call add_kid(sh, rg)
                end do
                nodes(e)%b = sh
            end if
            call add_kid(d, e)
        end function made_decl
    end function made_proc

    !> The placeholder interface of dummy procedures with implicit interfaces.
    module recursive integer function implicit_proc() result(pid)
        integer, allocatable :: none(:)
        integer :: keep_l, keep_c
        if (implicit_pid == 0) then
            allocate (none(0))
            keep_l = at_line
            keep_c = at_col
            implicit_pid = made_proc('$implicit', .true., none, none, none, TY_NONE)
            procs(implicit_pid)%implicit_iface = .true.
            at_line = keep_l
            at_col = keep_c
        end if
        pid = implicit_pid
    end function implicit_proc

    !> A new walk of the syntax tree, with no node seen yet: its number, for
    !> walk_seen and walk_end.
    module integer function walk_begin() result(k)
        type(walk_marks_t), allocatable :: t(:)
        if (.not. allocated(walks)) allocate (walks(8))
        if (nwalks == size(walks)) then
            allocate (t(2*size(walks)))
            t(1:nwalks) = walks(1:nwalks)
            call move_alloc(t, walks)
        end if
        nwalks = nwalks + 1
        k = nwalks
        if (.not. allocated(walks(k)%m)) then
            allocate (walks(k)%m(size(nodes)), walks(k)%set(256))
            walks(k)%m = .false.
        else if (size(walks(k)%m) < size(nodes)) then
            ! (All clear, from the walk that used it last.)
            deallocate (walks(k)%m)
            allocate (walks(k)%m(size(nodes)))
            walks(k)%m = .false.
        end if
        walks(k)%nset = 0
    end function walk_begin

    !> Whether walk k has seen node n already; if not, n is seen from now.
    !> (A node added since the walk began counts as seen.)
    module logical function walk_seen(k, n) result(yes)
        integer, value :: k, n
        integer, allocatable :: t(:)
        yes = .true.
        if (n > size(walks(k)%m)) return
        yes = walks(k)%m(n)
        if (yes) return
        walks(k)%m(n) = .true.
        if (walks(k)%nset == size(walks(k)%set)) then
            allocate (t(2*size(walks(k)%set)))
            t(1:walks(k)%nset) = walks(k)%set(1:walks(k)%nset)
            call move_alloc(t, walks(k)%set)
        end if
        walks(k)%nset = walks(k)%nset + 1
        walks(k)%set(walks(k)%nset) = n
    end function walk_seen

    !> The end of walk k, the last begun: its marks cleared.
    module subroutine walk_end(k)
        integer, value :: k
        walks(k)%m(walks(k)%set(1:walks(k)%nset)) = .false.
        walks(k)%nset = 0
        nwalks = k - 1
    end subroutine walk_end

    !> Whether name is called in the statements of procedure f: with CALL
    !> (calls), or as a function (otherwise; with arguments, or also without
    !> them, name(), if no_args).
    module recursive logical function called_in(f, name, calls, no_args) result(yes)
        integer, value :: f
        character(*), intent(in) :: name
        logical, intent(in) :: calls
        logical, intent(in), optional :: no_args
        integer :: least, wk
        least = 1
        if (present(no_args)) then
            if (no_args) least = 0
        end if
        wk = walk_begin()
        yes = walk(f)
        call walk_end(wk)
    contains
        recursive logical function walk(n) result(found)
            integer, value :: n
            integer :: i
            found = .false.
            ! (Some fields hold numbers, not nodes; each node is seen once.)
            if (n <= 0 .or. n > size(nodes)) return
            if (walk_seen(wk, n)) return
            if (calls) then
                if (nodes(n)%kind == N_CALL_STMT .and. nodes(n)%a == 0 .and. nodes(n)%name == name) found = .true.
            else
                if (nodes(n)%kind == N_CALL .and. nodes(n)%name == name .and. nkids(n) >= least) found = .true.
            end if
            if (found) return
            if (nodes(n)%kind == N_DECL .or. nodes(n)%kind == N_ARGLIST) return
            if (walk(nodes(n)%a)) found = .true.
            if (.not. found .and. walk(nodes(n)%b)) found = .true.
            ! (In N_TYPEDEF and N_FUNCTION, c is a flag or a base type: as a
            ! node, it led a LOGICAL FUNCTION to another unit's calls.)
            if (.not. found .and. nodes(n)%kind /= N_FUNCTION .and. nodes(n)%kind /= N_TYPEDEF) then
                if (walk(nodes(n)%c)) found = .true.
            end if
            if (.not. found .and. walk(nodes(n)%d)) found = .true.
            do i = 1, nkids(n)
                if (found) exit
                if (walk(kid(n, i))) found = .true.
            end do
        end function walk
    end function called_in

    !> A call n (function or CALL) through dummy procedure id with an implicit
    !> interface: an interface is made from its arguments, and n becomes a
    !> call of it through the dummy's value.
    module recursive subroutine implicit_call(n, id)
        integer, value :: n, id
        integer :: k, a, sdt, ipid, i, v
        integer, allocatable :: ty(:), dt(:), r(:)
        character(:), allocatable :: key, what
        logical :: is_sub
        logical, allocatable :: seq(:)
        type(name_t), allocatable :: ktmp(:)
        integer, allocatable :: itmp(:)
        call locate(n)
        is_sub = nodes(n)%kind == N_CALL_STMT
        what = 'dummy procedure "'//syms(id)%name//'"'
        if (.not. is_sub .and. syms(id)%ty == TY_NONE) &
            call error('"'//syms(id)%name//'" is used as a function, but it has no type; declare it, as in '// &
                       'real, external :: '//syms(id)%name)
        if (is_sub .and. syms(id)%ty /= TY_NONE) &
            call error('"'//syms(id)%name//'" is declared as a function; use it in an expression, not with CALL')
        allocate (ty(nkids(n)), dt(nkids(n)), r(nkids(n)), seq(nkids(n)))
        seq = .false.
        key = merge('S', 'F', is_sub)//int_str(int(syms(id)%ty, kind=i8))//':'//syms(id)%name
        do k = 1, nkids(n)
            a = kid(n, k)
            if (nodes(a)%kind == N_KWARG) call error_at(a, 'keyword arguments need an explicit interface')
            if (nodes(a)%kind == N_NAME) then
                i = lookup(nodes(a)%name)
                if (i > 0) then
                    if (syms(i)%proc > 0 .or. syms(i)%pslot > 0) then
                        ! A procedure: a dummy procedure of the interface (rank
                        ! -1), EXTERNAL, of the procedure's type if a function.
                        dt(k) = 0
                        ty(k) = syms(i)%ty
                        if (syms(i)%proc > 0) then
                            if (procs(syms(i)%proc)%is_sub) ty(k) = TY_NONE
                        end if
                        r(k) = -1
                        key = key//',P'//int_str(int(ty(k), kind=i8))
                        cycle
                    end if
                end if
            end if
            dt(k) = 0
            if (is_struct(a, sdt)) then
                ty(k) = TY_DT
                dt(k) = sdt
            else
                ty(k) = value_type(a)
            end if
            r(k) = rank_of(a)
            ! (An element of an array variable, of intrinsic type other than
            ! CHARACTER: the procedure may take it as a scalar or as an
            ! array that starts there, CALL F(N, V(4)) for RVEC(N).)
            if (r(k) == 0 .and. nodes(a)%kind == N_CALL .and. ty(k) /= TY_DT .and. ty(k) /= TY_STR) then
                i = lookup(nodes(a)%name)
                if (i > 0) then
                    if (syms(i)%rank > 0 .and. syms(i)%proc == 0) then
                        seq(k) = .true.
                        r(k) = 1
                    end if
                end if
            end if
            key = key//','//int_str(int(ty(k), kind=i8))//'/'//int_str(int(dt(k), kind=i8))//'/'//int_str(int(r(k), kind=i8))
            if (seq(k)) key = key//'e'
        end do
        ipid = 0
        if (allocated(made_keys)) then
            do i = 1, size(made_keys)
                if (made_keys(i)%s == key) ipid = made_pids(i)
            end do
        else
            allocate (made_keys(0), made_pids(0))
        end if
        if (ipid == 0) then
            ! (An element's dummy is assumed-size, r = 101.)
            ipid = made_proc('$ifc'//int_str(int(size(made_keys) + 1, kind=i8)), is_sub, ty, dt, &
                             merge(101, r, seq), syms(id)%ty)
            procs(ipid)%made_iface = .true.
            procs(ipid)%dseq = seq
            procs(ipid)%rname = syms(id)%name
            ktmp = [made_keys, name_t(key)]
            call move_alloc(ktmp, made_keys)
            itmp = [made_pids, ipid]
            call move_alloc(itmp, made_pids)
            call locate(n)
        end if
        v = new_node(N_NAME, nodes(n)%line, nodes(n)%col)
        nodes(v)%name = syms(id)%name//'$pv'
        nodes(n)%name = proc_alias(ipid)
        nodes(n)%c = v
        nodes(n)%branches = -5
        if (len(what) < 0) continue
    end subroutine implicit_call

    !> The interface blocks of procedure f that describe its dummy procedures:
    !> each becomes a procedure without a body (in a scope of its own), and
    !> its node is marked with it, so that it is not taken as describing an
    !> external procedure.
    module recursive subroutine declare_dummy_interfaces(f, msc)
        integer, value :: f, msc
        integer :: k, s, i, e, j, args, sc, saved, usaved
        logical :: is_dummy
        args = nodes(f)%a
        do k = 1, nkids(f)
            s = kid(f, k)
            if (nodes(s)%kind /= N_INTERFACE) cycle
            if (nodes(s)%op == 1 .or. nodes(s)%name /= '') cycle
            do i = 1, nkids(s)
                e = kid(s, i)
                if (nodes(e)%kind /= N_FUNCTION) cycle
                is_dummy = .false.
                do j = 1, nkids(args)
                    if (nodes(kid(args, j))%name == nodes(e)%name) is_dummy = .true.
                end do
                if (.not. is_dummy) cycle
                saved = cur_scope
                usaved = unit_scope
                sc = push_scope(msc)
                call declare_function(e, sc)
                procs(nprocs)%abstract_iface = .true.
                cur_scope = saved
                unit_scope = usaved
                nodes(e)%kind = N_NAME
                nodes(e)%branches = nprocs
            end do
        end do
    end subroutine declare_dummy_interfaces

    !> Whether the interfaces of procedures a and b agree (arguments and result).
    module logical function same_interface(a, b) result(yes)
        integer, value :: a, b
        integer :: i
        ! An implicit interface agrees with any procedure.
        yes = .true.
        if (procs(a)%implicit_iface .or. procs(b)%implicit_iface) return
        yes = .false.
        if (procs(a)%is_sub .neqv. procs(b)%is_sub) return
        if (procs(a)%nd /= procs(b)%nd) return
        do i = 1, procs(a)%nd
            if (procs(a)%dty(i) /= procs(b)%dty(i)) return
            if (procs(a)%drank(i) /= procs(b)%drank(i) .and. .not. (seq_dummy(a, i) .and. procs(b)%dproc(i) == 0 &
                .and. .not. procs(b)%dalloc(i) .and. .not. procs(b)%dpointer(i)) .and. &
                .not. array_sequence(i)) return
            if (procs(a)%dproc(i) /= 0 .neqv. procs(b)%dproc(i) /= 0) return
        end do
        if (.not. procs(a)%is_sub) then
            if (procs(a)%rty /= procs(b)%rty .or. procs(a)%rrank /= procs(b)%rrank) return
            if (procs(a)%rty == TY_DT .and. procs(a)%rdt /= procs(b)%rdt) return
        end if
        yes = .true.
    contains
        !> Whether dummy i of b is an explicit-shape or assumed-size array
        !> and that of a an array of another rank (an interface made from a
        !> call passing x(n) to b's x(n,1), as quality's CHI_MEASURE calls
        !> SAMPLE_ROUTINE): sequence association, b's dummy taking the
        !> elements in order.
        logical function array_sequence(i) result(ok)
            integer, value :: i
            ok = .false.
            if (procs(a)%drank(i) == 0 .or. procs(b)%drank(i) == 0) return
            if (.not. allocated(procs(b)%dshape)) return
            if (i > size(procs(b)%dshape)) return
            ok = procs(b)%dshape(i) /= 0 .and. procs(b)%dproc(i) == 0 .and. .not. procs(b)%dalloc(i) .and. &
                 .not. procs(b)%dpointer(i)
        end function array_sequence
    end function same_interface

    !> Whether dummy i of interface pid, made from a call, was given an array
    !> element: it agrees with a scalar dummy or an array of any rank.
    module logical function seq_dummy(pid, i) result(yes)
        integer, value :: pid, i
        yes = .false.
        if (.not. allocated(procs(pid)%dseq)) return
        if (i > size(procs(pid)%dseq)) return
        yes = procs(pid)%dseq(i)
    end function seq_dummy

    !> The table of interface pid, for calls through dummies and pointers.
    module integer function ptab_of(pid) result(t)
        integer, value :: pid
        integer, allocatable :: tmp(:)
        do t = 1, nptab
            if (ptab_iface(t) == pid) return
        end do
        if (.not. allocated(ptab_iface)) allocate (ptab_iface(8))
        if (nptab == size(ptab_iface)) then
            allocate (tmp(2*nptab))
            tmp(1:nptab) = ptab_iface(1:nptab)
            call move_alloc(tmp, ptab_iface)
        end if
        nptab = nptab + 1
        ptab_iface(nptab) = pid
        t = nptab
    end function ptab_of

    !> Procedure pid may be called through dummies and pointers.
    module subroutine add_ptarget(pid)
        integer, value :: pid
        integer, allocatable :: tmp(:)
        if (nptarget > 0) then
            if (any(ptargets(1:nptarget) == pid)) return
        end if
        if (.not. allocated(ptargets)) allocate (ptargets(8))
        if (nptarget == size(ptargets)) then
            allocate (tmp(2*nptarget))
            tmp(1:nptarget) = ptargets(1:nptarget)
            call move_alloc(tmp, ptargets)
        end if
        nptarget = nptarget + 1
        ptargets(nptarget) = pid
    end subroutine add_ptarget

    !> The value of procedure k (a name, a procedure dummy or pointer, or
    !> null()) given where the interface of ipid is expected: a node of the
    !> procedure's number (or of the variable holding it).
    module recursive integer function proc_value(k, ipid, what) result(v)
        integer, value :: k, ipid
        character(*), intent(in) :: what
        integer :: id, t
        call locate(k)
        if (nodes(k)%kind == N_CALL .and. nodes(k)%name == 'null' .and. nkids(k) == 0) then
            v = i8_value(0)
            return
        end if
        if (nodes(k)%kind == N_COMPONENT) k = canon_leaf(k)
        if (nodes(k)%kind == N_NAME .or. nodes(k)%kind == N_CALL) then
            id = lookup(nodes(k)%name)
            if (id > 0) then
                if (syms(id)%ppc_iface > 0 .and. syms(id)%proc == 0) then
                    ! A procedure pointer component (its leaf, or an element
                    ! of the leaf of an array of structures): its value.
                    if (.not. same_interface(ppc_proc(syms(id)%ppc_iface), ipid)) &
                        call error('the interface of "'//nodes(k)%name//'" does not match that of '//what)
                    v = k
                    return
                end if
            end if
        end if
        if (nodes(k)%kind /= N_NAME) call error(what//' must be a procedure')
        id = lookup(nodes(k)%name)
        if (id == 0 .and. index(STANDARD_FUNCTIONS, ' '//nodes(k)%name//' ') > 0) &
            call error('intrinsic procedures, such as "'//nodes(k)%name//'", cannot be passed as arguments yet')
        if (id == 0) call error('"'//nodes(k)%name//'" is not declared')
        if (syms(id)%pslot > 0) then
            if (.not. same_interface(syms(id)%proc, ipid)) &
                call error('the interface of "'//nodes(k)%name//'" does not match that of '//what)
            v = new_node(N_NAME, nodes(k)%line, nodes(k)%col)
            nodes(v)%name = nodes(k)%name//'$pv'
            return
        end if
        if (syms(id)%gen > 0 .and. syms(id)%proc == 0) &
            call error('generic "'//nodes(k)%name//'" cannot be passed as a procedure; pass a specific one')
        t = syms(id)%proc
        if (t == 0) call error(what//' must be a procedure, not "'//nodes(k)%name//'"')
        if (procs(t)%abstract_iface) call error('"'//nodes(k)%name//'" is an interface, not a procedure')
        if (procs(t)%elemental .and. .not. procs(ipid)%elemental) then
            if (.not. same_interface(t, ipid)) continue
        end if
        if (.not. same_interface(t, ipid)) &
            call error('the interface of "'//nodes(k)%name//'" does not match that of '//what)
        call add_ptarget(t)
        v = i8_value(t)
    contains
        !> A hidden INTEGER(8) variable holding n.
        integer function i8_value(nv) result(r)
            integer, value :: nv
            integer :: hid, pc
            type(val_t) :: c
            hid = hidden_handle()
            c = constant_int(int(nv, kind=i8), TY_I8)
            pc = emit(OP_MOVI, syms(hid)%slot, c%slot, 0, 0, 0, at_line, at_col)
            r = name_node_of(hid)
        end function i8_value
    end function proc_value

    !> PROCEDURE(iface), POINTER :: names [=> null()]: procedure pointers.
    module recursive subroutine declare_procvar(s)
        integer, value :: s
        integer :: i, e, ipid, attrs, slot, id, k, pc, d, base
        attrs = int(nodes(s)%ival)
        do i = 1, nkids(s)
            e = kid(s, i)
            call locate(e)
            if (is_dummy_or_result(nodes(e)%name)) cycle
            if (iand(attrs, DECL_POINTER) == 0) then
                ! PROCEDURE(type) :: f, an intrinsic type: an external
                ! function of that type, as type, EXTERNAL :: f.
                select case (nodes(s)%name)
                case ('integer'); base = BASE_INTEGER
                case ('real'); base = BASE_REAL
                case ('logical'); base = BASE_LOGICAL
                case ('complex'); base = BASE_COMPLEX
                case ('doubleprecision'); base = BASE_DOUBLE
                case ('doublecomplex'); base = BASE_DCOMPLEX
                case default; base = 0
                end select
                if (base /= 0) then
                    d = new_node(N_DECL, nodes(s)%line, nodes(s)%col)
                    nodes(d)%op = base
                    nodes(d)%a = nodes(s)%a
                    nodes(d)%ival = ior(attrs, DECL_EXTERNAL)
                    call add_kid(d, e)
                    call declare(d)
                    cycle
                end if
            end if
            if (iand(attrs, DECL_POINTER) == 0) then
                ! PROCEDURE(iface) :: f, not a dummy: an external procedure with
                ! that interface, as EXTERNAL with the result's type (the
                ! interface itself not checked).
                d = new_node(N_DECL, nodes(s)%line, nodes(s)%col)
                nodes(d)%op = BASE_IMPLICIT
                if (len(nodes(s)%name) > 0) then
                    ipid = interface_proc(nodes(s)%name)
                    if (.not. procs(ipid)%is_sub) then
                        if (procs(ipid)%rrank /= 0) call error('PROCEDURE(...) for the external function "'// &
                                                               nodes(e)%name//'" of an array result is not '// &
                                                               'supported yet; use an interface block')
                        if (is_int(procs(ipid)%rty)) then
                            nodes(d)%op = BASE_INTEGER
                        else if (is_real(procs(ipid)%rty)) then
                            nodes(d)%op = BASE_REAL
                        else if (is_complex(procs(ipid)%rty)) then
                            nodes(d)%op = BASE_COMPLEX
                        else if (is_logical(procs(ipid)%rty)) then
                            nodes(d)%op = BASE_LOGICAL
                        else
                            call error('PROCEDURE(...) for the external function "'//nodes(e)%name//'" of '// &
                                       type_name(procs(ipid)%rty)//' is not supported yet; use an interface block')
                        end if
                        call set_a(d, int_node(int(kind_of(procs(ipid)%rty), kind=i8)))
                    end if
                end if
                nodes(d)%ival = ior(attrs, DECL_EXTERNAL)
                call add_kid(d, e)
                call declare(d)
                cycle
            end if
            if (nodes(e)%b /= 0 .or. nodes(s)%b /= 0) call error('a procedure pointer cannot be an array')
            if (find_in_scope(cur_scope, nodes(e)%name) > 0) call error('"'//nodes(e)%name//'" is already declared')
            ipid = interface_proc(nodes(s)%name)
            if (nodes(e)%a /= 0) then
                slot = new_slot(BANK_INT, nodes(e)%name, .true., ival=0_i8)
                if (cur_proc > 0 .and. iand(attrs, DECL_SAVE) == 0) &
                    pc = emit(OP_MOVI, slot, new_slot(BANK_INT, '', .true., ival=0_i8), 0, 0, 0, at_line, at_col)
            else
                slot = new_slot(BANK_INT, nodes(e)%name, .false.)
                if (cur_proc > 0 .and. iand(attrs, DECL_SAVE) == 0) &
                    pc = emit(OP_UNDEF, 0, slot, BANK_INT, 0, 0, at_line, at_col)
            end if
            id = add_symbol(nodes(e)%name, procs(ipid)%rty, 0, .false.)
            syms(id)%proc = ipid
            syms(id)%pslot = slot
            syms(id)%rank = procs(ipid)%rrank
            syms(id)%is_pointer = .true.
            k = add_symbol(nodes(e)%name//'$pv', TY_I8, slot, .false.)
            call set_access(nodes(e)%name, attrs)
            call set_protected(nodes(e)%name, attrs)
        end do
    end subroutine declare_procvar

    !> Whether a shape is assumed, as (:, :) or (0:).
    module logical function is_assumed_shape(shape) result(yes)
        integer, value :: shape
        integer :: dm, spec
        yes = .true.
        do dm = 1, nkids(shape)
            spec = kid(shape, dm)
            if (nodes(spec)%kind /= N_RANGE) then
                yes = .false.
            else if (nodes(spec)%b /= 0 .or. nodes(spec)%c /= 0 .or. nodes(spec)%ival /= 0) then
                yes = .false.
            end if
        end do
    end function is_assumed_shape

    !> Replace the dummies of pid by expanded ones: a derived-type dummy
    !> becomes one dummy per leaf, named p%x. The dummies as declared are kept
    !> for matching actual arguments.
    module subroutine expand_dummies(pid, ddt, dlo)
        integer, value :: pid
        integer, intent(in) :: ddt(:)
        integer(i8), intent(inout), allocatable :: dlo(:, :)
        integer :: no, ne, j, m, k, dt, r
        type(name_t), allocatable :: nname(:)
        integer, allocatable :: nty(:), nrank(:), nintent(:), npres(:), nstore(:)
        logical, allocatable :: nanyp(:), ntgt(:), nart(:), nanyt(:)
        logical, allocatable :: nopt(:), nalloc(:), ndefer(:), npointer(:), nptrs(:), ncls(:), nany(:), nascal(:), &
                                nar(:), nlgiven(:)
        integer, allocatable :: nshape(:), nptrdt(:), nloshape(:)
        integer(i8), allocatable :: nlo(:, :)
        no = procs(pid)%nd
        procs(pid)%ono = no
        allocate (procs(pid)%oname(no), procs(pid)%odt(no), procs(pid)%orank(no), procs(pid)%ointent(no), &
                  procs(pid)%ofirst(no), procs(pid)%opointer(no))
        ne = 0
        do j = 1, no
            procs(pid)%oname(j)%s = procs(pid)%dname(j)%s
            procs(pid)%odt(j) = ddt(j)
            procs(pid)%orank(j) = procs(pid)%drank(j)
            ! (A scalar TARGET dummy, held as a scalar pointer, is a scalar.)
            if (procs(pid)%dtarget(j)) procs(pid)%orank(j) = 0
            procs(pid)%ointent(j) = procs(pid)%dintent(j)
            procs(pid)%opointer(j) = ddt(j) /= 0 .and. procs(pid)%dpointer(j) .and. procs(pid)%drank(j) > 0
            procs(pid)%ofirst(j) = ne + 1
            if (ddt(j) == 0) then
                ne = ne + 1
            else
                ne = ne + dtypes(ddt(j))%nleaf
            end if
        end do
        allocate (nname(ne), nty(ne), nrank(ne), nintent(ne), npres(ne), nstore(ne), nopt(ne), nlo(MAX_RANK, ne), &
                  nalloc(ne), ndefer(ne), nshape(ne), npointer(ne), nptrs(ne), nptrdt(ne), ncls(ne), nany(ne), &
                  nascal(ne), nar(ne))
        allocate (nanyp(ne), ntgt(ne), nart(ne), nanyt(ne), nlgiven(ne), nloshape(ne))
        nloshape = 0
        nlgiven = .false.
        nart = .false.
        nany = .false.
        nanyp = .false.
        nanyt = .false.
        ntgt = .false.
        nascal = .false.
        nar = .false.
        nshape = 0
        nptrdt = 0
        ncls = .false.
        npointer = .false.
        nptrs = .false.
        nlo = 1
        k = 0
        do j = 1, no
            dt = ddt(j)
            if (dt == 0) then
                k = k + 1
                nname(k)%s = procs(pid)%dname(j)%s
                nty(k) = procs(pid)%dty(j)
                nrank(k) = procs(pid)%drank(j)
                nintent(k) = procs(pid)%dintent(j)
                nopt(k) = procs(pid)%dopt(j)
                nalloc(k) = procs(pid)%dalloc(j)
                ndefer(k) = procs(pid)%ddefer(j)
                nshape(k) = procs(pid)%dshape(j)
                nloshape(k) = procs(pid)%dlo_shape(j)
                npointer(k) = procs(pid)%dpointer(j)
                nptrs(k) = procs(pid)%dptr_scalar(j)
                nascal(k) = procs(pid)%dalloc_scalar(j)
                nlgiven(k) = procs(pid)%dlen_given(j)
                nar(k) = procs(pid)%dassumed_rank(j)
                nart(k) = procs(pid)%dtarget_arr(j)
                nptrdt(k) = procs(pid)%dptr_dt(j)
                ncls(k) = procs(pid)%dcls(j)
                nany(k) = procs(pid)%dany(j)
                nanyp(k) = procs(pid)%dany_ptr(j)
                nanyt(k) = procs(pid)%dany_target(j)
                ntgt(k) = procs(pid)%dtarget(j)
                nlo(:, k) = dlo(:, j)
            else
                do m = 1, dtypes(dt)%nleaf
                    k = k + 1
                    r = dtypes(dt)%leaves(m)%rank
                    nname(k)%s = procs(pid)%dname(j)%s//'%'//dtypes(dt)%leaves(m)%path
                    nty(k) = dtypes(dt)%leaves(m)%ty
                    nrank(k) = r + procs(pid)%drank(j)
                    if (nrank(k) > MAX_RANK) call error('argument "'//nname(k)%s//'" would have too many dimensions')
                    nintent(k) = procs(pid)%dintent(j)
                    ! The leaves of an OPTIONAL structure are OPTIONAL.
                    nopt(k) = procs(pid)%dopt(j)
                    ! (The leaves of an ALLOCATABLE structure array are ALLOCATABLE.)
                    nalloc(k) = dtypes(dt)%leaves(m)%alloc .or. procs(pid)%dalloc(j)
                    if (dtypes(dt)%leaves(m)%ragged) then
                        if (procs(pid)%drank(j) > 0) call error('arrays of structures whose components have '// &
                                                                'ALLOCATABLE components of their own are not '// &
                                                                'supported yet ("'//nname(k)%s//'")')
                        nty(k) = TY_I8
                        nrank(k) = r - dtypes(dt)%leaves(m)%box_rank
                        nalloc(k) = dtypes(dt)%leaves(m)%alloc
                        ndefer(k) = .false.
                        nlo(1:nrank(k), k) = dtypes(dt)%leaves(m)%lo(dtypes(dt)%leaves(m)%box_rank + 1:r)
                        cycle
                    end if
                    if (dtypes(dt)%leaves(m)%alloc .and. procs(pid)%drank(j) > 0 .and. &
                        dtypes(dt)%leaves(m)%ptr_dt == 0) then
                        ! An ALLOCATABLE array of each element: box numbers.
                        nty(k) = TY_I8
                        nrank(k) = procs(pid)%drank(j)
                        nalloc(k) = procs(pid)%dalloc(j)
                        ndefer(k) = .false.
                        nlo(1:nrank(k), k) = dlo(1:nrank(k), j)
                        cycle
                    end if
                    ndefer(k) = dtypes(dt)%leaves(m)%deferred
                    npointer(k) = dtypes(dt)%leaves(m)%pointer .or. procs(pid)%opointer(j)
                    nptrs(k) = dtypes(dt)%leaves(m)%ptr_scalar
                    nascal(k) = dtypes(dt)%leaves(m)%alloc_scalar
                    nptrdt(k) = dtypes(dt)%leaves(m)%ptr_dt
                    nlo(1:r, k) = dtypes(dt)%leaves(m)%lo(1:r)
                    nlo(r + 1:nrank(k), k) = dlo(1:procs(pid)%drank(j), j)
                    if (procs(pid)%dtarget(j) .and. target_leaf(dtypes(dt)%leaves(m))) then
                        ! A scalar component of a TARGET structure: a scalar
                        ! pointer to the actual's component.
                        ntgt(k) = .true.
                        nrank(k) = 1
                        nptrs(k) = .true.
                    end if
                end do
            end if
        end do
        npres = 0
        nstore = 0
        call move_alloc(nname, procs(pid)%dname)
        call move_alloc(nty, procs(pid)%dty)
        call move_alloc(nrank, procs(pid)%drank)
        call move_alloc(nintent, procs(pid)%dintent)
        call move_alloc(npres, procs(pid)%dpres)
        call move_alloc(nstore, procs(pid)%dstore)
        call move_alloc(nopt, procs(pid)%dopt)
        call move_alloc(nalloc, procs(pid)%dalloc)
        call move_alloc(ndefer, procs(pid)%ddefer)
        call move_alloc(nshape, procs(pid)%dshape)
        call move_alloc(nloshape, procs(pid)%dlo_shape)
        call move_alloc(npointer, procs(pid)%dpointer)
        call move_alloc(nptrs, procs(pid)%dptr_scalar)
        call move_alloc(nascal, procs(pid)%dalloc_scalar)
        call move_alloc(nlgiven, procs(pid)%dlen_given)
        call move_alloc(nar, procs(pid)%dassumed_rank)
        call move_alloc(nart, procs(pid)%dtarget_arr)
        call move_alloc(nptrdt, procs(pid)%dptr_dt)
        call move_alloc(ncls, procs(pid)%dcls)
        call move_alloc(nany, procs(pid)%dany)
        call move_alloc(nanyp, procs(pid)%dany_ptr)
        call move_alloc(nanyt, procs(pid)%dany_target)
        call move_alloc(ntgt, procs(pid)%dtarget)
        call move_alloc(nlo, dlo)
        procs(pid)%nd = ne
    contains
        !> Whether leaf lf of a scalar TARGET structure dummy is passed as a
        !> TARGET dummy, a pointer to the actual's component: a scalar of
        !> intrinsic type that is not ALLOCATABLE, a POINTER or of deferred
        !> length; or a CLASS(*) value or a handle (of a POINTER or
        !> ALLOCATABLE component of derived type), whose uses take the
        !> pointer's element. (The others are copies.)
        logical function target_leaf(lf) result(yes)
            type(leaf_t), intent(in) :: lf
            yes = .false.
            if (lf%rank /= 0 .or. lf%ragged .or. lf%deferred .or. lf%alloc_scalar .or. lf%pproc /= 0) return
            if (lf%is_any .or. lf%owned .or. lf%ptr_dt /= 0) then
                yes = .true.
            else
                yes = .not. (lf%alloc .or. lf%pointer .or. lf%is_class) .and. lf%ty /= TY_DT
            end if
        end function target_leaf
    end subroutine expand_dummies

    !> Storage for a leaf of a function result: a slot, or an array allocated on entry.
    module integer function leaf_storage(full, lf, extra) result(st)
        character(*), intent(in) :: full
        type(leaf_t), intent(in) :: lf
        ! The rank of an array result of the type, whose leaves are arrays.
        integer, intent(in), optional :: extra
        if (present(extra)) then
            if (extra > 0 .and. lf%alloc .and. lf%ptr_dt == 0 .and. .not. lf%ragged) then
                ! An ALLOCATABLE component of each element: box numbers.
                st = new_array(full, extra)
                call set_array_type(st, TY_I8)
                prog%arrays(st)%is_allocatable = .true.
                return
            end if
            if (extra > 0) then
                st = new_array(full, lf%rank + extra)
                call set_array_type(st, lf%ty)
                if (lf%ty == TY_STR) prog%arrays(st)%clen = lf%clen
                prog%arrays(st)%is_allocatable = .true.
                return
            end if
        end if
        if (lf%ragged) then
            ! (An ALLOCATABLE component of the elements of an array component:
            ! box numbers, of the array component's shape.)
            st = new_array(full, lf%rank - lf%box_rank)
            call set_array_type(st, TY_I8)
            return
        end if
        if (lf%rank == 0) then
            if (lf%ty == TY_STR) then
                st = new_slot(BANK_CHAR, full, .false., sval=repeat(' ', max(lf%clen, 0)))
            else
                st = new_slot(bank_of(lf%ty), full, .false.)
            end if
        else
            st = new_array(full, lf%rank)
            call set_array_type(st, lf%ty)
            if (lf%ty == TY_STR) prog%arrays(st)%clen = lf%clen
        end if
    end function leaf_storage

    !> Matched actual arguments of a call of pid, expanded like its dummies:
    !> a structure argument gives a reference to each of its leaves.
    !> Structure k of type dt copied into a new object, for a CLASS dummy: the
    !> node of its handle. It is copied back (if back and k is a variable) and
    !> freed after the call.
    module recursive integer function heap_copy(k, dt, back) result(h)
        integer, value :: k, dt
        logical, intent(in) :: back
        integer :: hid, wmark
        if (dtypes(dt)%heap == 0) call error(dt_name(dt)//' cannot be passed to a CLASS dummy yet, since it has '// &
                                             'ALLOCATABLE or POINTER components')
        hid = hidden_handle()
        call new_object(hid, dt)
        ! (The object's ALLOCATABLE components, through windows on its boxes,
        ! are written back now, before the call, not at the statement's end.)
        wmark = nbound
        copy_undefined = .true.
        call emit_assignment(heap_element(dt, name_node_of(hid)), k)
        copy_undefined = .false.
        call unbind_windows(wmark)
        if (ncopyback == size(copybacks)) call error('too many structures are passed to CLASS dummies at once')
        ncopyback = ncopyback + 1
        copybacks(ncopyback) = copyback_t()
        copybacks(ncopyback)%hsym = hid
        copybacks(ncopyback)%actual = k
        copybacks(ncopyback)%dt = dt
        copybacks(ncopyback)%back = back .and. struct_variable(k)
        h = name_node_of(hid)
    end function heap_copy

    !> Value k passed to a CLASS(*) dummy: the node of a CLASS(*) copy of it,
    !> copied back (if back and k is a variable) and freed after the call.
    module recursive integer function any_copy(k, back, out) result(h)
        integer, value :: k
        logical, intent(in) :: back
        logical, intent(in), optional :: out
        integer :: hid, row, w
        hid = any_value(k, row, w, out)
        syms(hid)%pres = 0
        if (ncopyback == size(copybacks)) call error('too many values are passed to CLASS(*) dummies at once')
        ncopyback = ncopyback + 1
        copybacks(ncopyback) = copyback_t()
        copybacks(ncopyback)%hsym = hid
        copybacks(ncopyback)%actual = k
        copybacks(ncopyback)%dt = w
        copybacks(ncopyback)%any = .true.
        copybacks(ncopyback)%row = row
        copybacks(ncopyback)%back = back .and. w /= 0 .and. definable_actual(k)
        if (back .and. w /= 0 .and. is_struct(k, w)) copybacks(ncopyback)%back = struct_variable(k)
        copybacks(ncopyback)%any_elem = any_array_sym(k) > 0
        if (copybacks(ncopyback)%any_elem) &
            copybacks(ncopyback)%back = back .and. .not. syms(any_array_sym(k))%intent_in
        h = name_node_of(hid)
    end function any_copy

    !> After a call: copy back and free the objects made by heap_copy since mark.
    module recursive subroutine finish_copies(mark)
        integer, value :: mark
        integer :: i, pc, jf
        do i = ncopyback, mark + 1, -1
            jf = 0
            if (copybacks(i)%pres /= 0) jf = emit(OP_JMPF, 0, copybacks(i)%pres, 0, 0, 0, at_line, at_col)
            call finish_one(i)
            if (jf /= 0) call patch_target(jf, prog%nc + 1)
        end do
        ncopyback = mark
    contains
        recursive subroutine finish_one(i)
            integer, value :: i
            integer :: wmark
            ! (Windows on the boxes of the copy are written back before it is
            ! freed.)
            wmark = nbound
            call finish_copy(i)
            call unbind_windows(wmark)
        end subroutine finish_one

        recursive subroutine finish_copy(i)
            integer, value :: i
            if (copybacks(i)%arr) then
                call finish_array_copy(copybacks(i))
                return
            end if
            if (copybacks(i)%any) then
                if (copybacks(i)%back .and. copybacks(i)%any_elem) then
                    call any_element(copybacks(i)%actual, any_array_sym(copybacks(i)%actual), &
                                     copybacks(i)%hsym, copybacks(i)%row, .true.)
                else if (copybacks(i)%back) then
                    if (any(wrapper == copybacks(i)%dt)) then
                        call emit_assignment(copybacks(i)%actual, &
                                             wrapper_value(copybacks(i)%dt, name_node_of(copybacks(i)%row)))
                    else
                        call emit_assignment(copybacks(i)%actual, &
                                             heap_element(copybacks(i)%dt, name_node_of(copybacks(i)%row)))
                    end if
                end if
                pc = emit(OP_ANY_FREE, 0, syms(copybacks(i)%hsym)%slot, 0, 0, 0, at_line, at_col)
                return
            end if
            if (copybacks(i)%back) call emit_assignment(copybacks(i)%actual, &
                                                        heap_element(copybacks(i)%dt, name_node_of(copybacks(i)%hsym)))
            pc = emit(OP_HFREE, 0, dtypes(copybacks(i)%dt)%root, syms(copybacks(i)%hsym)%slot, 0, 0, at_line, at_col)
        end subroutine finish_copy
    end subroutine finish_copies

    !> The presence slot of actual k when it is a scalar OPTIONAL dummy of the
    !> caller passed on to OPTIONAL INTENT(IN) CLASS(*) dummy e of pid (its
    !> absence is passed on), otherwise 0.
    integer function optional_passed_on(k, pid, e) result(pres)
        integer, value :: k, pid, e
        integer :: id
        pres = 0
        if (nodes(k)%kind /= N_NAME) return
        if (.not. procs(pid)%dopt(e) .or. procs(pid)%dintent(e) /= INTENT_IN) return
        id = lookup(nodes(k)%name)
        if (id == 0) return
        if (syms(id)%rank /= 0) return
        pres = syms(id)%pres
    end function optional_passed_on

    !> Whether structure designator k is a variable (not a constructor or result).
    module logical function struct_variable(k) result(yes)
        integer, value :: k
        integer :: id
        yes = .true.
        if (nodes(k)%kind == N_NAME .or. nodes(k)%kind == N_CALL) then
            id = lookup(nodes(k)%name)
            if (id > 0) then
                yes = .not. (syms(id)%is_type .or. syms(id)%proc > 0 .or. syms(id)%intent_in)
            end if
        end if
    end function struct_variable

    !> The actual arguments of call n of procedure pid, one per expanded dummy
    !> (actual(j) a node, 0 when absent): keyword arguments put in place, and a
    !> derived-type argument split into one actual per leaf; dummy procedures,
    !> CLASS dummies and pointers to derived type get their handles.
    module recursive subroutine expand_actuals(n, pid, actual)
        integer, value :: n, pid
        integer, intent(out) :: actual(:)
        integer :: no, j, m, k, dt, e, pc, pres, jf
        logical :: poly
        integer, allocatable :: oact(:)
        character(len=63), allocatable :: on(:)
        type(sref_t) :: sr
        character(:), allocatable :: what
        no = procs(pid)%ono
        allocate (oact(no), on(no))
        do j = 1, no
            on(j) = procs(pid)%oname(j)%s
        end do
        call match_args(n, on, oact, user=.true.)
        actual = 0
        what = trim(merge('subroutine', 'function  ', procs(pid)%is_sub))
        do j = 1, no
            if (procs(pid)%odt(j) == 0) then
                actual(procs(pid)%ofirst(j)) = oact(j)
                e = procs(pid)%ofirst(j)
                if (procs(pid)%dproc(e) > 0 .and. oact(j) /= 0) then
                    ! A dummy procedure: the number of the procedure.
                    actual(e) = proc_value(oact(j), procs(pid)%dproc(e), 'argument "'//procs(pid)%oname(j)%s// &
                                           '" of "'//procs(pid)%name//'"')
                    if (procs(pid)%dprocptr(e) .and. procs(pid)%dintent(e) /= INTENT_IN) then
                        if (nodes(actual(e))%kind /= N_NAME) &
                            call error('argument "'//procs(pid)%oname(j)%s//'" of "'//procs(pid)%name// &
                                       '" must be a procedure pointer')
                    end if
                    cycle
                end if
                if (oact(j) /= 0) call unused_procedure_actual(j, e)
                if (procs(pid)%dany(e) .and. procs(pid)%drank(e) == 0 .and. oact(j) /= 0) then
                    if (procs(pid)%dalloc(e) .or. procs(pid)%dany_ptr(e)) then
                        ! An ALLOCATABLE or POINTER CLASS(*) dummy: the actual
                        ! is such a CLASS(*) entity too (F2018 15.5.2.5, 15.5.2.6),
                        ! passed as its value and given back the dummy's.
                        call locate(oact(j))
                        if (any_attr(oact(j)) /= merge(1, 2, procs(pid)%dalloc(e))) &
                            call error('argument "'//procs(pid)%oname(j)%s//'" of "'//procs(pid)%name//'" is '// &
                                       trim(merge('an ALLOCATABLE', 'a POINTER     ', procs(pid)%dalloc(e)))// &
                                       ' CLASS(*) dummy, so it must be '// &
                                       trim(merge('an ALLOCATABLE', 'a POINTER     ', procs(pid)%dalloc(e)))// &
                                       ' CLASS(*) variable')
                        if (procs(pid)%dintent(e) /= INTENT_IN) &
                            call check_not_intent_in(lookup(nodes(oact(j))%name))
                        cycle
                    end if
                    if (is_any_node(oact(j))) cycle
                    if (procs(pid)%dany_target(e)) then
                        if (any_view_ok(oact(j))) then
                            ! A variable of intrinsic type given to a TARGET
                            ! CLASS(*) dummy: a view of it, not a copy.
                            actual(e) = any_view(oact(j))
                            cycle
                        end if
                    end if
                    pres = optional_passed_on(oact(j), pid, e)
                    jf = 0
                    if (pres /= 0) jf = emit(OP_JMPF, 0, pres, 0, 0, 0, at_line, at_col)
                    ! (For INTENT(OUT), the value need not be defined.)
                    actual(e) = any_copy(oact(j), procs(pid)%dintent(e) /= INTENT_IN, &
                                         procs(pid)%dintent(e) == INTENT_OUT)
                    if (pres /= 0) then
                        ! An absent OPTIONAL argument of the caller: the copy is
                        ! absent too.
                        call patch_target(jf, prog%nc + 1)
                        syms(lookup(nodes(actual(e))%name))%pres = pres
                        copybacks(ncopyback)%pres = pres
                    end if
                    cycle
                end if
                if (procs(pid)%dany(e) .and. procs(pid)%drank(e) > 0 .and. oact(j) /= 0) then
                    if (nodes(oact(j))%kind == N_NAME .and. rank_of(oact(j)) == 1 .and. &
                        class_array_dt(oact(j)) == 0) then
                        if (is_struct(oact(j), dt)) then
                            ! An array of a derived type to a CLASS(*) array: an
                            ! array of handles to copies of its elements, which
                            ! say their type.
                            call locate(oact(j))
                            if (dtypes(dt)%heap == 0) call error(dt_name(dt)//' cannot be passed to a CLASS(*) '// &
                                                                 'array yet, since it has ALLOCATABLE or POINTER '// &
                                                                 'components')
                            actual(e) = array_heap_copy(oact(j), dt, procs(pid)%dintent(e) /= INTENT_IN)
                            k = lookup(nodes(actual(e))%name)
                            pc = emit(OP_CALL_INTRINSIC, 0, syms(k)%arr, 0, S_ARR_SET_DT, dt, at_line, at_col)
                            cycle
                        end if
                    end if
                end if
                if (procs(pid)%dptr_dt(e) > 0 .and. oact(j) /= 0 .and. procs(pid)%drank(e) > 0) then
                    ! A CLASS array dummy: an array of handles.
                    call locate(oact(j))
                    dt = class_array_dt(oact(j))
                    if (dt /= 0) then
                        actual(e) = oact(j)
                    else if (procs(pid)%dalloc(e)) then
                        call error('argument "'//procs(pid)%oname(j)%s//'" of "'//procs(pid)%name// &
                                   '" must be an ALLOCATABLE CLASS array')
                    else if (nodes(oact(j))%kind == N_NAME .and. is_struct(oact(j), dt) .and. &
                             rank_of(oact(j)) == 1) then
                        if (dtypes(dt)%heap == 0) call error(dt_name(dt)//' cannot be passed to a CLASS dummy '// &
                                                             'array yet, since it has ALLOCATABLE or POINTER components')
                        actual(e) = -1
                    else
                        call error('argument "'//procs(pid)%oname(j)%s//'" of "'//procs(pid)%name// &
                                   '" must be an array of '//dt_name(procs(pid)%dptr_dt(e)))
                    end if
                    if (.not. extends_type(dt, procs(pid)%dptr_dt(e))) &
                        call error('argument "'//procs(pid)%oname(j)%s//'" of "'//procs(pid)%name// &
                                   '" must be of '//dt_name(procs(pid)%dptr_dt(e))//' or an extension of it, not '// &
                                   dt_name(dt))
                    if (actual(e) == -1) actual(e) = array_heap_copy(oact(j), dt, procs(pid)%dintent(e) /= INTENT_IN)
                    cycle
                end if
                if (procs(pid)%dptr_dt(e) > 0 .and. oact(j) /= 0) then
                    ! A pointer to a derived type, or a CLASS dummy: a handle.
                    ! (In an element loop, an array of structures gives its element.)
                    if (procs(pid)%dcls(e) .and. procs(pid)%elemental .and. cur_loop /= 0 .and. &
                        procs(pid)%orank(j) == 0) then
                        if (rank_of(oact(j)) > 0) oact(j) = loop_element(oact(j))
                    end if
                    if (procs(pid)%dalloc(e)) then
                        ! An ALLOCATABLE scalar of derived type: the actual
                        ! argument must be one, polymorphic if the dummy is
                        ! (F2018 15.5.2.6).
                        call locate(oact(j))
                        if (.not. alloc_dt_actual(oact(j), poly)) &
                            call error('argument "'//procs(pid)%oname(j)%s//'" of "'//procs(pid)%name// &
                                       '" is ALLOCATABLE, so it must be an ALLOCATABLE variable')
                        if (poly .and. .not. procs(pid)%dcls(e)) &
                            call error('argument "'//procs(pid)%oname(j)%s//'" of "'//procs(pid)%name// &
                                       '" is not polymorphic, so it cannot be a CLASS variable')
                        if (procs(pid)%dcls(e) .and. .not. poly) &
                            call error('argument "'//procs(pid)%oname(j)%s//'" of "'//procs(pid)%name// &
                                       '" is an ALLOCATABLE CLASS dummy, so it must be an ALLOCATABLE CLASS variable')
                    end if
                    k = dt_handle(oact(j), dt)
                    call locate(oact(j))
                    if (k == 0 .and. procs(pid)%dcls(e)) then
                        if (.not. is_struct(oact(j), dt)) call error('argument "'//procs(pid)%oname(j)%s//'" of "'// &
                                                                     procs(pid)%name//'" must be of '// &
                                                                     dt_name(procs(pid)%dptr_dt(e)))
                        k = heap_copy(oact(j), dt, procs(pid)%dintent(e) /= INTENT_IN)
                    end if
                    if (k == 0) call error('argument "'//procs(pid)%oname(j)%s//'" of "'//procs(pid)%name// &
                                           '" is a pointer to '//dt_name(procs(pid)%dptr_dt(e))// &
                                           ', so it must be such a pointer')
                    if (procs(pid)%dcls(e)) then
                        if (.not. extends_type(dt, procs(pid)%dptr_dt(e))) &
                            call error('argument "'//procs(pid)%oname(j)%s//'" of "'//procs(pid)%name// &
                                       '" must be of '//dt_name(procs(pid)%dptr_dt(e))//' or an extension of it, not '// &
                                       dt_name(dt))
                    else if (dt /= procs(pid)%dptr_dt(e) .and. procs(pid)%dalloc(e)) then
                        call error('argument "'//procs(pid)%oname(j)%s//'" of "'//procs(pid)%name// &
                                   '" must be '//dt_name(procs(pid)%dptr_dt(e))//', not '//dt_name(dt))
                    else if (dt /= procs(pid)%dptr_dt(e)) then
                        call error('argument "'//procs(pid)%oname(j)%s//'" of "'//procs(pid)%name// &
                                   '" must be a pointer to '//dt_name(procs(pid)%dptr_dt(e)))
                    end if
                    actual(e) = k
                end if
                cycle
            end if
            k = oact(j)
            if (k /= 0 .and. procs(pid)%elemental .and. cur_loop /= 0 .and. procs(pid)%orank(j) == 0) then
                ! In an element loop, an array of structures gives its element.
                if (rank_of(k) > 0) k = loop_element(k)
            end if
            ! An absent OPTIONAL structure: its leaves are absent.
            if (k == 0 .and. procs(pid)%dopt(procs(pid)%ofirst(j))) cycle
            if (k == 0) call error_at(n, what//' "'//procs(pid)%name//'" requires the argument "'// &
                                      procs(pid)%oname(j)%s//'"')
            call locate(k)
            call check_tree_whole(k)
            if (.not. is_struct(k, dt)) call error('argument "'//procs(pid)%oname(j)%s//'" of "'//procs(pid)%name// &
                                                   '" must be '//dt_name(procs(pid)%odt(j)))
            if (.not. pdt_compatible(procs(pid)%odt(j), dt)) call error('argument "'//procs(pid)%oname(j)%s//'" of "'//procs(pid)%name// &
                                                    '" must be '//dt_name(procs(pid)%odt(j))//', not '//dt_name(dt))
            if (procs(pid)%ointent(j) == INTENT_IN) then
                call struct_ref(k, sr)
            else if (procs(pid)%ointent(j) == 0 .and. .not. struct_variable(k)) then
                call struct_ref(k, sr)
            else
                call struct_ref_var(k, sr)
            end if
            if (struct_rank(sr) /= procs(pid)%orank(j)) &
                call error('argument "'//procs(pid)%oname(j)%s//'" of "'//procs(pid)%name//'" must have rank '// &
                           int_str(int(procs(pid)%orank(j), kind=i8)))
            do m = 1, dtypes(dt)%nleaf
                actual(procs(pid)%ofirst(j) + m - 1) = leaf_node(sr, m)
            end do
        end do
        ! A section of every element of an array, x(:, :), is the array:
        ! passed as it is, sharing its storage, as gfortran passes it (so
        ! that LOC of the dummy is the array's), not copied in and out. (Not
        ! to a POINTER or ALLOCATABLE dummy, which a section cannot be given.)
        do e = 1, size(actual)
            if (actual(e) == 0) cycle
            if (procs(pid)%dpointer(e) .or. procs(pid)%dalloc(e)) cycle
            if (.not. whole_section(actual(e))) cycle
            k = new_node(N_NAME, nodes(actual(e))%line, nodes(actual(e))%col)
            nodes(k)%name = nodes(actual(e))%name
            actual(e) = k
        end do
    contains
        !> Whether n is x(:, ..., :) of an array variable x of intrinsic type.
        logical function whole_section(n) result(yes)
            integer, value :: n
            integer :: q, id, r
            yes = .false.
            if (nodes(n)%kind /= N_CALL) return
            id = lookup(nodes(n)%name)
            if (id == 0) return
            if (syms(id)%proc /= 0 .or. syms(id)%is_param .or. syms(id)%arr == 0 .or. syms(id)%ty == TY_DT) return
            if (syms(id)%rank == 0 .or. syms(id)%rank /= nkids(n)) return
            do q = 1, nkids(n)
                r = kid(n, q)
                if (nodes(r)%kind /= N_RANGE) return
                if (nodes(r)%a /= 0 .or. nodes(r)%b /= 0 .or. nodes(r)%c /= 0) return
            end do
            yes = .true.
        end function whole_section

        !> Actual argument j, for dummy e, a procedure name (as F77 code
        !> passes on a function to a subroutine whose argument for it is
        !> unused, NSWC's ITERT): when the procedure does not mention that
        !> dummy, a zero of its type, which it cannot tell from the procedure.
        subroutine unused_procedure_actual(j, e)
            integer, value :: j, e
            integer :: id, z
            character(:), allocatable :: lit
            if (nodes(oact(j))%kind /= N_NAME .or. procs(pid)%drank(e) /= 0) return
            id = lookup(nodes(oact(j))%name)
            if (id == 0) return
            if (syms(id)%proc == 0) return
            if (procs(pid)%node == 0) return
            if (mentions(procs(pid)%node, procs(pid)%dname(e)%s)) return
            select case (procs(pid)%dty(e))
            case (TY_I4)
                lit = '0'
            case (TY_R4)
                lit = '0.0'
            case (TY_R8)
                lit = '0.0d0'
            case default
                return
            end select
            z = new_node(merge(N_INT, N_REAL, lit == '0'), nodes(oact(j))%line, nodes(oact(j))%col)
            nodes(z)%name = lit
            oact(j) = z
            actual(e) = z
        end subroutine unused_procedure_actual

        !> Whether the statements of unit f (not its internal procedures)
        !> mention name.
        logical function mentions(f, name) result(yes)
            integer, value :: f
            character(*), intent(in) :: name
            integer :: k
            yes = .false.
            do k = 1, nkids(f)
                if (nodes(kid(f, k))%kind == N_CONTAINS) exit
                if (walk(kid(f, k), name)) then
                    yes = .true.
                    return
                end if
            end do
        end function mentions

        !> Whether node n, or a node under it, is a name, reference or
        !> declared entity named name.
        recursive logical function walk(n, name) result(yes)
            integer, value :: n
            character(*), intent(in) :: name
            integer :: k
            yes = .false.
            if (n <= 0 .or. n > size(nodes)) return
            select case (nodes(n)%kind)
            case (N_NAME, N_CALL, N_CALL_STMT, N_ENTITY)
                if (allocated(nodes(n)%name)) yes = nodes(n)%name == name
            end select
            if (yes) return
            yes = walk(nodes(n)%a, name)
            if (.not. yes) yes = walk(nodes(n)%b, name)
            if (.not. yes) yes = walk(nodes(n)%c, name)
            if (.not. yes) yes = walk(nodes(n)%d, name)
            if (yes) return
            do k = 1, nkids(n)
                if (walk(kid(n, k), name)) then
                    yes = .true.
                    return
                end if
            end do
        end function walk
    end subroutine expand_actuals

    !> The element, in the current element loop, of array of structures k: a
    !> whole array variable of rank 1, as k(lbound(k, 1) + index).
    module recursive integer function loop_element(k) result(e)
        integer, value :: k
        integer :: id, ix, lb, one, add, i, a, kw, dim
        call locate(k)
        if (nodes(k)%kind == N_COMPONENT) then
            ! A component x%c of an array of structures x: x(i)%c.
            if (nkids(k) /= 0 .or. rank_of(nodes(k)%a) == 0) &
                call error('a structure component passed to an elemental procedure must be of the form '// &
                           'x%c for an array x yet')
            e = new_node(N_COMPONENT, nodes(k)%line, nodes(k)%col)
            nodes(e)%name = nodes(k)%name
            call set_a(e, loop_element(nodes(k)%a))
            return
        end if
        if (nodes(k)%kind == N_CALL) then
            id = lookup(nodes(k)%name)
            if (id > 0) then
                if (syms(id)%proc > 0) then
                    if (procs(syms(id)%proc)%elemental) then
                        ! An elemental call: the call with the elements of its array arguments.
                        e = new_node(N_CALL, nodes(k)%line, nodes(k)%col)
                        nodes(e)%name = nodes(k)%name
                        do i = 1, nkids(k)
                            a = kid(k, i)
                            if (nodes(a)%kind == N_KWARG) then
                                kw = new_node(N_KWARG, nodes(a)%line, nodes(a)%col)
                                nodes(kw)%name = nodes(a)%name
                                if (rank_of(nodes(a)%a) > 0) then
                                    call set_a(kw, loop_element(nodes(a)%a))
                                else
                                    nodes(kw)%a = nodes(a)%a
                                end if
                                call add_kid(e, kw)
                            else if (rank_of(a) > 0) then
                                call add_kid(e, loop_element(a))
                            else
                                call add_kid(e, a)
                            end if
                        end do
                        return
                    end if
                end if
            end if
        end if
        if (nodes(k)%kind == N_CALL) then
            ! A section v(..., lo:hi:st, ...) of rank 1 (one subscript a range
            ! or vector, the others scalars): element v(..., lo + index * st, ...).
            id = lookup(nodes(k)%name)
            if (id == 0) call error('an array of structures passed to an elemental procedure '// &
                                    'must be an array or a section of rank 1 yet')
            dim = 0
            do i = 1, nkids(k)
                if (nodes(kid(k, i))%kind == N_RANGE .or. rank_of(kid(k, i)) > 0) then
                    if (dim /= 0) call error('an array of structures passed to an elemental procedure '// &
                                             'must be an array or a section of rank 1 yet')
                    dim = i
                end if
            end do
            if (dim == 0 .or. rank_of(k) /= 1) call error('an array of structures passed to an elemental '// &
                                                          'procedure must be an array or a section of rank 1 yet')
            a = kid(k, dim)
            if (nodes(a)%kind /= N_RANGE) then
                ! A vector subscript v(iv): element v(iv(...)).
                add = loop_element(a)
            else
                nhidden = nhidden + 1
                i = add_symbol('$ix'//int_str(int(nhidden, kind=i8)), TY_I8, cur_idx, .false.)
                ix = new_node(N_NAME, nodes(k)%line, nodes(k)%col)
                nodes(ix)%name = syms(i)%name
                if (nodes(a)%a /= 0) then
                    lb = nodes(a)%a
                else
                    lb = new_node(N_CALL, nodes(k)%line, nodes(k)%col)
                    nodes(lb)%name = 'lbound'
                    kw = new_node(N_NAME, nodes(k)%line, nodes(k)%col)
                    nodes(kw)%name = nodes(k)%name
                    call add_kid(lb, kw)
                    one = new_node(N_INT, nodes(k)%line, nodes(k)%col)
                    nodes(one)%name = int_str(int(dim, kind=i8))
                    nodes(one)%ival = dim
                    call add_kid(lb, one)
                end if
                if (nodes(a)%c /= 0) then
                    add = new_node(N_BINARY, nodes(k)%line, nodes(k)%col)
                    nodes(add)%op = OP_MUL
                    nodes(add)%a = ix
                    nodes(add)%b = nodes(a)%c
                    ix = add
                end if
                add = new_node(N_BINARY, nodes(k)%line, nodes(k)%col)
                nodes(add)%op = OP_ADD
                nodes(add)%a = lb
                nodes(add)%b = ix
            end if
            e = new_node(N_CALL, nodes(k)%line, nodes(k)%col)
            nodes(e)%name = nodes(k)%name
            do i = 1, nkids(k)
                if (i == dim) then
                    call add_kid(e, add)
                else
                    call add_kid(e, kid(k, i))
                end if
            end do
            return
        end if
        if (nodes(k)%kind /= N_NAME) call error('an array of structures passed to an elemental procedure must be '// &
                                                'a whole array variable yet')
        id = lookup(nodes(k)%name)
        if (syms(id)%rank /= 1) call error('an array of structures passed to an elemental procedure must have '// &
                                           'rank 1 yet')
        nhidden = nhidden + 1
        id = add_symbol('$ix'//int_str(int(nhidden, kind=i8)), TY_I8, cur_idx, .false.)
        ix = new_node(N_NAME, nodes(k)%line, nodes(k)%col)
        nodes(ix)%name = syms(id)%name
        lb = new_node(N_CALL, nodes(k)%line, nodes(k)%col)
        nodes(lb)%name = 'lbound'
        call add_kid(lb, k)
        one = new_node(N_INT, nodes(k)%line, nodes(k)%col)
        nodes(one)%name = '1'
        nodes(one)%ival = 1
        call add_kid(lb, one)
        add = new_node(N_BINARY, nodes(k)%line, nodes(k)%col)
        nodes(add)%op = OP_ADD
        nodes(add)%a = lb
        nodes(add)%b = ix
        e = new_node(N_CALL, nodes(k)%line, nodes(k)%col)
        nodes(e)%name = nodes(k)%name
        call add_kid(e, add)
    end function loop_element

    !> Before compiling: a procedure that may call itself, directly or through
    !> others, is compiled as RECURSIVE (as Fortran 2018 makes procedures by
    !> default, and as gfortran runs them). The calls are found by name in the
    !> syntax tree, generously: a name, a component name or an operator may
    !> refer to every procedure, generic or binding of that name. (An ELEMENTAL
    !> procedure cannot be RECURSIVE; a cycle through one is still reported.)
    !> Whether dummy name (or a leaf of it, name%...) of procedure pid has the
    !> VALUE attribute.
    module logical function is_value_dummy(pid, name) result(yes)
        integer, value :: pid
        character(*), intent(in) :: name
        integer :: i, k
        character(:), allocatable :: base
        yes = .false.
        if (.not. allocated(procs(pid)%value_names)) return
        k = index(name, '%')
        base = name
        if (k > 0) base = name(1:k - 1)
        do i = 1, size(procs(pid)%value_names)
            if (procs(pid)%value_names(i)%s == base) yes = .true.
        end do
    end function is_value_dummy

    !> IMPLICIT NONE statement s in scope sc: (TYPE), (EXTERNAL) or both.
    module subroutine implicit_none_stmt(s, sc)
        integer, value :: s, sc
        integer :: j, r, ty, k, l
        if (iand(int(nodes(s)%ival), IMPLICIT_MAP) /= 0) then
            ! IMPLICIT type (letters): implicit typing in this scope (and
            ! those inside it), with those letters' types.
            if (scopes(sc)%none_stated) call error('IMPLICIT NONE and another IMPLICIT statement cannot both be '// &
                                                   'given')
            scopes(sc)%implicit_none = .false.
            do j = 1, nkids(s)
                r = kid(s, j)
                call locate(r)
                k = 0
                if (nodes(r)%a /= 0) k = int(const_int(nodes(r)%a))
                call locate(r)
                select case (nodes(r)%op)
                case (BASE_INTEGER)
                    if (k == 0) k = 4
                    if (k /= 1 .and. k /= 2 .and. k /= 4 .and. k /= 8) call error(kind_message('INTEGER', k))
                    ty = int_type(k)
                case (BASE_REAL)
                    if (k == 0) k = 4
                    if (k /= 4 .and. k /= 8 .and. k /= 16) call error(kind_message('REAL', k))
                    ty = real_type(k)
                case (BASE_DOUBLE)
                    ty = TY_R8
                case (BASE_COMPLEX)
                    if (k == 0) k = 4
                    if (k /= 4 .and. k /= 8 .and. k /= 16) call error(kind_message('COMPLEX', k))
                    ty = complex_type(k)
                case (BASE_DCOMPLEX)
                    ty = TY_C8
                case (BASE_LOGICAL)
                    if (k == 0) k = 4
                    if (k /= 1 .and. k /= 2 .and. k /= 4 .and. k /= 8) &
                        call error('LOGICAL kind '//int_str(int(k, kind=i8))//' is not supported; sfort has LOGICAL '// &
                                   'kinds 1, 2, 4 and 8')
                    ty = logical_type(k)
                case default
                    call error('IMPLICIT CHARACTER is not supported yet; declare the variables')
                end select
                do l = iachar(nodes(r)%name(1:1)) - iachar('a') + 1, iachar(nodes(r)%name(2:2)) - iachar('a') + 1
                    if (scopes(sc)%imp_own(l)) call error('the letter '//achar(l + iachar('A') - 1)// &
                                                          ' is given a type by IMPLICIT twice')
                    scopes(sc)%imp(l) = ty
                    scopes(sc)%imp_own(l) = .true.
                end do
            end do
            return
        end if
        if (any(scopes(sc)%imp_own)) call error('IMPLICIT NONE and another IMPLICIT statement cannot both be given')
        if (iand(int(nodes(s)%ival), IMPLICIT_NONE_TYPE) /= 0) then
            scopes(sc)%implicit_none = .true.
            scopes(sc)%none_stated = .true.
        end if
        if (iand(int(nodes(s)%ival), IMPLICIT_NONE_EXTERNAL) /= 0) scopes(sc)%external_none = .true.
    end subroutine implicit_none_stmt

    !> Mark RECURSIVE every procedure that is on a cycle of calls with other
    !> procedures, so that it gets a frame (its storage saved and restored
    !> around calls): builds the graph of which procedure may call which name
    !> (through generic names, bindings and operators too) and finds its
    !> strongly connected components.
    module subroutine mark_recursive_cycles(root)
        integer, value :: root
        ! The graph: vertices 1..np are procedures, then names; adjacency lists.
        integer, allocatable :: pnode(:), head(:), nxt(:), dst(:)
        integer :: np, ne, nv
        ! Names: open-addressing hash table of name numbers.
        type(string_t), allocatable :: names(:)
        integer, allocatable :: table(:)
        integer :: nnames, i, cur
        ! The walk that last visited each node.
        integer, allocatable :: seen(:)
        allocate (pnode(64), names(256), table(4096), head(0), nxt(1024), dst(1024))
        allocate (seen(size(nodes)))
        seen = -1
        np = 0
        nnames = 0
        ne = 0
        table = 0
        ! Pass 1: the procedures.
        call find_procs(root, .false.)
        ! Pass 2: the edges.
        nv = np
        call grow_head()
        do i = 1, np
            ! Name of the procedure -> the procedure.
            call add_edge(np + name_id(nodes(pnode(i))%name), i)
        end do
        cur = 0
        call walk(root)
        seen = -1
        do i = 1, np
            cur = i
            call walk_body(pnode(i))
        end do
        call mark()
    contains
        recursive subroutine find_procs(n, in_interface)
            integer, value :: n
            logical, intent(in) :: in_interface
            integer :: k
            integer, allocatable :: tmp(:)
            if (n <= 0) return
            select case (nodes(n)%kind)
            case (N_FILE, N_MODULE, N_PROGRAM, N_CONTAINS)
                do k = 1, nkids(n)
                    call find_procs(kid(n, k), .false.)
                end do
            case (N_FUNCTION)
                if (in_interface) return
                if (np == size(pnode)) then
                    allocate (tmp(2*np))
                    tmp(1:np) = pnode
                    call move_alloc(tmp, pnode)
                end if
                np = np + 1
                pnode(np) = n
                do k = 1, nkids(n)
                    if (nodes(kid(n, k))%kind == N_CONTAINS) call find_procs(kid(n, k), .false.)
                end do
            end select
        end subroutine find_procs

        integer function name_id(text) result(id)
            character(*), intent(in) :: text
            integer :: h, k
            type(string_t), allocatable :: tmp(:)
            h = 0
            do k = 1, len(text)
                h = modulo(h*31 + ichar(text(k:k)), size(table))
            end do
            do
                if (table(h + 1) == 0) exit
                if (names(table(h + 1))%s == text) then
                    id = table(h + 1)
                    return
                end if
                h = modulo(h + 1, size(table))
            end do
            if (nnames == size(names)) then
                allocate (tmp(2*nnames))
                tmp(1:nnames) = names
                call move_alloc(tmp, names)
            end if
            nnames = nnames + 1
            names(nnames)%s = text
            table(h + 1) = nnames
            id = nnames
            if (2*nnames > size(table)) call rehash()
            nv = max(nv, np + nnames)
            call grow_head()
        end function name_id

        subroutine rehash()
            integer :: k, h, j
            deallocate (table)
            allocate (table(4*size(names)))
            table = 0
            do k = 1, nnames
                h = 0
                do j = 1, len(names(k)%s)
                    h = modulo(h*31 + ichar(names(k)%s(j:j)), size(table))
                end do
                do while (table(h + 1) /= 0)
                    h = modulo(h + 1, size(table))
                end do
                table(h + 1) = k
            end do
        end subroutine rehash

        subroutine grow_head()
            integer, allocatable :: tmp(:)
            if (size(head) >= nv) return
            allocate (tmp(max(2*size(head), nv, 64)))
            tmp = 0
            tmp(1:size(head)) = head
            call move_alloc(tmp, head)
        end subroutine grow_head

        subroutine add_edge(a, b)
            integer, value :: a, b
            integer, allocatable :: tmp(:)
            if (ne == size(dst)) then
                allocate (tmp(2*ne))
                tmp(1:ne) = dst
                call move_alloc(tmp, dst)
                allocate (tmp(2*ne))
                tmp(1:ne) = nxt
                call move_alloc(tmp, nxt)
            end if
            call grow_head()
            ne = ne + 1
            dst(ne) = b
            nxt(ne) = head(a)
            head(a) = ne
        end subroutine add_edge

        !> Generic names, bindings and operators: name -> the names it stands for.
        recursive subroutine walk(n)
            integer, value :: n
            integer :: k, g, c
            if (n <= 0 .or. n > size(nodes)) return
            if (seen(n) == 0) return
            seen(n) = 0
            select case (nodes(n)%kind)
            case (N_INTERFACE)
                if (nodes(n)%name /= '') then
                    g = np + name_id(nodes(n)%name)
                    do k = 1, nkids(n)
                        c = kid(n, k)
                        if (nodes(c)%kind == N_NAME .or. nodes(c)%kind == N_FUNCTION) &
                            call add_edge(g, np + name_id(nodes(c)%name))
                    end do
                end if
                return
            case (N_BINDING)
                g = np + name_id(nodes(n)%name)
                if (nodes(n)%a > 0) call add_edge(g, np + name_id(nodes(nodes(n)%a)%name))
                do k = 1, nkids(n)
                    call add_edge(g, np + name_id(nodes(kid(n, k))%name))
                end do
                return
            end select
            call walk(nodes(n)%a)
            call walk(nodes(n)%b)
            ! (The c of a function or type is not a node.)
            if (nodes(n)%kind /= N_FUNCTION .and. nodes(n)%kind /= N_TYPEDEF) call walk(nodes(n)%c)
            call walk(nodes(n)%d)
            do k = 1, nkids(n)
                call walk(kid(n, k))
            end do
        end subroutine walk

        !> The names procedure cur may call: in its statements, not in those of
        !> its internal procedures (procedures of their own).
        recursive subroutine walk_body(n)
            integer, value :: n
            integer :: k
            do k = 1, nkids(n)
                select case (nodes(kid(n, k))%kind)
                case (N_CONTAINS, N_INTERFACE, N_TYPEDEF, N_ENUM_TYPE)
                case default
                    call refs(kid(n, k))
                end select
            end do
        end subroutine walk_body

        !> For mark_recursive_cycles: an edge from procedure cur to each name it
        !> may call under n (not in its internal procedures).
        recursive subroutine refs(n)
            integer, value :: n
            integer :: k
            if (n <= 0 .or. n > size(nodes)) return
            if (seen(n) == cur) return
            seen(n) = cur
            select case (nodes(n)%kind)
            case (N_NAME, N_CALL, N_CALL_STMT, N_COMPONENT)
                if (nodes(n)%name /= '') call add_edge(cur, np + name_id(nodes(n)%name))
            case (N_BINARY)
                if (nodes(n)%op == OP_DEFINED) then
                    call add_edge(cur, np + name_id('operator('//nodes(n)%name//')'))
                else
                    call add_edge(cur, np + name_id('operator('//op_symbol_of(nodes(n)%op, .false.)//')'))
                end if
            case (N_UNARY)
                if (nodes(n)%op == OP_DEFINED) then
                    call add_edge(cur, np + name_id('operator('//nodes(n)%name//')'))
                else
                    call add_edge(cur, np + name_id('operator('//op_symbol_of(nodes(n)%op, .true.)//')'))
                end if
            case (N_ASSIGN)
                call add_edge(cur, np + name_id('assignment(=)'))
            case (N_FUNCTION, N_CONTAINS, N_INTERFACE, N_TYPEDEF, N_ENUM_TYPE)
                return
            end select
            call refs(nodes(n)%a)
            call refs(nodes(n)%b)
            call refs(nodes(n)%c)
            call refs(nodes(n)%d)
            do k = 1, nkids(n)
                call refs(kid(n, k))
            end do
        end subroutine refs

        !> Strongly connected components (Tarjan, without recursion): a
        !> procedure in one with other procedures is on a cycle through them.
        !> (A procedure that calls only itself is not made RECURSIVE: gfortran
        !> rejects that too.)
        subroutine mark()
            integer, allocatable :: idx(:), low(:), stk(:), comp(:), csize(:), cs(:), ce(:)
            logical, allocatable :: on(:)
            integer :: counter, sp, csp, v, w, e, ncomp, root_v, f
            allocate (idx(nv), low(nv), stk(nv), comp(nv), on(nv), cs(nv), ce(nv), csize(nv))
            idx = 0
            on = .false.
            counter = 0
            sp = 0
            ncomp = 0
            csize = 0
            do root_v = 1, nv
                if (idx(root_v) /= 0) cycle
                csp = 1
                cs(1) = root_v
                counter = counter + 1
                idx(root_v) = counter
                low(root_v) = counter
                sp = sp + 1
                stk(sp) = root_v
                on(root_v) = .true.
                ce(1) = head(root_v)
                do while (csp > 0)
                    v = cs(csp)
                    e = ce(csp)
                    if (e /= 0) then
                        ce(csp) = nxt(e)
                        w = dst(e)
                        if (idx(w) == 0) then
                            counter = counter + 1
                            idx(w) = counter
                            low(w) = counter
                            sp = sp + 1
                            stk(sp) = w
                            on(w) = .true.
                            csp = csp + 1
                            cs(csp) = w
                            ce(csp) = head(w)
                        else if (on(w)) then
                            low(v) = min(low(v), idx(w))
                        end if
                    else
                        if (low(v) == idx(v)) then
                            ncomp = ncomp + 1
                            do
                                w = stk(sp)
                                sp = sp - 1
                                on(w) = .false.
                                comp(w) = ncomp
                                if (w <= np) csize(ncomp) = csize(ncomp) + 1
                                if (w == v) exit
                            end do
                        end if
                        csp = csp - 1
                        if (csp > 0) low(cs(csp)) = min(low(cs(csp)), low(v))
                    end if
                end do
            end do
            do v = 1, np
                if (csize(comp(v)) < 2) cycle
                f = pnode(v)
                if (iand(int(nodes(f)%ival), FN_ELEMENTAL) /= 0) cycle
                nodes(f)%ival = ior(nodes(f)%ival, int(FN_RECURSIVE, kind=kind(nodes(f)%ival)))
            end do
        end subroutine mark
    end subroutine mark_recursive_cycles

end submodule sf_compiler_units
