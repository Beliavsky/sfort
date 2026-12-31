! SPDX-License-Identifier: MIT
!> Part of the compiler (see sf_compiler.f90): finalization.
submodule (sf_compiler) sf_compiler_finalization
    implicit none
    !> The OPTIONAL array arguments (their nodes) of the elemental calls being
    !> generated that are known to be present.
    integer :: known_present(32) = 0, nknown_present = 0

contains

    ! ------------------------------------------------------------ finalization
    !> Whether an object of (dynamic) type dt needs finalization: FINAL
    !> subroutines of its own, or of its parent or components.
    module recursive logical function fin_static(dt) result(yes)
        integer, value :: dt
        integer :: c, c0, lf
        yes = .false.
        if (nfinals_total == 0 .or. dt <= 0) return
        select case (dtypes(dt)%fin_state)
        case (1, 3)
            return
        case (2)
            yes = .true.
            return
        end select
        dtypes(dt)%fin_state = 1
        if (allocated(dtypes(dt)%finals)) yes = size(dtypes(dt)%finals) > 0
        if (.not. yes .and. dtypes(dt)%parent /= 0) yes = fin_static(dtypes(dt)%parent)
        c0 = 1
        if (dtypes(dt)%parent /= 0) c0 = 2
        do c = c0, dtypes(dt)%ncomp
            if (yes) exit
            if (dtypes(dt)%comps(c)%dt /= 0) then
                yes = fin_static(dtypes(dt)%comps(c)%dt)
            else if (dtypes(dt)%comps(c)%ptr_dt /= 0) then
                lf = dtypes(dt)%comps(c)%leaf0
                if (dtypes(dt)%leaves(lf)%owned) yes = needs_final(dtypes(dt)%comps(c)%ptr_dt, &
                                                                   dtypes(dt)%leaves(lf)%is_class)
            end if
        end do
        dtypes(dt)%fin_state = merge(2, 3, yes)
    end function fin_static

    !> Whether an object of declared type dt (polymorphic or not) needs it.
    module recursive logical function needs_final(dt, poly) result(yes)
        integer, value :: dt
        logical, intent(in) :: poly
        integer :: t
        yes = .false.
        if (nfinals_total == 0) return
        if (.not. poly) then
            yes = fin_static(dt)
            return
        end if
        do t = 1, ndtypes
            if (extends_type(t, dt)) then
                if (fin_static(t)) yes = .true.
            end if
        end do
    end function needs_final

    !> The FINAL subroutine of dt for objects of rank r (elemental ones too,
    !> if elem), or 0; each is checked when first used.
    module integer function final_proc(dt, r, elem) result(pid)
        integer, value :: dt, r
        logical, intent(in) :: elem
        integer :: k, p, e
        pid = 0
        e = 0
        if (.not. allocated(dtypes(dt)%finals)) return
        do k = 1, size(dtypes(dt)%finals)
            p = checked_final(dt, k)
            if (procs(p)%elemental) then
                e = p
            else if (procs(p)%orank(1) == r) then
                pid = p
            end if
        end do
        if (pid == 0 .and. elem) pid = e
    end function final_proc

    module integer function checked_final(dt, k) result(pid)
        integer, value :: dt, k
        integer :: id, i
        character(:), allocatable :: nm
        nm = dtypes(dt)%finals(k)%s
        pid = 0
        id = find_in_scope(dtypes(dt)%scope, nm)
        if (id > 0) pid = syms(id)%proc
        if (pid == 0) call error_at(dtypes(dt)%fin_node, 'final subroutine "'//nm//'" of '//dt_name(dt)// &
                                    ' must be a module procedure')
        if (.not. procs(pid)%is_sub) call error_at(dtypes(dt)%fin_node, 'final subroutine "'//nm//'" must be a '// &
                                                   'subroutine')
        if (procs(pid)%ono /= 1) call error_at(dtypes(dt)%fin_node, 'final subroutine "'//nm//'" must have '// &
                                               'exactly one argument')
        if (procs(pid)%oclass(1)) call error_at(dtypes(dt)%fin_node, 'the argument of final subroutine "'//nm// &
                                                '" cannot be polymorphic')
        if (procs(pid)%odt(1) /= dt) call error_at(dtypes(dt)%fin_node, 'the argument of final subroutine "'// &
                                                   nm//'" must be of '//dt_name(dt))
        do i = 1, size(dtypes(dt)%finals)
            if (i /= k .and. dtypes(dt)%finals(i)%s == nm) &
                call error_at(dtypes(dt)%fin_node, 'final subroutine "'//nm//'" is given twice')
        end do
    end function checked_final

    !> Every FINAL subroutine is checked, whether used or not.
    module subroutine check_finals()
        integer :: dt, k, pid
        if (nfinals_total == 0) return
        do dt = 1, ndtypes
            if (.not. allocated(dtypes(dt)%finals)) cycle
            do k = 1, size(dtypes(dt)%finals)
                pid = checked_final(dt, k)
            end do
        end do
    end subroutine check_finals

    !> CALL final subroutine pid (object n).
    module recursive subroutine call_final(pid, n)
        integer, value :: pid, n
        integer :: s
        s = new_node(N_CALL_STMT, at_line, at_col)
        nodes(s)%name = proc_alias(pid)
        call add_kid(s, n)
        call gen_stmt(s)
    end subroutine call_final

    module function comp_node(n, name) result(c)
        integer, value :: n
        character(*), intent(in) :: name
        integer :: c
        c = new_node(N_COMPONENT, at_line, at_col)
        nodes(c)%name = name
        nodes(c)%a = n
    end function comp_node

    !> Finalization of structure n (a scalar) of type dt: its FINAL subroutine
    !> (mode 0; mode 1: only an elemental one; mode 2: none), its components
    !> and then its parent.
    module recursive subroutine finalize_obj(n, dt, mode)
        integer, value :: n, dt, mode
        integer :: pid, c, c0, lf, cn, hn
        logical :: keep
        if (.not. fin_static(dt)) return
        fin_depth = fin_depth + 1
        if (fin_depth > 200) call error('finalization is nested too deeply')
        dtypes(dt)%fin_busy = dtypes(dt)%fin_busy + 1
        pid = 0
        if (mode == 0) pid = final_proc(dt, 0, .true.)
        if (mode == 1) then
            pid = final_proc(dt, -1, .true.)
            if (pid > 0) then
                if (.not. procs(pid)%elemental) pid = 0
            end if
        end if
        if (pid > 0) call call_final(pid, n)
        c0 = 1
        if (dtypes(dt)%parent /= 0) c0 = 2
        do c = c0, dtypes(dt)%ncomp
            if (dtypes(dt)%comps(c)%dt /= 0) then
                if (.not. fin_static(dtypes(dt)%comps(c)%dt)) cycle
                cn = comp_node(n, dtypes(dt)%comps(c)%name)
                if (dtypes(dt)%comps(c)%rank == 0) then
                    call finalize_obj(cn, dtypes(dt)%comps(c)%dt, 0)
                else
                    call finalize_arr(cn, dtypes(dt)%comps(c)%dt)
                end if
            else if (dtypes(dt)%comps(c)%ptr_dt /= 0) then
                lf = dtypes(dt)%comps(c)%leaf0
                if (dtypes(dt)%leaves(lf)%owned_arr) then
                    ! An array component of the type's own type: finalized
                    ! (as an array) only by FINAL subroutines that are not
                    ! there; see tree_final_check.
                    call tree_final_check(dt)
                    cycle
                end if
                if (.not. dtypes(dt)%leaves(lf)%owned .or. dtypes(dt)%leaves(lf)%is_any) cycle
                if (.not. needs_final(dtypes(dt)%comps(c)%ptr_dt, dtypes(dt)%leaves(lf)%is_class)) cycle
                ! An ALLOCATABLE component: its handle.
                cn = comp_node(n, dtypes(dt)%comps(c)%name)
                keep = keep_pointers
                keep_pointers = .true.
                call canon_tree(cn)
                hn = canon_leaf(cn)
                keep_pointers = keep
                call finalize_handle(hn, dtypes(dt)%comps(c)%ptr_dt, dtypes(dt)%leaves(lf)%is_class)
            end if
        end do
        if (dtypes(dt)%parent /= 0) then
            if (fin_static(dtypes(dt)%parent)) &
                call finalize_obj(comp_node(n, dtypes(dt)%comps(1)%name), dtypes(dt)%parent, mode)
        end if
        dtypes(dt)%fin_busy = dtypes(dt)%fin_busy - 1
        fin_depth = fin_depth - 1
    end subroutine finalize_obj

    !> A type with an ALLOCATABLE array component of its own type (a tree):
    !> its arrays are finalized only if it has a FINAL subroutine of rank 1 or
    !> an ELEMENTAL one, or components with finalization, which would have to
    !> be done through every level of the tree (not supported yet). With
    !> scalar FINAL subroutines only, an array of it has none.
    module subroutine tree_final_check(dt)
        integer, value :: dt
        integer :: c, lf
        logical :: bad
        bad = final_proc(dt, 1, .true.) /= 0
        do c = 1, dtypes(dt)%ncomp
            if (dtypes(dt)%comps(c)%dt /= 0) then
                if (fin_static(dtypes(dt)%comps(c)%dt)) bad = .true.
            else if (dtypes(dt)%comps(c)%ptr_dt /= 0) then
                lf = dtypes(dt)%comps(c)%leaf0
                if (dtypes(dt)%leaves(lf)%owned .and. .not. dtypes(dt)%leaves(lf)%is_any) then
                    if (needs_final(dtypes(dt)%comps(c)%ptr_dt, dtypes(dt)%leaves(lf)%is_class)) bad = .true.
                end if
            end if
        end do
        if (bad) call error('finalization of an array component of '//dt_name(dt)//' inside '//dt_name(dt)// &
                            ' (by a FINAL subroutine of rank 1 or ELEMENTAL, or of its components) is not '// &
                            'supported yet')
    end subroutine tree_final_check

    !> Finalization of the object of type t with handle h: inline, or (in the
    !> finalization of an object of type t) by a call of the out-of-line one.
    module recursive subroutine finalize_row(h, t)
        integer, value :: h, t
        integer :: pc
        type(val_t) :: v
        if (dtypes(t)%fin_busy == 0) then
            call finalize_obj(heap_element(t, h), t, 0)
            return
        end if
        if (dtypes(t)%fin_entry == 0) call make_finalizer(t)
        v = gen_expr(h)
        call locate(h)
        pc = emit(OP_MOVI, dtypes(t)%fin_g, v%slot, 0, 0, 0, at_line, at_col)
        pc = emit(OP_CALL, 0, dtypes(t)%fin_entry, 0, 0, 0, at_line, at_col)
    end subroutine finalize_row

    !> The out-of-line finalization of an object of type t (jumped over
    !> here): the handle in slot fin_g is pushed on a stack of its own, so
    !> that it can call itself.
    module recursive subroutine make_finalizer(t)
        integer, value :: t
        integer :: j, pc, e, shape, r, sid, spid, gid
        character(:), allocatable :: sname
        logical :: keep
        type(val_t) :: one
        nhidden = nhidden + 1
        sname = '$fs'//int_str(int(nhidden, kind=i8))
        e = new_node(N_ENTITY, at_line, at_col)
        nodes(e)%name = sname
        shape = new_node(N_SHAPE, at_line, at_col)
        r = new_node(N_RANGE, at_line, at_col)
        call add_kid(shape, r)
        keep = static_decl
        static_decl = .true.
        call declare_array(e, sname, TY_I8, shape, .false., .true.)
        static_decl = keep
        sid = lookup(sname)
        spid = add_symbol(sname//'$sp', TY_I8, new_slot(BANK_INT, '', .true., ival=0_i8), .false.)
        gid = add_symbol(sname//'$g', TY_I8, new_slot(BANK_INT, '', .true., ival=0_i8), .false.)
        dtypes(t)%fin_g = syms(gid)%slot
        j = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
        dtypes(t)%fin_entry = prog%nc + 1
        one = constant_int(1_i8, TY_I8)
        pc = emit(OP_IADD, syms(spid)%slot, syms(spid)%slot, one%slot, 0, 8, at_line, at_col)
        pc = emit(OP_HEAP_GROW, 0, syms(sid)%arr, syms(spid)%slot, 0, 0, at_line, at_col)
        call emit_assignment(element_of(sname, spid), name_node_of(gid))
        call finalize_obj(heap_element(t, element_of(sname, spid)), t, 0)
        pc = emit(OP_ISUB, syms(spid)%slot, syms(spid)%slot, one%slot, 0, 8, at_line, at_col)
        pc = emit(OP_RET, 0, 0, 0, 0, 0, at_line, at_col)
        call patch_target(j, prog%nc + 1)
    end subroutine make_finalizer

    !> Finalization of array of structures n (type dt): the FINAL subroutine
    !> of its rank, else an elemental one for each element; and the
    !> components and parents of each element.
    module recursive subroutine finalize_arr(n, dt)
        integer, value :: n, dt
        integer :: r, pid, pe, iv, top, jexit, c, c0
        logical :: more
        r = rank_of(n)
        pid = final_proc(dt, r, .false.)
        if (pid > 0) call call_final(pid, n)
        pe = 0
        if (pid == 0) then
            pe = final_proc(dt, -1, .true.)
            if (pe > 0) then
                if (.not. procs(pe)%elemental) pe = 0
            end if
        end if
        more = .false.
        if (dtypes(dt)%parent /= 0) more = fin_static(dtypes(dt)%parent)
        c0 = 1
        if (dtypes(dt)%parent /= 0) c0 = 2
        do c = c0, dtypes(dt)%ncomp
            if (dtypes(dt)%comps(c)%dt /= 0) then
                if (fin_static(dtypes(dt)%comps(c)%dt)) more = .true.
            else if (dtypes(dt)%comps(c)%ptr_dt /= 0) then
                if (dtypes(dt)%leaves(dtypes(dt)%comps(c)%leaf0)%owned) more = .true.
            end if
        end do
        if (pe == 0 .and. .not. more) return
        if (nodes(n)%kind /= N_NAME .or. r /= 1) &
            call error_at(n, 'finalization of this array is not supported yet (only of whole arrays of rank 1)')
        call loop_begin(nodes(n)%name, iv, top, jexit)
        call finalize_obj(element_of(nodes(n)%name, iv), dt, merge(1, 2, pid == 0))
        call loop_end(iv, top, jexit)
    end subroutine finalize_arr

    !> Finalization of the object with handle h (none when h is 0), by its
    !> dynamic type if poly.
    !> Finalization of the object of the CLASS(*) value in slot (0: none),
    !> before it is freed (F2018 7.5.6.3): a call of the dispatcher, which
    !> runs the FINAL subroutines of its dynamic type.
    module subroutine finalize_any(slot)
        integer, value :: slot
        integer :: pc
        integer, allocatable :: tmp(:)
        if (anyfin_slot == 0) then
            anyfin_slot = new_slot(BANK_INT, '', .false.)
            allocate (anyfin_pcs(16))
            nanyfin = 0
        end if
        pc = emit(OP_MOVI, anyfin_slot, slot, 0, 0, 0, at_line, at_col)
        pc = emit(OP_CALL, 0, 0, 0, 0, 0, at_line, at_col)
        if (nanyfin == size(anyfin_pcs)) then
            allocate (tmp(2*nanyfin))
            tmp(1:nanyfin) = anyfin_pcs
            call move_alloc(tmp, anyfin_pcs)
        end if
        nanyfin = nanyfin + 1
        anyfin_pcs(nanyfin) = pc
    end subroutine finalize_any

    !> The dispatcher that finalize_any calls, after all units are compiled:
    !> for the value in anyfin_slot (dynamic type * ANY_SHIFT + object), the
    !> finalization of its object by its type's FINAL subroutines. Its slots
    !> are a frame of their own, saved when a FINAL subroutine deallocates
    !> another CLASS(*) object.
    module subroutine gen_any_finalizer()
        integer :: entry, fid, t, pc, jt, row, k, nend
        integer, allocatable :: ends(:)
        type(val_t) :: v, tv, cv, tc, c
        if (anyfin_slot == 0) return
        entry = prog%nc + 1
        do k = 1, nanyfin
            prog%a(anyfin_pcs(k)) = entry
        end do
        fid = new_frame()
        prog%frames(fid)%ilo = prog%ni + 1
        prog%frames(fid)%rlo = prog%nr + 1
        prog%frames(fid)%llo = prog%nl + 1
        prog%frames(fid)%clo = prog%ncs + 1
        prog%frames(fid)%zlo = prog%nz + 1
        prog%frames(fid)%alo = prog%narr + 1
        pc = emit(OP_FRAME_SAVE, 0, fid, 0, 0, 0, at_line, at_col)
        v = temp(TY_I8)
        pc = emit(OP_MOVI, v%slot, anyfin_slot, 0, 0, 0, at_line, at_col)
        cv = constant_int(ANY_SHIFT, TY_I8)
        tv = temp(TY_I8)
        pc = emit(OP_IDIV, tv%slot, v%slot, cv%slot, 0, 8, at_line, at_col)
        row = hidden_handle()
        pc = emit(OP_IMOD, syms(row)%slot, v%slot, cv%slot, 0, 8, at_line, at_col)
        allocate (ends(max(ndtypes, 1)))
        nend = 0
        do t = 1, ndtypes
            if (.not. fin_static(t)) cycle
            tc = constant_int(int(t, kind=i8), TY_I8)
            c = temp(TY_L)
            pc = emit(OP_IEQ, c%slot, tv%slot, tc%slot, 0, 0, at_line, at_col)
            jt = emit(OP_JMPF, 0, c%slot, 0, 0, 0, at_line, at_col)
            call finalize_row(name_node_of(row), t)
            nend = nend + 1
            ends(nend) = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
            call patch_target(jt, prog%nc + 1)
        end do
        do k = 1, nend
            call patch_target(ends(k), prog%nc + 1)
        end do
        pc = emit(OP_FRAME_RESTORE, 0, fid, 0, 0, 0, at_line, at_col)
        pc = emit(OP_RET, 0, 0, 0, 0, 0, at_line, at_col)
        prog%frames(fid)%ihi = prog%ni
        prog%frames(fid)%rhi = prog%nr
        prog%frames(fid)%lhi = prog%nl
        prog%frames(fid)%chi = prog%ncs
        prog%frames(fid)%zhi = prog%nz
        prog%frames(fid)%ahi = prog%narr
    end subroutine gen_any_finalizer

    module recursive subroutine finalize_handle(h, dt, poly, mode)
        integer, value :: h, dt
        logical, intent(in) :: poly
        integer, intent(in), optional :: mode
        integer :: pc, j, t, tn, jt, md
        type(val_t) :: hv, z, c, tv, tc
        md = 0
        if (present(mode)) md = mode
        hv = gen_expr(h)
        call locate(h)
        z = constant_int(0_i8, TY_I8)
        c = temp(TY_L)
        pc = emit(OP_INE, c%slot, hv%slot, z%slot, 0, 0, at_line, at_col)
        j = emit(OP_JMPF, 0, c%slot, 0, 0, 0, at_line, at_col)
        if (md /= 0) then
            ! An element of a CLASS array: no FINAL subroutine of rank 1 yet.
            do t = 1, ndtypes
                if (.not. extends_type(t, dt)) cycle
                if (.not. fin_static(t)) cycle
                if (final_proc(t, 1, .false.) /= 0) &
                    call error('finalization of CLASS arrays by FINAL subroutines of rank 1 is not supported yet')
            end do
        end if
        if (md /= 0 .and. .not. poly) then
            call finalize_obj(heap_element(dt, h), dt, md)
        else if (.not. poly) then
            call finalize_row(h, dt)
        else
            tn = new_node(N_CALL, at_line, at_col)
            nodes(tn)%name = tid_name(dt)
            call add_kid(tn, h)
            tv = gen_expr(tn)
            do t = 1, ndtypes
                if (.not. extends_type(t, dt)) cycle
                if (.not. fin_static(t)) cycle
                tc = constant_int(int(t, kind=i8), TY_I8)
                c = temp(TY_L)
                pc = emit(OP_IEQ, c%slot, tv%slot, tc%slot, 0, 0, at_line, at_col)
                jt = emit(OP_JMPF, 0, c%slot, 0, 0, 0, at_line, at_col)
                if (md /= 0) then
                    call finalize_obj(heap_element(t, h), t, md)
                else
                    call finalize_row(h, t)
                end if
                call patch_target(jt, prog%nc + 1)
            end do
        end if
        call patch_target(j, prog%nc + 1)
    end subroutine finalize_handle

    !> Finalization of variable name (a structure, an array of them, an
    !> ALLOCATABLE or CLASS one, or a CLASS array), if allocated.
    module recursive subroutine finalize_entity(name)
        character(*), intent(in) :: name
        integer :: id, iv, top, jexit, pc, j, c
        type(val_t) :: v
        id = lookup(name)
        if (id == 0) return
        if (syms(id)%is_any .and. syms(id)%rank == 0) then
            ! (An ALLOCATABLE CLASS(*) scalar: also freed.)
            v = gen_expr(name_node_of(id))
            call finalize_any(v%slot)
            pc = emit(OP_ANY_FREE, 0, v%slot, 0, 0, 0, at_line, at_col)
            return
        end if
        if (syms(id)%ptr_dt > 0 .and. syms(id)%rank == 0) then
            call finalize_handle(name_node_of(lookup(name//'$h')), syms(id)%ptr_dt, syms(id)%is_class)
        else if (syms(id)%ptr_dt > 0) then
            if (.not. is_class_array(id)) return
            v = gen_expr(alloc_call(name//'$h'))
            j = emit(OP_JMPF, 0, v%slot, 0, 0, 0, at_line, at_col)
            call loop_begin(name//'$h', iv, top, jexit)
            call finalize_handle(element_of(name//'$h', iv), syms(id)%ptr_dt, .true., 1)
            call loop_end(iv, top, jexit)
            call patch_target(j, prog%nc + 1)
        else if (syms(id)%ty == TY_DT .and. syms(id)%rank == 0) then
            c = new_node(N_NAME, at_line, at_col)
            nodes(c)%name = name
            call finalize_obj(c, syms(id)%dt, 0)
        else if (syms(id)%ty == TY_DT) then
            c = new_node(N_NAME, at_line, at_col)
            nodes(c)%name = name
            j = 0
            if (syms(id)%is_alloc) then
                v = gen_expr(alloc_call(name))
                j = emit(OP_JMPF, 0, v%slot, 0, 0, 0, at_line, at_col)
            end if
            call finalize_arr(c, syms(id)%dt)
            if (j /= 0) call patch_target(j, prog%nc + 1)
        end if
        if (pc < 0) continue
    end subroutine finalize_entity

    module function alloc_call(name) result(c)
        character(*), intent(in) :: name
        integer :: c, a
        c = new_node(N_CALL, at_line, at_col)
        nodes(c)%name = 'allocated'
        a = new_node(N_NAME, at_line, at_col)
        nodes(a)%name = name
        call add_kid(c, a)
    end function alloc_call

    !> The target t (type dt) of the user's assignment is finalized first.
    module recursive subroutine finalize_target(t, dt)
        integer, value :: t, dt
        integer :: id, j
        type(val_t) :: v
        if (rank_of(t) == 0) then
            call finalize_obj(t, dt, 0)
            return
        end if
        j = 0
        if (nodes(t)%kind == N_NAME) then
            id = lookup(nodes(t)%name)
            if (syms(id)%is_alloc) then
                v = gen_expr(alloc_call(nodes(t)%name))
                j = emit(OP_JMPF, 0, v%slot, 0, 0, 0, at_line, at_col)
            end if
        end if
        call finalize_arr(t, dt)
        if (j /= 0) call patch_target(j, prog%nc + 1)
    end subroutine finalize_target

    !> Local variable name of type dt is finalized on leaving its procedure
    !> (or BLOCK), unless it is saved. dt = -1: an ALLOCATABLE CLASS(*)
    !> scalar, whose object is finalized by its dynamic type (FINAL
    !> subroutines may be declared later) and freed.
    module subroutine register_local(name, dt, poly, attrs)
        character(*), intent(in) :: name
        integer, value :: dt, attrs
        logical, intent(in) :: poly
        type(name_t), allocatable :: tmp(:)
        if (dt /= -1 .and. nfinals_total == 0) return
        if (cur_proc == 0 .and. fin_blocks == 0) return
        if (iand(attrs, DECL_SAVE + DECL_POINTER) /= 0) return
        if (dt /= -1) then
            if (.not. needs_final(dt, poly)) return
        end if
        if (.not. allocated(finloc)) allocate (finloc(16))
        if (nfinloc == size(finloc)) then
            allocate (tmp(2*nfinloc))
            tmp(1:nfinloc) = finloc(1:nfinloc)
            call move_alloc(tmp, finloc)
        end if
        nfinloc = nfinloc + 1
        finloc(nfinloc)%s = name
    end subroutine register_local

    !> The local variables after mark are finalized, the last declared first.
    module recursive subroutine finalize_locals(mark)
        integer, value :: mark
        integer :: k
        do k = nfinloc, mark + 1, -1
            call finalize_entity(finloc(k)%s)
        end do
    end subroutine finalize_locals

    !> A function result (hidden structure name, type dt) to finalize after
    !> the statement; dt = -1 for an ALLOCATABLE CLASS(*) result (a hidden
    !> variable holding its value), whose object is freed, and -1 - t for an
    !> ALLOCATABLE CLASS(t) one (a hidden handle), finalized and freed.
    module subroutine pend_result(name, dt)
        character(*), intent(in) :: name
        integer, value :: dt
        type(name_t), allocatable :: tmp(:)
        integer, allocatable :: itmp(:)
        if (.not. allocated(pend_fin)) allocate (pend_fin(8), pend_fin_dt(8))
        if (npend_fin == size(pend_fin)) then
            allocate (tmp(2*npend_fin), itmp(2*npend_fin))
            tmp(1:npend_fin) = pend_fin(1:npend_fin)
            itmp(1:npend_fin) = pend_fin_dt(1:npend_fin)
            call move_alloc(tmp, pend_fin)
            call move_alloc(itmp, pend_fin_dt)
        end if
        npend_fin = npend_fin + 1
        pend_fin(npend_fin)%s = name
        pend_fin_dt(npend_fin) = dt
    end subroutine pend_result

    module recursive subroutine flush_results(mark)
        integer, value :: mark
        integer :: k, n, top, pc
        character(:), allocatable :: nm
        integer :: dt
        top = npend_fin
        do k = mark + 1, top
            nm = pend_fin(k)%s
            dt = pend_fin_dt(k)
            if (dt == -1) then
                pc = emit(OP_ANY_FREE, 0, syms(lookup(nm))%slot, 0, 0, 0, at_line, at_col)
                cycle
            end if
            if (dt < -1) then
                dt = -1 - dt
                if (needs_final(dt, .true.)) call finalize_handle(name_node_of(lookup(nm)), dt, .true.)
                pc = emit(OP_HFREE, 0, dtypes(dt)%root, syms(lookup(nm))%slot, 0, 0, at_line, at_col)
                cycle
            end if
            n = new_node(N_NAME, at_line, at_col)
            nodes(n)%name = nm
            call finalize_obj(n, dt, 0)
        end do
        npend_fin = mark
    end subroutine flush_results

    !> Whether dummy i (a leaf) of pid belongs to an INTENT(OUT) structure
    !> that is finalized on entry (and made undefined after that).
    module logical function final_out(pid, i) result(yes)
        integer, value :: pid, i
        integer :: j
        yes = .false.
        if (nfinals_total == 0) return
        do j = 1, procs(pid)%ono
            if (procs(pid)%odt(j) == 0 .or. procs(pid)%ointent(j) /= INTENT_OUT) cycle
            if (i < procs(pid)%ofirst(j) .or. i >= procs(pid)%ofirst(j) + dtypes(procs(pid)%odt(j))%nleaf) cycle
            yes = fin_static(procs(pid)%odt(j))
        end do
    end function final_out

    !> Whether dummy i (a leaf) of pid holds box numbers: an ALLOCATABLE
    !> component of each element of an array of structures (or of an array
    !> component of a structure).
    module logical function box_dummy(pid, i) result(yes)
        integer, value :: pid, i
        integer :: j, k
        type(leaf_t) :: lf
        yes = .false.
        do j = 1, procs(pid)%ono
            if (procs(pid)%odt(j) == 0) cycle
            if (i < procs(pid)%ofirst(j) .or. i >= procs(pid)%ofirst(j) + dtypes(procs(pid)%odt(j))%nleaf) cycle
            k = i - procs(pid)%ofirst(j) + 1
            lf = dtypes(procs(pid)%odt(j))%leaves(k)
            if (procs(pid)%orank(j) == 0) then
                yes = lf%ragged
            else
                yes = lf%alloc .and. lf%ptr_dt == 0
            end if
        end do
    end function box_dummy

    !> Whether call statement s has an array argument.
    module logical function has_array_arg(s) result(yes)
        integer, value :: s
        integer :: i, k
        yes = .false.
        do i = 1, nkids(s)
            k = kid(s, i)
            if (nodes(k)%kind == N_KWARG) k = nodes(k)%a
            if (rank_of(k) > 0) yes = .true.
        end do
    end function has_array_arg

    !> CALL of an elemental subroutine with array arguments (of one rank, which
    !> conform): a call for each element, in array element order.
    module recursive subroutine gen_elemental_call(s)
        integer, value :: s
        integer :: i, k, a1, s2, e, off, x, kw, rk, d
        integer :: iv(MAX_RANK), top(MAX_RANK), jexit(MAX_RANK)
        integer, allocatable :: offs(:, :), back(:)
        character(:), allocatable :: tname
        call locate(s)
        if (absent_array_split(s)) return
        ! (A section of a variable, passed in a hidden array, is copied back
        ! unless its dummy is INTENT(IN).)
        allocate (back(nkids(s)))
        back = 0
        a1 = 0
        rk = 0
        allocate (offs(MAX_RANK, nkids(s)))
        offs = 0
        do i = 1, nkids(s)
            k = kid(s, i)
            if (nodes(k)%kind == N_KWARG) k = nodes(k)%a
            if (rank_of(k) == 0) cycle
            if (rk == 0) then
                rk = rank_of(k)
            else if (rank_of(k) /= rk) then
                call error_at(k, 'the array arguments of an ELEMENTAL subroutine must have the same rank, '// &
                              int_str(int(rk, kind=i8))//', not '//int_str(int(rank_of(k), kind=i8)))
            end if
            if (nodes(k)%kind /= N_NAME) then
                ! An expression (or section): its value, in a hidden array.
                if (changed_section(i, k)) back(i) = k
                tname = array_temp(k)
                e = new_node(N_NAME, nodes(k)%line, nodes(k)%col)
                nodes(e)%name = tname
                if (nodes(kid(s, i))%kind == N_KWARG) then
                    nodes(kid(s, i))%a = e
                else
                    nodes(s)%kids(i) = e
                end if
                k = e
            end if
            if (a1 == 0) then
                a1 = k
            else
                ! The offsets of its elements from those of the first array.
                do d = 1, rk
                    off = hidden_handle()
                    x = new_node(N_BINARY, at_line, at_col)
                    nodes(x)%op = OP_SUB
                    call set_a(x, bound_dim('lbound', nodes(k)%name, d))
                    call set_b(x, bound_dim('lbound', nodes(a1)%name, d))
                    call emit_assignment(name_node_of(off), x)
                    offs(d, i) = off
                end do
            end if
        end do
        ! (The last subscript varies slowest.)
        do d = rk, 1, -1
            call dim_loop_begin(nodes(a1)%name, d, iv(d), top(d), jexit(d))
        end do
        s2 = new_node(N_CALL_STMT, nodes(s)%line, nodes(s)%col)
        nodes(s2)%name = nodes(s)%name
        do i = 1, nkids(s)
            k = kid(s, i)
            kw = 0
            if (nodes(k)%kind == N_KWARG) then
                kw = k
                k = nodes(k)%a
            end if
            if (rank_of(k) > 0) then
                e = new_node(N_CALL, at_line, at_col)
                nodes(e)%name = nodes(k)%name
                do d = 1, rk
                    if (offs(d, i) == 0) then
                        call add_kid(e, name_node_of(iv(d)))
                    else
                        x = new_node(N_BINARY, at_line, at_col)
                        nodes(x)%op = OP_ADD
                        call set_a(x, name_node_of(iv(d)))
                        call set_b(x, name_node_of(offs(d, i)))
                        call add_kid(e, x)
                    end if
                end do
            else
                e = k
            end if
            if (kw /= 0) then
                x = new_node(N_KWARG, nodes(kw)%line, nodes(kw)%col)
                nodes(x)%name = nodes(kw)%name
                nodes(x)%a = e
                e = x
            end if
            call add_kid(s2, e)
        end do
        call gen_stmt(s2)
        do d = 1, rk
            call loop_end(iv(d), top(d), jexit(d))
        end do
        do i = 1, nkids(s)
            if (back(i) == 0) cycle
            k = kid(s, i)
            if (nodes(k)%kind == N_KWARG) k = nodes(k)%a
            call emit_assignment(back(i), name_node_of(lookup(nodes(k)%name)))
        end do
    contains
        !> Whether argument i of s, k, is a section of a variable whose dummy
        !> may change it.
        logical function changed_section(i, k) result(yes)
            integer, value :: i, k
            integer :: id, pid, j
            yes = .false.
            if (nodes(k)%kind /= N_CALL) return
            id = lookup(nodes(k)%name)
            if (id == 0) return
            if (syms(id)%proc > 0 .or. syms(id)%rank == 0 .or. syms(id)%is_param) return
            if (generic_intrinsic(k)) return
            id = lookup(nodes(s)%name)
            if (id == 0) return
            pid = syms(id)%proc
            if (pid <= 0) return
            j = i
            if (nodes(kid(s, i))%kind == N_KWARG) then
                do j = 1, procs(pid)%ono
                    if (procs(pid)%oname(j)%s == nodes(kid(s, i))%name) exit
                end do
            end if
            if (j > procs(pid)%ono) return
            yes = procs(pid)%ointent(j) /= INTENT_IN
        end function changed_section

        !> LBOUND or UBOUND (name) of array arr in dimension d.
        integer function bound_dim(name, arr, d) result(c)
            character(*), intent(in) :: name, arr
            integer, value :: d
            c = bound_call(name, arr)
            nodes(kid(c, 2))%ival = d
            nodes(kid(c, 2))%name = int_str(int(d, kind=i8))
        end function bound_dim

        !> The start of a loop over dimension d of array arr (see loop_begin).
        subroutine dim_loop_begin(arr, d, iv, top, jexit)
            character(*), intent(in) :: arr
            integer, value :: d
            integer, intent(out) :: iv, top, jexit
            integer :: hv, pc
            type(val_t) :: c
            iv = hidden_handle()
            hv = hidden_handle()
            call emit_assignment(name_node_of(iv), bound_dim('lbound', arr, d))
            call emit_assignment(name_node_of(hv), bound_dim('ubound', arr, d))
            top = prog%nc + 1
            c = temp(TY_L)
            pc = emit(OP_ILE, c%slot, syms(iv)%slot, syms(hv)%slot, 0, 0, at_line, at_col)
            jexit = emit(OP_JMPF, 0, c%slot, 0, 0, 0, at_line, at_col)
        end subroutine dim_loop_begin
    end subroutine gen_elemental_call

    !> An array argument of an elemental call that is an OPTIONAL dummy
    !> argument of the caller may be absent (when another argument is an
    !> array): if it is present, the call is made element by element as usual;
    !> otherwise without it, the arguments after it given by keyword. True
    !> when s had such an argument (and its code is generated).
    recursive logical function absent_array_split(s) result(split)
        integer, value :: s
        integer :: i, k, id, pid, s2, a, x, pc, jf, je, p, pnode, arg
        integer, allocatable :: kids0(:), kwa0(:)
        type(val_t) :: c
        split = .false.
        id = lookup(nodes(s)%name)
        if (id == 0) return
        pid = syms(id)%proc
        if (pid == 0) return
        do i = 1, nkids(s)
            k = kid(s, i)
            if (nodes(k)%kind == N_KWARG) k = nodes(k)%a
            if (nodes(k)%kind /= N_NAME) cycle
            if (any(known_present(1:nknown_present) == k)) cycle
            if (rank_of(k) == 0) cycle
            id = lookup(nodes(k)%name)
            if (id == 0) cycle
            if (syms(id)%pres == 0) cycle
            split = .true.
            exit
        end do
        if (.not. split) return
        ! IF (PRESENT(x)): the call as it is, with x known to be present.
        pnode = new_node(N_CALL, nodes(k)%line, nodes(k)%col)
        nodes(pnode)%name = 'present'
        arg = new_node(N_NAME, nodes(k)%line, nodes(k)%col)
        nodes(arg)%name = nodes(k)%name
        call add_kid(pnode, arg)
        c = gen_condition(pnode)
        jf = emit(OP_JMPF, 0, c%slot, 0, 0, 0, at_line, at_col)
        if (nknown_present == size(known_present)) call error_at(k, 'too many OPTIONAL array arguments')
        nknown_present = nknown_present + 1
        known_present(nknown_present) = k
        ! (Which rewrites expression arguments in s as hidden arrays, assigned
        ! only on this branch: the other uses the arguments as they were.)
        allocate (kids0(nkids(s)), kwa0(nkids(s)))
        do a = 1, nkids(s)
            kids0(a) = kid(s, a)
            kwa0(a) = 0
            if (nodes(kids0(a))%kind == N_KWARG) kwa0(a) = nodes(kids0(a))%a
        end do
        call gen_elemental_call(s)
        do a = 1, size(kids0)
            nodes(s)%kids(a) = kids0(a)
            if (kwa0(a) /= 0) nodes(kids0(a))%a = kwa0(a)
        end do
        nknown_present = nknown_present - 1
        je = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
        call patch_target(jf, prog%nc + 1)
        ! ELSE: the call without x.
        s2 = new_node(N_CALL_STMT, nodes(s)%line, nodes(s)%col)
        nodes(s2)%name = nodes(s)%name
        p = 0
        do a = 1, nkids(s)
            x = kid(s, a)
            if (a == i) cycle
            if (a > i .and. nodes(x)%kind /= N_KWARG) then
                if (a > procs(pid)%ono) call error_at(x, 'too many arguments to "'//nodes(s)%name//'"')
                p = new_node(N_KWARG, nodes(x)%line, nodes(x)%col)
                nodes(p)%name = procs(pid)%oname(a)%s
                nodes(p)%a = x
                x = p
            end if
            call add_kid(s2, x)
        end do
        call gen_stmt(s2)
        call patch_target(je, prog%nc + 1)
        call locate(s)
        pc = 0
    end function absent_array_split

    !> A hidden ALLOCATABLE array (of k's rank) holding the value of expression k.
    module recursive function array_temp(k) result(tname)
        integer, value :: k
        character(:), allocatable :: tname
        integer :: e, shape, r, ty, keep_clen, keep_len_node, i
        logical :: keep
        ty = value_type(k)
        call locate(k)
        if (ty == TY_DT .or. ty == TY_NONE) &
            call error_at(k, 'this array argument of an ELEMENTAL subroutine must be a variable (for now)')
        ! (CHARACTER: of deferred length, which the value gives.)
        keep_clen = decl_clen
        keep_len_node = decl_len_node
        decl_clen = -1
        decl_len_node = 0
        nhidden = nhidden + 1
        tname = '$ea'//int_str(int(nhidden, kind=i8))
        e = new_node(N_ENTITY, at_line, at_col)
        nodes(e)%name = tname
        shape = new_node(N_SHAPE, at_line, at_col)
        do i = 1, rank_of(k)
            r = new_node(N_RANGE, at_line, at_col)
            call add_kid(shape, r)
        end do
        keep = static_decl
        static_decl = .false.
        call declare_array(e, tname, ty, shape, .false., .true.)
        static_decl = keep
        decl_clen = keep_clen
        decl_len_node = keep_len_node
        e = new_node(N_NAME, at_line, at_col)
        nodes(e)%name = tname
        call emit_assignment(e, k)
    end function array_temp

    !> Whether declaration s (ALLOCATABLE) declares only scalars, which are
    !> handles like pointers.
    module logical function alloc_scalars(s) result(yes)
        integer, value :: s
        integer :: i
        yes = nodes(s)%b == 0
        do i = 1, nkids(s)
            if (nodes(kid(s, i))%b /= 0) yes = .false.
        end do
    end function alloc_scalars

    !> The declared type of CLASS array n (a whole array), or 0.
    module integer function class_array_dt(n) result(dt)
        integer, value :: n
        integer :: id
        dt = 0
        if (nodes(n)%kind /= N_NAME) return
        id = lookup(nodes(n)%name)
        if (id == 0) return
        if (.not. is_class_array(id)) return
        dt = syms(id)%ptr_dt
    end function class_array_dt

    !> Whether symbol id is a CLASS array (an array of handles with an alias).
    module logical function is_class_array(id) result(yes)
        integer, value :: id
        yes = .false.
        if (syms(id)%rank == 0 .or. syms(id)%ptr_dt == 0) return
        yes = lookup(syms(id)%name//'$h') > 0
    end function is_class_array

    !> CLASS(t), ALLOCATABLE :: name(:): an array of handles, and its alias
    !> name$h for the handles themselves.
    module subroutine declare_class_array(e, s, dt, attrs)
        integer, value :: e, s, dt, attrs
        integer :: shape, id, k
        shape = nodes(e)%b
        if (shape == 0) shape = nodes(s)%b
        call locate(e)
        if (nkids(shape) /= 1) call error('CLASS arrays of rank above 1 are not supported yet')
        if (iand(attrs, DECL_POINTER) /= 0) call error('arrays of pointers to derived types are not supported yet')
        if (dtypes(dt)%heap == 0) call error('CLASS variables of '//dt_name(dt)//' are not supported yet, since '// &
                                             'it has ALLOCATABLE or POINTER components')
        call declare_array(e, nodes(e)%name, TY_I8, shape, .false., .true.)
        id = lookup(nodes(e)%name)
        syms(id)%ptr_dt = dt
        syms(id)%is_class = .true.
        k = add_symbol(nodes(e)%name//'$h', TY_I8, 0, .false.)
        syms(k)%rank = syms(id)%rank
        syms(k)%arr = syms(id)%arr
        syms(k)%is_alloc = .true.
        call set_access(nodes(e)%name, attrs)
    end subroutine declare_class_array

    !> A call of LBOUND or UBOUND (name) of array arr along dimension 1.
    module integer function bound_call(name, arr) result(c)
        character(*), intent(in) :: name, arr
        integer :: a, d
        c = new_node(N_CALL, at_line, at_col)
        nodes(c)%name = name
        a = new_node(N_NAME, at_line, at_col)
        nodes(a)%name = arr
        call add_kid(c, a)
        d = new_node(N_INT, at_line, at_col)
        nodes(d)%name = '1'
        nodes(d)%ival = 1
        call add_kid(c, d)
    end function bound_call

    !> Element arr(i) for hidden index symbol iv.
    module integer function element_of(arr, iv) result(c)
        character(*), intent(in) :: arr
        integer, value :: iv
        c = new_node(N_CALL, at_line, at_col)
        nodes(c)%name = arr
        call add_kid(c, name_node_of(iv))
    end function element_of

    !> A loop over the elements of rank-1 array arr: iv is the index.
    module recursive subroutine loop_begin(arr, iv, top, jexit)
        character(*), intent(in) :: arr
        integer, intent(out) :: iv, top, jexit
        integer :: hv, pc
        type(val_t) :: c
        character(:), allocatable :: name
        ! (A copy: arr may be a symbol's name, and the table grows below.)
        name = arr
        iv = hidden_handle()
        hv = hidden_handle()
        call emit_assignment(name_node_of(iv), bound_call('lbound', name))
        call emit_assignment(name_node_of(hv), bound_call('ubound', name))
        top = prog%nc + 1
        c = temp(TY_L)
        pc = emit(OP_ILE, c%slot, syms(iv)%slot, syms(hv)%slot, 0, 0, at_line, at_col)
        jexit = emit(OP_JMPF, 0, c%slot, 0, 0, 0, at_line, at_col)
    end subroutine loop_begin

    module subroutine loop_end(iv, top, jexit)
        integer, value :: iv, top, jexit
        integer :: pc
        type(val_t) :: one
        one = constant_int(1_i8, TY_I8)
        pc = emit(OP_IADD, syms(iv)%slot, syms(iv)%slot, one%slot, 0, 8, at_line, at_col)
        pc = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
        call patch_target(pc, top)
        call patch_target(jexit, prog%nc + 1)
    end subroutine loop_end

    !> ALLOCATE or DEALLOCATE of the handles of CLASS array (alias) hname.
    module recursive subroutine alloc_handles(kind, hname, item)
        integer, value :: kind, item
        character(*), intent(in) :: hname
        integer :: s2, r, i
        s2 = new_node(kind, at_line, at_col)
        nodes(s2)%name = ''
        if (kind == N_ALLOCATE) then
            r = new_node(N_CALL, nodes(item)%line, nodes(item)%col)
            nodes(r)%name = hname
            do i = 1, nkids(item)
                call add_kid(r, kid(item, i))
            end do
        else
            r = new_node(N_NAME, at_line, at_col)
            nodes(r)%name = hname
        end if
        call add_kid(s2, r)
        call gen_allocate(s2)
    end subroutine alloc_handles

    !> A static array of structures k (of type dt) passed to a CLASS array
    !> dummy: an array of handles to copies of its elements (returned), copied
    !> back (if back) and freed after the call.
    module recursive integer function array_heap_copy(k, dt, back) result(h)
        integer, value :: k, dt
        logical, intent(in) :: back
        integer :: e, shape, r, id, iv, top, jexit, hid, rng
        character(:), allocatable :: tname
        logical :: keep
        nhidden = nhidden + 1
        tname = '$ka'//int_str(int(nhidden, kind=i8))
        e = new_node(N_ENTITY, at_line, at_col)
        nodes(e)%name = tname
        shape = new_node(N_SHAPE, at_line, at_col)
        r = new_node(N_RANGE, at_line, at_col)
        call add_kid(shape, r)
        keep = static_decl
        static_decl = .false.
        call declare_array(e, tname, TY_I8, shape, .false., .true.)
        static_decl = keep
        id = lookup(tname)
        ! Its bounds are those of k.
        r = new_node(N_CALL, at_line, at_col)
        rng = new_node(N_RANGE, at_line, at_col)
        call set_a(rng, bound_call('lbound', nodes(k)%name))
        call set_b(rng, bound_call('ubound', nodes(k)%name))
        call add_kid(r, rng)
        call alloc_handles(N_ALLOCATE, tname, r)
        call loop_begin(tname, iv, top, jexit)
        hid = hidden_handle()
        call new_object(hid, dt)
        call emit_assignment(heap_element(dt, name_node_of(hid)), element_of(nodes(k)%name, iv))
        call emit_assignment(element_of(tname, iv), name_node_of(hid))
        call loop_end(iv, top, jexit)
        if (ncopyback == size(copybacks)) call error('too many values are passed to CLASS dummies at once')
        ncopyback = ncopyback + 1
        copybacks(ncopyback) = copyback_t()
        copybacks(ncopyback)%hsym = id
        copybacks(ncopyback)%actual = k
        copybacks(ncopyback)%dt = dt
        copybacks(ncopyback)%arr = .true.
        copybacks(ncopyback)%any = .false.
        copybacks(ncopyback)%back = back .and. struct_variable(k)
        h = name_node_of(id)
    end function array_heap_copy

    !> After the call: the elements copied back, the copies freed.
    module recursive subroutine finish_array_copy(cb)
        type(copyback_t), intent(in) :: cb
        integer :: iv, top, jexit, pc
        character(:), allocatable :: tname
        type(val_t) :: v
        tname = syms(cb%hsym)%name
        call loop_begin(tname, iv, top, jexit)
        if (cb%back) call emit_assignment(element_of(nodes(cb%actual)%name, iv), &
                                          heap_element(cb%dt, element_of(tname, iv)))
        v = gen_expr(element_of(tname, iv))
        pc = emit(OP_HFREE, 0, dtypes(cb%dt)%root, v%slot, 0, 0, at_line, at_col)
        call loop_end(iv, top, jexit)
        call alloc_handles(N_DEALLOCATE, tname, 0)
    end subroutine finish_array_copy

    !> CLASS(*), ALLOCATABLE or POINTER variables: their value, 0 when
    !> unallocated (or null).
    module subroutine declare_any(s)
        integer, value :: s
        integer :: i, e, attrs, id, pc, slot
        attrs = int(nodes(s)%ival)
        do i = 1, nkids(s)
            e = kid(s, i)
            call locate(e)
            if (is_dummy_or_result(nodes(e)%name)) cycle
            if (iand(attrs, DECL_ALLOCATABLE + DECL_POINTER) == 0) &
                call error('CLASS(*) "'//nodes(e)%name//'" must be a dummy argument, ALLOCATABLE or a POINTER')
            if (nodes(e)%b /= 0 .or. nodes(s)%b /= 0) then
                ! An ALLOCATABLE array: storage that takes its type (bank and
                ! kind, or handles to objects of a derived type) when allocated.
                if (iand(attrs, DECL_ALLOCATABLE) == 0) call error('POINTER arrays of CLASS(*) are not supported yet')
                if (find_in_scope(cur_scope, nodes(e)%name) > 0) &
                    call error('"'//nodes(e)%name//'" is already declared')
                call declare_array(e, nodes(e)%name, TY_I8, merge(nodes(e)%b, nodes(s)%b, nodes(e)%b /= 0), &
                                   .false., .true.)
                id = lookup(nodes(e)%name)
                syms(id)%is_any = .true.
                prog%arrays(syms(id)%arr)%any_type = .true.
                call set_access(nodes(e)%name, attrs)
                cycle
            end if
            if (find_in_scope(cur_scope, nodes(e)%name) > 0) call error('"'//nodes(e)%name//'" is already declared')
            slot = new_slot(BANK_INT, nodes(e)%name, .true., ival=0_i8)
            if (cur_proc > 0 .and. iand(attrs, DECL_SAVE) == 0) &
                pc = emit(OP_MOVI, slot, new_slot(BANK_INT, '', .true., ival=0_i8), 0, 0, 0, at_line, at_col)
            id = add_symbol(nodes(e)%name, TY_I8, slot, .false.)
            syms(id)%is_any = .true.
            syms(id)%is_alloc = iand(attrs, DECL_ALLOCATABLE) /= 0
            syms(id)%is_pointer = iand(attrs, DECL_POINTER) /= 0
            call set_access(nodes(e)%name, attrs)
            if (syms(id)%is_alloc) call register_local(nodes(e)%name, -1, .false., attrs)
        end do
    end subroutine declare_any

    !> TYPE(t), POINTER :: name(:, ...): the structure's symbol, whose leaves
    !> are POINTER arrays of rank (component rank) + (declared rank); p => x
    !> associates each with the same leaf of x.
    module subroutine declare_ptr_struct_array(e, name, dt, shape)
        integer, value :: e, dt, shape
        character(*), intent(in) :: name
        integer :: r, dm, spec, m, arr, id, pc
        r = nkids(shape)
        do dm = 1, r
            spec = kid(shape, dm)
            if (nodes(spec)%kind /= N_RANGE .or. nodes(spec)%a /= 0 .or. nodes(spec)%b /= 0 .or. &
                nodes(spec)%ival /= 0) &
                call error_at(e, 'POINTER array "'//name//'" must have a deferred shape, such as (:)')
        end do
        if (nodes(e)%a /= 0 .and. nodes(e)%ival /= 1) call error_at(e, 'a pointer is initialized with "=> null()"')
        do m = 1, dtypes(dt)%nleaf
            associate (lf => dtypes(dt)%leaves(m))
                if (lf%alloc .or. lf%pointer .or. lf%ragged .or. lf%deferred .or. lf%ptr_dt > 0) &
                    call error_at(e, 'arrays of pointers to '//dt_name(dt)//' are not supported yet, since it has '// &
                                  'ALLOCATABLE or POINTER components')
                if (lf%rank + r > MAX_RANK) call error_at(e, '"'//name//'" would have more than 15 dimensions')
                arr = new_array(name//'%'//lf%path, lf%rank + r)
                call set_array_type(arr, lf%ty)
                if (lf%ty == TY_STR) prog%arrays(arr)%clen = lf%clen
                prog%arrays(arr)%is_pointer = .true.
                if (.not. static_decl) pc = emit(OP_PNULLIFY, 0, arr, 0, 0, 0, at_line, at_col)
                id = add_symbol(name//'%'//lf%path, lf%ty, 0, .false.)
                syms(id)%rank = lf%rank + r
                syms(id)%arr = arr
                syms(id)%is_pointer = .true.
            end associate
        end do
        id = add_symbol(name, TY_DT, 0, .false.)
        syms(id)%dt = dt
        syms(id)%rank = r
        syms(id)%ptr_leaves = .true.
        syms(id)%is_pointer = .true.
    end subroutine declare_ptr_struct_array

    !> For an array of pointers to a derived type t: t => v (what = 1),
    !> NULLIFY (t) (what = 2). Returns .false. when t is not one.
    module recursive logical function ptr_struct_op(t, v, what) result(done)
        integer, value :: t, v, what
        integer :: id, m, tl, pc, dt, lid
        type(sref_t) :: sr
        logical :: found, nullify
        done = .false.
        if (nodes(t)%kind /= N_NAME) return
        id = lookup(nodes(t)%name)
        if (id == 0) return
        if (.not. syms(id)%ptr_leaves) return
        done = .true.
        dt = syms(id)%dt
        if (syms(id)%intent_in) call error('cannot change the association of INTENT(IN) pointer "'// &
                                           syms(id)%name//'"')
        nullify = what == 2
        if (.not. nullify) nullify = nodes(v)%kind == N_CALL .and. nodes(v)%name == 'null'
        if (nullify) then
            do m = 1, dtypes(dt)%nleaf
                lid = lookup(syms(id)%name//'%'//dtypes(dt)%leaves(m)%path)
                pc = emit(OP_PNULLIFY, 0, syms(lid)%arr, 0, 0, 0, at_line, at_col)
            end do
            return
        end if
        call locate(v)
        if (nodes(v)%kind /= N_NAME .and. nodes(v)%kind /= N_CALL .and. nodes(v)%kind /= N_COMPONENT) &
            call error('the target of => must be a variable, a pointer or null()')
        call resolve(v, sr, found)
        if (.not. found .or. sr%dt == 0) call error('the target of "'//syms(id)%name//'" must be a '//dt_name(dt))
        if (sr%dt /= dt) call error('pointer "'//syms(id)%name//'" is '//dt_name(dt)//', but its target is '// &
                                    dt_name(sr%dt))
        if (struct_rank(sr) /= syms(id)%rank) &
            call error('pointer "'//syms(id)%name//'" and its target differ in rank')
        call check_struct_target(v)
        do m = 1, dtypes(dt)%nleaf
            tl = new_node(N_NAME, nodes(t)%line, nodes(t)%col)
            nodes(tl)%name = syms(id)%name//'%'//dtypes(dt)%leaves(m)%path
            leaf_ptr_assign = .true.
            call gen_ptr_assign(tl, leaf_node(sr, m))
            leaf_ptr_assign = .false.
        end do
    contains
        !> The variable at the base of the target must be a TARGET, a pointer
        !> or a dummy argument.
        subroutine check_struct_target(x)
            integer, value :: x
            integer :: b, bid, k
            b = x
            do while (nodes(b)%kind == N_COMPONENT)
                b = nodes(b)%a
            end do
            bid = lookup(nodes(b)%name)
            if (bid == 0) return
            ! (A hidden window into an ALLOCATABLE component, already checked
            ! when its statement was canonicalized.)
            if (syms(bid)%name(1:1) == '$') return
            if (cur_proc > 0) then
                ! (A dummy argument of derived type, as declared.)
                if (any([(procs(cur_proc)%oname(k)%s == syms(bid)%name, k = 1, procs(cur_proc)%ono)])) return
            end if
            if (.not. (syms(bid)%is_pointer .or. syms(bid)%is_target .or. syms(bid)%intent_in .or. &
                       is_dummy_symbol(bid))) &
                call error('"'//syms(bid)%name//'" needs the TARGET attribute to be the target of a pointer')
        end subroutine check_struct_target
    end function ptr_struct_op

    !> TYPE(t), POINTER variable: its handle, an INTEGER (0 when null).
    module subroutine declare_dtptr(e, name, dt)
        integer, value :: e, dt
        character(*), intent(in) :: name
        integer :: slot, id, pc
        if (nodes(e)%b /= 0) call error_at(e, 'arrays of pointers to derived types are not supported yet')
        if (nodes(e)%a /= 0 .and. nodes(e)%ival /= 1) call error_at(e, 'a pointer is initialized with "=> null()"')
        ! (A type without a heap: the pointer can point to elements of an array
        ! of the type, gen_dt_ptr_assign.)
        if (nodes(e)%a /= 0) then
            slot = new_slot(BANK_INT, name, .true., ival=0_i8)
            if (.not. static_decl) pc = emit(OP_MOVI, slot, new_slot(BANK_INT, '', .true., ival=0_i8), 0, 0, 0, &
                                             at_line, at_col)
        else
            slot = new_slot(BANK_INT, name, .false.)
            if (.not. static_decl) pc = emit(OP_UNDEF, 0, slot, BANK_INT, 0, 0, at_line, at_col)
        end if
        id = add_symbol(name, TY_DT, slot, .false.)
        syms(id)%dt = dt
        syms(id)%is_pointer = .true.
        syms(id)%ptr_dt = dt
        id = add_symbol(name//'$h', TY_I8, slot, .false.)
        syms(id)%ptr_dt = dt
    end subroutine declare_dtptr

    !> p => q for pointers to type dt: handles.
    module recursive subroutine gen_dt_ptr_assign(h, dt, v)
        integer, value :: h, dt, v
        integer :: hv, vdt, z, id, hid
        logical :: cls
        call locate(v)
        id = lookup(nodes(h)%name)
        if (syms(id)%intent_in) call error('cannot change the association of an INTENT(IN) pointer')
        if (nodes(v)%kind == N_CALL .and. nodes(v)%name == 'null') then
            z = new_node(N_INT, nodes(v)%line, nodes(v)%col)
            nodes(z)%name = '0'
            call emit_assignment(h, z)
            return
        end if
        hv = dt_handle(v, vdt)
        if (hv == 0) then
            if (alias_assign(id, dt, v)) return
            if (is_struct(v, vdt)) then
                if (view_target(vdt)) then
                    call gen_view()
                    return
                end if
                if (.not. extends_type(vdt, dt) .or. (vdt /= dt .and. .not. pointer_is_class())) &
                    call error('a pointer to '//dt_name(dt)//' cannot point to a '//dt_name(vdt))
                if (syms(id)%alias_of /= 0) &
                    call error('pointer "'//pointer_name(id)//'" points to elements of "'// &
                               syms(syms(id)%alias_of)%name//'", so it can only be associated with them')
                ! (An error when reached, so that a program whose library has
                ! such a statement runs where it does not use it.)
                call locate(v)
                z = emit(OP_FAIL_MSG, 0, new_slot(BANK_CHAR, '', .true., sval='pointing to a '//dt_name(vdt)// &
                         ' variable is not supported yet, since it has array, deferred-length CHARACTER or '// &
                         'ALLOCATABLE components of its own'), 0, 0, 0, at_line, at_col)
                return
            end if
            call error('the target of a pointer to '//dt_name(dt)//' must be such a pointer or null()')
        end if
        ! (h may be the pointer's handle, p$h: whether p is CLASS.)
        cls = syms(id)%is_class
        if (lookup(handle_owner(nodes(h)%name)) > 0) cls = cls .or. syms(lookup(handle_owner(nodes(h)%name)))%is_class
        if (cls) then
            if (.not. extends_type(vdt, dt)) call error('a CLASS('//dtypes(dt)%name//') pointer cannot point to a '// &
                                                        dt_name(vdt))
        else if (vdt /= dt) then
            call error('a pointer to '//dt_name(dt)//' cannot point to a '//dt_name(vdt))
        end if
        if (syms(id)%alias_of /= 0) then
            ! (Another pointer: it must point into the same array.)
            hid = 0
            if (nodes(hv)%kind == N_NAME) hid = lookup(nodes(hv)%name)
            if (hid == 0) call error('pointer "'//pointer_name(id)//'" points to elements of "'// &
                                     syms(syms(id)%alias_of)%name//'", so it can only be associated with them')
            if (syms(hid)%alias_of /= syms(id)%alias_of) &
                call error('pointer "'//pointer_name(id)//'" points to elements of "'//syms(syms(id)%alias_of)%name// &
                           '", so it can only be associated with them')
        else if (aliasable(dt)) then
            hid = 0
            if (nodes(hv)%kind == N_NAME) hid = lookup(nodes(hv)%name)
            if (hid > 0) syms(id)%alias_of = syms(hid)%alias_of
        end if
        call emit_assignment(h, hv)
    contains
        !> Whether the structure v of type vdt can be the target as a view:
        !> the pointer does not point into an array (alias_of), and each
        !> component of vdt is a scalar whose heap column is a plain array
        !> (not of boxes or of deferred-length CHARACTER).
        logical function view_target(vdt) result(yes)
            integer, value :: vdt
            integer :: m, col
            yes = .false.
            if (syms(id)%alias_of /= 0) return
            if (dtypes(vdt)%heap == 0) return
            if (.not. extends_type(vdt, dt)) return
            if (vdt /= dt .and. .not. pointer_is_class()) return
            do m = 1, dtypes(vdt)%nleaf
                if (dtypes(vdt)%leaves(m)%rank /= 0 .or. dtypes(vdt)%leaves(m)%deferred) return
                col = heap_col(vdt, m)
                if (col == 0) return
                if (prog%arrays(col)%boxes .or. prog%arrays(col)%rank /= 1) return
            end do
            yes = .true.
        end function view_target

        logical function pointer_is_class() result(yes)
            integer :: oid
            yes = syms(id)%is_class
            oid = lookup(handle_owner(nodes(h)%name))
            if (oid > 0) yes = yes .or. syms(oid)%is_class
        end function pointer_is_class

        !> p => v, v a structure of type vdt that is not an object of its
        !> heap: a view of v (OP_VIEW), one array pointer to each component,
        !> whose negative handle p takes; the VM sends p's accesses to the
        !> heap's columns to the view's pointers.
        subroutine gen_view()
            type(sref_t) :: sr
            logical :: found
            integer :: m, one
            integer, allocatable :: tgt(:)
            call resolve(v, sr, found)
            call check_view_target(v)
            allocate (tgt(dtypes(vdt)%nleaf))
            do m = 1, dtypes(vdt)%nleaf
                tgt(m) = leaf_node(sr, m)
            end do
            one = hidden_handle()
            call locate(v)
            call emit_view(vdt, tgt, one)
            call emit_assignment(h, name_node_of(one))
        end subroutine gen_view

        !> The variable at the base of the target must be a TARGET, a pointer
        !> or a dummy argument.
        subroutine check_view_target(x)
            integer, value :: x
            integer :: b, bid, k
            b = x
            do while (nodes(b)%kind == N_COMPONENT)
                b = nodes(b)%a
            end do
            if (nodes(b)%kind /= N_NAME .and. nodes(b)%kind /= N_CALL) return
            bid = lookup(nodes(b)%name)
            if (bid == 0) return
            if (syms(bid)%name(1:1) == '$') return
            if (cur_proc > 0) then
                if (any([(procs(cur_proc)%oname(k)%s == syms(bid)%name, k = 1, procs(cur_proc)%ono)])) return
            end if
            if (.not. (syms(bid)%is_pointer .or. syms(bid)%is_target .or. syms(bid)%intent_in .or. &
                       is_dummy_symbol(bid))) &
                call error('"'//syms(bid)%name//'" needs the TARGET attribute to be the target of a pointer')
        end subroutine check_view_target

        function pointer_name(k) result(nm)
            integer, value :: k
            character(:), allocatable :: nm
            nm = syms(k)%name
            if (len(nm) > 2) then
                if (nm(len(nm) - 1:) == '$h') nm = nm(1:len(nm) - 2)
            end if
        end function pointer_name

        !> p => x(i) for an aliasable type (with ALLOCATABLE components): the
        !> handle is the subscript, and p points into x from now on. False
        !> when v is not an element of a rank-1 array of the type.
        logical function alias_assign(k, pdt, x) result(done)
            integer, value :: k, pdt, x
            integer :: aid, sub, one, cond, jf, pc2
            type(val_t) :: c
            done = .false.
            if (.not. aliasable(pdt)) return
            if (nodes(x)%kind /= N_CALL) return
            aid = lookup(nodes(x)%name)
            if (aid == 0) return
            if (syms(aid)%dt /= pdt .or. syms(aid)%rank /= 1 .or. syms(aid)%ty /= TY_DT) return
            if (nkids(x) /= 1) return
            sub = kid(x, 1)
            if (nodes(sub)%kind == N_RANGE .or. nodes(sub)%kind == N_KWARG) return
            if (rank_of(sub) /= 0) return
            if (syms(k)%alias_of /= 0 .and. syms(k)%alias_of /= aid) &
                call error('pointer "'//pointer_name(k)//'" points to elements of "'//syms(syms(k)%alias_of)%name// &
                           '" and of "'//syms(aid)%name//'"; pointing into more than one array is not supported yet')
            if (.not. (syms(aid)%is_pointer .or. syms(aid)%is_target .or. syms(aid)%intent_in .or. &
                       is_dummy_symbol(aid))) &
                call error('"'//syms(aid)%name//'" needs the TARGET attribute to be the target of a pointer')
            syms(k)%alias_of = aid
            call emit_assignment(h, sub)
            ! (0 means null: the subscript must be positive.)
            one = new_node(N_INT, nodes(x)%line, nodes(x)%col)
            nodes(one)%name = '1'
            nodes(one)%ival = 1
            cond = new_node(N_BINARY, nodes(x)%line, nodes(x)%col)
            nodes(cond)%op = OP_LT
            nodes(cond)%a = h
            nodes(cond)%b = one
            c = gen_condition(cond)
            jf = emit(OP_JMPF, 0, c%slot, 0, 0, 0, at_line, at_col)
            pc2 = emit(OP_FAIL_MSG, 0, new_slot(BANK_CHAR, '', .true., sval='a pointer to an element of "'// &
                       syms(aid)%name//'" with a subscript below 1 is not supported yet'), 0, 0, 0, at_line, at_col)
            call patch_target(jf, prog%nc + 1)
            done = .true.
        end function alias_assign
    end subroutine gen_dt_ptr_assign

    !> Symbol hsym = the handle of a new view of type vdt (OP_VIEW): one array
    !> pointer to each component, pointed to tgt(m), the variable that is
    !> component m. The VM sends accesses to the heap's columns through the
    !> handle to the view's pointers.
    module subroutine emit_view(vdt, tgt, hsym)
        integer, value :: vdt, hsym
        integer, intent(in) :: tgt(:)
        integer :: m, n, first, arr, lid, tl, pc
        integer, allocatable :: cols(:)
        character(:), allocatable :: base
        integer, save :: nviews = 0
        if (prog%view_scratch == 0) then
            prog%view_scratch = new_array('$view', 1)
            call set_array_type(prog%view_scratch, TY_I8)
            prog%arrays(prog%view_scratch)%is_pointer = .true.
        end if
        n = dtypes(vdt)%nleaf
        nviews = nviews + 1
        base = '$view#'//int_str(int(nviews, kind=i8))
        allocate (cols(n))
        first = 0
        do m = 1, n
            arr = new_array(base//'%'//dtypes(vdt)%leaves(m)%path, 1)
            call set_array_type(arr, dtypes(vdt)%leaves(m)%ty)
            if (dtypes(vdt)%leaves(m)%ty == TY_STR) prog%arrays(arr)%clen = dtypes(vdt)%leaves(m)%clen
            prog%arrays(arr)%is_pointer = .true.
            if (m == 1) first = arr
            if (arr /= first + m - 1) call error('internal error: the pointers of a view are not consecutive')
            lid = add_symbol(base//'%'//dtypes(vdt)%leaves(m)%path, dtypes(vdt)%leaves(m)%ty, 0, .false.)
            syms(lid)%rank = 1
            syms(lid)%arr = arr
            syms(lid)%is_pointer = .true.
            syms(lid)%ptr_scalar = .true.
            cols(m) = heap_col(vdt, m)
        end do
        do m = 1, n
            tl = new_node(N_NAME, nodes(tgt(m))%line, nodes(tgt(m))%col)
            nodes(tl)%name = base//'%'//dtypes(vdt)%leaves(m)%path
            leaf_ptr_assign = .true.
            call gen_ptr_assign(tl, tgt(m))
            leaf_ptr_assign = .false.
        end do
        call set_view_cols(vdt, cols)
        pc = emit(OP_VIEW, syms(hsym)%slot, vdt, first, n, 0, at_line, at_col)
    end subroutine emit_view

    !> The heap column of leaf m of type t.
    integer function heap_col(t, m) result(col)
        integer, value :: t, m
        integer :: hid, lid
        col = 0
        hid = dtypes(t)%heap
        lid = find_in_scope(syms(hid)%scope, syms(hid)%name//'%'//dtypes(t)%leaves(m)%path)
        if (lid > 0) col = syms(lid)%arr
    end function heap_col

    !> prog%view_cols(t): the heap columns of t's components, once.
    subroutine set_view_cols(t, cols)
        integer, value :: t
        integer, intent(in) :: cols(:)
        type(int_list_t), allocatable :: tmp(:)
        if (.not. allocated(prog%view_cols)) allocate (prog%view_cols(max(ndtypes, 16)))
        if (size(prog%view_cols) < t) then
            allocate (tmp(max(2*size(prog%view_cols), t)))
            tmp(1:size(prog%view_cols)) = prog%view_cols
            call move_alloc(tmp, prog%view_cols)
        end if
        if (.not. allocated(prog%view_cols(t)%v)) prog%view_cols(t)%v = cols
    end subroutine set_view_cols

    !> ALLOCATE(p) for a pointer to type dt: a new object at the end of the
    !> heap, with the type's default values.
    module recursive subroutine heap_new(h, dt)
        integer, value :: h, dt
        integer :: m, one, el
        type(sref_t) :: sr
        logical :: found
        call locate(h)
        if (dtypes(dt)%abstract) call error('cannot allocate an object of ABSTRACT '//dt_name(dt))
        one = hidden_handle()
        call new_object(one, dt)
        el = name_node_of(one)
        call emit_assignment(h, el)
        el = heap_element(dt, name_node_of(one))
        call resolve(el, sr, found)
        do m = 1, dtypes(dt)%nleaf
            if (.not. has_default(dtypes(dt)%leaves(m))) cycle
            ! (Not a component of the elements of an ALLOCATABLE array
            ! component, which has none yet.)
            if (dtypes(dt)%leaves(m)%alloc .and. dtypes(dt)%leaves(m)%rank > 0) cycle
            ! (A CLASS(*) component: unallocated or null, its value 0, not
            ! an object holding 0.)
            raw_any = dtypes(dt)%leaves(m)%is_any
            call emit_assignment(leaf_node(sr, m), constant_node(dtypes(dt)%leaves(m)))
            raw_any = .false.
        end do
    end subroutine heap_new

    !> A binding statement d in the CONTAINS part of type dt: type-bound
    !> procedures (PROCEDURE), GENERIC bindings, or FINAL subroutines;
    !> overriding a binding inherited from the parent.
    module subroutine add_binding(dt, d)
        integer, value :: dt, d
        integer :: k, i
        type(tgen_t), allocatable :: gtmp(:)
        type(name_t), allocatable :: ntmp(:)
        if (nodes(d)%ival == 8) then
            if (.not. allocated(dtypes(dt)%finals)) allocate (dtypes(dt)%finals(0))
            do i = 1, nkids(d)
                ntmp = [dtypes(dt)%finals, name_t(nodes(kid(d, i))%name)]
                call move_alloc(ntmp, dtypes(dt)%finals)
            end do
            dtypes(dt)%fin_node = d
            nfinals_total = nfinals_total + 1
            return
        end if
        if (nodes(d)%ival == 4) then
            ! GENERIC :: name => bindings (more of them, for an inherited one).
            ntgens_total = ntgens_total + 1
            k = 0
            do i = 1, dtypes(dt)%ntgen
                if (dtypes(dt)%tgens(i)%name == nodes(d)%name) k = i
            end do
            if (k == 0) then
                if (.not. allocated(dtypes(dt)%tgens)) allocate (dtypes(dt)%tgens(4))
                if (dtypes(dt)%ntgen == size(dtypes(dt)%tgens)) then
                    allocate (gtmp(2*dtypes(dt)%ntgen))
                    gtmp(1:dtypes(dt)%ntgen) = dtypes(dt)%tgens(1:dtypes(dt)%ntgen)
                    call move_alloc(gtmp, dtypes(dt)%tgens)
                end if
                dtypes(dt)%ntgen = dtypes(dt)%ntgen + 1
                k = dtypes(dt)%ntgen
                dtypes(dt)%tgens(k)%name = nodes(d)%name
                allocate (dtypes(dt)%tgens(k)%names(0))
            end if
            do i = 1, nkids(d)
                ntmp = [dtypes(dt)%tgens(k)%names, name_t(nodes(kid(d, i))%name)]
                call move_alloc(ntmp, dtypes(dt)%tgens(k)%names)
            end do
            return
        end if
        do k = 1, dtypes(dt)%nbind
            if (dtypes(dt)%binds(k)%name == nodes(d)%name) then
                if (.not. dtypes(dt)%binds(k)%inherited) call error('binding "'//nodes(d)%name//'" is given twice')
                ! Overriding the parent's binding.
                if (iand(int(nodes(d)%ival), 2) /= 0) &
                    call error('binding "'//nodes(d)%name//'" of the parent type cannot become DEFERRED')
                call set_binding(dt, k, d)
                return
            end if
        end do
        do k = 1, dtypes(dt)%ncomp
            if (dtypes(dt)%comps(k)%name == nodes(d)%name) &
                call error('"'//nodes(d)%name//'" is both a component and a binding of '//dt_name(dt))
        end do
        dtypes(dt)%nbind = dtypes(dt)%nbind + 1
        k = dtypes(dt)%nbind
        call set_binding(dt, k, d)
    end subroutine add_binding

    module subroutine set_binding(dt, k, d)
        integer, value :: dt, k, d
        dtypes(dt)%binds(k)%name = nodes(d)%name
        dtypes(dt)%binds(k)%proc = nodes(d)%name
        if (nodes(d)%a /= 0) dtypes(dt)%binds(k)%proc = nodes(nodes(d)%a)%name
        dtypes(dt)%binds(k)%deferred = iand(int(nodes(d)%ival), 2) /= 0
        if (dtypes(dt)%binds(k)%deferred) then
            if (.not. dtypes(dt)%abstract) call error('a type with a DEFERRED binding must be ABSTRACT')
            dtypes(dt)%binds(k)%proc = nodes(nodes(d)%c)%name
        end if
        dtypes(dt)%binds(k)%pass_arg = ''
        if (nodes(d)%b /= 0) dtypes(dt)%binds(k)%pass_arg = nodes(nodes(d)%b)%name
        dtypes(dt)%binds(k)%nopass = iand(int(nodes(d)%ival), 1) /= 0
        dtypes(dt)%binds(k)%inherited = .false.
        dtypes(dt)%binds(k)%scope = cur_scope
    end subroutine set_binding

    !> Through how many parent components component name of type dt is
    !> reached (1 for its own, 0 if it has none of that name).
    module recursive integer function component_path_len(dt, name) result(n)
        integer, value :: dt
        character(*), intent(in) :: name
        integer :: k
        n = 0
        do k = 1, dtypes(dt)%ncomp
            if (dtypes(dt)%comps(k)%name == name) then
                n = 1
                return
            end if
        end do
        if (dtypes(dt)%parent == 0) return
        n = component_path_len(dtypes(dt)%parent, name)
        if (n > 0) n = n + 1
    end function component_path_len

    module integer function find_tgen(dt, name) result(k)
        integer, value :: dt
        character(*), intent(in) :: name
        do k = 1, dtypes(dt)%ntgen
            if (dtypes(dt)%tgens(k)%name == name) return
        end do
        k = 0
    end function find_tgen

    !> The procedure of binding b of type dt (0 if it has none).
    module integer function binding_proc(dt, b) result(pid)
        integer, value :: dt, b
        integer :: id
        pid = 0
        id = find_in_scope(dtypes(dt)%binds(b)%scope, dtypes(dt)%binds(b)%proc)
        if (id > 0) pid = syms(id)%proc
    end function binding_proc

    !> The binding of GENERIC binding g of type dt whose procedure takes
    !> arguments args (with the object at its PASS position), or ''.
    module recursive function choose_tbinding(dt, g, obj, args) result(bname)
        integer, value :: dt, g, obj
        integer, intent(in) :: args(:)
        character(:), allocatable :: bname
        integer :: i, b, pid, j, k, n
        integer, allocatable :: trial(:)
        bname = ''
        do i = 1, size(dtypes(dt)%tgens(g)%names)
            b = find_binding(dt, dtypes(dt)%tgens(g)%names(i)%s)
            if (b == 0) cycle
            pid = binding_proc(dt, b)
            if (pid == 0) cycle
            if (dtypes(dt)%binds(b)%nopass .or. obj == 0) then
                trial = args
            else
                j = 1
                if (len(dtypes(dt)%binds(b)%pass_arg) > 0) then
                    do k = 1, procs(pid)%ono
                        if (procs(pid)%oname(k)%s == dtypes(dt)%binds(b)%pass_arg) j = k
                    end do
                end if
                n = size(args)
                allocate (trial(n + 1))
                if (j > 1) trial(1:min(j - 1, n)) = args(1:min(j - 1, n))
                trial(min(j, n + 1)) = obj
                if (j <= n) trial(j + 1:n + 1) = args(j:n)
            end if
            if (specific_matches(pid, trial)) then
                bname = dtypes(dt)%binds(b)%name
                return
            end if
            deallocate (trial)
        end do
    end function choose_tbinding

    module integer function find_binding(dt, name) result(k)
        integer, value :: dt
        character(*), intent(in) :: name
        do k = 1, dtypes(dt)%nbind
            if (dtypes(dt)%binds(k)%name == name) return
        end do
        k = 0
    end function find_binding

    !> obj%b(args), with b a binding of obj's type, becomes a call of the bound
    !> procedure with obj as its PASS argument. The procedure is called through
    !> a hidden alias, since it may be PRIVATE to its module. n is rewritten in
    !> place (as an N_CALL, or for CALL obj%b an N_CALL_STMT); obj is the
    !> N_COMPONENT's parent designator.
    module recursive subroutine rewrite_binding_call(n, comp, stmt)
        integer, value :: n, comp
        logical, intent(in) :: stmt
        type(sref_t) :: parent
        logical :: found
        integer :: dt, b, id, pid, aid, sc, j, i, npos, kw, obj, k, dt0, g
        integer, allocatable :: args(:)
        character(:), allocatable :: alias, bn
        logical :: poly, goto_ok
        goto_ok = .false.
        call resolve(nodes(comp)%a, parent, found)
        dt = parent%dt
        dt0 = dt
        b = find_binding(dt, nodes(comp)%name)
        if (b == 0) then
            ! A GENERIC binding: the specific binding that fits the arguments.
            g = find_tgen(dt, nodes(comp)%name)
            allocate (args(nkids(comp)))
            do i = 1, nkids(comp)
                args(i) = kid(comp, i)
                ! (Its type is needed: a reference to a binding, such as
                ! obj%getl("a"), becomes a call first, and a component of a
                ! CLASS object an element of its heap.)
                call canon_tree(args(i))
                j = canon_leaf(args(i))
                args(i) = j
                nodes(comp)%kids(i) = j
            end do
            bn = choose_tbinding(dt, g, nodes(comp)%a, args)
            call locate(comp)
            if (len(bn) == 0) call error('no binding of generic "'//nodes(comp)%name//'" of '//dt_name(dt)// &
                                         ' matches these arguments')
            nodes(comp)%name = bn
            b = find_binding(dt, bn)
            deallocate (args)
        end if
        call locate(comp)
        id = find_in_scope(dtypes(dt)%binds(b)%scope, dtypes(dt)%binds(b)%proc)
        if (dtypes(dt)%binds(b)%scope == 0) id = find_in_scope(dtypes(dt)%scope, dtypes(dt)%binds(b)%proc)
        pid = 0
        if (id > 0) pid = syms(id)%proc

        if (pid == 0) call error('procedure "'//dtypes(dt)%binds(b)%proc//'", bound to "'//nodes(comp)%name// &
                                 '" of '//dt_name(dt)//', is not a procedure of the module that defines the type')
        ! Of an array of objects: an elemental reference, with an element as the
        ! PASS argument each time.
        if (struct_rank(parent) > 0 .and. .not. (procs(pid)%elemental .and. .not. dtypes(dt)%binds(b)%nopass)) &
            call error('type-bound procedures of arrays of objects are not supported yet, unless ELEMENTAL; '// &
                       'call it for each element')
        alias = '$'//procs(pid)%name//'#'//int_str(int(pid, kind=i8))
        if (find_in_scope(cur_scope, alias) == 0) then
            aid = add_symbol(alias, syms(id)%ty, 0, .false.)
            sc = syms(aid)%scope
            syms(aid) = syms(id)
            syms(aid)%name = alias
            syms(aid)%scope = sc
            syms(aid)%access = 0
        end if
        obj = nodes(comp)%a
        allocate (args(nkids(comp)))
        do i = 1, nkids(comp)
            args(i) = kid(comp, i)
        end do
        nodes(n)%name = alias
        nodes(n)%a = 0
        nodes(n)%nk = 0
        if (dtypes(dt)%binds(b)%nopass) then
            do i = 1, size(args)
                call add_kid(n, args(i))
            end do
            ! Of a CLASS object, the procedure of its dynamic type, though the
            ! object is not passed.
            poly = .false.
            if (nodes(obj)%kind == N_CALL) poly = nodes(obj)%ival == -3
            if (poly) then
                call new_dispatch(n, dt0, nodes(comp)%name, pid, 0)
                dispatches(ndispatch)%obj = obj
            else if (dtypes(dt0)%binds(b)%deferred) then
                call error('binding "'//nodes(comp)%name//'" of '//dt_name(dt0)//' is DEFERRED, so it needs an '// &
                           'object of a type that gives it')
            end if
            if (stmt .and. .not. procs(pid)%is_sub) &
                call error('"'//nodes(comp)%name//'" is a function binding; use it in an expression, not with CALL')
            return
        end if
        ! The PASS argument: the first dummy, or the one named.
        j = 1
        if (len(dtypes(dt)%binds(b)%pass_arg) > 0) then
            j = 0
            do i = 1, procs(pid)%ono
                if (procs(pid)%oname(i)%s == dtypes(dt)%binds(b)%pass_arg) j = i
            end do
            if (j == 0) call error('"'//procs(pid)%name//'" has no argument "'//dtypes(dt)%binds(b)%pass_arg// &
                                   '" to pass the object to')
        end if
        if (procs(pid)%ono < j) call error('procedure "'//procs(pid)%name//'", bound to "'//nodes(comp)%name// &
                                           '", needs an argument for the object, or NOPASS')
        poly = .false.
        ! (Not a dummy of a type without a heap, passed as its components, the
        ! first of which may be a handle.)
        if (procs(pid)%odt(j) == 0 .and. procs(pid)%dptr_dt(procs(pid)%ofirst(j)) > 0) then
            ! A CLASS dummy: the object's handle, for any extension.
            if (.not. extends_type(dt, procs(pid)%dptr_dt(procs(pid)%ofirst(j)))) &
                call error('the passed-object argument "'//procs(pid)%oname(j)%s//'" of "'//procs(pid)%name// &
                           '" must be of '//dt_name(procs(pid)%dptr_dt(procs(pid)%ofirst(j))))
            if (nodes(obj)%kind == N_CALL) poly = nodes(obj)%ival == -3
            goto_ok = .true.
        end if
        ! An inherited binding gets the parent part of the object.
        do while (.not. goto_ok .and. procs(pid)%odt(j) /= dt .and. dtypes(dt)%parent /= 0)
            k = new_node(N_COMPONENT, nodes(obj)%line, nodes(obj)%col)
            nodes(k)%name = dtypes(dt)%comps(1)%name
            nodes(k)%a = obj
            obj = k
            dt = dtypes(dt)%parent
        end do
        if (.not. goto_ok .and. (procs(pid)%odt(j) /= dt .or. procs(pid)%orank(j) /= 0)) &
            call error('the passed-object argument "'//procs(pid)%oname(j)%s//'" of "'//procs(pid)%name// &
                       '" must be a scalar of '//dt_name(dt))
        if (poly) call new_dispatch(n, dt0, nodes(comp)%name, pid, j)
        if (.not. poly .and. dtypes(dt0)%binds(b)%deferred) &
            call error('binding "'//nodes(comp)%name//'" of '//dt_name(dt0)//' is DEFERRED, so it needs an object of '// &
                       'a type that gives it')
        if (.not. procs(pid)%oclass(j)) &
            call error('the passed-object argument "'//procs(pid)%oname(j)%s//'" of "'//procs(pid)%name// &
                       '" must be declared CLASS('//dtypes(dt)%name//'), not TYPE('//dtypes(dt)%name//')')
        npos = 0
        do i = 1, size(args)
            if (nodes(args(i))%kind == N_KWARG) exit
            npos = npos + 1
        end do
        if (npos >= j - 1) then
            do i = 1, j - 1
                call add_kid(n, args(i))
            end do
            call add_kid(n, obj)
            do i = j, size(args)
                call add_kid(n, args(i))
            end do
        else
            do i = 1, size(args)
                call add_kid(n, args(i))
            end do
            kw = new_node(N_KWARG, nodes(comp)%line, nodes(comp)%col)
            nodes(kw)%name = procs(pid)%oname(j)%s
            nodes(kw)%a = obj
            call add_kid(n, kw)
        end if
        if (stmt .and. .not. procs(pid)%is_sub) &
            call error('"'//nodes(comp)%name//'" is a function binding; use it in an expression, not with CALL')
    end subroutine rewrite_binding_call

    !> The type-bound call n on a polymorphic object of declared type dt goes
    !> through a dispatch table (filled once every procedure is compiled).
    module subroutine new_dispatch(n, dt, binding, base, pass)
        integer, value :: n, dt, base, pass
        character(*), intent(in) :: binding
        type(dispatch_t), allocatable :: tmp(:)
        type(dtab_t), allocatable :: ttmp(:)
        if (.not. allocated(dispatches)) allocate (dispatches(16))
        if (ndispatch == size(dispatches)) then
            allocate (tmp(2*ndispatch))
            tmp(1:ndispatch) = dispatches(1:ndispatch)
            call move_alloc(tmp, dispatches)
        end if
        if (.not. allocated(prog%dtabs)) allocate (prog%dtabs(16))
        if (prog%ndtabs == size(prog%dtabs)) then
            allocate (ttmp(2*prog%ndtabs))
            ttmp(1:prog%ndtabs) = prog%dtabs(1:prog%ndtabs)
            call move_alloc(ttmp, prog%dtabs)
        end if
        prog%ndtabs = prog%ndtabs + 1
        ndispatch = ndispatch + 1
        dispatches(ndispatch)%table = prog%ndtabs
        dispatches(ndispatch)%dt = dt
        dispatches(ndispatch)%base = base
        dispatches(ndispatch)%pass = pass
        dispatches(ndispatch)%binding = binding
        nodes(n)%branches = ndispatch
    end subroutine new_dispatch

    !> Whether N_COMPONENT n names a binding (not a component) of its parent's type.
    !> The interfaces of procedure pointer components, found when first used
    !> (an interface may come after the type, and refer to it).
    module integer function new_ppc(name) result(k)
        character(*), intent(in) :: name
        type(name_t), allocatable :: ntmp(:)
        integer, allocatable :: itmp(:)
        if (len(name) == 0) call error('PROCEDURE() without an interface is not supported yet')
        if (.not. allocated(ppc_names)) allocate (ppc_names(0), ppc_scopes(0), ppc_pids(0))
        ntmp = [ppc_names, name_t(name)]
        call move_alloc(ntmp, ppc_names)
        itmp = [ppc_scopes, cur_scope]
        call move_alloc(itmp, ppc_scopes)
        itmp = [ppc_pids, 0]
        call move_alloc(itmp, ppc_pids)
        k = size(ppc_names)
    end function new_ppc

    !> The default of a procedure pointer component (entity e, interface k):
    !> 0 for => null(); for => f, f's number, or when f is not declared yet
    !> (a module procedure, declared after the type) a forward value -j,
    !> resolved by resolve_ppc_defaults.
    module integer(i8) function ppc_default(e, k) result(v)
        integer, value :: e, k
        integer :: x, id
        integer, allocatable :: itmp(:)
        type(name_t), allocatable :: ntmp(:)
        v = 0
        x = nodes(e)%a
        if (nodes(x)%kind == N_CALL .and. nodes(x)%name == 'null' .and. nkids(x) == 0) return
        if (nodes(x)%kind /= N_NAME) call error_at(x, 'the default of a procedure pointer component must be '// &
                                                   'a procedure or null()')
        id = lookup(nodes(x)%name)
        if (id > 0) then
            if (syms(id)%proc > 0) then
                if (.not. procs(syms(id)%proc)%abstract_iface) then
                    call add_ptarget(syms(id)%proc)
                    v = syms(id)%proc
                    return
                end if
            end if
        end if
        if (.not. allocated(pfwd_names)) allocate (pfwd_names(0), pfwd_sc(0), pfwd_node(0), pfwd_iface(0))
        ntmp = [pfwd_names, name_t(nodes(x)%name)]
        call move_alloc(ntmp, pfwd_names)
        itmp = [pfwd_sc, cur_scope]
        call move_alloc(itmp, pfwd_sc)
        itmp = [pfwd_node, x]
        call move_alloc(itmp, pfwd_node)
        itmp = [pfwd_iface, k]
        call move_alloc(itmp, pfwd_iface)
        npfwd = size(pfwd_names)
        v = -npfwd
    end function ppc_default

    !> After compiling: the procedures of forward defaults of procedure
    !> pointer components (see ppc_default), which must have the
    !> component's interface.
    module subroutine resolve_ppc_defaults()
        integer :: k, id, pid, saved
        allocate (prog%pfwd(max(npfwd, 1)))
        prog%pfwd = 0
        saved = cur_scope
        do k = 1, npfwd
            cur_scope = pfwd_sc(k)
            id = lookup(pfwd_names(k)%s)
            pid = 0
            if (id > 0) pid = syms(id)%proc
            if (pid > 0) then
                if (procs(pid)%abstract_iface) pid = 0
            end if
            if (pid == 0) call error_at(pfwd_node(k), '"'//pfwd_names(k)%s//'" is not a procedure')
            if (.not. same_interface(ppc_proc(pfwd_iface(k)), pid)) &
                call error_at(pfwd_node(k), 'the interface of "'//pfwd_names(k)%s//'" does not match that of '// &
                              'the procedure pointer component')
            call add_ptarget(pid)
            prog%pfwd(k) = pid
        end do
        cur_scope = saved
    end subroutine resolve_ppc_defaults

    module integer function ppc_proc(k) result(pid)
        integer, value :: k
        integer :: saved, id
        if (ppc_pids(k) == 0) then
            saved = cur_scope
            cur_scope = ppc_scopes(k)
            id = lookup(ppc_names(k)%s)
            cur_scope = saved
            if (id > 0) ppc_pids(k) = syms(id)%proc
            if (ppc_pids(k) == 0) call error('"'//ppc_names(k)%s//'" is not an interface or a procedure with '// &
                                             'an explicit interface')
        end if
        pid = ppc_pids(k)
    end function ppc_proc

    !> The leaf (of type dt) of procedure pointer component n, or 0.
    module recursive integer function ppc_leaf(n, dt) result(m)
        integer, value :: n
        integer, intent(out) :: dt
        type(sref_t) :: parent
        logical :: found
        integer :: k, pdt, off
        m = 0
        dt = 0
        if (nodes(n)%kind /= N_COMPONENT) return
        call resolve(nodes(n)%a, parent, found)
        if (.not. found .or. parent%dt == 0) return
        dt = parent%dt
        ! (A component of a parent type: by the parent component, whose
        ! leaves are those of the parent type from its first leaf on.)
        pdt = dt
        off = 0
        do
            do k = 1, dtypes(pdt)%ncomp
                if (dtypes(pdt)%comps(k)%name == nodes(n)%name) then
                    if (dtypes(pdt)%comps(k)%ty /= TY_I8 .or. dtypes(pdt)%comps(k)%dt /= 0) return
                    if (dtypes(dt)%leaves(off + dtypes(pdt)%comps(k)%leaf0)%pproc > 0) &
                        m = off + dtypes(pdt)%comps(k)%leaf0
                    return
                end if
            end do
            if (dtypes(pdt)%parent == 0) return
            found = .false.
            do k = 1, dtypes(pdt)%ncomp
                if (dtypes(pdt)%comps(k)%name == dtypes(dtypes(pdt)%parent)%name) then
                    off = off + dtypes(pdt)%comps(k)%leaf0 - 1
                    found = .true.
                    exit
                end if
            end do
            if (.not. found) return
            pdt = dtypes(pdt)%parent
        end do
    end function ppc_leaf

    !> A call obj%p(args) of procedure pointer component p (comp, a copy of
    !> the reference): n becomes a call of p's interface, with obj as the
    !> first argument unless p is NOPASS, made through p's value (c). False
    !> if p is not such a component.
    module recursive logical function ppc_call(n, comp) result(yes)
        integer, value :: n, comp
        integer :: m, dt, ipid, v, i, kind0, line, col
        integer, allocatable :: args(:)
        yes = .false.
        m = ppc_leaf(comp, dt)
        if (m == 0) return
        yes = .true.
        ipid = ppc_proc(dtypes(dt)%leaves(m)%pproc)
        kind0 = nodes(n)%kind
        line = nodes(n)%line
        col = nodes(n)%col
        allocate (args(nkids(comp)))
        do i = 1, nkids(comp)
            args(i) = kid(comp, i)
        end do
        ! The value: the component itself, without arguments.
        v = new_node(N_COMPONENT, line, col)
        nodes(v)%name = nodes(comp)%name
        nodes(v)%a = nodes(comp)%a
        if (kind0 == N_CALL_STMT) then
            nodes(n)%a = 0
        else
            nodes(n)%kind = N_CALL
            nodes(n)%a = 0
            nodes(n)%b = 0
            nodes(n)%ival = 0
        end if
        nodes(n)%name = proc_alias(ipid)
        nodes(n)%nk = 0
        if (.not. dtypes(dt)%leaves(m)%nopass) then
            ! The object is passed as the first argument, which must be of its type.
            call locate(n)
            if (procs(ipid)%ono == 0) call error('the interface of procedure pointer component "'//nodes(comp)%name// &
                                                 '" has no argument for the object; declare the component NOPASS')
            if (procs(ipid)%dptr_dt(procs(ipid)%ofirst(1)) == 0 .or. .not. procs(ipid)%oclass(1)) &
                call error('the first argument of the interface of procedure pointer component "'// &
                           nodes(comp)%name//'" must be CLASS('//dtypes(dt)%name//'), or the component NOPASS')
            call add_kid(n, nodes(comp)%a)
        end if
        do i = 1, size(args)
            call add_kid(n, args(i))
        end do
        nodes(n)%c = v
        nodes(n)%branches = -5
        if (procs(ipid)%is_sub .neqv. kind0 == N_CALL_STMT) then
            call locate(n)
            if (kind0 == N_CALL_STMT) call error('"'//nodes(comp)%name//'" points to a function; use it in an '// &
                                                 'expression, not with CALL')
            call error('"'//nodes(comp)%name//'" points to a subroutine; call it with CALL')
        end if
    end function ppc_call

    module recursive logical function is_binding_ref(n) result(yes)
        integer, value :: n
        type(sref_t) :: parent
        logical :: found
        integer :: k
        yes = .false.
        if (nodes(n)%kind /= N_COMPONENT) return
        if (nodes(n)%c /= 0) return
        call resolve(nodes(n)%a, parent, found)
        if (.not. found .or. parent%dt == 0) return
        do k = 1, dtypes(parent%dt)%ncomp
            if (dtypes(parent%dt)%comps(k)%name == nodes(n)%name) return
        end do
        yes = find_binding(parent%dt, nodes(n)%name) > 0 .or. find_tgen(parent%dt, nodes(n)%name) > 0
    end function is_binding_ref

    !> Add component cname to derived type dt, and its leaves: one for an
    !> intrinsic-type component (type ty, rank crank, bounds lo and ext,
    !> CHARACTER length clen, -1 for deferred, default value init_slot), or
    !> those of type cdt, prefixed with cname, for a derived-type one.
    module subroutine add_component(dt, cname, ty, cdt, crank, lo, ext, clen, init_slot, alloc, deferred, pointer, ptr_scalar)
        integer, value :: dt, ty, cdt, crank, clen, init_slot
        logical, intent(in) :: alloc, deferred, pointer, ptr_scalar
        character(*), intent(in) :: cname
        integer(i8), intent(in) :: lo(MAX_RANK), ext(MAX_RANK)
        type(comp_t), allocatable :: ctmp(:)
        type(leaf_t) :: lf
        integer :: c, m, r
        if (dtypes(dt)%ncomp == size(dtypes(dt)%comps)) then
            allocate (ctmp(2*dtypes(dt)%ncomp))
            ctmp(1:dtypes(dt)%ncomp) = dtypes(dt)%comps(1:dtypes(dt)%ncomp)
            call move_alloc(ctmp, dtypes(dt)%comps)
        end if
        if (crank > MAX_RANK) call error('component "'//cname//'" has too many dimensions')
        dtypes(dt)%ncomp = dtypes(dt)%ncomp + 1
        c = dtypes(dt)%ncomp
        dtypes(dt)%comps(c)%name = cname
        dtypes(dt)%comps(c)%ty = ty
        dtypes(dt)%comps(c)%dt = cdt
        dtypes(dt)%comps(c)%rank = crank
        dtypes(dt)%comps(c)%lo = lo
        dtypes(dt)%comps(c)%ext = ext
        dtypes(dt)%comps(c)%leaf0 = dtypes(dt)%nleaf + 1
        dtypes(dt)%comps(c)%private = comp_private
        dtypes(dt)%comps(c)%alloc = alloc .and. cdt /= 0
        if (cdt == 0) then
            lf%path = cname
            lf%ty = ty
            lf%clen = clen
            lf%rank = crank
            lf%lo = lo
            lf%ext = ext
            lf%init_slot = init_slot
            lf%alloc = alloc
            lf%deferred = deferred
            lf%pointer = pointer
            lf%ptr_scalar = ptr_scalar
            if (deferred) lf%clen = -1
            call push_leaf_def(dt, lf)
        else
            do m = 1, dtypes(cdt)%nleaf
                lf = dtypes(cdt)%leaves(m)
                if ((lf%pointer .or. lf%ragged) .and. crank > 0) &
                    call error('array component "'//cname//'" of '//dt_name(cdt)//', which has POINTER or '// &
                               'nested ALLOCATABLE components, is not supported yet')
                r = lf%rank
                if (lf%alloc .and. crank > 0) then
                    ! Each element of the array component has its own array.
                    lf%ragged = .true.
                    lf%box_rank = r
                    lf%alloc = alloc
                else if (alloc) then
                    ! An ALLOCATABLE array component: each leaf is an ALLOCATABLE array.
                    lf%alloc = .true.
                end if
                if (r + crank > MAX_RANK) call error('component "'//cname//'" has too many dimensions')
                lf%path = cname//'%'//dtypes(cdt)%leaves(m)%path
                lf%lo(r + 1:r + crank) = lo(1:crank)
                lf%ext(r + 1:r + crank) = ext(1:crank)
                lf%rank = r + crank
                call push_leaf_def(dt, lf)
            end do
        end if
        dtypes(dt)%comps(c)%nleaf = dtypes(dt)%nleaf - dtypes(dt)%comps(c)%leaf0 + 1
    end subroutine add_component

    module subroutine push_leaf_def(dt, lf)
        integer, value :: dt
        type(leaf_t), intent(in) :: lf
        type(leaf_t), allocatable :: ltmp(:)
        if (dtypes(dt)%nleaf == size(dtypes(dt)%leaves)) then
            allocate (ltmp(2*dtypes(dt)%nleaf))
            ltmp(1:dtypes(dt)%nleaf) = dtypes(dt)%leaves(1:dtypes(dt)%nleaf)
            call move_alloc(ltmp, dtypes(dt)%leaves)
        end if
        dtypes(dt)%nleaf = dtypes(dt)%nleaf + 1
        dtypes(dt)%leaves(dtypes(dt)%nleaf) = lf
    end subroutine push_leaf_def

    !> TYPE(t) declarations of variables.
    module recursive subroutine declare_dt(s)
        integer, value :: s
        integer :: dt, i, e, shape, attrs, id, pc, m, s1, s2
        logical :: is_param
        character(:), allocatable :: name
        call locate(s)
        call note_coshapes(s)
        if (nodes(s)%name == '*') then
            call declare_any(s)
            return
        end if
        if (iand(int(nodes(s)%ival), DECL_ALLOCATABLE) /= 0 .and. nodes(s)%b == 0 .and. nkids(s) > 1 .and. &
            .not. alloc_scalars(s)) then
            ! ALLOCATABLE scalars and arrays in one statement: each kind
            ! declared as by a statement of its own.
            s1 = new_node(N_DECL, nodes(s)%line, nodes(s)%col)
            s2 = new_node(N_DECL, nodes(s)%line, nodes(s)%col)
            nodes(s1) = nodes(s)
            nodes(s2) = nodes(s)
            nodes(s1)%nk = 0
            nodes(s2)%nk = 0
            do i = 1, nkids(s)
                if (nodes(kid(s, i))%b == 0) then
                    call add_kid(s1, kid(s, i))
                else
                    call add_kid(s2, kid(s, i))
                end if
            end do
            if (nkids(s1) > 0 .and. nkids(s2) > 0) then
                call declare_dt(s1)
                call declare_dt(s2)
                return
            end if
        end if
        call resolve_pdt_decl(s)
        dt = find_type(nodes(s)%name)
        do i = 1, nkids(s)
            e = kid(s, i)
            shape = nodes(e)%b
            if (shape == 0) shape = nodes(s)%b
            if (shape == 0 .or. is_dummy_or_result(nodes(e)%name)) cycle
            if (nodes(shape)%ival == 1) call error_at(e, 'only a dummy argument can be assumed-rank, (..)')
        end do
        if (allocated(dtypes(dt)%tpassumed) .and. pdt_runtime_list(s) == 0) then
            if (any(dtypes(dt)%tpassumed)) then
                do i = 1, nkids(s)
                    if (.not. is_dummy_or_result(nodes(kid(s, i))%name)) &
                        call error_at(kid(s, i), 'only a dummy argument can have assumed type parameters (*)')
                end do
            end if
        end if
        attrs = int(nodes(s)%ival)
        if (iand(attrs, DECL_PARAMETER) /= 0 .and. iand(attrs, DECL_POINTER + DECL_ALLOCATABLE + DECL_CLASS) /= 0) &
            call error('a PARAMETER cannot be ALLOCATABLE, a POINTER or CLASS')
        if (iand(attrs, DECL_POINTER) /= 0 .or. &
            (iand(attrs, DECL_CLASS) /= 0 .and. iand(attrs, DECL_ALLOCATABLE) /= 0) .or. &
            (iand(attrs, DECL_ALLOCATABLE) /= 0 .and. alloc_scalars(s))) then
            do i = 1, nkids(s)
                e = kid(s, i)
                call locate(e)
                if (is_dummy_or_result(nodes(e)%name)) cycle
                if (find_in_scope(cur_scope, nodes(e)%name) > 0) call error('"'//nodes(e)%name//'" is already declared')
                static_decl = cur_proc == 0 .or. iand(attrs, DECL_SAVE) /= 0 .or. nodes(e)%a /= 0
                if (iand(attrs, DECL_ALLOCATABLE) /= 0 .and. iand(attrs, DECL_CLASS) /= 0 .and. &
                    (nodes(e)%b /= 0 .or. nodes(s)%b /= 0)) then
                    call declare_class_array(e, s, dt, attrs)
                    call register_local(nodes(e)%name, dt, .true., attrs)
                    cycle
                end if
                if (iand(attrs, DECL_ALLOCATABLE) /= 0) then
                    ! A polymorphic allocatable: a handle that starts unallocated (0).
                    if (nodes(e)%b /= 0 .or. nodes(s)%b /= 0) &
                        call error('arrays of CLASS variables are not supported yet')
                    call set_a(e, new_node(N_CALL, nodes(e)%line, nodes(e)%col))
                    nodes(nodes(e)%a)%name = 'null'
                    nodes(e)%ival = 1
                    static_decl = .true.
                end if
                if (iand(attrs, DECL_POINTER) /= 0 .and. iand(attrs, DECL_CLASS) == 0 .and. &
                    (nodes(e)%b /= 0 .or. nodes(s)%b /= 0)) then
                    ! TYPE(t), POINTER :: p(:): a POINTER array for each leaf.
                    if (nodes(e)%b /= 0) then
                        call declare_ptr_struct_array(e, nodes(e)%name, dt, nodes(e)%b)
                    else
                        call declare_ptr_struct_array(e, nodes(e)%name, dt, nodes(s)%b)
                    end if
                    call set_access(nodes(e)%name, attrs)
                    cycle
                end if
                call declare_dtptr(e, nodes(e)%name, dt)
                id = lookup(nodes(e)%name)
                syms(id)%is_class = iand(attrs, DECL_CLASS) /= 0
                syms(id)%is_pointer = iand(attrs, DECL_POINTER) /= 0
                syms(id)%is_alloc = iand(attrs, DECL_ALLOCATABLE) /= 0
                if (iand(attrs, DECL_ALLOCATABLE) /= 0) &
                    call register_local(nodes(e)%name, dt, iand(attrs, DECL_CLASS) /= 0, attrs)
                if (cur_proc > 0 .and. iand(attrs, DECL_ALLOCATABLE) /= 0) then
                    ! Unallocated on each entry.
                    pc = emit(OP_MOVI, syms(id)%slot, new_slot(BANK_INT, '', .true., ival=0_i8), 0, 0, 0, &
                              at_line, at_col)
                end if
                call set_access(nodes(e)%name, attrs)
            end do
            return
        end if
        if (iand(attrs, DECL_CLASS) /= 0) then
            do i = 1, nkids(s)
                if (.not. is_dummy_or_result(nodes(kid(s, i))%name)) &
                    call error_at(kid(s, i), 'CLASS variable "'//nodes(kid(s, i))%name//'" must be a dummy '// &
                                  'argument, ALLOCATABLE or a POINTER')
            end do
        end if
        do i = 1, nkids(s)
            e = kid(s, i)
            call locate(e)
            name = nodes(e)%name
            if (is_dummy_or_result(name)) cycle
            if (iand(attrs, DECL_INTENT_IN + DECL_INTENT_OUT + DECL_INTENT_INOUT) /= 0) &
                call error('"'//name//'" is not a dummy argument, so it cannot have INTENT')
            if (find_in_scope(cur_scope, name) > 0) call error('"'//name//'" is already declared')
            is_param = iand(attrs, DECL_PARAMETER) /= 0
            if (is_param .and. nodes(e)%a == 0) call error('PARAMETER "'//name//'" needs a value')
            shape = nodes(e)%b
            if (shape == 0) shape = nodes(s)%b
            if (shape /= 0 .and. is_param) shape = implied_shape(shape)
            ! An initial value implies SAVE.
            static_decl = cur_proc == 0 .or. iand(attrs, DECL_SAVE) /= 0 .or. nodes(e)%a /= 0
            if (in_pure() .and. .not. is_param .and. (iand(attrs, DECL_SAVE) /= 0 .or. nodes(e)%a /= 0)) &
                call error('local variable "'//name//'" of '//unit_name()//' cannot have SAVE or an initial value')
            if (heap_target()) cycle
            call declare_dt_var(name, dt, shape, iand(attrs, DECL_ALLOCATABLE) /= 0)
            if (pdt_runtime_list(s) /= 0) then
                ! Type parameters known only at run time: set on entry.
                if (static_decl .or. iand(attrs, DECL_ALLOCATABLE + DECL_POINTER) /= 0) &
                    call error_at(e, 'a variable whose type parameters are known only at run time cannot be '// &
                                  'SAVE, initialized, ALLOCATABLE or a POINTER')
                call pdt_runtime_init(name, dt, pdt_runtime_list(s), shape)
            end if
            if (nodes(e)%a /= 0) then
                if (iand(attrs, DECL_ALLOCATABLE) /= 0) call error('an ALLOCATABLE variable cannot have an initial value')
                if (shape /= 0 .or. constant_part(nodes(e)%a)) then
                    ! (A component of a named constant, lst%keep: also run.)
                    call initial_by_run(name, dt, nodes(e)%a)
                else if (run_needed(dt)) then
                    ! (A constructor checked, then run: see initial_by_run.)
                    call check_constructor(name, dt, nodes(e)%a)
                    call initial_by_run(name, dt, nodes(e)%a)
                else
                    call initial_struct(name, dt, nodes(e)%a)
                end if
            end if
            if (is_param) then
                ! The object and each of its components are constants.
                syms(lookup(name))%is_param = .true.
                do m = 1, dtypes(dt)%nleaf
                    syms(lookup(name//'%'//dtypes(dt)%leaves(m)%path))%is_param = .true.
                end do
            end if
            call set_access(name, attrs)
            call set_protected(name, attrs)
            call register_local(name, dt, .false., attrs)
        end do
    contains
        !> An implied-shape named constant, (*) or (*, *): its shape, each *
        !> replaced by the extent of its value along that dimension (a new
        !> shape node, entity e's own).
        integer function implied_shape(sh) result(ns)
            integer, value :: sh
            integer :: dm, spec, q, nimp
            integer(i8) :: n, lo
            ns = sh
            nimp = 0
            do dm = 1, nkids(sh)
                spec = kid(sh, dm)
                if (nodes(spec)%kind == N_RANGE) then
                    if (nodes(spec)%ival == 1) nimp = nimp + 1
                end if
            end do
            if (nimp == 0) return
            call std_require(2008, 'an implied-shape array', at_line, at_col)
            if (nimp /= nkids(sh)) call error_at(e, 'every bound of implied-shape array "'//name//'" must be "*"')
            if (rank_of(nodes(e)%a) /= nkids(sh)) &
                call error_at(e, 'the value of implied-shape array "'//name//'" must have rank '// &
                              int_str(int(nkids(sh), kind=i8)))
            ns = new_node(N_SHAPE, nodes(sh)%line, nodes(sh)%col)
            q = nodes(e)%a
            if (nkids(sh) > 1) call error_at(e, 'implied-shape arrays of derived type of rank above 1 are not '// &
                                             'supported yet')
            n = n_elems(q)
            spec = kid(sh, 1)
            if (nodes(spec)%a /= 0) then
                ! (lo:*: lo to lo + n - 1.)
                lo = const_int(nodes(spec)%a)
                q = new_node(N_RANGE, nodes(spec)%line, nodes(spec)%col)
                call set_a(q, int_node(int(lo)))
                call set_b(q, int_node(int(lo + n - 1)))
                call add_kid(ns, q)
            else
                call add_kid(ns, int_node(int(n)))
            end if
            call set_b(e, ns)
        end function implied_shape

        !> The number of elements of constant x: an array constructor (its
        !> items, an implied DO's times its trip count), or another array
        !> whose SIZE is a constant.
        recursive function n_elems(x) result(n)
            integer, value :: x
            integer(i8) :: n, lo, hi, st
            integer :: j, q
            if (nodes(x)%kind == N_ARRAY_CONS .or. nodes(x)%kind == N_IMPLIED_DO) then
                n = 0
                do j = 1, nkids(x)
                    n = n + n_elems(kid(x, j))
                end do
                if (nodes(x)%kind == N_IMPLIED_DO) then
                    lo = const_int(nodes(x)%b)
                    hi = const_int(nodes(x)%c)
                    st = 1
                    if (nodes(x)%d /= 0) st = const_int(nodes(x)%d)
                    if (st == 0) call error_at(x, 'the step of an implied DO cannot be 0')
                    n = n*max(0_i8, (hi - lo + st)/st)
                end if
            else if (rank_of(x) == 0) then
                n = 1
            else
                q = new_node(N_CALL, nodes(x)%line, nodes(x)%col)
                nodes(q)%name = 'size'
                call add_kid(q, x)
                n = const_int(q)
            end if
        end function n_elems

        !> A node of integer constant v.
        integer function int_node(v) result(k)
            integer, value :: v
            integer :: m
            k = new_node(N_INT, nodes(e)%line, nodes(e)%col)
            nodes(k)%name = int_str(int(abs(v), kind=i8))
            nodes(k)%ival = abs(v)
            if (v < 0) then
                m = new_node(N_UNARY, nodes(e)%line, nodes(e)%col)
                nodes(m)%op = OP_NEG
                nodes(m)%a = k
                k = m
            end if
        end function int_node

        !> A TARGET scalar of the module or the main program that is the
        !> target of some => in the program, or given to a procedure: held as
        !> an object of t's heap, as an ALLOCATABLE scalar is (a handle,
        !> name$h), always allocated, so that pointers, CLASS(*) ones too, can
        !> designate it. A module's is allocated at the start of the main
        !> program. So is such a scalar without TARGET when TARGET dummies of
        !> t are handles (target_handles), and a procedure's local when t has
        !> array or deferred-length components or such dummies (its object
        !> new on each entry, finalized and freed on return).
        logical function heap_target() result(yes)
            integer :: id
            type(name_t), allocatable :: tmp(:)
            yes = .false.
            if (.not. allocated(ptr_target_names)) return
            if (shape /= 0 .or. nodes(e)%a /= 0) return
            if (cur_scope /= unit_scope) return
            ! (A local of a procedure, not SAVE nor of a RECURSIVE one: TARGET
            ! of a type with array or deferred-length components, which a
            ! view cannot hold, or of a type some TARGET dummies of which are
            ! handles; a new object on each entry, freed on return.)
            if (cur_proc /= 0) then
                if (iand(attrs, DECL_SAVE) /= 0 .or. procs(cur_proc)%recursive) return
                if (.not. (dtypes(dt)%target_handles .or. (iand(attrs, DECL_TARGET) /= 0 .and. array_leaves()))) return
            end if
            if (dtypes(dt)%heap == 0 .or. dtypes(dt)%abstract) return
            ! (Or not TARGET, of a type some TARGET dummies of which are
            ! handles: given to one, a pointer to the dummy points to it, as
            ! compilers that pass by reference make it, though the standard
            ! leaves such a pointer undefined after the call.)
            if (iand(attrs, DECL_TARGET) == 0 .and. .not. dtypes(dt)%target_handles) return
            if (pdt_runtime_list(s) /= 0) return
            if (index(ptr_target_names, '|'//name//'|') == 0) return
            yes = .true.
            call declare_dtptr(e, name, dt)
            id = lookup(name)
            syms(id)%is_pointer = .false.
            syms(id)%is_target = .true.
            if (decl_in_module) then
                if (.not. allocated(htarget_names)) allocate (htarget_names(8), htarget_sc(8), htarget_dt(8))
                if (nhtarget == size(htarget_names)) then
                    allocate (tmp(2*nhtarget))
                    tmp(1:nhtarget) = htarget_names(1:nhtarget)
                    call move_alloc(tmp, htarget_names)
                    htarget_sc = [htarget_sc, htarget_sc]
                    htarget_dt = [htarget_dt, htarget_dt]
                end if
                nhtarget = nhtarget + 1
                htarget_names(nhtarget)%s = name
                htarget_sc(nhtarget) = cur_scope
                htarget_dt(nhtarget) = dt
            else
                call heap_new(name_node_of(lookup(name//'$h')), dt)
            end if
            if (cur_proc /= 0) then
                call register_local(name, dt, .false., attrs)
                if (.not. allocated(heap_locals)) allocate (heap_locals(8), heap_locals_dt(8))
                if (nheap_locals == size(heap_locals)) then
                    allocate (tmp(2*nheap_locals))
                    tmp(1:nheap_locals) = heap_locals(1:nheap_locals)
                    call move_alloc(tmp, heap_locals)
                    heap_locals_dt = [heap_locals_dt, heap_locals_dt]
                end if
                nheap_locals = nheap_locals + 1
                heap_locals(nheap_locals)%s = name
                heap_locals_dt(nheap_locals) = dt
            end if
            call set_access(name, attrs)
            call set_protected(name, attrs)
        end function heap_target

        !> Whether type dt has array or deferred-length components.
        logical function array_leaves() result(yes)
            integer :: m
            yes = .false.
            do m = 1, dtypes(dt)%nleaf
                if (dtypes(dt)%leaves(m)%rank /= 0 .or. dtypes(dt)%leaves(m)%deferred) yes = .true.
            end do
        end function array_leaves

        !> The initial value of structure prefix (an array of them, or a
        !> scalar of an extended type or with array components): the
        !> assignment of ex (a structure constructor, for an array one for
        !> every element or an array constructor of them), run now, its
        !> leaves' values becoming their static data. ALLOCATABLE and
        !> POINTER components (given NULL()) start unallocated, disassociated.
        subroutine initial_by_run(prefix, t, ex)
            character(*), intent(in) :: prefix
            integer, value :: t, ex
            integer :: saved, saved_loop, asg, tn, pc, m, a, sl
            integer(i8) :: n
            logical :: saved_mode
            saved = prog%nc
            saved_mode = const_mode
            saved_loop = cur_loop
            cur_loop = 0
            ! (Not const_mode, which would refuse the variable assigned.)
            const_mode = .false.
            ! (So that the run allocates the leaves' static arrays.)
            do m = 1, dtypes(t)%nleaf
                if (skip_leaf(t, m)) cycle
                a = syms(lookup(prefix//'%'//dtypes(t)%leaves(m)%path))%arr
                if (a > 0) prog%arrays(a)%has_init = .true.
            end do
            tn = new_node(N_NAME, nodes(ex)%line, nodes(ex)%col)
            nodes(tn)%name = prefix
            asg = new_node(N_ASSIGN, nodes(ex)%line, nodes(ex)%col)
            nodes(asg)%a = tn
            nodes(asg)%b = ex
            call locate(ex)
            call gen_assign(asg)
            pc = emit(OP_HALT, 0, 0, 0, 0, 0, at_line, at_col)
            call vm_run(saved + 1, .true.)
            do m = 1, dtypes(t)%nleaf
                if (skip_leaf(t, m)) cycle
                a = syms(lookup(prefix//'%'//dtypes(t)%leaves(m)%path))%arr
                if (a <= 0) then
                    ! (A scalar leaf: its slot.)
                    sl = syms(lookup(prefix//'%'//dtypes(t)%leaves(m)%path))%slot
                    if (sl <= 0) cycle
                    select case (bank_of(dtypes(t)%leaves(m)%ty))
                    case (BANK_INT); prog%iinit(sl) = ib(sl); prog%idef(sl) = .true.
                    case (BANK_REAL); prog%rinit(sl) = rb(sl); prog%rdef(sl) = .true.
                    case (BANK_COMPLEX); prog%zinit(sl) = zb(sl); prog%zdef(sl) = .true.
                    case (BANK_CHAR); prog%cinit(sl)%s = cb(sl)%s; prog%cdef(sl) = .true.
                    case default; prog%linit(sl) = lb(sl); prog%ldef(sl) = .true.
                    end select
                    cycle
                end if
                if (.not. arrs(a)%alloc) cycle
                n = arrs(a)%n
                prog%arrays(a)%has_init = .true.
                select case (prog%arrays(a)%bank)
                case (BANK_INT); prog%arrays(a)%iv = arrs(a)%iv(1:n)
                case (BANK_REAL); prog%arrays(a)%rv = arrs(a)%rv(1:n)
                case (BANK_COMPLEX); prog%arrays(a)%zv = arrs(a)%zv(1:n)
                case (BANK_CHAR); prog%arrays(a)%sv = arrs(a)%sv(1:n)
                case default; prog%arrays(a)%lv = arrs(a)%lv(1:n)
                end select
            end do
            call truncate_code(saved)
            const_mode = saved_mode
            cur_loop = saved_loop
        end subroutine initial_by_run

        !> (ALLOCATABLE, POINTER and deferred-length leaves of type t: as
        !> declared.)
        logical function skip_leaf(t, q)
            integer, value :: t, q
            skip_leaf = dtypes(t)%leaves(q)%alloc .or. dtypes(t)%leaves(q)%pointer .or. &
                        dtypes(t)%leaves(q)%deferred
        end function skip_leaf

        !> Whether an initial value of a scalar of type t is run (see
        !> initial_by_run) rather than evaluated component by component: t is
        !> an extended type or has array components, or a component of such a
        !> type.
        recursive logical function run_needed(t) result(yes)
            integer, value :: t
            integer :: c
            yes = dtypes(t)%parent /= 0
            do c = 1, dtypes(t)%ncomp
                if (yes) return
                ! (Array components, not ALLOCATABLE or POINTER ones.)
                if (dtypes(t)%comps(c)%rank > 0 .and. .not. (dtypes(t)%leaves(dtypes(t)%comps(c)%leaf0)%alloc .or. &
                    dtypes(t)%leaves(dtypes(t)%comps(c)%leaf0)%pointer)) yes = .true.
                if (dtypes(t)%comps(c)%dt /= 0 .and. dtypes(t)%comps(c)%dt /= t) yes = run_needed(dtypes(t)%comps(c)%dt)
            end do
        end function run_needed

        !> Whether x is a component (of a component ...) of a named
        !> constant, such as lst%keep: a constant expression.
        logical function constant_part(x) result(yes)
            integer, value :: x
            integer :: b, sid
            yes = .false.
            if (nodes(x)%kind /= N_COMPONENT) return
            b = x
            do while (nodes(b)%kind == N_COMPONENT)
                if (nkids(b) > 0) return
                b = nodes(b)%a
            end do
            if (nodes(b)%kind /= N_NAME) return
            sid = lookup(nodes(b)%name)
            if (sid == 0) return
            yes = syms(sid)%is_param .and. syms(sid)%ty == TY_DT
        end function constant_part

        !> Whether x is a reference to NULL().
        logical function is_null_ref(x)
            integer, value :: x
            is_null_ref = .false.
            if (x <= 0) return
            is_null_ref = nodes(x)%kind == N_CALL .and. nodes(x)%name == 'null'
        end function is_null_ref

        !> Initial value ex of prefix, of type t: a structure constructor of
        !> t or a named constant of it.
        subroutine check_constructor(prefix, t, ex)
            character(*), intent(in) :: prefix
            integer, value :: t, ex
            integer :: sid
            logical :: ok
            call locate(ex)
            sid = 0
            if (nodes(ex)%kind == N_CALL .or. nodes(ex)%kind == N_NAME) sid = lookup(nodes(ex)%name)
            ok = sid > 0
            if (ok) ok = (syms(sid)%is_type .or. syms(sid)%is_param) .and. syms(sid)%dt == t
            if (.not. ok) &
                call error('the initial value of "'//prefix//'" must be a structure constructor, such as '// &
                           dtypes(t)%name//'(...)')
        end subroutine check_constructor

        !> The initial value of variable prefix of type t: structure
        !> constructor ex, whose components are constant expressions (or
        !> constructors of nested types), evaluated now into the static storage
        !> of the variable's components. Omitted ones keep their default values.
        recursive subroutine initial_struct(prefix, t, ex)
            character(*), intent(in) :: prefix
            integer, value :: t, ex
            integer :: c, k, slot, lf, sid, ty
            integer, allocatable :: actual(:)
            logical :: ok
            character(len=63), allocatable :: cn(:)
            call locate(ex)
            if (nodes(ex)%kind == N_NAME) then
                ! A named constant of the type: its values.
                sid = lookup(nodes(ex)%name)
                ok = sid > 0
                if (ok) ok = syms(sid)%is_param .and. syms(sid)%ty == TY_DT .and. syms(sid)%dt == t
                if (.not. ok) call error('the initial value of "'//prefix//'" must be a constant of '// &
                                         dt_name(t)//', such as '//dtypes(t)%name//'(...)')
                do k = 1, dtypes(t)%nleaf
                    lf = lookup(prefix//'%'//dtypes(t)%leaves(k)%path)
                    slot = lookup(nodes(ex)%name//'%'//dtypes(t)%leaves(k)%path)
                    if (syms(lf)%slot == 0 .or. syms(slot)%slot == 0) &
                        call error('the initial value of "'//prefix//'" cannot be copied from "'// &
                                   nodes(ex)%name//'" yet')
                    call copy_initial(syms(lf)%slot, syms(slot)%slot, dtypes(t)%leaves(k)%ty)
                end do
                return
            end if
            sid = 0
            if (nodes(ex)%kind == N_CALL) sid = lookup(nodes(ex)%name)
            ok = sid > 0
            if (ok) ok = syms(sid)%is_type .and. syms(sid)%dt == t
            if (.not. ok) &
                call error('the initial value of "'//prefix//'" must be a structure constructor, such as '// &
                           dtypes(t)%name//'(...)')
            if (dtypes(t)%parent /= 0) &
                call error('initial values of extended types, such as '//dtypes(t)%name//', are not supported yet')
            allocate (actual(dtypes(t)%ncomp), cn(dtypes(t)%ncomp))
            do c = 1, dtypes(t)%ncomp
                cn(c) = dtypes(t)%comps(c)%name
            end do
            call match_args(ex, cn, actual, constructor=.true.)
            call check_ctor_access(t, actual, 1, ex)
            do c = 1, dtypes(t)%ncomp
                if (actual(c) == 0) then
                    do k = dtypes(t)%comps(c)%leaf0, dtypes(t)%comps(c)%leaf0 + dtypes(t)%comps(c)%nleaf - 1
                        if (dtypes(t)%leaves(k)%alloc .or. dtypes(t)%leaves(k)%deferred .or. &
                            dtypes(t)%leaves(k)%pointer) cycle
                        if (.not. has_default(dtypes(t)%leaves(k))) &
                            call error_at(ex, 'component "'//dtypes(t)%comps(c)%name//'" of '//dt_name(t)// &
                                          ' has no default value, so the constructor must give it')
                    end do
                    cycle
                end if
                if (dtypes(t)%comps(c)%dt /= 0) then
                    call initial_struct(prefix//'%'//dtypes(t)%comps(c)%name, dtypes(t)%comps(c)%dt, actual(c))
                    cycle
                end if
                lf = dtypes(t)%comps(c)%leaf0
                if (dtypes(t)%leaves(lf)%alloc .or. dtypes(t)%leaves(lf)%pointer .or. &
                    dtypes(t)%comps(c)%ptr_dt /= 0) then
                    ! (Unallocated, disassociated: as declared.)
                    if (is_null_ref(actual(c))) cycle
                    call error_at(actual(c), 'the initial value of ALLOCATABLE or POINTER component "'// &
                                  dtypes(t)%comps(c)%name//'" must be NULL()')
                end if
                if (dtypes(t)%leaves(lf)%deferred .or. dtypes(t)%comps(c)%rank > 0) &
                    call error_at(actual(c), 'an initial value for component "'//dtypes(t)%comps(c)%name// &
                                  '" (an array component) is not supported yet')
                ty = dtypes(t)%leaves(lf)%ty
                slot = const_value(actual(c), ty, dtypes(t)%comps(c)%name)
                if (ty == TY_STR) prog%cinit(slot)%s = fit_text(prog%cinit(slot)%s, dtypes(t)%leaves(lf)%clen)
                sid = lookup(prefix//'%'//dtypes(t)%leaves(lf)%path)
                call copy_initial(syms(sid)%slot, slot, ty)
            end do
        end subroutine initial_struct
    end subroutine declare_dt

    !> A variable of type dt: its symbol and one hidden variable per leaf.
    module recursive subroutine declare_dt_var(name, dt, shape, is_alloc)
        character(*), intent(in) :: name
        integer, value :: dt, shape
        logical, intent(in) :: is_alloc
        integer :: r, ndef, id, m, d, sp, shp2, rng, al, ref
        integer(i8) :: lo(MAX_RANK), ext(MAX_RANK)
        logical :: automatic
        r = 0
        lo = 1
        ext = 0
        ndef = 0
        if (shape /= 0 .and. .not. is_alloc .and. .not. static_decl) then
            ! An automatic array (bounds given by expressions that are not
            ! constant, such as size(x) of a dummy x): ALLOCATABLE, allocated
            ! here, on entry.
            automatic = .false.
            do d = 1, nkids(shape)
                sp = kid(shape, d)
                if (nodes(sp)%kind == N_RANGE) then
                    if (nodes(sp)%a /= 0) automatic = automatic .or. .not. is_const_scalar(nodes(sp)%a)
                    if (nodes(sp)%b /= 0) automatic = automatic .or. .not. is_const_scalar(nodes(sp)%b)
                else
                    automatic = automatic .or. .not. is_const_scalar(sp)
                end if
            end do
            if (automatic) then
                shp2 = new_node(N_SHAPE, nodes(shape)%line, nodes(shape)%col)
                do d = 1, nkids(shape)
                    rng = new_node(N_RANGE, nodes(shape)%line, nodes(shape)%col)
                    call add_kid(shp2, rng)
                end do
                call declare_dt_var(name, dt, shp2, .true.)
                al = new_node(N_ALLOCATE, nodes(shape)%line, nodes(shape)%col)
                ref = new_node(N_CALL, nodes(shape)%line, nodes(shape)%col)
                nodes(ref)%name = name
                do d = 1, nkids(shape)
                    sp = canon_expr(kid(shape, d))
                    call add_kid(ref, sp)
                end do
                call add_kid(al, ref)
                call gen_allocate(al)
                return
            end if
        end if
        if (shape /= 0) then
            r = nkids(shape)
            call constant_shape(shape, name, lo, ext, ndef)
            if (is_alloc .and. ndef /= r) call error('ALLOCATABLE array "'//name//'" must have a deferred shape, such as (:)')
            if (.not. is_alloc .and. ndef > 0) call error('array "'//name//'" with a deferred shape (:) must be ALLOCATABLE')
        else if (is_alloc) then
            call error('ALLOCATABLE scalars are not supported yet; "'//name//'" needs a shape such as (:)')
        end if
        id = add_symbol(name, TY_DT, 0, .false.)
        syms(id)%dt = dt
        syms(id)%rank = r
        syms(id)%is_alloc = is_alloc
        do m = 1, dtypes(dt)%nleaf
            call make_leaf(name//'%'//dtypes(dt)%leaves(m)%path, dtypes(dt)%leaves(m), r, lo, ext, is_alloc)
        end do
        call add_subobjects(name, dt)
    end subroutine declare_dt_var

    !> The symbols of the ALLOCATABLE array components of derived type of an
    !> object prefix of type dt (also inside its components of derived type),
    !> so that prefix%c can be allocated and used as an array of structures.
    module recursive subroutine add_subobjects(prefix, dt)
        character(*), intent(in) :: prefix
        integer, value :: dt
        integer :: c, id
        do c = 1, dtypes(dt)%ncomp
            if (dtypes(dt)%comps(c)%dt == 0) cycle
            if (dtypes(dt)%comps(c)%alloc) then
                id = add_symbol(prefix//'%'//dtypes(dt)%comps(c)%name, TY_DT, 0, .false.)
                syms(id)%dt = dtypes(dt)%comps(c)%dt
                syms(id)%rank = dtypes(dt)%comps(c)%rank
                syms(id)%is_alloc = .true.
            else if (dtypes(dt)%comps(c)%rank == 0) then
                call add_subobjects(prefix//'%'//dtypes(dt)%comps(c)%name, dtypes(dt)%comps(c)%dt)
            end if
        end do
    end subroutine add_subobjects

    !> The hidden variable for leaf lf of a variable of rank r with bounds
    !> olo, oext. Default values are set at startup (or on entry, in a procedure).
    module subroutine make_leaf(full, lf, r, olo, oext, is_alloc)
        character(*), intent(in) :: full
        type(leaf_t), intent(in) :: lf
        integer, value :: r
        integer(i8), intent(in) :: olo(MAX_RANK), oext(MAX_RANK)
        logical, intent(in) :: is_alloc
        integer :: total, slot, arr, id, pc, nr
        integer(i8) :: lo(MAX_RANK), ext(MAX_RANK), n
        total = lf%rank + r
        if (total > MAX_RANK) call error('"'//full//'" would have more than 15 dimensions')
        if (lf%ragged) then
            ! Box numbers, of the shape of the array component (with its own
            ! ALLOCATABLE-ness) and of the structures.
            if (r > 0) call error('arrays of '//'structures whose components have ALLOCATABLE components of '// &
                                  'their own are not supported yet ("'//full//'")')
            nr = lf%rank - lf%box_rank
            lo(1:nr) = lf%lo(lf%box_rank + 1:lf%rank)
            ext(1:nr) = lf%ext(lf%box_rank + 1:lf%rank)
            arr = new_array(full, nr)
            call set_array_type(arr, TY_I8)
            if (lf%alloc .or. is_alloc) then
                prog%arrays(arr)%is_allocatable = .true.
                if (.not. static_decl) pc = emit(OP_AFREE, 0, arr, 0, 0, 0, at_line, at_col)
            else if (static_decl) then
                prog%arrays(arr)%is_static = .true.
                prog%arrays(arr)%lo(1:nr) = lo(1:nr)
                prog%arrays(arr)%ext(1:nr) = ext(1:nr)
                prog%arrays(arr)%has_init = .true.
                prog%arrays(arr)%iv = spread(0_i8, dim=1, ncopies=int(product(ext(1:nr))))
            else
                call allocate_constant(arr, lo, ext, nr)
                pc = emit(OP_AFILL, 0, arr, new_slot(BANK_INT, '', .true., ival=0_i8), 0, 0, at_line, at_col)
            end if
            id = add_symbol(full, TY_I8, 0, .false.)
            syms(id)%rank = nr
            syms(id)%arr = arr
            syms(id)%is_alloc = lf%alloc .or. is_alloc
            syms(id)%ragged = .true.
            syms(id)%box_rank = lf%box_rank
            syms(id)%box_ty = lf%ty
            syms(id)%box_clen = lf%clen
            syms(id)%box_scalar = lf%alloc_scalar
            syms(id)%box_own = lf%deferred .and. lf%ty == TY_STR
            syms(id)%box_any = lf%is_any
            if (lf%owned_arr) then
                syms(id)%box_ptr_dt = lf%ptr_dt
                if (syms(id)%arr > 0) prog%arrays(syms(id)%arr)%own_root = dtypes(lf%ptr_dt)%root
            end if
            return
        end if
        if (lf%alloc .and. r > 0) then
            ! An ALLOCATABLE array of each element: box numbers, 0 (none) at first.
            ! (Of handles too: of the type's own type, or of a CLASS or
            ! POINTER component of an array component's type.)
            arr = new_array(full, r)
            call set_array_type(arr, TY_I8)
            if (is_alloc) then
                prog%arrays(arr)%is_allocatable = .true.
                if (.not. static_decl) pc = emit(OP_AFREE, 0, arr, 0, 0, 0, at_line, at_col)
            else if (static_decl) then
                prog%arrays(arr)%is_static = .true.
                prog%arrays(arr)%lo(1:r) = olo(1:r)
                prog%arrays(arr)%ext(1:r) = oext(1:r)
                prog%arrays(arr)%has_init = .true.
                prog%arrays(arr)%iv = spread(0_i8, dim=1, ncopies=int(product(oext(1:r))))
            else
                call allocate_constant(arr, olo, oext, r)
                pc = emit(OP_AFILL, 0, arr, new_slot(BANK_INT, '', .true., ival=0_i8), 0, 0, at_line, at_col)
            end if
            id = add_symbol(full, TY_I8, 0, .false.)
            syms(id)%rank = r
            syms(id)%arr = arr
            syms(id)%is_alloc = is_alloc
            syms(id)%ragged = .true.
            syms(id)%box_rank = lf%rank
            syms(id)%box_ty = lf%ty
            syms(id)%box_clen = lf%clen
            syms(id)%box_scalar = lf%alloc_scalar
            syms(id)%box_own = lf%deferred .and. lf%ty == TY_STR
            syms(id)%box_any = lf%is_any
            if (lf%owned_arr) then
                syms(id)%box_ptr_dt = lf%ptr_dt
                if (syms(id)%arr > 0) prog%arrays(syms(id)%arr)%own_root = dtypes(lf%ptr_dt)%root
            else if (lf%ptr_dt > 0 .and. .not. lf%is_any) then
                ! (Handles of a CLASS or POINTER component of the array
                ! component's elements; those of ALLOCATABLE ones, objects it
                ! owns, are copied and freed with it.)
                syms(id)%box_hdt = lf%ptr_dt
                syms(id)%box_class = lf%is_class
                if (lf%owned .and. syms(id)%arr > 0) prog%arrays(syms(id)%arr)%own_root = dtypes(lf%ptr_dt)%root
            end if
            return
        end if
        if (lf%alloc .and. r > 0) &
            call error('arrays of a derived type with ALLOCATABLE array components are not supported yet')
        if (lf%pointer .and. r > 0) &
            call error('arrays of a derived type with POINTER components are not supported yet')
        if (lf%pointer) then
            arr = new_array(full, lf%rank)
            call set_array_type(arr, lf%ty)
            if (lf%ty == TY_STR) prog%arrays(arr)%clen = lf%clen
            prog%arrays(arr)%is_pointer = .true.
            if (.not. static_decl) pc = emit(OP_PNULLIFY, 0, arr, 0, 0, 0, at_line, at_col)
            ! (A component initialized with a target: associated with it with
            ! the unit's initialized pointers, see flush_ptr_inits.)
            if (lf%pinit_arr /= 0) then
                if (.not. allocated(pcomp_dst)) allocate (pcomp_dst(0), pcomp_src(0), pcomp_unit(0), pcomp_mod(0), &
                                                          pcomp_done(0))
                pcomp_dst = [pcomp_dst, arr]
                pcomp_src = [pcomp_src, lf%pinit_arr]
                pcomp_unit = [pcomp_unit, unit_scope]
                pcomp_mod = [pcomp_mod, in_module .and. cur_proc == 0]
                pcomp_done = [pcomp_done, .false.]
            end if
            id = add_symbol(full, lf%ty, 0, .false.)
            syms(id)%rank = lf%rank
            syms(id)%arr = arr
            syms(id)%is_pointer = .true.
            syms(id)%ptr_scalar = lf%ptr_scalar
            return
        end if
        if (lf%alloc) then
            arr = new_array(full, lf%rank)
            call set_array_type(arr, lf%ty)
            if (lf%ty == TY_STR) prog%arrays(arr)%clen = lf%clen
            prog%arrays(arr)%is_allocatable = .true.
            prog%arrays(arr)%is_scalar = lf%alloc_scalar
            if (.not. static_decl) pc = emit(OP_AFREE, 0, arr, 0, 0, 0, at_line, at_col)
            id = add_symbol(full, lf%ty, 0, .false.)
            syms(id)%rank = lf%rank
            syms(id)%arr = arr
            syms(id)%is_alloc = .true.
            syms(id)%alloc_scalar = lf%alloc_scalar
            ! (A CLASS(*) component of an ALLOCATABLE array component: its
            ! values.)
            syms(id)%is_any = lf%is_any
            ! (An ALLOCATABLE array component of the type's own type: handles;
            ! a CLASS or POINTER component of an array component's elements:
            ! handles too, each element's.)
            if (lf%owned_arr .or. (lf%ptr_dt > 0 .and. .not. lf%is_any)) syms(id)%ptr_dt = lf%ptr_dt
            if (lf%ptr_dt > 0 .and. .not. lf%is_any) syms(id)%is_class = lf%is_class
            syms(id)%own_handles = lf%owned_arr
            ! (A deferred-length CHARACTER component of an ALLOCATABLE array
            ! component: its elements keep lengths of their own.)
            syms(id)%own_lengths = lf%deferred .and. lf%ty == TY_STR
            return
        end if
        if (total == 0 .and. lf%deferred) then
            slot = new_slot(BANK_CHAR, full, .false., sval='')
            if (.not. static_decl) pc = emit(OP_UNDEF, 0, slot, BANK_CHAR, 0, 0, at_line, at_col)
            id = add_symbol(full, lf%ty, slot, .false.)
            syms(id)%cdeferred = .true.
            return
        end if
        if (total == 0) then
            if (lf%ty == TY_STR) then
                slot = new_slot(BANK_CHAR, full, .false., sval=repeat(' ', max(lf%clen, 0)))
            else
                slot = new_slot(bank_of(lf%ty), full, .false.)
            end if
            if (lf%init_slot /= 0) then
                if (static_decl) then
                    call copy_initial(slot, lf%init_slot, lf%ty)
                else
                    pc = emit(mov_op(lf%ty), slot, lf%init_slot, 0, 0, 0, at_line, at_col)
                end if
            else if (.not. static_decl) then
                pc = emit(OP_UNDEF, 0, slot, bank_of(lf%ty), 0, 0, at_line, at_col)
            end if
            id = add_symbol(full, lf%ty, slot, .false.)
            syms(id)%ptr_dt = lf%ptr_dt
            syms(id)%is_class = lf%is_class
            syms(id)%is_any = lf%is_any
            syms(id)%ppc_iface = lf%pproc
            return
        end if
        lo(1:lf%rank) = lf%lo(1:lf%rank)
        ext(1:lf%rank) = lf%ext(1:lf%rank)
        lo(lf%rank + 1:total) = olo(1:r)
        ext(lf%rank + 1:total) = oext(1:r)
        arr = new_array(full, total)
        call set_array_type(arr, lf%ty)
        if (lf%ty == TY_STR) prog%arrays(arr)%clen = lf%clen
        if (is_alloc) then
            prog%arrays(arr)%is_allocatable = .true.
            if (.not. static_decl) pc = emit(OP_AFREE, 0, arr, 0, 0, 0, at_line, at_col)
        else if (static_decl) then
            prog%arrays(arr)%is_static = .true.
            prog%arrays(arr)%lo(1:total) = lo(1:total)
            prog%arrays(arr)%ext(1:total) = ext(1:total)
            call fill_default(arr, lf, .true.)
        else
            call allocate_constant(arr, lo, ext, total)
            call fill_default(arr, lf, .false.)
        end if
        id = add_symbol(full, lf%ty, 0, .false.)
        syms(id)%rank = total
        syms(id)%arr = arr
        syms(id)%is_alloc = is_alloc
        syms(id)%ptr_dt = lf%ptr_dt
        syms(id)%is_class = lf%is_class
        syms(id)%is_any = lf%is_any
        syms(id)%ppc_iface = lf%pproc
        syms(id)%own_lengths = lf%deferred .and. lf%ty == TY_STR
    end subroutine make_leaf

    module subroutine copy_initial(slot, from, ty)
        integer, value :: slot, from, ty
        select case (bank_of(ty))
        case (BANK_INT); prog%iinit(slot) = prog%iinit(from); prog%idef(slot) = .true.
        case (BANK_REAL); prog%rinit(slot) = prog%rinit(from); prog%rdef(slot) = .true.
        case (BANK_COMPLEX); prog%zinit(slot) = prog%zinit(from); prog%zdef(slot) = .true.
        case (BANK_CHAR); prog%cinit(slot)%s = prog%cinit(from)%s; prog%cdef(slot) = .true.
        case default; prog%linit(slot) = prog%linit(from); prog%ldef(slot) = .true.
        end select
    end subroutine copy_initial

    !> Allocate array arr with constant bounds, at this point in the code.
    module subroutine allocate_constant(arr, lo, ext, r)
        integer, value :: arr, r
        integer(i8), intent(in) :: lo(MAX_RANK), ext(MAX_RANK)
        integer :: dm, pc
        type(val_t) :: l, h
        pc = emit(OP_AFREE, 0, arr, 0, 0, 0, at_line, at_col)
        do dm = 1, r
            l = constant_int(lo(dm), TY_I8)
            h = constant_int(lo(dm) + ext(dm) - 1, TY_I8)
            pc = emit(OP_ADIM, 0, dm, l%slot, h%slot, 0, at_line, at_col)
        end do
        pc = emit(OP_ALLOC, 0, arr, 0, 0, 0, at_line, at_col)
    end subroutine allocate_constant

end submodule sf_compiler_finalization
