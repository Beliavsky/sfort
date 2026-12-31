! SPDX-License-Identifier: MIT
!> Part of the compiler (see sf_compiler.f90): procedures.
submodule (sf_compiler) sf_compiler_procedures
    implicit none

contains

    !> Compile the body of procedure pid (subroutine or function): its entry
    !> (patching calls emitted before it was known), the setup of its dummy
    !> arguments (derived-type leaves, VALUE copies, OPTIONAL presence, dummy
    !> procedures, CLASS handles, INTENT(OUT) finalization and undefinition,
    !> explicit-shape bounds), its specification part, its statements, and its
    !> return, with the result and the frame of a recursive procedure.
    module recursive subroutine compile_function(pid)
        integer, value :: pid
        integer :: f, i, j, k, s, sc, id, pc, ty, jf, nat, entry_jmp
        logical :: in_spec
        logical, allocatable :: late_rebound(:)
        f = procs(pid)%node
        ! A procedure of a native module: its body is a call of the library.
        nat = native_cur
        native_cur = 0
        cur_proc = pid
        call begin_labels()
        procs(pid)%entry = prog%nc + 1
        do i = 1, procs(pid)%npending
            call patch_target(procs(pid)%pending(i), procs(pid)%entry)
        end do
        procs(pid)%npending = 0
        sc = push_scope(procs(pid)%scope)
        cur_scope = sc
        unit_scope = sc
        procs(pid)%body_scope = sc
        nfinloc = 0
        nheap_locals = 0
        entry_jmp = 0
        call locate(f)
        if (procs(pid)%recursive) call open_frame(pid)
        do i = 1, procs(pid)%nd
            ty = procs(pid)%dty(i)
            if (procs(pid)%drank(i) == 0) then
                id = add_symbol(procs(pid)%dname(i)%s, ty, procs(pid)%dstore(i), .false.)
            else if (is_value_dummy(pid, procs(pid)%dname(i)%s) .and. procs(pid)%dproc(i) == 0) then
                ! A VALUE array: bound under a hidden name; the procedure works
                ! on a copy (below).
                id = add_symbol(procs(pid)%dname(i)%s//'$v', ty, 0, .false.)
                syms(id)%rank = procs(pid)%drank(i)
                syms(id)%arr = procs(pid)%dstore(i)
            else
                id = add_symbol(procs(pid)%dname(i)%s, ty, 0, .false.)
                syms(id)%rank = procs(pid)%drank(i)
                syms(id)%arr = procs(pid)%dstore(i)
            end if
            syms(id)%intent_in = procs(pid)%dintent(i) == INTENT_IN .and. &
                                 .not. is_value_dummy(pid, procs(pid)%dname(i)%s)
            syms(id)%pres = procs(pid)%dpres(i)
            syms(id)%is_alloc = procs(pid)%dalloc(i)
            syms(id)%cdeferred = procs(pid)%ddefer(i)
            ! (A deferred-length scalar component of a dummy array of structures.)
            syms(id)%own_lengths = procs(pid)%ddefer(i) .and. procs(pid)%drank(i) > 0 .and. &
                                   index(procs(pid)%dname(i)%s, '%') > 0
            syms(id)%is_pointer = procs(pid)%dpointer(i) .or. procs(pid)%dany_ptr(i) .or. procs(pid)%dtarget(i)
            ! (A TARGET dummy is a pointer to its actual only inside.)
            syms(id)%target_dummy = procs(pid)%dtarget(i)
            syms(id)%ptr_scalar = procs(pid)%dptr_scalar(i)
            syms(id)%alloc_scalar = procs(pid)%dalloc_scalar(i)
            syms(id)%len_given = procs(pid)%dlen_given(i)
            if (procs(pid)%dalloc_scalar(i)) prog%arrays(procs(pid)%dstore(i))%is_scalar = .true.
            syms(id)%assumed_rank = procs(pid)%dassumed_rank(i)
            syms(id)%ptr_dt = procs(pid)%dptr_dt(i)
            syms(id)%is_any = procs(pid)%dany(i)
            if (procs(pid)%dproc(i) > 0) then
                ! A dummy procedure: calls go through its value.
                k = add_symbol(procs(pid)%dname(i)%s//'$pv', TY_I8, procs(pid)%dstore(i), .false.)
                syms(k)%intent_in = procs(pid)%dintent(i) == INTENT_IN .or. .not. procs(pid)%dprocptr(i)
                syms(k)%pres = procs(pid)%dpres(i)
                syms(id)%ty = procs(procs(pid)%dproc(i))%rty
                if (procs(procs(pid)%dproc(i))%implicit_iface) syms(id)%ty = procs(pid)%dprocty(i)
                syms(id)%proc = procs(pid)%dproc(i)
                syms(id)%pslot = procs(pid)%dstore(i)
                syms(id)%rank = procs(procs(pid)%dproc(i))%rrank
                syms(id)%slot = 0
                syms(id)%is_pointer = procs(pid)%dprocptr(i)
            end if
            if (procs(pid)%dptr_dt(i) > 0 .and. procs(pid)%dtarget(i)) then
                ! A handle component of a TARGET structure dummy, a pointer to
                ! the actual's (is_class is set with the structure, below).
                continue
            else if (procs(pid)%dptr_dt(i) > 0 .and. procs(pid)%drank(i) > 0) then
                ! A CLASS array: its handles, and their alias.
                syms(id)%is_class = procs(pid)%dcls(i)
                k = add_symbol(procs(pid)%dname(i)%s//'$h', TY_I8, 0, .false.)
                syms(k)%rank = procs(pid)%drank(i)
                syms(k)%arr = procs(pid)%dstore(i)
                syms(k)%is_alloc = procs(pid)%dalloc(i)
                syms(k)%intent_in = procs(pid)%dintent(i) == INTENT_IN
            else if (procs(pid)%dptr_dt(i) > 0 .and. index(procs(pid)%dname(i)%s, '%') == 0) then
                ! The pointer (a structure) and its handle, which is the dummy.
                syms(id)%ty = TY_DT
                syms(id)%dt = procs(pid)%dptr_dt(i)
                syms(id)%is_pointer = .not. (procs(pid)%dcls(i) .or. procs(pid)%dalloc(i))
                syms(id)%is_class = procs(pid)%dcls(i)
                k = add_symbol(procs(pid)%dname(i)%s//'$h', TY_I8, procs(pid)%dstore(i), .false.)
                syms(k)%ptr_dt = procs(pid)%dptr_dt(i)
                syms(k)%intent_in = procs(pid)%dintent(i) == INTENT_IN
            end if
            ! An INTENT(OUT) argument is undefined (or unallocated) on entry
            ! (after finalization, for a structure: below).
            if (procs(pid)%dintent(i) == INTENT_OUT .and. procs(pid)%dshape(i) == 0 .and. &
                .not. final_out(pid, i)) then
                if (procs(pid)%dpointer(i)) then
                    pc = emit(OP_PNULLIFY, 0, procs(pid)%dstore(i), 0, 0, 0, at_line, at_col)
                else if (procs(pid)%dalloc(i) .and. procs(pid)%drank(i) == 0 .and. procs(pid)%dany(i)) then
                    ! An ALLOCATABLE CLASS(*) scalar: deallocated.
                    call free_any_dummy(i)
                else if (procs(pid)%dalloc(i) .and. procs(pid)%drank(i) == 0) then
                    ! (An ALLOCATABLE scalar of derived type: deallocated below,
                    ! after finalization.)
                    continue
                else if (procs(pid)%dalloc(i)) then
                    ! (The boxes of an ALLOCATABLE array of structures go first.)
                    if (box_dummy(pid, i)) pc = emit(OP_BOX_CLEAR, 0, procs(pid)%dstore(i), 0, 0, 0, at_line, at_col)
                    pc = emit(OP_AFREE, 0, procs(pid)%dstore(i), 0, 0, 0, at_line, at_col)
                else if (procs(pid)%drank(i) == 0 .and. procs(pid)%dany(i)) then
                    ! (A CLASS(*) dummy: its handle stays; the object came
                    ! with the actual's value and whether it is defined.)
                    continue
                else if (procs(pid)%drank(i) == 0 .and. procs(pid)%dptr_dt(i) > 0) then
                    ! (A CLASS dummy: its handle stays, and its object takes
                    ! its type's default values, below.)
                    continue
                else if (procs(pid)%drank(i) == 0) then
                    pc = emit(OP_UNDEF, 0, procs(pid)%dstore(i), bank_of(ty), 0, 0, at_line, at_col)
                else if (procs(pid)%dopt(i)) then
                    ! Only a present OPTIONAL array can be made undefined.
                    jf = emit(OP_JMPF, 0, procs(pid)%dpres(i), 0, 0, 0, at_line, at_col)
                    pc = emit(out_op(i), 0, procs(pid)%dstore(i), 0, 0, 0, at_line, at_col)
                    call patch_target(jf, prog%nc + 1)
                else
                    pc = emit(out_op(i), 0, procs(pid)%dstore(i), 0, 0, 0, at_line, at_col)
                end if
            end if
        end do
        ! Derived-type dummies: a symbol for the structure, whose leaves are above
        ! (before the bounds of the other dummies, which may use it).
        do i = 1, procs(pid)%ono
            if (procs(pid)%odt(i) == 0) cycle
            id = add_symbol(procs(pid)%oname(i)%s, TY_DT, 0, .false.)
            syms(id)%dt = procs(pid)%odt(i)
            syms(id)%rank = procs(pid)%orank(i)
            syms(id)%intent_in = procs(pid)%ointent(i) == INTENT_IN .and. &
                                 .not. is_value_dummy(pid, procs(pid)%oname(i)%s)
            ! An OPTIONAL structure is present when its leaves are.
            syms(id)%pres = procs(pid)%dpres(procs(pid)%ofirst(i))
            ! An array of pointers to the type: its leaves are POINTER arrays.
            if (procs(pid)%opointer(i)) then
                syms(id)%ptr_leaves = .true.
                syms(id)%is_pointer = .true.
            end if
            syms(id)%is_alloc = procs(pid)%orank(i) > 0 .and. procs(pid)%dalloc(procs(pid)%ofirst(i))
            if (procs(pid)%orank(i) == 0) then
                call add_subobjects(procs(pid)%oname(i)%s, procs(pid)%odt(i))
                do k = 1, dtypes(procs(pid)%odt(i))%nleaf
                    ! (A procedure pointer component: its interface.)
                    if (dtypes(procs(pid)%odt(i))%leaves(k)%pproc > 0) then
                        j = lookup(procs(pid)%oname(i)%s//'%'//dtypes(procs(pid)%odt(i))%leaves(k)%path)
                        syms(j)%ppc_iface = dtypes(procs(pid)%odt(i))%leaves(k)%pproc
                    end if
                    ! (A CLASS(*) component: its value; a CLASS one: the
                    ! handle of a polymorphic object.)
                    if (dtypes(procs(pid)%odt(i))%leaves(k)%is_any .or. &
                        dtypes(procs(pid)%odt(i))%leaves(k)%is_class) then
                        j = lookup(procs(pid)%oname(i)%s//'%'//dtypes(procs(pid)%odt(i))%leaves(k)%path)
                        syms(j)%is_any = dtypes(procs(pid)%odt(i))%leaves(k)%is_any
                        syms(j)%is_class = dtypes(procs(pid)%odt(i))%leaves(k)%is_class
                    end if
                    if (.not. dtypes(procs(pid)%odt(i))%leaves(k)%ragged) cycle
                    j = lookup(procs(pid)%oname(i)%s//'%'//dtypes(procs(pid)%odt(i))%leaves(k)%path)
                    syms(j)%ragged = .true.
                    syms(j)%box_rank = dtypes(procs(pid)%odt(i))%leaves(k)%box_rank
                    syms(j)%box_ty = dtypes(procs(pid)%odt(i))%leaves(k)%ty
                    syms(j)%box_clen = dtypes(procs(pid)%odt(i))%leaves(k)%clen
                    syms(j)%box_scalar = dtypes(procs(pid)%odt(i))%leaves(k)%alloc_scalar
                    syms(j)%box_own = dtypes(procs(pid)%odt(i))%leaves(k)%deferred .and. &
                                      dtypes(procs(pid)%odt(i))%leaves(k)%ty == TY_STR
                    syms(j)%box_any = dtypes(procs(pid)%odt(i))%leaves(k)%is_any
                    if (dtypes(procs(pid)%odt(i))%leaves(k)%owned_arr) then
                        syms(j)%box_ptr_dt = dtypes(procs(pid)%odt(i))%leaves(k)%ptr_dt
                        if (syms(j)%arr > 0) prog%arrays(syms(j)%arr)%own_root = dtypes(dtypes(procs(pid)%odt(i))%leaves(k)%ptr_dt)%root
                    end if
                end do
            else
                ! An array of structures: its ALLOCATABLE array leaves are box
                ! numbers (and a procedure pointer component has its interface).
                do k = 1, dtypes(procs(pid)%odt(i))%nleaf
                    if (dtypes(procs(pid)%odt(i))%leaves(k)%pproc > 0) then
                        j = lookup(procs(pid)%oname(i)%s//'%'//dtypes(procs(pid)%odt(i))%leaves(k)%path)
                        if (j > 0) syms(j)%ppc_iface = dtypes(procs(pid)%odt(i))%leaves(k)%pproc
                    end if
                    if (.not. dtypes(procs(pid)%odt(i))%leaves(k)%alloc) cycle
                    if (dtypes(procs(pid)%odt(i))%leaves(k)%ptr_dt /= 0 .and. &
                        .not. dtypes(procs(pid)%odt(i))%leaves(k)%owned_arr) cycle
                    j = lookup(procs(pid)%oname(i)%s//'%'//dtypes(procs(pid)%odt(i))%leaves(k)%path)
                    syms(j)%ragged = .true.
                    syms(j)%box_rank = dtypes(procs(pid)%odt(i))%leaves(k)%rank
                    syms(j)%box_ty = dtypes(procs(pid)%odt(i))%leaves(k)%ty
                    syms(j)%box_clen = dtypes(procs(pid)%odt(i))%leaves(k)%clen
                    syms(j)%box_scalar = dtypes(procs(pid)%odt(i))%leaves(k)%alloc_scalar
                    syms(j)%box_own = dtypes(procs(pid)%odt(i))%leaves(k)%deferred .and. &
                                      dtypes(procs(pid)%odt(i))%leaves(k)%ty == TY_STR
                    syms(j)%box_any = dtypes(procs(pid)%odt(i))%leaves(k)%is_any
                    if (dtypes(procs(pid)%odt(i))%leaves(k)%owned_arr) then
                        syms(j)%box_ptr_dt = dtypes(procs(pid)%odt(i))%leaves(k)%ptr_dt
                        if (syms(j)%arr > 0) prog%arrays(syms(j)%arr)%own_root = dtypes(dtypes(procs(pid)%odt(i))%leaves(k)%ptr_dt)%root
                    end if
                end do
            end if
        end do
        ! Explicit-shape and assumed-size dummies take their declared bounds,
        ! which may use the other arguments; bounds using names the body
        ! declares, its PARAMETERs (as p(n) with PARAMETER (n=4)), at the end
        ! of its specification part.
        allocate (late_rebound(procs(pid)%nd))
        late_rebound = .false.
        do i = 1, procs(pid)%nd
            if (procs(pid)%dlo_shape(i) /= 0) then
                ! (Assumed shape, with lower bounds that are not constant.)
                if (names_known(procs(pid)%dlo_shape(i))) then
                    call assumed_lower(i)
                else
                    late_rebound(i) = .true.
                end if
                cycle
            end if
            if (procs(pid)%dshape(i) == 0) cycle
            if (names_known(procs(pid)%dshape(i))) then
                call emit_rebound(procs(pid)%dstore(i), procs(pid)%dshape(i))
            else
                late_rebound(i) = .true.
            end if
        end do
        ! Explicit-shape dummy arrays of derived type, received as assumed-shape
        ! ones: the actual's extents must be the declared ones.
        do i = 1, ndt_shape
            if (dt_shape_pid(i) == pid) call check_dt_shape(pid, dt_shape_name(i)%s, dt_shape_node(i))
        end do
        ! Assumed-rank dummies: only where their rank does not matter.
        if (procs(pid)%nd > 0) then
            if (any(procs(pid)%dassumed_rank(1:procs(pid)%nd))) call check_assumed_rank_uses(procs(pid)%node)
        end if
        ! VALUE arrays: a local copy of each, under the dummy's name.
        do i = 1, procs(pid)%nd
            if (procs(pid)%drank(i) == 0 .or. procs(pid)%dproc(i) /= 0) cycle
            if (.not. is_value_dummy(pid, procs(pid)%dname(i)%s)) cycle
            call value_array_copy(i)
        end do
        ! Assumed-shape dummies, for IS_CONTIGUOUS: a CONTIGUOUS one is a copy
        ! in gfortran, so it is contiguous whatever its actual argument was.
        do i = 1, procs(pid)%nd
            if (procs(pid)%drank(i) == 0 .or. procs(pid)%dproc(i) /= 0) cycle
            if (procs(pid)%dshape(i) /= 0 .or. procs(pid)%dalloc(i) .or. procs(pid)%dpointer(i)) cycle
            if (is_value_dummy(pid, procs(pid)%dname(i)%s)) cycle
            id = find_in_scope(cur_scope, procs(pid)%dname(i)%s)
            if (id == 0) cycle
            if (contig_dummy(procs(pid)%dname(i)%s)) then
                syms(id)%contiguous = .true.
                pc = emit(OP_CALL_INTRINSIC, 0, syms(id)%arr, 0, S_DENSE, 0, at_line, at_col)
            else
                syms(id)%assumed_shape = .true.
            end if
        end do
        ! INTENT(OUT) structures of types with finalization: finalized, then
        ! undefined.
        do i = 1, procs(pid)%nd
            if (procs(pid)%dintent(i) /= INTENT_OUT .or. procs(pid)%dshape(i) /= 0) cycle
            if (procs(pid)%dptr_dt(i) > 0 .and. procs(pid)%drank(i) == 0 .and. procs(pid)%dalloc(i)) then
                ! An ALLOCATABLE scalar of derived type: finalized and
                ! deallocated, if allocated.
                call free_handle_dummy(i)
            else if (procs(pid)%dptr_dt(i) > 0 .and. procs(pid)%drank(i) == 0 .and. procs(pid)%dcls(i)) then
                if (needs_final(procs(pid)%dptr_dt(i), .true.)) &
                    call finalize_handle(name_node_of(lookup(procs(pid)%dname(i)%s//'$h')), procs(pid)%dptr_dt(i), .true.)
                call default_object(i)
            end if
        end do
        do j = 1, procs(pid)%ono
            if (procs(pid)%odt(j) == 0 .or. procs(pid)%ointent(j) /= INTENT_OUT) cycle
            if (.not. fin_static(procs(pid)%odt(j))) cycle
            call finalize_entity(procs(pid)%oname(j)%s)
            do i = procs(pid)%ofirst(j), procs(pid)%ofirst(j) + dtypes(procs(pid)%odt(j))%nleaf - 1
                if (procs(pid)%dshape(i) /= 0) cycle
                if (procs(pid)%dpointer(i)) then
                    pc = emit(OP_PNULLIFY, 0, procs(pid)%dstore(i), 0, 0, 0, at_line, at_col)
                else if (procs(pid)%dalloc(i)) then
                    ! (The boxes of an ALLOCATABLE array of structures go first.)
                    if (box_dummy(pid, i)) pc = emit(OP_BOX_CLEAR, 0, procs(pid)%dstore(i), 0, 0, 0, at_line, at_col)
                    pc = emit(OP_AFREE, 0, procs(pid)%dstore(i), 0, 0, 0, at_line, at_col)
                else if (procs(pid)%drank(i) == 0) then
                    pc = emit(OP_UNDEF, 0, procs(pid)%dstore(i), bank_of(procs(pid)%dty(i)), 0, 0, at_line, at_col)
                else
                    pc = emit(out_op(i), 0, procs(pid)%dstore(i), 0, 0, 0, at_line, at_col)
                end if
            end do
        end do
        ! INTENT(OUT) structures take their default values.
        do j = 1, procs(pid)%ono
            if (procs(pid)%odt(j) == 0 .or. procs(pid)%ointent(j) /= INTENT_OUT) cycle
            do i = procs(pid)%ofirst(j), procs(pid)%ofirst(j) + dtypes(procs(pid)%odt(j))%nleaf - 1
                k = i - procs(pid)%ofirst(j) + 1
                if (.not. has_default(dtypes(procs(pid)%odt(j))%leaves(k))) cycle
                if (procs(pid)%drank(i) == 0 .and. procs(pid)%dshape(i) == 0 .and. .not. procs(pid)%dpointer(i) &
                    .and. .not. procs(pid)%dalloc(i)) then
                    pc = emit(mov_op(procs(pid)%dty(i)), procs(pid)%dstore(i), &
                              dtypes(procs(pid)%odt(j))%leaves(k)%init_slot, 0, 0, 0, at_line, at_col)
                else if (procs(pid)%drank(i) > 0 .and. .not. procs(pid)%dpointer(i) .and. .not. procs(pid)%dalloc(i)) then
                    call fill_default(procs(pid)%dstore(i), dtypes(procs(pid)%odt(j))%leaves(k), .false.)
                end if
            end do
        end do
        ty = procs(pid)%rty
        if (procs(pid)%is_sub) then
            continue
        else if (ty == TY_DT) then
            call declare_result_leaves(pid)
        else if (procs(pid)%ralloc_scalar) then
            ! An ALLOCATABLE scalar result: an array of one element, whose
            ! element is the value returned.
            k = new_array(procs(pid)%rname, 1)
            call set_array_type(k, ty)
            prog%arrays(k)%is_allocatable = .true.
            prog%arrays(k)%is_scalar = .true.
            procs(pid)%ralloc_arr = k
            id = add_symbol(procs(pid)%rname, ty, 0, .false.)
            syms(id)%rank = 1
            syms(id)%arr = k
            syms(id)%is_alloc = .true.
            syms(id)%alloc_scalar = .true.
            pc = emit(OP_AFREE, 0, k, 0, 0, 0, at_line, at_col)
            pc = emit(OP_UNDEF, 0, procs(pid)%rstore, bank_of(ty), 0, 0, at_line, at_col)
        else if (procs(pid)%rptr_dt > 0) then
            ! A pointer to a derived type: the pointer and its handle, which
            ! is the result's value.
            id = add_symbol(procs(pid)%rname, TY_DT, procs(pid)%rstore, .false.)
            syms(id)%dt = procs(pid)%rptr_dt
            syms(id)%is_pointer = .not. procs(pid)%rcls
            syms(id)%is_class = procs(pid)%rcls
            syms(id)%ptr_dt = procs(pid)%rptr_dt
            k = add_symbol(procs(pid)%rname//'$h', TY_I8, procs(pid)%rstore, .false.)
            syms(k)%ptr_dt = procs(pid)%rptr_dt
            if (procs(pid)%ralloc_cls) then
                ! (An ALLOCATABLE CLASS result: unallocated on entry.)
                syms(id)%is_alloc = .true.
                pc = emit(OP_MOVI, procs(pid)%rstore, new_slot(BANK_INT, '', .true., ival=0_i8), 0, 0, 0, &
                          at_line, at_col)
            else
                pc = emit(OP_UNDEF, 0, procs(pid)%rstore, BANK_INT, 0, 0, at_line, at_col)
            end if
        else if (procs(pid)%rany) then
            ! A CLASS(*) result: a value, unallocated (or null) on entry.
            id = add_symbol(procs(pid)%rname, ty, procs(pid)%rstore, .false.)
            syms(id)%is_any = .true.
            syms(id)%is_pointer = procs(pid)%rany_ptr
            syms(id)%is_alloc = .not. procs(pid)%rany_ptr
            pc = emit(OP_MOVI, procs(pid)%rstore, new_slot(BANK_INT, '', .true., ival=0_i8), 0, 0, 0, at_line, at_col)
        else if (procs(pid)%rrank == 0 .and. .not. procs(pid)%rptr_scalar) then
            id = add_symbol(procs(pid)%rname, ty, procs(pid)%rstore, .false.)
            syms(id)%cdeferred = procs(pid)%rcdeferred
            pc = emit(OP_UNDEF, 0, procs(pid)%rstore, bank_of(ty), 0, 0, at_line, at_col)
        else
            id = add_symbol(procs(pid)%rname, ty, 0, .false.)
            syms(id)%rank = max(procs(pid)%rrank, 1)
            ! (A scalar POINTER result: a scalar pointer variable.)
            syms(id)%ptr_scalar = procs(pid)%rptr_scalar
            syms(id)%arr = procs(pid)%rstore
            ! (A POINTER result is a pointer in the function, which callers
            ! take over: it may point to a target, an argument say.)
            syms(id)%is_pointer = procs(pid)%rpointer
            syms(id)%is_alloc = procs(pid)%ralloc .and. .not. procs(pid)%rpointer
            pc = emit(OP_AFREE, 0, procs(pid)%rstore, 0, 0, 0, at_line, at_col)
        end if
        in_spec = .true.
        npend_common = 0
        do k = 1, nkids(f)
            s = kid(f, k)
            call locate(s)
            select case (nodes(s)%kind)
            case (N_USE)
                if (.not. in_spec) call error('USE statements must come first')
                call import_use(s)
            case (N_IMPLICIT_NONE)
                if (.not. in_spec) call error('IMPLICIT NONE must come before executable statements')
                call implicit_none_stmt(s, sc)
            case (N_ATTR)
                ! (INTRINSIC, the only one kept.)
                if (.not. in_spec) call error('declarations must come before executable statements')
                call intrinsic_stmt(s)
            case (N_DECL)
                if (.not. in_spec) call error('declarations must come before executable statements')
                call declare(s)
                call note_ptr_inits(s, .false.)
            case (N_TYPEDEF)
                if (.not. in_spec) call error('type definitions must come before executable statements')
                call compile_typedef(s)
            case (N_ENUM_TYPE)
                if (.not. in_spec) call error('type definitions must come before executable statements')
                call compile_enum_type(s)
            case (N_DATA)
                ! (Of COMMON objects too, as in BLOCK DATA: the shared storage.)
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
                if (nat > 0) exit
                if (in_spec) then
                    if (stmt_function_def(s)) cycle
                end if
                if (in_spec) then
                    call declare_internals(f, sc)
                    call intrinsic_references(f)
                    call allocate_result(pid)
                    call apply_commons()
                    call shadow_externals(f)
                    ! (-finit-...: the implicitly typed locals are set on
                    ! entry, by code after the body.)
                    if ((finit_int .or. finit_real .or. finit_log .or. finit_char) .and. &
                        .not. scopes(sc)%implicit_none .and. iand(int(nodes(f)%ival), FN_SAVE_ALL) == 0 .and. &
                        .not. no_automatic) &
                        entry_jmp = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
                    call late_rebounds()
                    call flush_ptr_inits()
                    call check_forward_types()
                end if
                in_spec = .false.
                call gen_stmt(s)
            end select
        end do
        if (nat > 0) then
            call locate(f)
            call allocate_result(pid)
            call gen_native(pid, nat)
        else if (in_spec) then
            call declare_internals(f, sc)
            call allocate_result(pid)
            call apply_commons()
            call late_rebounds()
            call flush_ptr_inits()
            call check_forward_types()
        end if
        call locate(f)
        call emit_return()
        if (entry_jmp > 0) call implicit_entry_init()
        if (procs(pid)%recursive) call close_frame(pid)
        call resolve_labels()
        if (nat == 0) call compile_internals(f)
        cur_proc = 0
        cur_scope = procs(pid)%scope
        unit_scope = cur_scope
    contains
        !> The implicitly typed locals given their -finit-... values, reached
        !> from the jump at the end of the declarations (entry_jmp), to which
        !> it returns.
        subroutine implicit_entry_init()
            integer :: q
            call patch_target(entry_jmp, prog%nc + 1)
            do q = 1, nsyms
                if (syms(q)%scope /= sc .or. .not. syms(q)%implicit_local) cycle
                if (syms(q)%rank /= 0 .or. syms(q)%slot <= 0 .or. syms(q)%in_common .or. syms(q)%in_equiv) cycle
                if (syms(q)%seq_blk > 0 .or. syms(q)%is_param .or. syms(q)%is_pointer .or. syms(q)%proc /= 0) cycle
                pc = emit(OP_UNDEF, 0, syms(q)%slot, bank_of(syms(q)%ty), 1, 0, at_line, at_col)
            end do
            pc = emit(OP_JMP, 0, entry_jmp + 1, 0, 0, 0, at_line, at_col)
        end subroutine implicit_entry_init

        !> INTENT(OUT) ALLOCATABLE scalar dummy i of derived type (a handle):
        !> its object, if it has one, is finalized and freed, so the dummy
        !> starts unallocated (F2018 9.7.3.2).
        !> INTENT(OUT) ALLOCATABLE CLASS(*) dummy i (if present) deallocated:
        !> its object freed, its value 0.
        subroutine free_any_dummy(i)
            integer, value :: i
            integer :: jp, ipc
            type(val_t) :: z
            jp = 0
            if (procs(pid)%dopt(i)) jp = emit(OP_JMPF, 0, procs(pid)%dpres(i), 0, 0, 0, at_line, at_col)
            call finalize_any(procs(pid)%dstore(i))
            ipc = emit(OP_ANY_FREE, 0, procs(pid)%dstore(i), 0, 0, 0, at_line, at_col)
            z = constant_int(0_i8, TY_I8)
            ipc = emit(OP_MOVI, procs(pid)%dstore(i), z%slot, 0, 0, 0, at_line, at_col)
            if (jp /= 0) call patch_target(jp, prog%nc + 1)
        end subroutine free_any_dummy

        subroutine free_handle_dummy(i)
            integer, value :: i
            integer :: h, dt, jp, z, ipc
            logical :: poly
            type(val_t) :: hv
            dt = procs(pid)%dptr_dt(i)
            poly = procs(pid)%dcls(i)
            jp = 0
            if (procs(pid)%dopt(i)) jp = emit(OP_JMPF, 0, procs(pid)%dpres(i), 0, 0, 0, at_line, at_col)
            h = name_node_of(lookup(procs(pid)%dname(i)%s//'$h'))
            if (needs_final(dt, poly)) call finalize_handle(h, dt, poly)
            hv = gen_expr(h)
            ipc = emit(OP_HFREE, 0, dtypes(dt)%root, hv%slot, 0, 0, at_line, at_col)
            z = new_node(N_INT, at_line, at_col)
            nodes(z)%name = '0'
            call emit_assignment(h, z)
            if (jp /= 0) call patch_target(jp, prog%nc + 1)
        end subroutine free_handle_dummy

        !> A CLASS(t) INTENT(OUT) dummy (a handle): the ALLOCATABLE
        !> components of its object are deallocated, and those that have
        !> default values in t take them (F2018 8.5.10). (Those of an
        !> extension of t that the actual's dynamic type may add keep theirs.)
        subroutine default_object(i)
            integer, value :: i
            integer :: dt, m, el, jp, d, c, kw, st, p0, p1
            type(sref_t) :: sr
            logical :: found
            character(:), allocatable :: path
            dt = procs(pid)%dptr_dt(i)
            if (.not. any([(has_default(dtypes(dt)%leaves(m)) .or. alloc_leaf(dtypes(dt)%leaves(m)), &
                            m = 1, dtypes(dt)%nleaf)])) return
            jp = 0
            if (procs(pid)%dopt(i)) jp = emit(OP_JMPF, 0, procs(pid)%dpres(i), 0, 0, 0, at_line, at_col)
            do m = 1, dtypes(dt)%nleaf
                if (.not. alloc_leaf(dtypes(dt)%leaves(m))) cycle
                ! deallocate (x%path, stat=st): whether allocated or not.
                path = dtypes(dt)%leaves(m)%path
                c = new_node(N_NAME, at_line, at_col)
                nodes(c)%name = procs(pid)%dname(i)%s
                p0 = 1
                do
                    p1 = index(path(p0:), '%')
                    d = new_node(N_COMPONENT, at_line, at_col)
                    nodes(d)%a = c
                    if (p1 == 0) then
                        nodes(d)%name = path(p0:)
                    else
                        nodes(d)%name = path(p0:p0 + p1 - 2)
                    end if
                    c = d
                    if (p1 == 0) exit
                    p0 = p0 + p1
                end do
                st = hidden_handle()
                kw = new_node(N_KWARG, at_line, at_col)
                nodes(kw)%name = 'stat'
                call set_a(kw, name_node_of(st))
                d = new_node(N_DEALLOCATE, at_line, at_col)
                call add_kid(d, c)
                call add_kid(d, kw)
                call gen_stmt(d)
            end do
            el = heap_element(dt, name_node_of(lookup(procs(pid)%dname(i)%s//'$h')))
            call resolve(el, sr, found)
            do m = 1, dtypes(dt)%nleaf
                if (.not. has_default(dtypes(dt)%leaves(m))) cycle
                raw_any = dtypes(dt)%leaves(m)%is_any
                call emit_assignment(leaf_node(sr, m), constant_node(dtypes(dt)%leaves(m)))
                raw_any = .false.
            end do
            if (jp /= 0) call patch_target(jp, prog%nc + 1)
        end subroutine default_object

        !> Whether leaf lf is an ALLOCATABLE component (not one inside an
        !> ALLOCATABLE array of structures, whose leaves are its own).
        logical function alloc_leaf(lf) result(yes)
            type(leaf_t), intent(in) :: lf
            yes = (lf%alloc .or. lf%owned .or. lf%alloc_scalar) .and. .not. lf%pointer .and. .not. lf%ragged
        end function alloc_leaf

        !> How INTENT(OUT) array dummy i becomes undefined: box numbers are
        !> released (the components unallocated), other arrays undefined.
        integer function out_op(i) result(op)
            integer, value :: i
            op = OP_AUNDEF
            if (box_dummy(pid, i)) op = OP_BOX_CLEAR
        end function out_op

        !> Dummy i: a local ALLOCATABLE array named as the dummy, assigned the
        !> actual argument's values (when present).
        logical function contig_dummy(nm) result(yes)
            character(*), intent(in) :: nm
            integer :: q
            yes = .false.
            if (.not. allocated(procs(pid)%contig_names)) return
            do q = 1, size(procs(pid)%contig_names)
                if (procs(pid)%contig_names(q)%s == nm) yes = .true.
            end do
        end function contig_dummy

        subroutine value_array_copy(i)
            integer, value :: i
            integer :: d, arr, lid, hid, t, v, jf
            d = procs(pid)%dstore(i)
            arr = new_array(procs(pid)%dname(i)%s, procs(pid)%drank(i))
            prog%arrays(arr)%bank = prog%arrays(d)%bank
            prog%arrays(arr)%kind = prog%arrays(d)%kind
            prog%arrays(arr)%clen = prog%arrays(d)%clen
            prog%arrays(arr)%is_allocatable = .true.
            call emit_afree(arr)
            lid = add_symbol(procs(pid)%dname(i)%s, procs(pid)%dty(i), 0, .false.)
            syms(lid)%rank = procs(pid)%drank(i)
            syms(lid)%arr = arr
            syms(lid)%is_alloc = .true.
            syms(lid)%pres = procs(pid)%dpres(i)
            hid = lookup(procs(pid)%dname(i)%s//'$v')
            jf = 0
            if (procs(pid)%dopt(i)) jf = emit(OP_JMPF, 0, procs(pid)%dpres(i), 0, 0, 0, at_line, at_col)
            t = new_node(N_NAME, at_line, at_col)
            nodes(t)%name = syms(lid)%name
            v = new_node(N_NAME, at_line, at_col)
            nodes(v)%name = syms(hid)%name
            call emit_assignment(t, v)
            if (jf /= 0) call patch_target(jf, prog%nc + 1)
            ! Not ALLOCATABLE to the program: its shape is fixed.
            syms(lid)%is_alloc = .false.
        end subroutine value_array_copy

        !> The bounds of dummies left until the specification part is done.
        subroutine late_rebounds()
            integer :: q
            do q = 1, procs(pid)%nd
                if (.not. late_rebound(q)) cycle
                if (procs(pid)%dlo_shape(q) /= 0) then
                    call assumed_lower(q)
                else
                    call locate(procs(pid)%dshape(q))
                    call emit_rebound(procs(pid)%dstore(q), procs(pid)%dshape(q))
                end if
                late_rebound(q) = .false.
            end do
        end subroutine late_rebounds

        !> Assumed-shape dummy q takes the lower bounds of its declaration,
        !> which are not constant (when present, if OPTIONAL).
        subroutine assumed_lower(q)
            integer, value :: q
            integer :: jp
            call locate(procs(pid)%dlo_shape(q))
            jp = 0
            if (procs(pid)%dopt(q)) jp = emit(OP_JMPF, 0, procs(pid)%dpres(q), 0, 0, 0, at_line, at_col)
            call emit_rebound(procs(pid)%dstore(q), procs(pid)%dlo_shape(q), assumed=.true.)
            if (jp /= 0) call patch_target(jp, prog%nc + 1)
        end subroutine assumed_lower

        !> Whether the names in expression (or shape) n are all declared.
        recursive logical function names_known(n) result(ok)
            integer, value :: n
            integer :: q
            ok = .true.
            if (n <= 0) return
            if (nodes(n)%kind == N_NAME) then
                if (lookup(nodes(n)%name) == 0) then
                    ok = .false.
                    return
                end if
            end if
            if (.not. names_known(nodes(n)%a)) ok = .false.
            if (ok .and. .not. names_known(nodes(n)%b)) ok = .false.
            do q = 1, nkids(n)
                if (.not. ok) exit
                if (.not. names_known(kid(n, q))) ok = .false.
            end do
        end function names_known
    end subroutine compile_function

    !> On entry: an error unless explicit-shape dummy nm of derived type of
    !> procedure pid (if present) has the extents of its declared shape shp,
    !> measured on its first leaf (in which the structures' dimensions come
    !> after the component's own).
    recursive subroutine check_dt_shape(pid, nm, shp)
        integer, value :: pid
        character(*), intent(in) :: nm
        integer, value :: shp
        integer :: d, sp, ext, sz, cond, x, jp, jf, pc, id, j, dt, off
        type(val_t) :: c
        character(:), allocatable :: leaf
        dt = 0
        do j = 1, procs(pid)%ono
            if (procs(pid)%oname(j)%s == nm) dt = procs(pid)%odt(j)
        end do
        if (dt == 0) return
        if (dtypes(dt)%nleaf == 0) return
        leaf = nm//'%'//dtypes(dt)%leaves(1)%path
        off = dtypes(dt)%leaves(1)%rank
        ! (An ALLOCATABLE array component: box numbers, of the structures' shape.)
        if (dtypes(dt)%leaves(1)%alloc .and. dtypes(dt)%leaves(1)%ptr_dt == 0) off = 0
        id = lookup(leaf)
        if (id == 0) return
        jp = 0
        if (id > 0) then
            if (syms(id)%pres /= 0) jp = emit(OP_JMPF, 0, syms(id)%pres, 0, 0, 0, at_line, at_col)
        end if
        do d = 1, nkids(shp)
            sp = kid(shp, d)
            call locate(sp)
            if (nodes(sp)%kind == N_RANGE) then
                ! hi - lo + 1
                x = binary(OP_SUB, nodes(sp)%b, nodes(sp)%a)
                ext = binary(OP_ADD, x, int_lit(1))
            else
                ext = sp
            end if
            ! max(ext, 0) /= size(nm, d)
            x = new_node(N_CALL, nodes(sp)%line, nodes(sp)%col)
            nodes(x)%name = 'max'
            call add_kid(x, ext)
            sz = int_lit(0)
            call add_kid(x, sz)
            ext = x
            sz = new_node(N_CALL, nodes(sp)%line, nodes(sp)%col)
            nodes(sz)%name = 'size'
            x = new_node(N_NAME, nodes(sp)%line, nodes(sp)%col)
            nodes(x)%name = leaf
            call add_kid(sz, x)
            x = int_lit(off + d)
            call add_kid(sz, x)
            cond = binary(OP_NE, sz, ext)
            c = gen_condition(canon_expr(cond))
            jf = emit(OP_JMPF, 0, c%slot, 0, 0, 0, at_line, at_col)
            pc = emit(OP_FAIL_MSG, 0, new_slot(BANK_CHAR, '', .true., sval='the actual argument of "'//nm// &
                      '" does not have its declared shape (sequence association of arrays of derived type is '// &
                      'not supported yet)'), 0, 0, 0, at_line, at_col)
            call patch_target(jf, prog%nc + 1)
        end do
        if (jp /= 0) call patch_target(jp, prog%nc + 1)
    contains
        !> a op b (b = 0: 1, for a missing lower bound)
        integer function binary(op, a, b) result(e)
            integer, value :: op, a, b
            integer :: bb
            bb = b
            if (bb == 0) bb = int_lit(1)
            e = new_node(N_BINARY, nodes(shp)%line, nodes(shp)%col)
            nodes(e)%op = op
            nodes(e)%a = a
            nodes(e)%b = bb
        end function binary

        integer function int_lit(v) result(e)
            integer, value :: v
            e = new_node(N_INT, nodes(shp)%line, nodes(shp)%col)
            nodes(e)%name = int_str(int(v, kind=i8))
            nodes(e)%ival = v
        end function int_lit
    end subroutine check_dt_shape

    !> Explicit-shape or assumed-size dummy array arr takes the bounds of its
    !> declaration, shape: OP_ADIM for each dimension, then OP_REBOUND (k = 1
    !> when the last is *). With assumed, an assumed-shape array, as a(k:):
    !> each dimension from its lower bound, with the actual argument's extent.
    module recursive subroutine emit_rebound(arr, shape, assumed)
        integer, value :: arr, shape
        logical, intent(in), optional :: assumed
        integer :: dm, spec, pc, star, x, y
        type(val_t) :: lo, hi
        star = 0
        do dm = 1, nkids(shape)
            spec = kid(shape, dm)
            call locate(spec)
            if (present(assumed)) then
                ! lo + size(arr, dm) - 1
                x = new_node(N_CALL, nodes(spec)%line, nodes(spec)%col)
                nodes(x)%name = 'size'
                y = new_node(N_NAME, nodes(spec)%line, nodes(spec)%col)
                nodes(y)%name = prog%arrays(arr)%name
                call add_kid(x, y)
                y = int_node(int(dm, kind=i8))
                call add_kid(x, y)
                lo = constant_int(1_i8, TY_I8)
                if (nodes(spec)%a /= 0) then
                    lo = bound_expr(nodes(spec)%a)
                    y = new_node(N_BINARY, nodes(spec)%line, nodes(spec)%col)
                    nodes(y)%op = OP_ADD
                    call set_a(y, x)
                    call set_b(y, nodes(spec)%a)
                    x = new_node(N_BINARY, nodes(spec)%line, nodes(spec)%col)
                    nodes(x)%op = OP_SUB
                    call set_a(x, y)
                    y = int_node(1_i8)
                    call set_b(x, y)
                end if
                hi = bound_expr(x)
                pc = emit(OP_ADIM, 0, dm, lo%slot, hi%slot, 0, at_line, at_col)
                cycle
            end if
            if (nodes(spec)%kind == N_RANGE) then
                lo = constant_int(1_i8, TY_I8)
                if (nodes(spec)%a /= 0) lo = bound_expr(nodes(spec)%a)
                if (nodes(spec)%ival == 1) then
                    star = 1
                    hi = lo
                else
                    hi = bound_expr(nodes(spec)%b)
                end if
            else
                lo = constant_int(1_i8, TY_I8)
                hi = bound_expr(spec)
            end if
            pc = emit(OP_ADIM, 0, dm, lo%slot, hi%slot, 0, at_line, at_col)
        end do
        pc = emit(OP_REBOUND, arr, 0, 0, 0, star, at_line, at_col)
    contains
        recursive function bound_expr(e) result(v)
            integer, value :: e
            type(val_t) :: v
            integer :: x, holder, wmark
            x = canon_expr(e)
            ! (An ALLOCATABLE component of a CLASS dummy, size(self%dims)
            ! say, is a window on its object's box, bound while it is used.)
            holder = new_node(N_ASSIGN, nodes(e)%line, nodes(e)%col)
            nodes(holder)%a = x
            wmark = nbound
            call bind_statement_windows(holder)
            v = gen_expr(x)
            if (nbound > wmark) call unbind_windows(wmark)
            if (.not. is_int(v%ty)) call error_at(e, 'array bounds must be INTEGER, not '//type_name(v%ty))
        end function bound_expr
    end subroutine emit_rebound

    !> Symbols for a derived-type result and its leaves, which become undefined
    !> (or take their default values) on entry.
    module subroutine declare_result_leaves(pid)
        integer, value :: pid
        integer :: dt, m, id, st, pc, nr
        integer(i8) :: blo(MAX_RANK), bext(MAX_RANK)
        type(leaf_t) :: lf
        character(:), allocatable :: full
        dt = procs(pid)%rdt
        id = add_symbol(procs(pid)%rname, TY_DT, 0, .false.)
        syms(id)%dt = dt
        if (procs(pid)%rrank > 0) then
            ! An array result: its leaves are ALLOCATABLE arrays (an
            ! explicit-shape one is allocated on entry).
            syms(id)%rank = procs(pid)%rrank
            syms(id)%is_alloc = .true.
            do m = 1, dtypes(dt)%nleaf
                lf = dtypes(dt)%leaves(m)
                if (lf%alloc .and. (lf%ptr_dt == 0 .or. lf%owned_arr) .and. .not. lf%ragged) then
                    ! An ALLOCATABLE component: box numbers, one per element.
                    id = add_symbol(procs(pid)%rname//'%'//lf%path, TY_I8, 0, .false.)
                    syms(id)%rank = procs(pid)%rrank
                    syms(id)%arr = procs(pid)%rl_store(m)
                    syms(id)%is_alloc = .true.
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
                    end if
                    pc = emit(OP_AFREE, 0, procs(pid)%rl_store(m), 0, 0, 0, at_line, at_col)
                    cycle
                end if
                if (lf%alloc_scalar) call error('arrays of a derived type with ALLOCATABLE scalar components are not supported yet')
                id = add_symbol(procs(pid)%rname//'%'//lf%path, lf%ty, 0, .false.)
                syms(id)%rank = lf%rank + procs(pid)%rrank
                syms(id)%arr = procs(pid)%rl_store(m)
                syms(id)%is_alloc = .true.
                syms(id)%ptr_dt = lf%ptr_dt
                syms(id)%is_class = lf%is_class
                syms(id)%is_any = lf%is_any
                syms(id)%ppc_iface = lf%pproc
                syms(id)%own_lengths = lf%deferred .and. lf%ty == TY_STR
                pc = emit(OP_AFREE, 0, procs(pid)%rl_store(m), 0, 0, 0, at_line, at_col)
            end do
            return
        end if
        do m = 1, dtypes(dt)%nleaf
            lf = dtypes(dt)%leaves(m)
            full = procs(pid)%rname//'%'//lf%path
            st = procs(pid)%rl_store(m)
            if (lf%ragged) then
                ! (An ALLOCATABLE component of the elements of an array
                ! component: box numbers, 0 (none) on entry, as make_leaf
                ! declares them for a variable.)
                nr = lf%rank - lf%box_rank
                if (lf%alloc) then
                    prog%arrays(st)%is_allocatable = .true.
                    pc = emit(OP_AFREE, 0, st, 0, 0, 0, at_line, at_col)
                else
                    blo = 1
                    bext = 1
                    blo(1:nr) = lf%lo(lf%box_rank + 1:lf%rank)
                    bext(1:nr) = lf%ext(lf%box_rank + 1:lf%rank)
                    call allocate_constant(st, blo, bext, nr)
                    pc = emit(OP_AFILL, 0, st, new_slot(BANK_INT, '', .true., ival=0_i8), 0, 0, at_line, at_col)
                end if
                id = add_symbol(full, TY_I8, 0, .false.)
                syms(id)%rank = nr
                syms(id)%arr = st
                syms(id)%is_alloc = lf%alloc
                syms(id)%ragged = .true.
                syms(id)%box_rank = lf%box_rank
                syms(id)%box_ty = lf%ty
                syms(id)%box_clen = lf%clen
                syms(id)%box_scalar = lf%alloc_scalar
                syms(id)%box_own = lf%deferred .and. lf%ty == TY_STR
                syms(id)%box_any = lf%is_any
                if (lf%owned_arr) then
                    syms(id)%box_ptr_dt = lf%ptr_dt
                    prog%arrays(st)%own_root = dtypes(lf%ptr_dt)%root
                end if
                cycle
            end if
            if (lf%rank == 0) then
                id = add_symbol(full, lf%ty, st, .false.)
                syms(id)%cdeferred = lf%deferred
                syms(id)%ptr_dt = lf%ptr_dt
                syms(id)%is_class = lf%is_class
                syms(id)%is_any = lf%is_any
                syms(id)%ppc_iface = lf%pproc
                if (lf%init_slot /= 0) then
                    pc = emit(mov_op(lf%ty), st, lf%init_slot, 0, 0, 0, at_line, at_col)
                else
                    pc = emit(OP_UNDEF, 0, st, bank_of(lf%ty), 0, 0, at_line, at_col)
                end if
            else if (lf%alloc) then
                id = add_symbol(full, lf%ty, 0, .false.)
                syms(id)%rank = lf%rank
                syms(id)%arr = st
                syms(id)%is_alloc = .true.
                syms(id)%alloc_scalar = lf%alloc_scalar
                prog%arrays(st)%is_scalar = lf%alloc_scalar
                if (lf%owned_arr) syms(id)%ptr_dt = lf%ptr_dt
                syms(id)%own_handles = lf%owned_arr
                pc = emit(OP_AFREE, 0, st, 0, 0, 0, at_line, at_col)
            else if (lf%pointer) then
                id = add_symbol(full, lf%ty, 0, .false.)
                syms(id)%rank = lf%rank
                syms(id)%arr = st
                syms(id)%is_pointer = .true.
                syms(id)%ptr_scalar = lf%ptr_scalar
                pc = emit(OP_PNULLIFY, 0, st, 0, 0, 0, at_line, at_col)
            else
                id = add_symbol(full, lf%ty, 0, .false.)
                syms(id)%rank = lf%rank
                syms(id)%arr = st
                ! (As make_leaf declares it for a variable: a CLASS(*) or
                ! CLASS component of an array component's elements is an
                ! array of their values or handles.)
                syms(id)%ptr_dt = lf%ptr_dt
                syms(id)%is_class = lf%is_class
                syms(id)%is_any = lf%is_any
                syms(id)%ppc_iface = lf%pproc
                syms(id)%own_lengths = lf%deferred .and. lf%ty == TY_STR
                call allocate_constant(st, lf%lo, lf%ext, lf%rank)
                call fill_default(st, lf, .false.)
            end if
        end do
        ! (ALLOCATABLE array components of derived type, as of a variable.)
        call add_subobjects(procs(pid)%rname, dt)
    end subroutine declare_result_leaves

    !> An explicit-shape array result is allocated on entry, after the
    !> declarations, since its bounds may use the arguments.
    module subroutine allocate_result(pid)
        integer, value :: pid
        integer :: pc, al, k, i
        type(val_t) :: lv
        if (procs(pid)%rlen_node /= 0) then
            if (procs(pid)%rrank == 0) then
                call init_length(procs(pid)%rstore, procs(pid)%rlen_node)
            else
                lv = gen_expr(canon_expr(procs(pid)%rlen_node))
                if (.not. is_int(lv%ty)) call error_at(procs(pid)%rlen_node, 'a CHARACTER length must be INTEGER')
                pc = emit(OP_ACLEN, procs(pid)%rstore, lv%slot, 0, 0, 0, at_line, at_col)
            end if
        end if
        if (procs(pid)%rshape == 0) return
        if (procs(pid)%rty == TY_DT) then
            ! ALLOCATE (result(bounds)), which allocates each leaf.
            al = new_node(N_ALLOCATE, at_line, at_col)
            k = new_node(N_CALL, at_line, at_col)
            nodes(k)%name = procs(pid)%rname
            do i = 1, nkids(procs(pid)%rshape)
                ! (Canonicalized: a bound may call a generic, say.)
                call add_kid(k, canon_expr(kid(procs(pid)%rshape, i)))
            end do
            call add_kid(al, k)
            call gen_allocate(al)
            return
        end if
        call allocate_automatic(procs(pid)%rstore, procs(pid)%rshape, procs(pid)%rname)
    end subroutine allocate_result

    !> Allocate the local array arr on entry, with bounds evaluated then.
    module subroutine allocate_automatic(arr, shape, name)
        integer, value :: arr, shape
        character(*), intent(in) :: name
        integer :: dm, spec, pc
        type(val_t) :: lo, hi
        call locate(shape)
        pc = emit(OP_AFREE, 0, arr, 0, 0, 0, at_line, at_col)
        do dm = 1, nkids(shape)
            spec = kid(shape, dm)
            if (nodes(spec)%kind == N_RANGE) then
                if (nodes(spec)%b == 0 .or. nodes(spec)%ival /= 0) &
                    call error_at(spec, 'array "'//name//'" needs explicit bounds or the ALLOCATABLE attribute')
                lo = bound_expr(nodes(spec)%a)
                hi = bound_expr(nodes(spec)%b)
            else
                lo = constant_int(1_i8, TY_I8)
                hi = bound_expr(spec)
            end if
            call locate(shape)
            pc = emit(OP_ADIM, 0, dm, lo%slot, hi%slot, 0, at_line, at_col)
        end do
        pc = emit(OP_ALLOC, 0, arr, 0, 0, 0, at_line, at_col)
    contains
        function bound_expr(e) result(v)
            integer, value :: e
            type(val_t) :: v
            integer :: x, holder, wmark
            x = canon_expr(e)
            ! (An ALLOCATABLE component of a CLASS dummy, size(self%dims)
            ! say, is a window on its object's box, bound while it is used.)
            holder = new_node(N_ASSIGN, nodes(e)%line, nodes(e)%col)
            nodes(holder)%a = x
            wmark = nbound
            call bind_statement_windows(holder)
            v = gen_expr(x)
            if (nbound > wmark) call unbind_windows(wmark)
            if (.not. is_int(v%ty)) call error_at(e, 'array bounds must be INTEGER, not '//type_name(v%ty))
        end function bound_expr
    end subroutine allocate_automatic

    !> Return from the procedure being compiled: finalize its locals, put the
    !> function result where callers take it (checking that it is defined),
    !> restore a recursive procedure's frame, and OP_RET.
    module recursive subroutine emit_return()
        integer :: pc, msg, k
        type(val_t) :: zero
        character(:), allocatable :: what
        if (nfinloc > 0) call finalize_locals(0)
        ! (The objects of locals held in a heap, after their finalization.)
        do k = 1, nheap_locals
            pc = emit(OP_HFREE, 0, dtypes(heap_locals_dt(k))%root, syms(lookup(heap_locals(k)%s//'$h'))%slot, 0, 0, &
                      at_line, at_col)
        end do
        if (procs(cur_proc)%is_sub .or. procs(cur_proc)%rty == TY_DT) then
            if (procs(cur_proc)%recursive) call frame_epilogue(cur_proc)
            pc = emit(OP_RET, 0, 0, 0, 0, 0, at_line, at_col)
            return
        end if
        if (procs(cur_proc)%rrank == 0) then
            what = 'setting'
        else
            what = 'allocating'
        end if
        msg = new_string('function "'//procs(cur_proc)%name//'" returns without '//what//' its result "'// &
                         procs(cur_proc)%rname//'"')
        if (procs(cur_proc)%ralloc_scalar) then
            ! The element of the ALLOCATABLE scalar result is the value.
            msg = new_string('function "'//procs(cur_proc)%name//'" returns without allocating its result "'// &
                             procs(cur_proc)%rname//'"')
            pc = emit(OP_RESULT_DEF, 0, procs(cur_proc)%ralloc_arr, 0, msg, 0, at_line, at_col)
            zero = constant_int(0_i8, TY_I8)
            pc = emit(OP_ALOADX, procs(cur_proc)%rstore, procs(cur_proc)%ralloc_arr, zero%slot, 0, 0, at_line, at_col)
            msg = new_string('function "'//procs(cur_proc)%name//'" returns without setting its result "'// &
                             procs(cur_proc)%rname//'"')
            pc = emit(OP_RESULT_DEF, 0, procs(cur_proc)%rstore, bank_of(procs(cur_proc)%rty), msg, 0, at_line, at_col)
        else if (procs(cur_proc)%rrank == 0 .and. .not. procs(cur_proc)%rptr_scalar) then
            pc = emit(OP_RESULT_DEF, 0, procs(cur_proc)%rstore, bank_of(procs(cur_proc)%rty), msg, 0, at_line, at_col)
        else if (.not. procs(cur_proc)%rpointer) then
            ! (A POINTER result may be disassociated.)
            pc = emit(OP_RESULT_DEF, 0, procs(cur_proc)%rstore, 0, msg, 0, at_line, at_col)
        end if
        if (procs(cur_proc)%recursive) call frame_epilogue(cur_proc)
        pc = emit(OP_RET, 0, 0, 0, 0, 0, at_line, at_col)
    end subroutine emit_return

    !> A recursive procedure: its frame is all the slots and arrays created
    !> from here to the end of its compilation, starting with storage for its
    !> arguments and result separate from what callers use. On entry the frame
    !> of an active call is saved and the arguments are moved in.
    module subroutine open_frame(pid)
        integer, value :: pid
        integer :: fid, i, st, pc, a, m
        fid = new_frame()
        procs(pid)%frame = fid
        prog%frames(fid)%ilo = prog%ni + 1
        prog%frames(fid)%rlo = prog%nr + 1
        prog%frames(fid)%llo = prog%nl + 1
        prog%frames(fid)%clo = prog%ncs + 1
        prog%frames(fid)%zlo = prog%nz + 1
        prog%frames(fid)%alo = prog%narr + 1
        do i = 1, procs(pid)%nd
            st = procs(pid)%xstore(i)
            if (procs(pid)%drank(i) == 0) then
                procs(pid)%dstore(i) = new_slot(bank_of(procs(pid)%dty(i)), procs(pid)%dname(i)%s, .false.)
            else
                a = new_array(procs(pid)%dname(i)%s, procs(pid)%drank(i))
                prog%arrays(a)%bank = prog%arrays(st)%bank
                prog%arrays(a)%kind = prog%arrays(st)%kind
                prog%arrays(a)%clen = prog%arrays(st)%clen
                prog%arrays(a)%lo = prog%arrays(st)%lo
                prog%arrays(a)%assumed_rank = prog%arrays(st)%assumed_rank
                prog%arrays(a)%any_type = prog%arrays(st)%any_type
                procs(pid)%dstore(i) = a
            end if
            if (procs(pid)%dopt(i)) then
                procs(pid)%dpres(i) = new_slot(BANK_LOGICAL, '', .false.)
                if (procs(pid)%drank(i) == 0) then
                    call add_optional(bank_of(procs(pid)%dty(i)), procs(pid)%dstore(i), procs(pid)%dpres(i))
                else
                    call add_optional(0, procs(pid)%dstore(i), procs(pid)%dpres(i))
                end if
            end if
        end do
        if (.not. procs(pid)%is_sub) then
            if (procs(pid)%rty == TY_DT) then
                do m = 1, dtypes(procs(pid)%rdt)%nleaf
                    procs(pid)%rl_store(m) = leaf_storage(procs(pid)%rname//'%'// &
                                                          dtypes(procs(pid)%rdt)%leaves(m)%path, &
                                                          dtypes(procs(pid)%rdt)%leaves(m), procs(pid)%rrank)
                end do
            else if (procs(pid)%rrank == 0 .and. .not. procs(pid)%rptr_scalar) then
                st = procs(pid)%xrstore
                procs(pid)%rstore = new_slot(bank_of(procs(pid)%rty), procs(pid)%rname, .false.)
                if (procs(pid)%rty == TY_STR) prog%cinit(procs(pid)%rstore)%s = prog%cinit(st)%s
            else
                st = procs(pid)%xrstore
                a = new_array(procs(pid)%rname, max(procs(pid)%rrank, 1))
                prog%arrays(a)%bank = prog%arrays(st)%bank
                prog%arrays(a)%kind = prog%arrays(st)%kind
                prog%arrays(a)%clen = prog%arrays(st)%clen
                prog%arrays(a)%is_allocatable = prog%arrays(st)%is_allocatable
                procs(pid)%rstore = a
            end if
        end if
        pc = emit(OP_FRAME_SAVE, 0, fid, 0, 0, 0, at_line, at_col)
        do i = 1, procs(pid)%nd
            if (procs(pid)%drank(i) == 0) then
                pc = emit(OP_MOVX, procs(pid)%dstore(i), procs(pid)%xstore(i), bank_of(procs(pid)%dty(i)), 0, 0, &
                          at_line, at_col)
            else
                pc = emit(OP_AMOVE, procs(pid)%dstore(i), procs(pid)%xstore(i), 0, 0, 0, at_line, at_col)
            end if
            if (procs(pid)%dopt(i)) pc = emit(OP_MOVX, procs(pid)%dpres(i), procs(pid)%xpres(i), BANK_LOGICAL, 0, 0, &
                                              at_line, at_col)
        end do
    end subroutine open_frame

    !> Before returning from a recursive procedure: move the result and the
    !> arguments back to the callers' storage, then restore the saved frame.
    module subroutine frame_epilogue(pid)
        integer, value :: pid
        integer :: i, m, pc
        if (.not. procs(pid)%is_sub) then
            if (procs(pid)%rty == TY_DT) then
                do m = 1, dtypes(procs(pid)%rdt)%nleaf
                    if (dtypes(procs(pid)%rdt)%leaves(m)%rank == 0 .and. procs(pid)%rrank == 0) then
                        pc = emit(OP_MOVX, procs(pid)%xrl(m), procs(pid)%rl_store(m), &
                                  bank_of(dtypes(procs(pid)%rdt)%leaves(m)%ty), 0, 0, at_line, at_col)
                    else
                        pc = emit(OP_AMOVE, procs(pid)%xrl(m), procs(pid)%rl_store(m), 0, 0, 0, at_line, at_col)
                    end if
                end do
            else if (procs(pid)%rrank == 0 .and. .not. procs(pid)%rptr_scalar) then
                pc = emit(OP_MOVX, procs(pid)%xrstore, procs(pid)%rstore, bank_of(procs(pid)%rty), 0, 0, at_line, at_col)
            else
                pc = emit(OP_AMOVE, procs(pid)%xrstore, procs(pid)%rstore, 0, 0, 0, at_line, at_col)
            end if
        end if
        do i = 1, procs(pid)%nd
            if (procs(pid)%drank(i) == 0) then
                if (procs(pid)%dintent(i) /= INTENT_IN) &
                    pc = emit(OP_MOVX, procs(pid)%xstore(i), procs(pid)%dstore(i), bank_of(procs(pid)%dty(i)), 0, 0, &
                              at_line, at_col)
            else
                pc = emit(OP_AMOVE, procs(pid)%xstore(i), procs(pid)%dstore(i), 0, 0, 0, at_line, at_col)
            end if
        end do
        pc = emit(OP_FRAME_RESTORE, 0, procs(pid)%frame, 0, 0, 0, at_line, at_col)
    end subroutine frame_epilogue

    module subroutine close_frame(pid)
        integer, value :: pid
        integer :: fid
        fid = procs(pid)%frame
        prog%frames(fid)%ihi = prog%ni
        prog%frames(fid)%rhi = prog%nr
        prog%frames(fid)%lhi = prog%nl
        prog%frames(fid)%chi = prog%ncs
        prog%frames(fid)%zhi = prog%nz
        prog%frames(fid)%ahi = prog%narr
    end subroutine close_frame

    !> Rank of a reference to function pid: an elemental function has the rank
    !> of its array arguments.
    module recursive integer function user_call_rank(n, pid) result(r)
        integer, value :: n, pid
        integer :: i, k
        if (.not. procs(pid)%elemental) then
            r = procs(pid)%rrank
            return
        end if
        r = 0
        do i = 1, nkids(n)
            k = kid(n, i)
            if (nodes(k)%kind == N_KWARG) k = nodes(k)%a
            r = conform_rank(r, rank_of(k), n)
        end do
    end function user_call_rank

    !> Call of function pid at node n.
    module recursive function gen_user_call(n, pid) result(v)
        integer, value :: n, pid
        type(val_t) :: v
        integer :: nd, i, k, pc, t, mark, id6, jf6, jg, jp, jq, cons
        logical :: want_ptr
        type(val_t) :: v6
        type(subs_t) :: ss_unused
        integer, allocatable :: actual(:), how(:), idx_of(:), cond(:), tg(:)
        type(val_t), allocatable :: vals(:)
        character(len=63), allocatable :: dn(:)
        character(:), allocatable :: fname, dname
        call locate(n)
        ! (For this call, not for calls in its arguments.)
        want_ptr = ptr_result_array
        ptr_result_array = .false.
        fname = procs(pid)%name
        if (procs(pid)%is_sub) call error('"'//fname//'" is a subroutine; call it with CALL')
        if (const_mode) call error('function "'//fname//'" cannot be used in a constant expression')
        call check_external_type(n, pid)
        call check_external_interface(n, pid)
        if (in_pure() .and. .not. procs(pid)%pure) &
            call error('"'//fname//'" is not pure, so '//unit_name()//' cannot call it')
        if (in_simple() .and. .not. procs(pid)%simple) &
            call error('"'//fname//'" is not simple, so '//unit_name()//' cannot call it')
        if (concurrent_depth > 0 .and. .not. procs(pid)%pure) &
            call error('"'//fname//'" is not pure, so a DO CONCURRENT construct cannot call it')
        ! (A dummy without INTENT here is one the function may change.)
        if (any(procs(pid)%dintent(1:procs(pid)%nd) == INTENT_OUT .or. &
                procs(pid)%dintent(1:procs(pid)%nd) == INTENT_INOUT .or. &
                procs(pid)%dintent(1:procs(pid)%nd) == 0)) then
            ! The function changes an argument: its arguments are passed as a
            ! subroutine's are, copied back after the call.
            if (procs(pid)%elemental .and. cur_loop /= 0 .and. user_call_rank(n, pid) > 0) then
                ! (An element of an elemental call with arrays.)
                v = elemental_changing_call(n, pid)
                return
            end if
            call gen_sub_call(n, pid)
        else
            nd = procs(pid)%nd
            allocate (actual(nd), vals(nd), dn(nd), how(nd), idx_of(nd), cond(nd), tg(nd))
            idx_of = 0
            tg = 0
            mark = ncopyback
            call expand_actuals(n, pid, actual)
            how = 0
            ! (cond and jg as in gen_sub_call: an unallocated actual of an
            ! OPTIONAL dummy makes it absent.)
            cond = 0
            jg = 0
            do i = 1, nd
                if (jg /= 0) call patch_target(jg, prog%nc + 1)
                jg = 0
                k = actual(i)
                dname = procs(pid)%dname(i)%s
                if (k == 0) then
                    if (.not. procs(pid)%dopt(i)) &
                        call error_at(n, 'function "'//fname//'" requires the argument "'//dname//'"')
                    how(i) = -1
                    cycle
                end if
                if (optional_element(k, pid, i)) then
                    ! (Its element, in the element loop, given below.)
                    how(i) = -6
                    vals(i) = val_t(0, procs(pid)%dty(i))
                    cycle
                end if
                call check_any_array_actual(k, pid, i)
                if (passes_optional(k, pid, i)) then
                    how(i) = -2
                    vals(i) = val_t(passed_store(k), procs(pid)%dty(i))
                    if (syms(lookup(nodes(k)%name))%ty /= procs(pid)%dty(i) .and. .not. any_array_dummy(pid, i)) &
                        call error_at(k, 'argument "'//dname//'" of "'//fname//'" must be '// &
                                      type_name(procs(pid)%dty(i))//', not '//type_name(syms(lookup(nodes(k)%name))%ty))
                    cycle
                end if
                cond(i) = present_actual(k, pid, i)
                if (cond(i) /= 0) jg = emit(OP_JMPF, 0, cond(i), 0, 0, 0, at_line, at_col)
                if (procs(pid)%dtarget(i)) then
                    ! A scalar TARGET dummy: associated with the actual's
                    ! storage (kind in vals(i)%slot, as in gen_sub_call).
                    how(i) = -8
                    call target_actual(k, pid, i, 'function "'//fname//'"', t, tg(i), idx_of(i))
                    vals(i) = val_t(t, procs(pid)%dty(i))
                    cycle
                end if
                if ((procs(pid)%dalloc(i) .and. procs(pid)%drank(i) > 0) .or. procs(pid)%dpointer(i)) then
                    how(i) = -3
                    vals(i) = val_t(alloc_actual(k, pid, i, 'function "'//fname//'"'), procs(pid)%dty(i))
                    cycle
                end if
                if (procs(pid)%dtarget_arr(i)) then
                    ! (A TARGET dummy array: sharing the actual's storage when
                    ! it can, as in gen_sub_call.)
                    t = shared_actual(k, pid, i, ss_unused)
                    if (t > 0) then
                        vals(i) = val_t(t, procs(pid)%dty(i))
                        cycle
                    end if
                end if
                if (procs(pid)%dassumed_rank(i)) then
                    vals(i) = assumed_rank_actual(k)
                else if (procs(pid)%drank(i) == 0) then
                    if (.not. procs(pid)%elemental .and. rank_of(k) > 0) &
                        call error_at(k, 'argument "'//dname//'" of "'//fname//'" must be a scalar')
                    t = plain_scalar_actual(k, procs(pid)%dty(i))
                    ! (Not a deferred-length component of a structure, passed as a leaf.)
                    if (procs(pid)%ddefer(i) .and. index(dname, '%') == 0) then
                        ! An ALLOCATABLE CHARACTER scalar (deferred length): the
                        ! actual argument must be one too.
                        t = 0
                        if (nodes(k)%kind == N_NAME) t = lookup(nodes(k)%name)
                        if (t > 0) then
                            if (.not. syms(t)%cdeferred .or. syms(t)%rank /= 0 .or. syms(t)%proc /= 0) t = 0
                        end if
                        if (t == 0) call error_at(k, 'argument "'//dname//'" of "'//fname//'" is an '// &
                                                  'ALLOCATABLE CHARACTER scalar of deferred length, so it must '// &
                                                  'be such a variable')
                    end if
                    if (t > 0) then
                        ! Its value and whether it is defined: an undefined
                        ! one is an error only where the function uses it.
                        how(i) = -5
                        vals(i) = val_t(syms(t)%slot, syms(t)%ty)
                    else if (deferred_element(k, pid, i, t)) then
                        ! (An element of a deferred-length CHARACTER leaf:
                        ! its value and whether it is allocated.)
                        how(i) = -7
                        idx_of(i) = gen_index(k, t)
                        vals(i) = val_t(syms(t)%arr, syms(t)%ty)
                    else
                        vals(i) = gen_expr(k)
                    end if
                else if (complex_real_actual(k, pid, i) > 0) then
                    ! (--complex-as-real) A COMPLEX array as a REAL one, or the reverse.
                    vals(i) = val_t(complex_real_temp(k, complex_real_actual(k, pid, i), pid, i, .false.), &
                                    procs(pid)%dty(i))
                else if (procs(pid)%dshape(i) /= 0) then
                    ! Sequence association: any array, or an array element to start from.
                    if (rank_of(k) == 0 .and. procs(pid)%dty(i) == TY_STR .and. .not. array_element(k)) then
                        ! A CHARACTER scalar for a CHARACTER array (F2018
                        ! 15.5.2.4, 15.5.2.11): an array of one element.
                        cons = new_node(N_ARRAY_CONS, nodes(k)%line, nodes(k)%col)
                        call add_kid(cons, k)
                        vals(i) = gen_array(cons, TY_NONE)
                    else if (rank_of(k) == 0) then
                        how(i) = -4
                        vals(i) = val_t(element_start(k, idx_of(i)), 0)
                        vals(i)%ty = syms(lookup(nodes(k)%name))%ty
                    else
                        vals(i) = gen_array(k, TY_NONE)
                    end if
                else
                    if (is_assumed_rank_name(k)) call error_at(k, 'an assumed-rank array can only be passed to '// &
                                                                 'an assumed-rank dummy; use SELECT RANK')
                    if (rank_of(k) /= procs(pid)%drank(i)) &
                        call error_at(k, 'argument "'//dname//'" of "'//fname//'" must be an array of rank '// &
                                      int_str(int(procs(pid)%drank(i), kind=i8)))
                    vals(i) = gen_array(k, TY_NONE)
                end if
                if (vals(i)%ty /= procs(pid)%dty(i) .and. .not. any_array_dummy(pid, i)) &
                    call error_at(k, 'argument "'//dname//'" of "'//fname//'" must be '//type_name(procs(pid)%dty(i))// &
                                  ', not '//type_name(vals(i)%ty))
            end do
            if (jg /= 0) call patch_target(jg, prog%nc + 1)
            call locate(n)
            do i = 1, nd
                jp = 0
                if (cond(i) /= 0) jp = emit(OP_JMPF, 0, cond(i), 0, 0, 0, at_line, at_col)
                if (how(i) == -1) then
                    call pass_absent(pid, i)
                else if (how(i) == -2) then
                    call pass_optional(pid, i, actual(i))
                else if (how(i) == -3) then
                    call pass_present(pid, i)
                    pc = emit(OP_AMOVE, procs(pid)%xstore(i), vals(i)%slot, 0, 0, 0, at_line, at_col)
                    ! (A POINTER actual stays associated with the same target
                    ! during the call: see gen_sub_call.)
                    if (procs(pid)%dpointer(i)) &
                        pc = emit(OP_PASSOC, vals(i)%slot, procs(pid)%xstore(i), 0, 0, 0, at_line, at_col)
                else if (how(i) == -4) then
                    call pass_present(pid, i)
                    pc = emit(OP_BIND_AT, procs(pid)%xstore(i), vals(i)%slot, idx_of(i), 0, 0, at_line, at_col)
                else if (how(i) == -6) then
                    ! An element of an OPTIONAL array of the caller: present
                    ! when the array is.
                    id6 = lookup(nodes(actual(i))%name)
                    pc = emit(OP_MOVL, procs(pid)%xpres(i), syms(id6)%pres, 0, 0, 0, at_line, at_col)
                    jf6 = emit(OP_JMPF, 0, syms(id6)%pres, 0, 0, 0, at_line, at_col)
                    ! (The element at the loop's index: the array is not one of
                    ! the loop's leaves, since it may be absent.)
                    v6 = temp(syms(id6)%ty)
                    pc = emit(OP_ALOAD, v6%slot, syms(id6)%arr, cur_idx, 0, 0, at_line, at_col)
                    call locate(n)
                    if (v6%ty /= procs(pid)%dty(i)) &
                        call error_at(actual(i), 'argument "'//procs(pid)%dname(i)%s//'" of "'//fname//'" must be '// &
                                      type_name(procs(pid)%dty(i))//', not '//type_name(v6%ty))
                    pc = emit(mov_op(v6%ty), procs(pid)%xstore(i), v6%slot, 0, 0, 0, at_line, at_col)
                    call patch_target(jf6, prog%nc + 1)
                else if (how(i) == -5) then
                    call pass_present(pid, i)
                    pc = emit(OP_MOVX, procs(pid)%xstore(i), vals(i)%slot, bank_of(vals(i)%ty), 0, 0, at_line, at_col)
                else if (how(i) == -7) then
                    call pass_present(pid, i)
                    pc = emit(OP_ALOADX, procs(pid)%xstore(i), vals(i)%slot, idx_of(i), 0, 0, at_line, at_col)
                else if (how(i) == -8) then
                    call pass_present(pid, i)
                    call pass_target(pid, i, vals(i)%slot, tg(i), idx_of(i))
                else
                    call pass_present(pid, i)
                    if (procs(pid)%drank(i) == 0) then
                        pc = emit(mov_op(vals(i)%ty), procs(pid)%xstore(i), vals(i)%slot, 0, 0, 0, at_line, at_col)
                    else
                        pc = emit(OP_BIND, procs(pid)%xstore(i), vals(i)%slot, 0, 0, 0, at_line, at_col)
                    end if
                end if
                if (jp /= 0) then
                    ! (Not allocated: absent.)
                    jq = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
                    call patch_target(jp, prog%nc + 1)
                    call pass_absent(pid, i)
                    call patch_target(jq, prog%nc + 1)
                end if
            end do
            call emit_call(n, pid, actual)
            call add_edge(cur_proc, pid)
            do i = 1, nd
                jp = 0
                if (cond(i) /= 0) jp = emit(OP_JMPF, 0, cond(i), 0, 0, 0, at_line, at_col)
                if (how(i) == -3) pc = emit(OP_AMOVE, vals(i)%slot, procs(pid)%xstore(i), 0, 0, 0, at_line, at_col)
                if (how(i) == -4) pc = emit(OP_UNBIND_AT, procs(pid)%xstore(i), vals(i)%slot, 0, 0, 0, at_line, at_col)
                if (jp /= 0) call patch_target(jp, prog%nc + 1)
            end do
            call finish_copies(mark)
        end if
        if (procs(pid)%rty == TY_DT .and. procs(pid)%rrank > 0) then
            last_hidden = hidden_struct(procs(pid)%rdt, procs(pid)%rrank)
            do i = 1, dtypes(procs(pid)%rdt)%nleaf
                t = lookup(last_hidden//'%'//dtypes(procs(pid)%rdt)%leaves(i)%path)
                pc = emit(OP_AMOVE, syms(t)%arr, procs(pid)%xrl(i), 0, 0, 0, at_line, at_col)
            end do
            v = val_t(0, TY_DT)
        else if (procs(pid)%rty == TY_DT) then
            last_hidden = hidden_struct(procs(pid)%rdt)
            if (nfinals_total > 0) then
                if (fin_static(procs(pid)%rdt)) call pend_result(last_hidden, procs(pid)%rdt)
            end if
            do i = 1, dtypes(procs(pid)%rdt)%nleaf
                t = lookup(last_hidden//'%'//dtypes(procs(pid)%rdt)%leaves(i)%path)
                ! (A deferred-length CHARACTER component of the elements of an
                ! array component is an array of boxes.)
                if (dtypes(procs(pid)%rdt)%leaves(i)%deferred .and. syms(t)%rank == 0) then
                    pc = emit(OP_MOVX, syms(t)%slot, procs(pid)%xrl(i), BANK_CHAR, 0, 0, at_line, at_col)
                else if (syms(t)%rank == 0) then
                    pc = emit(mov_op(syms(t)%ty), syms(t)%slot, procs(pid)%xrl(i), 0, 0, 0, at_line, at_col)
                else if (dtypes(procs(pid)%rdt)%leaves(i)%alloc .or. dtypes(procs(pid)%rdt)%leaves(i)%pointer) then
                    pc = emit(OP_AMOVE, syms(t)%arr, procs(pid)%xrl(i), 0, 0, 0, at_line, at_col)
                else
                    ! (Elements the function left undefined, components of
                    ! a structure's array component that it did not assign,
                    ! stay undefined, as assignment of the structure keeps
                    ! them: k = 1.)
                    pc = emit(OP_TAKE, syms(t)%arr, procs(pid)%xrl(i), 0, 0, 1, at_line, at_col)
                end if
            end do
            v = val_t(0, TY_DT)
        else if (procs(pid)%rany .and. .not. procs(pid)%rany_ptr) then
            ! An ALLOCATABLE CLASS(*) result: its object, which the statement
            ! copies where it is kept, is freed after the statement.
            t = hidden_handle()
            pc = emit(OP_MOVI, syms(t)%slot, procs(pid)%xrstore, 0, 0, 0, at_line, at_col)
            call pend_result(syms(t)%name, -1)
            v = val_t(syms(t)%slot, TY_I8)
        else if (procs(pid)%ralloc_cls) then
            ! An ALLOCATABLE CLASS result: its object, which the statement
            ! copies where it is kept, is freed after the statement.
            t = hidden_handle()
            pc = emit(OP_MOVI, syms(t)%slot, procs(pid)%xrstore, 0, 0, 0, at_line, at_col)
            call pend_result(syms(t)%name, -1 - procs(pid)%rptr_dt)
            v = val_t(syms(t)%slot, TY_I8)
        else if (procs(pid)%rptr_scalar) then
            ! A scalar POINTER result: the pointer, taken into a hidden scalar
            ! pointer; for p => f(...) (want_ptr) the pointer itself,
            ! else its target's value, read as a scalar pointer's is (ival
            ! -1: element 1, an error when it is disassociated).
            t = new_temp_array(1, procs(pid)%rty)
            if (procs(pid)%rty == TY_STR) prog%arrays(t)%clen = procs(pid)%rptr_clen
            prog%arrays(t)%is_pointer = .true.
            ! (Its name in messages: pointer "f(...)" is not associated.)
            prog%arrays(t)%name = fname//'(...)'
            pc = emit(OP_TAKE, t, procs(pid)%xrstore, 0, 0, 1, at_line, at_col)
            if (want_ptr) then
                v = val_t(t, procs(pid)%rty)
            else
                v = gen_expr(pointer_ref(t, procs(pid)%rty))
            end if
        else if (procs(pid)%rrank == 0) then
            v = temp(procs(pid)%rty)
            pc = emit(mov_op(v%ty), v%slot, procs(pid)%xrstore, 0, 0, 0, at_line, at_col)
        else
            t = new_temp_array(procs(pid)%rrank, procs(pid)%rty)
            ! (A POINTER result's elements may be undefined: k = 1 keeps
            ! their record instead of requiring them.)
            pc = emit(OP_TAKE, t, procs(pid)%xrstore, 0, 0, merge(1, 0, procs(pid)%rpointer), at_line, at_col)
            v = val_t(t, procs(pid)%rty)
        end if
    end function gen_user_call

    !> Whether node n is a reference to a function with a scalar POINTER
    !> result of intrinsic type.
    module logical function scalar_pointer_call(n) result(yes)
        integer, value :: n
        integer :: fid
        yes = .false.
        if (nodes(n)%kind /= N_CALL) return
        fid = lookup(nodes(n)%name)
        if (fid == 0) return
        if (syms(fid)%proc <= 0) return
        yes = procs(syms(fid)%proc)%rptr_scalar
    end function scalar_pointer_call

    !> Elements 1 to count of whole array arr (a node naming a rank-1 array
    !> of type ty) set from the parts the last S_GNU_CLOCK computed, as
    !> gfortran's ETIME, LTIME, ITIME and the like give them.
    module recursive subroutine gnu_parts(arr, count, ty)
        integer, value :: arr, count, ty
        integer :: i, id, pc, hid, nm, el, one
        type(val_t) :: v
        call locate(arr)
        if (nodes(arr)%kind /= N_NAME) call error('this argument must be a whole array')
        id = variable(nodes(arr)%name)
        if (syms(id)%rank /= 1) call error('"'//nodes(arr)%name//'" must be an array of rank 1')
        if ((is_real(ty) .neqv. is_real(syms(id)%ty)) .or. (is_int(ty) .neqv. is_int(syms(id)%ty))) &
            call error('"'//nodes(arr)%name//'" must be '//trim(merge('REAL   ', 'INTEGER', is_real(ty))))
        do i = 1, count
            v = temp(ty)
            pc = emit(OP_CALL_INTRINSIC, v%slot, 0, i, S_GNU_PART, merge(4, 0, is_real(ty)), at_line, at_col)
            nhidden = nhidden + 1
            hid = add_symbol('$g'//int_str(int(nhidden, kind=i8)), ty, v%slot, .false.)
            nm = new_node(N_NAME, nodes(arr)%line, nodes(arr)%col)
            nodes(nm)%name = syms(hid)%name
            el = new_node(N_CALL, nodes(arr)%line, nodes(arr)%col)
            nodes(el)%name = nodes(arr)%name
            one = new_node(N_INT, nodes(arr)%line, nodes(arr)%col)
            nodes(one)%name = int_str(int(i, kind=i8))
            nodes(one)%ival = i
            call add_kid(el, one)
            call emit_assignment(el, nm)
        end do
    end subroutine gnu_parts

    !> f(...) with a scalar POINTER result, as a variable (F2008): the call
    !> now, its pointer kept in a hidden scalar pointer; the result is a
    !> reference to that pointer's target, which a statement may define
    !> (f(...) = x, an actual argument the procedure changes).
    module recursive integer function pointer_result_target(n) result(ref)
        integer, value :: n
        type(val_t) :: av
        integer :: fid
        fid = lookup(nodes(n)%name)
        ptr_result_array = .true.
        av = gen_expr(n)
        ptr_result_array = .false.
        ref = pointer_ref(av%slot, procs(syms(fid)%proc)%rty)
    end function pointer_result_target

    !> A reference to the target of scalar pointer array t (rank 1) of type
    !> ty, through a hidden scalar pointer: its element 1 (ival -1, as deref
    !> writes a scalar pointer), an error when it is disassociated.
    integer function pointer_ref(t, ty) result(ref)
        integer, value :: t, ty
        integer :: hid, one
        nhidden = nhidden + 1
        hid = add_symbol('$p'//int_str(int(nhidden, kind=i8)), ty, 0, .false.)
        syms(hid)%rank = 1
        syms(hid)%arr = t
        syms(hid)%is_pointer = .true.
        syms(hid)%ptr_scalar = .true.
        ref = new_node(N_CALL, at_line, at_col)
        nodes(ref)%name = syms(hid)%name
        nodes(ref)%ival = -1
        one = new_node(N_INT, at_line, at_col)
        nodes(one)%name = '1'
        nodes(one)%ival = 1
        call add_kid(ref, one)
    end function pointer_ref

    !> An array element k = a(i, j) passed to an explicit-shape or assumed-size
    !> dummy: the array, with the element's 0-based index in slot idx.
    module recursive integer function element_start(k, idx) result(arr)
        integer, value :: k
        integer, intent(out) :: idx
        integer :: id
        call locate(k)
        id = 0
        if (nodes(k)%kind == N_CALL) id = lookup(nodes(k)%name)
        if (id == 0) call error('an array dummy argument needs an array or an array element')
        if (syms(id)%rank == 0 .or. syms(id)%proc > 0) &
            call error('an array dummy argument needs an array or an array element')
        idx = gen_index(k, id)
        arr = syms(id)%arr
    end function element_start

    !> Whether actual argument k is an element of an array, which an array
    !> dummy takes as the start of its storage.
    logical function array_element(k) result(yes)
        integer, value :: k
        integer :: eid
        yes = .false.
        if (nodes(k)%kind /= N_CALL) return
        eid = lookup(nodes(k)%name)
        if (eid == 0) return
        yes = syms(eid)%rank > 0 .and. syms(eid)%proc <= 0 .and. nodes(k)%ival /= -1
    end function array_element

    !> Whether actual argument k is a variable that a call may define.
    module logical function definable_actual(k) result(yes)
        integer, value :: k
        integer :: id
        yes = .false.
        if (nodes(k)%kind /= N_NAME .and. nodes(k)%kind /= N_CALL) return
        id = lookup(nodes(k)%name)
        if (id == 0) then
            yes = nodes(k)%kind == N_NAME .and. .not. scopes(cur_scope)%implicit_none
            return
        end if
        if (syms(id)%proc > 0 .or. syms(id)%is_param .or. syms(id)%intent_in .or. syms(id)%active_do) return
        if (syms(id)%is_type .or. syms(id)%ty == TY_NONE) return
        if (nodes(k)%kind == N_CALL .and. syms(id)%rank == 0) return
        if (syms(id)%is_global .and. in_pure()) return
        yes = .true.
    end function definable_actual

    !> The array passed to ALLOCATABLE dummy i of pid: an ALLOCATABLE array
    !> variable (or component) of the same type and rank. Its descriptor is
    !> moved to the dummy for the call and back afterwards.
    !> Whether k designates an ALLOCATABLE scalar of derived type: a variable
    !> or a component; poly, whether it is polymorphic (CLASS).
    module recursive logical function alloc_dt_actual(k, poly) result(yes)
        integer, value :: k
        logical, intent(out) :: poly
        type(sref_t) :: parent
        logical :: found
        integer :: id, c, dt, h, m, p
        character(:), allocatable :: nm
        yes = .false.
        poly = .false.
        id = alloc_handle_of(k)
        if (id /= 0) then
            yes = .true.
            poly = syms(id)%is_class
            return
        end if
        ! A component already made its leaf, x%c (maybe x%c's heap object):
        ! the leaf of x's type.
        h = k
        if (nodes(k)%kind == N_CALL .and. (nodes(k)%ival == -2 .or. nodes(k)%ival == -3)) h = kid(k, 1)
        if (nodes(h)%kind == N_CALL .and. index(nodes(h)%name, '$heap#') == 1) then
            ! A component of an object in a heap, $heap#t%c(handle) (as
            ! node%left of an ALLOCATABLE or CLASS dummy node is).
            nm = nodes(h)%name
            p = index(nm, '%')
            if (p == 0) return
            id = lookup(nm(:p - 1))
            if (id == 0) return
            do dt = 1, ndtypes
                if (dtypes(dt)%root /= dtypes(syms(id)%dt)%root) cycle
                do m = 1, dtypes(dt)%nleaf
                    if (dtypes(dt)%leaves(m)%path /= nm(p + 1:)) cycle
                    yes = dtypes(dt)%leaves(m)%owned .and. dtypes(dt)%leaves(m)%ptr_dt /= 0
                    poly = dtypes(dt)%leaves(m)%is_class
                    return
                end do
            end do
            return
        end if
        ! (Or the element of a pointer to it: a component of a TARGET
        ! structure dummy.)
        if (nodes(h)%kind == N_NAME .or. (nodes(h)%kind == N_CALL .and. nodes(h)%ival == -1)) then
            nm = handle_owner(nodes(h)%name)
            p = index(nm, '%')
            if (p == 0) return
            id = lookup(nm(:p - 1))
            if (id == 0) return
            if (syms(id)%dt == 0 .or. syms(id)%rank /= 0 .or. syms(id)%ptr_dt /= 0) return
            dt = syms(id)%dt
            do m = 1, dtypes(dt)%nleaf
                if (dtypes(dt)%leaves(m)%path /= nm(p + 1:)) cycle
                yes = dtypes(dt)%leaves(m)%owned .and. dtypes(dt)%leaves(m)%ptr_dt /= 0
                poly = dtypes(dt)%leaves(m)%is_class
                return
            end do
            return
        end if
        if (nodes(k)%kind /= N_COMPONENT .or. nkids(k) /= 0) return
        call resolve(nodes(k)%a, parent, found)
        if (.not. found .or. parent%dt == 0) return
        dt = parent%dt
        do c = 1, dtypes(dt)%ncomp
            if (dtypes(dt)%comps(c)%name /= nodes(k)%name) cycle
            if (dtypes(dt)%comps(c)%ptr_dt == 0) return
            yes = dtypes(dt)%leaves(dtypes(dt)%comps(c)%leaf0)%owned
            poly = dtypes(dt)%leaves(dtypes(dt)%comps(c)%leaf0)%is_class
            return
        end do
    end function alloc_dt_actual

    module integer function alloc_actual(k, pid, i, what) result(arr)
        integer, value :: k, pid, i
        character(*), intent(in) :: what
        integer :: id
        call locate(k)
        id = 0
        if (procs(pid)%dpointer(i)) then
            id = pointer_of(k)
            if (id == 0 .and. procs(pid)%dintent(i) == INTENT_IN) then
                arr = target_for_pointer(k, pid, i)
                if (arr /= 0) return
            end if
            if (id == 0) call error('argument "'//procs(pid)%dname(i)%s//'" of '//what//' is a POINTER, so it '// &
                                    'must be a pointer')
            if (syms(id)%ptr_scalar .neqv. procs(pid)%dptr_scalar(i)) &
                call error('argument "'//procs(pid)%dname(i)%s//'" of '//what//' must be a pointer of rank '// &
                           int_str(int(merge(0, procs(pid)%drank(i), procs(pid)%dptr_scalar(i)), kind=i8)))
        end if
        if (nodes(k)%kind == N_NAME .and. id == 0) id = lookup(nodes(k)%name)
        ! (An ALLOCATABLE scalar, its use already made a use of its element.)
        if (nodes(k)%kind == N_CALL .and. nodes(k)%ival == -1 .and. id == 0) id = lookup(nodes(k)%name)
        if (id == 0) call alloc_error()
        if (procs(pid)%dalloc(i) .and. (syms(id)%alloc_scalar .neqv. procs(pid)%dalloc_scalar(i))) then
            if (procs(pid)%dalloc_scalar(i)) call error('argument "'//procs(pid)%dname(i)%s//'" of '//what// &
                                                        ' is an ALLOCATABLE scalar, so it must be an ALLOCATABLE scalar variable')
            call alloc_error()
        end if
        if (.not. (syms(id)%is_alloc .or. syms(id)%is_pointer) .or. syms(id)%rank == 0 .or. syms(id)%proc > 0) &
            call alloc_error()
        if (syms(id)%is_pointer .neqv. procs(pid)%dpointer(i)) call alloc_error()
        if (syms(id)%ty /= procs(pid)%dty(i)) &
            call error('argument "'//procs(pid)%dname(i)%s//'" of '//what//' must be '// &
                       type_name(procs(pid)%dty(i))//', not '//type_name(syms(id)%ty))
        if (syms(id)%rank /= procs(pid)%drank(i)) &
            call error('argument "'//procs(pid)%dname(i)%s//'" of '//what//' must be an array of rank '// &
                       int_str(int(procs(pid)%drank(i), kind=i8)))
        ! (Not for a dummy without INTENT: an INTENT(IN) argument may be passed
        ! to one that the procedure does not redefine, as M_list's locate
        ! is given self%key.)
        if (procs(pid)%dintent(i) /= INTENT_IN .and. procs(pid)%dintent(i) /= 0) call check_not_intent_in(id, association=.true.)
        arr = syms(id)%arr
    contains
        !> An INTENT(IN) POINTER dummy array may be given a target that is not
        !> a pointer (F2008 12.5.2.7): an array that is a TARGET or a pointer,
        !> or a section of one, of the dummy's type and rank. The dummy is then
        !> associated with it: a hidden pointer to it is passed (0 for another
        !> actual).
        integer function target_for_pointer(k, pid, i) result(t)
            integer, value :: k, pid, i
            integer :: vid, pc
            type(subs_t) :: ss
            t = 0
            if (procs(pid)%dptr_scalar(i)) return
            if (nodes(k)%kind /= N_NAME .and. nodes(k)%kind /= N_CALL) return
            if (nodes(k)%kind == N_CALL .and. nodes(k)%ival == -1) return
            vid = lookup(nodes(k)%name)
            if (vid == 0) return
            if (syms(vid)%proc /= 0 .or. syms(vid)%is_param .or. syms(vid)%arr <= 0 .or. syms(vid)%rank == 0) return
            if (.not. (syms(vid)%is_target .or. syms(vid)%is_pointer)) return
            if (syms(vid)%ty /= procs(pid)%dty(i) .or. syms(vid)%ty == TY_DT) return
            if (rank_of(k) /= procs(pid)%drank(i)) return
            t = new_temp_array(procs(pid)%drank(i), syms(vid)%ty)
            prog%arrays(t)%clen = prog%arrays(syms(vid)%arr)%clen
            call locate(k)
            if (nodes(k)%kind == N_NAME) then
                pc = emit(OP_PASSOC, t, syms(vid)%arr, 0, 0, 0, at_line, at_col)
            else
                ss = eval_subscripts(k, vid)
                call locate(k)
                call emit_section(syms(vid)%arr, ss)
                pc = emit(OP_PASSOC_SEC, t, 0, 0, 0, 0, at_line, at_col)
            end if
        end function target_for_pointer

        subroutine alloc_error()
            call error('argument "'//procs(pid)%dname(i)%s//'" of '//what//' is ALLOCATABLE, so it must be an '// &
                       'ALLOCATABLE array variable')
        end subroutine alloc_error
    end function alloc_actual

    !> The CALL of pid for call node n (actual: the expanded actual arguments):
    !> through a dispatch table for a type-bound call on a polymorphic object.
    module recursive subroutine emit_call(n, pid, actual)
        integer, value :: n, pid
        integer, intent(in) :: actual(:)
        integer :: pc, d, t, h, odt
        type(val_t) :: tid
        if (procs(pid)%missing) then
            ! A C function, BIND(C): an error only if the call is reached
            ! (sfort calls no C functions), so the rest of the program runs.
            if (procs(pid)%node /= 0) then
                if (iand(nodes(procs(pid)%node)%ival, int(FN_BIND, kind=i8)) /= 0) then
                    call locate(n)
                    pc = emit(OP_FAIL_MSG, 0, new_slot(BANK_CHAR, '', .true., sval='"'//procs(pid)%name// &
                              '" is a C function (BIND(C)), which sfort cannot call'), 0, 0, 0, at_line, at_col)
                    return
                end if
            end if
            call error_at(n, '"'//procs(pid)%name//'" has an interface, but the program does not define it (no '// &
                          'external procedure of that name)')
        end if
        if (nodes(n)%branches > 0) then
            d = nodes(n)%branches
            if (dispatches(d)%pass == 0) then
                h = dt_handle(dispatches(d)%obj, odt)
            else
                h = actual(procs(pid)%ofirst(dispatches(d)%pass))
            end if
            t = new_node(N_CALL, at_line, at_col)
            nodes(t)%name = tid_name(dispatches(d)%dt)
            call add_kid(t, h)
            tid = gen_expr(t)
            call locate(n)
            pc = emit(OP_DISPATCH, 0, dispatches(d)%table, tid%slot, 0, 0, at_line, at_col)
            return
        end if
        if (nodes(n)%branches == -5) then
            ! Through a procedure pointer component (its value is node c).
            tid = gen_expr(nodes(n)%c)
            call locate(n)
            d = new_string('a procedure pointer component is called but is not associated with a procedure')
            pc = emit(OP_CALLP, 0, tid%slot, ptab_of(pid), d, 0, at_line, at_col)
            return
        end if
        if (nodes(n)%kind == N_CALL .or. (nodes(n)%kind == N_CALL_STMT .and. nodes(n)%a == 0)) then
            h = lookup(nodes(n)%name)
            if (h > 0) then
                if (syms(h)%pslot > 0) then
                    ! Through a procedure dummy or pointer.
                    d = new_string('procedure "'//nodes(n)%name//'" is called but is not associated with a procedure')
                    pc = emit(OP_CALLP, 0, syms(h)%pslot, ptab_of(pid), d, 0, at_line, at_col)
                    return
                end if
            end if
        end if
        if (procs(pid)%abstract_iface) call error('"'//procs(pid)%name//'" is an abstract interface, not a procedure')
        pc = emit(OP_CALL, 0, procs(pid)%entry, 0, 0, 0, at_line, at_col)
        if (procs(pid)%entry == 0) then
            if (procs(pid)%npending == size(procs(pid)%pending)) call grow_pending(pid)
            procs(pid)%npending = procs(pid)%npending + 1
            procs(pid)%pending(procs(pid)%npending) = pc
        end if
    end subroutine emit_call

    !> The dispatch tables, once every procedure is compiled: for each type
    !> that extends the declared one, its procedure for the binding (through a
    !> stub when that is not the declared type's procedure).
    module subroutine build_dispatch()
        integer :: d, t, b, id, pid, base
        type(dtab_t), allocatable :: tmp(:)
        ! The arrays of each hierarchy, for copies of objects; roots and counts.
        allocate (prog%type_root(max(ndtypes, 1)), prog%root_count(max(ndtypes, 1)), &
                  prog%type_parent(max(ndtypes, 1)))
        prog%root_count = 0
        prog%type_parent = 0
        do t = 1, ndtypes
            prog%type_root(t) = dtypes(t)%root
            prog%type_parent(t) = dtypes(t)%parent
            prog%root_count(t) = dtypes(t)%heap_count
        end do
        allocate (prog%hier(max(ndtypes, 1)))
        do t = 1, ndtypes
            if (dtypes(t)%ncols > 0) then
                prog%hier(t)%v = dtypes(t)%cols(1:dtypes(t)%ncols)
            else
                allocate (prog%hier(t)%v(0))
            end if
        end do
        ! (The names of the types, for messages: of dynamic types, and of
        ! the components of objects in heaps.)
        allocate (prog%type_names(ndtypes))
        do t = 1, ndtypes
            prog%type_names(t)%s = dt_name(t)
        end do
        if (ndispatch == 0) return
        do d = 1, ndispatch
            base = dispatches(d)%base
            allocate (prog%dtabs(dispatches(d)%table)%pc(ndtypes))
            prog%dtabs(dispatches(d)%table)%pc = 0
            prog%dtabs(dispatches(d)%table)%what = 'binding "'//dispatches(d)%binding//'" of '// &
                                                   dt_name(dispatches(d)%dt)
            do t = 1, ndtypes
                if (.not. extends_type(t, dispatches(d)%dt)) cycle
                if (dtypes(t)%abstract) cycle
                b = find_binding(t, dispatches(d)%binding)
                if (b == 0) cycle
                if (dtypes(t)%binds(b)%deferred) cycle
                id = find_in_scope(dtypes(t)%binds(b)%scope, dtypes(t)%binds(b)%proc)
                if (id == 0) cycle
                pid = syms(id)%proc
                if (pid == 0) cycle
                if (pid == base) then
                    prog%dtabs(dispatches(d)%table)%pc(t) = procs(base)%entry
                else
                    prog%dtabs(dispatches(d)%table)%pc(t) = stub(base, pid)
                end if
            end do
        end do
        if (allocated(tmp)) continue
    end subroutine build_dispatch

    !> The tables for calls through procedure dummies and pointers: for each
    !> interface, the entry of each procedure that may be called through it
    !> (its own, or a stub that moves the arguments).
    module subroutine build_ptabs()
        integer :: t, k, tp
        if (nptab == 0) return
        allocate (prog%ptabs(nptab))
        do t = 1, nptab
            allocate (prog%ptabs(t)%pc(max(nprocs, 1)))
            prog%ptabs(t)%pc = 0
            if (procs(ptab_iface(t))%made_iface) then
                prog%ptabs(t)%what = 'the procedure passed as "'//procs(ptab_iface(t))%rname// &
                                     '" does not match the arguments of this call'
            else
                prog%ptabs(t)%what = 'the procedure called through interface "'//procs(ptab_iface(t))%name// &
                                     '" does not have its interface'
            end if
            do k = 1, nptarget
                tp = ptargets(k)
                if (.not. same_interface(ptab_iface(t), tp)) cycle
                if (tp == ptab_iface(t)) then
                    prog%ptabs(t)%pc(tp) = procs(tp)%entry
                else
                    prog%ptabs(t)%pc(tp) = stub(ptab_iface(t), tp)
                end if
            end do
        end do
    end subroutine build_ptabs

    !> Code that calls override pid with the arguments set for base (the
    !> same interface): the arguments are moved in, and the results out.
    module integer function stub(base, pid) result(entry)
        integer, value :: base, pid
        integer :: i, pc, m
        integer, allocatable :: tmp(:, :)
        type(val_t) :: zero
        do i = 1, nstubs
            if (stubs(1, i) == base .and. stubs(2, i) == pid) then
                entry = stubs(3, i)
                return
            end if
        end do
        call locate(procs(pid)%node)
        if (procs(base)%nd /= procs(pid)%nd .or. (procs(base)%is_sub .neqv. procs(pid)%is_sub)) &
            call error('"'//procs(pid)%name//'" overrides "'//procs(base)%name//'" but has a different interface')
        entry = prog%nc + 1
        zero = constant_int(0_i8, TY_I8)
        do i = 1, procs(pid)%nd
            if (procs(pid)%drank(i) == 0 .and. procs(base)%drank(i) > 0) then
                ! (An array element given through an interface made from a
                ! call, to a scalar dummy: the element, copied in and out.)
                pc = emit(OP_ALOADX, procs(pid)%xstore(i), procs(base)%xstore(i), zero%slot, 0, 0, at_line, at_col)
            else if (seq_dummy(base, i) .or. (procs(pid)%drank(i) > 0 .and. procs(base)%drank(i) > 0 .and. &
                                              procs(pid)%drank(i) /= procs(base)%drank(i))) then
                ! (To an array, of any rank: it starts at the element, or at
                ! the first element of an array of another rank, sequence
                ! association.)
                pc = emit(OP_BIND_AT, procs(pid)%xstore(i), procs(base)%xstore(i), zero%slot, 0, 0, at_line, at_col)
            else if (procs(pid)%drank(i) == 0) then
                pc = emit(OP_MOVX, procs(pid)%xstore(i), procs(base)%xstore(i), bank_of(procs(pid)%dty(i)), 0, 0, &
                          at_line, at_col)
            else
                pc = emit(OP_AMOVE, procs(pid)%xstore(i), procs(base)%xstore(i), 0, 0, 0, at_line, at_col)
            end if
            if (procs(pid)%dopt(i) .and. procs(base)%dopt(i)) &
                pc = emit(OP_MOVX, procs(pid)%xpres(i), procs(base)%xpres(i), BANK_LOGICAL, 0, 0, at_line, at_col)
        end do
        pc = emit(OP_CALL, 0, procs(pid)%entry, 0, 0, 0, at_line, at_col)
        do i = 1, procs(pid)%nd
            if (procs(pid)%drank(i) == 0 .and. procs(base)%drank(i) > 0) then
                if (procs(pid)%dintent(i) /= INTENT_IN) &
                    pc = emit(OP_ASTOREX, 0, procs(base)%xstore(i), zero%slot, procs(pid)%xstore(i), 0, at_line, at_col)
            else if (seq_dummy(base, i)) then
                pc = emit(OP_UNBIND_AT, procs(pid)%xstore(i), procs(base)%xstore(i), 0, 0, 0, at_line, at_col)
            else if (procs(pid)%drank(i) == 0) then
                if (procs(pid)%dintent(i) /= INTENT_IN) &
                    pc = emit(OP_MOVX, procs(base)%xstore(i), procs(pid)%xstore(i), bank_of(procs(pid)%dty(i)), 0, 0, &
                              at_line, at_col)
            else
                pc = emit(OP_AMOVE, procs(base)%xstore(i), procs(pid)%xstore(i), 0, 0, 0, at_line, at_col)
            end if
        end do
        if (.not. procs(pid)%is_sub) then
            if (procs(pid)%rty == TY_DT) then
                do m = 1, dtypes(procs(pid)%rdt)%nleaf
                    if (dtypes(procs(pid)%rdt)%leaves(m)%rank == 0 .and. procs(pid)%rrank == 0) then
                        pc = emit(OP_MOVX, procs(base)%xrl(m), procs(pid)%xrl(m), &
                                  bank_of(dtypes(procs(pid)%rdt)%leaves(m)%ty), 0, 0, at_line, at_col)
                    else
                        pc = emit(OP_AMOVE, procs(base)%xrl(m), procs(pid)%xrl(m), 0, 0, 0, at_line, at_col)
                    end if
                end do
            else if (procs(pid)%rrank == 0 .and. .not. procs(pid)%rptr_scalar) then
                pc = emit(OP_MOVX, procs(base)%xrstore, procs(pid)%xrstore, bank_of(procs(pid)%rty), 0, 0, at_line, at_col)
            else
                pc = emit(OP_AMOVE, procs(base)%xrstore, procs(pid)%xrstore, 0, 0, 0, at_line, at_col)
            end if
        end if
        pc = emit(OP_RET, 0, 0, 0, 0, 0, at_line, at_col)
        if (.not. allocated(stubs)) allocate (stubs(3, 16))
        if (nstubs == size(stubs, dim=2)) then
            allocate (tmp(3, 2*nstubs))
            tmp(:, 1:nstubs) = stubs(:, 1:nstubs)
            call move_alloc(tmp, stubs)
        end if
        nstubs = nstubs + 1
        stubs(:, nstubs) = [base, pid, entry]
    end function stub

    !> An absent OPTIONAL argument: its presence flag is false and the dummy
    !> is undefined (a scalar) or unallocated (an array).
    module subroutine pass_absent(pid, i)
        integer, value :: pid, i
        integer :: pc
        type(val_t) :: f
        f = logical_const(.false.)
        pc = emit(OP_MOVL, procs(pid)%xpres(i), f%slot, 0, 0, 0, at_line, at_col)
        if (procs(pid)%drank(i) == 0) then
            pc = emit(OP_UNDEF, 0, procs(pid)%xstore(i), bank_of(procs(pid)%dty(i)), 0, 0, at_line, at_col)
        else
            pc = emit(OP_AFREE, 0, procs(pid)%xstore(i), 0, 0, 0, at_line, at_col)
        end if
    end subroutine pass_absent

    module subroutine pass_present(pid, i)
        integer, value :: pid, i
        integer :: pc
        type(val_t) :: t
        if (.not. procs(pid)%dopt(i)) return
        t = logical_const(.true.)
        pc = emit(OP_MOVL, procs(pid)%xpres(i), t%slot, 0, 0, 0, at_line, at_col)
    end subroutine pass_present

    !> For actual k of OPTIONAL dummy i of pid that is neither ALLOCATABLE
    !> nor a POINTER: when k is an ALLOCATABLE or POINTER variable, a LOGICAL
    !> slot telling whether it is allocated (associated), since otherwise the
    !> dummy is absent (F2018 15.5.2.12); else 0.
    module recursive integer function present_actual(k, pid, i) result(c)
        integer, value :: k, pid, i
        integer :: h, id, pc, q
        character(:), allocatable :: nm
        type(val_t) :: hv, z, v
        c = 0
        if (.not. procs(pid)%dopt(i)) return
        if (procs(pid)%dalloc(i) .or. procs(pid)%dpointer(i) .or. procs(pid)%dptr_dt(i) /= 0 .or. &
            procs(pid)%dproc(i) /= 0 .or. procs(pid)%dany(i)) then
            ! (An OPTIONAL dummy of the caller passes its absence on.)
            if (nodes(k)%kind /= N_NAME) return
            id = lookup(nodes(k)%name)
            if (id > 0) c = syms(id)%pres
            return
        end if
        if (nodes(k)%kind == N_CALL .and. index(nodes(k)%name, '$heap#') == 1 .and. nkids(k) >= 1) then
            ! A leaf of an ALLOCATABLE or POINTER structure: its handle.
            h = kid(k, 1)
            if (nodes(h)%kind /= N_NAME) return
            nm = handle_owner(nodes(h)%name)
            if (len(nm) == len(nodes(h)%name)) return
            id = lookup(nm)
            if (id == 0) return
            if (syms(id)%ty /= TY_DT .or. syms(id)%rank /= 0 .or. .not. (syms(id)%is_alloc .or. syms(id)%is_pointer)) &
                return
            hv = gen_expr(h)
            z = constant_int(0_i8, TY_I8)
            v = temp(TY_L)
            pc = emit(OP_INE, v%slot, hv%slot, z%slot, 0, 0, at_line, at_col)
            c = v%slot
            return
        end if
        if (nodes(k)%kind == N_NAME) then
            id = lookup(nodes(k)%name)
            if (id == 0) return
            if (syms(id)%rank == 0 .or. syms(id)%alloc_scalar .or. syms(id)%ptr_scalar) return
        else if (nodes(k)%kind == N_CALL .and. nodes(k)%ival == -1) then
            ! (An ALLOCATABLE or POINTER scalar, its use already made a use
            ! of its element.)
            id = lookup(nodes(k)%name)
            if (id == 0) return
            if (.not. (syms(id)%alloc_scalar .or. syms(id)%ptr_scalar)) return
        else
            return
        end if
        if (syms(id)%proc /= 0 .or. syms(id)%ragged .or. syms(id)%win_h /= 0) return
        if (.not. (syms(id)%is_alloc .or. syms(id)%is_pointer)) return
        q = new_node(N_CALL, nodes(k)%line, nodes(k)%col)
        nodes(q)%name = merge('allocated ', 'associated', syms(id)%is_alloc)
        nodes(q)%name = trim(nodes(q)%name)
        h = new_node(N_NAME, nodes(k)%line, nodes(k)%col)
        nodes(h)%name = syms(id)%name
        call add_kid(q, h)
        v = gen_expr(q)
        c = v%slot
    end function present_actual

    !> Actual k, in an element loop, is an OPTIONAL dummy array of the current
    !> procedure given to scalar OPTIONAL INTENT(IN) dummy i of elemental pid:
    !> each element is passed, or the absence of the array.
    module logical function optional_element(k, pid, i) result(yes)
        integer, value :: k, pid, i
        integer :: id
        yes = .false.
        if (cur_loop == 0 .or. .not. procs(pid)%elemental) return
        if (nodes(k)%kind /= N_NAME) return
        if (.not. procs(pid)%dopt(i) .or. procs(pid)%dintent(i) /= INTENT_IN .or. procs(pid)%drank(i) /= 0) return
        id = lookup(nodes(k)%name)
        if (id == 0) return
        yes = syms(id)%pres /= 0 .and. syms(id)%rank > 0
    end function optional_element

    !> Actual k is an OPTIONAL dummy of the current procedure, passed on to
    !> OPTIONAL INTENT(IN) dummy i of pid, so its absence is passed on too.
    module logical function passes_optional(k, pid, i) result(yes)
        integer, value :: k, pid, i
        integer :: id
        yes = .false.
        if (nodes(k)%kind /= N_NAME) return
        if (.not. procs(pid)%dopt(i) .or. procs(pid)%dintent(i) /= INTENT_IN) return
        id = lookup(nodes(k)%name)
        if (id == 0) return
        if (syms(id)%pres == 0) return
        if (syms(id)%rank /= procs(pid)%drank(i)) &
            call error_at(k, 'argument "'//procs(pid)%dname(i)%s//'" of "'//procs(pid)%name// &
                          '" must have rank '//int_str(int(procs(pid)%drank(i), kind=i8)))
        yes = .true.
    end function passes_optional

    !> Actual k is an OPTIONAL dummy of the current procedure, passed on to
    !> OPTIONAL dummy i of pid that may change it (not INTENT(IN)), so its
    !> absence is passed on too, and a present scalar is copied back. (Not
    !> for ALLOCATABLE, POINTER or procedure dummies, which pass otherwise.)
    !> Actual k of scalar dummy i of pid, a deferred-length CHARACTER leaf of
    !> a structure dummy, is an element of the leaf of an array of structures
    !> (id, its symbol): passed with whether it is defined, since it may be
    !> unallocated, which the procedure may ask (ALLOCATED).
    module logical function deferred_element(k, pid, i, id) result(yes)
        integer, value :: k, pid, i
        integer, intent(out) :: id
        integer :: q
        yes = .false.
        id = 0
        if (.not. procs(pid)%ddefer(i) .or. procs(pid)%drank(i) /= 0) return
        if (index(procs(pid)%dname(i)%s, '%') == 0) return
        if (nodes(k)%kind /= N_CALL) return
        id = lookup(nodes(k)%name)
        if (id == 0) return
        if (syms(id)%rank == 0 .or. syms(id)%ty /= TY_STR .or. syms(id)%proc /= 0 .or. &
            nkids(k) /= syms(id)%rank) then
            id = 0
            return
        end if
        do q = 1, nkids(k)
            if (nodes(kid(k, q))%kind == N_RANGE .or. nodes(kid(k, q))%kind == N_KWARG) then
                id = 0
                return
            end if
            if (rank_of(kid(k, q)) > 0) then
                id = 0
                return
            end if
        end do
        yes = .true.
    end function deferred_element

    module logical function passes_optional_back(k, pid, i) result(yes)
        integer, value :: k, pid, i
        integer :: id
        yes = .false.
        if (nodes(k)%kind /= N_NAME) return
        if (.not. procs(pid)%dopt(i) .or. procs(pid)%dintent(i) == INTENT_IN) return
        if (procs(pid)%dalloc(i) .or. procs(pid)%dpointer(i) .or. procs(pid)%dproc(i) /= 0 .or. &
            procs(pid)%dptr_dt(i) /= 0 .or. procs(pid)%dany(i) .or. procs(pid)%dassumed_rank(i)) return
        id = lookup(nodes(k)%name)
        if (id == 0) return
        if (syms(id)%pres == 0) return
        if (syms(id)%is_alloc .or. syms(id)%is_pointer .or. syms(id)%ptr_dt /= 0 .or. syms(id)%proc /= 0 .or. &
            syms(id)%is_any) return
        if (syms(id)%rank /= procs(pid)%drank(i)) &
            call error_at(k, 'argument "'//procs(pid)%dname(i)%s//'" of "'//procs(pid)%name// &
                          '" must have rank '//int_str(int(procs(pid)%drank(i), kind=i8)))
        call locate(k)
        call check_not_intent_in(id)
        yes = .true.
    end function passes_optional_back

    module integer function passed_store(k) result(st)
        integer, value :: k
        integer :: id
        id = lookup(nodes(k)%name)
        st = syms(id)%slot
        if (syms(id)%rank > 0) st = syms(id)%arr
    end function passed_store

    module subroutine pass_optional(pid, i, k)
        integer, value :: pid, i, k
        integer :: id, pc, jf, jend
        id = lookup(nodes(k)%name)
        pc = emit(OP_MOVL, procs(pid)%xpres(i), syms(id)%pres, 0, 0, 0, at_line, at_col)
        if (procs(pid)%drank(i) == 0) then
            ! The value and whether it is defined; an absent value is undefined.
            pc = emit(OP_MOVX, procs(pid)%xstore(i), syms(id)%slot, bank_of(syms(id)%ty), 0, 0, at_line, at_col)
        else
            jf = emit(OP_JMPF, 0, syms(id)%pres, 0, 0, 0, at_line, at_col)
            pc = emit(OP_BIND, procs(pid)%xstore(i), syms(id)%arr, 0, 0, 0, at_line, at_col)
            jend = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
            call patch_target(jf, prog%nc + 1)
            pc = emit(OP_AFREE, 0, procs(pid)%xstore(i), 0, 0, 0, at_line, at_col)
            call patch_target(jend, prog%nc + 1)
        end if
    end subroutine pass_optional

    module subroutine grow_pending(pid)
        integer, value :: pid
        integer, allocatable :: tmp(:)
        allocate (tmp(2*size(procs(pid)%pending)))
        tmp(1:procs(pid)%npending) = procs(pid)%pending(1:procs(pid)%npending)
        call move_alloc(tmp, procs(pid)%pending)
    end subroutine grow_pending

    module subroutine add_edge(from, to)
        integer, value :: from, to
        integer, allocatable :: tmp(:, :)
        if (from == 0) return
        if (nedges == size(edges, dim=2)) then
            allocate (tmp(4, 2*size(edges, dim=2)))
            tmp(:, 1:nedges) = edges(:, 1:nedges)
            call move_alloc(tmp, edges)
        end if
        nedges = nedges + 1
        edges(:, nedges) = [from, to, at_line, at_col]
    end subroutine add_edge

    !> Drop code after instruction saved (code compiled only for its type or
    !> value), forgetting calls in it that wait for an entry address.
    module subroutine truncate_code(saved)
        integer, value :: saved
        integer :: pid, i, n
        prog%nc = saved
        do pid = 1, nprocs
            n = 0
            do i = 1, procs(pid)%npending
                if (procs(pid)%pending(i) <= saved) then
                    n = n + 1
                    procs(pid)%pending(n) = procs(pid)%pending(i)
                end if
            end do
            procs(pid)%npending = n
        end do
    end subroutine truncate_code

    !> Functions are not recursive: report a call that leads back to its caller.
    module subroutine check_recursion()
        integer :: e, p
        logical, allocatable :: seen(:)
        allocate (seen(nprocs))
        do e = 1, nedges
            seen = .false.
            p = edges(1, e)
            if (procs(p)%recursive) cycle
            if (reaches(edges(2, e), p, seen)) then
                if (edges(2, e) == p) then
                    call die(edges(3, e), edges(4, e), kind_word(p)//' "'//procs(p)%name// &
                             '" calls itself, so it must be declared RECURSIVE', EXIT_SOURCE_ERROR)
                end if
                call die(edges(3, e), edges(4, e), kind_word(p)//' "'//procs(p)%name//'" calls itself through "'// &
                         procs(edges(2, e))%name//'", so it must be declared RECURSIVE', EXIT_SOURCE_ERROR)
            end if
        end do
    end subroutine check_recursion

    module function kind_word(pid) result(w)
        integer, value :: pid
        character(:), allocatable :: w
        w = trim(merge('subroutine', 'function  ', procs(pid)%is_sub))
    end function kind_word

    module recursive logical function reaches(from, target, seen) result(r)
        integer, value :: from, target
        logical, intent(inout) :: seen(:)
        integer :: e
        r = from == target
        if (r .or. seen(from)) return
        seen(from) = .true.
        do e = 1, nedges
            if (edges(1, e) == from) then
                r = reaches(edges(2, e), target, seen)
                if (r) return
            end if
        end do
    end function reaches

    !> The element (in the element loop) of a call of elemental function pid
    !> that may change its arguments, at node n: each array argument's element
    !> is passed in a hidden scalar, and stored back into the array when the
    !> dummy is not INTENT(IN) (which needs the array itself as the argument).
    recursive function elemental_changing_call(n, pid) result(v)
        integer, value :: n, pid
        type(val_t) :: v
        integer :: n2, i, k, kw, j, id, hid, pc, ty, e
        integer, allocatable :: hids(:), arrs(:)
        type(val_t) :: ev
        allocate (hids(nkids(n)), arrs(nkids(n)))
        hids = 0
        arrs = 0
        n2 = new_node(N_CALL, nodes(n)%line, nodes(n)%col)
        nodes(n2)%name = nodes(n)%name
        do i = 1, nkids(n)
            k = kid(n, i)
            kw = 0
            if (nodes(k)%kind == N_KWARG) then
                kw = k
                k = nodes(k)%a
            end if
            if (rank_of(k) > 0) then
                ! Its dummy (as declared).
                j = i
                if (kw /= 0) then
                    do j = 1, procs(pid)%ono
                        if (procs(pid)%oname(j)%s == nodes(kw)%name) exit
                    end do
                end if
                ! (Its element's type: value_type would compile k again, out of
                ! this loop.)
                id = 0
                if (j <= procs(pid)%ono) then
                    if (procs(pid)%ointent(j) /= INTENT_IN .and. nodes(k)%kind == N_NAME) id = lookup(nodes(k)%name)
                end if
                if (id > 0) then
                    ty = syms(id)%ty
                else
                    ev = gen_expr(k)
                    ty = ev%ty
                end if
                nhidden = nhidden + 1
                hid = add_symbol('$k'//int_str(int(nhidden, kind=i8)), ty, new_slot(bank_of(ty), '', .false.), .false.)
                call locate(k)
                if (j <= procs(pid)%ono) then
                    if (procs(pid)%ointent(j) /= INTENT_IN) then
                        id = 0
                        if (nodes(k)%kind == N_NAME) id = lookup(nodes(k)%name)
                        if (id == 0) call error_at(k, 'an array argument of an ELEMENTAL function that may change '// &
                                                   'it must be a whole array variable (for now)')
                        call check_not_intent_in(id)
                        ! (Defined or not: it may be INTENT(OUT).)
                        pc = emit(OP_ALOADX, syms(hid)%slot, syms(id)%arr, cur_idx, 0, 0, at_line, at_col)
                        arrs(i) = id
                    end if
                end if
                if (arrs(i) == 0) then
                    call locate(k)
                    pc = emit(mov_op(ty), syms(hid)%slot, ev%slot, 0, 0, 0, at_line, at_col)
                end if
                hids(i) = hid
                e = name_node_of(hid)
                if (kw /= 0) then
                    j = new_node(N_KWARG, nodes(kw)%line, nodes(kw)%col)
                    nodes(j)%name = nodes(kw)%name
                    nodes(j)%a = e
                    e = j
                end if
                call add_kid(n2, e)
            else
                call add_kid(n2, kid(n, i))
            end if
        end do
        v = gen_user_call(n2, pid)
        call locate(n)
        do i = 1, nkids(n)
            if (arrs(i) == 0) cycle
            pc = emit(OP_ASTORE, 0, syms(arrs(i))%arr, cur_idx, syms(hids(i))%slot, 0, at_line, at_col)
        end do
    end function elemental_changing_call

end submodule sf_compiler_procedures
