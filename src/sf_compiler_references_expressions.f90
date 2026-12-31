! SPDX-License-Identifier: MIT
!> Part of the compiler (see sf_compiler.f90): references expressions.
submodule (sf_compiler) sf_compiler_references_expressions
    implicit none
    !> (While array bounds, not subscripts, are expanded: for messages.)
    logical :: bounds_context = .false.

contains

    !> `WHERE`: each mask is evaluated once into a LOGICAL array when its block is
    !> reached; the block's assignments are then made only where the control
    !> mask (this mask and not any earlier one) is true.
    module recursive subroutine gen_where(s)
        integer, value :: s
        call where_under(s, 0, 0)
    end subroutine gen_where

    !> WHERE construct s inside another whose control mask is outer (a
    !> LOGICAL array of rank outer_r, or 0 at the outermost): its masks only
    !> select among the elements outer selects.
    recursive subroutine where_under(s, outer, outer_r)
        integer, value :: s, outer, outer_r
        integer :: i, j, arm, st, rem, cur, mk, r
        type(val_t) :: mv
        rem = outer
        r = outer_r
        do i = 1, nkids(s)
            arm = kid(s, i)
            call locate(arm)
            if (nodes(arm)%a /= 0) then
                if (rank_of(nodes(arm)%a) == 0) call error_at(nodes(arm)%a, 'a WHERE mask must be an array')
                if (r == 0) r = rank_of(nodes(arm)%a)
                if (rank_of(nodes(arm)%a) /= r) call error_at(nodes(arm)%a, 'the masks of a WHERE construct must conform')
                mv = gen_array(nodes(arm)%a, TY_NONE)
                call locate(arm)
                if (.not. is_logical(mv%ty)) call error('a WHERE mask must be LOGICAL, not '//type_name(mv%ty))
                mk = mask_combine(0, mv%slot, .false., r)
                if (rem == 0) then
                    cur = mk
                else
                    cur = mask_combine(rem, mk, .false., r)
                end if
                if (i < nkids(s)) rem = mask_combine(rem, mk, .true., r)
            else
                cur = rem
            end if
            do j = 1, nkids(arm)
                st = kid(arm, j)
                call locate(st)
                if (nodes(st)%kind == N_WHERE) then
                    ! (A nested WHERE: under this block's control mask.)
                    call where_under(st, cur, r)
                    cycle
                end if
                if (nodes(st)%kind /= N_ASSIGN) call error('only assignments and WHERE constructs can appear in '// &
                                                           'a WHERE construct')
                call masked_assign(st, cur, r)
            end do
        end do
    end subroutine where_under

    !> A new LOGICAL array: rem .and. mk (rem = 0: just mk), with mk negated
    !> when negate is true.
    module integer function mask_combine(rem, mk, negate, r) result(t)
        integer, value :: rem, mk, r
        logical, intent(in) :: negate
        integer :: pc, j
        type(loop_t) :: lp
        type(val_t) :: x, y, z, f
        if (rem /= 0) pc = emit(OP_CONFORM, 0, rem, mk, 0, 0, at_line, at_col)
        t = new_temp_array(r, TY_L)
        pc = emit(OP_SHAPE_LIKE, t, mk, 0, 0, 0, at_line, at_col)
        call loop_open(mk, 0, lp)
        y = temp(TY_L)
        pc = emit(OP_ALOAD, y%slot, mk, cur_idx, 0, 0, at_line, at_col)
        if (negate) then
            z = temp(TY_L)
            pc = emit(OP_LNOT, z%slot, y%slot, 0, 0, 0, at_line, at_col)
            y = z
        end if
        if (rem /= 0) then
            x = temp(TY_L)
            pc = emit(OP_ALOAD, x%slot, rem, cur_idx, 0, 0, at_line, at_col)
            z = temp(TY_L)
            f = logical_const(.false.)
            pc = emit(OP_MOVL, z%slot, f%slot, 0, 0, 0, at_line, at_col)
            j = emit(OP_JMPF, 0, x%slot, 0, 0, 0, at_line, at_col)
            pc = emit(OP_MOVL, z%slot, y%slot, 0, 0, 0, at_line, at_col)
            call patch_target(j, prog%nc + 1)
            y = z
        end if
        pc = emit(OP_ASTORE, 0, t, cur_idx, y%slot, 0, at_line, at_col)
        call loop_close(lp)
    end function mask_combine

    !> target = rhs where mask (a LOGICAL array) is true.
    module recursive subroutine masked_assign(st, mask, r)
        integer, value :: st, mask, r
        integer :: t, rhs, id, arr, lid, base, pc, j, i, saved_loop, saved_idx, tmp
        type(loop_t) :: lp
        type(val_t) :: m, v
        type(subs_t) :: ss
        logical :: section
        t = nodes(st)%a
        rhs = nodes(st)%b
        call locate(t)
        if (nodes(t)%kind /= N_NAME .and. nodes(t)%kind /= N_CALL) call error('a WHERE assignment must be to an array')
        id = lookup(nodes(t)%name)
        if (nodes(t)%kind == N_NAME) id = variable(nodes(t)%name)
        if (id == 0) call error('a WHERE assignment must be to an array')
        if (syms(id)%rank == 0 .or. syms(id)%proc > 0 .or. rank_of(t) == 0) &
            call error('a WHERE assignment must be to an array')
        if (syms(id)%is_param) call error('cannot assign to PARAMETER "'//object_of(syms(id)%name)//'"')
        call check_not_intent_in(id)
        if (rank_of(t) /= r) call error('the target of a WHERE assignment must conform to the mask')
        if (rank_of(rhs) > 0 .and. rank_of(rhs) /= r) call error('this array does not conform to the WHERE mask')
        section = nodes(t)%kind == N_CALL
        arr = syms(id)%arr
        if (section) then
            ss = eval_subscripts(t, id)
            tmp = new_temp_array(r, syms(id)%ty)
            call locate(t)
            call emit_section(arr, ss)
            pc = emit(OP_SEC_GETX, tmp, 0, 0, 0, 0, at_line, at_col)
            arr = tmp
        end if
        saved_loop = cur_loop
        saved_idx = cur_idx
        cur_loop = 0
        nloops = nloops + 1
        lid = nloops
        base = nleaves
        call prepare(rhs, lid)
        call locate(t)
        pc = emit(OP_CONFORM, 0, mask, arr, 0, 0, at_line, at_col)
        do i = base + 1, nleaves
            pc = emit(OP_CONFORM, 0, mask, leaves(i), 0, 0, at_line, at_col)
        end do
        call loop_open(mask, lid, lp)
        m = temp(TY_L)
        pc = emit(OP_ALOAD, m%slot, mask, cur_idx, 0, 0, at_line, at_col)
        j = emit(OP_JMPF, 0, m%slot, 0, 0, 0, at_line, at_col)
        v = gen_expr(rhs)
        call locate(t)
        call check_assignable(v%ty, syms(id)%ty, syms(id)%name)
        v = convert(v, syms(id)%ty)
        pc = emit(OP_ASTORE, 0, arr, cur_idx, v%slot, 0, at_line, at_col)
        call patch_target(j, prog%nc + 1)
        call loop_close(lp)
        nleaves = base
        cur_loop = saved_loop
        cur_idx = saved_idx
        if (section) then
            call emit_section(syms(id)%arr, ss)
            pc = emit(OP_SEC_SETX, 0, arr, 0, 0, 0, at_line, at_col)
        end if
    end subroutine masked_assign

    module subroutine push_construct(name, loop)
        character(*), intent(in) :: name
        logical, intent(in), optional :: loop
        if (depth == size(cstack)) call error('DO constructs are nested too deeply')
        depth = depth + 1
        cstack(depth)%name = name
        cstack(depth)%nexit = 0
        cstack(depth)%ncycle = 0
        cstack(depth)%loop = .true.
        if (present(loop)) cstack(depth)%loop = loop
    end subroutine push_construct

    module subroutine pop_construct(cycle_target, exit_target)
        integer, value :: cycle_target, exit_target
        integer :: i
        do i = 1, cstack(depth)%ncycle
            call patch_target(cstack(depth)%cycles(i), cycle_target)
        end do
        do i = 1, cstack(depth)%nexit
            call patch_target(cstack(depth)%exits(i), exit_target)
        end do
        depth = depth - 1
    end subroutine pop_construct

    !> FORALL. Each statement of the body is done for all the index values in
    !> turn. An assignment whose target array the right side, the mask and the
    !> target's subscripts do not use gives the same result as nested DO loops,
    !> so it is compiled as those (a DO for each index, an IF for the mask).
    !> Otherwise every value and target element is computed first (pass one)
    !> and the assignments follow (pass two), as the standard requires. The
    !> limits and strides are evaluated once, before the first statement (so a
    !> function they call, or a statement changing what they use, does not
    !> change them). The index variables are local to the FORALL. Functions in a FORALL are pure,
    !> so they cannot change the target; one reading it through host or module
    !> association while it is assigned is not detected.
    module recursive subroutine gen_forall(s)
        integer, value :: s
        integer :: saved, sc, h, i, j, sp, id, st, t
        saved = cur_scope
        sc = push_scope(saved)
        cur_scope = sc
        h = nodes(s)%a
        do i = 1, nkids(h)
            sp = kid(h, i)
            call locate(sp)
            if (find_in_scope(sc, nodes(sp)%name) > 0) &
                call error('FORALL index "'//nodes(sp)%name//'" is given twice')
            do j = 1, nkids(h)
                if (refers_to(nodes(sp)%a, nodes(kid(h, j))%name) .or. refers_to(nodes(sp)%b, nodes(kid(h, j))%name) &
                    .or. refers_to(nodes(sp)%c, nodes(kid(h, j))%name)) &
                    call error('the bounds of FORALL index "'//nodes(sp)%name//'" cannot use the index "'// &
                               nodes(kid(h, j))%name//'" of the same FORALL')
            end do
            cur_scope = saved
            t = concurrent_index_type(h, sp, 'FORALL')
            cur_scope = sc
            id = add_symbol(nodes(sp)%name, t, new_slot(BANK_INT, nodes(sp)%name, .false.), .false.)
        end do
        do i = 1, nkids(h)
            sp = kid(h, i)
            call evaluate_once(sp, 1)
            call evaluate_once(sp, 2)
            call evaluate_once(sp, 3)
        end do
        do i = 1, nkids(s)
            st = kid(s, i)
            call locate(st)
            select case (nodes(st)%kind)
            case (N_ASSIGN)
                call forall_assignment(st)
            case (N_FORALL)
                if (depends_inside(st)) call error('a nested FORALL whose assignments use their own targets is '// &
                                                   'not supported yet')
                call gen_stmt(loop_nest(s, st))
            case (N_PTR_ASSIGN)
                call error('pointer assignment in a FORALL is not supported yet')
            case (N_WHERE)
                ! As nested DO loops when no index value reads what another
                ! assigns: the WHERE's masks and values (and the FORALL's mask)
                ! use none of the arrays it assigns.
                if (where_depends(st, nodes(s)%b)) &
                    call error('a WHERE in a FORALL whose masks or values use the arrays it assigns is not '// &
                               'supported yet')
                call gen_stmt(loop_nest(s, st))
            case default
                call error('only assignments and FORALL can be in a FORALL construct')
            end select
        end do
        cur_scope = saved
    contains
        !> Limit which (1 start, 2 end, 3 stride) of index specification sp,
        !> unless an integer literal: assigned to a hidden variable now, which
        !> the loops use in its place.
        recursive subroutine evaluate_once(sp, which)
            integer, value :: sp, which
            integer :: e, asg, v, hid
            character(:), allocatable :: hname
            select case (which)
            case (1); e = nodes(sp)%a
            case (2); e = nodes(sp)%b
            case default; e = nodes(sp)%c
            end select
            if (e == 0) return
            if (nodes(e)%kind == N_INT) return
            hname = '$forall_limit_'//int_str(int(sp, kind=i8))//'_'//int_str(int(which, kind=i8))
            hid = add_symbol(hname, TY_I8, new_slot(BANK_INT, hname, .false.), .false.)
            v = new_node(N_NAME, nodes(e)%line, nodes(e)%col)
            nodes(v)%name = hname
            asg = new_node(N_ASSIGN, nodes(e)%line, nodes(e)%col)
            nodes(asg)%a = v
            nodes(asg)%b = e
            call gen_stmt(asg)
            v = new_node(N_NAME, nodes(e)%line, nodes(e)%col)
            nodes(v)%name = hname
            select case (which)
            case (1); call set_a(sp, v)
            case (2); call set_b(sp, v)
            case default; call set_c(sp, v)
            end select
        end subroutine evaluate_once

        !> For gen_forall: assignment st of the FORALL, as DO loops when no value
        !> depends on another element of the target, else in two passes (values
        !> and target elements saved, then assigned).
        recursive subroutine forall_assignment(st)
            integer, value :: st
            integer :: lhs, base, tid, tv, tx, pc, push, wmark
            type(loop_t) :: lp
            type(val_t) :: v, x
            lhs = nodes(st)%a
            if (.not. depends(st, nodes(s)%b) .or. own_element_only(st, s)) then
                call gen_stmt(loop_nest(s, st))
                return
            end if
            ! Pass one saves each value and its element of the target.
            base = lhs
            tid = 0
            if (nodes(lhs)%kind == N_CALL) tid = lookup(nodes(lhs)%name)
            if (tid > 0) then
                if (syms(tid)%rank == 0 .or. syms(tid)%proc > 0 .or. syms(tid)%ty == TY_DT) tid = 0
            end if
            call locate(st)
            if (tid == 0) call error('a FORALL assignment whose right side or mask reads elements of its '// &
                                     'target that other index values assign is only supported yet for an '// &
                                     'element or section of an array of intrinsic type, such as a(i) = a(i - 1)')
            tv = new_temp_array(1, syms(tid)%ty)
            tx = new_temp_array(1, TY_I8)
            pc = emit(OP_ACON_BEGIN, tv, 0, 0, 0, 0, at_line, at_col)
            pc = emit(OP_ACON_BEGIN, tx, 0, 0, 0, 0, at_line, at_col)
            push = new_node(N_FORALL_PUSH, nodes(st)%line, nodes(st)%col)
            nodes(push)%a = lhs
            nodes(push)%b = nodes(st)%b
            nodes(push)%ival = tv
            nodes(push)%op = tx
            call gen_stmt(loop_nest(s, push))
            call locate(st)
            pc = emit(OP_ACON_END, tv, 0, 0, 0, 0, at_line, at_col)
            pc = emit(OP_ACON_END, tx, 0, 0, 0, 0, at_line, at_col)
            ! Pass two assigns them. (A window, on a component of an object
            ! in a heap, is bound again: pass one's statement unbound it.)
            wmark = nbound
            if (syms(tid)%win_h /= 0) call bind_window(tid)
            v = temp(syms(tid)%ty)
            x = temp(TY_I8)
            call loop_open(tv, 0, lp)
            pc = emit(OP_ALOAD, v%slot, tv, cur_idx, 0, 0, at_line, at_col)
            pc = emit(OP_ALOAD, x%slot, tx, cur_idx, 0, 0, at_line, at_col)
            call check_not_intent_in(tid)
            pc = emit(OP_ASTORE, 0, syms(tid)%arr, x%slot, v%slot, 0, at_line, at_col)
            call loop_close(lp)
            if (nbound > wmark) call unbind_windows(wmark)
        end subroutine forall_assignment
    end subroutine gen_forall

    !> Pass one of a FORALL assignment done in two passes: the value and the
    !> element of the target, pushed onto arrays ival and op of node s; for a
    !> section, each of its elements and its value (OP_SEC_OFFSETS).
    module recursive subroutine gen_forall_push(s)
        integer, value :: s
        integer :: id, idx, pc
        type(val_t) :: v
        type(subs_t) :: ss
        id = lookup(nodes(nodes(s)%a)%name)
        if (rank_of(nodes(s)%a) > 0) then
            if (rank_of(nodes(s)%b) > 0) then
                v = gen_array(nodes(s)%b, TY_NONE)
            else
                v = gen_expr(nodes(s)%b)
            end if
            call locate(s)
            if (syms(id)%ty == TY_STR .neqv. v%ty == TY_STR) &
                call error('cannot assign a '//type_name(v%ty)//' value to a '//type_name(syms(id)%ty)//' array')
            if (rank_of(nodes(s)%b) > 0) then
                if (v%ty /= TY_STR .and. v%ty /= syms(id)%ty) v = convert_array(v, syms(id)%ty)
            else if (v%ty /= TY_STR) then
                v = convert(v, syms(id)%ty)
            end if
            ss = eval_subscripts(nodes(s)%a, id)
            call locate(s)
            call emit_section(syms(id)%arr, ss)
            if (rank_of(nodes(s)%b) > 0) then
                pc = emit(OP_SEC_OFFSETS, nodes(s)%op, int(nodes(s)%ival), v%slot, 0, 0, at_line, at_col)
            else
                pc = emit(OP_SEC_OFFSETS, nodes(s)%op, int(nodes(s)%ival), 0, v%slot, 0, at_line, at_col)
            end if
            return
        end if
        v = gen_expr(nodes(s)%b)
        call locate(s)
        if (syms(id)%ty == TY_STR .neqv. v%ty == TY_STR) &
            call error('cannot assign a '//type_name(v%ty)//' value to a '//type_name(syms(id)%ty)//' array')
        if (v%ty /= TY_STR) v = convert(v, syms(id)%ty)
        idx = gen_index(nodes(s)%a, id)
        pc = emit(OP_ACON_PUSH, int(nodes(s)%ival), v%slot, 0, 0, 0, at_line, at_col)
        pc = emit(OP_ACON_PUSH, nodes(s)%op, idx, 0, 0, 0, at_line, at_col)
    end subroutine gen_forall_push

    !> Statement st inside nested DO loops over the indices of FORALL f (in
    !> order, the first outermost), under an IF for its mask.
    module recursive integer function loop_nest(f, st) result(top)
        integer, value :: f, st
        integer :: h, i, sp, d, v, arm
        top = st
        if (nodes(f)%b /= 0) then
            arm = new_node(N_ARM, nodes(f)%line, nodes(f)%col)
            nodes(arm)%a = nodes(f)%b
            call add_kid(arm, top)
            top = new_node(N_IF, nodes(f)%line, nodes(f)%col)
            call add_kid(top, arm)
        end if
        h = nodes(f)%a
        do i = nkids(h), 1, -1
            sp = kid(h, i)
            v = new_node(N_NAME, nodes(sp)%line, nodes(sp)%col)
            nodes(v)%name = nodes(sp)%name
            d = new_node(N_DO, nodes(sp)%line, nodes(sp)%col)
            nodes(d)%a = v
            nodes(d)%b = nodes(sp)%a
            nodes(d)%c = nodes(sp)%b
            nodes(d)%d = nodes(sp)%c
            call add_kid(d, top)
            top = d
        end do
    end function loop_nest

    !> Whether assignment st in a FORALL with mask m uses its target array in
    !> its value, the mask or the target's subscripts.
    module recursive logical function depends(st, m) result(yes)
        integer, value :: st, m
        integer :: lhs, i
        character(:), allocatable :: name
        lhs = nodes(st)%a
        name = base_name(lhs)
        yes = refers_to(nodes(st)%b, name) .or. refers_to(m, name)
        if (yes) return
        do i = 1, nkids(lhs)
            if (refers_to(kid(lhs, i), name)) yes = .true.
        end do
        if (nodes(lhs)%kind == N_COMPONENT) yes = yes .or. refers_to(nodes(lhs)%a, name, .true.)
    end function depends

    !> Whether assignment st of FORALL f targets a(i, j, ...) (or a component
    !> of it) with distinct FORALL indices as the subscripts, and its value
    !> and mask use a only as that same element: then each index value reads
    !> only the element it assigns, and nested DO loops give the same result.
    module recursive logical function own_element_only(st, f) result(yes)
        integer, value :: st, f
        integer :: base, i, j, h, nplain
        character(:), allocatable :: name
        yes = .false.
        base = nodes(st)%a
        do while (nodes(base)%kind == N_COMPONENT)
            name = base_name(base)
            do i = 1, nkids(base)
                if (refers_to(kid(base, i), name)) return
            end do
            base = nodes(base)%a
        end do
        if (nodes(base)%kind /= N_CALL .or. nkids(base) == 0) return
        name = nodes(base)%name
        h = nodes(f)%a
        ! The target's subscripts: FORALL indices by themselves (each in one
        ! dimension, at least one), which keep the elements of different
        ! iterations apart; any others (a section's ":" or bounds, other
        ! scalars) using neither the target nor an index (b(j, i + 1) = b(j, i)
        ! does not keep them apart: (1, 1) assigns what (1, 2) reads). Each
        ! iteration then assigns within
        ! its own slab (the elements with those indices in those dimensions),
        ! and a reference to the target elsewhere with the same indices in
        ! the same dimensions reads only its own slab, before assigning it:
        ! xran(:, i) = c * xran(:, i) + y, or a mask sum(x(:, i)) > 0 for
        ! x(2:3, i). Such an assignment is the same in nested DO loops.
        nplain = 0
        do i = 1, nkids(base)
            if (refers_to(kid(base, i), name)) return
            if (.not. plain(kid(base, i))) then
                do j = 1, nkids(h)
                    if (refers_to(kid(base, i), nodes(kid(h, j))%name)) return
                end do
                cycle
            end if
            do j = 1, i - 1
                if (nodes(kid(base, j))%kind /= N_NAME) cycle
                if (nodes(kid(base, j))%name == nodes(kid(base, i))%name) return
            end do
            nplain = nplain + 1
        end do
        if (nplain == 0) return
        yes = .not. (other_use(nodes(st)%b) .or. other_use(nodes(f)%b))
    contains
        !> For own_element_only: whether expression n uses the target array other
        !> than as the element the assignment assigns.
        recursive logical function other_use(n) result(bad)
            integer, value :: n
            integer :: k
            bad = .false.
            if (n <= 0) return
            select case (nodes(n)%kind)
            case (N_NAME)
                bad = names_part_of(nodes(n)%name, name)
                return
            case (N_INT, N_REAL, N_LOGIC, N_STR)
                return
            case (N_CALL)
                if (names_part_of(nodes(n)%name, name)) then
                    if (nkids(n) /= nkids(base)) then
                        bad = .true.
                        return
                    end if
                    do k = 1, nkids(n)
                        if (plain(kid(base, k))) then
                            if (.not. same_tree(kid(n, k), kid(base, k))) bad = .true.
                        else
                            if (other_use(kid(n, k))) bad = .true.
                        end if
                    end do
                    return
                end if
            case (N_COMPONENT, N_SUBSTR, N_UNARY, N_BINARY, N_RANGE, N_KWARG, N_IMPLIED_DO, N_ARRAY_CONS)
                if (other_use(nodes(n)%a)) bad = .true.
                if (other_use(nodes(n)%b)) bad = .true.
                if (other_use(nodes(n)%c)) bad = .true.
                if (other_use(nodes(n)%d)) bad = .true.
            end select
            do k = 1, nkids(n)
                if (other_use(kid(n, k))) bad = .true.
            end do
        end function other_use

        !> Whether subscript e of the target is a FORALL index by itself.
        logical function plain(e)
            integer, value :: e
            integer :: q
            plain = .false.
            if (nodes(e)%kind /= N_NAME) return
            do q = 1, nkids(h)
                if (nodes(kid(h, q))%name == nodes(e)%name) plain = .true.
            end do
        end function plain
    end function own_element_only

    !> Whether expressions a and b are written the same (node by node).
    recursive logical function same_tree(a, b) result(yes)
        integer, value :: a, b
        integer :: k
        yes = a == b
        if (yes .or. a <= 0 .or. b <= 0) return
        if (nodes(a)%kind /= nodes(b)%kind .or. nodes(a)%op /= nodes(b)%op .or. &
            nodes(a)%ival /= nodes(b)%ival .or. nodes(a)%rval /= nodes(b)%rval) return
        if (allocated(nodes(a)%name) .neqv. allocated(nodes(b)%name)) return
        if (allocated(nodes(a)%name)) then
            if (nodes(a)%name /= nodes(b)%name) return
        end if
        if (nkids(a) /= nkids(b)) return
        if (.not. (same_tree(nodes(a)%a, nodes(b)%a) .and. same_tree(nodes(a)%b, nodes(b)%b) .and. &
                   same_tree(nodes(a)%c, nodes(b)%c) .and. same_tree(nodes(a)%d, nodes(b)%d))) return
        do k = 1, nkids(a)
            if (.not. same_tree(kid(a, k), kid(b, k))) return
        end do
        yes = .true.
    end function same_tree

    !> Whether WHERE construct w (in a FORALL with mask m) uses, in a mask or
    !> a value, an array that one of its assignments assigns.
    module recursive logical function where_depends(w, m) result(yes)
        integer, value :: w, m
        integer :: i, j, arm, st, k
        character(:), allocatable :: name
        yes = .false.
        do i = 1, nkids(w)
            arm = kid(w, i)
            do j = 1, nkids(arm)
                st = kid(arm, j)
                if (nodes(st)%kind /= N_ASSIGN) then
                    yes = .true.
                    return
                end if
                name = base_name(nodes(st)%a)
                if (refers_to(m, name)) yes = .true.
                do k = 1, nkids(w)
                    if (refers_to(nodes(kid(w, k))%a, name)) yes = .true.
                    if (any_value_uses(kid(w, k), name)) yes = .true.
                end do
                if (yes) return
            end do
        end do
    contains
        logical function any_value_uses(a, nm) result(uses)
            integer, value :: a
            character(*), intent(in) :: nm
            integer :: q, t
            uses = .false.
            do q = 1, nkids(a)
                t = kid(a, q)
                if (refers_to(nodes(t)%b, nm)) uses = .true.
                ! (The target's subscripts too.)
                if (nodes(nodes(t)%a)%kind == N_CALL .or. nodes(nodes(t)%a)%kind == N_COMPONENT) then
                    if (subscripts_use(nodes(t)%a, nm)) uses = .true.
                end if
            end do
        end function any_value_uses

        recursive logical function subscripts_use(t, nm) result(uses)
            integer, value :: t
            character(*), intent(in) :: nm
            integer :: q
            uses = .false.
            do q = 1, nkids(t)
                if (refers_to(kid(t, q), nm)) uses = .true.
            end do
            if (nodes(t)%kind == N_COMPONENT) uses = uses .or. subscripts_use(nodes(t)%a, nm)
        end function subscripts_use
    end function where_depends

    !> Whether some assignment inside FORALL f (or one nested in it) depends
    !> on its target.
    module recursive logical function depends_inside(f) result(yes)
        integer, value :: f
        integer :: i, st
        yes = .false.
        do i = 1, nkids(f)
            st = kid(f, i)
            if (nodes(st)%kind == N_ASSIGN) then
                if (depends(st, nodes(f)%b)) yes = .true.
            else if (nodes(st)%kind == N_FORALL) then
                if (depends_inside(st)) yes = .true.
            end if
        end do
    end function depends_inside

    !> The variable that reference n names: a for a, a(i), a(i)%b.
    module recursive function base_name(n) result(name)
        integer, value :: n
        character(:), allocatable :: name
        if (nodes(n)%kind == N_COMPONENT .or. nodes(n)%kind == N_SUBSTR) then
            name = base_name(nodes(n)%a)
        else
            name = nodes(n)%name
        end if
    end function base_name

    !> Whether expression n (0 for none) refers to variable name; with
    !> subscripts_only, only in the subscripts of a reference to it.
    module recursive logical function refers_to(n, name, subscripts_only) result(yes)
        integer, value :: n
        character(*), intent(in) :: name
        logical, intent(in), optional :: subscripts_only
        integer :: i
        yes = .false.
        if (n <= 0) return
        select case (nodes(n)%kind)
        case (N_NAME)
            yes = names_part_of(nodes(n)%name, name) .and. .not. present(subscripts_only)
            return
        case (N_INT, N_REAL, N_LOGIC, N_STR)
            return
        case (N_CALL)
            if (names_part_of(nodes(n)%name, name) .and. .not. present(subscripts_only)) yes = .true.
        case (N_COMPONENT, N_SUBSTR)
            if (refers_to(nodes(n)%a, name, subscripts_only)) yes = .true.
        case (N_UNARY, N_BINARY, N_RANGE, N_KWARG, N_IMPLIED_DO, N_ARRAY_CONS)
            if (refers_to(nodes(n)%a, name)) yes = .true.
            if (refers_to(nodes(n)%b, name)) yes = .true.
            if (refers_to(nodes(n)%c, name)) yes = .true.
            if (refers_to(nodes(n)%d, name)) yes = .true.
        end select
        do i = 1, nkids(n)
            if (refers_to(kid(n, i), name)) yes = .true.
        end do
    end function refers_to

    !> Whether reference name nm is variable name or one of its components: the
    !> leaf a%b of a derived-type variable a (see DESIGN.md, Derived types),
    !> to which a reference a(i)%b is rewritten. A window ($win4(s), a view
    !> of storage s made for each reference to a component of an object in a
    !> heap or an array of structures) is taken as the storage it views, so
    !> that two references to one component are the same variable.
    logical function names_part_of(nm, name) result(yes)
        character(*), intent(in) :: nm, name
        character(:), allocatable :: a, b
        a = viewed(nm)
        b = viewed(name)
        yes = a == b
        if (.not. yes .and. len(a) > len(b)) yes = a(:len(b) + 1) == b//'%'
    contains
        function viewed(s) result(v)
            character(*), intent(in) :: s
            character(:), allocatable :: v
            integer :: p
            v = s
            if (len(s) < 6) return
            if (s(1:4) /= '$win' .or. s(len(s):len(s)) /= ')') return
            p = index(s, '(')
            if (p > 0) v = s(p + 1:len(s) - 1)
        end function viewed
    end function names_part_of

    !> A counted DO loop s: the DO variable, its start, end and step evaluated
    !> once, the trip count computed, then the body, the increment and the
    !> test; EXIT and CYCLE jump to the end and the increment.
    module recursive subroutine gen_do(s)
        integer, value :: s
        integer :: id, k, pc, test, body, next, var, slot
        type(val_t) :: start, finish, step, trips, zero
        logical :: held
        var = nodes(s)%a
        call locate(var)
        id = variable(nodes(var)%name)
        ! (A scalar held as a pointer to an element, made by EQUIVALENCE or a
        ! sequenced COMMON block: counted in a temporary, stored into it.)
        held = syms(id)%ptr_scalar .and. (syms(id)%in_equiv .or. syms(id)%seq_blk > 0)
        if (syms(id)%rank > 0 .and. .not. held) call error('the DO variable must be a scalar, not the array "'//syms(id)%name//'"')
        if (.not. is_int(syms(id)%ty)) call error('the DO variable must be INTEGER, not '//type_name(syms(id)%ty))
        if (syms(id)%is_param) call error('PARAMETER "'//syms(id)%name//'" cannot be a DO variable')
        if (syms(id)%intent_in) call error('INTENT(IN) argument "'//syms(id)%name//'" cannot be a DO variable')
        call check_not_intent_in(id)
        if (syms(id)%active_do) call error('"'//syms(id)%name//'" is already the variable of an enclosing DO')
        k = kind_of(syms(id)%ty)
        start = numeric_operand(nodes(s)%b, 'DO start')
        start = convert(start, syms(id)%ty)
        finish = numeric_operand(nodes(s)%c, 'DO end')
        finish = convert(finish, syms(id)%ty)
        if (nodes(s)%d /= 0) then
            step = numeric_operand(nodes(s)%d, 'DO step')
            step = convert(step, syms(id)%ty)
        else
            step = constant_int(1_i8, syms(id)%ty)
        end if
        call locate(s)
        trips = temp(TY_I8)
        pc = emit(OP_DO_TRIP, trips%slot, start%slot, finish%slot, step%slot, k, at_line, at_col)
        if (held) then
            slot = new_slot(BANK_INT, '', .false.)
            zero = constant_int(0_i8, TY_I8)
        else
            slot = syms(id)%slot
        end if
        pc = emit(OP_MOVI, slot, start%slot, 0, 0, 0, at_line, at_col)
        test = emit(OP_DO_TEST, 0, trips%slot, 0, 0, 0, at_line, at_col)
        body = prog%nc + 1
        if (held) pc = emit(OP_ASTOREX, 0, syms(id)%arr, zero%slot, slot, 0, at_line, at_col)
        call push_construct(nodes(s)%name)
        syms(id)%active_do = .true.
        call gen_block(s)
        syms(id)%active_do = .false.
        call locate(s)
        next = emit(OP_DO_NEXT, body, trips%slot, slot, step%slot, k, at_line, at_col)
        call patch_target(test, prog%nc + 1)
        ! (Its value after the loop.)
        if (held) pc = emit(OP_ASTOREX, 0, syms(id)%arr, zero%slot, slot, 0, at_line, at_col)
        call pop_construct(next, prog%nc + 1)
    end subroutine gen_do

    module recursive function numeric_operand(n, what) result(v)
        integer, value :: n
        character(*), intent(in) :: what
        type(val_t) :: v
        v = gen_expr(n)
        if (.not. is_int(v%ty)) call error_at(n, 'the '//what//' expression must be INTEGER, not '//type_name(v%ty))
    end function numeric_operand

    module recursive subroutine gen_loop(s)
        integer, value :: s
        integer :: top, jf, pc
        type(val_t) :: c
        top = prog%nc + 1
        jf = 0
        if (nodes(s)%kind == N_DO_WHILE) then
            c = gen_condition(nodes(s)%a)
            jf = emit(OP_JMPF, 0, c%slot, 0, 0, 0, nodes(s)%line, nodes(s)%col)
        end if
        call push_construct(nodes(s)%name)
        call gen_block(s)
        pc = emit(OP_JMP, 0, top, 0, 0, 0, nodes(s)%line, nodes(s)%col)
        if (jf /= 0) call patch_target(jf, prog%nc + 1)
        call pop_construct(top, prog%nc + 1)
    end subroutine gen_loop

    !> EXIT or CYCLE statement s: a jump to the end (or the next iteration) of
    !> the named construct, or of the innermost DO loop, patched when that is
    !> compiled.
    module recursive subroutine gen_exit_cycle(s)
        integer, value :: s
        integer :: level, pc
        character(:), allocatable :: what
        what = merge('EXIT ', 'CYCLE', nodes(s)%kind == N_EXIT)
        level = depth
        if (nodes(s)%name /= '') then
            do while (level > 0)
                if (cstack(level)%name == nodes(s)%name) exit
                level = level - 1
            end do
            if (level == 0) call error('no enclosing construct is named "'//nodes(s)%name//'"')
            if (.not. cstack(level)%loop .and. nodes(s)%kind /= N_EXIT) &
                call error('CYCLE "'//nodes(s)%name//'" needs a DO construct of that name')
        else
            ! Unnamed EXIT and CYCLE belong to the innermost DO loop.
            do while (level > 0)
                if (cstack(level)%loop) exit
                level = level - 1
            end do
            if (level == 0) call error(trim(what)//' outside a DO loop')
        end if
        pc = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
        if (nodes(s)%kind == N_EXIT) then
            if (cstack(level)%nexit == size(cstack(level)%exits)) call error('too many EXIT statements in one loop')
            cstack(level)%nexit = cstack(level)%nexit + 1
            cstack(level)%exits(cstack(level)%nexit) = pc
        else
            if (cstack(level)%ncycle == size(cstack(level)%cycles)) call error('too many CYCLE statements in one loop')
            cstack(level)%ncycle = cstack(level)%ncycle + 1
            cstack(level)%cycles(cstack(level)%ncycle) = pc
        end if
    end subroutine gen_exit_cycle

    !> Output items are evaluated and written one at a time, so implied-DO
    !> lists and arrays need no list of values.
    module recursive subroutine gen_print(s)
        integer, value :: s
        integer :: pc, fid, at, fn, fslot, un, unit, bits, ios, msl, adv, gid, id, ln, nm, j
        integer(i8) :: u
        logical :: internal
        type(format_t) :: fmt
        type(val_t) :: fv, rv, uv, av, lv, c, z
        character(:), allocatable :: msg
        fid = 0
        fslot = 0
        fn = nodes(s)%a
        ! NAMELIST output: list-directed, with the group's objects instead
        ! of items.
        gid = namelist_of(fn)
        if (gid > 0) then
            call locate(s)
            if (nkids(s) > 0) call error('a namelist WRITE has no output items')
            if (nodes(s)%d /= 0) call error('ADVANCE= is not allowed in a namelist WRITE')
            fn = 0
        end if
        if (fn /= 0) then
            if (nodes(fn)%kind == N_STR) then
                call parse_format(nodes(fn)%name, fmt, msg, at)
                if (len(msg) > 0) &
                    call die(nodes(fn)%line, nodes(fn)%col + at, 'invalid format: '//msg, EXIT_SOURCE_ERROR)
                call std_format(nodes(fn)%name, nodes(fn)%line, nodes(fn)%col)
                fid = new_format(fmt)
            else
                if (rank_of(fn) > 0) call error_at(fn, 'a format must be a CHARACTER scalar')
                fv = gen_expr(fn)
                if (fv%ty /= TY_STR) call error_at(fn, 'a format must be * or CHARACTER, not '//type_name(fv%ty))
                fslot = fv%slot
            end if
        end if
        ! The unit: standard output, a unit number, or a CHARACTER variable.
        unit = 6
        bits = 0
        internal = .false.
        un = nodes(s)%b
        if (un /= 0) then
            internal = is_char_designator(un)
            if (internal) then
                bits = PB_INTERNAL
                ! An array is an internal file of as many records as it has
                ! elements.
                if (rank_of(un) > 0) then
                    call locate(un)
                    if (nodes(un)%kind /= N_NAME) call error('an internal WRITE to an array section is not supported yet')
                    id = variable(nodes(un)%name)
                    if (syms(id)%is_param) call error('cannot assign to PARAMETER "'//object_of(syms(id)%name)//'"')
                    call check_not_intent_in(id)
                end if
            else
                if (rank_of(un) > 0) call error_at(un, 'a unit must be an INTEGER scalar')
                if (is_const_scalar(un)) then
                    u = const_int(un)
                    call locate(un)
                    if (u == 5) call error('cannot write to unit 5, which is standard input')
                    unit = int(u)
                else
                    uv = gen_expr(un)
                    if (.not. is_int(uv%ty)) call error_at(un, 'a unit must be an INTEGER scalar')
                    unit = uv%slot
                    bits = PB_UNIT_SLOT
                end if
            end if
        end if
        if (nodes(s)%name == 'unformatted') then
            call locate(s)
            if (internal) call error('an internal WRITE needs a format')
            if (un == 0) call error('an unformatted WRITE needs a unit number, not *')
            if (nodes(s)%d /= 0) call error('ADVANCE= is not allowed in an unformatted WRITE')
            bits = ior(bits, PB_UNFORMATTED)
        end if
        ios = 0
        if (nodes(s)%c /= 0) ios = io_int_var(nodes(s)%c, 'IOSTAT')
        ! (The conditions of an internal WRITE are end of record and end of
        ! file, which ERR= does not take: without IOSTAT= they are errors.)
        if (nodes(s)%branches /= 0 .and. ios == 0 .and. .not. internal) ios = new_slot(BANK_INT, '', .false.)
        adv = 0
        if (nodes(s)%d /= 0) then
            call locate(nodes(s)%d)
            if (fn == 0) call error('ADVANCE= needs an explicit format, not *')
            if (internal) call error('ADVANCE= is not allowed in an internal WRITE')
            if (nodes(nodes(s)%d)%kind == N_STR) then
                select case (lower(trim(adjustl(const_text(nodes(s)%d, 'ADVANCE=')))))
                case ('no'); bits = ior(bits, PB_NO_ADVANCE)
                case ('yes')
                case default; call error('ADVANCE= must be "YES" or "NO"')
                end select
            else
                ! A value known at run time.
                av = gen_expr(nodes(s)%d)
                call locate(nodes(s)%d)
                if (av%ty /= TY_STR) call error('ADVANCE= must be CHARACTER')
                adv = av%slot
            end if
        end if
        msl = 0
        if (nodes(s)%op /= 0) msl = io_var(nodes(s)%op, 'IOMSG', 'a CHARACTER')
        if (msl /= 0 .or. adv /= 0) then
            call locate(s)
            pc = emit(OP_WRITE_OPTS, 0, msl, adv, 0, 0, at_line, at_col)
        end if
        if (nodes(s)%modes /= 0) then
            if (nodes(s)%name == 'unformatted' .and. format_modes(s)) &
                call error('DECIMAL=, SIGN= and the other modes are only for formatted output')
            call gen_io_modes(s)
        end if
        if (gid > 0) then
            if (internal) call error('a namelist WRITE to an internal file is not supported yet')
            call gen_namelist_items(gid)
        end if
        call locate(s)
        pc = emit(OP_PRINT_BEGIN, ios, fid, fslot, bits, unit, at_line, at_col)
        io_list_directed = fn == 0 .and. nodes(s)%name /= 'unformatted'
        if (gid > 0) then
            call locate(s)
            pc = emit(OP_NML_WRITE, 0, new_slot(BANK_CHAR, '', .true., sval=upper(syms(gid)%name)), 0, 0, 0, &
                      at_line, at_col)
        end if
        call print_items(s)
        io_list_directed = .false.
        call locate(s)
        if (internal .and. rank_of(un) > 0) then
            call locate(un)
            pc = emit(OP_PRINT_END, 0, 0, 0, syms(id)%arr, 0, at_line, at_col)
        else if (internal) then
            ! The record goes to rv, checked against the length of the
            ! variable, then stored unless IOSTAT= reports a condition.
            ln = new_node(N_CALL, nodes(un)%line, nodes(un)%col)
            nodes(ln)%name = 'len'
            call add_kid(ln, un)
            lv = gen_expr(ln)
            j = un
            if (nodes(j)%kind == N_SUBSTR) j = nodes(j)%a
            nm = new_slot(BANK_CHAR, '', .true., sval=nodes(j)%name)
            rv = temp(TY_STR)
            call locate(un)
            pc = emit(OP_PRINT_END, rv%slot, lv%slot, nm, 0, 0, at_line, at_col)
            j = 0
            if (ios /= 0) then
                c = temp(TY_L)
                z = constant_int(0_i8, TY_I4)
                pc = emit(OP_INE, c%slot, ios, z%slot, 0, 0, at_line, at_col)
                j = emit(OP_JMPT, 0, c%slot, 0, 0, 0, at_line, at_col)
            end if
            call locate(un)
            call store_char(un, rv)
            if (j /= 0) call patch_target(j, prog%nc + 1)
        else
            pc = emit(OP_PRINT_END, 0, 0, 0, 0, 0, at_line, at_col)
        end if
        if (nodes(s)%branches /= 0 .and. ios /= 0) call gen_io_branches(s, ios, nodes(s)%c /= 0, .false.)
    end subroutine gen_print

    !> A READ statement s: its unit (standard input, a unit number, or a
    !> CHARACTER variable for an internal READ), its format (compiled at
    !> compile time when it is constant) or NAMELIST group, its options, the
    !> items, and the branches of ERR=, END= and EOR=.
    module recursive subroutine gen_read(s)
        integer, value :: s
        integer :: pc, fid, at, fn, fslot, un, src, ios, usl, noadv, szl, msl, adv, gid
        integer(i8) :: u
        type(format_t) :: fmt
        type(val_t) :: fv, sv, uv, av
        character(:), allocatable :: msg
        usl = 0
        fid = 0
        fslot = 0
        fn = nodes(s)%a
        ! NAMELIST input: list-directed values for the group's objects.
        gid = namelist_of(fn)
        if (gid > 0) then
            call locate(s)
            if (nkids(s) > 0) call error('a namelist READ has no input items')
            if (nodes(s)%d /= 0) call error('ADVANCE= is not allowed in a namelist READ')
            fn = 0
        end if
        if (fn /= 0) then
            if (nodes(fn)%kind == N_STR) then
                call parse_format(nodes(fn)%name, fmt, msg, at)
                if (len(msg) > 0) &
                    call die(nodes(fn)%line, nodes(fn)%col + at, 'invalid format: '//msg, EXIT_SOURCE_ERROR)
                call std_format(nodes(fn)%name, nodes(fn)%line, nodes(fn)%col)
                fid = new_format(fmt)
            else
                if (rank_of(fn) > 0) call error_at(fn, 'a format must be a CHARACTER scalar')
                fv = gen_expr(fn)
                if (fv%ty /= TY_STR) call error_at(fn, 'a format must be * or CHARACTER, not '//type_name(fv%ty))
                fslot = fv%slot
            end if
        end if
        ! The unit: standard input, or a CHARACTER value (an internal READ).
        src = 0
        un = nodes(s)%b
        if (un /= 0) then
            if (is_char_designator(un)) then
                if (rank_of(un) > 0) then
                    ! An array: its elements are the records (minus the array).
                    sv = gen_array(un, TY_NONE)
                    src = -sv%slot
                else
                    sv = gen_expr(un)
                    src = sv%slot
                end if
            else
                if (rank_of(un) > 0) call error_at(un, 'a unit must be an INTEGER scalar')
                usl = 0
                if (is_const_scalar(un)) then
                    u = const_int(un)
                    call locate(un)
                    if (u == 6 .or. u == 0) call error('cannot read from unit '//int_str(u)//', which is for output')
                    if (u /= 5) then
                        uv = constant_int(u, TY_I8)
                        usl = uv%slot
                    end if
                else
                    uv = gen_expr(un)
                    if (.not. is_int(uv%ty)) call error_at(un, 'a unit must be an INTEGER scalar')
                    usl = uv%slot
                end if
            end if
        end if
        if (nodes(s)%name == 'unformatted') then
            call locate(s)
            if (src /= 0) call error('an internal READ needs a format')
            if (usl == 0) call error('an unformatted READ needs a unit number, not *')
            if (nodes(s)%d /= 0) call error('ADVANCE= is not allowed in an unformatted READ')
            ! (Format number -1: unformatted.)
            fid = -1
        end if
        ios = 0
        if (nodes(s)%c /= 0) ios = io_int_var(nodes(s)%c, 'IOSTAT')
        ! Branch labels need the status, in a hidden variable without IOSTAT=.
        if (nodes(s)%branches /= 0 .and. ios == 0) ios = new_slot(BANK_INT, '', .false.)
        noadv = 0
        adv = 0
        if (nodes(s)%d /= 0) then
            call locate(nodes(s)%d)
            if (fn == 0) call error('ADVANCE= needs an explicit format, not *')
            if (src /= 0) call error('ADVANCE= is not allowed in an internal READ')
            if (nodes(nodes(s)%d)%kind == N_STR) then
                select case (lower(trim(adjustl(const_text(nodes(s)%d, 'ADVANCE=')))))
                case ('no'); noadv = 1
                case ('yes')
                case default; call error('ADVANCE= must be "YES" or "NO"')
                end select
            else
                av = gen_expr(nodes(s)%d)
                call locate(nodes(s)%d)
                if (av%ty /= TY_STR) call error('ADVANCE= must be CHARACTER')
                adv = av%slot
            end if
        end if
        szl = 0
        if (nodes(s)%ival /= 0) then
            call locate(int(nodes(s)%ival))
            if (noadv == 0 .and. adv == 0) call error('SIZE= needs ADVANCE="NO"')
            szl = io_int_var(int(nodes(s)%ival), 'SIZE')
        end if
        msl = 0
        if (nodes(s)%op /= 0) msl = io_var(nodes(s)%op, 'IOMSG', 'a CHARACTER')
        if (nodes(s)%modes /= 0) then
            if (nodes(s)%name == 'unformatted' .and. format_modes(s)) &
                call error('DECIMAL=, PAD= and the other modes are only for formatted input')
            call gen_io_modes(s)
        end if
        call locate(s)
        if (noadv == 1 .or. msl /= 0 .or. adv /= 0) pc = emit(OP_READ_OPTS, adv, noadv, szl, msl, 0, at_line, at_col)
        if (gid > 0) call gen_namelist_items(gid)
        call locate(s)
        pc = emit(OP_READ_BEGIN, usl, fid, fslot, src, ios, at_line, at_col)
        io_list_directed = fn == 0 .and. nodes(s)%name /= 'unformatted'
        if (gid > 0) then
            call locate(s)
            pc = emit(OP_NML_READ, 0, new_slot(BANK_CHAR, '', .true., sval=upper(syms(gid)%name)), 0, 0, 0, &
                      at_line, at_col)
        end if
        call read_items(s)
        io_list_directed = .false.
        call locate(s)
        pc = emit(OP_READ_END, 0, 0, 0, 0, 0, at_line, at_col)
        if (nodes(s)%branches /= 0) call gen_io_branches(s, ios, nodes(s)%c /= 0, .true.)
    end subroutine gen_read

    !> A unit or similar value that is a constant: a literal or a named constant.
    !> A BOZ literal constant n where F2023 allows one, given a type: the
    !> expression of an intrinsic assignment, the initialization of an INTEGER
    !> or REAL entity, an item of an INTEGER or REAL array constructor. Its
    !> value is INT(n, KIND=k) or REAL(n, KIND=k) for that type, so this
    !> gives that call (or n itself, for another type, whose error then
    !> says where a BOZ constant may be).
    !> Multiple subscripts (F2023) of array reference n, a(1, @v) or a(@lo:hi),
    !> as ordinary subscripts: @v stands for v(1), ..., v(k), k its size, or
    !> the items of an array constructor. With one @, k is the rank left by
    !> the other subscripts; with more, each needs a size known here. An
    !> expression other than a variable gives $elem(e, i) (element i, 0-based
    !> from the first): it is evaluated for each subscript.
    module recursive subroutine expand_multi(n)
        integer, value :: n
        integer :: i, j, id, nmulti, nother, rank, total, k, m, x, q
        integer, allocatable :: newkids(:), sizes(:)
        logical :: any_multi
        any_multi = .false.
        do i = 1, nkids(n)
            if (nodes(kid(n, i))%kind == N_MULTI) any_multi = .true.
        end do
        if (.not. any_multi) return
        if (nodes(n)%kind == N_SHAPE) then
            ! (Array bounds of a declaration: each size must be known.)
            rank = -1
        else
            id = lookup(nodes(n)%name)
            if (id == 0) call error_at(n, '"'//nodes(n)%name//'" is not an array, so it cannot have a multiple '// &
                                       'subscript (@)')
            rank = syms(id)%rank
            if (rank == 0 .or. syms(id)%proc > 0) &
                call error_at(n, '"'//nodes(n)%name//'" is not an array, so it cannot have a multiple '// &
                              'subscript (@)')
        end if
        nmulti = 0
        nother = 0
        allocate (sizes(nkids(n)))
        sizes = 0
        do i = 1, nkids(n)
            k = kid(n, i)
            if (nodes(k)%kind /= N_MULTI) then
                nother = nother + 1
                cycle
            end if
            nmulti = nmulti + 1
            sizes(i) = known_size(k)
        end do
        if (rank < 0) then
            do i = 1, nkids(n)
                if (nodes(kid(n, i))%kind == N_MULTI .and. sizes(i) < 0) &
                    call error_at(kid(n, i), 'array bounds of a declaration need a size known at compile time '// &
                                  '(an array constructor or an explicit-shape array)')
            end do
            rank = nother + sum(max(sizes, 0))
        else if (nmulti == 1) then
            do i = 1, nkids(n)
                if (nodes(kid(n, i))%kind == N_MULTI) then
                    if (sizes(i) >= 0 .and. sizes(i) /= rank - nother) then
                        if (bounds_context) call error_at(kid(n, i), 'the array bounds give '// &
                                                          int_str(int(sizes(i), kind=i8))//' dimensions where "'// &
                                                          nodes(n)%name//'" has '//int_str(int(rank - nother, kind=i8)))
                        call error_at(kid(n, i), 'the multiple subscript gives '//int_str(int(sizes(i), kind=i8))// &
                                      ' subscripts where "'//nodes(n)%name//'" needs '// &
                                      int_str(int(rank - nother, kind=i8)))
                    end if
                    sizes(i) = rank - nother
                end if
            end do
        else
            do i = 1, nkids(n)
                if (nodes(kid(n, i))%kind == N_MULTI .and. sizes(i) < 0) &
                    call error_at(kid(n, i), 'with more than one multiple subscript, each needs a size known '// &
                                  'at compile time (an array constructor or an explicit-shape array)')
            end do
        end if
        total = nother + sum(max(sizes, 0))
        if (total /= rank) call error_at(n, '"'//nodes(n)%name//'" has rank '//int_str(int(rank, kind=i8))// &
                                         ', but its subscripts give '//int_str(int(total, kind=i8)))
        allocate (newkids(total))
        m = 0
        do i = 1, nkids(n)
            k = kid(n, i)
            if (nodes(k)%kind /= N_MULTI) then
                m = m + 1
                newkids(m) = k
                cycle
            end if
            x = nodes(k)%a
            do j = 1, sizes(i)
                m = m + 1
                if (nodes(x)%kind == N_RANGE) then
                    q = new_node(N_RANGE, nodes(x)%line, nodes(x)%col)
                    if (nodes(x)%a /= 0) call set_a(q, part(nodes(x)%a, j))
                    if (nodes(x)%b /= 0) call set_b(q, part(nodes(x)%b, j))
                    if (nodes(x)%c /= 0) call set_c(q, part(nodes(x)%c, j))
                    newkids(m) = q
                else
                    newkids(m) = part(x, j)
                end if
            end do
        end do
        nodes(n)%kids = newkids
        nodes(n)%nk = total
    contains
        !> The size of a multiple subscript's arrays, if known here (else -1).
        integer function known_size(mk) result(sz)
            integer, value :: mk
            integer :: e
            e = nodes(mk)%a
            if (nodes(e)%kind == N_RANGE) then
                sz = -1
                if (nodes(e)%a /= 0) sz = max(sz, size_of(nodes(e)%a))
                if (nodes(e)%b /= 0) sz = max(sz, size_of(nodes(e)%b))
                if (nodes(e)%c /= 0) sz = max(sz, size_of(nodes(e)%c))
            else
                sz = size_of(e)
            end if
        end function known_size

        integer function size_of(e) result(sz)
            integer, value :: e
            integer :: vid, q2
            sz = -1
            if (nodes(e)%kind == N_ARRAY_CONS) then
                do q2 = 1, nkids(e)
                    if (nodes(kid(e, q2))%kind == N_IMPLIED_DO) return
                end do
                sz = nkids(e)
            else if (nodes(e)%kind == N_NAME) then
                vid = lookup(nodes(e)%name)
                if (vid == 0) return
                if (syms(vid)%rank /= 1 .or. syms(vid)%arr == 0) return
                if (syms(vid)%is_alloc .or. syms(vid)%is_pointer .or. syms(vid)%assumed_shape) return
                if (prog%arrays(syms(vid)%arr)%ext(1) > 0) sz = int(prog%arrays(syms(vid)%arr)%ext(1))
            end if
        end function size_of

        !> Subscript jj of the rank-1 INTEGER array expression e (a scalar:
        !> itself, for each).
        integer function part(e, jj) result(r)
            integer, value :: e, jj
            integer :: ix, vid, sm
            if (nodes(e)%kind == N_INT) then
                r = e
                return
            end if
            if (nodes(e)%kind == N_ARRAY_CONS .and. size_of(e) >= jj .and. nodes(e)%op == 0) then
                r = kid(e, jj)
                return
            end if
            if (nodes(e)%kind == N_NAME) then
                vid = lookup(nodes(e)%name)
                if (vid > 0) then
                    if (syms(vid)%rank /= 1) call error_at(e, 'a multiple subscript must be an INTEGER array '// &
                                                           'of rank 1')
                    ! v(lbound(v, 1) + jj - 1)
                    r = new_node(N_CALL, nodes(e)%line, nodes(e)%col)
                    nodes(r)%name = nodes(e)%name
                    ix = new_node(N_CALL, nodes(e)%line, nodes(e)%col)
                    nodes(ix)%name = 'lbound'
                    call add_kid(ix, e)
                    call add_kid(ix, int_node(1))
                    sm = new_node(N_BINARY, nodes(e)%line, nodes(e)%col)
                    nodes(sm)%op = OP_ADD
                    nodes(sm)%a = ix
                    call set_b(sm, int_node(jj - 1))
                    call add_kid(r, sm)
                    return
                end if
            end if
            if (rank_of(e) /= 1) call error_at(e, 'a multiple subscript must be an INTEGER array of rank 1')
            r = new_node(N_CALL, nodes(e)%line, nodes(e)%col)
            nodes(r)%name = '$elem'
            call add_kid(r, e)
            call add_kid(r, int_node(jj - 1))
        end function part

        integer function int_node(v) result(r)
            integer, value :: v
            r = new_node(N_INT, nodes(n)%line, nodes(n)%col)
            nodes(r)%name = int_str(int(v, kind=i8))
        end function int_node
    end subroutine expand_multi

    !> Array bounds (F2023) in the shape list n (an N_SHAPE, or an object of
    !> ALLOCATE): lo:hi with rank-1 INTEGER arrays lo and hi, or an array hi
    !> alone (lower bounds 1), stand for size(hi) dimensions; as multiple
    !> subscripts, then expanded.
    module recursive subroutine expand_bounds(n)
        integer, value :: n
        integer :: i, k, m, r
        logical :: any
        any = .false.
        do i = 1, nkids(n)
            k = kid(n, i)
            if (nodes(k)%kind == N_RANGE) then
                if (.not. (array_bound(nodes(k)%a) .or. array_bound(nodes(k)%b))) cycle
                if (nodes(k)%a == 0) call set_a(k, one())
                m = new_node(N_MULTI, nodes(k)%line, nodes(k)%col)
                nodes(m)%a = k
            else if (array_bound(k)) then
                r = new_node(N_RANGE, nodes(k)%line, nodes(k)%col)
                call set_a(r, one())
                nodes(r)%b = k
                m = new_node(N_MULTI, nodes(k)%line, nodes(k)%col)
                nodes(m)%a = r
            else
                cycle
            end if
            nodes(n)%kids(i) = m
            any = .true.
        end do
        if (any) then
            bounds_context = .true.
            call expand_multi(n)
            bounds_context = .false.
        end if
    contains
        logical function array_bound(x)
            integer, value :: x
            array_bound = .false.
            if (x == 0) return
            select case (nodes(x)%kind)
            case (N_INT, N_RANGE, N_KWARG, N_MULTI)
                return
            end select
            ! (A reference to a binding, self%rank() say, becomes a call first.)
            call canon_tree(x)
            array_bound = rank_of(x) == 1
        end function array_bound

        integer function one()
            one = new_node(N_INT, nodes(n)%line, nodes(n)%col)
            nodes(one)%name = '1'
        end function one
    end subroutine expand_bounds

    module function boz_as(n, ty) result(c)
        integer, value :: n, ty
        integer :: c, kw, kn
        c = n
        if (nodes(n)%kind /= N_BOZ) return
        if (.not. (is_int(ty) .or. is_real(ty))) return
        if (is_complex(ty)) return
        c = new_node(N_CALL, nodes(n)%line, nodes(n)%col)
        nodes(c)%name = merge('int ', 'real', is_int(ty))
        nodes(c)%name = trim(nodes(c)%name)
        call add_kid(c, n)
        kn = new_node(N_INT, nodes(n)%line, nodes(n)%col)
        nodes(kn)%name = int_str(int(kind_of(ty), kind=i8))
        kw = new_node(N_KWARG, nodes(n)%line, nodes(n)%col)
        nodes(kw)%name = 'kind'
        nodes(kw)%a = kn
        call add_kid(c, kw)
    end function boz_as

    module recursive logical function is_const_scalar(n) result(yes)
        integer, value :: n
        integer :: id
        yes = .false.
        select case (nodes(n)%kind)
        case (N_INT)
            yes = .true.
        case (N_NAME)
            id = lookup(nodes(n)%name)
            if (id > 0) yes = syms(id)%is_param .and. syms(id)%rank == 0
        case (N_UNARY)
            yes = is_const_scalar(nodes(n)%a)
        end select
    end function is_const_scalar

    !> The value of a constant CHARACTER expression, for a specifier such as ADVANCE=.
    module function const_text(n, what) result(text)
        integer, value :: n
        character(*), intent(in) :: what
        character(:), allocatable :: text
        integer :: sl
        if (rank_of(n) > 0) call error_at(n, what//' must be a CHARACTER scalar')
        sl = const_value(n, TY_STR, what)
        text = prog%cinit(sl)%s
    end function const_text

    !> The slot of the variable given to a specifier such as IOSTAT=.
    module integer function io_int_var(n, what) result(slot)
        integer, value :: n
        character(*), intent(in) :: what
        slot = io_var(n, what, 'an INTEGER')
    end function io_int_var

    module integer function io_var(n, what, kind_words) result(slot)
        integer, value :: n
        character(*), intent(in) :: what, kind_words
        integer :: id
        logical :: ok
        call locate(n)
        if (nodes(n)%kind == N_CALL .or. nodes(n)%kind == N_COMPONENT) &
            call error(what//'= into an array element or a component is not supported yet; use a scalar variable')
        if (nodes(n)%kind /= N_NAME) call error(what//'= needs '//kind_words//' variable')
        id = variable(nodes(n)%name)
        select case (kind_words)
        case ('an INTEGER'); ok = is_int(syms(id)%ty)
        case ('a LOGICAL'); ok = is_logical(syms(id)%ty)
        case default; ok = syms(id)%ty == TY_STR
        end select
        if (syms(id)%rank > 0 .or. .not. ok .or. syms(id)%is_param .or. syms(id)%proc > 0) &
            call error(what//'= needs '//kind_words//' variable')
        call check_not_intent_in(id)
        if (syms(id)%active_do) call error('cannot change DO variable "'//syms(id)%name//'" inside its loop')
        slot = syms(id)%slot
    end function io_var

    ! OPEN, CLOSE, INQUIRE, REWIND, BACKSPACE, ENDFILE or FLUSH: evaluate the
    ! specifiers, pass them with OP_IOSPEC, then run the statement.
    ! ------------------------------------------------------------ NAMELIST
    !> A NAMELIST statement: each group a symbol (a later statement in the
    !> same scope adds objects to it).
    module subroutine declare_namelist(s)
        integer, value :: s
        integer :: j, g, id, q
        do j = 1, nkids(s)
            g = kid(s, j)
            call locate(g)
            id = find_in_scope(cur_scope, nodes(g)%name)
            if (id > 0) then
                if (syms(id)%nml == 0) call error('"'//nodes(g)%name//'" is already declared; it cannot be a '// &
                                                  'namelist group too')
                do q = 1, nkids(g)
                    call add_kid(syms(id)%nml, kid(g, q))
                end do
                cycle
            end if
            id = add_symbol(nodes(g)%name, TY_NONE, 0, .false.)
            syms(id)%nml = g
            syms(id)%nml_scope = cur_scope
        end do
    end subroutine declare_namelist

    !> The namelist group that format node fn names (NML=, or a group name
    !> given as the format), or 0.
    module integer function namelist_of(fn) result(id)
        integer, value :: fn
        id = 0
        if (fn == 0) return
        if (nodes(fn)%kind /= N_NAME) return
        id = lookup(nodes(fn)%name)
        if (id > 0) then
            if (syms(id)%nml == 0) id = 0
        end if
        if (id == 0 .and. nodes(fn)%ival == 1) &
            call error_at(fn, '"'//nodes(fn)%name//'" is not a namelist group')
    end function namelist_of

    !> The objects of namelist group gid, for the READ or WRITE that follows:
    !> an OP_NML_ITEM each (a structure, each of its components by name).
    module subroutine gen_namelist_items(gid)
        integer, value :: gid
        integer :: j, id, saved, g
        g = syms(gid)%nml
        saved = cur_scope
        cur_scope = syms(gid)%nml_scope
        do j = 1, nkids(g)
            call locate(kid(g, j))
            id = lookup(nodes(kid(g, j))%name)
            if (id == 0) call error('the namelist object "'//nodes(kid(g, j))%name//'" is not declared')
            call item(id, upper(syms(id)%name))
        end do
        cur_scope = saved
    contains
        recursive subroutine item(id, shown)
            integer, value :: id
            character(*), intent(in) :: shown
            integer :: pc, nm, flags
            if (syms(id)%proc > 0 .or. syms(id)%is_type .or. syms(id)%nml > 0) &
                call error('"'//syms(id)%name//'" cannot be a namelist object: it is not a variable')
            if (syms(id)%is_pointer) call error('the POINTER "'//syms(id)%name//'" in a namelist is not '// &
                                                'supported yet')
            if (syms(id)%ty == TY_DT) then
                if (syms(id)%rank > 0) call error('the array of derived type "'//syms(id)%name// &
                                                  '" in a namelist is not supported yet')
                call components(syms(id)%name, shown, syms(id)%dt)
                return
            end if
            if (is_enum(syms(id)%ty)) call error('"'//syms(id)%name//'", of an enumeration type, cannot be '// &
                                                 'a namelist object yet')
            nm = new_slot(BANK_CHAR, '', .true., sval=shown)
            flags = 0
            if (syms(id)%rank > 0 .or. syms(id)%alloc_scalar) flags = 1
            if (syms(id)%ty == TY_STR .and. syms(id)%cdeferred) flags = 2
            ! (k: the bank times 100 plus the kind.)
            if (flags == 1) then
                pc = emit(OP_NML_ITEM, 0, nm, syms(id)%arr, 1, bank_of(syms(id)%ty)*100 + kind_of(syms(id)%ty), &
                          at_line, at_col)
            else
                pc = emit(OP_NML_ITEM, 0, nm, syms(id)%slot, flags, bank_of(syms(id)%ty)*100 + kind_of(syms(id)%ty), &
                          at_line, at_col)
            end if
        end subroutine item

        !> The components of a structure path (of type dt), each by name; a
        !> component of derived type, its components in turn.
        recursive subroutine components(path, shown, dt)
            character(*), intent(in) :: path, shown
            integer, value :: dt
            integer :: c, cid
            character(:), allocatable :: cn
            do c = 1, dtypes(dt)%ncomp
                cn = dtypes(dt)%comps(c)%name
                if (dtypes(dt)%comps(c)%ty == TY_DT) then
                    if (dtypes(dt)%comps(c)%rank > 0 .or. dtypes(dt)%comps(c)%alloc .or. &
                        dtypes(dt)%comps(c)%ptr_dt > 0) &
                        call error('the structure "'//path//'" in a namelist has a component that is not '// &
                                   'supported there yet')
                    call components(path//'%'//cn, shown//'%'//upper(cn), dtypes(dt)%comps(c)%dt)
                    cycle
                end if
                cid = lookup(path//'%'//cn)
                if (cid == 0) call error('the structure "'//path//'" in a namelist is not supported yet')
                call item(cid, shown//'%'//upper(cn))
            end do
        end subroutine components
    end subroutine gen_namelist_items

    !> The slot of mode specifier e (DECIMAL=, SIGN=, ...; code IO_DECIMAL ...),
    !> a CHARACTER scalar; a constant must be one of the mode's values.
    module recursive integer function mode_slot(e, code) result(slot)
        integer, value :: e, code
        character(:), allocatable :: nm, ok, v
        type(val_t) :: x
        select case (code)
        case (IO_DECIMAL); nm = 'DECIMAL'; ok = 'POINT COMMA'
        case (IO_SIGN); nm = 'SIGN'; ok = 'PLUS SUPPRESS PROCESSOR_DEFINED'
        case (IO_ROUND); nm = 'ROUND'; ok = 'UP DOWN ZERO NEAREST COMPATIBLE PROCESSOR_DEFINED'
        case (IO_DELIM); nm = 'DELIM'; ok = 'APOSTROPHE QUOTE NONE'
        case (IO_PAD); nm = 'PAD'; ok = 'YES NO'
        case (IO_BLANK); nm = 'BLANK'; ok = 'NULL ZERO'
        case default; nm = 'LEADING_ZERO'; ok = 'PRINT SUPPRESS PROCESSOR_DEFINED'
        end select
        if (rank_of(e) > 0) call error_at(e, nm//'= must be a CHARACTER scalar')
        x = gen_expr(e)
        if (x%ty /= TY_STR) call error_at(e, nm//'= must be a CHARACTER scalar')
        if (nodes(e)%kind == N_STR) then
            v = upper(trim(adjustl(nodes(e)%name)))
            if (index(' '//ok//' ', ' '//v//' ') == 0 .or. len(v) == 0) &
                call error_at(e, nm//'="'//nodes(e)%name//'" is not one of '//ok)
        end if
        slot = x%slot
    end function mode_slot

    !> The mode specifiers of READ or WRITE s, for the statement that follows.
    module recursive subroutine gen_io_modes(s)
        integer, value :: s
        integer :: j, k, code, pc, sl
        if (nodes(s)%modes == 0) return
        do j = 1, nkids(nodes(s)%modes)
            k = kid(nodes(s)%modes, j)
            call locate(k)
            if (nodes(k)%name == 'pos') then
                ! POS=, the file position (in bytes from 1) of a stream
                ! where the statement starts.
                if (nodes(s)%name /= 'unformatted') &
                    call error('POS= is supported only in unformatted READ and WRITE statements (not formatted '// &
                               'streams yet)')
                pc = emit(OP_IO_MODE, 0, IO_POS, pos_slot(nodes(k)%a), 0, 0, at_line, at_col)
                cycle
            end if
            select case (nodes(k)%name)
            case ('decimal'); code = IO_DECIMAL
            case ('sign'); code = IO_SIGN
            case ('round'); code = IO_ROUND
            case ('delim'); code = IO_DELIM
            case ('pad'); code = IO_PAD
            case ('blank'); code = IO_BLANK
            case default; code = IO_LEADING_ZERO
            end select
            sl = mode_slot(nodes(k)%a, code)
            call locate(k)
            pc = emit(OP_IO_MODE, 0, code, sl, 0, 0, at_line, at_col)
        end do
    end subroutine gen_io_modes

    !> Whether READ or WRITE s has mode specifiers (DECIMAL= and the others)
    !> besides POS=.
    logical function format_modes(s) result(yes)
        integer, value :: s
        integer :: j
        yes = .false.
        do j = 1, nkids(nodes(s)%modes)
            if (nodes(kid(nodes(s)%modes, j))%name /= 'pos') yes = .true.
        end do
    end function format_modes

    !> The value of POS= expression e, an INTEGER scalar, in an INTEGER(8) slot.
    recursive integer function pos_slot(e) result(slot)
        integer, value :: e
        type(val_t) :: x
        if (rank_of(e) > 0) call error_at(e, 'POS= must be an INTEGER scalar')
        x = gen_expr(e)
        call locate(e)
        if (.not. is_int(x%ty)) call error_at(e, 'POS= must be an INTEGER scalar')
        x = convert(x, TY_I8)
        slot = x%slot
    end function pos_slot

    !> A file-control statement s (OPEN, CLOSE, INQUIRE, REWIND, BACKSPACE,
    !> ENDFILE, FLUSH): checks its specifiers against those the statement
    !> allows, emits OP_IOSPEC for each, then OP_IOCTL; with ERR= the status
    !> is tested afterward.
    module recursive subroutine gen_ioctl(s)
        integer, value :: s
        character(:), allocatable :: stmt, allowed, name, what
        integer :: i, k, e, spec, code, pc, id, nsp, lerr, ios
        integer :: specs(IO_NSPEC), slots(IO_NSPEC), flags(IO_NSPEC)
        logical :: seen(IO_NSPEC)
        type(val_t) :: v, okv, zv
        stmt = nodes(s)%name
        what = upper(stmt)
        select case (stmt)
        case ('open')
            code = IOC_OPEN
            allowed = ' unit newunit file status action position form access iostat iomsg recl decimal sign '// &
                      'round delim pad blank leading_zero '
        case ('close')
            code = IOC_CLOSE
            allowed = ' unit status iostat iomsg '
        case ('inquire')
            code = IOC_INQUIRE
            allowed = ' unit file exist opened number name iostat iomsg action form access position read write '// &
                      'readwrite sequential direct formatted unformatted stream size pos recl decimal sign '// &
                      'round delim pad blank leading_zero nextrec named encoding pending asynchronous '
        case ('rewind')
            code = IOC_REWIND
            allowed = ' unit iostat iomsg '
        case ('backspace')
            code = IOC_BACKSPACE
            allowed = ' unit iostat iomsg '
        case ('endfile')
            code = IOC_ENDFILE
            allowed = ' unit iostat iomsg '
        case default
            code = IOC_FLUSH
            allowed = ' unit iostat iomsg '
        end select
        seen = .false.
        nsp = 0
        lerr = 0
        do i = 1, nkids(s)
            k = kid(s, i)
            name = nodes(k)%name
            e = nodes(k)%a
            call locate(k)
            spec = 0
            select case (name)
            case ('unit'); spec = IO_UNIT
            case ('newunit'); spec = IO_NEWUNIT
            case ('file'); spec = IO_FILE
            case ('status'); spec = IO_STATUS
            case ('action'); spec = IO_ACTION
            case ('position'); spec = IO_POSITION
            case ('form'); spec = IO_FORM
            case ('access'); spec = IO_ACCESS
            case ('iostat'); spec = IO_IOSTAT
            case ('iomsg'); spec = IO_IOMSG
            case ('exist'); spec = IO_EXIST
            case ('opened'); spec = IO_OPENED
            case ('number'); spec = IO_NUMBER
            case ('name'); spec = IO_NAME
            case ('read'); spec = IO_READ
            case ('write'); spec = IO_WRITE
            case ('readwrite'); spec = IO_READWRITE
            case ('sequential'); spec = IO_SEQUENTIAL
            case ('direct'); spec = IO_DIRECT
            case ('formatted'); spec = IO_FORMATTED
            case ('unformatted'); spec = IO_UNFORMATTED
            case ('stream'); spec = IO_STREAM
            case ('size'); spec = IO_SIZE
            case ('pos'); spec = IO_POS
            case ('recl'); spec = IO_RECL
            case ('decimal'); spec = IO_DECIMAL
            case ('sign'); spec = IO_SIGN
            case ('round'); spec = IO_ROUND
            case ('delim'); spec = IO_DELIM
            case ('pad'); spec = IO_PAD
            case ('blank'); spec = IO_BLANK
            case ('leading_zero'); spec = IO_LEADING_ZERO
            case ('nextrec'); spec = IO_NEXTREC
            case ('named'); spec = IO_NAMED
            case ('encoding'); spec = IO_ENCODING
            case ('pending'); spec = IO_PENDING
            case ('asynchronous'); spec = IO_ASYNCHRONOUS
            case ('err')
                ! A label to go to if the statement fails.
                if (nodes(e)%kind /= N_INT) call error('ERR= needs a statement label')
                read (nodes(e)%name, *) lerr
                cycle
            end select
            if (spec == 0 .or. index(allowed, ' '//name//' ') == 0) &
                call error(upper(name)//'= is not supported in '//what//' yet')
            if (seen(spec)) call error(what//' has more than one '//upper(name)//'= specifier')
            seen(spec) = .true.
            nsp = nsp + 1
            specs(nsp) = spec
            flags(nsp) = 0
            ! INQUIRE gives ACTION=, FORM=, ACCESS= and POSITION= to variables.
            if (code == IOC_INQUIRE .and. (spec == IO_ACTION .or. spec == IO_FORM .or. spec == IO_ACCESS .or. &
                                           spec == IO_POSITION)) then
                slots(nsp) = io_var(e, upper(name), 'a CHARACTER')
                id = variable(nodes(e)%name)
                if (syms(id)%cdeferred) flags(nsp) = 1
                cycle
            end if
            if (code == IOC_OPEN .and. spec >= IO_MODE1 .and. spec <= IO_MODE2) then
                ! A connection mode, a CHARACTER value.
                slots(nsp) = mode_slot(e, spec)
                cycle
            end if
            if (code == IOC_OPEN .and. spec == IO_RECL) then
                ! RECL= of OPEN is a value.
                if (rank_of(e) > 0) call error_at(e, 'RECL= must be an INTEGER scalar')
                v = gen_expr(e)
                if (.not. is_int(v%ty)) call error_at(e, 'RECL= must be an INTEGER scalar')
                slots(nsp) = v%slot
                cycle
            end if
            select case (spec)
            case (IO_UNIT)
                if (rank_of(e) > 0) call error_at(e, 'a unit must be an INTEGER scalar')
                v = gen_expr(e)
                if (.not. is_int(v%ty)) call error_at(e, 'a unit must be an INTEGER scalar')
                slots(nsp) = v%slot
            case (IO_FILE, IO_STATUS, IO_ACTION, IO_POSITION, IO_FORM, IO_ACCESS)
                if (rank_of(e) > 0) call error_at(e, upper(name)//'= must be a CHARACTER scalar')
                v = gen_expr(e)
                if (v%ty /= TY_STR) call error_at(e, upper(name)//'= must be a CHARACTER scalar')
                slots(nsp) = v%slot
                if (code == IOC_OPEN .and. spec == IO_ACCESS .and. nodes(e)%kind == N_STR) then
                    if (lower(trim(adjustl(nodes(e)%name))) == 'direct') &
                        call error_at(e, 'ACCESS="DIRECT" files are not supported yet')
                end if
            case (IO_NEWUNIT, IO_IOSTAT, IO_NUMBER, IO_SIZE, IO_POS, IO_RECL, IO_NEXTREC)
                slots(nsp) = io_int_var(e, upper(name))
            case (IO_EXIST, IO_OPENED, IO_NAMED, IO_PENDING)
                slots(nsp) = io_var(e, upper(name), 'a LOGICAL')
            case default
                slots(nsp) = io_var(e, upper(name), 'a CHARACTER')
                id = variable(nodes(e)%name)
                if (syms(id)%cdeferred) flags(nsp) = 1
            end select
        end do
        call locate(s)
        select case (code)
        case (IOC_OPEN)
            if (seen(IO_UNIT) .and. seen(IO_NEWUNIT)) call error('OPEN cannot have both UNIT= and NEWUNIT=')
            if (.not. (seen(IO_UNIT) .or. seen(IO_NEWUNIT))) call error('OPEN needs a unit or NEWUNIT=')
        case (IOC_INQUIRE)
            if (seen(IO_UNIT) .eqv. seen(IO_FILE)) call error('INQUIRE needs either a unit or FILE=')
        case default
            if (.not. seen(IO_UNIT)) call error(what//' needs a unit')
        end select
        ios = 0
        do i = 1, nsp
            if (specs(i) == IO_IOSTAT) ios = slots(i)
        end do
        if (lerr /= 0 .and. ios == 0) then
            ! ERR= without IOSTAT=: the status in a hidden variable.
            ios = new_slot(BANK_INT, '', .false.)
            nsp = nsp + 1
            specs(nsp) = IO_IOSTAT
            slots(nsp) = ios
            flags(nsp) = 0
        end if
        do i = 1, nsp
            pc = emit(OP_IOSPEC, 0, specs(i), slots(i), flags(i), 0, at_line, at_col)
        end do
        pc = emit(OP_IOCTL, 0, code, 0, 0, 0, at_line, at_col)
        if (lerr /= 0) then
            ! A positive status goes to the ERR= label.
            okv = temp(TY_L)
            zv = constant_int(0_i8, TY_I4)
            pc = emit(OP_IGT, okv%slot, ios, zv%slot, 0, 0, at_line, at_col)
            pc = emit(OP_JMPT, 0, okv%slot, 0, 0, 0, at_line, at_col)
            call branch_to(lerr, pc, s)
        end if
    end subroutine gen_ioctl

    module recursive subroutine read_items(parent)
        integer, value :: parent
        integer :: i, item, t
        do i = 1, nkids(parent)
            item = kid(parent, i)
            if (nodes(item)%kind == N_IMPLIED_DO) then
                t = TY_NONE
                call gen_implied_do(item, 3, 0, t, .false.)
            else if (is_struct(item, t)) then
                call struct_items(item, .true.)
            else
                call read_target(item)
            end if
        end do
    end subroutine read_items

    !> Read one item into a variable, an array element, a whole array or a section.
    module recursive subroutine read_target(n)
        integer, value :: n
        integer :: id, pc, idx, t
        type(val_t) :: v
        type(subs_t) :: ss
        call locate(n)
        if (nodes(n)%kind == N_SUBSTR) then
            call read_substring(n, nodes(n)%a, nodes(n)%b)
            return
        end if
        if (nodes(n)%kind /= N_NAME .and. nodes(n)%kind /= N_CALL) call error('a READ item must be a variable')
        if (nodes(n)%kind == N_NAME) then
            id = variable(nodes(n)%name)
        else
            id = lookup(nodes(n)%name)
            if (id == 0) call error('a READ item must be a variable')
        end if
        if (syms(id)%proc > 0) call error('a READ item must be a variable, not the function "'//syms(id)%name//'"')
        if (syms(id)%is_param) call error('cannot read into PARAMETER "'//syms(id)%name//'"')
        call check_not_intent_in(id)
        if (syms(id)%active_do) call error('cannot read into DO variable "'//syms(id)%name//'" inside its loop')
        if (syms(id)%rank > 0 .and. is_enum(syms(id)%ty) .and. rank_of(n) > 0) &
            call error('reading an array of '//type_name(syms(id)%ty)//' is not supported yet; read its elements')
        if (nodes(n)%kind == N_NAME) then
            if (syms(id)%rank > 0) then
                pc = emit(OP_READ_ARRAY, 0, syms(id)%arr, 0, 0, 0, at_line, at_col)
            else
                call emit_read(syms(id)%slot, syms(id)%ty, syms(id)%cdeferred)
            end if
            return
        end if
        if (syms(id)%rank == 0 .or. (syms(id)%ptr_scalar .and. nodes(n)%ival /= -1)) then
            if (syms(id)%ty == TY_STR .and. nkids(n) == 1) then
                if (nodes(kid(n, 1))%kind == N_RANGE) then
                    ! S(I:J) of a CHARACTER scalar.
                    t = new_node(N_NAME, nodes(n)%line, nodes(n)%col)
                    nodes(t)%name = nodes(n)%name
                    call read_substring(n, t, kid(n, 1))
                    return
                end if
            end if
            if (syms(id)%rank == 0) call error('"'//syms(id)%name//'" is not an array')
        end if
        if (rank_of(n) == 0) then
            ! An element: read into a copy (which keeps its value for a null
            ! value), then store it back.
            idx = gen_index(n, id)
            v = temp(syms(id)%ty)
            pc = emit(OP_ALOADX, v%slot, syms(id)%arr, idx, 0, 0, at_line, at_col)
            call emit_read(v%slot, v%ty, .false.)
            pc = emit(OP_ASTOREX, 0, syms(id)%arr, idx, v%slot, 0, at_line, at_col)
        else
            ss = eval_subscripts(n, id)
            t = new_temp_array(rank_of(n), syms(id)%ty)
            call locate(n)
            call emit_section(syms(id)%arr, ss)
            pc = emit(OP_SEC_GETX, t, 0, 0, 0, 0, at_line, at_col)
            pc = emit(OP_READ_ARRAY, 0, t, 0, 0, 0, at_line, at_col)
            call emit_section(syms(id)%arr, ss)
            pc = emit(OP_SEC_SETX, 0, t, 0, 0, 0, at_line, at_col)
        end if
    end subroutine read_target

    !> Read one item into substring n (of designator base, range r): into a
    !> hidden CHARACTER variable of the substring's length (blanks, as the
    !> substring's value may be undefined), then assigned to the substring.
    module recursive subroutine read_substring(n, base, r)
        integer, value :: n, base, r
        integer :: lo, hi, ln, rep, blank, h, a, id
        integer, save :: count = 0
        character(:), allocatable :: hname
        count = count + 1
        hname = '$read'//int_str(int(count, kind=i8))
        ! Its length: hi - lo + 1, hi the base's length when absent.
        if (nodes(r)%a /= 0) then
            lo = nodes(r)%a
        else
            lo = new_node(N_INT, nodes(n)%line, nodes(n)%col)
            nodes(lo)%name = '1'
            nodes(lo)%ival = 1
        end if
        if (nodes(r)%b /= 0) then
            hi = nodes(r)%b
        else
            hi = new_node(N_CALL, nodes(n)%line, nodes(n)%col)
            nodes(hi)%name = 'len'
            call add_kid(hi, base)
        end if
        ln = new_node(N_BINARY, nodes(n)%line, nodes(n)%col)
        nodes(ln)%op = OP_SUB
        nodes(ln)%a = hi
        nodes(ln)%b = lo
        blank = new_node(N_INT, nodes(n)%line, nodes(n)%col)
        nodes(blank)%name = '1'
        nodes(blank)%ival = 1
        a = new_node(N_BINARY, nodes(n)%line, nodes(n)%col)
        nodes(a)%op = OP_ADD
        nodes(a)%a = ln
        nodes(a)%b = blank
        blank = new_node(N_STR, nodes(n)%line, nodes(n)%col)
        nodes(blank)%name = ' '
        rep = new_node(N_CALL, nodes(n)%line, nodes(n)%col)
        nodes(rep)%name = 'repeat'
        call add_kid(rep, blank)
        call add_kid(rep, a)
        id = add_symbol(hname, TY_STR, new_slot(BANK_CHAR, hname, .false., sval=''), .false.)
        syms(id)%cdeferred = .true.
        h = new_node(N_NAME, nodes(n)%line, nodes(n)%col)
        nodes(h)%name = hname
        a = new_node(N_ASSIGN, nodes(n)%line, nodes(n)%col)
        nodes(a)%a = h
        nodes(a)%b = rep
        call gen_assign(a)
        call locate(n)
        call emit_read(syms(id)%slot, TY_STR, .false.)
        h = new_node(N_NAME, nodes(n)%line, nodes(n)%col)
        nodes(h)%name = hname
        a = new_node(N_ASSIGN, nodes(n)%line, nodes(n)%col)
        nodes(a)%a = n
        nodes(a)%b = h
        call gen_assign(a)
    end subroutine read_substring

    module subroutine emit_read(slot, ty, deferred)
        integer, value :: slot, ty
        logical, intent(in) :: deferred
        integer :: pc
        if (is_enum(ty)) then
            ! Its ordinal, with an I edit descriptor (F2023), checked.
            call check_opaque(ty, 'an input item')
            if (io_list_directed) call error('a variable of '//type_name(ty)//' cannot be a list-directed input '// &
                                             'item; read with an I edit descriptor')
            pc = emit(OP_READ_INT, slot, 0, 0, 0, 4, at_line, at_col)
            pc = emit(OP_CALL_INTRINSIC, slot, slot, 1, S_ENUM_MAKE, enums(ty - TY_ENUM0)%n, at_line, at_col)
            return
        end if
        select case (ty)
        case (TY_I4, TY_I8, TY_I1, TY_I2); pc = emit(OP_READ_INT, slot, 0, 0, 0, kind_of(ty), at_line, at_col)
        case (TY_R4, TY_R8, TY_R16); pc = emit(OP_READ_REAL, slot, 0, 0, 0, kind_of(ty), at_line, at_col)
        case (TY_L, TY_L1, TY_L2, TY_L8); pc = emit(OP_READ_LOG, slot, 0, 0, 0, kind_of(ty), at_line, at_col)
        case (TY_C4, TY_C8, TY_C16); pc = emit(OP_READ_COMPLEX, slot, 0, 0, 0, kind_of(ty), at_line, at_col)
        case default; pc = emit(OP_READ_CHAR, slot, 0, merge(0, 1, deferred), 0, 0, at_line, at_col)
        end select
    end subroutine emit_read

    !> Node n names a CHARACTER variable, element or substring (an internal file).
    module logical function is_char_designator(n)
        integer, value :: n
        integer :: id, base
        is_char_designator = .false.
        base = n
        if (nodes(n)%kind == N_SUBSTR) base = nodes(n)%a
        if (nodes(base)%kind /= N_NAME .and. nodes(base)%kind /= N_CALL) return
        id = lookup(nodes(base)%name)
        if (id == 0) return
        if (syms(id)%proc > 0) return
        is_char_designator = syms(id)%ty == TY_STR
    end function is_char_designator

    module recursive subroutine print_items(parent)
        integer, value :: parent
        integer :: i, item, t
        do i = 1, nkids(parent)
            item = kid(parent, i)
            if (nodes(item)%kind == N_IMPLIED_DO) then
                t = TY_NONE
                call gen_implied_do(item, 1, 0, t, .false.)
            else if (is_struct(item, t)) then
                call struct_items(item, .false.)
            else
                call print_one(item)
            end if
        end do
    end subroutine print_items

    !> One output item of a PRINT or WRITE: an array (each element an item), a
    !> structure (its components), or a scalar, by its type.
    module recursive subroutine print_one(item)
        integer, value :: item
        integer :: pc
        type(val_t) :: v
        do
            if (rank_of(item) > 0) then
                v = gen_array(item, TY_NONE)
                call locate(item)
                call check_enum_item(v%ty)
                pc = emit(OP_PRINT_ARRAY, 0, v%slot, 0, 0, 0, at_line, at_col)
            else
                v = gen_expr(item)
                call locate(item)
                call check_enum_item(v%ty)
                ! Formatted, a value of an enumeration type is its ordinal.
                if (is_enum(v%ty)) v%ty = TY_I4
                select case (v%ty)
                case (TY_I4, TY_I8, TY_I1, TY_I2)
                    pc = emit(OP_PRINT_INT, 0, v%slot, 0, 0, kind_of(v%ty), at_line, at_col)
                case (TY_R4, TY_R8, TY_R16)
                    pc = emit(OP_PRINT_REAL, 0, v%slot, 0, 0, kind_of(v%ty), at_line, at_col)
                case (TY_C4, TY_C8, TY_C16)
                    pc = emit(OP_PRINT_COMPLEX, 0, v%slot, 0, 0, kind_of(v%ty), at_line, at_col)
                case (TY_L, TY_L1, TY_L2, TY_L8)
                    pc = emit(OP_PRINT_LOGICAL, 0, v%slot, 0, 0, kind_of(v%ty), at_line, at_col)
                case (TY_STR)
                    pc = emit(OP_PRINT_STR, 0, v%slot, 0, 0, 0, at_line, at_col)
                end select
            end if
            exit
        end do
    contains
        subroutine check_enum_item(ty)
            integer, value :: ty
            call check_opaque(ty, 'an output item')
            if (is_enum(ty) .and. io_list_directed) &
                call error('a value of '//type_name(ty)//' cannot be a list-directed output item; '// &
                           'use INT for its ordinal, or an I edit descriptor')
        end subroutine check_enum_item
    end subroutine print_one

    module recursive subroutine gen_stop(s)
        integer, value :: s
        integer :: pc, how, a, d, b
        type(val_t) :: v
        d = int(nodes(s)%ival)
        how = 0
        a = 0
        if (nodes(s)%a /= 0) then
            v = gen_expr(nodes(s)%a)
            call locate(s)
            if (v%ty == TY_STR) then
                how = 2
            else if (is_int(v%ty)) then
                how = 1
            else
                call error('a STOP code must be INTEGER or CHARACTER, not '//type_name(v%ty))
            end if
            a = v%slot
        end if
        b = 0
        if (nodes(s)%b /= 0) then
            v = gen_expr(nodes(s)%b)
            call locate(s)
            if (.not. is_logical(v%ty)) call error('QUIET= must be LOGICAL, not '//type_name(v%ty))
            b = v%slot
        end if
        pc = emit(OP_STOP, d, a, b, 0, how, at_line, at_col)
    end subroutine gen_stop

    ! ------------------------------------------------------------ expressions
    !> Compile scalar expression n: the code that computes it, and the slot
    !> and type of its value. In an element loop (cur_loop), arrays give their
    !> current element and parts prepared before the loop are reused. Array
    !> expressions go through gen_array instead.
    module recursive function gen_expr(n) result(v)
        integer, value :: n
        type(val_t) :: v
        integer :: id, pc, k
        type(val_t) :: av, x
        call locate(n)
        if (cur_loop /= 0 .and. n <= size(prep_loop)) then
            if (prep_loop(n) == cur_loop) then
                if (prep_kind(n) == 1) then
                    v = val_t(prep_slot(n), prep_ty(n))
                else
                    v = temp(prep_ty(n))
                    pc = emit(OP_ALOAD, v%slot, prep_slot(n), cur_idx, 0, 0, at_line, at_col)
                end if
                return
            end if
        end if
        select case (nodes(n)%kind)
        case (N_INT)
            v = int_literal(n)
        case (N_BOZ)
            call error_at(n, BOZ_PLACES)
        case (N_REAL)
            v = real_literal(n)
        case (N_CPLX)
            v = complex_literal(n)
        case (N_LOGIC)
            ! (.true._k: name = k.)
            v%ty = TY_L
            if (len(nodes(n)%name) > 0) then
                k = literal_kind(nodes(n)%name)
                if (k /= 1 .and. k /= 2 .and. k /= 4 .and. k /= 8) &
                    call error('LOGICAL kind '//int_str(int(k, kind=i8))//' is not supported; sfort has LOGICAL kinds 1, '// &
                               '2, 4 and 8')
                v%ty = logical_type(k)
            end if
            v%slot = new_slot(BANK_LOGICAL, '', .true., lval=nodes(n)%ival == 1)
        case (N_STR)
            ! (Its kind, b of kind_'text', must be 1: sfort has no other.)
            if (nodes(n)%b /= 0) then
                k = literal_kind(nodes(nodes(n)%b)%name)
                if (k /= 1) call error_at(n, 'CHARACTER kind '//int_str(int(k, kind=i8))//' is not supported (use 1)')
            end if
            v%ty = TY_STR
            v%slot = new_slot(BANK_CHAR, '', .true., sval=nodes(n)%name)
        case (N_COND)
            v = gen_conditional(n)
        case (N_MULTI)
            call error_at(n, 'a multiple subscript, @v, can only be a subscript of an array')
        case (N_NAME)
            if (nodes(n)%name == '$nil') call error_at(n, '.NIL. can only be an alternative of a conditional '// &
                                                       'argument in a CALL statement')
            id = lookup(nodes(n)%name)
            if (id > 0) then
                if (syms(id)%enum > 0) call error('"'//syms(id)%name//'" is an enumeration type, not a value')
                if (syms(id)%ieee > 0) call error('"'//syms(id)%name//'" is a procedure of IEEE_ARITHMETIC; '// &
                                                  'call it with arguments')
                if (syms(id)%ieee == -1) call error('C_SIZEOF is a function; call it with an argument')
                if (syms(id)%ieee < -1) call error(upper(trim(CBIND_NAMES(-syms(id)%ieee)))// &
                                                   ' is a procedure of ISO_C_BINDING; call it with arguments')
            end if
            id = named(n)
            if (syms(id)%ty == TY_DT .and. syms(id)%proc == 0) &
                call error('the structure "'//syms(id)%name//'" cannot be used here; refer to one of its components')
            if (syms(id)%is_type) call error('"'//syms(id)%name//'" is a type, not a variable')
            if (syms(id)%proc > 0) then
                if (procs(syms(id)%proc)%is_sub) call error('"'//syms(id)%name//'" is a subroutine; call it with CALL')
                call error('"'//syms(id)%name//'" is a function; call it with arguments, as in '// &
                           syms(id)%name//'(...)')
            end if
            if (syms(id)%ptr_scalar .and. syms(id)%target_dummy) then
                ! A component of a TARGET structure dummy, a pointer to the
                ! actual's (a handle or CLASS(*) value, where the variable
                ! itself is taken): its value.
                v = gen_expr(deref(n))
                return
            end if
            if (syms(id)%rank > 0) call error('the array "'//syms(id)%name//'" cannot be used here; a scalar is required')
            v = val_t(syms(id)%slot, syms(id)%ty)
        case (N_UNARY)
            v = gen_unary(n)
        case (N_BINARY)
            v = gen_binary(n)
        case (N_CALL)
            call ieee_resolve(n)
            ! (SOURCE_LINE and the like of ISO_FORTRAN_ENV: now a literal.)
            if (nodes(n)%kind /= N_CALL) then
                v = gen_expr(n)
                return
            end if
            if (nodes(n)%name == '$elem') then
                ! Element k of an array value (from a multiple subscript).
                av = gen_array(kid(n, 1), TY_NONE)
                x = gen_expr(kid(n, 2))
                call locate(n)
                v = temp(av%ty)
                pc = emit(OP_ALOAD, v%slot, av%slot, x%slot, 0, 0, at_line, at_col)
                return
            end if
            id = lookup(nodes(n)%name)
            if (id > 0) then
                if (syms(id)%enum > 0) then
                    v = gen_enum_ctor(n, syms(id)%enum)
                    return
                end if
                if (syms(id)%is_type) call error('a structure constructor such as '//nodes(n)%name// &
                                                 '(...) can only be assigned, passed as an argument or printed')
                if (syms(id)%ty == TY_DT .and. syms(id)%proc == 0) &
                    call error('the structure "'//nodes(n)%name//'" cannot be used here; refer to one of its components')
                if (syms(id)%proc > 0) then
                    if (procs(syms(id)%proc)%rty == TY_DT) &
                        call error('the result of "'//nodes(n)%name//'" is a structure; it can only be assigned, '// &
                                   'passed as an argument or printed')
                    ! Inside an element loop an elemental function is called per element.
                    if (rank_of(n) > 0 .and. (cur_loop == 0 .or. .not. procs(syms(id)%proc)%elemental)) &
                        call error('the result of "'//nodes(n)%name// &
                                                   '" is an array; a scalar is required here')
                    v = gen_user_call(n, syms(id)%proc)
                    return
                end if
                if (syms(id)%rank == 0 .and. syms(id)%ty == TY_STR) then
                    v = gen_substring(n, named(n))
                    return
                end if
                if (syms(id)%rank > 0) then
                    if (rank_of(n) > 0) call error('an array section cannot be used here; a scalar is required')
                    v = gen_element(n, named(n))
                    return
                end if
            end if
            if (is_array_intrinsic(nodes(n)%name)) then
                if (rank_of(n) > 0) call error('the result of '//upper(nodes(n)%name)// &
                                               ' is an array; a scalar is required here')
                v = gen_array_intrinsic_scalar(n)
            else
                v = gen_call(n)
            end if
        case (N_SUBSTR)
            if (nodes(nodes(n)%a)%kind == N_STR) then
                ! A substring of a constant, "abc"(i:j).
                v = gen_expr(nodes(n)%a)
                v = substring_of(v, nodes(n)%b)
                return
            end if
            ! a(k)(i:j)
            id = lookup(nodes(nodes(n)%a)%name)
            if (id == 0) call error('"'//nodes(nodes(n)%a)%name//'" is not an array')
            if (syms(id)%rank == 0 .or. syms(id)%ty /= TY_STR) &
                call error('"'//nodes(nodes(n)%a)%name//'" is not a CHARACTER array')
            if (rank_of(nodes(n)%a) > 0) then
                ! An element of a(:)(i:j), in the loop over its elements.
                if (cur_loop == 0) call error('internal error: substring of an array section outside a loop')
                v = gen_expr(nodes(n)%a)
            else
                v = gen_element(nodes(n)%a, named(nodes(n)%a))
            end if
            v = substring_of(v, nodes(n)%b)
        case (N_COMPONENT)
            call error('the structure component "'//nodes(n)%name//'" cannot be used here; refer to one of its components')
        case (N_ARRAY_CONS)
            call error('an array constructor cannot be used here; a scalar is required')
        case (N_IMPLIED_DO)
            call error('an implied-DO is only valid in an array constructor or an output list')
        case (N_RANGE)
            call error('a subscript triplet is only valid in an array subscript')
        case default
            call error('keyword arguments are only valid in an argument list')
        end select
    end function gen_expr

    !> s(i:j) for CHARACTER scalar id at node n.
    module recursive function gen_substring(n, id) result(v)
        integer, value :: n, id
        type(val_t) :: v
        if (nkids(n) /= 1) call error_at(n, '"'//syms(id)%name//'" is a CHARACTER scalar; a substring has the form '// &
                                         syms(id)%name//'(i:j)')
        v = substring_of(val_t(syms(id)%slot, TY_STR), kid(n, 1))
    end function gen_substring

    module recursive function substring_of(s, r) result(v)
        type(val_t), intent(in) :: s
        integer, value :: r
        type(val_t) :: v
        integer :: lo, hi, pc
        call substring_range_node(r, lo, hi)
        v = temp(TY_STR)
        pc = emit(OP_SUBSTR, v%slot, s%slot, lo, hi, 0, at_line, at_col)
    end function substring_of

    !> Symbol of the variable or named constant named by node n (N_NAME or
    !> N_CALL). In a constant expression only named constants and implied-DO
    !> variables of array constructors may appear.
    module integer function named(n) result(id)
        integer, value :: n
        if (const_mode) then
            id = lookup(nodes(n)%name)
            if (id == 0) call error('"'//nodes(n)%name//'" is not a named constant')
            if (syms(id)%proc > 0) &
                call error('function "'//nodes(n)%name//'" cannot be used in a constant expression')
            if (.not. syms(id)%is_param .and. .not. syms(id)%is_implied) &
                call error('"'//nodes(n)%name//'" is a variable, not a named constant')
        else
            id = variable(nodes(n)%name)
        end if
    end function named

    module function int_literal(n) result(v)
        integer, value :: n
        type(val_t) :: v
        character(:), allocatable :: text, digits, suffix
        integer :: u, i, k
        integer(i8) :: value, dig
        text = nodes(n)%name
        u = index(text, '_')
        if (u > 0) then
            digits = text(1:u - 1)
            suffix = text(u + 1:)
            k = literal_kind(suffix)
        else
            digits = text
            k = 4
        end if
        if (k /= 1 .and. k /= 2 .and. k /= 4 .and. k /= 8) call error(kind_message('INTEGER', k))
        value = 0
        do i = 1, len(digits)
            dig = iachar(digits(i:i)) - iachar('0')
            if (value > (huge(value) - dig)/10) call error('INTEGER literal '//digits//' is too large for any kind')
            value = value*10 + dig
        end do
        if (k == 4 .and. value > 2147483647_i8) &
            call error('INTEGER literal '//digits//' is too large for INTEGER(4); use an _8 kind suffix')
        if (k < 4 .and. value > maskr(8*k - 1, kind=i8)) &
            call error('INTEGER literal '//digits//' is too large for INTEGER('//int_str(int(k, kind=i8))//')')
        v = constant_int(value, int_type(k))
    end function int_literal

    !> Kind from a literal suffix: digits or the name of an INTEGER PARAMETER.
    module integer function literal_kind(suffix) result(k)
        character(*), intent(in) :: suffix
        integer :: id, ios
        if (verify(suffix, '0123456789') == 0) then
            read (suffix, *, iostat=ios) k
            return
        end if
        id = lookup(suffix)
        if (id == 0) call error('kind parameter "'//suffix//'" is not declared')
        if (.not. syms(id)%is_param .or. .not. is_int(syms(id)%ty)) &
            call error('kind "'//suffix//'" must be an INTEGER PARAMETER')
        k = int(prog%iinit(syms(id)%slot))
    end function literal_kind

    !> REAL literal n as a constant: its kind from the suffix or a D exponent,
    !> its value as compiled code rounds it.
    module function real_literal(n) result(v)
        integer, value :: n
        type(val_t) :: v
        character(:), allocatable :: text
        integer :: u, k, i, ios
        real(sp) :: x4
        real(dp) :: x8
        real(qp) :: x16
        text = nodes(n)%name
        k = 4
        u = index(text, '_')
        if (u > 0) then
            k = literal_kind(text(u + 1:))
            text = text(1:u - 1)
            if (index(text, 'd') > 0) call error('a REAL literal cannot have both a D exponent and a kind suffix')
        end if
        i = index(text, 'd')
        if (i > 0) then
            k = 8
            text(i:i) = 'e'
        end if
        if (k == 4) then
            read (text, *, iostat=ios) x4
            if (ios /= 0) call error('invalid REAL literal')
            v = constant_real(real(x4, kind=dp), TY_R4)
        else if (k == 8) then
            read (text, *, iostat=ios) x8
            if (ios /= 0) call error('invalid REAL literal')
            v = constant_real(x8, TY_R8)
        else if (k == 16) then
            read (text, *, iostat=ios) x16
            if (ios /= 0) call error('invalid REAL literal')
            v = constant_quad(x16)
        else
            call error(kind_message('REAL', k))
        end if
    end function real_literal

    !> Unary operation n on a scalar: .NOT., + (a copy of the value), or -.
    module recursive function gen_unary(n) result(v)
        integer, value :: n
        type(val_t) :: v
        type(val_t) :: x
        integer :: pc
        x = gen_expr(nodes(n)%a)
        call locate(n)
        if (nodes(n)%op == OP_DEFINED) call error_at(n, 'operator '//nodes(n)%name//' is not defined; it '// &
                                                     'needs an INTERFACE OPERATOR('//nodes(n)%name//') block')
        select case (nodes(n)%op)
        case (OP_NOT)
            if (.not. is_logical(x%ty)) call error('the operand of .NOT. must be LOGICAL, not '//type_name(x%ty))
            v = temp(x%ty)
            pc = emit(OP_LNOT, v%slot, x%slot, 0, 0, 0, at_line, at_col)
        case (OP_PLUS)
            if (nodes(n)%ival == 1) then
                ! (x): a copy of the value, of any type.
                v = temp(x%ty)
                pc = emit(mov_op(x%ty), v%slot, x%slot, 0, 0, 0, at_line, at_col)
                return
            end if
            if (.not. is_numeric(x%ty)) call error('the operand of unary + must be numeric, not '//type_name(x%ty))
            v = x
        case default
            if (.not. is_numeric(x%ty)) call error('the operand of unary - must be numeric, not '//type_name(x%ty))
            ! (Of a constant, a constant, as -149 in 2.0**(-149), which
            ! gen_power folds; not the most negative INTEGER, which overflows.)
            if (is_int(x%ty) .and. const_slot(BANK_INT, x%slot)) then
                if (prog%iinit(x%slot) > -huge(1_i8)) then
                    if (kind_of(x%ty) == 8 .or. prog%iinit(x%slot) > -2_i8**(8*kind_of(x%ty) - 1)) then
                        v = constant_int(-prog%iinit(x%slot), x%ty)
                        return
                    end if
                end if
            else if ((x%ty == TY_R4 .or. x%ty == TY_R8) .and. const_slot(BANK_REAL, x%slot)) then
                v = constant_real(-prog%rinit(x%slot), x%ty)
                return
            end if
            v = temp(x%ty)
            if (is_int(x%ty)) then
                pc = emit(OP_INEG, v%slot, x%slot, 0, 0, kind_of(x%ty), at_line, at_col)
            else if (is_complex(x%ty)) then
                pc = emit(OP_ZNEG, v%slot, x%slot, 0, 0, kind_of(x%ty), at_line, at_col)
            else
                pc = emit(OP_RNEG, v%slot, x%slot, 0, 0, kind_of(x%ty), at_line, at_col)
            end if
        end select
    end function gen_unary

    module function op_symbol(op) result(s)
        integer, value :: op
        character(:), allocatable :: s
        select case (op)
        case (OP_ADD); s = '+'
        case (OP_SUB); s = '-'
        case (OP_MUL); s = '*'
        case (OP_DIV); s = '/'
        case (OP_POW); s = '**'
        case (OP_EQ); s = '=='
        case (OP_NE); s = '/='
        case (OP_LT); s = '<'
        case (OP_LE); s = '<='
        case (OP_GT); s = '>'
        case (OP_GE); s = '>='
        case (OP_AND); s = '.AND.'
        case (OP_OR); s = '.OR.'
        case (OP_EQV); s = '.EQV.'
        case (OP_NEQV); s = '.NEQV.'
        case default; s = '//'
        end select
    end function op_symbol

    !> Binary operation n on scalars: arithmetic, comparison, concatenation and
    !> the logical operators (.AND. and .OR. short-circuit), with the operands
    !> converted to a common type. (Defined operators were replaced by calls
    !> before; one left here has no interface, an error.)
    module recursive function gen_binary(n) result(v)
        integer, value :: n
        type(val_t) :: v
        type(val_t) :: x, y
        integer :: op, pc, t, jump

        op = nodes(n)%op
        if (op == OP_DEFINED) call error_at(n, 'operator '//nodes(n)%name//' is not defined; it needs an '// &
                                            'INTERFACE OPERATOR('//nodes(n)%name//') block')
        if (op == OP_AND .or. op == OP_OR) then
            ! Short-circuit: the right operand is evaluated only when needed.
            x = gen_expr(nodes(n)%a)
            call locate(n)
            if (.not. is_logical(x%ty)) call error('the operands of '//op_symbol(op)//' must be LOGICAL, not '//type_name(x%ty))
            ! (Of the larger kind of the operands: known once the second is
            ! compiled, and the same slot whatever its kind.)
            v = temp(TY_L)
            pc = emit(OP_MOVL, v%slot, x%slot, 0, 0, 0, at_line, at_col)
            if (op == OP_AND) then
                jump = emit(OP_JMPF, 0, x%slot, 0, 0, 0, at_line, at_col)
            else
                jump = emit(OP_JMPT, 0, x%slot, 0, 0, 0, at_line, at_col)
            end if
            y = gen_expr(nodes(n)%b)
            call locate(n)
            if (.not. is_logical(y%ty)) call error('the operands of '//op_symbol(op)//' must be LOGICAL, not '//type_name(y%ty))
            pc = emit(OP_MOVL, v%slot, y%slot, 0, 0, 0, at_line, at_col)
            call patch_target(jump, prog%nc + 1)
            v%ty = logical_type(max(kind_of(x%ty), kind_of(y%ty)))
            return
        end if

        x = gen_expr(nodes(n)%a)
        y = gen_expr(nodes(n)%b)
        call locate(n)

        select case (op)
        case (OP_EQV, OP_NEQV)
            if (.not. is_logical(x%ty) .or. .not. is_logical(y%ty)) &
                call error('the operands of '//op_symbol(op)//' must be LOGICAL')
            v = temp(logical_type(max(kind_of(x%ty), kind_of(y%ty))))
            pc = emit(merge(OP_LEQV, OP_LNEQV, op == OP_EQV), v%slot, x%slot, y%slot, 0, 0, at_line, at_col)
        case (OP_CONCAT)
            if (x%ty /= TY_STR .or. y%ty /= TY_STR) &
                call error('the operands of // must be CHARACTER, not '//type_name(x%ty)//' and '//type_name(y%ty))
            v = temp(TY_STR)
            pc = emit(OP_CCAT, v%slot, x%slot, y%slot, 0, 0, at_line, at_col)
        case (OP_EQ, OP_NE, OP_LT, OP_LE, OP_GT, OP_GE)
            if (is_logical(x%ty) .and. is_logical(y%ty)) &
                call error('LOGICAL values are compared with .EQV. or .NEQV., not '//op_symbol(op))
            if (x%ty == TY_STR .and. y%ty == TY_STR) then
                v = temp(TY_L)
                pc = emit(OP_CCMP, v%slot, x%slot, y%slot, op - OP_EQ + 1, 0, at_line, at_col)
                return
            end if
            if (is_enum(x%ty) .or. is_enum(y%ty)) then
                ! Values of one enumeration type compare by their ordinals.
                if (x%ty /= y%ty) call error('cannot compare '//type_name(x%ty)//' with '//type_name(y%ty))
                if (enums(x%ty - TY_ENUM0)%c_pointer) &
                    call error('values of '//type_name(x%ty)//' cannot be compared; C_ASSOCIATED compares them')
                if (enums(x%ty - TY_ENUM0)%opaque) then
                    if (op /= OP_EQ .and. op /= OP_NE) &
                        call error('values of '//type_name(x%ty)//' can only be compared with == and /=')
                    if (lookup('operator('//op_symbol(op)//')') == 0) &
                        call error('OPERATOR('//op_symbol(op)//') of IEEE_ARITHMETIC is not accessible; '// &
                                   'add it to the ONLY list')
                end if
                v = temp(TY_L)
                pc = emit(compare_op(op, .true.), v%slot, x%slot, y%slot, 0, 0, at_line, at_col)
                return
            end if
            if (.not. is_numeric(x%ty) .or. .not. is_numeric(y%ty)) &
                call error('cannot compare '//type_name(x%ty)//' with '//type_name(y%ty))
            t = common_type(x%ty, y%ty)
            x = convert(x, t)
            y = convert(y, t)
            v = temp(TY_L)
            if (is_complex(t)) then
                if (op /= OP_EQ .and. op /= OP_NE) &
                    call error('COMPLEX values cannot be compared with '//op_symbol(op)//'; only == and /= apply')
                pc = emit(merge(OP_ZEQ, OP_ZNE, op == OP_EQ), v%slot, x%slot, y%slot, 0, kind_of(t), at_line, at_col)
                return
            end if
            pc = emit(compare_op(op, is_int(t)), v%slot, x%slot, y%slot, 0, merge(16, 0, t == TY_R16), at_line, at_col)
        case (OP_POW)
            v = gen_power(x, y)
        case default
            v = arith_vals(op, x, y)
        end select
    end function gen_binary

    !> (re, im): the parts are INTEGER or REAL; the kind is the larger REAL kind.
    module recursive function complex_literal(n) result(v)
        integer, value :: n
        type(val_t) :: v, x, y
        integer :: k, pc
        if (.not. is_const_part(nodes(n)%a) .or. .not. is_const_part(nodes(n)%b)) &
            call error_at(n, 'the parts of a COMPLEX constant (re, im) must be constants; use CMPLX(x, y) '// &
                          'for other values')
        x = gen_expr(nodes(n)%a)
        y = gen_expr(nodes(n)%b)
        call locate(n)
        if (.not. (is_int(x%ty) .or. is_real(x%ty)) .or. .not. (is_int(y%ty) .or. is_real(y%ty))) &
            call error('the parts of a COMPLEX constant must be INTEGER or REAL')
        k = 4
        if (is_real(x%ty)) k = max(k, kind_of(x%ty))
        if (is_real(y%ty)) k = max(k, kind_of(y%ty))
        x = convert(x, real_type(k))
        y = convert(y, real_type(k))
        v = temp(complex_type(k))
        pc = emit(OP_ZCMPLX, v%slot, x%slot, y%slot, 0, k, at_line, at_col)
    end function complex_literal

    !> A literal or named constant, possibly signed.
    module recursive logical function is_const_part(n) result(yes)
        integer, value :: n
        select case (nodes(n)%kind)
        case (N_REAL)
            yes = .true.
        case (N_UNARY)
            yes = nodes(n)%op /= OP_NOT .and. is_const_part(nodes(n)%a)
        case default
            yes = is_const_scalar(n)
        end select
    end function is_const_part

    !> x op y for numeric values and op one of + - * /.
    module function arith_vals(op, x0, y0) result(v)
        integer, value :: op
        type(val_t), intent(in) :: x0, y0
        type(val_t) :: v, x, y
        integer :: t, pc
        if (.not. is_numeric(x0%ty) .or. .not. is_numeric(y0%ty)) &
            call error('the operands of '//op_symbol(op)//' must be numeric, not '// &
                       type_name(x0%ty)//' and '//type_name(y0%ty))
        t = common_type(x0%ty, y0%ty)
        x = convert(x0, t)
        y = convert(y0, t)
        v = temp(t)
        pc = emit(arith_code(op, t), v%slot, x%slot, y%slot, 0, kind_of(t), at_line, at_col)
    end function arith_vals

    !> The instruction for x op y with operands of type t.
    module integer function arith_code(op, t) result(code)
        integer, value :: op, t
        if (is_complex(t)) then
            select case (op)
            case (OP_ADD); code = OP_ZADD
            case (OP_SUB); code = OP_ZSUB
            case (OP_MUL); code = OP_ZMUL
            case default; code = OP_ZDIV
            end select
        else
            code = arith_op(op, is_int(t))
        end if
    end function arith_code

    module integer function compare_op(op, int_operands) result(code)
        integer, value :: op
        logical, intent(in) :: int_operands
        select case (op)
        case (OP_EQ); code = OP_IEQ
        case (OP_NE); code = OP_INE
        case (OP_LT); code = OP_ILT
        case (OP_LE); code = OP_ILE
        case (OP_GT); code = OP_IGT
        case default; code = OP_IGE
        end select
        if (.not. int_operands) code = code - OP_ILT + OP_RLT
    end function compare_op

    module integer function arith_op(op, int_operands) result(code)
        integer, value :: op
        logical, intent(in) :: int_operands
        select case (op)
        case (OP_ADD); code = merge(OP_IADD, OP_RADD, int_operands)
        case (OP_SUB); code = merge(OP_ISUB, OP_RSUB, int_operands)
        case (OP_MUL); code = merge(OP_IMUL, OP_RMUL, int_operands)
        case default; code = merge(OP_IDIV, OP_RDIV, int_operands)
        end select
    end function arith_op

    !> x ** y: INTEGER ** INTEGER stays INTEGER; REAL ** INTEGER uses repeated
    !> multiplication like compiled code; otherwise both become REAL.
    module function gen_power(x0, y0) result(v)
        type(val_t), intent(in) :: x0, y0
        type(val_t) :: v, x, y
        integer :: pc, t
        real(qp) :: q
        x = x0
        y = y0
        if (.not. is_numeric(x%ty) .or. .not. is_numeric(y%ty)) &
            call error('the operands of ** must be numeric, not '//type_name(x%ty)//' and '//type_name(y%ty))
        if (is_int(x%ty) .and. is_int(y%ty)) then
            t = common_type(x%ty, y%ty)
            x = convert(x, t)
            v = temp(t)
            pc = emit(OP_IPOW, v%slot, x%slot, y%slot, 0, kind_of(t), at_line, at_col)
        else if (is_real(x%ty) .and. is_int(y%ty)) then
            if (x%ty /= TY_R16) then
                ! Of constants, folded as gfortran folds it: correctly rounded
                ! (the power in REAL(16), rounded), where at run time
                ! gfortran multiplies (and so does sfort).
                if (const_slot(BANK_REAL, x%slot) .and. const_slot(BANK_INT, y%slot)) then
                    q = real(prog%rinit(x%slot), kind=qp)**prog%iinit(y%slot)
                    ! (Not an overflow, left to the run time.)
                    if (abs(q) <= huge(1.0_dp)) then
                        if (x%ty == TY_R4) then
                            if (abs(q) <= huge(1.0_sp)) then
                                v = constant_real(real(real(q, kind=sp), kind=dp), TY_R4)
                                return
                            end if
                        else
                            v = constant_real(real(q, kind=dp), TY_R8)
                            return
                        end if
                    end if
                end if
            end if
            v = temp(x%ty)
            pc = emit(OP_RPOWI, v%slot, x%slot, y%slot, kind_of(y%ty), kind_of(x%ty), at_line, at_col)
        else if (is_complex(x%ty) .and. is_int(y%ty)) then
            v = temp(x%ty)
            pc = emit(OP_ZPOWI, v%slot, x%slot, y%slot, kind_of(y%ty), kind_of(x%ty), at_line, at_col)
        else if (is_complex(x%ty) .or. is_complex(y%ty)) then
            t = common_type(x%ty, y%ty)
            x = convert(x, t)
            y = convert(y, t)
            v = temp(t)
            pc = emit(OP_ZPOW, v%slot, x%slot, y%slot, 0, kind_of(t), at_line, at_col)
        else
            t = common_type(x%ty, y%ty)
            x = convert(x, t)
            y = convert(y, t)
            v = temp(t)
            pc = emit(OP_RPOW, v%slot, x%slot, y%slot, 0, kind_of(t), at_line, at_col)
        end if
    end function gen_power

end submodule sf_compiler_references_expressions
