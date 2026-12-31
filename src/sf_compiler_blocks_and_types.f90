! SPDX-License-Identifier: MIT
!> Part of the compiler (see sf_compiler.f90): blocks and types.
submodule (sf_compiler) sf_compiler_blocks_and_types
    implicit none

contains

    ! ------------------------------------------------------------ BLOCK and ASSOCIATE
    !> `BLOCK`: a scope inside the program unit. Its variables become undefined
    !> (allocatable ones unallocated) on each entry, as declare() emits; an
    !> allocatable one is deallocated on leaving.
    module recursive subroutine gen_block_construct(s)
        integer, value :: s
        integer :: saved, sc, i, k, exit_target, pc, first, fmark
        saved = cur_scope
        sc = push_scope(saved)
        cur_scope = sc
        call push_construct(nodes(s)%name, .false.)
        fmark = nfinloc
        fin_blocks = fin_blocks + 1
        first = nkids(s) + 1
        do i = 1, nkids(s)
            k = kid(s, i)
            call locate(k)
            select case (nodes(k)%kind)
            case (N_DECL); call declare(k)
            case (N_ATTR); call intrinsic_stmt(k)
            case (N_TYPEDEF); call compile_typedef(k)
            case (N_ENUM_TYPE); call compile_enum_type(k)
            case (N_USE); call import_use(k)
            case (N_DATA); call gen_data(k)
            case (N_EQUIV); call error('EQUIVALENCE statements are not allowed in a BLOCK')
            case (N_COMMON); call error('COMMON statements are not allowed in a BLOCK')
            case (N_NAMELIST); call error('NAMELIST statements are not allowed in a BLOCK')
            case (N_IMPLICIT_NONE); call error('IMPLICIT statements are not allowed in a BLOCK')
            case (N_ACCESS); call error('PUBLIC and PRIVATE statements are not allowed in a BLOCK')
            case (N_INTERFACE); call declare_interface(k)
            case default
                first = i
                exit
            end select
        end do
        ! The BLOCK of an iteration of DO CONCURRENT (ival = 1): its LOCAL
        ! variables are undefined at the start of every iteration.
        if (nodes(s)%ival == 1) then
            do i = 1, nsyms
                if (syms(i)%scope /= sc .or. syms(i)%is_param .or. syms(i)%is_pointer) cycle
                if (syms(i)%rank > 0 .and. syms(i)%arr > 0) then
                    pc = emit(OP_AUNDEF, 0, syms(i)%arr, 0, 0, 0, at_line, at_col)
                else if (syms(i)%rank == 0 .and. syms(i)%slot > 0 .and. syms(i)%ty /= TY_DT) then
                    pc = emit(OP_UNDEF, 0, syms(i)%slot, bank_of(syms(i)%ty), 0, 0, at_line, at_col)
                end if
            end do
        end if
        call enter_block()
        do i = first, nkids(s)
            call gen_stmt(kid(s, i))
        end do
        blk_depth = blk_depth - 1
        exit_target = prog%nc + 1
        call locate(s)
        if (nfinloc > fmark) call finalize_locals(fmark)
        nfinloc = fmark
        fin_blocks = fin_blocks - 1
        do i = 1, nsyms
            if (syms(i)%scope == sc .and. syms(i)%is_alloc .and. syms(i)%arr > 0 .and. .not. syms(i)%is_param) &
                pc = emit(OP_AFREE, 0, syms(i)%arr, 0, 0, 0, at_line, at_col)
        end do
        call pop_construct(0, exit_target)
        cur_scope = saved
    end subroutine gen_block_construct

    module subroutine enter_block()
        if (blk_depth == size(blk_stack)) call error('blocks are nested too deeply')
        blk_count = blk_count + 1
        blk_depth = blk_depth + 1
        blk_stack(blk_depth) = blk_count
    end subroutine enter_block

    !> `ASSOCIATE`: a name for a whole variable (or component), an array
    !> element or a contiguous section is an alias of it; one for another
    !> section or a substring is a copy, made with the subscripts evaluated
    !> on entry and copied back on leaving; one for an expression is a value
    !> that cannot be changed.
    module recursive subroutine gen_associate(s)
        integer, value :: s
        integer :: saved, sc, i, j, k, sel, list, id, exit_target, nback, base, dt
        integer, allocatable :: back_sel(:), back_name(:)
        character(:), allocatable :: an
        logical :: definable
        list = nodes(s)%a
        saved = cur_scope
        sc = push_scope(saved)
        cur_scope = sc
        call push_construct(nodes(s)%name, .false.)
        allocate (back_sel(nkids(list)), back_name(nkids(list)))
        nback = 0
        do i = 1, nkids(list)
            k = kid(list, i)
            an = nodes(k)%name
            sel = nodes(k)%a
            call locate(k)
            do j = 1, i - 1
                if (nodes(kid(list, j))%name == an) call error('associate name "'//an//'" is given twice')
            end do
            ! (The REPL's probe of a structure value: its type and rank, with
            ! no copy, which an array of structures cannot have yet.)
            if (allocated(probe_name)) then
                if (an == probe_name .and. is_struct(sel, dt)) then
                    probe_decl = 'type('//dtypes(dt)%name//')|'//int_str(int(rank_of(sel), kind=i8))
                    cycle
                end if
            end if
            if (nodes(sel)%kind == N_NAME) then
                id = lookup(nodes(sel)%name)
                if (id > 0) then
                    if (syms(id)%proc == 0 .and. .not. syms(id)%is_type .and. .not. syms(id)%is_param .and. &
                        syms(id)%ty /= TY_NONE) then
                        call alias_symbol(an, id)
                        cycle
                    end if
                end if
            end if
            base = designator_base(sel)
            if (base > 0) then
                definable = .not. (syms(base)%intent_in .or. syms(base)%is_param .or. syms(base)%is_protected)
                ! An element or a (contiguous) section of an array: the name is
                ! that part of the array itself.
                if (definable .and. nodes(sel)%kind == N_CALL .and. syms(base)%rank > 0 .and. &
                    syms(base)%ty /= TY_DT) then
                    if (rank_of(sel) == 0) then
                        call alias_section(an, sel, base)
                        cycle
                    end if
                end if
                if (definable .and. nodes(sel)%kind == N_CALL .and. syms(base)%rank > 0 .and. &
                    syms(base)%ty /= TY_DT .and. rank_of(sel) > 0 .and. simply_contiguous(sel)) then
                    call alias_section(an, sel, base)
                    cycle
                end if
                ! Another part of a variable: a copy, with subscripts fixed now.
                call freeze_subscripts(sel)
                call copy_into(an, sel, .not. definable)
                if (definable) then
                    nback = nback + 1
                    back_sel(nback) = sel
                    back_name(nback) = k
                end if
            else
                call copy_into(an, sel, .true.)
            end if
        end do
        if (allocated(probe_name)) then
            do i = 1, nkids(list)
                if (nodes(kid(list, i))%name /= probe_name) cycle
                if (lookup(probe_name) > 0) call probe_type(lookup(probe_name), kid(list, i))
            end do
        end if
        call enter_block()
        do i = 1, nkids(s)
            call gen_stmt(kid(s, i))
        end do
        blk_depth = blk_depth - 1
        exit_target = prog%nc + 1
        do i = 1, nback
            call locate(back_name(i))
            j = new_node(N_NAME, nodes(back_name(i))%line, nodes(back_name(i))%col)
            nodes(j)%name = nodes(back_name(i))%name
            if (is_struct(back_sel(i), dt)) then
                call emit_assignment(back_sel(i), j)
            else
                call emit_assignment(back_sel(i), j)
            end if
        end do
        call pop_construct(0, exit_target)
        cur_scope = saved
    end subroutine gen_associate

    !> probe_decl for symbol id (see probe_name), at node at.
    subroutine probe_type(id, at)
        integer, value :: id, at
        character(:), allocatable :: t
        integer :: ty
        if (id == 0) return
        ty = syms(id)%ty
        if (syms(id)%is_class .or. syms(id)%is_any) &
            call error_at(at, 'the type of a polymorphic value cannot be given to a new name')
        if (syms(id)%proc > 0) call error_at(at, 'a procedure cannot be given to a new name')
        select case (ty)
        case (TY_I4); t = 'integer'
        case (TY_I8); t = 'integer(8)'
        case (TY_I1); t = 'integer(1)'
        case (TY_I2); t = 'integer(2)'
        case (TY_R4); t = 'real'
        case (TY_R8); t = 'real(8)'
        case (TY_C4); t = 'complex'
        case (TY_C8); t = 'complex(8)'
        case (TY_L); t = 'logical'
        case (TY_L1); t = 'logical(1)'
        case (TY_L2); t = 'logical(2)'
        case (TY_L8); t = 'logical(8)'
        case (TY_STR); t = 'character'
        case (TY_DT); t = 'type('//dtypes(syms(id)%dt)%name//')'
        case default
            if (is_enum(ty)) then
                t = 'type('//enums(ty - TY_ENUM0)%name//')'
            else
                call error_at(at, 'the type of this value cannot be given to a new name')
            end if
        end select
        ! (An alias of an element, a(1, 2), is a pointer of rank 1 to it.)
        probe_decl = t//'|'//int_str(int(merge(0, syms(id)%rank, syms(id)%ptr_scalar), kind=i8))
    end subroutine probe_type

    !> An associate name for whole variable id (and, for a structure, its leaves).
    module subroutine alias_symbol(an, id)
        character(*), intent(in) :: an
        integer, value :: id
        integer :: aid, sc, m, lid
        character(:), allocatable :: old
        old = syms(id)%name
        aid = add_symbol(an, syms(id)%ty, 0, .false.)
        sc = syms(aid)%scope
        syms(aid) = syms(id)
        syms(aid)%name = an
        syms(aid)%scope = sc
        syms(aid)%is_alloc = .false.
        syms(aid)%access = 0
        if (syms(id)%ty /= TY_DT) return
        do m = 1, dtypes(syms(id)%dt)%nleaf
            lid = lookup(old//'%'//dtypes(syms(id)%dt)%leaves(m)%path)
            if (lid == 0) cycle
            aid = add_symbol(an//'%'//dtypes(syms(id)%dt)%leaves(m)%path, syms(lid)%ty, 0, .false.)
            sc = syms(aid)%scope
            syms(aid) = syms(lid)
            syms(aid)%name = an//'%'//dtypes(syms(id)%dt)%leaves(m)%path
            syms(aid)%scope = sc
            syms(aid)%is_alloc = dtypes(syms(id)%dt)%leaves(m)%alloc
        end do
    end subroutine alias_symbol

    !> An associate name an for element or section sel of array variable
    !> base: a hidden pointer to it (its subscripts evaluated now), so that
    !> the name and the array are the same storage while the construct runs,
    !> as the standard requires; a section's lower bounds are 1.
    module subroutine alias_section(an, sel, base)
        character(*), intent(in) :: an
        integer, value :: sel, base
        integer :: ty, r, arr, id, pc, idx
        type(subs_t) :: ss
        ty = syms(base)%ty
        r = rank_of(sel)
        arr = new_array(an, max(r, 1))
        call set_array_type(arr, ty)
        if (ty == TY_STR) prog%arrays(arr)%clen = prog%arrays(syms(base)%arr)%clen
        prog%arrays(arr)%is_pointer = .true.
        if (r == 0) then
            idx = gen_index(sel, base)
            call locate(sel)
            pc = emit(OP_PASSOC_ELEM, arr, syms(base)%arr, idx, 0, 0, at_line, at_col)
        else
            ss = eval_subscripts(sel, base)
            call locate(sel)
            call emit_section(syms(base)%arr, ss)
            pc = emit(OP_PASSOC_SEC, arr, 0, 0, 0, 0, at_line, at_col)
        end if
        id = add_symbol(an, ty, 0, .false.)
        syms(id)%rank = max(r, 1)
        syms(id)%arr = arr
        syms(id)%is_pointer = .true.
        syms(id)%ptr_scalar = r == 0
    end subroutine alias_section

    !> Whether section n, a(s1, ..., sn), is contiguous whatever the values
    !> of its subscripts (the standard's simply contiguous): the dimensions
    !> before its last triplet are all ":", that triplet has no stride, and
    !> the dimensions after it are scalars.
    logical function simply_contiguous(n) result(yes)
        integer, value :: n
        integer :: i, k, last
        yes = .false.
        last = 0
        do i = 1, nkids(n)
            k = kid(n, i)
            if (nodes(k)%kind == N_KWARG) return
            if (nodes(k)%kind == N_RANGE) then
                last = i
            else if (rank_of(k) > 0) then
                return
            end if
        end do
        if (last == 0) return
        do i = 1, last
            k = kid(n, i)
            if (nodes(k)%kind /= N_RANGE) return
            if (nodes(k)%c /= 0) return
            if (i < last .and. (nodes(k)%a /= 0 .or. nodes(k)%b /= 0)) return
        end do
        yes = .true.
    end function simply_contiguous

    !> The variable of designator n (an element, section or substring of it), or 0.
    module recursive integer function designator_base(n) result(id)
        integer, value :: n
        id = 0
        select case (nodes(n)%kind)
        case (N_CALL)
            id = lookup(nodes(n)%name)
            if (id > 0) then
                if (syms(id)%proc > 0 .or. syms(id)%is_type .or. syms(id)%is_param) id = 0
            end if
            if (id > 0) then
                if (syms(id)%rank == 0 .and. syms(id)%ty /= TY_STR) id = 0
            end if
        case (N_SUBSTR)
            id = designator_base(nodes(n)%a)
        end select
    end function designator_base

    !> Replace the subscripts of designator n by hidden variables holding
    !> their values now.
    module recursive subroutine freeze_subscripts(n)
        integer, value :: n
        integer :: i, k
        if (nodes(n)%kind == N_SUBSTR) then
            call freeze_subscripts(nodes(n)%a)
            call freeze_range(nodes(n)%b)
            return
        end if
        do i = 1, nkids(n)
            k = kid(n, i)
            if (nodes(k)%kind == N_RANGE) then
                call freeze_range(k)
            else
                if (rank_of(k) > 0) call error_at(k, 'vector subscripts in an ASSOCIATE selector are not supported yet')
                call set_kid(n, i, frozen(k))
            end if
        end do
    contains
        recursive subroutine freeze_range(r)
            integer, value :: r
            if (nodes(r)%a /= 0) call set_a(r, frozen(nodes(r)%a))
            if (nodes(r)%b /= 0) call set_b(r, frozen(nodes(r)%b))
            if (nodes(r)%c /= 0) call set_c(r, frozen(nodes(r)%c))
        end subroutine freeze_range
    end subroutine freeze_subscripts

    module recursive integer function frozen(e) result(h)
        integer, value :: e
        integer :: id
        type(val_t) :: v
        integer :: pc
        if (nodes(e)%kind == N_INT) then
            h = e
            return
        end if
        v = gen_expr(e)
        call locate(e)
        if (.not. is_int(v%ty)) call error_at(e, 'subscripts must be INTEGER, not '//type_name(v%ty))
        nhidden = nhidden + 1
        id = add_symbol('$k'//int_str(int(nhidden, kind=i8)), v%ty, new_slot(BANK_INT, '', .false.), .false.)
        pc = emit(OP_MOVI, syms(id)%slot, v%slot, 0, 0, 0, at_line, at_col)
        h = new_node(N_NAME, nodes(e)%line, nodes(e)%col)
        nodes(h)%name = syms(id)%name
    end function frozen

    !> Associate name an becomes a variable holding the value of sel now; it
    !> cannot be changed if readonly.
    module recursive subroutine copy_into(an, sel, readonly)
        character(*), intent(in) :: an
        integer, value :: sel
        logical, intent(in) :: readonly
        integer :: ty, r, id, arr, pc, dt, t, shp, i
        r = rank_of(sel)
        if (is_struct(sel, dt)) then
            if (r > 0) then
                ! An array: an ALLOCATABLE array of the type, given the
                ! value's shape and bounds by the assignment.
                shp = new_node(N_SHAPE, nodes(sel)%line, nodes(sel)%col)
                do i = 1, r
                    call add_kid(shp, new_node(N_RANGE, nodes(sel)%line, nodes(sel)%col))
                end do
                call declare_dt_var(an, dt, shp, .true.)
            else
                call declare_dt_var(an, dt, 0, .false.)
            end if
            id = lookup(an)
        else
            ty = value_type(sel)
            call locate(sel)
            if (ty == TY_NONE .or. ty == TY_DT) call error_at(sel, 'this cannot be associated with a name')
            if (r == 0) then
                id = add_symbol(an, ty, new_slot(bank_of(ty), an, .false., sval=''), .false.)
                syms(id)%cdeferred = ty == TY_STR
            else
                arr = new_array(an, r)
                call set_array_type(arr, ty)
                prog%arrays(arr)%is_allocatable = .true.
                if (ty == TY_STR) prog%arrays(arr)%clen = -1
                id = add_symbol(an, ty, 0, .false.)
                syms(id)%rank = r
                syms(id)%arr = arr
                syms(id)%is_alloc = .true.
                pc = emit(OP_AFREE, 0, arr, 0, 0, 0, at_line, at_col)
            end if
        end if
        t = new_node(N_NAME, nodes(sel)%line, nodes(sel)%col)
        nodes(t)%name = an
        call emit_assignment(t, sel)
        if (r > 0) syms(id)%is_alloc = .false.
        syms(id)%assoc_value = readonly
    end subroutine copy_into

    ! ------------------------------------------------------------ statement labels
    module subroutine begin_labels()
        if (.not. allocated(labels)) allocate (labels(16), branches(16))
        nlabels = 0
        nbranches = 0
        blk_depth = 0
    end subroutine begin_labels

    module subroutine define_label(s)
        integer, value :: s
        integer :: i
        type(label_t), allocatable :: tmp(:)
        do i = 1, nlabels
            if (labels(i)%num == nodes(s)%label) &
                call error_at(s, 'label '//int_str(int(nodes(s)%label, kind=i8))//' is defined twice')
        end do
        if (nlabels == size(labels)) then
            allocate (tmp(2*nlabels))
            tmp(1:nlabels) = labels(1:nlabels)
            call move_alloc(tmp, labels)
        end if
        nlabels = nlabels + 1
        labels(nlabels) = here(nodes(s)%label, prog%nc + 1, s)
    end subroutine define_label

    module function here(num, pc, n) result(l)
        integer, value :: num, pc, n
        type(label_t) :: l
        l%num = num
        l%pc = pc
        l%depth = blk_depth
        l%path = blk_stack(1:blk_depth)
        l%line = nodes(n)%line
        l%col = nodes(n)%col
    end function here

    !> The jump instruction at pc goes to label num (patched when the unit ends).
    module subroutine branch_to(num, pc, n)
        integer, value :: num, pc, n
        type(label_t), allocatable :: tmp(:)
        if (nbranches == size(branches)) then
            allocate (tmp(2*nbranches))
            tmp(1:nbranches) = branches(1:nbranches)
            call move_alloc(tmp, branches)
        end if
        nbranches = nbranches + 1
        branches(nbranches) = here(num, pc, n)
    end subroutine branch_to

    module subroutine resolve_labels()
        integer :: b, i, j
        do b = 1, nbranches
            j = 0
            do i = 1, nlabels
                if (labels(i)%num == branches(b)%num) j = i
            end do
            if (j == 0) call die(branches(b)%line, branches(b)%col, 'no statement has the label '// &
                                 int_str(int(branches(b)%num, kind=i8)), EXIT_SOURCE_ERROR)
            if (labels(j)%depth > branches(b)%depth) call into_block()
            if (any(labels(j)%path(1:labels(j)%depth) /= branches(b)%path(1:labels(j)%depth))) call into_block()
            call patch_target(branches(b)%pc, labels(j)%pc)
        end do
        nlabels = 0
        nbranches = 0
    contains
        subroutine into_block()
            call die(branches(b)%line, branches(b)%col, 'the branch to label '//int_str(int(branches(b)%num, kind=i8))// &
                     ' goes into a block (DO, IF, SELECT CASE, BLOCK or ASSOCIATE) from outside it', EXIT_SOURCE_ERROR)
        end subroutine into_block
    end subroutine resolve_labels

    !> GO TO, computed GO TO and arithmetic IF.
    module recursive subroutine gen_goto(s)
        integer, value :: s
        integer :: pc, i
        type(val_t) :: v, c, z
        call locate(s)
        if (nodes(s)%kind == N_ARITH_IF) then
            if (rank_of(nodes(s)%a) > 0) call error_at(nodes(s)%a, 'the expression of an arithmetic IF must be a scalar')
            v = gen_expr(nodes(s)%a)
            if (.not. (is_int(v%ty) .or. is_real(v%ty))) &
                call error_at(nodes(s)%a, 'the expression of an arithmetic IF must be INTEGER or REAL')
            call locate(s)
            z = convert(constant_int(0_i8, TY_I4), v%ty)
            c = temp(TY_L)
            pc = emit(compare_op(OP_LT, is_int(v%ty)), c%slot, v%slot, z%slot, 0, merge(16, 0, v%ty == TY_R16), at_line, &
                      at_col)
            pc = emit(OP_JMPT, 0, c%slot, 0, 0, 0, at_line, at_col)
            call branch_to(int(nodes(kid(s, 1))%ival), pc, s)
            pc = emit(compare_op(OP_EQ, is_int(v%ty)), c%slot, v%slot, z%slot, 0, merge(16, 0, v%ty == TY_R16), at_line, &
                      at_col)
            pc = emit(OP_JMPT, 0, c%slot, 0, 0, 0, at_line, at_col)
            call branch_to(int(nodes(kid(s, 2))%ival), pc, s)
            pc = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
            call branch_to(int(nodes(kid(s, 3))%ival), pc, s)
            return
        end if
        if (nodes(s)%op == 0) then
            pc = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
            call branch_to(int(nodes(s)%ival), pc, s)
            return
        end if
        ! Computed GO TO: the k-th label, or the next statement if k is out of range.
        if (rank_of(nodes(s)%a) > 0) call error_at(nodes(s)%a, 'the expression of a computed GO TO must be a scalar')
        v = gen_expr(nodes(s)%a)
        if (.not. is_int(v%ty)) call error_at(nodes(s)%a, 'the expression of a computed GO TO must be INTEGER')
        call locate(s)
        c = temp(TY_L)
        do i = 1, nkids(s)
            z = convert(constant_int(int(i, kind=i8), TY_I8), v%ty)
            pc = emit(OP_IEQ, c%slot, v%slot, z%slot, 0, 0, at_line, at_col)
            pc = emit(OP_JMPT, 0, c%slot, 0, 0, 0, at_line, at_col)
            call branch_to(int(nodes(kid(s, i))%ival), pc, s)
        end do
    end subroutine gen_goto

    !> After a READ or WRITE with END=, ERR= or EOR=: branch on the status in
    !> slot ios. Without IOSTAT= (user is false), a condition with no label
    !> stops the program as it would have.
    module subroutine gen_io_branches(s, ios, user, reading)
        integer, value :: s, ios
        logical, intent(in) :: user, reading
        integer :: lend, lerr, leor, i, pc, j
        type(val_t) :: c, z
        lend = 0
        lerr = 0
        leor = 0
        do i = 1, nkids(nodes(s)%branches)
            select case (nodes(kid(nodes(s)%branches, i))%name)
            case ('end'); lend = int(nodes(kid(nodes(s)%branches, i))%ival)
            case ('err'); lerr = int(nodes(kid(nodes(s)%branches, i))%ival)
            case default; leor = int(nodes(kid(nodes(s)%branches, i))%ival)
            end select
        end do
        if (leor /= 0) then
            if (nodes(s)%d == 0) call error_at(s, 'EOR= needs ADVANCE="NO"')
        end if
        c = temp(TY_L)
        call test(OP_IEQ, -1_i8, lend)
        call test(OP_IEQ, -2_i8, leor)
        call test(OP_IGT, 0_i8, lerr)
    contains
        subroutine test(op, value, lbl)
            integer, value :: op, lbl
            integer(i8), intent(in) :: value
            if (lbl == 0 .and. (user .or. .not. reading)) return
            z = constant_int(value, TY_I4)
            pc = emit(op, c%slot, ios, z%slot, 0, 0, at_line, at_col)
            if (lbl /= 0) then
                pc = emit(OP_JMPT, 0, c%slot, 0, 0, 0, at_line, at_col)
                call branch_to(lbl, pc, s)
            else
                j = emit(OP_JMPF, 0, c%slot, 0, 0, 0, at_line, at_col)
                pc = emit(OP_IORAISE, 0, 0, 0, 0, 0, at_line, at_col)
                call patch_target(j, prog%nc + 1)
            end if
        end subroutine test
    end subroutine gen_io_branches

    !> Whether the last instruction, emitted after pc0, computes temporary t
    !> (INTEGER or REAL bank) with an operation that reads its operands before
    !> writing its result, and nothing else since pc0 refers to t; if so, it
    !> is changed to write slot dest instead, saving a move.
    module logical function retarget(pc0, t, dest, bank) result(ok)
        integer, value :: pc0, t, dest, bank
        integer :: i, n
        ok = .false.
        n = prog%nc
        if (n <= pc0 .or. t == dest .or. t == 0) return
        if (prog%d(n) /= t) return
        select case (bank)
        case (BANK_INT)
            select case (prog%op(n))
            case (OP_IADD, OP_ISUB, OP_IMUL, OP_IDIV, OP_IPOW, OP_INEG, OP_IABS, OP_IMOD, OP_IMODULO, OP_IMIN, &
                  OP_IMAX, OP_ISIGN, OP_CVT_I_I, OP_CVT_R_I, OP_NINT, OP_FLOOR, OP_CEILING)
            case default
                return
            end select
        case (BANK_REAL)
            select case (prog%op(n))
            case (OP_RADD, OP_RSUB, OP_RMUL, OP_RDIV, OP_RPOW, OP_RPOWI, OP_RNEG, OP_RABS, OP_RMOD, OP_RMODULO, &
                  OP_RMIN, OP_RMAX, OP_RSIGN, OP_RATAN2, OP_RATAN2D, OP_RATAN2PI, OP_RFUNC, OP_CVT_I_R, OP_CVT_R_R)
            case default
                return
            end select
        case default
            return
        end select
        if (prog%a(n) == t .or. prog%b(n) == t) return
        do i = pc0 + 1, n - 1
            if (prog%d(i) == t .or. prog%a(i) == t .or. prog%b(i) == t .or. prog%c(i) == t) return
        end do
        prog%d(n) = dest
        ok = .true.
    end function retarget

    !> ALLOCATABLE scalar id, allocated unless it is.
    module subroutine allocate_scalar_if_needed(id)
        integer, value :: id
        integer :: pc, jt
        type(val_t) :: f, one
        call check_not_intent_in(id)
        f = temp(TY_L)
        pc = emit(OP_ALLOCATED, f%slot, syms(id)%arr, 0, 0, 0, at_line, at_col)
        jt = emit(OP_JMPT, 0, f%slot, 0, 0, 0, at_line, at_col)
        one = constant_int(1_i8, TY_I8)
        pc = emit(OP_ADIM, 0, 1, one%slot, one%slot, 0, at_line, at_col)
        pc = emit(OP_ALLOC, 0, syms(id)%arr, 0, 0, 0, at_line, at_col)
        call patch_target(jt, prog%nc + 1)
    end subroutine allocate_scalar_if_needed

    !> An assignment statement s: to a scalar variable, an element, a
    !> substring, a component, a structure, or an array (gen_array_assign);
    !> defined assignment through an interface or a type-bound ASSIGNMENT(=)
    !> when one applies. The value is converted to the variable's type.
    module recursive subroutine gen_assign(s)
        integer, value :: s
        integer :: id, pc, t, dt, pc0, src, skip
        type(val_t) :: v
        type(sref_t) :: tr
        logical :: user
        user = user_assign
        user_assign = .false.
        t = nodes(s)%a
        call locate(t)
        ! x = z'ff' (F2023): x = INT(z'ff', KIND(x)), or REAL.
        if (nodes(nodes(s)%b)%kind == N_BOZ) call set_b(s, boz_as(nodes(s)%b, value_type(t)))
        ! x%n = ..., n a type parameter (a constant, or a hidden component).
        if ((nodes(t)%kind == N_INT .or. nodes(t)%kind == N_NAME) .and. nodes(t)%op == -7) &
            call error('a type parameter cannot be assigned')
        if (nodes(t)%kind == N_CALL .and. nodes(t)%ival == -1) then
            ! An ALLOCATABLE scalar is allocated by assignment, if it is not.
            id = lookup(nodes(t)%name)
            if (id > 0) then
                if (syms(id)%alloc_scalar) call allocate_scalar_if_needed(id)
            end if
        end if
        if (class_array_dt(t) /= 0) call error('assignment to the whole CLASS array "'//nodes(t)%name// &
                                               '" is not supported yet')
        if (is_any_node(t) .and. .not. raw_any) then
            id = lookup(nodes(t)%name)
            if (.not. syms(id)%is_alloc .and. .not. syms(id)%is_pointer .and. index(syms(id)%name, '%') == 0) &
                call error('CLASS(*) dummy "'//syms(id)%name//'" cannot be assigned to')
            call check_not_intent_in(id)
            call any_store(t, nodes(s)%b)
            return
        end if
        if (nodes(t)%kind == N_CALL .and. (nodes(t)%ival == -2 .or. nodes(t)%ival == -3)) then
            if (into_object) then
                into_object = .false.
            else
                assign_user = user
                if (assign_polymorphic(t, nodes(s)%b)) then
                    assign_user = .false.
                    return
                end if
                assign_user = .false.
            end if
        end if
        if (is_struct(t, dt)) then
            if (user) then
                if (fin_static(dt)) call finalize_target(t, dt)
            end if
            if (nodes(nodes(s)%b)%kind == N_ARRAY_CONS) then
                call assign_struct_constructor(t, nodes(s)%b, dt)
                return
            end if
            call struct_ref_var(t, tr)
            call assign_struct(tr, nodes(s)%b)
            return
        end if
        if (nodes(t)%kind == N_NAME .and. any_array_sym(t) > 0) then
            call assign_any_array(t, nodes(s)%b)
            return
        end if
        if (nodes(t)%kind == N_SUBSTR) then
            if (rank_of(nodes(t)%a) > 0) then
                call store_section_substring(t, nodes(s)%b)
                return
            end if
        end if
        if (nodes(t)%kind == N_SUBSTR .or. nodes(t)%kind == N_CALL) then
            if (nodes(t)%kind == N_SUBSTR .or. is_char_scalar(t)) then
                v = gen_expr(nodes(s)%b)
                call locate(t)
                call store_char(t, v)
                return
            end if
        end if
        if (nodes(t)%kind == N_CALL) then
            id = lookup(nodes(t)%name)
            if (id == 0) call error('"'//nodes(t)%name//'" is not an array')
            if (syms(id)%proc > 0) then
                if (procs(syms(id)%proc)%rptr_scalar) then
                    ! (f(...) = x for a scalar POINTER result: x goes to its
                    ! target.)
                    call emit_assignment(pointer_result_target(t), nodes(s)%b)
                    return
                end if
                if (procs(syms(id)%proc)%rpointer) then
                    call assign_to_pointer_result()
                    return
                end if
                call error('cannot assign to function "'//nodes(t)%name//'"')
            end if
            if (syms(id)%rank == 0) call error('"'//nodes(t)%name//'" is not an array (if this is a '// &
                                                'statement function, those are not supported yet)')
            if (syms(id)%is_param) call error('cannot assign to PARAMETER "'//object_of(syms(id)%name)//'"')
            call check_not_intent_in(id)
            call check_heap_target(t)
            if (rank_of(t) == 0) then
                call store_element(t, id, nodes(s)%b)
            else
                call store_section(t, id, nodes(s)%b)
            end if
            return
        end if
        id = variable(nodes(t)%name)
        if (syms(id)%proc > 0) call error('cannot assign to function "'//syms(id)%name//'"')
        if (syms(id)%is_param) call error('cannot assign to PARAMETER "'//object_of(syms(id)%name)//'"')
        call check_not_intent_in(id)
        if (syms(id)%active_do) call error('cannot assign to DO variable "'//syms(id)%name//'" inside its loop')
        if (syms(id)%rank > 0) then
            if (syms(id)%arr > 0 .and. rank_of(nodes(s)%b) == syms(id)%rank) then
                ! (A copy of an array, or a section, keeps its defined flags.)
                src = copy_source(nodes(s)%b, id)
                if (src /= 0 .and. src /= syms(id)%arr) then
                    call locate(s)
                    ! (An ALLOCATABLE variable takes the value's shape, and a
                    ! whole array's lower bounds.)
                    if (syms(id)%is_alloc) pc = emit(OP_REALLOC_LIKE, syms(id)%arr, src, 0, 0, &
                                                     merge(1, 0, nodes(nodes(s)%b)%kind == N_NAME), at_line, at_col)
                    call store_copy(id, src)
                    return
                end if
            end if
            call assign_whole_array(syms(id)%arr, syms(id)%ty, syms(id)%rank, syms(id)%is_alloc, nodes(s)%b, &
                                    syms(id)%name)
            return
        end if
        if (rank_of(nodes(s)%b) > 0) call error('cannot assign an array to the scalar "'//syms(id)%name//'"')
        pc0 = prog%nc
        v = gen_expr(nodes(s)%b)
        call locate(s)
        call check_assignable(v%ty, syms(id)%ty, syms(id)%name)
        if (nodes(nodes(s)%b)%kind == N_NAME .and. v%ty == syms(id)%ty .and. &
            bank_of(syms(id)%ty) /= BANK_CHAR .and. v%slot /= syms(id)%slot .and. .not. own_result(id)) then
            src = lookup(nodes(nodes(s)%b)%name)
            if (src > 0) then
                if (syms(src)%rank == 0 .and. syms(src)%proc == 0 .and. syms(src)%slot == v%slot) then
                    ! y = x copies the value and whether it is defined: an
                    ! undefined x is an error where y is used (see copy_source).
                    pc = emit(OP_MOVX, syms(id)%slot, v%slot, bank_of(syms(id)%ty), 0, 0, at_line, at_col)
                    return
                end if
            end if
        end if
        ! y = x converted, or of CHARACTER: an undefined x makes y undefined,
        ! skipping the conversion (see copy_source).
        skip = 0
        if (nodes(nodes(s)%b)%kind == N_NAME .and. .not. own_result(id) .and. &
            .not. syms(id)%cdeferred .and. (v%slot /= syms(id)%slot .or. bank_of(v%ty) /= bank_of(syms(id)%ty))) then
            src = lookup(nodes(nodes(s)%b)%name)
            if (src > 0) then
                if (syms(src)%rank == 0 .and. syms(src)%proc == 0 .and. syms(src)%slot == v%slot .and. &
                    .not. syms(src)%is_param) &
                    skip = emit(OP_SKIP_UNDEF, syms(id)%slot, v%slot, bank_of(v%ty), 0, bank_of(syms(id)%ty), &
                                at_line, at_col)
            end if
        end if
        v = convert(v, syms(id)%ty)
        ! The operation computing the value can store it in the variable itself.
        if (retarget(pc0, v%slot, syms(id)%slot, bank_of(syms(id)%ty))) then
            if (skip > 0) call patch_target(skip, prog%nc + 1)
            return
        end if
        select case (bank_of(syms(id)%ty))
        case (BANK_INT); pc = emit(OP_MOVI, syms(id)%slot, v%slot, 0, 0, 0, at_line, at_col)
        case (BANK_REAL); pc = emit(OP_MOVR, syms(id)%slot, v%slot, 0, 0, 0, at_line, at_col)
        case (BANK_COMPLEX); pc = emit(OP_MOVZ, syms(id)%slot, v%slot, 0, 0, 0, at_line, at_col)
        case (BANK_CHAR)
            if (syms(id)%ty == TY_C16) then
                ! (The 32 bytes of a COMPLEX(16) value.)
                pc = emit(OP_CMOV, syms(id)%slot, v%slot, 0, 0, 0, at_line, at_col)
            else
                pc = emit(OP_CSET, syms(id)%slot, v%slot, merge(0, 1, syms(id)%cdeferred), 0, 0, at_line, at_col)
            end if
        case default; pc = emit(OP_MOVL, syms(id)%slot, v%slot, 0, 0, 0, at_line, at_col)
        end select
        if (skip > 0) call patch_target(skip, prog%nc + 1)
    contains
        !> f(...) = x, for a function f with a POINTER array result (F2008:
        !> the reference is a variable): x goes to the result's target,
        !> through a hidden pointer associated with it.
        subroutine assign_to_pointer_result()
            integer :: fp, rp
            type(val_t) :: av
            fp = syms(id)%proc
            nhidden = nhidden + 1
            rp = add_symbol('$pfr'//int_str(int(nhidden, kind=i8)), procs(fp)%rty, 0, .false.)
            syms(rp)%rank = procs(fp)%rrank
            syms(rp)%arr = new_array(syms(rp)%name, procs(fp)%rrank)
            call set_array_type(syms(rp)%arr, procs(fp)%rty)
            if (procs(fp)%rty == TY_STR) prog%arrays(syms(rp)%arr)%clen = -1
            prog%arrays(syms(rp)%arr)%is_pointer = .true.
            syms(rp)%is_pointer = .true.
            av = gen_array(t, TY_NONE)
            call locate(t)
            pc = emit(OP_PASSOC, syms(rp)%arr, av%slot, 0, 0, 0, at_line, at_col)
            call emit_assignment(name_node_of(rp), nodes(s)%b)
        end subroutine assign_to_pointer_result
    end subroutine gen_assign

    ! ------------------------------------------------------------ derived types
    ! A derived type is flattened into leaves: one per intrinsic-type
    ! component, with nested types expanded (paths such as "q%x"). A variable
    ! p of the type is a set of hidden variables named "p%x", "p%q%x", ...;
    ! an array of the type has one array per leaf, whose first dimensions are
    ! those of the component and whose last are those of the variable. A
    ! component reference such as pts(i)%v(j) is rewritten to an ordinary
    ! reference to the leaf variable, pts%v(j, i), before a statement is
    ! compiled, so all array and scalar machinery applies to components.

    module integer function find_type(name) result(dt)
        character(*), intent(in) :: name
        integer :: id
        id = lookup(name)
        dt = 0
        if (id > 0) then
            if (syms(id)%is_type) dt = syms(id)%dt
        end if
        if (dt == 0 .and. name == 'team_type') call error('TEAM_TYPE (coarray teams) is not supported yet')
        if (dt == 0 .and. (name == 'c_ptr' .or. name == 'c_funptr')) &
            call error(upper(name)//': C pointers (C_PTR, C_LOC, C_F_POINTER, ...) are not supported yet')
        if (dt == 0) call error('"'//name//'" is not a derived type')
    end function find_type

    ! ------------------------------------------------------------ parameterized types
    !> The TYPE definition n of a parameterized derived type: a symbol that
    !> records it, from which each set of parameter values makes an instance
    !> (resolve_pdt_decl). Each type parameter must be declared KIND or LEN.
    subroutine declare_pdt(n)
        integer, value :: n
        integer :: sid, j, pl, d, k, e
        pl = nodes(n)%b
        do j = 1, nkids(pl)
            if (tparam_decl(n, nodes(kid(pl, j))%name) == 0) &
                call error_at(kid(pl, j), 'type parameter "'//nodes(kid(pl, j))%name//'" is not declared '// &
                              'INTEGER, KIND or INTEGER, LEN in the type')
        end do
        if (nodes(n)%a /= 0) call error('a parameterized derived type that extends another is not supported yet')
        ! A component with a default value needs constant bounds and length,
        ! so they cannot use a LEN parameter.
        do j = 1, nkids(n)
            d = kid(n, j)
            if (nodes(d)%kind /= N_DECL) cycle
            if (iand(int(nodes(d)%ival), DECL_KIND + DECL_LEN) /= 0) cycle
            do k = 1, nkids(d)
                e = kid(d, k)
                if (nodes(e)%a == 0 .or. nodes(e)%ival == 1) cycle
                if (uses_len_param(nodes(d)%c) .or. uses_len_param(nodes(d)%b) .or. uses_len_param(nodes(e)%b)) &
                    call error_at(e, 'component "'//nodes(e)%name//'" has a default value, so its bounds and '// &
                                  'length cannot depend on a LEN type parameter')
            end do
        end do
        do j = 1, nkids(n)
            if (nodes(kid(n, j))%kind == N_BINDING) &
                call error('type-bound procedures of a parameterized derived type are not supported yet')
        end do
        sid = add_symbol(nodes(n)%name, TY_NONE, 0, .false.)
        syms(sid)%pdt_node = n
        syms(sid)%pdt_scope = cur_scope
        if (nodes(n)%ival == 1) syms(sid)%access = 2
        if (nodes(n)%ival == 2) syms(sid)%access = 1
    contains
        logical function uses_len_param(x) result(yes)
            integer, value :: x
            integer :: q, pd
            yes = .false.
            if (x == 0) return
            do q = 1, nkids(pl)
                pd = tparam_decl(n, nodes(kid(pl, q))%name)
                if (iand(int(nodes(pd)%ival), DECL_LEN) == 0) cycle
                if (refers_to(x, nodes(kid(pl, q))%name)) yes = .true.
            end do
        end function uses_len_param
    end subroutine declare_pdt

    !> The N_DECL declaring type parameter name in TYPE definition n, or 0.
    integer function tparam_decl(n, name) result(d)
        integer, value :: n
        character(*), intent(in) :: name
        integer :: j, k
        do j = 1, nkids(n)
            d = kid(n, j)
            if (nodes(d)%kind /= N_DECL) cycle
            if (iand(int(nodes(d)%ival), DECL_KIND + DECL_LEN) == 0) cycle
            do k = 1, nkids(d)
                if (nodes(kid(d, k))%name == name) return
            end do
        end do
        d = 0
    end function tparam_decl

    !> TYPE(t(...)) or TYPE(t) of a parameterized type t in declaration s:
    !> the instance for those values (made, or found if made before),
    !> named t(v1,v2,...), and s rewritten to name it, so that the rest of
    !> the compiler sees an ordinary derived type. KIND and LEN parameters
    !> must be constants for now (an instance is a type of its own, with
    !> constant kinds, bounds and lengths).
    !> s may also be a structure constructor, t(...)(...) (the type parameters
    !> in d, the components as kids) or t(...) of a type whose parameters all
    !> have defaults: it is rewritten to name the instance the same way.
    module recursive subroutine resolve_pdt_decl(s)
        integer, value :: s
        integer :: id, n, pl, j, k, a, d, ty, npos, saved, sid, dt, inst
        integer(i8), allocatable :: vals(:)
        integer, allocatable :: tys(:)
        logical, allocatable :: given(:), assumed(:), runtime(:)
        integer, allocatable :: rtexpr(:)
        character(:), allocatable :: key, pname, base
        integer :: nlen, list
        if (nodes(s)%kind == N_DECL .and. nodes(s)%op /= BASE_DERIVED) return
        base = nodes(s)%name
        id = lookup(base)
        if (nodes(s)%kind == N_CALL) then
            ! (An ordinary call, element, or constructor of an ordinary type.)
            if (id == 0 .and. nodes(s)%d == 0) return
            if (id > 0) then
                if (syms(id)%pdt_node == 0 .and. nodes(s)%d == 0) return
            end if
        end if
        if (id == 0) then
            if (nodes(s)%d /= 0) call error('"'//base//'" is not a derived type')
            ! A declaration resolved before (compiled again, as a dummy's
            ! is) names an instance, which may not be visible here yet.
            do j = 1, npdt_inst
                if (pdt_inst_key(j)%s == base) then
                    sid = add_symbol(base, TY_NONE, 0, .false.)
                    syms(sid)%is_type = .true.
                    syms(sid)%dt = pdt_inst_dt(j)
                    return
                end if
            end do
            return
        end if
        if (syms(id)%pdt_node == 0) then
            if (nodes(s)%d /= 0) call error(dt_name(max(syms(id)%dt, 0))//' has no type parameters')
            return
        end if
        n = syms(id)%pdt_node
        pl = nodes(n)%b
        allocate (vals(nkids(pl)), tys(nkids(pl)), given(nkids(pl)), assumed(nkids(pl)), runtime(nkids(pl)), &
                  rtexpr(nkids(pl)))
        given = .false.
        assumed = .false.
        runtime = .false.
        rtexpr = 0
        vals = 0
        ! The values given, by position or keyword.
        if (nodes(s)%d /= 0) then
            npos = 0
            do j = 1, nkids(nodes(s)%d)
                a = kid(nodes(s)%d, j)
                if (nodes(a)%kind == N_KWARG) then
                    k = 0
                    do d = 1, nkids(pl)
                        if (nodes(kid(pl, d))%name == nodes(a)%name) k = d
                    end do
                    if (k == 0) call error_at(a, 'type('//base//') has no type parameter "'//nodes(a)%name//'"')
                    a = nodes(a)%a
                else
                    npos = npos + 1
                    k = npos
                    if (k > nkids(pl)) call error_at(a, 'too many type parameters for type('//base//')')
                end if
                if (given(k)) call error_at(a, 'type parameter "'//nodes(kid(pl, k))%name//'" is given twice')
                if (nodes(a)%kind == N_RANGE) then
                    if (nodes(a)%ival == 0) call error_at(a, 'deferred type parameters (:) are not supported yet')
                    ! Assumed (*), for dummy arguments: a LEN parameter only.
                    d = tparam_decl(n, nodes(kid(pl, k))%name)
                    if (iand(int(nodes(d)%ival), DECL_LEN) == 0) &
                        call error_at(a, 'KIND type parameter "'//nodes(kid(pl, k))%name//'" cannot be assumed (*)')
                    assumed(k) = .true.
                    given(k) = .true.
                    cycle
                end if
                if (.not. is_const_scalar(a)) then
                    ! A LEN parameter of a local variable of a procedure may
                    ! be known only at run time: the variable's type is then
                    ! the instance with "*" for it, its value set on entry.
                    d = tparam_decl(n, nodes(kid(pl, k))%name)
                    if (nodes(s)%kind == N_DECL .and. (cur_proc > 0 .or. pdt_in_signature) .and. &
                        iand(int(nodes(d)%ival), DECL_LEN) /= 0) then
                        assumed(k) = .true.
                        runtime(k) = .true.
                        rtexpr(k) = a
                        given(k) = .true.
                        cycle
                    end if
                    if (iand(int(nodes(d)%ival), DECL_LEN) == 0) &
                        call error_at(a, 'KIND type parameter "'//nodes(kid(pl, k))%name//'" must be a constant')
                    call error_at(a, 'type parameter "'//nodes(kid(pl, k))%name//'" must be a constant here '// &
                                  '(a value known only at run time is for local variables of procedures)')
                end if
                vals(k) = const_int(a)
                given(k) = .true.
            end do
        end if
        ! The instance's scope: the type's, with the parameters as named
        ! constants, in order (a default may use the parameters before it).
        saved = cur_scope
        cur_scope = push_scope(syms(id)%pdt_scope)
        key = base//'('
        do k = 1, nkids(pl)
            pname = nodes(kid(pl, k))%name
            d = tparam_decl(n, pname)
            ty = base_type(nodes(d)%op, nodes(d)%a)
            if (.not. is_int(ty)) call error_at(d, 'type parameter "'//pname//'" must be INTEGER')
            tys(k) = ty
            if (.not. given(k)) then
                a = 0
                do j = 1, nkids(d)
                    if (nodes(kid(d, j))%name == pname) a = nodes(kid(d, j))%a
                end do
                if (a == 0) then
                    cur_scope = saved
                    call error_at(s, 'type parameter "'//pname//'" of type('//base//') has no default, so it '// &
                                  'must be given')
                end if
                vals(k) = const_int(a)
            end if
            ! (An assumed one is 1 while the components are compiled: their
            ! shapes and lengths come from each actual argument.)
            if (assumed(k)) vals(k) = 1
            sid = add_symbol(pname, ty, new_slot(BANK_INT, pname, .true., ival=vals(k)), .true.)
            if (k > 1) key = key//','
            if (assumed(k)) then
                key = key//'*'
            else
                key = key//int_str(vals(k))
            end if
        end do
        key = key//')'
        ! Its LEN parameters, for the hidden components.
        nlen = 0
        do k = 1, nkids(pl)
            if (iand(int(nodes(tparam_decl(n, nodes(kid(pl, k))%name))%ival), DECL_LEN) /= 0) nlen = nlen + 1
        end do
        if (allocated(pdt_len_names)) deallocate (pdt_len_names, pdt_len_tys, pdt_len_vals, pdt_len_assumed)
        allocate (pdt_len_names(nlen), pdt_len_tys(nlen), pdt_len_vals(nlen), pdt_len_assumed(nlen))
        nlen = 0
        do k = 1, nkids(pl)
            if (iand(int(nodes(tparam_decl(n, nodes(kid(pl, k))%name))%ival), DECL_LEN) == 0) cycle
            nlen = nlen + 1
            pdt_len_names(nlen)%s = nodes(kid(pl, k))%name
            pdt_len_tys(nlen) = tys(k)
            pdt_len_vals(nlen) = vals(k)
            pdt_len_assumed(nlen) = assumed(k)
        end do
        inst = 0
        do j = 1, npdt_inst
            if (pdt_inst_node(j) == n .and. pdt_inst_key(j)%s == key) inst = j
        end do
        if (inst == 0) then
            ! A new instance: the definition compiled under the instance's name.
            nodes(n)%name = key
            pdt_home = syms(id)%pdt_scope
            dt = ndtypes + 1
            call compile_typedef(n)
            nodes(n)%name = base
            pdt_home = 0
            dtypes(dt)%scope = syms(id)%pdt_scope
            allocate (dtypes(dt)%tpnames(nkids(pl)))
            do k = 1, nkids(pl)
                dtypes(dt)%tpnames(k)%s = nodes(kid(pl, k))%name
            end do
            dtypes(dt)%tpvals = vals
            dtypes(dt)%tptys = tys
            dtypes(dt)%tpassumed = assumed
            dtypes(dt)%pdt_def = n
            call add_instance(n, key, dt)
        else
            dt = pdt_inst_dt(inst)
        end if
        cur_scope = saved
        ! The instance's name, visible where it is used.
        if (lookup(key) == 0) then
            sid = add_symbol(key, TY_NONE, 0, .false.)
            syms(sid)%is_type = .true.
            syms(sid)%dt = dt
        end if
        if (any(runtime)) then
            ! The values for the variable's entry: the expressions given at
            ! run time (in the variable's scope), constants for the others.
            list = new_node(N_ARGLIST, nodes(s)%line, nodes(s)%col)
            do k = 1, nkids(pl)
                if (runtime(k)) then
                    a = rtexpr(k)
                else
                    a = new_node(N_INT, nodes(s)%line, nodes(s)%col)
                    nodes(a)%ival = vals(k)
                    nodes(a)%name = int_str(vals(k))
                end if
                call add_kid(list, a)
            end do
            call add_runtime(s, list)
        end if
        nodes(s)%name = key
        nodes(s)%d = 0
    contains
        subroutine add_runtime(decl, lst)
            integer, value :: decl, lst
            integer, allocatable :: t1(:), t2(:)
            if (.not. allocated(pdt_rt_decl)) allocate (pdt_rt_decl(8), pdt_rt_list(8))
            if (npdt_rt == size(pdt_rt_decl)) then
                allocate (t1(2*npdt_rt), t2(2*npdt_rt))
                t1(1:npdt_rt) = pdt_rt_decl(1:npdt_rt)
                t2(1:npdt_rt) = pdt_rt_list(1:npdt_rt)
                call move_alloc(t1, pdt_rt_decl)
                call move_alloc(t2, pdt_rt_list)
            end if
            npdt_rt = npdt_rt + 1
            pdt_rt_decl(npdt_rt) = decl
            pdt_rt_list(npdt_rt) = lst
        end subroutine add_runtime
        subroutine add_instance(node, k, t)
            integer, value :: node, t
            character(*), intent(in) :: k
            integer, allocatable :: t1(:), t2(:)
            type(name_t), allocatable :: t3(:)
            if (.not. allocated(pdt_inst_node)) allocate (pdt_inst_node(8), pdt_inst_dt(8), pdt_inst_key(8))
            if (npdt_inst == size(pdt_inst_node)) then
                allocate (t1(2*npdt_inst), t2(2*npdt_inst), t3(2*npdt_inst))
                t1(1:npdt_inst) = pdt_inst_node(1:npdt_inst)
                t2(1:npdt_inst) = pdt_inst_dt(1:npdt_inst)
                t3(1:npdt_inst) = pdt_inst_key(1:npdt_inst)
                call move_alloc(t1, pdt_inst_node)
                call move_alloc(t2, pdt_inst_dt)
                call move_alloc(t3, pdt_inst_key)
            end if
            npdt_inst = npdt_inst + 1
            pdt_inst_node(npdt_inst) = node
            pdt_inst_dt(npdt_inst) = t
            pdt_inst_key(npdt_inst)%s = k
        end subroutine add_instance
    end subroutine resolve_pdt_decl

    !> A type parameter inquiry x%p (x of an instance of a parameterized type
    !> with type parameter p): its value, as a constant; 0 if n is not one.
    module integer function tparam_inquiry(n) result(r)
        integer, value :: n
        integer :: dt, k
        r = 0
        if (nodes(n)%kind /= N_COMPONENT .or. nkids(n) > 0) return
        if (.not. is_struct(nodes(n)%a, dt)) return
        if (dt <= 0) return
        if (.not. allocated(dtypes(dt)%tpnames)) return
        do k = 1, size(dtypes(dt)%tpnames)
            if (dtypes(dt)%tpnames(k)%s == nodes(n)%name) then
                if (dtypes(dt)%tpassumed(k)) then
                    ! Known only at run time: the hidden component (op = -7
                    ! marks the reference, as for a constant one).
                    nodes(n)%name = '$'//nodes(n)%name
                    nodes(n)%op = -7
                    return
                end if
                r = new_node(N_INT, nodes(n)%line, nodes(n)%col)
                ! (op = -7 marks it, for an assignment to it.)
                nodes(r)%op = -7
                nodes(r)%ival = dtypes(dt)%tpvals(k)
                nodes(r)%name = int_str(dtypes(dt)%tpvals(k))
                if (kind_of(dtypes(dt)%tptys(k)) /= 4) &
                    nodes(r)%name = nodes(r)%name//'_'//int_str(int(kind_of(dtypes(dt)%tptys(k)), kind=i8))
                return
            end if
        end do
    end function tparam_inquiry

    !> The values of the LEN parameters known only at run time of the
    !> variables of declaration s (see resolve_pdt_decl), or 0.
    module integer function pdt_runtime_list(s) result(list)
        integer, value :: s
        integer :: j
        list = 0
        do j = 1, npdt_rt
            if (pdt_rt_decl(j) == s) list = pdt_rt_list(j)
        end do
    end function pdt_runtime_list

    !> On entry, local variable name of instance dt whose LEN parameters are
    !> known only at run time (list: their value expressions, by parameter):
    !> the values into its hidden components, then each component whose
    !> bounds or length use them allocated, as an automatic array or
    !> CHARACTER variable is, with the parameters referring to those values.
    !> For an array of such structures (ashape: its shape), each component's
    !> storage has the component's dimensions and then the array's.
    module recursive subroutine pdt_runtime_init(name, dt, list, ashape)
        character(*), intent(in) :: name
        integer, value :: dt, list, ashape
        integer :: n, pl, k, j, d, e, saved, sid, shape, lf, pc, q, full, tn, vn, slot, tmp_sc
        type(val_t) :: v, lv
        logical :: lendep, shapedep
        n = dtypes(dt)%pdt_def
        pl = nodes(n)%b
        ! The parameters, as the component declarations use them: each value
        ! computed once, into a slot of its own, and given to the hidden
        ! components (of every element, for an array).
        saved = cur_scope
        cur_scope = push_scope(saved)
        tmp_sc = cur_scope
        do k = 1, nkids(pl)
            if (dtypes(dt)%tpassumed(k)) then
                ! (The value in the variable's scope, where a dummy argument
                ! may have the parameter's name.)
                cur_scope = saved
                v = gen_expr(kid(list, k))
                if (.not. is_int(v%ty)) call error_at(kid(list, k), 'a type parameter must be INTEGER')
                v = convert(v, dtypes(dt)%tptys(k))
                cur_scope = tmp_sc
                slot = new_slot(BANK_INT, '', .false.)
                pc = emit(mov_op(dtypes(dt)%tptys(k)), slot, v%slot, 0, 0, 0, at_line, at_col)
                sid = add_symbol(nodes(kid(pl, k))%name, dtypes(dt)%tptys(k), slot, .false.)
                tn = new_node(N_NAME, nodes(list)%line, nodes(list)%col)
                nodes(tn)%name = name//'%$'//nodes(kid(pl, k))%name
                vn = new_node(N_NAME, nodes(list)%line, nodes(list)%col)
                nodes(vn)%name = nodes(kid(pl, k))%name
                call emit_assignment(tn, vn)
            else
                sid = add_symbol(nodes(kid(pl, k))%name, dtypes(dt)%tptys(k), &
                                 new_slot(BANK_INT, '', .true., ival=dtypes(dt)%tpvals(k)), .true.)
            end if
        end do
        do j = 1, nkids(n)
            d = kid(n, j)
            if (nodes(d)%kind /= N_DECL) cycle
            if (iand(int(nodes(d)%ival), DECL_KIND + DECL_LEN + DECL_ALLOCATABLE + DECL_POINTER) /= 0) cycle
            do k = 1, nkids(d)
                e = kid(d, k)
                shape = nodes(e)%b
                if (shape == 0) shape = nodes(d)%b
                lendep = nodes(d)%op == BASE_CHARACTER .and. uses_runtime(nodes(d)%c)
                shapedep = uses_runtime(shape)
                if (.not. (lendep .or. shapedep)) cycle
                if (nodes(d)%op == BASE_DERIVED) &
                    call error_at(e, 'a component of a parameterized type whose type parameters depend on '// &
                                  'ones known only at run time is not supported yet')
                lf = lookup(name//'%'//nodes(e)%name)
                if (shape /= 0 .or. ashape /= 0) then
                    if (lendep) then
                        lv = gen_expr(nodes(d)%c)
                        pc = emit(OP_ACLEN, syms(lf)%arr, lv%slot, 0, 0, 0, at_line, at_col)
                    end if
                    ! The component's dimensions, then the array's.
                    full = new_node(N_SHAPE, nodes(e)%line, nodes(e)%col)
                    if (shape /= 0) then
                        do q = 1, nkids(shape)
                            call add_kid(full, kid(shape, q))
                        end do
                    end if
                    if (ashape /= 0) then
                        do q = 1, nkids(ashape)
                            call add_kid(full, kid(ashape, q))
                        end do
                    end if
                    call allocate_automatic(syms(lf)%arr, full, name//'%'//nodes(e)%name)
                else
                    call init_length(syms(lf)%slot, nodes(d)%c)
                end if
            end do
        end do
        cur_scope = saved
    contains
        logical function uses_runtime(x) result(yes)
            integer, value :: x
            integer :: q
            yes = .false.
            if (x == 0) return
            do q = 1, nkids(pl)
                if (.not. dtypes(dt)%tpassumed(q)) cycle
                if (refers_to(x, nodes(kid(pl, q))%name)) yes = .true.
            end do
        end function uses_runtime
    end subroutine pdt_runtime_init

    !> Whether an argument of type adt can be passed to a dummy of type ddt:
    !> the same type, or instances of the same parameterized type with the
    !> same values except where the dummy's are assumed.
    module logical function pdt_compatible(ddt, adt) result(yes)
        integer, value :: ddt, adt
        integer :: k
        yes = ddt == adt
        if (yes .or. ddt <= 0 .or. adt <= 0) return
        if (dtypes(ddt)%pdt_def == 0 .or. dtypes(ddt)%pdt_def /= dtypes(adt)%pdt_def) return
        do k = 1, size(dtypes(ddt)%tpvals)
            if (dtypes(ddt)%tpassumed(k)) cycle
            if (dtypes(adt)%tpassumed(k)) return
            if (dtypes(ddt)%tpvals(k) /= dtypes(adt)%tpvals(k)) return
        end do
        yes = .true.
    end function pdt_compatible

    module function dt_name(dt) result(s)
        integer, value :: dt
        character(:), allocatable :: s
        s = 'type('//dtypes(dt)%name//')'
    end function dt_name

    !> Constant bounds of a shape node into lo and ext; deferred (:) when
    !> allowed. ndef returns the number of deferred dimensions.
    module subroutine constant_shape(shape, name, lo, ext, ndef)
        integer, value :: shape
        character(*), intent(in) :: name
        integer(i8), intent(out) :: lo(MAX_RANK), ext(MAX_RANK)
        integer, intent(out) :: ndef
        integer :: dm, spec
        integer(i8) :: l, h
        lo = 1
        ext = 0
        ndef = 0
        do dm = 1, nkids(shape)
            spec = kid(shape, dm)
            if (nodes(spec)%kind == N_RANGE) then
                if (nodes(spec)%ival /= 0) call error_at(spec, 'array "'//name//'" cannot have an implied shape here')
                if (nodes(spec)%b == 0) then
                    if (nodes(spec)%a /= 0) call error_at(spec, '"'//name//'" cannot have an assumed shape here')
                    ndef = ndef + 1
                    cycle
                end if
                l = const_int(nodes(spec)%a)
                h = const_int(nodes(spec)%b)
            else
                l = 1
                h = const_int(spec)
            end if
            lo(dm) = l
            ext(dm) = max(h - l + 1, 0_i8)
        end do
        call locate(shape)
    end subroutine constant_shape

    !> ENUMERATION TYPE (F2023): the type's name, and its enumerators as named
    !> constants of the type whose values are their ordinals. Compiled again
    !> (as in the scratch scope of a procedure's signature), it is the same type.
    module subroutine compile_enum_type(n)
        integer, value :: n
        type(enum_t), allocatable :: tmp(:)
        integer :: eid, sid, k, e
        eid = nodes(n)%branches
        if (eid == 0) then
            if (.not. allocated(enums)) allocate (enums(8))
            if (nenums == size(enums)) then
                allocate (tmp(2*nenums))
                tmp(1:nenums) = enums(1:nenums)
                call move_alloc(tmp, enums)
            end if
            nenums = nenums + 1
            eid = nenums
            enums(eid)%name = nodes(n)%name
            enums(eid)%n = nkids(n)
            nodes(n)%branches = eid
        end if
        call locate(n)
        if (find_in_scope(cur_scope, nodes(n)%name) > 0) call error('"'//nodes(n)%name//'" is already declared')
        sid = add_symbol(nodes(n)%name, TY_NONE, 0, .false.)
        syms(sid)%enum = eid
        if (nodes(n)%ival /= 0 .and. .not. in_module) &
            call error('PUBLIC and PRIVATE attributes are only allowed in a module')
        if (nodes(n)%ival == 1) syms(sid)%access = 2
        if (nodes(n)%ival == 2) syms(sid)%access = 1
        do k = 1, nkids(n)
            e = kid(n, k)
            call locate(e)
            if (find_in_scope(cur_scope, nodes(e)%name) > 0) call error('"'//nodes(e)%name//'" is already declared')
            sid = add_symbol(nodes(e)%name, TY_ENUM0 + eid, &
                             new_slot(BANK_INT, nodes(e)%name, .true., ival=int(k, kind=i8)), .true.)
        end do
    end subroutine compile_enum_type

    !> Derived-type definition n: a new dtype_t with its components, expanded
    !> into leaves (add_component), its type-bound procedures and FINAL
    !> subroutines, its parent (EXTENDS) and, for a parameterized type's
    !> instance, its type parameters. Default values become constant slots or
    !> static arrays.
    module recursive subroutine compile_typedef(n)
        integer, value :: n
        integer :: dt, i, j, k, d, e, attrs, cdt, ty, shape, ndef, clen, sid, slot, enum_ty, parr, sh
        integer(i8) :: lo(MAX_RANK), ext(MAX_RANK), len8
        logical :: is_alloc, deferred, is_ptr, owned
        integer :: pdt, home
        type(val_t) :: fv
        type(dtype_t), allocatable :: tmp(:)
        character(:), allocatable :: cname
        call locate(n)
        if (find_in_scope(cur_scope, nodes(n)%name) > 0) call error('"'//nodes(n)%name//'" is already declared')
        ! (An instance of a parameterized type is compiled in a scope of its
        ! own; checks about where the type is defined use the type's scope.)
        home = cur_scope
        if (pdt_home > 0) home = pdt_home
        if (nodes(n)%b /= 0 .and. pdt_home == 0) then
            call declare_pdt(n)
            return
        end if
        if (.not. allocated(dtypes)) allocate (dtypes(8))
        if (ndtypes == size(dtypes)) then
            allocate (tmp(2*ndtypes))
            tmp(1:ndtypes) = dtypes(1:ndtypes)
            call move_alloc(tmp, dtypes)
        end if
        ndtypes = ndtypes + 1
        dt = ndtypes
        dtypes(dt)%name = nodes(n)%name
        dtypes(dt)%scope = cur_scope
        dtypes(dt)%root = dt
        dtypes(dt)%abstract = nodes(n)%op == 1
        allocate (dtypes(dt)%comps(8), dtypes(dt)%leaves(16))
        if (nodes(n)%a /= 0) then
            ! EXTENDS(parent): the parent component first, then the parent's bindings.
            pdt = find_type(nodes(nodes(n)%a)%name)
            dtypes(dt)%parent = pdt
            dtypes(dt)%root = dtypes(pdt)%root
            lo = 1
            ext = 0
            call add_component(dt, dtypes(pdt)%name, TY_DT, pdt, 0, lo, ext, -1, 0, .false., .false., .false., .false.)
            allocate (dtypes(dt)%binds(max(nkids(n) + dtypes(pdt)%nbind, 1)))
            dtypes(dt)%binds(1:dtypes(pdt)%nbind) = dtypes(pdt)%binds(1:dtypes(pdt)%nbind)
            dtypes(dt)%binds(1:dtypes(pdt)%nbind)%inherited = .true.
            dtypes(dt)%nbind = dtypes(pdt)%nbind
            if (dtypes(pdt)%ntgen > 0) then
                dtypes(dt)%tgens = dtypes(pdt)%tgens(1:dtypes(pdt)%ntgen)
                dtypes(dt)%ntgen = dtypes(pdt)%ntgen
            end if
        else
            allocate (dtypes(dt)%binds(max(nkids(n), 1)))
        end if
        do i = 1, nkids(n)
            d = kid(n, i)
            call locate(d)
            if (nodes(d)%kind == N_BINDING) then
                call add_binding(dt, d)
                cycle
            end if
            attrs = int(nodes(d)%ival)
            ! (Type parameters are named constants of an instance, not components.)
            if (iand(attrs, DECL_KIND + DECL_LEN) /= 0) then
                if (nodes(n)%b == 0) call error('KIND and LEN are only for the type parameters of a '// &
                                                'parameterized derived type')
                cycle
            end if
            if (nodes(d)%op == BASE_DERIVED) call resolve_pdt_decl(d)
            is_alloc = iand(attrs, DECL_ALLOCATABLE) /= 0
            if (is_alloc) call std_require(2003, 'an ALLOCATABLE component', nodes(d)%line, nodes(d)%col)
            is_ptr = iand(attrs, DECL_POINTER) /= 0
            enum_ty = 0
            if (nodes(d)%op == BASE_DERIVED) enum_ty = enum_decl_type(nodes(d)%name)
            if (enum_ty /= 0 .and. (is_alloc .or. is_ptr)) &
                call error('ALLOCATABLE and POINTER components of an enumeration type are not supported yet')
            if (iand(attrs, DECL_PARAMETER) /= 0) call error('a component cannot be a PARAMETER')
            if (iand(attrs, DECL_VOLATILE) /= 0) call error('a component cannot be VOLATILE')
            if (iand(attrs, DECL_CONTIGUOUS) /= 0) then
                do j = 1, nkids(d)
                    e = kid(d, j)
                    shape = nodes(e)%b
                    if (shape == 0) shape = nodes(d)%b
                    if (.not. is_ptr .or. shape == 0) call error_at(e, 'component "'//nodes(e)%name// &
                        '" has the CONTIGUOUS attribute but is not an array pointer')
                end do
            end if
            if (iand(attrs, DECL_INTENT_IN + DECL_INTENT_OUT + DECL_INTENT_INOUT + DECL_OPTIONAL) /= 0) &
                call error('INTENT and OPTIONAL are only for dummy arguments')
            comp_private = iand(attrs, DECL_PRIVATE) /= 0 .or. (nodes(n)%c == 1 .and. iand(attrs, DECL_PUBLIC) == 0)
            if (comp_private .and. .not. in_module_scope(home)) &
                call error('a PRIVATE component is only meaningful in a type defined in a module')
            cdt = 0
            clen = -1
            deferred = .false.
            if (nodes(d)%op == BASE_PROCEDURE) then
                ! A procedure pointer component: the number of its procedure.
                if (.not. is_ptr) call error('a PROCEDURE component must be a POINTER')
                do j = 1, nkids(d)
                    e = kid(d, j)
                    call locate(e)
                    if (nodes(e)%b /= 0 .or. nodes(d)%b /= 0) call error('a procedure pointer cannot be an array')
                    lo = 1
                    ext = 0
                    slot = 0
                    k = new_ppc(nodes(d)%name)
                    if (nodes(e)%a /= 0) slot = new_slot(BANK_INT, '', .true., ival=ppc_default(e, k))
                    call add_component(dt, nodes(e)%name, TY_I8, 0, 0, lo, ext, -1, slot, .false., .false., &
                                       .false., .false.)
                    dtypes(dt)%leaves(dtypes(dt)%nleaf)%pproc = k
                    dtypes(dt)%leaves(dtypes(dt)%nleaf)%nopass = iand(attrs, DECL_NOPASS) /= 0
                end do
                cycle
            end if
            if (nodes(d)%op == BASE_DERIVED .and. nodes(d)%name == '*' .and. enum_ty == 0) then
                ! CLASS(*), ALLOCATABLE or POINTER component: its value.
                if (.not. (is_alloc .or. is_ptr)) call error('a CLASS(*) component must be ALLOCATABLE or a POINTER')
                do j = 1, nkids(d)
                    e = kid(d, j)
                    call locate(e)
                    if (nodes(e)%b /= 0 .or. nodes(d)%b /= 0) call error('array components of CLASS(*) are not supported yet')
                    lo = 1
                    ext = 0
                    call add_component(dt, nodes(e)%name, TY_I8, 0, 0, lo, ext, -1, &
                                       new_slot(BANK_INT, '', .true., ival=0_i8), .false., .false., .false., .false.)
                    dtypes(dt)%leaves(dtypes(dt)%nleaf)%is_any = .true.
                    dtypes(dt)%leaves(dtypes(dt)%nleaf)%owned = is_alloc
                end do
                cycle
            end if
            owned = .false.
            if (nodes(d)%op == BASE_DERIVED .and. is_alloc .and. nodes(d)%b == 0 .and. enum_ty == 0) then
                owned = .true.
                do j = 1, nkids(d)
                    if (nodes(kid(d, j))%b /= 0) owned = .false.
                end do
            end if
            if (nodes(d)%op == BASE_DERIVED .and. (is_ptr .or. owned) .and. enum_ty == 0) then
                ! A pointer to a derived type (this one, for a linked list): its
                ! handle, an INTEGER.
                if (nodes(d)%name == nodes(n)%name) then
                    pdt = dt
                else if (is_ptr .and. .not. owned .and. .not. type_known(nodes(d)%name)) then
                    ! A type defined later in the scoping unit.
                    pdt = forward_type(nodes(d)%name, d)
                else
                    pdt = find_type(nodes(d)%name)
                end if
                do j = 1, nkids(d)
                    e = kid(d, j)
                    call locate(e)
                    cname = nodes(e)%name
                    if (nodes(e)%b /= 0 .or. nodes(d)%b /= 0) &
                        call error('arrays of pointers to derived types are not supported yet')
                    if (nodes(e)%a /= 0 .and. nodes(e)%ival /= 1) &
                        call error('a pointer component is initialized with "=> null()"')
                    slot = 0
                    if (nodes(e)%a /= 0 .or. owned) slot = new_slot(BANK_INT, '', .true., ival=0_i8)
                    lo = 1
                    ext = 0
                    call add_component(dt, cname, TY_I8, 0, 0, lo, ext, -1, slot, .false., .false., .false., .false.)
                    dtypes(dt)%comps(dtypes(dt)%ncomp)%ptr_dt = pdt
                    dtypes(dt)%leaves(dtypes(dt)%nleaf)%ptr_dt = pdt
                    dtypes(dt)%leaves(dtypes(dt)%nleaf)%is_class = iand(attrs, DECL_CLASS) /= 0
                    dtypes(dt)%leaves(dtypes(dt)%nleaf)%owned = owned
                    if (owned) then
                        if (dtypes(pdt)%heap == 0 .and. pdt /= dt) &
                            call error(dt_name(pdt)//' cannot be an ALLOCATABLE component yet, since it has '// &
                                       'ALLOCATABLE or POINTER components')
                    end if
                end do
                cycle
            end if
            if (nodes(d)%op == BASE_DERIVED .and. enum_ty == 0 .and. is_alloc .and. &
                nodes(d)%name == nodes(n)%name) then
                ! An ALLOCATABLE array of this type (a tree's children): an
                ! ALLOCATABLE array of handles of objects of its heap, owned.
                if (iand(attrs, DECL_CLASS) /= 0) &
                    call error('a CLASS array component of its own type is not supported yet')
                do j = 1, nkids(d)
                    e = kid(d, j)
                    call locate(e)
                    sh = nodes(e)%b
                    if (sh == 0) sh = nodes(d)%b
                    do k = 1, nkids(sh)
                        if (nodes(kid(sh, k))%kind /= N_RANGE) call error('ALLOCATABLE array "'//nodes(e)%name// &
                                                                         '" must have a deferred shape, such as (:)')
                    end do
                    lo = 1
                    ext = 0
                    call add_component(dt, nodes(e)%name, TY_I8, 0, nkids(sh), lo, ext, -1, 0, .true., .false., &
                                       .false., .false.)
                    dtypes(dt)%comps(dtypes(dt)%ncomp)%ptr_dt = dt
                    dtypes(dt)%leaves(dtypes(dt)%nleaf)%ptr_dt = dt
                    dtypes(dt)%leaves(dtypes(dt)%nleaf)%owned_arr = .true.
                end do
                cycle
            end if
            if (nodes(d)%op == BASE_DERIVED .and. enum_ty == 0) then
                if (nodes(d)%name == nodes(n)%name) &
                    call error('a type cannot contain a component of its own type, except a pointer')
                cdt = find_type(nodes(d)%name)
                if (cdt == dt) call error('a type cannot contain a component of its own type')
                ty = TY_DT
            else
                if (enum_ty /= 0) then
                    ty = enum_ty
                else
                    ty = base_type(nodes(d)%op, nodes(d)%a)
                end if
                if (ty == TY_STR .and. iand(attrs, DECL_LEN_COLON) /= 0) then
                    if (is_ptr) call error('POINTER components of deferred-length CHARACTER are not supported yet')
                    if (.not. is_alloc) call error('a CHARACTER component of deferred length (len=:) must be '// &
                                                   'ALLOCATABLE or a POINTER')
                    deferred = .true.
                else if (ty == TY_STR) then
                    if (iand(attrs, DECL_LEN_STAR + DECL_LEN_COLON) /= 0) &
                        call error('a CHARACTER component must have a constant length')
                    clen = 1
                    if (nodes(d)%c /= 0) then
                        len8 = const_int(nodes(d)%c)
                        clen = int(max(len8, 0_i8))
                        ! (Of an assumed LEN parameter: that of the actual argument.)
                        if (uses_assumed(nodes(d)%c)) clen = -1
                    end if
                end if
            end if
            do j = 1, nkids(d)
                e = kid(d, j)
                call locate(e)
                cname = nodes(e)%name
                do k = 1, dtypes(dt)%ncomp
                    if (dtypes(dt)%comps(k)%name == cname) call error('component "'//cname//'" is declared twice')
                end do
                if (dtypes(dt)%parent /= 0) then
                    if (component_path_len(dtypes(dt)%parent, cname) > 0) &
                        call error('component "'//cname//'" is already a component of the parent type')
                end if
                shape = nodes(e)%b
                if (shape == 0) shape = nodes(d)%b
                lo = 1
                ext = 0
                ndef = 0
                if (is_ptr) then
                    if (shape /= 0) then
                        if (.not. is_assumed_shape(shape)) &
                            call error('POINTER component "'//cname//'" must have a deferred shape, such as (:)')
                    end if
                    if (nodes(e)%a /= 0 .and. nodes(e)%ival /= 1) &
                        call error('a pointer component is initialized with "=> null()"')
                    call add_component(dt, cname, ty, cdt, max(nkids_or_zero(shape), 1), lo, ext, clen, 0, &
                                       .false., .false., .true., shape == 0)
                    if (nodes(e)%a /= 0) then
                        if (.not. (nodes(nodes(e)%a)%kind == N_CALL .and. nodes(nodes(e)%a)%name == 'null')) &
                            call component_initial_target(dt, d, e)
                    end if
                    cycle
                end if
                if (shape /= 0) then
                    call constant_shape(shape, cname, lo, ext, ndef)
                    if (is_alloc .and. ndef /= nkids(shape)) &
                        call error('ALLOCATABLE component "'//cname//'" must have a deferred shape, such as (:)')
                    if (.not. is_alloc .and. ndef > 0) call error('component "'//cname//'" needs constant bounds')
                else if (is_alloc .and. .not. deferred) then
                    ! An ALLOCATABLE scalar: an ALLOCATABLE array of one element.
                    if (nodes(e)%a /= 0) call error('an ALLOCATABLE component cannot have a default value')
                    call add_component(dt, cname, ty, cdt, 1, lo, ext, clen, 0, .true., .false., .false., .false.)
                    dtypes(dt)%leaves(dtypes(dt)%nleaf)%alloc_scalar = .true.
                    cycle
                end if
                slot = 0
                parr = 0
                if (nodes(e)%a /= 0 .and. cdt /= 0) then
                    ! A structure constructor of constants: the defaults of
                    ! the component's leaves (set after it is added).
                    if (is_alloc) call error('an ALLOCATABLE component cannot have a default value')
                    if (shape /= 0) call error('a default value for an array component of derived type is not '// &
                                               'supported yet')
                    k = dtypes(dt)%nleaf
                    call add_component(dt, cname, ty, cdt, 0, lo, ext, clen, 0, .false., .false., .false., .false.)
                    call constructor_default(k, cdt, nodes(e)%a, cname)
                    cycle
                end if
                if (nodes(e)%a /= 0) then
                    if (is_alloc) call error('an ALLOCATABLE component cannot have a default value')
                    if (rank_of(nodes(e)%a) > 0) then
                        ! An array default: a static array of the
                        ! component's shape.
                        if (shape == 0) call error('the default value of the scalar component "'//cname// &
                                                   '" must be a scalar')
                        parr = new_array('', nkids(shape))
                        call set_array_type(parr, ty)
                        if (ty == TY_STR) prog%arrays(parr)%clen = clen
                        prog%arrays(parr)%lo(1:nkids(shape)) = lo(1:nkids(shape))
                        prog%arrays(parr)%ext(1:nkids(shape)) = ext(1:nkids(shape))
                        prog%arrays(parr)%is_static = .true.
                        call init_array(parr, ty, nkids(shape), nodes(e)%a, cname, .false.)
                    else
                        slot = const_value(nodes(e)%a, ty, cname)
                        if (ty == TY_STR) prog%cinit(slot)%s = fit_text(prog%cinit(slot)%s, clen)
                    end if
                end if
                if (deferred .and. shape /= 0) then
                    ! An array of deferred length: an ALLOCATABLE array whose length
                    ! assignment and ALLOCATE give, as for such a variable.
                    call add_component(dt, cname, ty, cdt, nkids_or_zero(shape), lo, ext, -1, slot, &
                                       .true., .false., .false., .false.)
                    cycle
                end if
                call add_component(dt, cname, ty, cdt, nkids_or_zero(shape), lo, ext, clen, slot, &
                                   is_alloc .and. .not. deferred, deferred, .false., .false.)
                if (parr /= 0) dtypes(dt)%leaves(dtypes(dt)%nleaf)%init_arr = parr
            end do
        end do
        if (pdt_home > 0) then
            ! An instance of a parameterized type: its LEN parameters, as
            ! hidden components (after the others, so constructors and I/O
            ! leave them out).
            do i = 1, size(pdt_len_names)
                slot = 0
                if (.not. pdt_len_assumed(i)) slot = new_slot(BANK_INT, '', .true., ival=pdt_len_vals(i))
                lo = 1
                ext = 0
                call add_component(dt, '$'//pdt_len_names(i)%s, pdt_len_tys(i), 0, 0, lo, ext, -1, slot, &
                                   .false., .false., .false., .false.)
            end do
        end if
        comp_private = .false.
        call locate(n)
        if (dtypes(dt)%nleaf == 0) then
            ! (With a default value, so that constructors need not give it.)
            fv = logical_const(.false.)
            call add_component(dt, '$empty', TY_L, 0, 0, lo, ext, -1, fv%slot, .false., .false., .false., .false.)
        end if
        sid = add_symbol(nodes(n)%name, TY_NONE, 0, .false.)
        syms(sid)%is_type = .true.
        syms(sid)%dt = dt
        call make_heap(dt)
        if (nodes(n)%ival == 1) syms(sid)%access = 2
        if (nodes(n)%ival == 2) syms(sid)%access = 1
        call resolve_forward(nodes(n)%name, dt)
    contains
        !> Whether name is a derived type here.
        logical function type_known(name) result(yes)
            character(*), intent(in) :: name
            integer :: id
            id = lookup(name)
            yes = .false.
            if (id > 0) yes = syms(id)%is_type
        end function type_known

        !> -k for type name, to be defined later in this scope (fwd_names).
        integer function forward_type(name, decl) result(k)
            character(*), intent(in) :: name
            integer, value :: decl
            type(name_t), allocatable :: tn(:)
            integer, allocatable :: ts(:), tnd(:)
            integer :: j
            do j = 1, nfwd
                if (fwd_scopes(j) == cur_scope .and. fwd_names(j)%s == name) then
                    k = -j
                    return
                end if
            end do
            if (.not. allocated(fwd_names)) allocate (fwd_names(8), fwd_scopes(8), fwd_nodes(8))
            if (nfwd == size(fwd_names)) then
                allocate (tn(2*nfwd), ts(2*nfwd), tnd(2*nfwd))
                tn(1:nfwd) = fwd_names(1:nfwd)
                ts(1:nfwd) = fwd_scopes(1:nfwd)
                tnd(1:nfwd) = fwd_nodes(1:nfwd)
                call move_alloc(tn, fwd_names)
                call move_alloc(ts, fwd_scopes)
                call move_alloc(tnd, fwd_nodes)
            end if
            nfwd = nfwd + 1
            fwd_names(nfwd)%s = name
            fwd_scopes(nfwd) = cur_scope
            fwd_nodes(nfwd) = decl
            k = -nfwd
        end function forward_type

        !> Type name, just defined as dt: the pointer components that named
        !> it before (in this type or any that copied their leaves) now point
        !> to it.
        subroutine resolve_forward(name, dt)
            character(*), intent(in) :: name
            integer, value :: dt
            integer :: k, t, m
            do k = 1, nfwd
                if (fwd_scopes(k) /= cur_scope .or. fwd_names(k)%s /= name) cycle
                fwd_scopes(k) = 0
                do t = 1, ndtypes
                    do m = 1, dtypes(t)%ncomp
                        if (dtypes(t)%comps(m)%ptr_dt == -k) dtypes(t)%comps(m)%ptr_dt = dt
                    end do
                    do m = 1, dtypes(t)%nleaf
                        if (dtypes(t)%leaves(m)%ptr_dt == -k) dtypes(t)%leaves(m)%ptr_dt = dt
                    end do
                end do
            end do
        end subroutine resolve_forward

        !> Default x of a scalar component of type sdt (named cname), whose
        !> leaves in dt follow leaf base: x is a structure constructor whose
        !> values are constants (or constructors of such), each the default
        !> of its leaves; components it omits keep their type's defaults.
        recursive subroutine constructor_default(base, sdt, x, cname)
            integer, value :: base, sdt, x
            character(*), intent(in) :: cname
            integer :: q, c, a, pos, lf, cslot
            call locate(x)
            if (nodes(x)%kind /= N_CALL .or. nodes(x)%name /= dtypes(sdt)%name) &
                call error('default values of component "'//cname//'" other than structure constructors of '// &
                           dt_name(sdt)//' are not supported yet')
            if (dtypes(sdt)%parent /= 0 .and. nkids(x) > 0) &
                call error('the default value of component "'//cname//'", of an extended type, is not supported yet')
            pos = 0
            do q = 1, nkids(x)
                a = kid(x, q)
                call locate(a)
                c = 0
                if (nodes(a)%kind == N_KWARG) then
                    do c = dtypes(sdt)%ncomp, 1, -1
                        if (dtypes(sdt)%comps(c)%name == nodes(a)%name) exit
                    end do
                    if (c == 0) call error(dt_name(sdt)//' has no component "'//nodes(a)%name//'"')
                    a = nodes(a)%a
                else
                    pos = pos + 1
                    if (pos > dtypes(sdt)%ncomp) call error('too many values in the constructor of '//dt_name(sdt))
                    c = pos
                end if
                lf = base + dtypes(sdt)%comps(c)%leaf0
                if (dtypes(sdt)%comps(c)%dt /= 0 .and. dtypes(sdt)%comps(c)%rank == 0 .and. &
                    .not. dtypes(sdt)%comps(c)%alloc .and. dtypes(sdt)%comps(c)%ptr_dt == 0) then
                    call constructor_default(lf - 1, dtypes(sdt)%comps(c)%dt, a, cname//'%'//dtypes(sdt)%comps(c)%name)
                    cycle
                end if
                if (dtypes(sdt)%comps(c)%dt /= 0 .or. dtypes(sdt)%comps(c)%rank /= 0 .or. &
                    dtypes(dt)%leaves(lf)%alloc .or. dtypes(dt)%leaves(lf)%deferred .or. &
                    dtypes(dt)%leaves(lf)%pointer .or. dtypes(dt)%leaves(lf)%ptr_dt /= 0 .or. &
                    dtypes(dt)%leaves(lf)%pproc /= 0) &
                    call error('the default value of component "'//cname//'" gives "'// &
                               dtypes(sdt)%comps(c)%name//'", which is not a scalar of intrinsic type: '// &
                               'not supported yet')
                cslot = const_value(a, dtypes(dt)%leaves(lf)%ty, cname//'%'//dtypes(sdt)%comps(c)%name)
                if (dtypes(dt)%leaves(lf)%ty == TY_STR) &
                    prog%cinit(cslot)%s = fit_text(prog%cinit(cslot)%s, dtypes(dt)%leaves(lf)%clen)
                dtypes(dt)%leaves(lf)%init_slot = cslot
            end do
        end subroutine constructor_default

        integer function nkids_or_zero(sh)
            integer, value :: sh
            nkids_or_zero = 0
            if (sh /= 0) nkids_or_zero = nkids(sh)
        end function nkids_or_zero
        !> Whether expression x uses an assumed LEN parameter of the instance.
        logical function uses_assumed(x) result(yes)
            integer, value :: x
            integer :: q
            yes = .false.
            if (pdt_home == 0 .or. x == 0) return
            do q = 1, size(pdt_len_names)
                if (pdt_len_assumed(q)) then
                    if (refers_to(x, pdt_len_names(q)%s)) yes = .true.
                end if
            end do
        end function uses_assumed
    end subroutine compile_typedef

    !> POINTER component e (of declaration d) of type dt initialized with a
    !> target, => t (F2008): a hidden pointer of the type's scope, declared
    !> as the component is and initialized with t there (where t is known,
    !> PRIVATE or not), whose association each object's component takes.
    subroutine component_initial_target(dt, d, e)
        integer, value :: dt, d, e
        integer :: decl, ent, sid, lf
        character(:), allocatable :: hname
        nhidden = nhidden + 1
        hname = '$pinit_c'//int_str(int(nhidden, kind=i8))
        lf = dtypes(dt)%nleaf
        decl = new_node(N_DECL, nodes(d)%line, nodes(d)%col)
        ent = new_node(N_ENTITY, nodes(e)%line, nodes(e)%col)
        nodes(decl) = nodes(d)
        nodes(decl)%nk = 0
        nodes(ent) = nodes(e)
        nodes(ent)%name = hname
        call add_kid(decl, ent)
        call declare(decl)
        call note_ptr_inits(decl, in_module .and. cur_proc == 0)
        sid = lookup(hname)
        dtypes(dt)%leaves(lf)%pinit_arr = syms(sid)%arr
    end subroutine component_initial_target

    !> The heap for objects of type dt that are allocated through pointers: a
    !> hidden array of the type, which grows. An ALLOCATABLE component is a
    !> column of box numbers, as in an array of structures; a type with
    !> POINTER array components or ALLOCATABLE components of derived type with
    !> such components of their own has no heap (pointers to it are not
    !> supported).
    module subroutine make_heap(dt)
        integer, value :: dt
        integer :: m, sh, rg, root, arr, id, lid, pid, plid, k
        logical :: saved_static
        character(:), allocatable :: pname
        do m = 1, dtypes(dt)%nleaf
            if (dtypes(dt)%leaves(m)%pointer .or. dtypes(dt)%leaves(m)%ragged) return
        end do
        sh = new_node(N_SHAPE, at_line, at_col)
        rg = new_node(N_RANGE, at_line, at_col)
        call add_kid(sh, rg)
        if (dtypes(dt)%parent /= 0) then
            if (dtypes(dtypes(dt)%parent)%heap == 0) return
        end if
        saved_static = static_decl
        static_decl = .true.
        call declare_dt_var('$heap#'//int_str(int(dt, kind=i8)), dt, sh, .true.)
        static_decl = saved_static
        dtypes(dt)%heap = lookup('$heap#'//int_str(int(dt, kind=i8)))
        root = dtypes(dt)%root
        if (dt == root) then
            dtypes(dt)%heap_count = new_slot(BANK_INT, '', .true., ival=0_i8)
            ! The dynamic type of each object.
            arr = new_array('$tid#'//int_str(int(dt, kind=i8)), 1)
            call set_array_type(arr, TY_I8)
            prog%arrays(arr)%is_allocatable = .true.
            id = add_symbol('$tid#'//int_str(int(dt, kind=i8)), TY_I8, 0, .false.)
            syms(id)%rank = 1
            syms(id)%arr = arr
            dtypes(dt)%tid_arr = id
            allocate (dtypes(dt)%cols(16))
            call add_col(arr)
        else
            dtypes(dt)%heap_count = dtypes(root)%heap_count
        end if
        ! Inherited leaves share the parent's arrays; the others are new
        ! columns of the hierarchy.
        pname = ''
        if (dtypes(dt)%parent /= 0) pname = dtypes(dt)%comps(1)%name//'%'
        do m = 1, dtypes(dt)%nleaf
            lid = find_in_scope(cur_scope, '$heap#'//int_str(int(dt, kind=i8))//'%'//dtypes(dt)%leaves(m)%path)
            if (len(pname) > 0) then
                if (index(dtypes(dt)%leaves(m)%path, pname) == 1) then
                    pid = dtypes(dtypes(dt)%parent)%heap
                    plid = find_in_scope(syms(pid)%scope, syms(pid)%name//'%'// &
                                         dtypes(dt)%leaves(m)%path(len(pname) + 1:))
                    syms(lid)%arr = syms(plid)%arr
                    cycle
                end if
            end if
            ! (The extents of an array component, which OP_HEAP_GROW keeps
            ! for each object.)
            if (dtypes(dt)%leaves(m)%rank > 0 .and. .not. dtypes(dt)%leaves(m)%alloc) then
                k = dtypes(dt)%leaves(m)%rank
                prog%arrays(syms(lid)%arr)%lo(1:k) = dtypes(dt)%leaves(m)%lo(1:k)
                prog%arrays(syms(lid)%arr)%ext(1:k) = dtypes(dt)%leaves(m)%ext(1:k)
            end if
            prog%arrays(syms(lid)%arr)%boxes = dtypes(dt)%leaves(m)%alloc
            if (dtypes(dt)%leaves(m)%owned_arr .or. (dtypes(dt)%leaves(m)%alloc .and. &
                dtypes(dt)%leaves(m)%owned .and. dtypes(dt)%leaves(m)%ptr_dt > 0 .and. &
                .not. dtypes(dt)%leaves(m)%is_any)) &
                prog%arrays(syms(lid)%arr)%own_root = dtypes(dtypes(dt)%leaves(m)%ptr_dt)%root
            call add_col(syms(lid)%arr)
        end do
    contains
        subroutine add_col(a)
            integer, value :: a
            integer, allocatable :: tmp(:)
            if (dtypes(root)%ncols == size(dtypes(root)%cols)) then
                allocate (tmp(2*dtypes(root)%ncols))
                tmp(1:dtypes(root)%ncols) = dtypes(root)%cols(1:dtypes(root)%ncols)
                call move_alloc(tmp, dtypes(root)%cols)
            end if
            dtypes(root)%ncols = dtypes(root)%ncols + 1
            dtypes(root)%cols(dtypes(root)%ncols) = a
        end subroutine add_col
    end subroutine make_heap

    !> For a CLASS(*) entity n (variable, dummy or component): 1 when it is
    !> ALLOCATABLE, 2 when it is a POINTER, else 0 (a nonallocatable dummy).
    module integer function any_attr(n) result(attr)
        integer, value :: n
        integer :: id, q, bid, sdt, z
        character(:), allocatable :: nm
        attr = 0
        if (.not. is_any_node(n)) return
        id = lookup(nodes(n)%name)
        if (nodes(n)%kind == N_CALL .and. syms(id)%proc > 0) then
            ! A reference to a function with a CLASS(*) result.
            attr = merge(2, 1, procs(syms(id)%proc)%rany_ptr)
            return
        end if
        nm = syms(id)%name
        q = index(nm, '%')
        if (q == 0) then
            if (syms(id)%is_alloc) attr = 1
            if (syms(id)%is_pointer) attr = 2
            return
        end if
        ! A component: the leaf of the object's type.
        bid = lookup(nm(1:q - 1))
        if (bid == 0) return
        sdt = syms(bid)%dt
        if (sdt <= 0) return
        do z = 1, dtypes(sdt)%nleaf
            if (dtypes(sdt)%leaves(z)%path == nm(q + 1:)) attr = merge(1, 2, dtypes(sdt)%leaves(z)%owned)
        end do
    end function any_attr

    !> Whether a pointer to type dt may point to the elements of one rank-1
    !> array of the type (its handle the subscript): a type without a heap,
    !> or with ALLOCATABLE components (whose heap came later, so such
    !> pointers keep working as they did).
    module logical function aliasable(dt) result(yes)
        integer, value :: dt
        integer :: m
        yes = dtypes(dt)%heap == 0
        do m = 1, dtypes(dt)%nleaf
            if (dtypes(dt)%leaves(m)%alloc) yes = .true.
        end do
    end function aliasable

    !> Types with one component v of each intrinsic type, whose objects hold
    !> intrinsic values in CLASS(*).
    module subroutine make_wrappers()
        integer :: ty, dt
        integer(i8) :: lo(MAX_RANK), ext(MAX_RANK)
        type(dtype_t), allocatable :: tmp(:)
        lo = 1
        ext = 0
        do ty = TY_I4, TY_LAST_INTRINSIC
            if (ty == TY_DT) cycle
            if (.not. allocated(dtypes)) allocate (dtypes(16))
            if (ndtypes == size(dtypes)) then
                allocate (tmp(2*ndtypes))
                tmp(1:ndtypes) = dtypes(1:ndtypes)
                call move_alloc(tmp, dtypes)
            end if
            ndtypes = ndtypes + 1
            dt = ndtypes
            dtypes(dt)%name = lower(type_name(ty))
            dtypes(dt)%scope = cur_scope
            dtypes(dt)%root = dt
            allocate (dtypes(dt)%comps(2), dtypes(dt)%leaves(2), dtypes(dt)%binds(1))
            call add_component(dt, 'v', ty, 0, 0, lo, ext, merge(32, -1, ty == TY_C16), 0, .false., ty == TY_STR, .false., &
                               .false.)
            call make_heap(dt)
            wrapper(ty) = dt
        end do
    end subroutine make_wrappers

    !> Whether n designates a CLASS(*) entity (variable, dummy or component).
    module logical function is_any_node(n) result(yes)
        integer, value :: n
        integer :: id
        yes = .false.
        if (nodes(n)%kind /= N_NAME .and. nodes(n)%kind /= N_CALL) return
        id = lookup(nodes(n)%name)
        if (id == 0) return
        ! (Not a CLASS(*) array or its element: see any_array_sym. An array
        ! of structures with a CLASS(*) component has a leaf of handles.)
        yes = syms(id)%is_any .and. .not. any_storage(id)
        ! A reference to a function whose result is CLASS(*).
        if (nodes(n)%kind == N_CALL .and. syms(id)%proc > 0) yes = procs(syms(id)%proc)%rany
    end function is_any_node

    !> The symbol of the CLASS(*) array that node n names (whole, or an
    !> element or section of it), else 0.
    module integer function any_array_sym(n) result(id)
        integer, value :: n
        id = 0
        if (nodes(n)%kind /= N_NAME .and. nodes(n)%kind /= N_CALL) return
        id = lookup(nodes(n)%name)
        if (id == 0) return
        if (.not. (syms(id)%is_any .and. any_storage(id))) id = 0
    end function any_array_sym

    !> Whether symbol id is a CLASS(*) array that has its actual's storage.
    logical function any_storage(id)
        integer, value :: id
        any_storage = .false.
        if (syms(id)%rank == 0 .or. syms(id)%arr <= 0) return
        any_storage = prog%arrays(syms(id)%arr)%any_type
    end function any_storage

    !> Whether dummy i of procedure pid is a CLASS(*) array.
    module logical function any_array_dummy(pid, i)
        integer, value :: pid, i
        any_array_dummy = procs(pid)%dany(i) .and. procs(pid)%drank(i) > 0
    end function any_array_dummy

    !> Actual argument k of dummy i of pid: a CLASS(*) array dummy takes an
    !> array of an intrinsic type (its storage, with its type), and a CLASS(*)
    !> array can only be passed to one.
    module subroutine check_any_array_actual(k, pid, i)
        integer, value :: k, pid, i
        integer :: dt
        call locate(k)
        if (any_array_dummy(pid, i)) then
            ! (An array of a derived type was made an array of handles to
            ! copies by expand_actuals.)
            if (is_struct(k, dt) .or. class_array_dt(k) /= 0) &
                call error('this array of derived type cannot be passed to a CLASS(*) array yet; give a whole '// &
                           'array of rank 1, not of CLASS')
        else if (any_array_sym(k) > 0) then
            call error('a CLASS(*) array or its element can only be passed to a CLASS(*) dummy; use SELECT TYPE')
        end if
        call locate(k)
    end subroutine check_any_array_actual

    !> The dynamic type of a CLASS(*) array that holds values of intrinsic type
    !> ty, as S_ARR_TYPE gives it: bank*32 + kind.
    module integer function any_type_code(ty)
        integer, value :: ty
        any_type_code = bank_of(ty)*32 + kind_of(ty)
    end function any_type_code

    !> The dynamic type of CLASS(*) array symbol id (see any_type_code).
    module function any_array_type(id) result(code)
        integer, value :: id
        type(val_t) :: code
        integer :: pc
        code = temp(TY_I8)
        pc = emit(OP_CALL_INTRINSIC, code%slot, syms(id)%arr, 0, S_ARR_TYPE, 0, at_line, at_col)
    end function any_array_type

    !> Element e of CLASS(*) array symbol id, by its dynamic type (one branch
    !> for each intrinsic type, with a view of the array of that type): not
    !> back, a new CLASS(*) value in symbol hid holding a copy of it (its object
    !> in symbol row); back, the element gets the value of that object again.
    module recursive subroutine any_element(e, id, hid, row, back, out)
        integer, value :: e, id, hid, row
        logical, intent(in) :: back
        logical, intent(in), optional :: out
        integer :: ty, j, arr, vid, el, w, pc, jskip, nend, dt
        integer, allocatable :: ends(:)
        type(val_t) :: code, cv, c, tv
        call locate(e)
        if (nodes(e)%kind /= N_CALL) call error('a whole CLASS(*) array cannot be given where a CLASS(*) scalar '// &
                                                'is wanted')
        if (rank_of(e) > 0) call error('a section of a CLASS(*) array cannot be given where a CLASS(*) scalar '// &
                                       'is wanted')
        code = any_array_type(id)
        c = temp(TY_L)
        nend = 0
        allocate (ends(TY_LAST_INTRINSIC + ndtypes))
        ! Handles to objects of a derived type (rank 1): the object copied.
        do dt = 1, ndtypes
            if (any(wrapper == dt) .or. dtypes(dt)%heap == 0 .or. syms(id)%rank /= 1) cycle
            cv = constant_int(int(ANY_ARR_DT + dt, kind=i8), TY_I8)
            pc = emit(OP_IEQ, c%slot, code%slot, cv%slot, 0, 0, at_line, at_col)
            jskip = emit(OP_JMPF, 0, c%slot, 0, 0, 0, at_line, at_col)
            arr = new_array('', syms(id)%rank)
            call set_array_type(arr, TY_I8)
            vid = add_symbol('$av'//int_str(int(arr, kind=i8)), TY_I8, 0, .false.)
            syms(vid)%rank = syms(id)%rank
            syms(vid)%arr = arr
            prog%arrays(arr)%keep_bounds = .true.
            pc = emit(OP_BIND, arr, syms(id)%arr, 0, 0, 0, at_line, at_col)
            el = new_node(N_CALL, nodes(e)%line, nodes(e)%col)
            nodes(el)%name = syms(vid)%name
            do j = 1, nkids(e)
                call add_kid(el, kid(e, j))
            end do
            if (back) then
                call emit_assignment(heap_element(dt, el), heap_element(dt, name_node_of(row)))
            else
                call new_object(row, dt)
                call emit_assignment(heap_element(dt, name_node_of(row)), heap_element(dt, el))
                tv = constant_int(int(dt, kind=i8), TY_I8)
                call any_combine(hid, tv, row)
            end if
            call locate(e)
            nend = nend + 1
            ends(nend) = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
            call patch_target(jskip, prog%nc + 1)
        end do
        do ty = TY_I4, TY_LAST_INTRINSIC
            if (ty == TY_DT) cycle
            cv = constant_int(int(any_type_code(ty), kind=i8), TY_I8)
            pc = emit(OP_IEQ, c%slot, code%slot, cv%slot, 0, 0, at_line, at_col)
            jskip = emit(OP_JMPF, 0, c%slot, 0, 0, 0, at_line, at_col)
            arr = new_array('', syms(id)%rank)
            call set_array_type(arr, ty)
            vid = add_symbol('$av'//int_str(int(arr, kind=i8)), ty, 0, .false.)
            syms(vid)%rank = syms(id)%rank
            syms(vid)%arr = arr
            prog%arrays(arr)%keep_bounds = .true.
            pc = emit(OP_BIND, arr, syms(id)%arr, 0, 0, 0, at_line, at_col)
            el = new_node(N_CALL, nodes(e)%line, nodes(e)%col)
            nodes(el)%name = syms(vid)%name
            do j = 1, nkids(e)
                call add_kid(el, kid(e, j))
            end do
            w = wrapper(ty)
            if (back) then
                call emit_assignment(el, wrapper_value(w, name_node_of(row)))
            else
                call new_object(row, w)
                if (present(out)) then
                    if (out) then
                        call wrapper_store_defined(w, row, el)
                    else
                        call emit_assignment(wrapper_value(w, name_node_of(row)), el)
                    end if
                else
                    call emit_assignment(wrapper_value(w, name_node_of(row)), el)
                end if
                tv = constant_int(int(w, kind=i8), TY_I8)
                call any_combine(hid, tv, row)
            end if
            call locate(e)
            nend = nend + 1
            ends(nend) = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
            call patch_target(jskip, prog%nc + 1)
        end do
        do j = 1, nend
            call patch_target(ends(j), prog%nc + 1)
        end do
    end subroutine any_element

    !> The component v of the wrapper object (type w) with handle node h.
    module function wrapper_value(w, h) result(e)
        integer, value :: w, h
        integer :: e
        e = new_node(N_CALL, nodes(h)%line, nodes(h)%col)
        nodes(e)%name = heap_name(w)//'%v'
        call add_kid(e, h)
    end function wrapper_value

    !> Symbol hsym gets type t * ANY_SHIFT + the object in symbol row.
    module subroutine any_combine(hsym, t, row)
        integer, value :: hsym, row
        type(val_t), intent(in) :: t
        type(val_t) :: sh, m
        integer :: pc
        sh = constant_int(ANY_SHIFT, TY_I8)
        m = temp(TY_I8)
        pc = emit(OP_IMUL, m%slot, t%slot, sh%slot, 0, 8, at_line, at_col)
        pc = emit(OP_IADD, syms(hsym)%slot, m%slot, syms(row)%slot, 0, 8, at_line, at_col)
    end subroutine any_combine

    !> A new CLASS(*) value holding a copy of e, in a new hidden variable
    !> (returned); row gets the object's handle (0 for a copy of a CLASS(*)),
    !> w its type when that is known (0 otherwise).
    module recursive integer function any_value(e, row, w, out) result(hid)
        integer, value :: e
        integer, intent(out) :: row, w
        logical, intent(in), optional :: out
        logical :: undefined_ok
        integer :: hv, edt, pc, t
        logical :: poly
        type(val_t) :: v, tv
        hid = hidden_handle()
        row = 0
        w = 0
        undefined_ok = .false.
        if (present(out)) undefined_ok = out
        if (any_array_sym(e) > 0) then
            ! An element of a CLASS(*) array: by its dynamic type.
            row = hidden_handle()
            call any_element(e, any_array_sym(e), hid, row, .false., undefined_ok)
            return
        end if
        if (is_any_node(e)) then
            v = gen_expr(e)
            call locate(e)
            pc = emit(OP_ANY_CLONE, syms(hid)%slot, v%slot, 0, 0, 0, at_line, at_col)
            return
        end if
        row = hidden_handle()
        hv = dt_handle(e, edt, poly)
        if (hv /= 0) then
            call clone_object(row, hv, edt)
            if (poly) then
                t = new_node(N_CALL, at_line, at_col)
                nodes(t)%name = tid_name(edt)
                call add_kid(t, name_node_of(row))
                tv = gen_expr(t)
            else
                tv = constant_int(int(edt, kind=i8), TY_I8)
                w = edt
            end if
        else if (is_struct(e, edt)) then
            if (dtypes(edt)%heap == 0) call error_at(e, dt_name(edt)//' cannot be held by CLASS(*) yet, since it '// &
                                                    'has ALLOCATABLE or POINTER components')
            ! (In the element loop of an elemental call: the current element.)
            if (rank_of(e) > 0 .and. cur_loop /= 0) e = loop_element(e)
            call new_object(row, edt)
            call emit_assignment(heap_element(edt, name_node_of(row)), e)
            tv = constant_int(int(edt, kind=i8), TY_I8)
            w = edt
        else
            if (rank_of(e) > 0 .and. cur_loop == 0) call error_at(e, 'arrays in CLASS(*) are not supported yet')
            ! (In the element loop of an elemental call: the current element.)
            if (rank_of(e) > 0) then
                e = element_name(e, t)
            else
                t = value_type(e)
            end if
            call locate(e)
            if (t == TY_NONE .or. t > TY_LAST_INTRINSIC) call error_at(e, 'this value cannot be held by CLASS(*)')
            w = wrapper(t)
            call new_object(row, w)
            if (undefined_ok) then
                call wrapper_store_defined(w, row, e)
            else
                call emit_assignment(wrapper_value(w, name_node_of(row)), e)
            end if
            tv = constant_int(int(w, kind=i8), TY_I8)
        end if
        call any_combine(hid, tv, row)
    contains
        !> A name for the value of array expression x's current element in the
        !> element loop: a hidden scalar holding it; ty is its type.
        integer function element_name(x, ty) result(nm)
            integer, value :: x
            integer, intent(out) :: ty
            type(val_t) :: ev
            integer :: sid
            ev = gen_expr(x)
            call locate(x)
            ty = ev%ty
            nhidden = nhidden + 1
            sid = add_symbol('$el'//int_str(int(nhidden, kind=i8)), ty, ev%slot, .false.)
            nm = new_node(N_NAME, nodes(x)%line, nodes(x)%col)
            nodes(nm)%name = syms(sid)%name
        end function element_name
    end function any_value

    !> Whether actual argument k of a TARGET CLASS(*) dummy can be given as a
    !> view (any_view): a scalar variable of intrinsic type, not a constant.
    module logical function any_view_ok(k) result(ok)
        integer, value :: k
        integer :: id
        ok = .false.
        if (nodes(k)%kind /= N_NAME) return
        id = lookup(nodes(k)%name)
        if (id == 0) return
        if (syms(id)%name(1:1) == '$' .or. syms(id)%is_param .or. syms(id)%proc /= 0) return
        if (syms(id)%pres /= 0 .or. syms(id)%is_any .or. syms(id)%ptr_dt /= 0) return
        if (syms(id)%ty == TY_NONE .or. syms(id)%ty > TY_LAST_INTRINSIC) return
        if (rank_of(k) /= 0) return
        ok = wrapper(syms(id)%ty) /= 0
    end function any_view_ok

    !> Variable k given to a TARGET CLASS(*) dummy: the node of a CLASS(*)
    !> value whose object is a view of k (of k's wrapper type), so that the
    !> dummy, and pointers to it, designate k itself. The view's handle h
    !> (<= 0) is held as the row ANY_SHIFT + h, above the rows of objects,
    !> which the VM turns back into h.
    module integer function any_view(k) result(h)
        integer, value :: k
        integer :: w, one, hid
        type(val_t) :: tv
        call locate(k)
        w = wrapper(syms(lookup(nodes(k)%name))%ty)
        one = hidden_handle()
        call emit_view(w, [k], one)
        hid = hidden_handle()
        tv = constant_int(int(w, kind=i8) + 1, TY_I8)
        call any_combine(hid, tv, one)
        syms(hid)%pres = 0
        h = name_node_of(hid)
    end function any_view

    !> The object in symbol row of wrapper type w gets variable e's value and
    !> whether it is defined (for an INTENT(OUT) CLASS(*) dummy, whose actual
    !> argument need not be defined; a CHARACTER one brings its length).
    module subroutine wrapper_store_defined(w, row, e)
        integer, value :: w, row, e
        integer :: col, id, pc
        type(val_t) :: one, idx, src
        call locate(e)
        id = 0
        if (nodes(e)%kind == N_NAME .or. nodes(e)%kind == N_CALL) id = lookup(nodes(e)%name)
        if (id == 0) then
            call emit_assignment(wrapper_value(w, name_node_of(row)), e)
            return
        end if
        if (nodes(e)%kind == N_NAME .and. syms(id)%rank == 0 .and. syms(id)%slot /= 0) then
            src = val_t(syms(id)%slot, syms(id)%ty)
        else if (nodes(e)%kind == N_CALL .and. syms(id)%rank > 0 .and. syms(id)%proc == 0 .and. &
                 rank_of(e) == 0) then
            src = temp(syms(id)%ty)
            pc = emit(OP_ALOADX, src%slot, syms(id)%arr, gen_index(e, id), 0, 0, at_line, at_col)
        else
            call emit_assignment(wrapper_value(w, name_node_of(row)), e)
            return
        end if
        call locate(e)
        col = lookup(heap_name(w)//'%v')
        one = constant_int(1_i8, TY_I8)
        idx = temp(TY_I8)
        pc = emit(OP_ISUB, idx%slot, syms(row)%slot, one%slot, 0, 8, at_line, at_col)
        pc = emit(OP_ASTOREX, 0, syms(col)%arr, idx%slot, src%slot, 0, at_line, at_col)
    end subroutine wrapper_store_defined

    !> t = e for a CLASS(*) entity t: a copy of e (the old object is freed,
    !> unless keep_old: ALLOCATE of a pointer, whose old target others may
    !> point to).
    module recursive subroutine any_store(t, e, keep_old)
        integer, value :: t, e
        logical, intent(in), optional :: keep_old
        integer :: hid, row, w, pc
        type(val_t) :: old
        logical :: keep
        keep = .false.
        if (present(keep_old)) keep = keep_old
        hid = any_value(e, row, w)
        if (.not. keep) then
            old = gen_expr(t)
            call locate(t)
            call finalize_any(old%slot)
            pc = emit(OP_ANY_FREE, 0, old%slot, 0, 0, 0, at_line, at_col)
        end if
        call raw_store(t, name_node_of(hid))
    end subroutine any_store

    !> Whether CLASS(*) entity t (a variable, or a component leaf named
    !> prefix%path) is a POINTER.
    module logical function any_pointer(t) result(yes)
        integer, value :: t
        integer :: id, i, pid, dt, m
        character(:), allocatable :: nm
        yes = .false.
        if (nodes(t)%kind /= N_NAME .and. nodes(t)%kind /= N_CALL) return
        nm = nodes(t)%name
        id = lookup(nm)
        if (id > 0) then
            if (syms(id)%is_pointer) then
                yes = .true.
                return
            end if
        end if
        ! (The longest prefix that is an object of derived type.)
        do i = len(nm), 2, -1
            if (nm(i:i) /= '%') cycle
            pid = lookup(nm(1:i - 1))
            if (pid == 0) cycle
            if (syms(pid)%ty /= TY_DT) cycle
            dt = syms(pid)%dt
            if (dt <= 0) cycle
            do m = 1, dtypes(dt)%nleaf
                if (dtypes(dt)%leaves(m)%path == nm(i + 1:)) then
                    yes = dtypes(dt)%leaves(m)%pointer
                    return
                end if
            end do
        end do
    end function any_pointer

    !> t = v, storing the value v itself in CLASS(*) t.
    module recursive subroutine raw_store(t, v)
        integer, value :: t, v
        logical :: keep
        keep = raw_any
        raw_any = .true.
        call emit_assignment(t, v)
        raw_any = keep
    end subroutine raw_store

    !> The dynamic-type array of the hierarchy of dt, visible in the current scope.
    module function tid_name(dt) result(nm)
        integer, value :: dt
        character(:), allocatable :: nm
        integer :: hid, aid, sc
        hid = dtypes(dtypes(dt)%root)%tid_arr
        nm = syms(hid)%name
        if (lookup(nm) /= 0) return
        aid = add_symbol(nm, TY_I8, 0, .false.)
        sc = syms(aid)%scope
        syms(aid) = syms(hid)
        syms(aid)%scope = sc
        syms(aid)%access = 0
    end function tid_name

    !> Whether type t is type base or an extension of it.
    module logical function extends_type(t, base) result(yes)
        integer, value :: t, base
        integer :: u
        yes = .false.
        u = t
        do while (u /= 0)
            if (u == base) then
                yes = .true.
                return
            end if
            u = dtypes(u)%parent
        end do
    end function extends_type

    !> A new object of type dt: its handle goes to the variable of symbol hsym.
    module recursive subroutine new_object(hsym, dt)
        integer, value :: hsym, dt
        integer :: pc, c, root, t, z, u, lid, ix
        character(:), allocatable :: hn
        hn = heap_name(dt)
        root = dtypes(dt)%root
        pc = emit(OP_HALLOC, syms(hsym)%slot, root, dtypes(dt)%heap_count, 0, 0, at_line, at_col)
        do c = 1, dtypes(root)%ncols
            pc = emit(OP_HEAP_GROW, 0, dtypes(root)%cols(c), dtypes(dt)%heap_count, 0, 0, at_line, at_col)
        end do
        t = new_node(N_CALL, at_line, at_col)
        nodes(t)%name = tid_name(dt)
        z = new_node(N_NAME, at_line, at_col)
        nodes(z)%name = syms(hsym)%name
        call add_kid(t, z)
        z = new_node(N_INT, at_line, at_col)
        nodes(z)%name = int_str(int(dt, kind=i8))
        nodes(z)%ival = dt
        call emit_assignment(t, z)
        ! Deferred-length CHARACTER components start unallocated (undefined),
        ! also in a row that held a freed object.
        u = 0
        do c = 1, dtypes(dt)%nleaf
            if (.not. dtypes(dt)%leaves(c)%deferred .or. dtypes(dt)%leaves(c)%rank /= 0) cycle
            lid = lookup(hn//'%'//dtypes(dt)%leaves(c)%path)
            if (lid == 0) cycle
            if (u == 0) then
                u = new_slot(BANK_CHAR, '', .false., sval='')
                pc = emit(OP_UNDEF, 0, u, BANK_CHAR, 0, 0, at_line, at_col)
            end if
            z = new_node(N_CALL, at_line, at_col)
            nodes(z)%name = syms(lid)%name
            call add_kid(z, name_node_of(hsym))
            ix = gen_index(z, lid)
            pc = emit(OP_ASTOREX, 0, syms(lid)%arr, ix, u, 0, at_line, at_col)
        end do
    end subroutine new_object

    !> A copy of the object with handle node src (of hierarchy dt), whatever its
    !> dynamic type: the handle of the new object is in symbol hsym.
    module recursive subroutine clone_object(hsym, src, dt)
        integer, value :: hsym, src, dt
        integer :: pc, c, root
        type(val_t) :: sv
        root = dtypes(dt)%root
        sv = gen_expr(src)
        call locate(src)
        pc = emit(OP_HALLOC, syms(hsym)%slot, root, dtypes(dt)%heap_count, 0, 0, at_line, at_col)
        do c = 1, dtypes(root)%ncols
            pc = emit(OP_HEAP_GROW, 0, dtypes(root)%cols(c), dtypes(dt)%heap_count, 0, 0, at_line, at_col)
        end do
        pc = emit(OP_HROW_COPY, 0, root, syms(hsym)%slot, sv%slot, 0, at_line, at_col)
    end subroutine clone_object

    !> An ALLOCATABLE component (handle t) takes a copy of the object of handle
    !> v, or none when v is 0; its old object is freed. v is evaluated once
    !> (a function reference is called once). With unset, v must not be 0:
    !> the program stops with that message (the right side of an intrinsic
    !> assignment must be allocated, F2018 10.2.1.3).
    module recursive subroutine copy_owned(t, v, dt, unset)
        integer, value :: t, v, dt
        character(*), intent(in), optional :: unset
        integer :: hid, pc, j, sid, jok
        type(val_t) :: sv, old, z, c
        hid = hidden_handle()
        z = constant_int(0_i8, TY_I8)
        pc = emit(OP_MOVI, syms(hid)%slot, z%slot, 0, 0, 0, at_line, at_col)
        sv = gen_expr(v)
        call locate(v)
        sid = hidden_handle()
        pc = emit(OP_MOVI, syms(sid)%slot, sv%slot, 0, 0, 0, at_line, at_col)
        if (present(unset)) then
            c = temp(TY_L)
            pc = emit(OP_INE, c%slot, sv%slot, z%slot, 0, 0, at_line, at_col)
            jok = emit(OP_JMPT, 0, c%slot, 0, 0, 0, at_line, at_col)
            pc = emit(OP_FAIL_MSG, 0, new_slot(BANK_CHAR, '', .true., sval=unset), 0, 0, 0, at_line, at_col)
            call patch_target(jok, prog%nc + 1)
        end if
        c = temp(TY_L)
        pc = emit(OP_INE, c%slot, sv%slot, z%slot, 0, 0, at_line, at_col)
        j = emit(OP_JMPF, 0, c%slot, 0, 0, 0, at_line, at_col)
        call clone_object(hid, name_node_of(sid), dt)
        call patch_target(j, prog%nc + 1)
        old = gen_expr(t)
        call locate(t)
        pc = emit(OP_HFREE, 0, dtypes(dt)%root, old%slot, 0, 0, at_line, at_col)
        call emit_assignment(t, name_node_of(hid))
    end subroutine copy_owned

    !> A hidden INTEGER(8) variable, for a handle.
    module integer function hidden_handle() result(hid)
        nhidden = nhidden + 1
        hid = add_symbol('$k'//int_str(int(nhidden, kind=i8)), TY_I8, new_slot(BANK_INT, '', .false.), .false.)
    end function hidden_handle

    module function name_node_of(hid) result(e)
        integer, value :: hid
        integer :: e
        e = new_node(N_NAME, at_line, at_col)
        nodes(e)%name = syms(hid)%name
    end function name_node_of

    !> The heap of dt, visible in the current scope under its hidden name.
    module function heap_name(dt) result(nm)
        integer, value :: dt
        character(:), allocatable :: nm
        if (dtypes(dt)%heap == 0) call error('pointers to '//dt_name(dt)//' are not supported yet, since it has '// &
                                             'ALLOCATABLE or POINTER components')
        nm = '$heap#'//int_str(int(dt, kind=i8))
        if (lookup(nm) == 0) call alias_heap(dt)
    end function heap_name

    !> The heap of dt and its leaves, under their own names, in the current scope.
    module subroutine alias_heap(dt)
        integer, value :: dt
        integer :: hid, m, lid, aid, sc
        hid = dtypes(dt)%heap
        call copy_sym(hid)
        do m = 1, dtypes(dt)%nleaf
            lid = find_in_scope(syms(hid)%scope, syms(hid)%name//'%'//dtypes(dt)%leaves(m)%path)
            if (lid > 0) call copy_sym(lid)
        end do
    contains
        subroutine copy_sym(id)
            integer, value :: id
            aid = add_symbol(syms(id)%name, syms(id)%ty, 0, .false.)
            sc = syms(aid)%scope
            syms(aid) = syms(id)
            syms(aid)%scope = sc
            syms(aid)%access = 0
        end subroutine copy_sym
    end subroutine alias_heap

    !> The object designated by pointer handle node h: the heap element.
    module integer function heap_element(dt, h, poly) result(e)
        integer, value :: dt, h
        logical, intent(in), optional :: poly
        e = new_node(N_CALL, nodes(h)%line, nodes(h)%col)
        nodes(e)%name = heap_name(dt)
        nodes(e)%ival = -2
        ! -3 marks a polymorphic object, whose type-bound calls are dispatched.
        if (present(poly)) then
            if (poly) nodes(e)%ival = -3
        end if
        call add_kid(e, h)
    end function heap_element

    !> If n designates a pointer to a derived type (the pointer, a handle leaf
    !> or a dereferenced pointer), the node of its handle; else 0. dt is its type.
    module recursive integer function dt_handle(n, dt, poly) result(h)
        integer, value :: n
        integer, intent(out) :: dt
        logical, intent(out), optional :: poly
        integer :: id, i, k
        h = 0
        dt = 0
        if (present(poly)) poly = .false.
        if (nodes(n)%kind == N_CALL .and. (nodes(n)%ival == -2 .or. nodes(n)%ival == -3)) then
            h = kid(n, 1)
            id = lookup(nodes(n)%name)
            dt = syms(id)%dt
            if (present(poly)) poly = nodes(n)%ival == -3
            return
        end if
        if (nodes(n)%kind /= N_NAME .and. nodes(n)%kind /= N_CALL) return
        id = lookup(nodes(n)%name)
        if (id == 0) return
        if (nodes(n)%kind == N_CALL .and. syms(id)%proc > 0) then
            ! A reference to a function whose result is a pointer to a
            ! derived type: its value is the handle.
            if (procs(syms(id)%proc)%rptr_dt == 0) return
            dt = procs(syms(id)%proc)%rptr_dt
            if (present(poly)) poly = procs(syms(id)%proc)%rcls
            h = n
            return
        end if
        if (syms(id)%ptr_dt == 0) return
        if (syms(id)%rank > 0 .and. .not. (syms(id)%ptr_scalar .and. syms(id)%target_dummy)) then
            ! An array of handles (a CLASS array): only an element is a handle.
            if (nodes(n)%kind /= N_CALL) return
            if (nkids(n) /= syms(id)%rank) return
            do i = 1, nkids(n)
                k = kid(n, i)
                if (nodes(k)%kind == N_RANGE .or. nodes(k)%kind == N_KWARG) return
                if (rank_of(k) > 0) return
            end do
        end if
        dt = syms(id)%ptr_dt
        if (present(poly)) poly = syms(id)%is_class
        if (syms(id)%ty == TY_DT) then
            h = new_node(N_NAME, nodes(n)%line, nodes(n)%col)
            nodes(h)%name = syms(id)%name//'$h'
        else if (syms(id)%ptr_scalar .and. syms(id)%target_dummy) then
            ! (A component of a TARGET structure dummy: the actual's handle.)
            h = deref(n)
        else
            h = n
        end if
    end function dt_handle

    !> A pointer to a derived type used as a structure becomes its object.
    module recursive integer function dt_deref(n) result(r)
        integer, value :: n
        integer :: h, dt
        logical :: poly
        integer :: hid
        r = n
        if (nodes(n)%kind == N_CALL .and. (nodes(n)%ival == -2 .or. nodes(n)%ival == -3)) return
        ! (A pointer's handle itself, p$h, as a subscript of its object's leaves.)
        if (nodes(n)%kind == N_NAME .and. len(nodes(n)%name) > 2) then
            if (nodes(n)%name(len(nodes(n)%name) - 1:) == '$h') return
        end if
        h = dt_handle(n, dt, poly)
        if (h == 0) return
        if (nodes(h)%kind == N_NAME) then
            hid = lookup(nodes(h)%name)
            if (hid > 0) then
                if (syms(hid)%alias_of > 0) then
                    ! A pointer into an array of the type: x(handle).
                    r = new_node(N_CALL, nodes(n)%line, nodes(n)%col)
                    nodes(r)%name = syms(syms(hid)%alias_of)%name
                    nodes(r)%ival = -2
                    call add_kid(r, h)
                    return
                end if
            end if
        end if
        r = heap_element(dt, h, poly)
    end function dt_deref

    !> x = rhs for an ALLOCATABLE CLASS(*) array x (its element or section is
    !> assigned in SELECT TYPE): x takes the type, bounds and values of rhs,
    !> an array of intrinsic type or another CLASS(*) array (whose objects of
    !> a derived type are copied), or a whole array variable of derived type.
    recursive subroutine assign_any_array(t, rhs)
        integer, value :: t, rhs
        integer :: id, rid, pc, dt, al, kw, iv, top, jexit, vid, arr
        type(val_t) :: av, code, base, c, sh, h, m, x
        id = any_array_sym(t)
        call locate(t)
        if (.not. syms(id)%is_alloc) call error('only an ALLOCATABLE CLASS(*) array can be assigned as a whole; '// &
                                                'use SELECT TYPE')
        call check_not_intent_in(id)
        if (rank_of(rhs) /= syms(id)%rank) call error('cannot assign a value of rank '// &
                                                      int_str(int(rank_of(rhs), kind=i8))//' to "'//syms(id)%name// &
                                                      '", which has rank '//int_str(int(syms(id)%rank, kind=i8)))
        if (is_struct(rhs, dt)) then
            ! As DEALLOCATE (if allocated) and ALLOCATE (x, SOURCE=rhs).
            if (nodes(rhs)%kind /= N_NAME) call error('a CLASS(*) array can be given only a whole array variable of '// &
                                                      dt_name(dt)//' (for now)')
            pc = emit(OP_AFREE, 0, syms(id)%arr, 0, 0, 0, at_line, at_col)
            al = new_node(N_ALLOCATE, nodes(t)%line, nodes(t)%col)
            call add_kid(al, t)
            kw = new_node(N_KWARG, nodes(rhs)%line, nodes(rhs)%col)
            nodes(kw)%name = 'source'
            nodes(kw)%a = rhs
            call add_kid(al, kw)
            call gen_allocate(al)
            return
        end if
        rid = any_array_sym(rhs)
        if (rid > 0) then
            if (nodes(rhs)%kind /= N_NAME) call error('a part of a CLASS(*) array cannot be assigned here yet')
            if (rid == id) return
            av = val_t(syms(rid)%arr, TY_I8)
        else
            av = gen_array(rhs, TY_NONE)
            if (av%ty == TY_DT .or. av%ty == TY_NONE) call error('this value cannot be assigned to a CLASS(*) array')
        end if
        call locate(t)
        pc = emit(OP_CALL_INTRINSIC, 0, syms(id)%arr, av%slot, S_ARR_ASSIGN_ANY, 0, at_line, at_col)
        if (rid == 0) return
        ! Handles to objects of a derived type: each object copied.
        code = any_array_type(id)
        base = constant_int(int(ANY_ARR_DT, kind=i8), TY_I8)
        c = temp(TY_L)
        pc = emit(OP_IGT, c%slot, code%slot, base%slot, 0, 0, at_line, at_col)
        jexit = emit(OP_JMPF, 0, c%slot, 0, 0, 0, at_line, at_col)
        x = temp(TY_I8)
        pc = emit(OP_ISUB, x%slot, code%slot, base%slot, 0, 8, at_line, at_col)
        sh = constant_int(ANY_SHIFT, TY_I8)
        arr = new_array('', syms(id)%rank)
        call set_array_type(arr, TY_I8)
        prog%arrays(arr)%keep_bounds = .true.
        vid = add_symbol('$av'//int_str(int(arr, kind=i8)), TY_I8, 0, .false.)
        syms(vid)%rank = syms(id)%rank
        syms(vid)%arr = arr
        pc = emit(OP_BIND, arr, syms(id)%arr, 0, 0, 0, at_line, at_col)
        al = jexit
        call loop_begin(syms(vid)%name, iv, top, jexit)
        h = gen_expr(element_of(syms(vid)%name, iv))
        call locate(t)
        m = temp(TY_I8)
        pc = emit(OP_IMUL, m%slot, x%slot, sh%slot, 0, 8, at_line, at_col)
        pc = emit(OP_IADD, m%slot, m%slot, h%slot, 0, 8, at_line, at_col)
        pc = emit(OP_ANY_CLONE, m%slot, m%slot, 0, 0, 0, at_line, at_col)
        pc = emit(OP_IMOD, m%slot, m%slot, sh%slot, 0, 8, at_line, at_col)
        call store_slot(element_of(syms(vid)%name, iv), m)
        call loop_end(iv, top, jexit)
        call patch_target(al, prog%nc + 1)
    contains
        subroutine store_slot(e, v)
            integer, value :: e
            type(val_t), intent(in) :: v
            integer :: hv
            hv = hidden_handle()
            pc = emit(OP_MOVI, syms(hv)%slot, v%slot, 0, 0, 0, at_line, at_col)
            call emit_assignment(e, name_node_of(hv))
        end subroutine store_slot
    end subroutine assign_any_array

    !> a(sec)(i:j) = rhs: the substring of each element of the section set
    !> from the scalar rhs or the matching element of the array rhs (all of
    !> rhs is evaluated first, then the section is read, changed and stored).
    recursive subroutine store_section_substring(t, rhs)
        integer, value :: t, rhs
        integer :: base, id, pc, lo, hi, rr, tmp
        type(val_t) :: r, e, rv, sec
        type(loop_t) :: lp
        type(subs_t) :: ss
        base = nodes(t)%a
        call locate(t)
        if (nodes(base)%kind /= N_CALL) call error('substrings of this array section are not supported yet')
        id = lookup(nodes(base)%name)
        if (id == 0) call error('"'//nodes(base)%name//'" is not declared')
        if (syms(id)%ty /= TY_STR .or. syms(id)%proc > 0 .or. syms(id)%rank == 0) &
            call error('"'//nodes(base)%name//'" is not a CHARACTER array')
        if (syms(id)%is_param) call error('cannot assign to PARAMETER "'//object_of(syms(id)%name)//'"')
        call check_not_intent_in(id)
        rr = rank_of(rhs)
        if (rr > 0) then
            if (rr /= rank_of(base)) call error('cannot assign an array of rank '//int_str(int(rr, kind=i8))// &
                                                ' to a section of rank '//int_str(int(rank_of(base), kind=i8)))
            r = gen_array(rhs, TY_NONE)
        else
            r = gen_expr(rhs)
        end if
        call locate(t)
        if (r%ty /= TY_STR) call error('cannot assign a '//type_name(r%ty)//' value to a CHARACTER variable')
        sec = gen_array(base, TY_NONE)
        call locate(t)
        tmp = new_temp_array(rank_of(base), TY_STR)
        pc = emit(OP_ACOPY, tmp, sec%slot, 0, 0, 0, at_line, at_col)
        nloops = nloops + 1
        call loop_open(tmp, nloops, lp)
        e = temp(TY_STR)
        pc = emit(OP_ALOADX, e%slot, tmp, cur_idx, 0, 0, at_line, at_col)
        if (rr > 0) then
            rv = temp(TY_STR)
            pc = emit(OP_ALOADX, rv%slot, r%slot, cur_idx, 0, 0, at_line, at_col)
        else
            rv = r
        end if
        call substring_range_node(nodes(t)%b, lo, hi)
        call locate(t)
        pc = emit(OP_CSETSUB, e%slot, rv%slot, lo, hi, 0, at_line, at_col)
        pc = emit(OP_ASTORE, 0, tmp, cur_idx, e%slot, 0, at_line, at_col)
        call loop_close(lp)
        ss = eval_subscripts(base, id)
        call emit_section(syms(id)%arr, ss)
        pc = emit(OP_SEC_SET, 0, tmp, 0, 0, 0, at_line, at_col)
    end subroutine store_section_substring

end submodule sf_compiler_blocks_and_types
