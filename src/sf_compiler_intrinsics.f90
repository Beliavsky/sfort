! SPDX-License-Identifier: MIT
!> Part of the compiler (see sf_compiler.f90): intrinsics.
submodule (sf_compiler) sf_compiler_intrinsics
    use, intrinsic :: iso_fortran_env, only: host_compiler_version => compiler_version
    use sf_build_info, only: sfort_version_text
    implicit none

contains

    !> The options sfort was given (its arguments starting with "-", before
    !> those of the program, after "--").
    function sfort_options() result(opts)
        character(:), allocatable :: opts, arg
        integer :: i, n
        opts = ''
        do i = 1, command_argument_count()
            call get_command_argument(i, length=n)
            allocate (character(n) :: arg)
            call get_command_argument(i, arg)
            if (arg == '--') exit
            if (n > 0) then
                if (arg(1:1) == '-') then
                    if (len(opts) > 0) opts = opts//' '
                    opts = opts//arg
                end if
            end if
            deallocate (arg)
        end do
    end function sfort_options

    ! ------------------------------------------------------------ arrays: intrinsics
    !> Array intrinsics whose result is a scalar.
    module recursive function gen_array_intrinsic_scalar(n) result(v)
        integer, value :: n
        type(val_t) :: v
        integer :: actual(6), pc, id, first, h, hdt
        type(val_t) :: bi, one, x, y
        character(:), allocatable :: name
        name = nodes(n)%name
        call array_args(n, actual)
        call locate(n)
        select case (name)
        case ('size', 'lbound', 'ubound')
            if (actual(3) /= 0) then
                ! KIND=: the value of the reference without it, of that kind.
                h = int(const_int(actual(3)))
                call locate(n)
                if (h /= 1 .and. h /= 2 .and. h /= 4 .and. h /= 8) call error(kind_message('INTEGER', h))
                first = new_node(N_CALL, nodes(n)%line, nodes(n)%col)
                nodes(first)%name = name
                call add_kid(first, actual(1))
                if (actual(2) /= 0) call add_kid(first, actual(2))
                v = convert(gen_expr(first), int_type(h))
                return
            end if
            if (rank_of(actual(1)) == 0) call error('the ARRAY argument of '//upper(name)//' must be an array')
            v = array_inquiry(name, struct_value(actual(1)), actual(2))
        case ('allocated')
            if (nodes(actual(1))%kind == N_CALL) then
                id = lookup(nodes(actual(1))%name)
                if (id > 0) then
                    if (syms(id)%proc > 0) call error_at(actual(1), 'the argument of ALLOCATED must be a variable, '// &
                                                         'not a function reference')
                end if
            end if
            h = dt_handle(actual(1), hdt)
            if (is_any_node(actual(1))) h = actual(1)
            if (h /= 0) then
                ! A CLASS allocatable: its handle is not 0.
                x = gen_expr(h)
                call locate(n)
                y = constant_int(0_i8, x%ty)
                v = temp(TY_L)
                pc = emit(OP_INE, v%slot, x%slot, y%slot, 0, 0, at_line, at_col)
                return
            end if
            if (nodes(actual(1))%kind == N_CALL .and. rank_of(actual(1)) == 0) then
                ! A deferred-length CHARACTER component of an element of an
                ! array of structures (or of an object in a heap): its
                ! element, which is defined when allocated.
                id = lookup(nodes(actual(1))%name)
                if (id > 0) then
                    if (syms(id)%own_lengths .and. syms(id)%rank == nkids(actual(1))) then
                        x = temp(TY_STR)
                        first = gen_index(actual(1), id)
                        call locate(n)
                        pc = emit(OP_ALOADX, x%slot, syms(id)%arr, first, 0, 0, at_line, at_col)
                        v = temp(TY_L)
                        pc = emit(OP_CDEFINED, v%slot, x%slot, 0, 0, 0, at_line, at_col)
                        return
                    end if
                end if
            end if
            if (nodes(actual(1))%kind /= N_NAME) call error('the argument of ALLOCATED must be the name of an array')
            id = lookup(nodes(actual(1))%name)
            if (id == 0) call error('"'//nodes(actual(1))%name//'" is not declared')
            if (syms(id)%rank == 0 .and. syms(id)%cdeferred) then
                v = temp(TY_L)
                pc = emit(OP_CDEFINED, v%slot, syms(id)%slot, 0, 0, 0, at_line, at_col)
                return
            end if
            if (.not. syms(id)%is_alloc) call error('"'//nodes(actual(1))%name//'" is not an ALLOCATABLE array')
            if (syms(id)%ty == TY_DT) id = proxy_leaf(id)
            v = temp(TY_L)
            pc = emit(OP_ALLOCATED, v%slot, syms(id)%arr, 0, 0, 0, at_line, at_col)
        case ('transfer')
            ! (A scalar MOLD and no SIZE: the one element.)
            x = transfer_array(n, actual, .true.)
            call locate(n)
            one = constant_int(0_i8, TY_I8)
            v = temp(x%ty)
            pc = emit(OP_ALOAD, v%slot, x%slot, one%slot, 0, 0, at_line, at_col)
        case ('sum', 'product', 'maxval', 'minval', 'iany', 'iall', 'iparity')
            if (actual(2) /= 0) call check_dim_one(actual(2))
            v = gen_reduction(name, actual(1), actual(3))
        case ('parity')
            if (actual(2) /= 0) call check_dim_one(actual(2))
            v = gen_reduction(name, actual(1), 0)
        case ('count', 'any', 'all')
            if (actual(2) /= 0) call check_dim_one(actual(2))
            v = gen_reduction(name, actual(1), 0)
            if (actual(3) /= 0) v = convert(v, kind_arg_type(actual(3)))
        case ('norm2')
            if (actual(2) /= 0) call check_dim_one(actual(2))
            if (rank_of(actual(1)) == 0) call error('the X argument of NORM2 must be an array')
            x = gen_array(actual(1), TY_NONE)
            call locate(n)
            if (.not. is_real(x%ty)) call error('the argument of NORM2 must be REAL, not '//type_name(x%ty))
            v = temp(x%ty)
            pc = emit(OP_CALL_INTRINSIC, v%slot, x%slot, 0, S_NORM2, kind_of(x%ty), at_line, at_col)
        case ('maxloc', 'minloc', 'findloc')
            if (name == 'findloc') then
                call check_dim_one(actual(3))
                call gen_location(name, actual(1), actual(4), bi, first, actual(2), actual(6))
            else
                call check_dim_one(actual(2))
                call gen_location(name, actual(1), actual(3), bi, first, back_node=actual(5))
            end if
            call locate(n)
            v = temp(TY_I4)
            one = constant_int(1_i8, TY_I4)
            pc = emit(OP_IADD, v%slot, bi%slot, one%slot, 0, 4, at_line, at_col)
            if (actual(merge(5, 4, name == 'findloc')) /= 0) &
                v = convert(v, kind_arg_type(actual(merge(5, 4, name == 'findloc'))))
        case default
            v = gen_dot_product(actual(1), actual(2))
        end select
    contains
        subroutine check_dim_one(dnode)
            integer, value :: dnode
            integer(i8) :: dv
            dv = const_int(dnode)
            call locate(n)
            if (dv /= 1) call error('DIM='//int_str(dv)//' is out of range for an array of rank 1')
        end subroutine check_dim_one
    end function gen_array_intrinsic_scalar

    !> SIZE, LBOUND or UBOUND, with an optional DIM. For an explicit-shape
    !> array the answer is a constant when DIM is absent or constant.
    !> For an inquiry about section arg of a named array (SIZE, the bounds,
    !> SHAPE, LEN): a temporary array of the section's shape (and element
    !> length), its elements not copied, so that undefined elements are not
    !> read; 0 when arg is not such a section.
    module recursive integer function section_shape(arg) result(t)
        integer, value :: arg
        integer :: id, pc
        type(subs_t) :: ss
        t = 0
        if (nodes(arg)%kind /= N_CALL) return
        id = lookup(nodes(arg)%name)
        if (id == 0) return
        if (syms(id)%rank == 0 .or. syms(id)%proc /= 0 .or. syms(id)%is_type .or. syms(id)%ty == TY_DT) return
        if (rank_of(arg) == 0) return
        ss = eval_subscripts(arg, id)
        call locate(arg)
        t = new_temp_array(rank_of(arg), syms(id)%ty)
        if (syms(id)%ty == TY_STR) prog%arrays(t)%clen = prog%arrays(syms(id)%arr)%clen
        call emit_section(syms(id)%arr, ss)
        pc = emit(OP_SEC_SHAPE, t, whole_component(), 0, 0, 0, at_line, at_col)
    contains
        !> A whole array component of an element (a(2)%k): every range is one
        !> leaf_node made for the component's own dimensions, which come
        !> first. Its array, then, whose bounds the result takes.
        integer function whole_component() result(src)
            integer :: j, nr
            src = 0
            nr = 0
            do j = 1, nkids(arg)
                if (nodes(kid(arg, j))%kind == N_RANGE) then
                    if (nodes(kid(arg, j))%op /= 1 .or. j /= nr + 1) return
                    nr = nr + 1
                end if
            end do
            if (nr > 0) src = syms(id)%arr
        end function whole_component
    end function section_shape

    !> An array constructor of structures n, or a function's array result of
    !> derived type, as an argument of an inquiry (SIZE, SHAPE, the bounds):
    !> assigned to a hidden array of structures,
    !> whose name is returned (other nodes as they are).
    module recursive integer function struct_value(n) result(r)
        integer, value :: n
        integer :: dt
        character(:), allocatable :: hn
        integer :: id
        r = n
        if (nodes(n)%kind == N_CALL) then
            ! (A function's array result of derived type too, and PACK of
            ! structures.)
            id = lookup(nodes(n)%name)
            if (id == 0 .and. nodes(n)%name == 'pack') then
                if (.not. is_struct(n, dt)) return
                hn = hidden_struct(dt, 1)
                r = new_node(N_NAME, nodes(n)%line, nodes(n)%col)
                nodes(r)%name = hn
                call emit_assignment(r, n)
                r = new_node(N_NAME, nodes(n)%line, nodes(n)%col)
                nodes(r)%name = hn
                return
            end if
            if (id == 0) return
            if (syms(id)%proc == 0) return
            if (rank_of(n) == 0) return
        else if (nodes(n)%kind /= N_ARRAY_CONS) then
            return
        end if
        if (.not. is_struct(n, dt)) return
        hn = hidden_struct(dt, 1)
        r = new_node(N_NAME, nodes(n)%line, nodes(n)%col)
        nodes(r)%name = hn
        call emit_assignment(r, n)
        r = new_node(N_NAME, nodes(n)%line, nodes(n)%col)
        nodes(r)%name = hn
    end function struct_value

    !> SIZE, LBOUND or UBOUND (name) of array arg, with DIM= node dnode (or 0):
    !> a constant when the bounds are known at compile time, else OP_SIZE,
    !> OP_LBOUND or OP_UBOUND.
    module recursive function array_inquiry(name, arg, dnode) result(v)
        character(*), intent(in) :: name
        integer, value :: arg, dnode
        type(val_t) :: v, dv, av
        integer :: id, a, pc, ds, dm, r
        integer(i8) :: value, lo, ext
        logical :: static
        if (nodes(arg)%kind == N_NAME) then
            id = named(arg)
            if (syms(id)%ty == TY_DT) id = proxy_leaf(id)
            a = syms(id)%arr
            static = prog%arrays(a)%is_static
        else
            a = section_shape(arg)
            if (a == 0) then
                av = gen_array(arg, TY_NONE)
                a = av%slot
            end if
            static = .false.
        end if
        call locate(arg)
        r = prog%arrays(a)%rank
        if (static .and. (dnode == 0 .or. const_mode)) then
            if (dnode == 0) then
                value = product(prog%arrays(a)%ext(1:r))
            else
                value = const_int(dnode)
                call locate(arg)
                if (value < 1 .or. value > r) &
                    call error('DIM='//int_str(value)//' is out of range for an array of rank '//int_str(int(r, kind=i8)))
                dm = int(value)
                lo = prog%arrays(a)%lo(dm)
                ext = prog%arrays(a)%ext(dm)
                select case (name)
                case ('size'); value = ext
                case ('lbound'); value = merge(1_i8, lo, ext == 0)
                case default; value = merge(0_i8, lo + ext - 1, ext == 0)
                end select
            end if
            if (value > 2147483647_i8 .or. value < -2147483648_i8) &
                call error('the result of '//upper(name)//' does not fit in INTEGER(4)')
            v = constant_int(value, TY_I4)
            return
        end if
        ds = 0
        if (dnode /= 0) then
            dv = gen_expr(dnode)
            if (.not. is_int(dv%ty)) call error_at(dnode, 'DIM must be INTEGER')
            ds = dv%slot
        end if
        call locate(arg)
        v = temp(TY_I4)
        select case (name)
        case ('size'); pc = emit(OP_SIZE, v%slot, a, ds, 0, 0, at_line, at_col)
        case ('lbound'); pc = emit(OP_LBOUND, v%slot, a, ds, 0, 0, at_line, at_col)
        case default; pc = emit(OP_UBOUND, v%slot, a, ds, 0, 0, at_line, at_col)
        end select
    end function array_inquiry

    !> SUM, PRODUCT, MAXVAL, MINVAL (optionally with MASK), COUNT, ANY or ALL
    !> of a whole array expression, as an element loop with an accumulator.
    module recursive function gen_reduction(name, src, mask) result(acc)
        character(*), intent(in) :: name
        integer, value :: src, mask
        type(val_t) :: acc
        integer :: lid, base, init, jskip, j, pc, first, saved_loop, saved_idx
        type(loop_t) :: lp
        type(val_t) :: e, m, c, z, one
        call locate(src)
        if (rank_of(src) == 0) call error('the argument of '//upper(name)//' must be an array')
        saved_loop = cur_loop
        saved_idx = cur_idx
        cur_loop = 0
        nloops = nloops + 1
        lid = nloops
        base = nleaves
        call prepare(src, lid)
        if (mask /= 0) then
            if (rank_of(mask) > 0 .and. rank_of(mask) /= rank_of(src)) &
                call error_at(mask, 'the MASK argument of '//upper(name)//' must conform to its ARRAY argument')
            call prepare(mask, lid)
        end if
        call locate(src)
        call emit_conforms(base)
        first = leaves(base + 1)
        init = emit(OP_NOP, 0, 0, 0, 0, 0, at_line, at_col)
        call loop_open(first, lid, lp)
        jskip = 0
        if (mask /= 0) then
            m = gen_expr(mask)
            if (.not. is_logical(m%ty)) call error_at(mask, 'the MASK argument of '//upper(name)//' must be LOGICAL')
            jskip = emit(OP_JMPF, 0, m%slot, 0, 0, 0, at_line, at_col)
        end if
        e = gen_expr(src)
        call locate(src)
        select case (name)
        case ('sum', 'product')
            if (.not. is_numeric(e%ty)) &
                call error('the argument of '//upper(name)//' must be numeric, not '//type_name(e%ty))
            acc = temp(e%ty)
            pc = emit(arith_code(merge(OP_ADD, OP_MUL, name == 'sum'), e%ty), acc%slot, acc%slot, e%slot, 0, &
                      kind_of(e%ty), at_line, at_col)
            if (is_int(e%ty)) then
                z = constant_int(merge(0_i8, 1_i8, name == 'sum'), e%ty)
            else
                z = constant_real(merge(0.0_dp, 1.0_dp, name == 'sum'), e%ty)
            end if
        case ('maxval', 'minval')
            if (.not. is_numeric(e%ty) .or. is_complex(e%ty)) &
                call error('the argument of '//upper(name)//' must be INTEGER or REAL, not '//type_name(e%ty))
            acc = temp(e%ty)
            c = temp(TY_L)
            pc = emit(compare_op(merge(OP_GT, OP_LT, name == 'maxval'), is_int(e%ty)), c%slot, e%slot, acc%slot, 0, &
                      merge(16, 0, e%ty == TY_R16), &
                      at_line, at_col)
            j = emit(OP_JMPF, 0, c%slot, 0, 0, 0, at_line, at_col)
            pc = emit(mov_op(e%ty), acc%slot, e%slot, 0, 0, 0, at_line, at_col)
            call patch_target(j, prog%nc + 1)
            z = extreme(e%ty, name == 'maxval')
        case ('iany', 'iall', 'iparity')
            if (.not. is_int(e%ty)) &
                call error('the argument of '//upper(name)//' must be INTEGER, not '//type_name(e%ty))
            acc = temp(e%ty)
            select case (name)
            case ('iany'); j = BI_IOR
            case ('iall'); j = BI_IAND
            case default; j = BI_IEOR
            end select
            pc = emit(OP_IBIT, acc%slot, acc%slot, e%slot, j, kind_of(e%ty), at_line, at_col)
            z = constant_int(merge(-1_i8, 0_i8, name == 'iall'), e%ty)
        case ('parity')
            if (.not. is_logical(e%ty)) call error('the argument of PARITY must be LOGICAL, not '//type_name(e%ty))
            acc = temp(e%ty)
            pc = emit(OP_LNEQV, acc%slot, acc%slot, e%slot, 0, 0, at_line, at_col)
            z = logical_const(.false.)
        case ('count')
            if (.not. is_logical(e%ty)) call error('the argument of COUNT must be LOGICAL, not '//type_name(e%ty))
            acc = temp(TY_I4)
            one = constant_int(1_i8, TY_I4)
            j = emit(OP_JMPF, 0, e%slot, 0, 0, 0, at_line, at_col)
            pc = emit(OP_IADD, acc%slot, acc%slot, one%slot, 0, 4, at_line, at_col)
            call patch_target(j, prog%nc + 1)
            z = constant_int(0_i8, TY_I4)
        case default
            if (.not. is_logical(e%ty)) call error('the argument of '//upper(name)//' must be LOGICAL, not '//type_name(e%ty))
            ! (Of the kind of the argument.)
            acc = temp(e%ty)
            j = emit(merge(OP_JMPF, OP_JMPT, name == 'any'), 0, e%slot, 0, 0, 0, at_line, at_col)
            z = logical_const(name == 'any')
            pc = emit(OP_MOVL, acc%slot, z%slot, 0, 0, 0, at_line, at_col)
            call patch_target(j, prog%nc + 1)
            z = logical_const(name /= 'any')
        end select
        if (jskip /= 0) call patch_target(jskip, prog%nc + 1)
        call loop_close(lp)
        call set_instr(init, mov_op(acc%ty), acc%slot, z%slot, 0, 0, 0)
        nleaves = base
        cur_loop = saved_loop
        cur_idx = saved_idx
    end function gen_reduction

    !> Starting value of MAXVAL (lowest) or MINVAL (highest), which is also the
    !> result for an empty array, as in gfortran.
    module function extreme(ty, lowest) result(v)
        integer, value :: ty
        logical, intent(in) :: lowest
        type(val_t) :: v
        select case (ty)
        case (TY_I4); v = constant_int(merge(-2147483648_i8, 2147483647_i8, lowest), ty)
        case (TY_I8); v = constant_int(merge(-huge(1_i8) - 1_i8, huge(1_i8), lowest), ty)
        case (TY_R4); v = constant_real(merge(-1.0_dp, 1.0_dp, lowest)*real(huge(1.0_sp), kind=dp), ty)
        case default; v = constant_real(merge(-1.0_dp, 1.0_dp, lowest)*huge(1.0_dp), ty)
        end select
    end function extreme

    !> Scan for MAXLOC or MINLOC: bi receives the 0-based linear index of the
    !> first extreme element, or -1; first is the array giving the shape.
    !> MAXLOC (which = 1), MINLOC (2) or FINDLOC (3) with DIM= of an array of
    !> rank 2 or more: OP_LOC_DIM, an array of rank one less.
    module recursive function loc_along_dim(which, src, dim, mask, value, back) result(av)
        integer, value :: which, src, dim, mask, value, back
        type(val_t) :: av
        type(val_t) :: x, dv, mv, vv, bv
        integer :: t, pc, marr, mscal, bk
        character(len=7) :: nm
        nm = merge('MAXLOC ', 'MINLOC ', which == 1)
        if (which == 3) nm = 'FINDLOC'
        x = gen_array(src, TY_NONE)
        call locate(src)
        if (which /= 3 .and. (is_logical(x%ty) .or. is_complex(x%ty))) &
            call error('the ARRAY argument of '//trim(nm)//' must be INTEGER, REAL or CHARACTER')
        dv = gen_expr(dim)
        call locate(dim)
        if (.not. is_int(dv%ty) .or. rank_of(dim) > 0) call error('DIM must be an INTEGER scalar')
        marr = 0
        mscal = 0
        if (mask /= 0) then
            if (rank_of(mask) > 0) then
                mv = gen_array(mask, TY_NONE)
                marr = mv%slot
            else
                mv = gen_expr(mask)
                mscal = mv%slot
            end if
            call locate(mask)
            if (.not. is_logical(mv%ty)) call error('the MASK argument of '//trim(nm)//' must be LOGICAL')
        end if
        vv%slot = 0
        if (which == 3) then
            if (rank_of(value) > 0) call error_at(value, 'the VALUE argument of FINDLOC must be a scalar')
            vv = gen_expr(value)
            call locate(value)
            if ((is_logical(vv%ty)) .neqv. (is_logical(x%ty)) .or. (vv%ty == TY_STR) .neqv. (x%ty == TY_STR)) &
                call error('the VALUE argument of FINDLOC must be of a type comparable with its ARRAY')
            if (.not. is_logical(x%ty) .and. x%ty /= TY_STR) vv = convert(vv, common_type(x%ty, vv%ty))
            if (.not. is_logical(x%ty) .and. x%ty /= TY_STR .and. vv%ty /= x%ty) x = convert_array(x, vv%ty)
        end if
        bk = 0
        if (back /= 0) then
            bv = val_t(const_value(back, TY_L, 'BACK'), TY_L)
            if (prog%linit(bv%slot)) bk = 1
        end if
        call locate(src)
        t = new_temp_array(rank_of(src) - 1, TY_I4)
        pc = emit(OP_LOC_OPTS, 0, marr, vv%slot, bk, mscal, at_line, at_col)
        pc = emit(OP_LOC_DIM, t, x%slot, dv%slot, which, 0, at_line, at_col)
        av = val_t(t, TY_I4)
    end function loc_along_dim

    !> MAXLOC, MINLOC or FINDLOC (name) of array src without DIM, as an element
    !> loop: bi gets the linear index found (-1 when none); mask is a MASK
    !> array or 0, value FINDLOC's VALUE, back_node the BACK argument.
    module recursive subroutine gen_location(name, src, mask, bi, first, value, back_node)
        character(*), intent(in) :: name
        integer, value :: src, mask
        type(val_t), intent(out) :: bi
        integer, intent(out) :: first
        integer, intent(in), optional :: value, back_node
        integer :: lid, base, jskip, jt, js, pc, saved_loop, saved_idx, op, ct
        logical :: back
        type(loop_t) :: lp
        type(val_t) :: e, m, c, found, best, f, minus1, vv, x, y
        call locate(src)
        if (rank_of(src) == 0) call error('the ARRAY argument of '//upper(name)//' must be an array')
        saved_loop = cur_loop
        saved_idx = cur_idx
        cur_loop = 0
        nloops = nloops + 1
        lid = nloops
        base = nleaves
        call prepare(src, lid)
        if (mask /= 0) then
            if (rank_of(mask) > 0 .and. rank_of(mask) /= rank_of(src)) &
                call error_at(mask, 'the MASK argument of '//upper(name)//' must conform to its ARRAY argument')
            call prepare(mask, lid)
        end if
        call locate(src)
        call emit_conforms(base)
        first = leaves(base + 1)
        ! BACK=.true.: the last position rather than the first (a constant).
        back = .false.
        if (present(back_node)) then
            if (back_node /= 0) then
                vv = val_t(const_value(back_node, TY_L, 'BACK'), TY_L)
                back = prog%linit(vv%slot)
                call locate(src)
            end if
        end if
        if (name == 'findloc') then
            if (rank_of(value) > 0) call error_at(value, 'the VALUE argument of FINDLOC must be a scalar')
            vv = gen_expr(value)
            call locate(src)
        end if
        found = temp(TY_L)
        f = logical_const(.false.)
        pc = emit(OP_MOVL, found%slot, f%slot, 0, 0, 0, at_line, at_col)
        bi = temp(TY_I8)
        minus1 = constant_int(-1_i8, TY_I8)
        pc = emit(OP_MOVI, bi%slot, minus1%slot, 0, 0, 0, at_line, at_col)
        call loop_open(first, lid, lp)
        jskip = 0
        if (mask /= 0) then
            m = gen_expr(mask)
            if (.not. is_logical(m%ty)) call error_at(mask, 'the MASK argument of '//upper(name)//' must be LOGICAL')
            jskip = emit(OP_JMPF, 0, m%slot, 0, 0, 0, at_line, at_col)
        end if
        e = gen_expr(src)
        call locate(src)
        if (name == 'findloc') then
            ! A match takes the position: the first one, or with BACK the last.
            c = temp(TY_L)
            if (e%ty == TY_STR .and. vv%ty == TY_STR) then
                pc = emit(OP_CCMP, c%slot, e%slot, vv%slot, 1, 0, at_line, at_col)
            else if (is_logical(e%ty) .and. is_logical(vv%ty)) then
                pc = emit(OP_LEQV, c%slot, e%slot, vv%slot, 0, 0, at_line, at_col)
            else if (is_numeric(e%ty) .and. is_numeric(vv%ty)) then
                ct = common_type(e%ty, vv%ty)
                x = convert(e, ct)
                y = convert(vv, ct)
                pc = emit(compare_op(OP_EQ, is_int(ct)), c%slot, x%slot, y%slot, 0, merge(16, 0, ct == TY_R16), at_line, &
                          at_col)
            else
                call error('the VALUE argument of FINDLOC must have the type of its ARRAY argument')
            end if
            js = emit(OP_JMPF, 0, c%slot, 0, 0, 0, at_line, at_col)
            jt = 0
            if (.not. back) jt = emit(OP_JMPT, 0, found%slot, 0, 0, 0, at_line, at_col)
            pc = emit(OP_MOVI, bi%slot, cur_idx, 0, 0, 0, at_line, at_col)
            f = logical_const(.true.)
            pc = emit(OP_MOVL, found%slot, f%slot, 0, 0, 0, at_line, at_col)
            call patch_target(js, prog%nc + 1)
            if (jt /= 0) call patch_target(jt, prog%nc + 1)
            if (jskip /= 0) call patch_target(jskip, prog%nc + 1)
            call loop_close(lp)
            nleaves = base
            cur_loop = saved_loop
            cur_idx = saved_idx
            return
        end if
        if (.not. is_numeric(e%ty)) &
            call error('the argument of '//upper(name)//' must be numeric, not '//type_name(e%ty))
        best = temp(e%ty)
        jt = emit(OP_JMPF, 0, found%slot, 0, 0, 0, at_line, at_col)
        c = temp(TY_L)
        if (name == 'maxloc') then
            op = merge(OP_GE, OP_GT, back)
        else
            op = merge(OP_LE, OP_LT, back)
        end if
        pc = emit(compare_op(op, is_int(e%ty)), c%slot, e%slot, best%slot, 0, merge(16, 0, e%ty == TY_R16), at_line, &
                  at_col)
        js = emit(OP_JMPF, 0, c%slot, 0, 0, 0, at_line, at_col)
        call patch_target(jt, prog%nc + 1)
        pc = emit(mov_op(e%ty), best%slot, e%slot, 0, 0, 0, at_line, at_col)
        pc = emit(OP_MOVI, bi%slot, cur_idx, 0, 0, 0, at_line, at_col)
        f = logical_const(.true.)
        pc = emit(OP_MOVL, found%slot, f%slot, 0, 0, 0, at_line, at_col)
        call patch_target(js, prog%nc + 1)
        if (jskip /= 0) call patch_target(jskip, prog%nc + 1)
        call loop_close(lp)
        nleaves = base
        cur_loop = saved_loop
        cur_idx = saved_idx
    end subroutine gen_location

    !> DOT_PRODUCT(a, b) of rank-1 arrays, as an element loop accumulating the
    !> products (with CONJG of a for COMPLEX, .AND. and .OR. for LOGICAL).
    module recursive function gen_dot_product(a, b) result(acc)
        integer, value :: a, b
        type(val_t) :: acc
        integer :: lid, base, init, j1, j2, pc, saved_loop, saved_idx
        type(loop_t) :: lp
        type(val_t) :: x, y, p, z
        call locate(a)
        if (rank_of(a) /= 1 .or. rank_of(b) /= 1) call error('the arguments of DOT_PRODUCT must be rank-1 arrays')
        saved_loop = cur_loop
        saved_idx = cur_idx
        cur_loop = 0
        nloops = nloops + 1
        lid = nloops
        base = nleaves
        call prepare(a, lid)
        call prepare(b, lid)
        call locate(a)
        call emit_conforms(base)
        init = emit(OP_NOP, 0, 0, 0, 0, 0, at_line, at_col)
        call loop_open(leaves(base + 1), lid, lp)
        x = gen_expr(a)
        y = gen_expr(b)
        call locate(a)
        if (is_logical(x%ty) .and. is_logical(y%ty)) then
            acc = temp(TY_L)
            j1 = emit(OP_JMPF, 0, x%slot, 0, 0, 0, at_line, at_col)
            j2 = emit(OP_JMPF, 0, y%slot, 0, 0, 0, at_line, at_col)
            z = logical_const(.true.)
            pc = emit(OP_MOVL, acc%slot, z%slot, 0, 0, 0, at_line, at_col)
            call patch_target(j1, prog%nc + 1)
            call patch_target(j2, prog%nc + 1)
            z = logical_const(.false.)
        else
            if (.not. is_numeric(x%ty) .or. .not. is_numeric(y%ty)) &
                call error('the arguments of DOT_PRODUCT must both be numeric or both LOGICAL')
            if (is_complex(x%ty)) then
                p = temp(x%ty)
                pc = emit(OP_ZCONJG, p%slot, x%slot, 0, 0, kind_of(x%ty), at_line, at_col)
                x = p
            end if
            p = arith_vals(OP_MUL, x, y)
            acc = temp(p%ty)
            pc = emit(arith_code(OP_ADD, p%ty), acc%slot, acc%slot, p%slot, 0, kind_of(p%ty), at_line, at_col)
            if (is_int(p%ty)) then
                z = constant_int(0_i8, p%ty)
            else
                z = constant_real(0.0_dp, p%ty)
            end if
        end if
        call loop_close(lp)
        call set_instr(init, mov_op(acc%ty), acc%slot, z%slot, 0, 0, 0)
        nleaves = base
        cur_loop = saved_loop
        cur_idx = saved_idx
    end function gen_dot_product

    module function identity(ty, v) result(c)
        integer, value :: ty, v
        type(val_t) :: c
        if (is_int(ty)) then
            c = constant_int(int(v, kind=i8), ty)
        else
            c = constant_real(real(v, kind=dp), ty)
        end if
    end function identity

    !> MERGE(a, fill, mask) for array a (already evaluated) and constant fill.
    module recursive function masked_values(a, mask, fill) result(r)
        type(val_t), intent(in) :: a, fill
        integer, value :: mask
        type(val_t) :: r
        integer :: e, na, nf, ida, idf
        nhidden = nhidden + 1
        ida = add_symbol('$a'//int_str(int(nhidden, kind=i8)), a%ty, 0, .false.)
        syms(ida)%rank = prog%arrays(a%slot)%rank
        syms(ida)%arr = a%slot
        idf = add_symbol('$f'//int_str(int(nhidden, kind=i8)), fill%ty, fill%slot, .true.)
        na = new_node(N_NAME, at_line, at_col)
        nodes(na)%name = syms(ida)%name
        nf = new_node(N_NAME, at_line, at_col)
        nodes(nf)%name = syms(idf)%name
        e = new_node(N_CALL, at_line, at_col)
        nodes(e)%name = 'merge'
        call add_kid(e, na)
        call add_kid(e, nf)
        call add_kid(e, mask)
        r = gen_array(e, TY_NONE)
    end function masked_values

    !> `PACK`: the elements of array where mask is true, then (with vector) the
    !> rest of vector.
    module recursive function gen_pack(n, src, mask, vector) result(av)
        integer, value :: n, src, mask, vector
        type(val_t) :: av
        integer :: lid, base, t, pc, j, saved_loop, saved_idx
        type(loop_t) :: lp
        type(val_t) :: m, e, vv
        call locate(n)
        if (rank_of(src) == 0) call error('the ARRAY argument of PACK must be an array')
        if (rank_of(mask) > 0 .and. rank_of(mask) /= rank_of(src)) &
            call error('the MASK argument of PACK must conform to its ARRAY argument')
        saved_loop = cur_loop
        saved_idx = cur_idx
        cur_loop = 0
        nloops = nloops + 1
        lid = nloops
        base = nleaves
        call prepare(src, lid)
        call prepare(mask, lid)
        call locate(n)
        call emit_conforms(base)
        t = new_temp_array(1, TY_NONE)
        pc = emit(OP_ACON_BEGIN, t, 0, 0, 0, 0, at_line, at_col)
        call loop_open(leaves(base + 1), lid, lp)
        m = gen_expr(mask)
        call locate(n)
        if (.not. is_logical(m%ty)) call error('the MASK argument of PACK must be LOGICAL')
        j = emit(OP_JMPF, 0, m%slot, 0, 0, 0, at_line, at_col)
        e = gen_expr(src)
        call locate(n)
        pc = emit(OP_ACON_PUSH, t, e%slot, 0, 0, 0, at_line, at_col)
        call patch_target(j, prog%nc + 1)
        call loop_close(lp)
        nleaves = base
        cur_loop = saved_loop
        cur_idx = saved_idx
        pc = emit(OP_ACON_END, t, 0, 0, 0, 0, at_line, at_col)
        call set_array_type(t, e%ty)
        if (vector /= 0) then
            if (rank_of(vector) /= 1) call error('the VECTOR argument of PACK must be a rank-1 array')
            vv = gen_array(vector, e%ty)
            call locate(n)
            pc = emit(OP_ACON_PAD, t, vv%slot, 0, 0, 0, at_line, at_col)
        end if
        av = val_t(t, e%ty)
    end function gen_pack

    !> `UNPACK`: an array of the shape of mask, taking the next element of
    !> vector where mask is true and the element of field elsewhere.
    module recursive function gen_unpack(n, vector, mask, field) result(av)
        integer, value :: n, vector, mask, field
        type(val_t) :: av
        integer :: lid, base, t, pc, jf, jend, saved_loop, saved_idx, kslot, kidx, i
        type(loop_t) :: lp
        type(val_t) :: vec, mk, mm, x, f, one
        call locate(n)
        if (rank_of(vector) /= 1) call error('the VECTOR argument of UNPACK must be a rank-1 array')
        if (rank_of(mask) == 0) call error('the MASK argument of UNPACK must be an array')
        vec = gen_array(vector, TY_NONE)
        mk = gen_array(mask, TY_NONE)
        call locate(n)
        if (.not. is_logical(mk%ty)) call error('the MASK argument of UNPACK must be LOGICAL')
        if (rank_of(field) > 0 .and. rank_of(field) /= rank_of(mask)) &
            call error('the FIELD argument of UNPACK must conform to its MASK argument')
        saved_loop = cur_loop
        saved_idx = cur_idx
        cur_loop = 0
        nloops = nloops + 1
        lid = nloops
        base = nleaves
        call prepare(field, lid)
        call locate(n)
        do i = base + 1, nleaves
            pc = emit(OP_CONFORM, 0, mk%slot, leaves(i), 0, 0, at_line, at_col)
        end do
        t = new_temp_array(rank_of(mask), vec%ty)
        pc = emit(OP_SHAPE_LIKE, t, mk%slot, 0, 0, 0, at_line, at_col)
        ! k counts the vector elements used, from 1.
        kslot = new_slot(BANK_INT, '', .false.)
        one = constant_int(1_i8, TY_I8)
        pc = emit(OP_MOVI, kslot, one%slot, 0, 0, 0, at_line, at_col)
        call loop_open(mk%slot, lid, lp)
        mm = temp(TY_L)
        pc = emit(OP_ALOAD, mm%slot, mk%slot, cur_idx, 0, 0, at_line, at_col)
        jf = emit(OP_JMPF, 0, mm%slot, 0, 0, 0, at_line, at_col)
        kidx = new_slot(BANK_INT, '', .false.)
        pc = emit(OP_SUBSCRIPT, kidx, vec%slot, kslot, 1, 0, at_line, at_col)
        x = temp(vec%ty)
        pc = emit(OP_ALOAD, x%slot, vec%slot, kidx, 0, 0, at_line, at_col)
        pc = emit(OP_ASTORE, 0, t, cur_idx, x%slot, 0, at_line, at_col)
        pc = emit(OP_IADD, kslot, kslot, one%slot, 0, 8, at_line, at_col)
        jend = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
        call patch_target(jf, prog%nc + 1)
        f = gen_expr(field)
        call locate(n)
        call check_assignable(f%ty, vec%ty, 'UNPACK')
        f = convert(f, vec%ty)
        pc = emit(OP_ASTORE, 0, t, cur_idx, f%slot, 0, at_line, at_col)
        call patch_target(jend, prog%nc + 1)
        call loop_close(lp)
        nleaves = base
        cur_loop = saved_loop
        cur_idx = saved_idx
        av = val_t(t, vec%ty)
    end function gen_unpack

    !> SPREAD of a scalar: a rank-1 array of ncopies copies.
    module recursive function spread_scalar(n, source, dimn, ncopies) result(av)
        integer, value :: n, source, dimn, ncopies
        type(val_t) :: av
        integer :: t, pc, test, body, next
        type(val_t) :: v, nc, one, trips, cnt
        v = gen_expr(source)
        nc = gen_expr(ncopies)
        call locate(n)
        if (.not. is_int(nc%ty)) call error('the NCOPIES argument of SPREAD must be INTEGER')
        if (const_int(dimn) /= 1) call error('DIM must be 1 for SPREAD of a scalar')
        call locate(n)
        nc = convert(nc, TY_I8)
        t = new_temp_array(1, v%ty)
        pc = emit(OP_ACON_BEGIN, t, 0, 0, 0, 0, at_line, at_col)
        one = constant_int(1_i8, TY_I8)
        trips = temp(TY_I8)
        cnt = temp(TY_I8)
        pc = emit(OP_DO_TRIP, trips%slot, one%slot, nc%slot, one%slot, 8, at_line, at_col)
        pc = emit(OP_MOVI, cnt%slot, one%slot, 0, 0, 0, at_line, at_col)
        test = emit(OP_DO_TEST, 0, trips%slot, 0, 0, 0, at_line, at_col)
        body = prog%nc + 1
        pc = emit(OP_ACON_PUSH, t, v%slot, 0, 0, 0, at_line, at_col)
        next = emit(OP_DO_NEXT, body, trips%slot, cnt%slot, one%slot, 8, at_line, at_col)
        call patch_target(test, prog%nc + 1)
        pc = emit(OP_ACON_END, t, 0, 0, 0, 0, at_line, at_col)
        av = val_t(t, v%ty)
    end function spread_scalar

    !> Array intrinsics whose result is an array.
    !> If n is a reference to the intrinsic TRANSPOSE of a rank-2 array
    !> variable, that variable's node; else 0.
    module integer function transpose_of(n) result(m)
        integer, value :: n
        m = 0
        if (nodes(n)%kind /= N_CALL) return
        if (nodes(n)%name /= 'transpose' .or. nkids(n) /= 1) return
        if (lookup('transpose') /= 0) return
        m = kid(n, 1)
        if (nodes(m)%kind == N_KWARG) then
            if (nodes(m)%name /= 'matrix') then
                m = 0
                return
            end if
            m = nodes(m)%a
        end if
        if (rank_of(m) /= 2) m = 0
        ! (Of a whole array variable only: gfortran computes TRANSPOSE of an
        ! expression into a temporary, which its library gets as it is.)
        if (m /= 0) then
            if (nodes(m)%kind /= N_NAME) m = 0
        end if
    end function transpose_of

    !> A reference n to an intrinsic function whose result is an array (or an
    !> array intrinsic in an array context): LBOUND/UBOUND/SHAPE, reductions with
    !> DIM=, the location functions, MATMUL, PACK, UNPACK, SPREAD, CSHIFT,
    !> EOSHIFT, TRANSPOSE, TRANSFER, RESHAPE and BESSEL_JN/YN(n1, n2, x). The
    !> result is a new temporary array.
    module recursive function gen_array_intrinsic_array(n) result(av)
        integer, value :: n
        type(val_t) :: av
        integer :: actual(6), pc, a, t, which, rt, first, ct, id, sarr, barr, tflags, xa, ya
        type(val_t) :: src, dv, bi, x, y, shp, padv, ordv
        character(:), allocatable :: name
        name = nodes(n)%name
        call array_args(n, actual)
        call locate(n)
        select case (name)
        case ('lbound', 'ubound', 'shape')
            if (name == 'shape' .and. rank_of(actual(1)) == 0) then
                ! SHAPE of a scalar: an empty array.
                rt = TY_I4
                if (actual(2) /= 0) rt = kind_arg_type(actual(2))
                t = new_temp_array(1, rt)
                call locate(n)
                pc = emit(OP_ACON_BEGIN, t, 0, 0, 0, 0, at_line, at_col)
                pc = emit(OP_ACON_END, t, 0, 0, 0, 0, at_line, at_col)
                av = val_t(t, rt)
                return
            end if
            if (rank_of(actual(1)) == 0) call error('the argument of '//upper(name)//' must be an array')
            actual(1) = struct_value(actual(1))
            if (nodes(actual(1))%kind == N_NAME) then
                id = named(actual(1))
                if (syms(id)%ty == TY_DT) id = proxy_leaf(id)
                a = syms(id)%arr
            else
                a = section_shape(actual(1))
                if (a == 0) then
                    src = gen_array(actual(1), TY_NONE)
                    a = src%slot
                end if
            end if
            select case (name)
            case ('lbound'); which = B_LBOUND
            case ('ubound'); which = B_UBOUND
            case default; which = B_SHAPE
            end select
            call locate(n)
            rt = TY_I4
            if (actual(merge(2, 3, name == 'shape')) /= 0) rt = kind_arg_type(actual(merge(2, 3, name == 'shape')))
            t = new_temp_array(1, rt)
            pc = emit(OP_BOUNDS_ARRAY, t, a, 0, which, 0, at_line, at_col)
            av = val_t(t, rt)
        case ('sum', 'product', 'maxval', 'minval', 'count', 'any', 'all', 'norm2', 'iany', 'iall', 'iparity', &
              'parity')
            src = gen_array(actual(1), TY_NONE)
            call locate(n)
            if (name == 'norm2' .and. .not. is_real(src%ty)) &
                call error('the argument of NORM2 must be REAL, not '//type_name(src%ty))
            if (name /= 'count' .and. name /= 'norm2' .and. name /= 'parity' .and. actual(3) /= 0) then
                ! Masked-out elements become the identity of the reduction.
                if (.not. is_numeric(src%ty)) &
                    call error('the argument of '//upper(name)//' must be numeric, not '//type_name(src%ty))
                select case (name)
                case ('sum', 'iany', 'iparity'); src = masked_values(src, actual(3), identity(src%ty, 0))
                case ('iall'); src = masked_values(src, actual(3), identity(src%ty, -1))
                case ('product'); src = masked_values(src, actual(3), identity(src%ty, 1))
                case ('maxval'); src = masked_values(src, actual(3), extreme(src%ty, .true.))
                case default; src = masked_values(src, actual(3), extreme(src%ty, .false.))
                end select
                call locate(n)
            end if
            select case (name)
            case ('sum', 'product', 'maxval', 'minval')
                if (.not. is_numeric(src%ty)) &
                    call error('the argument of '//upper(name)//' must be numeric, not '//type_name(src%ty))
                rt = src%ty
            case ('count')
                if (.not. is_logical(src%ty)) call error('the argument of COUNT must be LOGICAL')
                rt = TY_I4
                if (actual(3) /= 0) rt = kind_arg_type(actual(3))
            case ('iany', 'iall', 'iparity')
                if (.not. is_int(src%ty)) &
                    call error('the argument of '//upper(name)//' must be INTEGER, not '//type_name(src%ty))
                rt = src%ty
            case ('norm2')
                rt = src%ty
            case default
                if (.not. is_logical(src%ty)) call error('the argument of '//upper(name)//' must be LOGICAL')
                ! (ANY, ALL and PARITY: of the kind of their argument.)
                rt = src%ty
            end select
            select case (name)
            case ('sum'); which = R_SUM
            case ('product'); which = R_PRODUCT
            case ('maxval'); which = R_MAXVAL
            case ('minval'); which = R_MINVAL
            case ('count'); which = R_COUNT
            case ('norm2'); which = R_NORM2
            case ('any'); which = R_ANY
            case ('iany'); which = R_IANY
            case ('iall'); which = R_IALL
            case ('iparity'); which = R_IPARITY
            case ('parity'); which = R_PARITY
            case default; which = R_ALL
            end select
            dv = gen_expr(actual(2))
            call locate(n)
            if (.not. is_int(dv%ty)) call error('DIM must be INTEGER')
            t = new_temp_array(rank_of(actual(1)) - 1, rt)
            pc = emit(OP_REDUCE_DIM, t, src%slot, dv%slot, which, 0, at_line, at_col)
            av = val_t(t, rt)
        case ('maxloc', 'minloc', 'findloc')
            if (name == 'findloc' .and. actual(3) /= 0) then
                av = loc_along_dim(3, actual(1), actual(3), actual(4), actual(2), actual(6))
                if (actual(5) /= 0) av = convert_array(av, kind_arg_type(actual(5)))
                return
            end if
            if (name /= 'findloc' .and. actual(2) /= 0) then
                av = loc_along_dim(merge(1, 2, name == 'maxloc'), actual(1), actual(2), actual(3), 0, actual(5))
                if (actual(4) /= 0) av = convert_array(av, kind_arg_type(actual(4)))
                return
            end if
            if (name == 'findloc') then
                call gen_location(name, actual(1), actual(4), bi, first, actual(2), actual(6))
            else
                call gen_location(name, actual(1), actual(3), bi, first, back_node=actual(5))
            end if
            call locate(n)
            rt = TY_I4
            if (actual(merge(5, 4, name == 'findloc')) /= 0) rt = kind_arg_type(actual(merge(5, 4, name == 'findloc')))
            t = new_temp_array(1, rt)
            pc = emit(OP_LIN_TO_SUB, t, bi%slot, first, 0, 0, at_line, at_col)
            av = val_t(t, rt)
        case ('matmul')
            ! MATMUL(TRANSPOSE(a), b) and MATMUL(a, TRANSPOSE(b)) of REAL(4) or
            ! REAL(8): a and b as they are, with bits of c saying which the VM
            ! transposes. gfortran passes TRANSPOSE(a) to its library as a view
            ! of a, without a copy, and the library then sums in another order.
            xa = actual(1)
            ya = actual(2)
            tflags = 0
            ct = common_type(value_type(xa), value_type(ya))
            if (ct == TY_R4 .or. ct == TY_R8) then
                ! (Not one converted to the other's kind, which gfortran puts in
                ! a temporary.)
                if (transpose_of(xa) /= 0 .and. value_type(xa) == ct) then
                    xa = transpose_of(xa)
                    tflags = 1
                end if
                if (transpose_of(ya) /= 0 .and. value_type(ya) == ct) then
                    ya = transpose_of(ya)
                    tflags = tflags + 2
                end if
            end if
            x = gen_array(xa, TY_NONE)
            y = gen_array(ya, TY_NONE)
            call locate(n)
            if (is_logical(x%ty) .or. is_logical(y%ty)) call error('MATMUL of LOGICAL arrays is not supported yet')
            ct = common_type(x%ty, y%ty)
            if (x%ty /= ct) x = convert_array(x, ct)
            if (y%ty /= ct) y = convert_array(y, ct)
            t = new_temp_array(rank_of(n), ct)
            pc = emit(OP_MATMUL, t, x%slot, y%slot, tflags, 0, at_line, at_col)
            av = val_t(t, ct)
        case ('pack')
            av = gen_pack(n, actual(1), actual(2), actual(3))
        case ('unpack')
            av = gen_unpack(n, actual(1), actual(2), actual(3))
        case ('spread')
            if (rank_of(actual(1)) == 0) then
                av = spread_scalar(n, actual(1), actual(2), actual(3))
            else
                src = gen_array(actual(1), TY_NONE)
                dv = gen_expr(actual(2))
                y = gen_expr(actual(3))
                call locate(n)
                if (.not. is_int(dv%ty) .or. .not. is_int(y%ty)) call error('DIM and NCOPIES of SPREAD must be INTEGER')
                t = new_temp_array(rank_of(actual(1)) + 1, src%ty)
                pc = emit(OP_SPREAD, t, src%slot, dv%slot, y%slot, 0, at_line, at_col)
                av = val_t(t, src%ty)
            end if
        case ('cshift', 'eoshift')
            if (rank_of(actual(1)) == 0) call error('the ARRAY argument of '//upper(name)//' must be an array')
            src = gen_array(actual(1), TY_NONE)
            ! SHIFT (and BOUNDARY): a scalar, or an array of rank one less
            ! than ARRAY's, an element for each line along DIM.
            sarr = 0
            barr = 0
            if (rank_of(actual(2)) > 0) then
                if (rank_of(actual(2)) /= rank_of(actual(1)) - 1) &
                    call error_at(actual(2), 'the SHIFT argument of '//upper(name)//' must be a scalar or have '// &
                                  'rank '//int_str(int(rank_of(actual(1)) - 1, kind=i8)))
                y = gen_array(actual(2), TY_NONE)
                call locate(n)
                if (.not. is_int(y%ty)) call error('the SHIFT argument of '//upper(name)//' must be INTEGER')
                sarr = y%slot
                y = constant_int(0_i8, TY_I8)
            else
                y = gen_expr(actual(2))
            end if
            call locate(n)
            if (.not. is_int(y%ty)) call error('the SHIFT argument of '//upper(name)//' must be INTEGER')

            which = 0
            a = 0
            if (name == 'cshift') then
                if (actual(3) /= 0) then
                    dv = gen_expr(actual(3))
                    which = dv%slot
                end if
            else
                if (actual(4) /= 0) then
                    dv = gen_expr(actual(4))
                    which = dv%slot
                end if
                if (actual(3) /= 0 .and. rank_of(actual(3)) > 0) then
                    if (rank_of(actual(3)) /= rank_of(actual(1)) - 1) &
                        call error_at(actual(3), 'the BOUNDARY argument of EOSHIFT must be a scalar or have rank '// &
                                      int_str(int(rank_of(actual(1)) - 1, kind=i8)))
                    x = gen_array(actual(3), TY_NONE)
                    call locate(n)
                    if (x%ty /= src%ty) &
                        call error('the BOUNDARY argument of EOSHIFT must have the type and kind of its ARRAY argument')
                    barr = x%slot
                else if (actual(3) /= 0) then
                    x = gen_expr(actual(3))
                    call locate(n)
                    if ((x%ty == TY_STR) .neqv. (src%ty == TY_STR) .or. (is_logical(x%ty)) .neqv. (is_logical(src%ty))) &
                        call error('the BOUNDARY argument of EOSHIFT must have the type of its ARRAY argument')
                    x = convert(x, src%ty)
                    a = x%slot
                end if
            end if
            call locate(n)
            t = new_temp_array(rank_of(actual(1)), src%ty)
            if (sarr /= 0 .or. barr /= 0) pc = emit(OP_SHIFT_OPTS, 0, sarr, barr, 0, 0, at_line, at_col)
            pc = emit(merge(OP_CSHIFT, OP_EOSHIFT, name == 'cshift'), t, src%slot, y%slot, which, a, at_line, at_col)
            av = val_t(t, src%ty)
        case ('transpose')
            if (rank_of(actual(1)) /= 2) call error('the argument of TRANSPOSE must be a rank-2 array')
            src = gen_array(actual(1), TY_NONE)
            call locate(n)
            t = new_temp_array(2, src%ty)
            pc = emit(OP_TRANSPOSE, t, src%slot, 0, 0, 0, at_line, at_col)
            av = val_t(t, src%ty)
        case ('transfer')
            av = transfer_array(n, actual, .false.)
        case ('$bessel_jn3', '$bessel_yn3')
            ! BESSEL_JN(N1, N2, X): the orders N1 to N2, as gfortran computes
            ! them (by recurrence, so not each as BESSEL_JN(N, X)).
            do which = 1, 3
                if (rank_of(actual(which)) > 0) call error_at(actual(which), 'the arguments of the three-'// &
                                                              'argument '//upper(name(2:len(name) - 1))//' must be scalars')
            end do
            x = gen_expr(actual(1))
            y = gen_expr(actual(2))
            dv = gen_expr(actual(3))
            call locate(n)
            if (.not. is_int(x%ty) .or. .not. is_int(y%ty)) &
                call error('N1 and N2 of '//upper(name(2:len(name) - 1))//' must be INTEGER')
            if (.not. is_real(dv%ty) .or. is_complex(dv%ty)) call error('X of '//upper(name(2:len(name) - 1))//' must be REAL')
            t = new_temp_array(1, dv%ty)
            which = 10*kind_of(dv%ty) + merge(0, 1, name == '$bessel_jn3')
            if (const_arg(actual(1)) .and. const_arg(actual(2)) .and. const_arg(actual(3))) which = which + 1000
            pc = emit(OP_BESSEL3, t, x%slot, y%slot, dv%slot, which, at_line, at_col)
            av = val_t(t, dv%ty)
        case ('reshape')
            if (rank_of(actual(1)) == 0) call error('the SOURCE argument of RESHAPE must be an array')
            if (rank_of(actual(2)) /= 1) call error('the SHAPE argument of RESHAPE must be a rank-1 array')
            src = gen_array(actual(1), TY_NONE)
            shp = gen_array(actual(2), TY_NONE)
            call locate(n)
            if (.not. is_int(shp%ty)) call error('the SHAPE argument of RESHAPE must be INTEGER')
            ! PAD (an array of SOURCE's type) and ORDER (a permutation).
            padv%slot = 0
            ordv%slot = 0
            if (actual(3) /= 0) then
                if (rank_of(actual(3)) == 0) call error_at(actual(3), 'the PAD argument of RESHAPE must be an array')
                padv = gen_array(actual(3), TY_NONE)
                call locate(actual(3))
                if (padv%ty /= src%ty) call error('the PAD argument of RESHAPE must have the type and kind of SOURCE')
            end if
            if (actual(4) /= 0) then
                if (rank_of(actual(4)) /= 1) call error_at(actual(4), 'the ORDER argument of RESHAPE must be a '// &
                                                           'rank-1 array')
                ordv = gen_array(actual(4), TY_NONE)
                call locate(actual(4))
                if (.not. is_int(ordv%ty)) call error('the ORDER argument of RESHAPE must be INTEGER')
            end if
            call locate(n)
            t = new_temp_array(rank_of(n), src%ty)
            pc = emit(OP_RESHAPE, t, src%slot, shp%slot, padv%slot, ordv%slot, at_line, at_col)
            av = val_t(t, src%ty)
        case default
            call error('internal error: '//upper(name)//' has a scalar result')
        end select
    contains
        !> A constant expression: a literal, a named constant, or a sign
        !> and one of those.
        recursive logical function const_arg(x) result(yes)
            integer, value :: x
            integer :: cid
            yes = .false.
            select case (nodes(x)%kind)
            case (N_INT, N_REAL)
                yes = .true.
            case (N_NAME)
                cid = lookup(nodes(x)%name)
                if (cid > 0) yes = syms(cid)%is_param .and. syms(cid)%rank == 0
            case (N_UNARY)
                if (nodes(x)%op /= OP_DEFINED) yes = const_arg(nodes(x)%a)
            end select
        end function const_arg
    end function gen_array_intrinsic_array

    !> TRANSFER(SOURCE, MOLD [, SIZE]): the bytes of SOURCE (a scalar is
    !> passed as an array of rank 0) as a rank-1 array of MOLD's type: SIZE
    !> elements, one (one = .true.: a scalar MOLD without SIZE), or as many as
    !> the bytes fill. Only MOLD's type is used (its length for CHARACTER).
    module recursive function transfer_array(n, actual, one) result(av)
        integer, intent(in) :: n, actual(:)
        logical, intent(in) :: one
        type(val_t) :: av
        type(val_t) :: src, sz, ln
        integer :: mty, t, pc, sdt, lenode, szslot, lnslot
        logical :: any_source
        if (is_struct(actual(1), sdt) .or. is_struct(actual(2), sdt)) &
            call error_at(n, 'TRANSFER of derived types is not supported yet')
        mty = value_type(actual(2))
        any_source = is_any_node(actual(1)) .and. rank_of(actual(1)) == 0
        if (any_source) then
            src = gen_expr(actual(1))
        else
            src = assumed_rank_actual(actual(1))
        end if
        szslot = 0
        if (actual(3) /= 0) then
            if (rank_of(actual(3)) > 0) call error_at(actual(3), 'the SIZE argument of TRANSFER must be a scalar')
            sz = gen_expr(actual(3))
            if (.not. is_int(sz%ty)) call error_at(actual(3), 'the SIZE argument of TRANSFER must be INTEGER')
            szslot = sz%slot
        end if
        lnslot = 0
        if (mty == TY_STR) then
            ! The length of MOLD (of its elements).
            lenode = new_node(N_CALL, nodes(n)%line, nodes(n)%col)
            nodes(lenode)%name = 'len'
            call add_kid(lenode, actual(2))
            ln = gen_expr(lenode)
            lnslot = ln%slot
        end if
        call locate(n)
        t = new_temp_array(1, mty)
        if (mty == TY_STR) prog%arrays(t)%clen = -1
        if (any_source) then
            call transfer_any()
        else
            pc = emit(OP_TRANSFER, t, src%slot, szslot, merge(1, 0, one .and. actual(3) == 0), lnslot, at_line, at_col)
        end if
        av = val_t(t, mty)
    contains
        !> A CLASS(*) scalar SOURCE: the bits of the value it holds, by its
        !> dynamic type, an intrinsic one (a derived type is a run-time error).
        subroutine transfer_any()
            integer :: row, ty, jf, nend, q
            integer :: ends(TY_LAST_INTRINSIC)
            type(val_t) :: sh, dyn, w, c, sv
            sh = constant_int(ANY_SHIFT, TY_I8)
            dyn = temp(TY_I8)
            pc = emit(OP_IDIV, dyn%slot, src%slot, sh%slot, 0, 8, at_line, at_col)
            row = hidden_handle()
            pc = emit(OP_IMOD, syms(row)%slot, src%slot, sh%slot, 0, 8, at_line, at_col)
            nend = 0
            do ty = 1, TY_LAST_INTRINSIC
                if (ty == TY_DT .or. wrapper(ty) == 0) cycle
                call locate(n)
                w = constant_int(int(wrapper(ty), kind=i8), TY_I8)
                c = temp(TY_L)
                pc = emit(OP_IEQ, c%slot, dyn%slot, w%slot, 0, 8, at_line, at_col)
                jf = emit(OP_JMPF, 0, c%slot, 0, 0, 0, at_line, at_col)
                sv = assumed_rank_actual(wrapper_value(wrapper(ty), name_node_of(row)))
                call locate(n)
                pc = emit(OP_TRANSFER, t, sv%slot, szslot, merge(1, 0, one .and. actual(3) == 0), lnslot, &
                          at_line, at_col)
                nend = nend + 1
                ends(nend) = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
                call patch_target(jf, prog%nc + 1)
            end do
            pc = emit(OP_FAIL_MSG, 0, new_slot(BANK_CHAR, '', .true., sval='TRANSFER of a CLASS(*) value of '// &
                      'a derived type is not supported yet'), 0, 0, 0, at_line, at_col)
            do q = 1, nend
                call patch_target(ends(q), prog%nc + 1)
            end do
        end subroutine transfer_any
    end function transfer_array

    ! ------------------------------------------------------------ intrinsic functions
    !> A reference n to an intrinsic function with a scalar result (gen_expr
    !> sends user functions and array intrinsics elsewhere): checks the
    !> arguments and emits the operation (for some, folded at compile time
    !> when the arguments are constants). CHARACTER, IEEE and a few other
    !> intrinsics have procedures of their own, called from here; the rest
    !> are cases of one select on the name.
    module recursive function gen_call(n) result(v)
        integer, value :: n
        type(val_t) :: v
        character(:), allocatable :: name
        integer :: nargs, i, a, kind_node, pc, op, f, k, t, id, sel, spec_arg, spec_result, boz_k
        integer :: args(16), kwargs(16), nkw
        type(val_t) :: x, y, z, ln, tp

        name = nodes(n)%name
        if (is_ieee_call(name)) then
            v = gen_ieee(n)
            return
        end if
        if (any(name == ['$c_loc       ', '$c_associated', '$c_funloc    '])) then
            v = gen_c_pointer_fn(n)
            return
        end if
        if (name == 'loc') then
            ! (gfortran's LOC, unless the program has a procedure or array
            ! of that name; a type declaration of it is of the intrinsic.)
            id = lookup(name)
            if (id == 0) then
                v = gen_c_pointer_fn(n)
                return
            else if (syms(id)%proc == 0 .and. syms(id)%rank == 0 .and. syms(id)%gen == 0) then
                v = gen_c_pointer_fn(n)
                return
            end if
        end if
        id = lookup(name)
        if (id > 0) then
            ! (A generic that extends an intrinsic falls back to the intrinsic.)
            if (syms(id)%gen == 0) call error('"'//name//'" is a scalar variable, not an array or a function')
        end if
        if (is_char_intrinsic(name)) then
            v = gen_char_intrinsic(n)
            return
        end if
        if (name == 'merge') then
            v = gen_merge(n)
            return
        end if
        if ((name == 'and' .or. name == 'or' .or. name == 'xor') .and. id == 0 .and. nkids(n) == 2) then
            ! (gfortran's extensions: IAND, IOR and IEOR of INTEGER arguments,
            ! .AND., .OR. and .NEQV. of LOGICAL ones.)
            a = kid(n, 1)
            if (nodes(a)%kind == N_KWARG) a = nodes(a)%a
            call gnu_bitwise(n, is_logical(value_type(a)))
            v = gen_expr(n)
            return
        end if
        if (name == 'associated') then
            v = gen_associated(n)
            return
        end if
        if (name == 'null') call error('null() can only be the target of => or a pointer initializer')
        if (name == 'is_iostat_end' .or. name == 'is_iostat_eor') then
            if (nkids(n) /= 1) call error(upper(name)//' requires 1 argument')
            a = kid(n, 1)
            if (nodes(a)%kind == N_KWARG) a = nodes(a)%a
            if (rank_of(a) > 0) call error_at(a, 'array arguments of '//upper(name)//' are not supported yet')
            x = gen_expr(a)
            if (.not. is_int(x%ty)) call error_at(a, 'the argument of '//upper(name)//' must be INTEGER')
            y = constant_int(merge(-1_i8, -2_i8, name == 'is_iostat_end'), TY_I8)
            v = temp(TY_L)
            pc = emit(OP_IEQ, v%slot, x%slot, y%slot, 0, 0, at_line, at_col)
            return
        end if
        if (name == 'storage_size') then
            v = gen_storage_size(n)
            return
        end if
        if (name == 'same_type_as' .or. name == 'extends_type_of') then
            v = gen_type_inquiry(n)
            return
        end if
        if (name == '$compiler_version' .or. name == '$compiler_options') then
            ! ISO_FORTRAN_ENV: sfort's version (and the compiler that built
            ! sfort), or the options sfort was given.
            if (nkids(n) /= 0) call error(name(2:)//' takes no arguments')
            if (name == '$compiler_version') then
                v = val_t(new_slot(BANK_CHAR, '', .true., sval=sfort_version_text('built with '// &
                                   host_compiler_version())), TY_STR)
            else
                v = val_t(new_slot(BANK_CHAR, '', .true., sval=sfort_options()), TY_STR)
            end if
            return
        end if
        if (name == '$c_sizeof') then
            ! C_SIZEOF(x): storage_size(x, 8)/8, times size(x, kind=8) for an
            ! array; INTEGER(C_SIZE_T).
            block
                integer :: x, q, r, d
                if (nkids(n) /= 1) call error('C_SIZEOF requires 1 argument, X')
                x = kid(n, 1)
                if (nodes(x)%kind == N_KWARG) then
                    if (nodes(x)%name /= 'x') call error_at(x, 'C_SIZEOF has no argument '//upper(nodes(x)%name)//'=')
                    x = nodes(x)%a
                end if
                q = call_node('storage_size', x)
                r = new_node(N_BINARY, nodes(n)%line, nodes(n)%col)
                nodes(r)%op = OP_DIV
                nodes(r)%a = q
                q = eight()
                nodes(r)%b = q
                if (rank_of(x) > 0) then
                    d = new_node(N_BINARY, nodes(n)%line, nodes(n)%col)
                    nodes(d)%op = OP_MUL
                    nodes(d)%a = r
                    ! (int(size(x), 8))
                    q = new_node(N_CALL, nodes(n)%line, nodes(n)%col)
                    nodes(q)%name = 'size'
                    call add_kid(q, x)
                    r = new_node(N_CALL, nodes(n)%line, nodes(n)%col)
                    nodes(r)%name = 'int'
                    call add_kid(r, q)
                    q = eight()
                    call add_kid(r, q)
                    nodes(d)%b = r
                    r = d
                end if
                v = gen_expr(r)
            end block
            return
        end if
        if (name == 'is_contiguous') then
            v = gen_is_contiguous(n)
            return
        end if
        if (name == 'rank') then
            ! RANK (F2018): of an assumed-rank array, that of its actual
            ! argument, at run time; otherwise a constant.
            if (nkids(n) /= 1) call error('RANK requires 1 argument')
            a = kid(n, 1)
            if (nodes(a)%kind == N_KWARG) then
                if (nodes(a)%name /= 'a') call error_at(a, 'RANK has no argument '//upper(nodes(a)%name)//'=')
                a = nodes(a)%a
            end if
            if (is_assumed_rank_name(a)) then
                v = temp(TY_I4)
                pc = emit(OP_RANK, v%slot, syms(lookup(nodes(a)%name))%arr, 0, 0, 0, at_line, at_col)
            else
                v = constant_int(int(rank_of(a), kind=i8), TY_I4)
            end if
            return
        end if
        if (name == 'next' .or. name == 'previous') then
            v = gen_enum_step(n)
            return
        end if
        if (name == 'present') then
            if (nkids(n) /= 1) call error('PRESENT requires 1 argument')
            a = kid(n, 1)
            if (nodes(a)%kind == N_KWARG) a = nodes(a)%a
            ! (A dummy that is a handle, x$h, already made its heap object.)
            if (nodes(a)%kind == N_CALL .and. (nodes(a)%ival == -2 .or. nodes(a)%ival == -3)) then
                i = kid(a, 1)
                if (nodes(i)%kind == N_NAME .and. len(nodes(i)%name) > 2) then
                    if (nodes(i)%name(len(nodes(i)%name) - 1:) == '$h') then
                        a = new_node(N_NAME, nodes(a)%line, nodes(a)%col)
                        nodes(a)%name = nodes(i)%name(:len(nodes(i)%name) - 2)
                    end if
                end if
            end if
            if (nodes(a)%kind == N_CALL .and. nodes(a)%ival == -1) then
                ! (An ALLOCATABLE scalar, whose use became its element.)
                i = a
                a = new_node(N_NAME, nodes(i)%line, nodes(i)%col)
                nodes(a)%name = nodes(i)%name
            end if
            if (nodes(a)%kind /= N_NAME) call error_at(a, 'the argument of PRESENT must be an OPTIONAL dummy argument')
            id = lookup(nodes(a)%name)
            if (id == 0) call error_at(a, 'the argument of PRESENT must be an OPTIONAL dummy argument')
            if (syms(id)%pres == 0) call error_at(a, '"'//nodes(a)%name//'" is not an OPTIONAL dummy argument')
            v = val_t(syms(id)%pres, TY_L)
            return
        end if

        ! Separate positional arguments from the KIND= keyword.
        nargs = 0
        kind_node = 0
        kwargs = 0
        nkw = 0
        do i = 1, nkids(n)
            a = kid(n, i)
            if (nodes(a)%kind == N_KWARG) then
                select case (nodes(a)%name)
                case ('kind')
                    kind_node = nodes(a)%a
                case ('l')
                    if (name /= 'logical') call error_at(a, 'keyword argument L= is not supported for '//upper(name))
                    if (nargs == size(args)) call error('too many arguments')
                    nargs = nargs + 1
                    args(nargs) = nodes(a)%a
                case ('p', 'r', 'radix')
                    ! P=, R= and RADIX= are read directly by SELECTED_REAL_KIND.
                    if (name /= 'selected_real_kind') call keyword_arg()
                case default
                    call keyword_arg()
                end select
            else
                if (kind_node /= 0 .or. nkw > 0) &
                    call error_at(a, 'a positional argument cannot follow a keyword argument')
                if (nargs == size(args)) call error('too many arguments')
                nargs = nargs + 1
                args(nargs) = a
            end if
        end do
        call locate(n)
        ! Arguments given by keyword, after those by position.
        do i = 1, nkw
            if (i <= nargs) then
                if (kwargs(i) /= 0) call error('argument '//int_str(int(i, kind=i8))//' of '//upper(name)// &
                                               ' is given both by position and by keyword')
            else
                if (kwargs(i) == 0) call error('an argument of '//upper(name)//' before one given by keyword '// &
                                               'is missing')
                nargs = i
                args(i) = kwargs(i)
            end if
        end do
        ! The KIND argument may also be given by position.
        select case (name)
        case ('int', 'nint', 'floor', 'ceiling', 'real', 'aint', 'anint', 'maskl', 'maskr', 'logical')
            if (nargs == 2 .and. kind_node == 0) then
                kind_node = args(2)
                nargs = 1
            end if
        case ('cmplx')
            if (nargs == 3 .and. kind_node == 0) then
                kind_node = args(3)
                nargs = 2
            end if
        end select

        if (name == 'logical') then
            ! LOGICAL(L [, KIND]): the value as LOGICAL(KIND), 4 by default.
            if (nargs /= 1) call error('LOGICAL requires the argument L, and KIND if any')
            x = gen_expr(args(1))
            call locate(n)
            if (.not. is_logical(x%ty)) call error('the L argument of LOGICAL must be LOGICAL, not '//type_name(x%ty))
            k = 4
            if (kind_node /= 0) then
                k = int(const_int(kind_node))
                call locate(n)
                if (k /= 1 .and. k /= 2 .and. k /= 4 .and. k /= 8) &
                    call error('LOGICAL kind '//int_str(int(k, kind=i8))//' is not supported; sfort has LOGICAL kinds 1, '// &
                               '2, 4 and 8')
            end if
            v = temp(logical_type(k))
            pc = emit(OP_MOVL, v%slot, x%slot, 0, 0, 0, at_line, at_col)
            return
        end if

        ! A specific name of older code (IABS, DSQRT, AMAX1, ...): the generic
        ! function, for arguments of the one type it accepts.
        ! BOZ literal constants are arguments of INT, REAL, DBLE and CMPLX (F2003)
        ! and of the bit intrinsics below (F2008); their bits are the value's
        ! (padded with zeros or cut on the left).
        boz_k = 0
        do i = 1, nargs
            if (nodes(args(i))%kind /= N_BOZ) cycle
            select case (name)
            case ('int', 'real', 'dble', 'cmplx', 'merge_bits')
            case ('iand', 'ior', 'ieor', 'bge', 'bgt', 'ble', 'blt', 'dshiftl', 'dshiftr')
                if (i > 2) call error_at(args(i), 'the SHIFT argument of '//upper(name)// &
                                         ' cannot be a BOZ literal constant')
            case default
                call error_at(args(i), BOZ_PLACES)
            end select
        end do
        select case (name)
        case ('iand', 'ior', 'ieor', 'bge', 'bgt', 'ble', 'blt', 'merge_bits', 'dshiftl', 'dshiftr')
            if (nargs >= 2) then
                ! A BOZ I or J (or MASK) takes the kind of the other of I and J.
                if (nodes(args(1))%kind == N_BOZ .and. nodes(args(2))%kind == N_BOZ) then
                    if (name(1:1) /= 'b') call error_at(args(2), 'the I and J arguments of '//upper(name)// &
                                                         ' cannot both be BOZ literal constants')
                    ! Both compared as unsigned numbers of the largest kind.
                    call want_args(2)
                    i = boz_compare(args(1), args(2))
                    v%ty = TY_L
                    select case (name)
                    case ('bge'); v%slot = new_slot(BANK_LOGICAL, '', .true., lval=i >= 0)
                    case ('bgt'); v%slot = new_slot(BANK_LOGICAL, '', .true., lval=i > 0)
                    case ('ble'); v%slot = new_slot(BANK_LOGICAL, '', .true., lval=i <= 0)
                    case default; v%slot = new_slot(BANK_LOGICAL, '', .true., lval=i < 0)
                    end select
                    return
                end if
                if (nodes(args(1))%kind == N_BOZ .or. nodes(args(2))%kind == N_BOZ .or. &
                    (name == 'merge_bits' .and. nargs >= 3)) then
                    a = args(merge(2, 1, nodes(args(1))%kind == N_BOZ))
                    t = arg_type(a)
                    call locate(n)
                    if (.not. is_int(t)) call error('the arguments of '//upper(name)// &
                                                    ' must be INTEGER, not '//type_name(t))
                    boz_k = kind_of(t)
                end if
            end if
        end select
        if (kind_node /= 0) then
            if (nodes(kind_node)%kind == N_BOZ) call error_at(kind_node, 'a BOZ literal constant cannot be a KIND')
        end if
        if (nargs >= 1 .and. (name == 'int' .or. name == 'real' .or. name == 'dble')) then
            if (nodes(args(1))%kind == N_BOZ) then
                call want_args(1)
                k = merge(8, 4, name == 'dble')
                if (kind_node /= 0) then
                    if (name == 'dble') call error('KIND= is not valid for DBLE')
                    k = supported_kind(merge('INTEGER', 'REAL   ', name == 'int'))
                end if
                if (name == 'int') then
                    v = constant_int(boz_int(args(1), k), int_type(k))
                else
                    v = constant_real(boz_real(args(1), k), real_type(k))
                end if
                return
            end if
        end if

        ! An enumeration type (F2023): INT gives the ordinal, HUGE the last
        ! enumerator; other numeric inquiries do not apply.
        if (nargs >= 1) then
            select case (name)
            case ('int', 'huge', 'kind', 'digits', 'range', 'bit_size', 'radix', 'precision', 'tiny', 'epsilon', &
                  'maxexponent', 'minexponent')
                ! (Of an array: its type alone. In an element loop, arguments
                ! are already elements.)
                if (cur_loop == 0) then
                    t = value_type(args(1))
                else
                    t = arg_type(args(1))
                end if
                call locate(n)
                if (is_enum(t)) then
                    call want_args(1)
                    call check_opaque(t, 'an argument of '//upper(name))
                    if (name == 'int') then
                        k = 4
                        if (kind_node /= 0) k = supported_kind('INTEGER')
                        x = gen_expr(args(1))
                        call locate(n)
                        v = convert(val_t(x%slot, TY_I4), int_type(k))
                    else if (name == 'huge') then
                        v%ty = t
                        v%slot = new_slot(BANK_INT, '', .true., ival=int(enums(t - TY_ENUM0)%n, kind=i8))
                    else
                        call error(upper(name)//' is not defined for '//type_name(t))
                    end if
                    return
                end if
            end select
        end if

        call specific_name(name, spec_arg, spec_result)
        if (spec_arg /= TY_NONE) then
            if (kind_node /= 0) call error('KIND= is not valid for '//upper(name))
            do i = 1, nargs
                if (arg_type(args(i)) /= spec_arg) call error_at(args(i), 'the arguments of '//upper(name)// &
                    ' must be '//type_name(spec_arg)//', not '//type_name(arg_type(args(i))))
            end do
            call generic_of(name)
        end if

        select case (name)
        case ('abs')
            call want_args(1)
            x = numeric_arg(1)
            if (is_complex(x%ty)) then
                v = temp(real_type(kind_of(x%ty)))
                pc = emit(OP_ZABS, v%slot, x%slot, 0, 0, kind_of(x%ty), at_line, at_col)
            else
                v = temp(x%ty)
                pc = emit(merge(OP_IABS, OP_RABS, is_int(x%ty)), v%slot, x%slot, 0, 0, kind_of(x%ty), at_line, at_col)
            end if

        case ('aimag', 'dimag')
            call want_args(1)
            x = complex_arg(1)
            if (name == 'dimag' .and. x%ty /= TY_C8) call error('the argument of DIMAG must be COMPLEX(8)')
            v = temp(real_type(kind_of(x%ty)))
            pc = emit(OP_ZIMAG, v%slot, x%slot, 0, 0, kind_of(x%ty), at_line, at_col)

        case ('conjg', 'dconjg')
            call want_args(1)
            x = complex_arg(1)
            if (name == 'dconjg' .and. x%ty /= TY_C8) call error('the argument of DCONJG must be COMPLEX(8)')
            v = temp(x%ty)
            pc = emit(OP_ZCONJG, v%slot, x%slot, 0, 0, kind_of(x%ty), at_line, at_col)

        case ('cmplx', 'dcmplx')
            ! The default kind, not that of the arguments, unless KIND= is given.
            if (nargs < 1 .or. nargs > 2) call error(upper(name)//' requires 1 or 2 arguments')
            k = 4
            if (name == 'dcmplx') then
                if (kind_node /= 0) call error('KIND= is not valid for DCMPLX')
                k = 8
            end if
            if (kind_node /= 0) k = supported_kind('COMPLEX')
            x = boz_or_numeric(1, k)
            if (nargs == 2) then
                y = boz_or_numeric(2, k)
                if (is_complex(x%ty) .or. is_complex(y%ty)) &
                    call error('with two arguments, the arguments of '//upper(name)//' must be INTEGER or REAL')
                x = convert(x, real_type(k))
                y = convert(y, real_type(k))
                v = temp(complex_type(k))
                pc = emit(OP_ZCMPLX, v%slot, x%slot, y%slot, 0, k, at_line, at_col)
            else
                v = convert(x, complex_type(k))
            end if

        case ('sqrt', 'exp', 'log', 'log10', 'sin', 'cos', 'tan', 'asin', 'acos', 'sinh', 'cosh', 'tanh', &
              'aint', 'anint', 'atan', 'asinh', 'acosh', 'atanh', 'erf', 'erfc', 'erfc_scaled', 'gamma', &
              'log_gamma', 'bessel_j0', 'bessel_j1', 'bessel_y0', 'bessel_y1', 'sind', 'cosd', 'tand', &
              'asind', 'acosd', 'atand', 'sinpi', 'cospi', 'tanpi', 'asinpi', 'acospi', 'atanpi')
            if (nargs >= 1) then
                if (is_complex(arg_type(args(1))) .and. (name(len(name):) == 'd' .or. index(name, 'pi') > 0)) &
                    call error('the argument of '//upper(name)//' must be REAL')
            end if
            if (nargs >= 1) then
                if (is_complex(arg_type(args(1))) .and. index(' erf erfc erfc_scaled gamma '// &
                    'log_gamma bessel_j0 bessel_j1 bessel_y0 bessel_y1 ', ' '//name//' ') > 0) &
                    call error('COMPLEX arguments of '//upper(name)//' are not supported yet')
            end if
            if (name == 'atan' .and. nargs == 2) then
                v = real_pair(OP_RATAN2)
            else if (name == 'atand' .and. nargs == 2) then
                v = real_pair(OP_RATAN2D, folds())
            else if (name == 'atanpi' .and. nargs == 2) then
                v = real_pair(OP_RATAN2PI, folds())
            else if (is_complex(arg_type(args(1))) .and. name /= 'log10' .and. name /= 'aint' .and. &
                     name /= 'anint') then
                call want_args(1)
                if (kind_node /= 0) call error('KIND= is not valid for '//upper(name))
                x = complex_arg(1)
                select case (name)
                case ('sqrt'); f = F_SQRT
                case ('exp'); f = F_EXP
                case ('log'); f = F_LOG
                case ('sin'); f = F_SIN
                case ('cos'); f = F_COS
                case ('tan'); f = F_TAN
                case ('asin'); f = F_ASIN
                case ('acos'); f = F_ACOS
                case ('atan'); f = F_ATAN
                case ('sinh'); f = F_SINH
                case ('cosh'); f = F_COSH
                case ('asinh'); f = F_ASINH
                case ('acosh'); f = F_ACOSH
                case ('atanh'); f = F_ATANH
                case default; f = F_TANH
                end select
                v = temp(x%ty)
                pc = emit(OP_ZFUNC, v%slot, x%slot, 0, f, kind_of(x%ty), at_line, at_col)
            else
                call want_args(1)
                if (kind_node /= 0 .and. name /= 'aint' .and. name /= 'anint') &
                    call error('KIND= is not valid for '//upper(name))
                x = real_arg(1)
                select case (name)
                case ('sqrt'); f = F_SQRT
                case ('exp'); f = F_EXP
                case ('log'); f = F_LOG
                case ('log10'); f = F_LOG10
                case ('sin'); f = F_SIN
                case ('cos'); f = F_COS
                case ('tan'); f = F_TAN
                case ('asin'); f = F_ASIN
                case ('acos'); f = F_ACOS
                case ('atan'); f = F_ATAN
                case ('sinh'); f = F_SINH
                case ('cosh'); f = F_COSH
                case ('tanh'); f = F_TANH
                case ('aint'); f = F_AINT
                case ('asinh'); f = F_ASINH
                case ('acosh'); f = F_ACOSH
                case ('atanh'); f = F_ATANH
                case ('erf'); f = F_ERF
                case ('erfc'); f = F_ERFC
                case ('erfc_scaled'); f = F_ERFC_SCALED
                case ('gamma'); f = F_GAMMA
                case ('log_gamma'); f = F_LOG_GAMMA
                case ('bessel_j0'); f = F_BESSEL_J0
                case ('bessel_j1'); f = F_BESSEL_J1
                case ('bessel_y0'); f = F_BESSEL_Y0
                case ('bessel_y1'); f = F_BESSEL_Y1
                case ('sind'); f = F_SIND
                case ('cosd'); f = F_COSD
                case ('tand'); f = F_TAND
                case ('asind'); f = F_ASIND
                case ('acosd'); f = F_ACOSD
                case ('atand'); f = F_ATAND
                case ('sinpi'); f = F_SINPI
                case ('cospi'); f = F_COSPI
                case ('tanpi'); f = F_TANPI
                case ('asinpi'); f = F_ASINPI
                case ('acospi'); f = F_ACOSPI
                case ('atanpi'); f = F_ATANPI
                case default; f = F_ANINT
                end select
                if ((f >= F_SIND .and. f <= F_ATANPI) .or. (f >= F_EXP .and. f <= F_TANH) .or. &
                    (f >= F_ASINH .and. f <= F_ERFC)) then
                    if (folds()) f = f + F_FOLD
                end if
                t = x%ty
                if (kind_node /= 0) t = real_type(supported_kind('REAL'))
                v = temp(t)
                pc = emit(OP_RFUNC, v%slot, x%slot, 0, f, kind_of(x%ty), at_line, at_col)
                if (t /= x%ty) v = convert(v, t)
            end if

        case ('atan2')
            v = real_pair(OP_RATAN2)
        case ('out_of_range')
            ! Whether X's value (rounded with ROUND=.true., else truncated,
            ! for an INTEGER MOLD) cannot be one of MOLD's type and kind;
            ! MOLD is not evaluated.
            if (nargs < 2 .or. nargs > 3) call error('OUT_OF_RANGE takes X, MOLD and an optional ROUND')
            x = numeric_arg(1)
            if (is_complex(x%ty)) call error('the X argument of OUT_OF_RANGE must be INTEGER or REAL')
            t = arg_type(args(2))
            call locate(n)
            if (.not. (is_int(t) .or. is_real(t)) .or. is_complex(t)) &
                call error('the MOLD argument of OUT_OF_RANGE must be INTEGER or REAL')
            if (rank_of(args(2)) > 0) call error('the MOLD argument of OUT_OF_RANGE must be a scalar')
            sel = 0
            if (nargs == 3) then
                if (.not. is_real(x%ty) .or. .not. is_int(t)) &
                    call error('ROUND is only for a REAL X and an INTEGER MOLD in OUT_OF_RANGE')
                y = gen_expr(args(3))
                call locate(n)
                if (.not. is_logical(y%ty)) call error('the ROUND argument of OUT_OF_RANGE must be LOGICAL')
                sel = y%slot
            end if
            v = temp(TY_L)
            pc = emit(OP_OUT_OF_RANGE, v%slot, x%slot, sel, kind_of(x%ty) + merge(100, 0, is_real(x%ty)), &
                      kind_of(t) + merge(100, 0, is_real(t)), at_line, at_col)
        case ('atan2d')
            v = real_pair(OP_RATAN2D, folds())
        case ('atan2pi')
            v = real_pair(OP_RATAN2PI, folds())

        case ('selected_logical_kind')
            call want_args(1)
            v = constant_int(int(logical_kind_for(int_arg_const(1)), kind=i8), TY_I4)

        case ('mod', 'modulo', 'sign', 'dim')
            call want_args(2)
            x = numeric_arg(1)
            y = numeric_arg(2)
            if (is_complex(x%ty) .or. is_complex(y%ty)) &
                call error('the arguments of '//upper(name)//' cannot be COMPLEX')
            if (is_int(x%ty) .neqv. is_int(y%ty)) &
                call error('the arguments of '//upper(name)//' must have the same type')
            t = common_type(x%ty, y%ty)
            if (is_real(t) .and. x%ty /= y%ty) call error('the arguments of '//upper(name)//' must have the same kind')
            if (x%ty /= y%ty) then
                ! INTEGER arguments of different kinds: an error for SIGN, as
                ! in gfortran; for MOD, MODULO and DIM, gfortran's extension,
                ! both converted to the larger kind (mod(n8, 2)), not allowed
                ! with -std= and reported by -Wconversion, since a narrow
                ! argument may be one that overflows.
                if (name == 'sign') call error('the arguments of SIGN must have the same kind')
                call std_extension(upper(name)//' with arguments of different kinds ('//type_name(x%ty)//' and '// &
                                   type_name(y%ty)//')', at_line, at_col)
                call warning(W_CONVERSION, at_line, at_col, 'the arguments of '//upper(name)//' have different kinds, '// &
                             type_name(x%ty)//' and '//type_name(y%ty)//': both are converted to '//type_name(t))
            end if
            x = convert(x, t)
            y = convert(y, t)
            v = temp(t)
            sel = 0
            select case (name)
            case ('mod'); op = merge(OP_IMOD, OP_RMOD, is_int(t))
            case ('modulo'); op = merge(OP_IMODULO, OP_RMODULO, is_int(t))
            case ('dim')
                op = merge(OP_IBIT, OP_RMODEL, is_int(t))
                sel = merge(BI_IDIM, MD_DIM, is_int(t))
            case default; op = merge(OP_ISIGN, OP_RSIGN, is_int(t))
            end select
            pc = emit(op, v%slot, x%slot, y%slot, sel, kind_of(t), at_line, at_col)

        case ('min', 'max')
            if (nargs < 2) call error(upper(name)//' requires at least two arguments')
            v = numeric_arg(1)
            if (is_complex(v%ty)) call error('the arguments of '//upper(name)//' cannot be COMPLEX')
            do i = 2, nargs
                y = numeric_arg(i)
                if (y%ty /= v%ty) call error('the arguments of '//upper(name)//' must have the same type and kind')
                x = v
                v = temp(x%ty)
                if (name == 'min') then
                    op = merge(OP_IMIN, OP_RMIN, is_int(x%ty))
                else
                    op = merge(OP_IMAX, OP_RMAX, is_int(x%ty))
                end if
                pc = emit(op, v%slot, x%slot, y%slot, 0, kind_of(x%ty), at_line, at_col)
            end do

        case ('int', 'nint', 'floor', 'ceiling')
            call want_args(1)
            k = 4
            if (kind_node /= 0) k = supported_kind('INTEGER')
            x = numeric_arg(1)
            if (name /= 'int' .and. .not. is_real(x%ty)) call error('the argument of '//upper(name)//' must be REAL')
            if (is_complex(x%ty)) then
                y = temp(real_type(kind_of(x%ty)))
                pc = emit(OP_ZREAL, y%slot, x%slot, 0, 0, kind_of(x%ty), at_line, at_col)
                x = y
            end if
            if (is_int(x%ty)) then
                v = convert(x, int_type(k))
            else
                select case (name)
                case ('int'); op = OP_CVT_R_I
                case ('nint'); op = OP_NINT
                case ('floor'); op = OP_FLOOR
                case default; op = OP_CEILING
                end select
                v = temp(int_type(k))
                if (x%ty == TY_R16) then
                    pc = emit(OP_QUAD, v%slot, x%slot, 0, k, op, at_line, at_col)
                else
                    pc = emit(op, v%slot, x%slot, 0, 0, k, at_line, at_col)
                end if
            end if

        case ('real', 'dble', 'float', 'sngl')
            call want_args(1)
            if (name == 'dble') then
                k = 8
            else
                k = 4
            end if
            if (kind_node /= 0) then
                if (name /= 'real') call error('KIND= is not valid for '//upper(name))
                k = supported_kind('REAL')
            end if
            x = numeric_arg(1)
            if (is_complex(x%ty) .and. name == 'real' .and. kind_node == 0) k = kind_of(x%ty)
            v = convert(x, real_type(k))

        case ('huge', 'tiny', 'epsilon', 'kind', 'digits', 'precision', 'range', 'radix', 'bit_size', &
              'maxexponent', 'minexponent')
            call want_args(1)
            ! (The type alone: an array's elements are not evaluated.)
            if (cur_loop == 0) then
                t = value_type(args(1))
            else
                t = arg_type(args(1))
            end if
            v = inquiry(name, t)

        case ('selected_int_kind')
            call want_args(1)
            v = constant_int(int(int_kind_for(int_arg_const(1)), kind=i8), TY_I4)

        case ('selected_real_kind')
            v = selected_real_kind_value()

        case ('selected_char_kind')
            call want_args(1)
            x = gen_expr(args(1))
            call locate(n)
            if (x%ty /= TY_STR .or. rank_of(args(1)) > 0) &
                call error('the NAME argument of SELECTED_CHAR_KIND must be a CHARACTER scalar')
            v = temp(TY_I4)
            pc = emit(OP_CFUNC, v%slot, x%slot, 0, CF_CHAR_KIND, 0, at_line, at_col)

        case ('iand', 'ior', 'ieor')
            call want_args(2)
            x = int_arg(1)
            y = int_arg(2)
            if (x%ty /= y%ty) call error('the arguments of '//upper(name)//' must have the same kind')
            select case (name)
            case ('iand'); sel = BI_IAND
            case ('ior'); sel = BI_IOR
            case default; sel = BI_IEOR
            end select
            v = temp(x%ty)
            pc = emit(OP_IBIT, v%slot, x%slot, y%slot, sel, kind_of(x%ty), at_line, at_col)

        case ('ishft', 'ibset', 'ibclr', 'shiftl', 'shiftr', 'shifta', 'btest')
            call want_args(2)
            x = int_arg(1)
            y = int_arg(2)
            select case (name)
            case ('ishft'); sel = BI_ISHFT
            case ('ibset'); sel = BI_IBSET
            case ('ibclr'); sel = BI_IBCLR
            case ('shiftl'); sel = BI_SHIFTL
            case ('shiftr'); sel = BI_SHIFTR
            case ('shifta'); sel = BI_SHIFTA
            case default; sel = BI_BTEST
            end select
            if (sel == BI_BTEST) then
                v = temp(TY_L)
            else
                v = temp(x%ty)
            end if
            pc = emit(OP_IBIT, v%slot, x%slot, y%slot, sel, kind_of(x%ty), at_line, at_col)

        case ('bge', 'bgt', 'ble', 'blt')
            call want_args(2)
            x = int_arg(1)
            y = int_arg(2)
            if (x%ty /= y%ty) call error('the arguments of '//upper(name)//' must have the same kind')
            select case (name)
            case ('bge'); sel = BI_BGE
            case ('bgt'); sel = BI_BGT
            case ('ble'); sel = BI_BLE
            case default; sel = BI_BLT
            end select
            v = temp(TY_L)
            pc = emit(OP_IBIT, v%slot, x%slot, y%slot, sel, kind_of(x%ty), at_line, at_col)

        case ('not', 'popcnt', 'poppar', 'leadz', 'trailz')
            call want_args(1)
            x = int_arg(1)
            select case (name)
            case ('not'); sel = BI_NOT
            case ('popcnt'); sel = BI_POPCNT
            case ('poppar'); sel = BI_POPPAR
            case ('leadz'); sel = BI_LEADZ
            case default; sel = BI_TRAILZ
            end select
            if (sel == BI_NOT) then
                v = temp(x%ty)
            else
                v = temp(TY_I4)
            end if
            pc = emit(OP_IBIT, v%slot, x%slot, 0, sel, kind_of(x%ty), at_line, at_col)

        case ('maskl', 'maskr')
            call want_args(1)
            k = 4
            if (kind_node /= 0) k = supported_kind('INTEGER')
            x = int_arg(1)
            v = temp(int_type(k))
            pc = emit(OP_IBIT, v%slot, x%slot, 0, merge(BI_MASKL, BI_MASKR, name == 'maskl'), k, at_line, at_col)

        case ('ibits')
            call want_args(3)
            x = int_arg(1)
            y = int_arg(2)
            z = int_arg(3)
            v = temp(x%ty)
            pc = emit(OP_IBITS, v%slot, x%slot, y%slot, z%slot, kind_of(x%ty), at_line, at_col)

        case ('ishftc')
            if (nargs < 2 .or. nargs > 3) call error('ISHFTC requires 2 or 3 arguments')
            x = int_arg(1)
            y = int_arg(2)
            if (nargs == 3) then
                z = int_arg(3)
            else
                z = constant_int(int(8*kind_of(x%ty), kind=i8), TY_I4)
            end if
            v = temp(x%ty)
            pc = emit(OP_ISHFTC, v%slot, x%slot, y%slot, z%slot, kind_of(x%ty), at_line, at_col)

        case ('merge_bits')
            ! IOR(IAND(I, MASK), IAND(J, NOT(MASK)))
            call want_args(3)
            x = int_arg(1)
            y = int_arg(2)
            z = int_arg(3)
            if (x%ty /= y%ty .or. x%ty /= z%ty) call error('the arguments of MERGE_BITS must have the same kind')
            k = kind_of(x%ty)
            v = temp(x%ty)
            pc = emit(OP_IBIT, v%slot, z%slot, 0, BI_NOT, k, at_line, at_col)
            pc = emit(OP_IBIT, v%slot, y%slot, v%slot, BI_IAND, k, at_line, at_col)
            y = temp(x%ty)
            pc = emit(OP_IBIT, y%slot, x%slot, z%slot, BI_IAND, k, at_line, at_col)
            pc = emit(OP_IBIT, v%slot, v%slot, y%slot, BI_IOR, k, at_line, at_col)

        case ('$mvbits')
            ! MVBITS(from, frompos, len, to, topos) as the new value of TO:
            ! IOR(IAND(TO, NOT(ISHFT(MASKR(LEN), TOPOS))), ISHFT(IBITS(FROM, FROMPOS, LEN), TOPOS))
            call want_args(5)
            x = int_arg(1)
            y = int_arg(4)
            if (x%ty /= y%ty) call error('the FROM and TO arguments of MVBITS must have the same kind')
            k = kind_of(x%ty)
            z = int_arg(2)
            ln = int_arg(3)
            tp = int_arg(5)
            f = ln%slot
            t = tp%slot
            v = temp(x%ty)
            ! Field k + 100 or + 200: IBITS checks FROMPOS or TOPOS, with LEN, for MVBITS.
            pc = emit(OP_IBITS, v%slot, x%slot, z%slot, f, k + 100, at_line, at_col)
            z = temp(x%ty)
            pc = emit(OP_IBITS, z%slot, y%slot, t, f, k + 200, at_line, at_col)
            pc = emit(OP_IBIT, v%slot, v%slot, t, BI_ISHFT, k, at_line, at_col)
            pc = emit(OP_IBIT, z%slot, f, 0, BI_MASKR, k, at_line, at_col)
            pc = emit(OP_IBIT, z%slot, z%slot, t, BI_ISHFT, k, at_line, at_col)
            pc = emit(OP_IBIT, z%slot, z%slot, 0, BI_NOT, k, at_line, at_col)
            pc = emit(OP_IBIT, z%slot, y%slot, z%slot, BI_IAND, k, at_line, at_col)
            pc = emit(OP_IBIT, v%slot, v%slot, z%slot, BI_IOR, k, at_line, at_col)

        case ('isnan')
            ! The GNU extension: whether a REAL is a NaN, which is not equal to itself.
            call want_args(1)
            x = real_arg(1)
            v = temp(TY_L)
            pc = emit(OP_RNE, v%slot, x%slot, x%slot, 0, 0, at_line, at_col)

        case ('command_argument_count')
            call want_args(0)
            v = temp(TY_I4)
            pc = emit(OP_CALL_INTRINSIC, v%slot, 0, 0, S_ARG_COUNT, 4, at_line, at_col)

        case ('dshiftl', 'dshiftr')
            ! DSHIFTL(I, J, S) = IOR(SHIFTL(I, S), SHIFTR(J, B - S)) and
            ! DSHIFTR(I, J, S) = IOR(SHIFTL(I, B - S), SHIFTR(J, S)), B the bit size.
            call want_args(3)
            x = int_arg(1)
            y = int_arg(2)
            z = int_arg(3)
            if (x%ty /= y%ty) call error('the I and J arguments of '//upper(name)//' must have the same kind')
            k = kind_of(x%ty)
            ln = temp(TY_I8)
            tp = constant_int(int(8*k, kind=i8), TY_I8)
            z = convert(z, TY_I8)
            pc = emit(OP_ISUB, ln%slot, tp%slot, z%slot, 0, 8, at_line, at_col)
            v = temp(x%ty)
            tp = temp(x%ty)
            if (name == 'dshiftl') then
                pc = emit(OP_IBIT, v%slot, x%slot, z%slot, BI_SHIFTL, k, at_line, at_col)
                pc = emit(OP_IBIT, tp%slot, y%slot, ln%slot, BI_SHIFTR, k, at_line, at_col)
            else
                pc = emit(OP_IBIT, v%slot, x%slot, ln%slot, BI_SHIFTL, k, at_line, at_col)
                pc = emit(OP_IBIT, tp%slot, y%slot, z%slot, BI_SHIFTR, k, at_line, at_col)
            end if
            pc = emit(OP_IBIT, v%slot, v%slot, tp%slot, BI_IOR, k, at_line, at_col)

        case ('dprod')
            ! The product of two default REALs in double precision (exact).
            call want_args(2)
            x = real_arg(1)
            y = real_arg(2)
            if (x%ty /= TY_R4 .or. y%ty /= TY_R4) call error('the arguments of DPROD must be default REAL')
            x = convert(x, TY_R8)
            y = convert(y, TY_R8)
            v = temp(TY_R8)
            pc = emit(OP_RMUL, v%slot, x%slot, y%slot, 0, 8, at_line, at_col)

        case ('fraction', 'spacing', 'rrspacing', 'exponent')
            call want_args(1)
            x = real_arg(1)
            select case (name)
            case ('fraction'); sel = MD_FRACTION
            case ('spacing'); sel = MD_SPACING
            case ('rrspacing'); sel = MD_RRSPACING
            case default; sel = MD_EXPONENT
            end select
            if (sel == MD_EXPONENT) then
                v = temp(TY_I4)
            else
                v = temp(x%ty)
            end if
            pc = emit(OP_RMODEL, v%slot, x%slot, 0, sel, kind_of(x%ty), at_line, at_col)

        case ('scale', 'set_exponent')
            call want_args(2)
            x = real_arg(1)
            y = int_arg(2)
            v = temp(x%ty)
            pc = emit(OP_RMODEL, v%slot, x%slot, y%slot, merge(MD_SCALE, MD_SET_EXPONENT, name == 'scale'), &
                      kind_of(x%ty), at_line, at_col)

        case ('nearest')
            call want_args(2)
            x = real_arg(1)
            y = real_arg(2)
            v = temp(x%ty)
            pc = emit(OP_RMODEL, v%slot, x%slot, y%slot, MD_NEAREST, kind_of(x%ty), at_line, at_col)

        case ('hypot')
            call want_args(2)
            x = real_arg(1)
            y = real_arg(2)
            if (x%ty /= y%ty) call error('the arguments of HYPOT must have the same kind')
            v = temp(x%ty)
            pc = emit(OP_RMODEL, v%slot, x%slot, y%slot, MD_HYPOT, kind_of(x%ty), at_line, at_col)

        case ('bessel_jn', 'bessel_yn')
            if (nargs == 3) call error('the three-argument form of '//upper(name)//' is not supported yet')
            call want_args(2)
            x = int_arg(1)
            y = real_arg(2)
            v = temp(y%ty)
            pc = emit(OP_RMODEL, v%slot, x%slot, y%slot, merge(MD_BESSEL_JN, MD_BESSEL_YN, name == 'bessel_jn'), &
                      kind_of(y%ty), at_line, at_col)

        case ('irand', 'rand')
            ! gfortran's extensions: the next number of its generator (Park
            ! and Miller's), which a FLAG of 1 restarts and another nonzero
            ! one seeds; RAND a REAL in [0, 1).
            if (nargs > 1) call error(upper(name)//' takes at most one argument')
            a = 0
            k = 0
            if (nargs == 1) then
                x = int_arg(1)
                a = x%slot
                k = 1
            end if
            v = temp(merge(TY_I4, TY_R4, name == 'irand'))
            pc = emit(OP_CALL_INTRINSIC, v%slot, a, k, merge(S_IRAND, S_RAND, name == 'irand'), 4, at_line, at_col)

        case ('etime', 'dtime')
            ! gfortran's extensions: user plus system CPU time, VALUES(1:2)
            ! the two (DTIME: since its last reference).
            call want_args(1)
            v = temp(TY_R4)
            pc = emit(OP_CALL_INTRINSIC, v%slot, 0, merge(1, 2, name == 'etime'), S_GNU_CLOCK, 4, at_line, at_col)
            call gnu_parts(args(1), 2, TY_R4)

        case ('second')
            ! gfortran's extension: ETIME's total.
            call want_args(0)
            v = temp(TY_R4)
            pc = emit(OP_CALL_INTRINSIC, v%slot, 0, 1, S_GNU_CLOCK, 4, at_line, at_col)

        case ('time', 'time8')
            ! gfortran's extensions: seconds since 1970.
            call want_args(0)
            v = temp(merge(TY_I4, TY_I8, name == 'time'))
            pc = emit(OP_CALL_INTRINSIC, v%slot, 0, 3, S_GNU_CLOCK, 0, at_line, at_col)

        case ('ctime', 'fdate')
            ! gfortran's extensions: a time (now, for FDATE) as C's ctime
            ! writes it, without the new line.
            a = 0
            if (name == 'ctime') then
                call want_args(1)
                x = int_arg(1)
                a = x%slot
            else
                call want_args(0)
            end if
            v = temp(TY_STR)
            pc = emit(OP_CALL_INTRINSIC, v%slot, a, merge(0, 1, name == 'ctime'), S_GNU_CTIME, 0, at_line, at_col)

        case default
            if (len(private_hint(name)) > 0) call error('unknown function "'//name//'"'//private_hint(name))
            if (index(STANDARD_FUNCTIONS, ' '//name//' ') > 0) &
                call error('the intrinsic function "'//name//'" is not supported yet')
            if (len(gnu_replacement(name)) > 0) &
                call error('the GNU extension "'//name//'" is not supported; the standard has '//gnu_replacement(name))
            call error('unknown function "'//name//'"; a function from a module needs a USE statement')
        end select
        if (spec_result /= TY_NONE) v = convert(v, spec_result)

    contains
        !> Keyword argument a by the standard's name of the argument (X= of
        !> SIN): stored at its position, in kwargs.
        subroutine keyword_arg()
            k = keyword_position(name, nodes(a)%name, n)
            if (k == 0) &
                call error_at(a, 'keyword argument '//upper(nodes(a)%name)//'= is not supported for '//upper(name))
            if (kwargs(k) /= 0) call error_at(a, 'argument '//upper(nodes(a)%name)//'= is given twice')
            kwargs(k) = nodes(a)%a
            nkw = max(nkw, k)
        end subroutine keyword_arg

        !> name(x, kind=8)
        integer function call_node(nm, x) result(c)
            character(*), intent(in) :: nm
            integer, value :: x
            integer :: kw, c8
            c = new_node(N_CALL, nodes(n)%line, nodes(n)%col)
            nodes(c)%name = nm
            call add_kid(c, x)
            kw = new_node(N_KWARG, nodes(n)%line, nodes(n)%col)
            nodes(kw)%name = 'kind'
            c8 = eight()
            nodes(kw)%a = c8
            call add_kid(c, kw)
        end function call_node

        integer function eight() result(c)
            c = new_node(N_INT, nodes(n)%line, nodes(n)%col)
            nodes(c)%name = '8'
        end function eight


        subroutine want_args(count)
            integer, value :: count
            if (nargs /= count) call error(upper(name)//' requires '//int_str(int(count, kind=i8))//' argument'// &
                                           trim(merge('s', ' ', count /= 1)))
        end subroutine want_args

        recursive function numeric_arg(i) result(r)
            integer, value :: i
            type(val_t) :: r
            r = gen_expr(args(i))
            call locate(n)
            if (.not. is_numeric(r%ty)) &
                call error('the arguments of '//upper(name)//' must be numeric, not '//type_name(r%ty))
        end function numeric_arg

        !> A numeric argument, or a BOZ literal constant as a REAL of kind kk.
        recursive function boz_or_numeric(i, kk) result(r)
            integer, value :: i, kk
            type(val_t) :: r
            if (nodes(args(i))%kind == N_BOZ) then
                r = constant_real(boz_real(args(i), kk), real_type(kk))
            else
                r = numeric_arg(i)
            end if
        end function boz_or_numeric

        recursive function complex_arg(i) result(r)
            integer, value :: i
            type(val_t) :: r
            r = gen_expr(args(i))
            call locate(n)
            if (.not. is_complex(r%ty)) &
                call error('the argument of '//upper(name)//' must be COMPLEX, not '//type_name(r%ty))
        end function complex_arg

        recursive function real_arg(i) result(r)
            integer, value :: i
            type(val_t) :: r
            r = gen_expr(args(i))
            call locate(n)
            if (.not. is_real(r%ty)) &
                call error('the argument of '//upper(name)//' must be REAL, not '//type_name(r%ty))
        end function real_arg

        !> The argument type of specific name s and, where it differs from the
        !> generic's, its result type (TY_NONE if s is not a specific name).
        subroutine specific_name(s, arg, res)
            character(*), intent(in) :: s
            integer, intent(out) :: arg, res
            res = TY_NONE
            select case (s)
            case ('iabs', 'isign', 'idim', 'max0', 'min0'); arg = TY_I4
            case ('amax0', 'amin0'); arg = TY_I4; res = TY_R4
            case ('alog', 'alog10', 'amod', 'amax1', 'amin1', 'ifix'); arg = TY_R4
            case ('max1', 'min1'); arg = TY_R4; res = TY_I4
            case ('dabs', 'dsqrt', 'dexp', 'dlog', 'dlog10', 'dsin', 'dcos', 'dtan', 'dasin', 'dacos', 'datan', &
                  'datan2', 'dsinh', 'dcosh', 'dtanh', 'dmod', 'dsign', 'ddim', 'dmax1', 'dmin1', 'idint', &
                  'idnint', 'dnint', 'dint'); arg = TY_R8
            case ('cabs', 'csqrt', 'cexp', 'clog', 'csin', 'ccos'); arg = TY_C4
            case ('cdabs', 'zabs', 'cdsqrt', 'zsqrt', 'cdexp', 'zexp', 'cdlog', 'zlog', 'cdsin', 'zsin', 'cdcos', &
                  'zcos'); arg = TY_C8
            case default; arg = TY_NONE
            end select
        end subroutine specific_name

        subroutine generic_of(s)
            character(:), allocatable, intent(inout) :: s
            select case (s)
            case ('iabs', 'dabs', 'cabs', 'cdabs', 'zabs'); s = 'abs'
            case ('dsqrt', 'csqrt', 'cdsqrt', 'zsqrt'); s = 'sqrt'
            case ('dexp', 'cexp', 'cdexp', 'zexp'); s = 'exp'
            case ('alog', 'dlog', 'clog', 'cdlog', 'zlog'); s = 'log'
            case ('alog10', 'dlog10'); s = 'log10'
            case ('dsin', 'csin', 'cdsin', 'zsin'); s = 'sin'
            case ('dcos', 'ccos', 'cdcos', 'zcos'); s = 'cos'
            case ('dtan'); s = 'tan'
            case ('dasin'); s = 'asin'
            case ('dacos'); s = 'acos'
            case ('datan'); s = 'atan'
            case ('datan2'); s = 'atan2'
            case ('dsinh'); s = 'sinh'
            case ('dcosh'); s = 'cosh'
            case ('dtanh'); s = 'tanh'
            case ('amod', 'dmod'); s = 'mod'
            case ('isign', 'dsign'); s = 'sign'
            case ('idim', 'ddim'); s = 'dim'
            case ('max0', 'amax0', 'max1', 'amax1', 'dmax1'); s = 'max'
            case ('min0', 'amin0', 'min1', 'amin1', 'dmin1'); s = 'min'
            case ('ifix', 'idint'); s = 'int'
            case ('idnint'); s = 'nint'
            case ('dnint'); s = 'anint'
            case ('dint'); s = 'aint'
            end select
        end subroutine generic_of

        recursive function int_arg(i) result(r)
            integer, value :: i
            type(val_t) :: r
            if (nodes(args(i))%kind == N_BOZ .and. boz_k > 0) then
                r = constant_int(boz_int(args(i), boz_k), int_type(boz_k))
                return
            end if
            r = gen_expr(args(i))
            call locate(n)
            if (.not. is_int(r%ty)) &
                call error('the arguments of '//upper(name)//' must be INTEGER, not '//type_name(r%ty))
        end function int_arg

        recursive function real_pair(code, fold) result(r)
            integer, value :: code
            logical, intent(in), optional :: fold
            type(val_t) :: r, p, q
            integer :: ipc, c
            call want_args(2)
            p = real_arg(1)
            q = real_arg(2)
            if (p%ty /= q%ty) call error('the arguments of '//upper(name)//' must have the same kind')
            r = temp(p%ty)
            c = 0
            if (present(fold)) c = merge(1, 0, fold)
            ipc = emit(code, r%slot, p%slot, q%slot, c, kind_of(p%ty), at_line, at_col)
        end function real_pair

        !> Whether the arguments are constant expressions, whose values
        !> gfortran folds correctly rounded (F_FOLD).
        logical function folds()
            integer :: j
            folds = const_mode
            if (folds) return
            folds = .true.
            do j = 1, nargs
                folds = folds .and. constant_expr(args(j))
            end do
        end function folds

        recursive logical function constant_expr(x) result(yes)
            integer, value :: x
            integer :: id
            yes = .false.
            select case (nodes(x)%kind)
            case (N_INT, N_REAL)
                yes = .true.
            case (N_NAME)
                id = lookup(nodes(x)%name)
                if (id > 0) yes = syms(id)%is_param .and. syms(id)%rank == 0
            case (N_UNARY)
                if (nodes(x)%op /= OP_DEFINED) yes = constant_expr(nodes(x)%a)
            case (N_BINARY)
                if (nodes(x)%op /= OP_DEFINED) then
                    yes = constant_expr(nodes(x)%a)
                    if (yes) yes = constant_expr(nodes(x)%b)
                end if
            end select
        end function constant_expr

        integer function supported_kind(what) result(kk)
            character(*), intent(in) :: what
            kk = int(const_int(kind_node))
            call locate(n)
            if (what == 'INTEGER' .and. (kk == 1 .or. kk == 2)) return
            if ((what == 'REAL' .or. what == 'COMPLEX') .and. kk == 16) return
            if (kk /= 4 .and. kk /= 8) &
                call error(kind_message(what, kk))
        end function supported_kind

        integer(i8) function int_arg_const(i)
            integer, value :: i
            int_arg_const = const_int(args(i))
            call locate(n)
        end function int_arg_const

        function selected_real_kind_value() result(r)
            type(val_t) :: r
            integer(i8) :: prec, rng, radix
            integer :: j, ak
            prec = 0
            rng = 0
            radix = 2
            if (nargs > 3) call error('SELECTED_REAL_KIND accepts at most P, R and RADIX')
            if (nargs >= 1) prec = const_int(args(1))
            if (nargs >= 2) rng = const_int(args(2))
            if (nargs == 3) radix = const_int(args(3))
            do j = 1, nkids(n)
                ak = kid(n, j)
                if (nodes(ak)%kind == N_KWARG) then
                    select case (nodes(ak)%name)
                    case ('p'); prec = const_int(nodes(ak)%a)
                    case ('r'); rng = const_int(nodes(ak)%a)
                    case ('radix'); radix = const_int(nodes(ak)%a)
                    end select
                end if
            end do
            call locate(n)
            r = constant_int(int(real_kind_for(prec, rng, radix), kind=i8), TY_I4)
        end function selected_real_kind_value

    end function gen_call

    !> MERGE(tsource, fsource, mask): both values are evaluated, then one is chosen.
    module recursive function gen_merge(n) result(v)
        integer, value :: n
        type(val_t) :: v
        integer :: actual(3), pc, j
        type(val_t) :: x, y, m
        call match_args(n, [character(7) :: 'tsource', 'fsource', 'mask'], actual)
        call locate(n)
        if (any(actual == 0)) call error('MERGE requires the TSOURCE, FSOURCE and MASK arguments')
        x = gen_expr(actual(1))
        y = gen_expr(actual(2))
        m = gen_expr(actual(3))
        call locate(n)
        if (.not. is_logical(m%ty)) call error('the MASK argument of MERGE must be LOGICAL, not '//type_name(m%ty))
        if (x%ty /= y%ty) call error('the TSOURCE and FSOURCE arguments of MERGE must have the same type and kind, not '// &
                                     type_name(x%ty)//' and '//type_name(y%ty))
        v = temp(x%ty)
        pc = emit(mov_op(v%ty), v%slot, y%slot, 0, 0, 0, at_line, at_col)
        j = emit(OP_JMPF, 0, m%slot, 0, 0, 0, at_line, at_col)
        pc = emit(mov_op(v%ty), v%slot, x%slot, 0, 0, 0, at_line, at_col)
        call patch_target(j, prog%nc + 1)
    end function gen_merge

    module logical function is_char_intrinsic(name)
        character(*), intent(in) :: name
        select case (name)
        case ('len', 'len_trim', 'trim', 'adjustl', 'adjustr', 'index', 'scan', 'verify', 'repeat', 'achar', &
              'char', 'iachar', 'ichar', 'lge', 'lgt', 'lle', 'llt', 'new_line')
            is_char_intrinsic = .true.
        case default
            is_char_intrinsic = .false.
        end select
    end function is_char_intrinsic

    !> A reference n to a CHARACTER intrinsic (LEN, LEN_TRIM, TRIM, ADJUSTL,
    !> ADJUSTR, INDEX, SCAN, VERIFY, REPEAT, ACHAR, CHAR, IACHAR, ICHAR,
    !> NEW_LINE): its arguments checked by name and position, then OP_CFUNC (or
    !> a constant).
    module recursive function gen_char_intrinsic(n) result(v)
        integer, value :: n
        type(val_t) :: v
        character(len=9) :: d(4)
        integer :: actual(4), nd, f, pc, i, back, kk, id
        type(val_t) :: x, y, b
        character(:), allocatable :: name
        name = nodes(n)%name
        d = ''
        select case (name)
        case ('len', 'len_trim'); d(1:2) = [character(9) :: 'string', 'kind']; nd = 2
        case ('trim', 'adjustl', 'adjustr'); d(1) = 'string'; nd = 1
        case ('index'); d = [character(9) :: 'string', 'substring', 'back', 'kind']; nd = 4
        case ('scan', 'verify'); d = [character(9) :: 'string', 'set', 'back', 'kind']; nd = 4
        case ('repeat'); d(1:2) = [character(9) :: 'string', 'ncopies']; nd = 2
        case ('achar', 'char'); d(1:2) = [character(9) :: 'i', 'kind']; nd = 2
        case ('iachar', 'ichar'); d(1:2) = [character(9) :: 'c', 'kind']; nd = 2
        case ('new_line'); d(1) = 'a'; nd = 1
        case default; d(1:2) = [character(9) :: 'string_a', 'string_b']; nd = 2
        end select
        actual = 0
        call match_args(n, d(1:nd), actual(1:nd))
        call locate(n)
        if (actual(1) == 0) call error(upper(name)//' requires the '//upper(trim(d(1)))//' argument')
        do i = 1, nd
            if (trim(d(i)) == 'kind' .and. actual(i) /= 0) then
                ! The value of the reference without KIND=, of that kind.
                kk = int(const_int(actual(i)))
                call locate(n)
                if (name == 'achar' .or. name == 'char') then
                    if (kk /= 1) call error('CHARACTER kind '//int_str(int(kk, kind=i8))//' is not supported (use 1)')
                else if (kk /= 1 .and. kk /= 2 .and. kk /= 4 .and. kk /= 8) then
                    call error(kind_message('INTEGER', kk))
                end if
                v = gen_char_intrinsic(without_arg(actual(i)))
                if (name /= 'achar' .and. name /= 'char') v = convert(v, int_type(kk))
                return
            end if
        end do
        if (name == 'len' .and. nodes(actual(1))%kind == N_NAME) then
            ! LEN of an OPTIONAL dummy that is absent: an error (its length is
            ! not that of any actual argument).
            id = lookup(nodes(actual(1))%name)
            if (id > 0) then
                if (syms(id)%pres /= 0) then
                    f = emit(OP_JMPT, 0, syms(id)%pres, 0, 0, 0, at_line, at_col)
                    pc = emit(OP_FAIL_MSG, 0, new_slot(BANK_CHAR, '', .true., sval='OPTIONAL argument "'// &
                                                        syms(id)%name//'" is not present'), 0, 0, 0, at_line, at_col)
                    call patch_target(f, prog%nc + 1)
                end if
            end if
        end if
        ! LEN of an array is the length of its elements.
        if (name == 'len' .and. rank_of(actual(1)) > 0) then
            if (nodes(actual(1))%kind == N_NAME) then
                x = val_t(syms(named(actual(1)))%arr, syms(named(actual(1)))%ty)
            else
                x%slot = section_shape(actual(1))
                if (x%slot /= 0) then
                    x%ty = syms(lookup(nodes(actual(1))%name))%ty
                    ! (A deferred-length element's length is its own: copy.)
                    if (prog%arrays(x%slot)%clen < 0) x = gen_array(actual(1), TY_NONE)
                else
                    x = gen_array(actual(1), TY_NONE)
                end if
            end if
            call locate(n)
            if (x%ty /= TY_STR) call error('the argument of LEN must be CHARACTER, not '//type_name(x%ty))
            v = temp(TY_I4)
            pc = emit(OP_ALEN, v%slot, x%slot, 0, 0, 0, at_line, at_col)
            return
        end if
        if (name == 'len') then
            v = part_len(actual(1))
            if (v%ty /= TY_NONE) return
        end if
        if (.not. is_elemental(name)) then
            do i = 1, nd
                if (actual(i) /= 0) then
                    if (rank_of(actual(i)) > 0) call error_at(actual(i), 'the argument of '//upper(name)// &
                                                              ' must be a scalar')
                end if
            end do
        end if
        x = gen_expr(actual(1))
        call locate(n)
        select case (name)
        case ('achar', 'char')
            if (.not. is_int(x%ty)) call error('the argument of '//upper(name)//' must be INTEGER, not '// &
                                               type_name(x%ty))
            v = temp(TY_STR)
            pc = emit(OP_CFUNC, v%slot, x%slot, 0, merge(CF_ACHAR, CF_CHAR, name == 'achar'), 0, at_line, at_col)
            return
        case ('new_line')
            if (x%ty /= TY_STR) call error('the argument of NEW_LINE must be CHARACTER')
            v = val_t(new_slot(BANK_CHAR, '', .true., sval=achar(10)), TY_STR)
            return
        end select
        if (x%ty /= TY_STR) call error('the '//upper(trim(d(1)))//' argument of '//upper(name)// &
                                       ' must be CHARACTER, not '//type_name(x%ty))
        y = val_t(0, TY_NONE)
        if (nd >= 2 .and. actual(2) /= 0 .and. trim(d(2)) /= 'kind') then
            y = gen_expr(actual(2))
            call locate(n)
        end if
        back = 0
        if (nd >= 3) then
            if (actual(3) /= 0) then
                b = gen_expr(actual(3))
                call locate(n)
                if (.not. is_logical(b%ty)) call error('the BACK argument of '//upper(name)//' must be LOGICAL')
                back = b%slot
            end if
        end if
        select case (name)
        case ('len'); f = CF_LEN
        case ('len_trim'); f = CF_LEN_TRIM
        case ('trim'); f = CF_TRIM
        case ('adjustl'); f = CF_ADJUSTL
        case ('adjustr'); f = CF_ADJUSTR
        case ('index'); f = CF_INDEX
        case ('scan'); f = CF_SCAN
        case ('verify'); f = CF_VERIFY
        case ('repeat'); f = CF_REPEAT
        case ('iachar', 'ichar'); f = CF_IACHAR
        case ('lge'); f = CF_LGE
        case ('lgt'); f = CF_LGT
        case ('lle'); f = CF_LLE
        case default; f = CF_LLT
        end select
        select case (f)
        case (CF_INDEX, CF_SCAN, CF_VERIFY, CF_LGE, CF_LGT, CF_LLE, CF_LLT)
            if (y%ty == TY_NONE) call error(upper(name)//' requires the '//upper(trim(d(2)))//' argument')
            if (y%ty /= TY_STR) call error('the arguments of '//upper(name)//' must be CHARACTER')
        case (CF_REPEAT)
            if (y%ty == TY_NONE) call error('REPEAT requires the NCOPIES argument')
            if (.not. is_int(y%ty)) call error('the NCOPIES argument of REPEAT must be INTEGER')
        end select
        select case (f)
        case (CF_TRIM, CF_ADJUSTL, CF_ADJUSTR, CF_REPEAT); v = temp(TY_STR)
        case (CF_LGE, CF_LGT, CF_LLE, CF_LLT); v = temp(TY_L)
        case default; v = temp(TY_I4)
        end select
        pc = emit(OP_CFUNC, v%slot, x%slot, y%slot, f, back, at_line, at_col)
    contains
        !> LEN of an array element, from the length of the array's elements,
        !> or of a substring, from its bounds: LEN is an inquiry function, so
        !> its argument need not be defined (F2018 16.9.112). TY_NONE for
        !> other arguments.
        recursive function part_len(t) result(r)
            integer, value :: t
            type(val_t) :: r
            integer :: id, lo, hi, c, nm
            type(val_t) :: bl, one, zero
            r = val_t(0, TY_NONE)
            if (nodes(t)%kind == N_SUBSTR) then
                bl = part_len(nodes(t)%a)
                if (bl%ty == TY_NONE) return
                call substring_range_node(nodes(t)%b, lo, hi)
            else if (nodes(t)%kind == N_CALL) then
                id = lookup(nodes(t)%name)
                if (id == 0) return
                if (syms(id)%proc > 0 .or. syms(id)%ty /= TY_STR) return
                if (syms(id)%rank > 0) then
                    ! (A deferred-length component of an array of structures,
                    ! whose elements' lengths differ: from the element.)
                    if (rank_of(t) > 0) return
                    if (prog%arrays(syms(id)%arr)%clen < 0 .and. index(syms(id)%name, '%') > 0) return
                    call locate(t)
                    r = temp(TY_I4)
                    pc = emit(OP_ALEN, r%slot, syms(id)%arr, 0, 0, 0, at_line, at_col)
                    return
                end if
                nm = new_node(N_NAME, nodes(t)%line, nodes(t)%col)
                nodes(nm)%name = nodes(t)%name
                c = new_node(N_CALL, nodes(t)%line, nodes(t)%col)
                nodes(c)%name = 'len'
                call add_kid(c, nm)
                bl = gen_expr(c)
                call substring_range(t, lo, hi)
            else
                return
            end if
            ! max(0, j - i + 1), with i 1 and j the string's length by default
            call locate(t)
            one = constant_int(1_i8, TY_I4)
            zero = constant_int(0_i8, TY_I4)
            if (hi == 0) hi = bl%slot
            if (lo == 0) lo = one%slot
            r = temp(TY_I4)
            pc = emit(OP_ISUB, r%slot, hi, lo, 0, 8, at_line, at_col)
            pc = emit(OP_IADD, r%slot, r%slot, one%slot, 0, 8, at_line, at_col)
            pc = emit(OP_IMAX, r%slot, r%slot, zero%slot, 0, 8, at_line, at_col)
        end function part_len

        !> A copy of reference n without the argument whose value is node a.
        integer function without_arg(a) result(c)
            integer, value :: a
            integer :: j, q
            c = new_node(N_CALL, nodes(n)%line, nodes(n)%col)
            nodes(c)%name = nodes(n)%name
            do j = 1, nkids(n)
                q = kid(n, j)
                if (q == a) cycle
                if (nodes(q)%kind == N_KWARG) then
                    if (nodes(q)%a == a) cycle
                end if
                call add_kid(c, q)
            end do
        end function without_arg
    end function gen_char_intrinsic

    !> Type of an expression without keeping its code (for inquiry functions,
    !> whose argument is not evaluated and may be a variable even in a constant
    !> expression).
    !> The type of expression a, scalar or array, without keeping its code.
    !> STORAGE_SIZE(a [, kind]): the size in bits of an element of a, which is
    !> not evaluated. Derived types are laid out as gfortran lays them out:
    !> components in order, each at a multiple of its alignment, the whole
    !> padded to a multiple of the largest alignment.
    !> SAME_TYPE_AS(a, b) and EXTENDS_TYPE_OF(a, mold): from the dynamic
    !> types of the arguments (F2018 16.9.76, 16.9.165), each a derived
    !> type's number: that of a CLASS(*) value (0 when unallocated, and an
    !> intrinsic type's wrapper), of a CLASS object (its declared type when
    !> it is unallocated or null), or the declared type of a TYPE object.
    module recursive function gen_type_inquiry(n) result(v)
        integer, value :: n
        type(val_t) :: v
        type(val_t) :: ta, tb
        integer :: pc
        character(:), allocatable :: nm
        nm = nodes(n)%name
        call locate(n)
        if (nkids(n) /= 2) call error(upper(nm)//' requires 2 arguments')
        ta = dynamic_type(arg(1))
        tb = dynamic_type(arg(2))
        call locate(n)
        v = temp(TY_L)
        if (nm == 'same_type_as') then
            pc = emit(OP_IEQ, v%slot, ta%slot, tb%slot, 0, 8, at_line, at_col)
        else
            pc = emit(OP_CALL_INTRINSIC, v%slot, ta%slot, tb%slot, S_EXTENDS, 0, at_line, at_col)
        end if
    contains
        integer function arg(i) result(a)
            integer, value :: i
            a = kid(n, i)
            if (nodes(a)%kind == N_KWARG) a = nodes(a)%a
        end function arg

        function dynamic_type(x) result(t)
            integer, value :: x
            type(val_t) :: t
            type(val_t) :: hv, zero, c, cv, dv
            integer :: dt, h, q, jf
            logical :: poly
            call locate(x)
            if (any_array_sym(x) > 0 .or. class_array_dt(x) /= 0) &
                call error_at(x, 'polymorphic array arguments of '//upper(nm)//' are not supported yet')
            t = temp(TY_I8)
            if (is_any_node(x)) then
                hv = gen_expr(x)
                call locate(x)
                cv = constant_int(ANY_SHIFT, TY_I8)
                pc = emit(OP_IDIV, t%slot, hv%slot, cv%slot, 0, 8, at_line, at_col)
                return
            end if
            h = dt_handle(x, dt, poly)
            if (h /= 0 .and. poly) then
                ! The handle's type, or the declared type when it is 0.
                dv = constant_int(int(dt, kind=i8), TY_I8)
                pc = emit(OP_MOVI, t%slot, dv%slot, 0, 0, 0, at_line, at_col)
                hv = gen_expr(h)
                call locate(x)
                zero = constant_int(0_i8, TY_I8)
                c = temp(TY_L)
                pc = emit(OP_INE, c%slot, hv%slot, zero%slot, 0, 8, at_line, at_col)
                jf = emit(OP_JMPF, 0, c%slot, 0, 0, 0, at_line, at_col)
                q = new_node(N_CALL, at_line, at_col)
                nodes(q)%name = tid_name(dt)
                call add_kid(q, h)
                dv = gen_expr(q)
                call locate(x)
                pc = emit(OP_MOVI, t%slot, dv%slot, 0, 0, 0, at_line, at_col)
                call patch_target(jf, prog%nc + 1)
                return
            end if
            if (h == 0) then
                if (.not. is_struct(x, dt)) call error_at(x, 'the arguments of '//upper(nm)// &
                                                          ' must be of an extensible derived type or CLASS(*)')
            end if
            dv = constant_int(int(dt, kind=i8), TY_I8)
            pc = emit(OP_MOVI, t%slot, dv%slot, 0, 0, 0, at_line, at_col)
        end function dynamic_type
    end function gen_type_inquiry

    module recursive function gen_storage_size(n) result(v)
        integer, value :: n
        type(val_t) :: v
        integer :: a, kn, i, k, ty, dt, ln, mul, eight, rt
        integer(i8) :: bytes, align
        a = 0
        kn = 0
        do i = 1, nkids(n)
            k = kid(n, i)
            if (nodes(k)%kind == N_KWARG) then
                select case (nodes(k)%name)
                case ('a'); a = nodes(k)%a
                case ('kind'); kn = nodes(k)%a
                case default; call error_at(k, 'STORAGE_SIZE has no argument '//upper(nodes(k)%name)//'=')
                end select
            else if (i == 1) then
                a = k
            else if (i == 2) then
                kn = k
            else
                call error_at(n, 'STORAGE_SIZE takes 1 or 2 arguments')
            end if
        end do
        if (a == 0) call error_at(n, 'STORAGE_SIZE requires the A argument')
        rt = TY_I4
        if (kn /= 0) then
            select case (int(const_int(kn)))
            case (4); rt = TY_I4
            case (8); rt = TY_I8
            case default; call error_at(kn, 'the KIND of STORAGE_SIZE must be 4 or 8')
            end select
        end if
        call locate(n)
        if (is_any_node(a) .or. any_array_sym(a) > 0) then
            v = any_storage_size(a, rt)
            return
        end if
        if (is_struct(a, dt)) then
            call type_layout(dt, bytes, align)
            v = constant_int(8*bytes, rt)
            return
        end if
        ty = value_type(a)
        if (ty == TY_STR) then
            ! 8 * LEN(a), known only at run time for some lengths.
            ln = new_node(N_CALL, nodes(n)%line, nodes(n)%col)
            nodes(ln)%name = 'len'
            call add_kid(ln, a)
            eight = new_node(N_INT, nodes(n)%line, nodes(n)%col)
            nodes(eight)%name = '8'
            nodes(eight)%ival = 8
            mul = new_node(N_BINARY, nodes(n)%line, nodes(n)%col)
            nodes(mul)%op = OP_MUL
            nodes(mul)%a = eight
            nodes(mul)%b = ln
            v = convert(gen_expr(mul), rt)
            return
        end if
        call scalar_layout(ty, 0, bytes, align)
        v = constant_int(8*bytes, rt)
    end function gen_storage_size

    !> STORAGE_SIZE of CLASS(*) entity a (a scalar, or an array or its element),
    !> of kind rt: that of its dynamic type, found when the program runs.
    function any_storage_size(a, rt) result(v)
        integer, value :: a, rt
        type(val_t) :: v
        type(val_t) :: aval, tid, cv, c, sz, ln, eight
        integer :: ty, dt, pc, jskip, nend, id, hid, j
        integer, allocatable :: ends(:)
        integer(i8) :: bytes, align
        logical :: arr
        allocate (ends(TY_LAST_INTRINSIC + ndtypes))
        id = any_array_sym(a)
        arr = id > 0
        if (arr) then
            tid = any_array_type(id)
        else
            aval = gen_expr(a)
            call locate(a)
            hid = hidden_handle()
            cv = constant_int(ANY_SHIFT, TY_I8)
            tid = temp(TY_I8)
            pc = emit(OP_IDIV, tid%slot, aval%slot, cv%slot, 0, 8, at_line, at_col)
            pc = emit(OP_IMOD, syms(hid)%slot, aval%slot, cv%slot, 0, 8, at_line, at_col)
        end if
        v = temp(rt)
        sz = constant_int(0_i8, rt)
        pc = emit(mov_op(rt), v%slot, sz%slot, 0, 0, 0, at_line, at_col)
        c = temp(TY_L)
        nend = 0
        eight = constant_int(8_i8, rt)
        do ty = TY_I4, TY_LAST_INTRINSIC
            if (ty == TY_DT) cycle
            if (arr) then
                cv = constant_int(int(any_type_code(ty), kind=i8), TY_I8)
            else
                cv = constant_int(int(wrapper(ty), kind=i8), TY_I8)
            end if
            pc = emit(OP_IEQ, c%slot, tid%slot, cv%slot, 0, 0, at_line, at_col)
            jskip = emit(OP_JMPF, 0, c%slot, 0, 0, 0, at_line, at_col)
            if (ty == TY_STR) then
                ! 8 * the length of the value.
                ln = temp(rt)
                if (arr) then
                    pc = emit(OP_ALEN, ln%slot, syms(id)%arr, 0, 0, 0, at_line, at_col)
                else
                    sz = gen_expr(wrapper_value(wrapper(ty), name_node_of(hid)))
                    pc = emit(OP_CFUNC, ln%slot, sz%slot, 0, CF_LEN, 0, at_line, at_col)
                end if
                pc = emit(OP_IMUL, v%slot, ln%slot, eight%slot, 0, kind_of(rt), at_line, at_col)
            else
                call scalar_layout(ty, 0, bytes, align)
                sz = constant_int(8*bytes, rt)
                pc = emit(mov_op(rt), v%slot, sz%slot, 0, 0, 0, at_line, at_col)
            end if
            nend = nend + 1
            ends(nend) = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
            call patch_target(jskip, prog%nc + 1)
        end do
        ! A derived type held by CLASS(*) (for an array, by handles).
        do dt = 1, ndtypes
            if (any(wrapper == dt) .or. dtypes(dt)%heap == 0) cycle
            if (arr) then
                cv = constant_int(int(ANY_ARR_DT + dt, kind=i8), TY_I8)
            else
                cv = constant_int(int(dt, kind=i8), TY_I8)
            end if
            pc = emit(OP_IEQ, c%slot, tid%slot, cv%slot, 0, 0, at_line, at_col)
            jskip = emit(OP_JMPF, 0, c%slot, 0, 0, 0, at_line, at_col)
            if (layout_known(dt)) then
                call type_layout(dt, bytes, align)
                sz = constant_int(8*bytes, rt)
                pc = emit(mov_op(rt), v%slot, sz%slot, 0, 0, 0, at_line, at_col)
            else
                pc = emit(OP_FAIL_MSG, 0, new_slot(BANK_CHAR, '', .true., sval='STORAGE_SIZE of '// &
                          dt_name(dt)//' is not supported yet, since it has ALLOCATABLE or POINTER '// &
                          'components'), 0, 0, 0, at_line, at_col)
            end if
            nend = nend + 1
            ends(nend) = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
            call patch_target(jskip, prog%nc + 1)
        end do
        do j = 1, nend
            call patch_target(ends(j), prog%nc + 1)
        end do
    end function any_storage_size

    !> Whether type_layout can lay out derived type dt (not one with
    !> ALLOCATABLE, POINTER or polymorphic components).
    recursive logical function layout_known(dt) result(yes)
        integer, value :: dt
        integer :: c, m
        yes = .false.
        do c = 1, dtypes(dt)%ncomp
            if (dtypes(dt)%comps(c)%name == '$empty') cycle
            associate (cp => dtypes(dt)%comps(c))
                if (cp%alloc .or. cp%ptr_dt /= 0) return
                do m = cp%leaf0, cp%leaf0 + cp%nleaf - 1
                    if (dtypes(dt)%leaves(m)%alloc .or. dtypes(dt)%leaves(m)%deferred .or. &
                        dtypes(dt)%leaves(m)%pointer .or. dtypes(dt)%leaves(m)%ptr_dt /= 0 .or. &
                        dtypes(dt)%leaves(m)%ragged .or. dtypes(dt)%leaves(m)%pproc /= 0 .or. &
                        dtypes(dt)%leaves(m)%is_class .or. dtypes(dt)%leaves(m)%is_any) return
                end do
                if (cp%dt /= 0) then
                    if (.not. layout_known(cp%dt)) return
                end if
            end associate
        end do
        yes = .true.
    end function layout_known

    !> Size and alignment in bytes of an object of type ty (a CHARACTER of
    !> length clen).
    module subroutine scalar_layout(ty, clen, bytes, align)
        integer, value :: ty, clen
        integer(i8), intent(out) :: bytes, align
        select case (ty)
        case (TY_I4, TY_R4, TY_L); bytes = 4; align = 4
        case (TY_L1, TY_I1); bytes = 1; align = 1
        case (TY_L2, TY_I2); bytes = 2; align = 2
        case (TY_L8); bytes = 8; align = 8
        case (TY_I8, TY_R8); bytes = 8; align = 8
        case (TY_C4); bytes = 8; align = 4
        case (TY_C8); bytes = 16; align = 8
        case (TY_R16); bytes = 16; align = 16
        case (TY_C16); bytes = 32; align = 16
        case (TY_STR); bytes = max(clen, 0); align = 1
        case default
            ! An enumeration type: its INTEGER(4) ordinal.
            if (.not. is_enum(ty)) call error('STORAGE_SIZE of a '//type_name(ty)//' is not supported yet')
            bytes = 4
            align = 4
        end select
    end subroutine scalar_layout

    !> The size in bytes and alignment of derived type dt as gfortran lays it
    !> out (for STORAGE_SIZE and C_SIZEOF): its components in order, each
    !> aligned, the size rounded up to the alignment.
    module recursive subroutine type_layout(dt, bytes, align)
        integer, value :: dt
        integer(i8), intent(out) :: bytes, align
        integer :: c, m
        integer(i8) :: cb, ca, cnt
        bytes = 0
        align = 1
        do c = 1, dtypes(dt)%ncomp
            ! (The placeholder of a type without components takes no storage.)
            if (dtypes(dt)%comps(c)%name == '$empty') cycle
            associate (cp => dtypes(dt)%comps(c))
                if (cp%alloc .or. cp%ptr_dt /= 0) call unsupported()
                do m = cp%leaf0, cp%leaf0 + cp%nleaf - 1
                    if (dtypes(dt)%leaves(m)%alloc .or. dtypes(dt)%leaves(m)%deferred .or. &
                        dtypes(dt)%leaves(m)%pointer .or. dtypes(dt)%leaves(m)%ptr_dt /= 0 .or. &
                        dtypes(dt)%leaves(m)%ragged .or. dtypes(dt)%leaves(m)%pproc /= 0 .or. &
                        dtypes(dt)%leaves(m)%is_class .or. dtypes(dt)%leaves(m)%is_any) call unsupported()
                end do
                if (cp%dt /= 0) then
                    call type_layout(cp%dt, cb, ca)
                else
                    call scalar_layout(dtypes(dt)%leaves(cp%leaf0)%ty, dtypes(dt)%leaves(cp%leaf0)%clen, cb, ca)
                end if
                cnt = 1
                if (cp%rank > 0) cnt = product(cp%ext(1:cp%rank))
                if (ca > 1) bytes = ((bytes + ca - 1)/ca)*ca
                bytes = bytes + cb*cnt
                align = max(align, ca)
            end associate
        end do
        if (align > 1) bytes = ((bytes + align - 1)/align)*align
    contains
        subroutine unsupported()
            call error('STORAGE_SIZE of '//dt_name(dt)//' is not supported yet, since it has ALLOCATABLE or '// &
                       'POINTER components')
        end subroutine unsupported
    end subroutine type_layout

    module recursive integer function value_type(a) result(t)
        integer, value :: a
        integer :: saved
        logical :: saved_mode
        type(val_t) :: v
        if (rank_of(a) == 0) then
            t = arg_type(a)
            return
        end if
        saved = prog%nc
        saved_mode = const_mode
        ! (A variable may be the argument of an inquiry in a constant
        ! expression, kind(x): only its type is used.)
        if (inquired_variable(a)) const_mode = .false.
        v = gen_array(a, TY_NONE)
        call truncate_code(saved)
        const_mode = saved_mode
        t = v%ty
    end function value_type

    !> Whether n is a variable or a part of one (not a function reference),
    !> or an operation on such and on constants, kind(x + y): only its type
    !> is used, as gfortran and ifx accept in a constant expression (the
    !> backend writes gfortran's COMPLEX(X, Y) so).
    recursive logical function inquired_variable(n) result(yes)
        integer, value :: n
        integer :: id
        yes = .false.
        select case (nodes(n)%kind)
        case (N_NAME, N_CALL, N_COMPONENT, N_SUBSTR)
            id = lookup(base_name(n))
            if (id == 0) return
            yes = syms(id)%proc == 0 .and. .not. syms(id)%is_type
        case (N_BINARY)
            if (nodes(n)%op == OP_DEFINED) return
            yes = (inquired_variable(nodes(n)%a) .or. constant_leaf(nodes(n)%a)) .and. &
                  (inquired_variable(nodes(n)%b) .or. constant_leaf(nodes(n)%b)) .and. &
                  (inquired_variable(nodes(n)%a) .or. inquired_variable(nodes(n)%b))
        case (N_UNARY)
            if (nodes(n)%op == OP_DEFINED) return
            yes = inquired_variable(nodes(n)%a)
        end select
    contains
        !> Whether x is a literal constant.
        logical function constant_leaf(x)
            integer, value :: x
            constant_leaf = nodes(x)%kind == N_INT .or. nodes(x)%kind == N_REAL .or. nodes(x)%kind == N_STR .or. &
                            nodes(x)%kind == N_LOGIC
        end function constant_leaf
    end function inquired_variable

    module integer function arg_type(a) result(t)
        integer, value :: a
        integer :: saved, id
        logical :: saved_mode
        type(val_t) :: v
        if (nodes(a)%kind == N_NAME) then
            if (const_mode .and. lookup(nodes(a)%name) == 0 .and. .not. scopes(cur_scope)%implicit_none) then
                ! (A variable not declared yet, of its implicit type, as
                ! character(kind=kind(r8)/4) in a declaration.)
                t = implicit_type(nodes(a)%name)
                return
            end if
            id = variable(nodes(a)%name)
            t = syms(id)%ty
            return
        end if
        saved = prog%nc
        saved_mode = const_mode
        if (inquired_variable(a)) const_mode = .false.
        v = gen_expr(a)
        call truncate_code(saved)
        const_mode = saved_mode
        t = v%ty
    end function arg_type

    !> The value of numeric inquiry function name (KIND, HUGE, TINY, EPSILON,
    !> DIGITS, PRECISION, RANGE, RADIX, MAXEXPONENT, MINEXPONENT, BIT_SIZE, ...)
    !> for type t, as a constant.
    module recursive function inquiry(name, t) result(v)
        character(*), intent(in) :: name
        integer, value :: t
        type(val_t) :: v
        if (name == 'kind') then
            if (t == TY_STR) then
                v = constant_int(1_i8, TY_I4)
            else
                v = constant_int(int(kind_of(t), kind=i8), TY_I4)
            end if
            return
        end if
        if (.not. is_numeric(t)) call error('the argument of '//upper(name)//' must be numeric')
        if (is_complex(t)) then
            if (name /= 'precision' .and. name /= 'range' .and. name /= 'radix') &
                call error('the argument of '//upper(name)//' cannot be COMPLEX')
            v = inquiry(name, real_type(kind_of(t)))
            return
        end if
        if (t == TY_R16) then
            ! (The host's real(16), so gfortran's model.)
            select case (name)
            case ('huge'); v = constant_quad(huge(1.0_qp))
            case ('tiny'); v = constant_quad(tiny(1.0_qp))
            case ('epsilon'); v = constant_quad(epsilon(1.0_qp))
            case ('digits'); v = constant_int(int(digits(1.0_qp), kind=i8), TY_I4)
            case ('precision'); v = constant_int(int(precision(1.0_qp), kind=i8), TY_I4)
            case ('range'); v = constant_int(int(range(1.0_qp), kind=i8), TY_I4)
            case ('radix'); v = constant_int(2_i8, TY_I4)
            case ('maxexponent'); v = constant_int(int(maxexponent(1.0_qp), kind=i8), TY_I4)
            case ('minexponent'); v = constant_int(int(minexponent(1.0_qp), kind=i8), TY_I4)
            case default; call error('the argument of BIT_SIZE must be INTEGER')
            end select
            return
        end if
        select case (name)
        case ('huge')
            select case (t)
            case (TY_I4); v = constant_int(int(huge(1_i4), kind=i8), TY_I4)
            case (TY_I8); v = constant_int(huge(1_i8), TY_I8)
            case (TY_I1, TY_I2); v = constant_int(maskr(8*kind_of(t) - 1, kind=i8), t)
            case (TY_R4); v = constant_real(real(huge(1.0_sp), kind=dp), TY_R4)
            case default; v = constant_real(huge(1.0_dp), TY_R8)
            end select
        case ('tiny', 'epsilon')
            if (.not. is_real(t)) call error('the argument of '//upper(name)//' must be REAL')
            if (name == 'tiny') then
                v = constant_real(merge(real(tiny(1.0_sp), kind=dp), tiny(1.0_dp), t == TY_R4), t)
            else
                v = constant_real(merge(real(epsilon(1.0_sp), kind=dp), epsilon(1.0_dp), t == TY_R4), t)
            end if
        case ('digits')
            select case (t)
            case (TY_I4); v = constant_int(int(digits(1_i4), kind=i8), TY_I4)
            case (TY_I8); v = constant_int(int(digits(1_i8), kind=i8), TY_I4)
            case (TY_I1, TY_I2); v = constant_int(int(8*kind_of(t) - 1, kind=i8), TY_I4)
            case (TY_R4); v = constant_int(int(digits(1.0_sp), kind=i8), TY_I4)
            case default; v = constant_int(int(digits(1.0_dp), kind=i8), TY_I4)
            end select
        case ('precision')
            if (.not. is_real(t)) call error('the argument of PRECISION must be REAL')
            v = constant_int(merge(int(precision(1.0_sp), kind=i8), int(precision(1.0_dp), kind=i8), t == TY_R4), TY_I4)
        case ('range')
            select case (t)
            case (TY_I4); v = constant_int(int(range(1_i4), kind=i8), TY_I4)
            case (TY_I8); v = constant_int(int(range(1_i8), kind=i8), TY_I4)
            case (TY_I1); v = constant_int(2_i8, TY_I4)
            case (TY_I2); v = constant_int(4_i8, TY_I4)
            case (TY_R4); v = constant_int(int(range(1.0_sp), kind=i8), TY_I4)
            case default; v = constant_int(int(range(1.0_dp), kind=i8), TY_I4)
            end select
        case ('radix')
            v = constant_int(2_i8, TY_I4)
        case ('maxexponent', 'minexponent')
            if (.not. is_real(t)) call error('the argument of '//upper(name)//' must be REAL')
            if (name == 'maxexponent') then
                v = constant_int(merge(int(maxexponent(1.0_sp), kind=i8), int(maxexponent(1.0_dp), kind=i8), t == TY_R4), TY_I4)
            else
                v = constant_int(merge(int(minexponent(1.0_sp), kind=i8), int(minexponent(1.0_dp), kind=i8), t == TY_R4), TY_I4)
            end if
        case default
            if (.not. is_int(t)) call error('the argument of BIT_SIZE must be INTEGER')
            v = constant_int(int(8*kind_of(t), kind=i8), int_type(kind_of(t)))
        end select
    end function inquiry

    ! ------------------------------------------------------------ enumeration types
    !> name(i) for enumeration type eid: the enumerator with ordinal i,
    !> checked when the program runs (or when it is compiled, if constant).
    module recursive function gen_enum_ctor(n, eid) result(v)
        integer, value :: n, eid
        type(val_t) :: v
        type(val_t) :: x
        integer :: a, pc
        call locate(n)
        if (enums(eid)%opaque) call error(enums(eid)%name//' has no public constructor; its values are '// &
                                          'the named constants of IEEE_ARITHMETIC')
        if (nkids(n) /= 1) call error_at(n, 'the enumeration constructor '//enums(eid)%name// &
                                         '(i) takes one INTEGER ordinal')
        a = kid(n, 1)
        if (nodes(a)%kind == N_KWARG .or. nodes(a)%kind == N_RANGE) &
            call error_at(a, 'the enumeration constructor '//enums(eid)%name//'(i) takes one INTEGER ordinal')
        if (rank_of(a) > 0) call error_at(a, 'the ordinal of an enumeration constructor must be a scalar')
        x = gen_expr(a)
        call locate(n)
        if (.not. is_int(x%ty)) call error('the ordinal of '//enums(eid)%name//'(i) must be INTEGER, not '// &
                                           type_name(x%ty))
        v = temp(TY_ENUM0 + eid)
        pc = emit(OP_CALL_INTRINSIC, v%slot, x%slot, 0, S_ENUM_MAKE, enums(eid)%n, at_line, at_col)
    end function gen_enum_ctor

    !> NEXT(A [, STAT]) and PREVIOUS(A [, STAT]) (F2023): the adjacent
    !> enumerator. At the last (first) one the result is A and STAT is 1, or,
    !> without STAT, the program stops with an error; STAT is 0 otherwise.
    module recursive function gen_enum_step(n) result(v)
        integer, value :: n
        type(val_t) :: v
        type(val_t) :: x
        integer :: i, a, stat, k, pc, hid, hn, slot, t
        a = 0
        stat = 0
        do i = 1, nkids(n)
            k = kid(n, i)
            if (nodes(k)%kind == N_KWARG) then
                select case (nodes(k)%name)
                case ('a'); a = nodes(k)%a
                case ('stat'); stat = nodes(k)%a
                case default
                    call error_at(k, upper(nodes(n)%name)//' has no argument '//upper(nodes(k)%name)//'=')
                end select
            else if (i == 1 .and. a == 0) then
                a = k
            else if (i == 2 .and. stat == 0) then
                stat = k
            else
                call error_at(k, 'too many arguments for '//upper(nodes(n)%name))
            end if
        end do
        call locate(n)
        if (a == 0) call error(upper(nodes(n)%name)//' requires the argument A')
        x = gen_expr(a)
        call locate(n)
        if (.not. is_enum(x%ty)) call error('the argument of '//upper(nodes(n)%name)// &
                                            ' must be of an enumeration type, not '//type_name(x%ty))
        call check_opaque(x%ty, 'an argument of '//upper(nodes(n)%name))
        slot = 0
        if (stat /= 0) then
            if (rank_of(stat) > 0) call error_at(stat, 'an array STAT for '//upper(nodes(n)%name)// &
                                                 ' is not supported yet')
            t = arg_type(stat)
            call locate(n)
            if (.not. is_int(t)) call error_at(stat, 'the STAT argument of '//upper(nodes(n)%name)// &
                                               ' must be an INTEGER variable')
            nhidden = nhidden + 1
            hid = add_symbol('$st'//int_str(int(nhidden, kind=i8)), TY_I4, new_slot(BANK_INT, '', .false.), .false.)
            slot = syms(hid)%slot
        end if
        v = temp(x%ty)
        pc = emit(OP_CALL_INTRINSIC, v%slot, x%slot, slot, &
                  merge(S_ENUM_NEXT, S_ENUM_PREV, nodes(n)%name == 'next'), enums(x%ty - TY_ENUM0)%n, at_line, at_col)
        if (stat /= 0) then
            hn = new_node(N_NAME, nodes(stat)%line, nodes(stat)%col)
            nodes(hn)%name = syms(hid)%name
            call emit_assignment(stat, hn)
            call locate(n)
        end if
    end function gen_enum_step

    ! ------------------------------------------------------------ IS_CONTIGUOUS
    !> As gfortran answers it: an expression, a vector-subscripted section, a
    !> CONTIGUOUS object, or a section that is "simply contiguous" (strides of
    !> 1, and after the first partial dimension only single elements) of an
    !> array that is, is contiguous. Otherwise memory strides are checked at
    !> run time; they differ from the dense ones only for an assumed-shape
    !> dummy whose actual argument was a section.
    module recursive function gen_is_contiguous(n) result(v)
        integer, value :: n
        type(val_t) :: v
        type(subs_t) :: ss
        integer :: a, id, pc, dm, sub, first_partial
        logical :: simple
        if (nkids(n) /= 1) call error('IS_CONTIGUOUS requires 1 argument')
        a = kid(n, 1)
        if (nodes(a)%kind == N_KWARG) then
            if (nodes(a)%name /= 'array') call error_at(a, 'IS_CONTIGUOUS has no argument '// &
                                                        upper(nodes(a)%name)//'=')
            a = nodes(a)%a
        end if
        if (rank_of(a) == 0) call error_at(a, 'the argument of IS_CONTIGUOUS must be an array')
        v%ty = TY_L
        if (nodes(n)%ival == IS_CONTIG_NO) then
            v%slot = new_slot(BANK_LOGICAL, '', .true., lval=.false.)
            return
        end if
        id = 0
        if (nodes(a)%kind == N_NAME .or. nodes(a)%kind == N_CALL) then
            id = lookup(nodes(a)%name)
            if (id > 0) then
                if (syms(id)%proc > 0 .or. syms(id)%is_type) id = 0
            end if
            if (id > 0) then
                if (syms(id)%ty == TY_DT) then
                    if (syms(id)%arr == 0) id = proxy_leaf(id)
                end if
            end if
        end if
        if (id == 0) then
            ! An expression: its value is a new array.
            v%slot = new_slot(BANK_LOGICAL, '', .true., lval=.true.)
            return
        end if
        if (nodes(a)%kind == N_NAME) then
            if (syms(id)%contiguous .or. .not. syms(id)%assumed_shape) then
                v%slot = new_slot(BANK_LOGICAL, '', .true., lval=.true.)
            else
                v%slot = new_slot(BANK_LOGICAL, '', .false.)
                pc = emit(OP_CALL_INTRINSIC, v%slot, syms(id)%arr, 0, S_CONTIG_ARR, 0, at_line, at_col)
            end if
            return
        end if
        ! A section: simply contiguous?
        simple = syms(id)%contiguous .or. .not. (syms(id)%assumed_shape .or. syms(id)%is_pointer)
        first_partial = 0
        do dm = 1, nkids(a)
            sub = kid(a, dm)
            if (nodes(sub)%kind /= N_RANGE) then
                if (rank_of(sub) > 0) then
                    ! A vector subscript: not contiguous (as gfortran answers,
                    ! even for consecutive subscripts).
                    v%slot = new_slot(BANK_LOGICAL, '', .true., lval=.false.)
                    return
                end if
                ! A scalar subscript: one element of this dimension.
                if (first_partial == 0) first_partial = dm
                cycle
            end if
            if (nodes(sub)%c /= 0) then
                if (.not. is_const_scalar(nodes(sub)%c)) then
                    simple = .false.
                else if (const_int(nodes(sub)%c) /= 1) then
                    simple = .false.
                end if
            end if
            if (first_partial == 0) then
                if (nodes(sub)%a /= 0 .or. nodes(sub)%b /= 0) first_partial = dm
            else if (.not. single_element(sub)) then
                simple = .false.
            end if
        end do
        call locate(n)
        if (simple) then
            v%slot = new_slot(BANK_LOGICAL, '', .true., lval=.true.)
            return
        end if
        ss = eval_subscripts(a, id)
        call locate(n)
        call emit_section(syms(id)%arr, ss)
        v%slot = new_slot(BANK_LOGICAL, '', .false.)
        pc = emit(OP_CALL_INTRINSIC, v%slot, 0, 0, S_CONTIG_SEC, 0, at_line, at_col)
    contains
        !> `lo`:hi with constant bounds that are equal.
        logical function single_element(r) result(yes)
            integer, value :: r
            yes = .false.
            if (nodes(r)%a == 0 .or. nodes(r)%b == 0) return
            if (.not. (const_tree(nodes(r)%a) .and. const_tree(nodes(r)%b))) return
            yes = const_int(nodes(r)%a) == const_int(nodes(r)%b)
            call locate(n)
        end function single_element

        !> An INTEGER expression of literals and named constants.
        recursive logical function const_tree(e) result(yes)
            integer, value :: e
            select case (nodes(e)%kind)
            case (N_BINARY)
                yes = const_tree(nodes(e)%a) .and. const_tree(nodes(e)%b)
            case default
                yes = is_const_scalar(e)
            end select
        end function const_tree
    end function gen_is_contiguous

    ! ------------------------------------------------------------ BOZ literal constants
    !> The value of BOZ literal constant n as an INTEGER of kind k: its low 8*k
    !> bits, as a two's complement number.
    module integer(i8) function boz_int(n, k) result(value)
        integer, value :: n, k
        value = boz_bits(n)
        if (k == 4) then
            value = iand(value, int(z'FFFFFFFF', kind=i8))
            if (btest(value, 31)) value = ior(value, not(int(z'FFFFFFFF', kind=i8)))
        end if
    end function boz_int

    !> The value of BOZ literal constant n as a REAL of kind k: its low 8*k bits.
    module real(dp) function boz_real(n, k) result(value)
        integer, value :: n, k
        integer(i8) :: bits
        bits = boz_bits(n)
        if (k == 4) then
            value = real(transfer(int(boz_int(n, 4), kind=i4), 1.0_sp), kind=dp)
        else
            value = transfer(bits, 1.0_dp)
        end if
    end function boz_real

    !> The order of BOZ literal constants a and b as unsigned numbers of 128 bits
    !> (gfortran's largest INTEGER kind): -1, 0 or 1.
    module integer function boz_compare(a, b) result(c)
        integer, value :: a, b
        character(:), allocatable :: x, y
        x = boz_binary(a)
        y = boz_binary(b)
        if (len(x) /= len(y)) then
            c = merge(-1, 1, len(x) < len(y))
        else if (x == y) then
            c = 0
        else
            c = merge(-1, 1, llt(x, y))
        end if
    end function boz_compare

    !> The bits of BOZ literal constant n as a string of 0s and 1s, at most 128
    !> of them, without leading zeros.
    function boz_binary(n) result(bits)
        integer, value :: n
        character(:), allocatable :: bits, text
        integer :: i, d, width, b
        text = nodes(n)%name
        select case (text(1:1))
        case ('b'); width = 1
        case ('o'); width = 3
        case default; width = 4
        end select
        bits = ''
        do i = 2, len(text)
            d = index('0123456789abcdef', text(i:i)) - 1
            do b = width - 1, 0, -1
                bits = bits//merge('1', '0', btest(d, b))
            end do
        end do
        if (len(bits) > 128) bits = bits(len(bits) - 127:)
        i = verify(bits, '0')
        if (i == 0) then
            bits = ''
        else
            bits = bits(i:)
        end if
    end function boz_binary

    !> The low 64 bits of BOZ literal constant n.
    integer(i8) function boz_bits(n) result(value)
        integer, value :: n
        character(:), allocatable :: text
        integer :: i, width
        text = nodes(n)%name
        select case (text(1:1))
        case ('b'); width = 1
        case ('o'); width = 3
        case default; width = 4
        end select
        value = 0
        do i = 2, len(text)
            value = ior(shiftl(value, width), int(index('0123456789abcdef', text(i:i)) - 1, kind=i8))
        end do
    end function boz_bits

    !> The INTEGER type a KIND= argument k of an inquiry or location function
    !> (SHAPE, LBOUND, COUNT, MAXLOC, ...) gives its result: k must be a
    !> constant INTEGER kind.
    integer function kind_arg_type(k) result(ty)
        integer, value :: k
        integer :: h
        h = int(const_int(k))
        call locate(k)
        if (h /= 1 .and. h /= 2 .and. h /= 4 .and. h /= 8) call error(kind_message('INTEGER', h))
        ty = int_type(h)
    end function kind_arg_type

    !> The position of the argument named kw of elemental intrinsic name
    !> (call n), by the standard's argument names, or 0 if not known here.
    integer function keyword_position(name, kw, n) result(k)
        character(*), intent(in) :: name, kw
        integer, value :: n
        integer :: i, j
        character(:), allocatable :: names
        k = 0
        select case (name)
        case ('max', 'min')
            ! A1, A2, A3, ...
            if (len(kw) >= 2 .and. kw(1:1) == 'a' .and. verify(kw(2:), '0123456789') == 0) &
                read (kw(2:), *) k
            if (k > 16) k = 0
            return
        case ('atan', 'atand', 'atanpi')
            ! ATAN(X) or ATAN(Y, X).
            if (kw == 'y') k = 1
            if (kw == 'x') then
                k = 1
                do j = 1, nkids(n)
                    if (nodes(kid(n, j))%kind == N_KWARG) then
                        if (nodes(kid(n, j))%name == 'y') k = 2
                    end if
                end do
            end if
            return
        case ('sqrt', 'exp', 'log', 'log10', 'sin', 'cos', 'tan', 'asin', 'acos', 'sinh', 'cosh', 'tanh', &
              'asinh', 'acosh', 'atanh', 'erf', 'erfc', 'erfc_scaled', 'gamma', 'log_gamma', 'bessel_j0', &
              'bessel_j1', 'bessel_y0', 'bessel_y1', 'sind', 'cosd', 'tand', 'asind', 'acosd', 'sinpi', &
              'cospi', 'tanpi', 'asinpi', 'acospi', 'fraction', 'exponent', 'spacing', 'rrspacing', 'epsilon', &
              'huge', 'tiny', 'digits', 'precision', 'range', 'radix', 'minexponent', 'maxexponent')
            names = 'x'
        case ('atan2', 'atan2d', 'atan2pi'); names = 'y x'
        case ('hypot', 'dim', 'dprod'); names = 'x y'
        case ('set_exponent', 'scale'); names = 'x i'
        case ('nearest'); names = 'x s'
        case ('bessel_jn', 'bessel_yn'); names = 'n x'
        case ('cmplx'); names = 'x y'
        case ('aimag', 'conjg'); names = 'z'
        case ('abs', 'int', 'nint', 'real', 'aint', 'anint', 'ceiling', 'floor', 'dble', 'sngl'); names = 'a'
        case ('sign'); names = 'a b'
        case ('mod', 'modulo'); names = 'a p'
        case ('char', 'achar', 'not', 'bit_size'); names = 'i'
        case ('ichar', 'iachar'); names = 'c'
        case ('len', 'len_trim', 'trim', 'adjustl', 'adjustr'); names = 'string'
        case ('index'); names = 'string substring back'
        case ('scan', 'verify'); names = 'string set back'
        case ('repeat'); names = 'string ncopies'
        case ('btest', 'ibset', 'ibclr'); names = 'i pos'
        case ('iand', 'ior', 'ieor'); names = 'i j'
        case ('ishft'); names = 'i shift'
        case ('ibits'); names = 'i pos len'
        case default
            return
        end select
        names = ' '//names//' '
        j = index(names, ' '//kw//' ')
        if (j == 0) return
        ! (Its position: the blanks up to it.)
        k = count([(names(i:i) == ' ', i = 1, j)])
    end function keyword_position

end submodule sf_compiler_intrinsics
