! SPDX-License-Identifier: MIT
!> Part of the compiler (see sf_compiler.f90): the intrinsic module
!> IEEE_ARITHMETIC (Fortran 2003, with the functions added in Fortran 2018).
!>
!> The module is a scope created on first USE. Its procedures are symbols
!> marked with their number in IEEE_NAMES; a call through any local name
!> (after ONLY or a rename) is rewritten to the hidden name '$ieee_...', which
!> the compiler handles as an intrinsic. IEEE_CLASS_TYPE and IEEE_ROUND_TYPE
!> are opaque enumeration types: their values can be assigned and compared
!> with == and /=, nothing else. The VM computes the values with the host's
!> IEEE_ARITHMETIC, so they are gfortran's.
submodule (sf_compiler) sf_compiler_ieee
    implicit none

    character(len=*), parameter :: IEEE_NAMES(*) = [character(len=32) :: &
        'ieee_is_nan', 'ieee_is_finite', 'ieee_is_negative', 'ieee_is_normal', 'ieee_signbit', &
        'ieee_unordered', 'ieee_class', 'ieee_value', 'ieee_copy_sign', 'ieee_next_after', &
        'ieee_logb', 'ieee_scalb', 'ieee_rem', 'ieee_rint', 'ieee_fma', &
        'ieee_max_num', 'ieee_min_num', 'ieee_max_num_mag', 'ieee_min_num_mag', &
        'ieee_max', 'ieee_min', 'ieee_max_mag', 'ieee_min_mag', &
        'ieee_quiet_eq', 'ieee_quiet_ne', 'ieee_quiet_lt', 'ieee_quiet_le', 'ieee_quiet_gt', 'ieee_quiet_ge', &
        'ieee_signaling_eq', 'ieee_signaling_ne', 'ieee_signaling_lt', 'ieee_signaling_le', &
        'ieee_signaling_gt', 'ieee_signaling_ge', &
        'ieee_support_datatype', 'ieee_support_denormal', 'ieee_support_subnormal', 'ieee_support_divide', &
        'ieee_support_inf', 'ieee_support_io', 'ieee_support_nan', 'ieee_support_rounding', &
        'ieee_support_sqrt', 'ieee_support_standard', 'ieee_support_underflow_control', &
        'ieee_selected_real_kind', &
        ! Not supported yet: rounding and underflow modes, and IEEE_EXCEPTIONS.
        'ieee_get_rounding_mode', 'ieee_set_rounding_mode', 'ieee_get_underflow_mode', &
        'ieee_set_underflow_mode', 'ieee_get_flag', 'ieee_set_flag', 'ieee_get_halting_mode', &
        'ieee_set_halting_mode', 'ieee_get_status', 'ieee_set_status', 'ieee_get_modes', 'ieee_set_modes', &
        'ieee_support_flag', 'ieee_support_halting', &
        'operator(==)', 'operator(/=)']
    !> The first name that is not supported yet.
    integer, parameter :: IEEE_FIRST_UNSUPPORTED = findloc(IEEE_NAMES, 'ieee_get_rounding_mode', dim=1)
    !> Enumerators of IEEE_CLASS_TYPE (ordinals 1 to 11; the SUBNORMAL names
    !> of Fortran 2018 are the DENORMAL ones) and of IEEE_ROUND_TYPE (1 to 6).
    character(len=*), parameter :: CLASS_NAMES(*) = [character(len=24) :: &
        'ieee_signaling_nan', 'ieee_quiet_nan', 'ieee_negative_inf', 'ieee_negative_normal', &
        'ieee_negative_denormal', 'ieee_negative_zero', 'ieee_positive_zero', 'ieee_positive_denormal', &
        'ieee_positive_normal', 'ieee_positive_inf', 'ieee_other_value']
    character(len=*), parameter :: ROUND_NAMES(*) = [character(len=16) :: &
        'ieee_nearest', 'ieee_to_zero', 'ieee_up', 'ieee_down', 'ieee_away', 'ieee_other']
    integer, parameter :: ROUND_AWAY = 5
    integer :: class_eid = 0, round_eid = 0

contains

    !> The intrinsic module IEEE_ARITHMETIC, created on first use.
    module integer function intrinsic_ieee() result(sc)
        integer :: saved, k, sid
        if (ieee_scope == 0) then
            saved = cur_scope
            ieee_scope = push_scope(0)
            cur_scope = ieee_scope
            class_eid = opaque_type('ieee_class_type', CLASS_NAMES)
            sid = enumerator('ieee_negative_subnormal', class_eid, 5)
            sid = enumerator('ieee_positive_subnormal', class_eid, 8)
            round_eid = opaque_type('ieee_round_type', ROUND_NAMES)
            do k = 1, size(IEEE_NAMES)
                sid = add_symbol(trim(IEEE_NAMES(k)), TY_NONE, 0, .false.)
                syms(sid)%ieee = k
            end do
            cur_scope = saved
        end if
        sc = ieee_scope
    contains
        integer function opaque_type(name, values) result(eid)
            character(*), intent(in) :: name, values(:)
            integer :: j, id
            eid = add_opaque_type(name)
            enums(eid)%n = size(values)
            do j = 1, size(values)
                id = enumerator(trim(values(j)), eid, j)
            end do
        end function opaque_type

        integer function enumerator(name, eid, ordinal) result(id)
            character(*), intent(in) :: name
            integer, value :: eid, ordinal
            id = add_symbol(name, TY_ENUM0 + eid, new_slot(BANK_INT, name, .true., ival=int(ordinal, kind=i8)), .true.)
        end function enumerator
    end function intrinsic_ieee

    !> A new opaque type, name, in the current scope (of an intrinsic
    !> module): its values can be assigned (and, unless it is a C pointer
    !> type, compared with == and /=).
    module integer function add_opaque_type(name) result(eid)
        character(*), intent(in) :: name
        type(enum_t), allocatable :: tmp(:)
        integer :: id
        if (.not. allocated(enums)) allocate (enums(8))
        if (nenums == size(enums)) then
            allocate (tmp(2*nenums))
            tmp(1:nenums) = enums(1:nenums)
            call move_alloc(tmp, enums)
        end if
        nenums = nenums + 1
        eid = nenums
        enums(eid)%name = name
        enums(eid)%n = 0
        enums(eid)%opaque = .true.
        id = add_symbol(name, TY_NONE, 0, .false.)
        syms(id)%enum = eid
    end function add_opaque_type

    !> Reference n of PROCEDURE_NAME, SOURCE_FILE or SOURCE_LINE (which, an
    !> ENV_ code) rewritten as its value (sf_source_info).
    subroutine env_source_ref(n, which)
        integer, value :: n, which
        character(:), allocatable :: short, full, msg
        integer :: line, ctx, unit, s1, s0, m, ln
        logical :: known, value
        ! (For a node made while compiling, as from a statement function:
        ! the procedure being compiled, or the main program.)
        unit = 0
        if (cur_proc > 0) then
            unit = procs(cur_proc)%node
        else if (root_node > 0) then
            do line = 1, nkids(root_node)
                if (nodes(kid(root_node, line))%kind == N_PROGRAM) unit = kid(root_node, line)
            end do
        end if
        call source_ref(n, which, unit, short, full, line, ctx, known, value, msg)
        if (len(msg) > 0) call error_at(n, msg)
        if (known) then
            if (value) then
                call source_literal(n, which, full, line)
            else
                call source_literal(n, which, short, line)
            end if
            return
        end if
        ln = max(len(short), len(full))
        s1 = new_node(N_STR, nodes(n)%line, nodes(n)%col)
        nodes(s1)%name = full//repeat(' ', ln - len(full))
        s0 = new_node(N_STR, nodes(n)%line, nodes(n)%col)
        nodes(s0)%name = short//repeat(' ', ln - len(short))
        m = new_node(N_CALL, nodes(n)%line, nodes(n)%col)
        nodes(m)%name = 'merge'
        call add_kid(m, s1)
        call add_kid(m, s0)
        call add_kid(m, ctx)
        nodes(n)%name = 'trim'
        nodes(n)%kids = [m]
        nodes(n)%nk = 1
    end subroutine env_source_ref

    !> A call of an IEEE_ARITHMETIC procedure, by whatever local name: its
    !> hidden name, '$ieee_...'.
    module subroutine ieee_resolve(n)
        integer, value :: n
        integer :: id
        if ((ieee_scope == 0 .and. cbind_scope == 0 .and. env_scope == 0) .or. n == 0) return
        if (nodes(n)%kind == N_CALL_STMT) then
            if (nodes(n)%a /= 0) return
        else if (nodes(n)%kind /= N_CALL) then
            return
        end if
        if (len(nodes(n)%name) == 0) return
        if (nodes(n)%name(1:1) == '$') return
        id = lookup(nodes(n)%name)
        if (id == 0) return
        if (syms(id)%ieee == -100 .or. syms(id)%ieee == -101) then
            ! ISO_FORTRAN_ENV: COMPILER_VERSION or COMPILER_OPTIONS.
            nodes(n)%name = trim(merge('$compiler_version', '$compiler_options', syms(id)%ieee == -100))
            return
        end if
        if (syms(id)%ieee <= -102 .and. syms(id)%ieee >= -104) then
            ! ISO_FORTRAN_ENV (F2028): PROCEDURE_NAME, SOURCE_FILE or
            ! SOURCE_LINE, a literal (trim(merge(full, short, context)) for
            ! a CONTEXT known only at run time).
            call env_source_ref(n, -101 - syms(id)%ieee)
            return
        end if
        if (syms(id)%ieee < 0) then
            ! ISO_C_BINDING: C_SIZEOF, C_LOC, C_F_POINTER, ...
            if (-syms(id)%ieee == findloc(CBIND_NAMES, 'c_f_strpointer', dim=1)) &
                call error_at(n, c_pointer_message(-syms(id)%ieee))
            nodes(n)%name = '$'//trim(CBIND_NAMES(-syms(id)%ieee))
            return
        end if
        if (syms(id)%ieee <= 0) return
        nodes(n)%name = '$'//trim(IEEE_NAMES(syms(id)%ieee))
    end subroutine ieee_resolve

    !> C_LOC(X), C_ASSOCIATED(C_PTR_1 [, C_PTR_2]) and C_FUNLOC(X) (n, the
    !> call by its hidden name). A C pointer is the address of a slot or an
    !> array element in sfort's own storage (S_CLOC_SLOT, S_CLOC_ELEM), so it
    !> can only point to sfort's variables; a C function pointer is the
    !> procedure's number, as a procedure pointer's value is.
    module recursive function gen_c_pointer_fn(n) result(v)
        integer, value :: n
        type(val_t) :: v
        character(:), allocatable :: uname
        integer :: x, y, id, pid, pc, jump, w
        type(val_t) :: cx, cy, z
        uname = upper(nodes(n)%name(2:))
        call locate(n)
        select case (nodes(n)%name)
        case ('$c_loc')
            call c_args(n, uname, ['x'], 1, x)
            v = c_address(x, uname)
        case ('loc')
            ! (gfortran's LOC(X): an address as an INTEGER(8).)
            call c_args(n, 'LOC', ['x'], 1, x)
            v = c_address(x, 'LOC', .true.)
        case ('$c_associated')
            call c_args(n, uname, ['c_ptr_1', 'c_ptr_2'], 1, x, y)
            cx = gen_expr(x)
            call locate(x)
            if (.not. c_pointer_type(cx%ty)) &
                call error('the C_PTR_1 argument of C_ASSOCIATED must be TYPE(c_ptr) or TYPE(c_funptr), not '// &
                           type_name(cx%ty))
            z = constant_int(0_i8, TY_I8)
            v = temp(TY_L)
            pc = emit(compare_op(OP_NE, .true.), v%slot, cx%slot, z%slot, 0, 0, at_line, at_col)
            if (y /= 0) then
                cy = gen_expr(y)
                call locate(y)
                if (cy%ty /= cx%ty) call error('the C_PTR_2 argument of C_ASSOCIATED must be '// &
                                               type_name(cx%ty)//', as C_PTR_1 is, not '//type_name(cy%ty))
                ! (Associated, and with the same target.)
                jump = emit(OP_JMPF, 0, v%slot, 0, 0, 0, at_line, at_col)
                pc = emit(compare_op(OP_EQ, .true.), v%slot, cx%slot, cy%slot, 0, 0, at_line, at_col)
                call patch_target(jump, prog%nc + 1)
            end if
        case ('$c_funloc')
            call c_args(n, uname, ['x'], 1, x)
            id = 0
            if (nodes(x)%kind == N_NAME) id = lookup(nodes(x)%name)
            pid = 0
            if (id > 0) pid = syms(id)%proc
            if (pid == 0) call error_at(x, 'the argument of C_FUNLOC must be a procedure')
            w = proc_value(x, pid, 'the argument of C_FUNLOC')
            cx = gen_expr(w)
            call locate(n)
            v = temp(TY_ENUM0 + cfunptr_eid)
            pc = emit(OP_MOVI, v%slot, cx%slot, 0, 0, 0, at_line, at_col)
        end select
    end function gen_c_pointer_fn

    !> C_F_POINTER(CPTR, FPTR [, SHAPE [, LOWER]]) and
    !> C_F_PROCPOINTER(CPTR, FPTR) (s, the call by its hidden name).
    module recursive subroutine gen_c_pointer_sub(s)
        integer, value :: s
        character(:), allocatable :: uname
        integer :: cp, fp, sh, lw, id, r, dm, pc, hid, rid
        type(val_t) :: cx, shv, lwv, e, lo, hi, one
        uname = upper(nodes(s)%name(2:))
        call locate(s)
        if (nodes(s)%name == '$c_f_procpointer') then
            call c_args(s, uname, ['cptr', 'fptr'], 2, cp, fp)
            cx = gen_expr(cp)
            call locate(cp)
            if (cx%ty /= TY_ENUM0 + cfunptr_eid) &
                call error('the CPTR argument of C_F_PROCPOINTER must be TYPE(c_funptr), not '//type_name(cx%ty))
            id = 0
            if (nodes(fp)%kind == N_NAME) id = lookup(nodes(fp)%name)
            if (id > 0) then
                if (syms(id)%pslot == 0 .or. .not. syms(id)%is_pointer) id = 0
            end if
            if (id == 0) call error_at(fp, 'the FPTR argument of C_F_PROCPOINTER must be a procedure pointer')
            hid = lookup(nodes(fp)%name//'$pv')
            if (syms(hid)%intent_in) &
                call error_at(fp, 'cannot change the association of INTENT(IN) pointer "'//nodes(fp)%name//'"')
            call locate(s)
            pc = emit(OP_MOVI, syms(hid)%slot, cx%slot, 0, 0, 0, at_line, at_col)
            return
        end if
        call c_args(s, uname, ['cptr ', 'fptr ', 'shape', 'lower'], 2, cp, fp, sh, lw)
        cx = gen_expr(cp)
        call locate(cp)
        if (cx%ty /= TY_ENUM0 + cptr_eid) &
            call error('the CPTR argument of C_F_POINTER must be TYPE(c_ptr), not '//type_name(cx%ty))
        id = pointer_of(fp)
        call locate(fp)
        if (id == 0) call error('the FPTR argument of C_F_POINTER must be a pointer')
        if (syms(id)%ty == TY_DT .or. syms(id)%ptr_dt /= 0 .or. syms(id)%is_any) &
            call error('C_F_POINTER to a pointer of derived type or CLASS(*) is not supported yet')
        if (syms(id)%intent_in) call error('cannot change the association of INTENT(IN) pointer "'//syms(id)%name//'"')
        r = 0
        if (syms(id)%ptr_scalar) then
            if (sh /= 0) call error_at(sh, 'C_F_POINTER takes no SHAPE for a scalar pointer')
        else
            r = syms(id)%rank
            if (sh == 0) call error('C_F_POINTER needs the SHAPE argument for the array pointer "'// &
                                    syms(id)%name//'"')
            shv = gen_array(sh, TY_NONE)
            call locate(sh)
            if (rank_of(sh) /= 1 .or. .not. is_int(shv%ty)) &
                call error('the SHAPE argument of C_F_POINTER must be an INTEGER array of rank 1')
            if (lw /= 0) then
                lwv = gen_array(lw, TY_NONE)
                call locate(lw)
                if (rank_of(lw) /= 1 .or. .not. is_int(lwv%ty)) &
                    call error('the LOWER argument of C_F_POINTER must be an INTEGER array of rank 1')
                call std_require(2023, 'the LOWER argument of C_F_POINTER', at_line, at_col)
            end if
            one = constant_int(1_i8, TY_I8)
            do dm = 1, r
                ! (Bounds lower(dm) or 1 to that plus shape(dm) - 1.)
                e = temp(TY_I8)
                z_index: block
                    type(val_t) :: q
                    q = constant_int(int(dm - 1, kind=i8), TY_I8)
                    pc = emit(OP_ALOAD, e%slot, shv%slot, q%slot, 0, 0, at_line, at_col)
                    lo = one
                    if (lw /= 0) then
                        lo = temp(TY_I8)
                        pc = emit(OP_ALOAD, lo%slot, lwv%slot, q%slot, 0, 0, at_line, at_col)
                    end if
                end block z_index
                hi = temp(TY_I8)
                pc = emit(OP_IADD, hi%slot, lo%slot, e%slot, 0, 8, at_line, at_col)
                pc = emit(OP_ISUB, hi%slot, hi%slot, one%slot, 0, 8, at_line, at_col)
                pc = emit(OP_ADIM, 0, dm, lo%slot, hi%slot, 0, at_line, at_col)
            end do
        end if
        call locate(s)
        pc = emit(OP_CALL_INTRINSIC, syms(id)%arr, cx%slot, r, S_CF_POINTER, any_type_code(syms(id)%ty), &
                  at_line, at_col)
    end subroutine gen_c_pointer_sub

    !> Whether ty is TYPE(C_PTR) or TYPE(C_FUNPTR).
    logical function c_pointer_type(ty) result(yes)
        integer, value :: ty
        yes = .false.
        if (.not. is_enum(ty)) return
        yes = enums(ty - TY_ENUM0)%c_pointer
    end function c_pointer_type

    !> The address of variable x, for C_LOC: of a scalar's slot, or of an
    !> element of an array (the first of a whole array). With gnu_loc,
    !> gfortran's LOC (see S_LOC_SLOT): INTEGER(8), of any variable.
    recursive function c_address(x, what, gnu_loc) result(v)
        integer, value :: x
        character(*), intent(in) :: what
        logical, intent(in), optional :: gnu_loc
        type(val_t) :: v
        integer :: id, idx, pc, code_slot, code_elem, k
        type(val_t) :: z
        logical :: loc
        call locate(x)
        id = 0
        if (nodes(x)%kind == N_NAME .or. nodes(x)%kind == N_CALL) id = lookup(nodes(x)%name)
        if (id > 0) then
            if (syms(id)%proc /= 0 .or. syms(id)%is_param .or. syms(id)%is_type) id = 0
        end if
        if (id == 0) call error('the argument of '//what//' must be a variable')
        if (syms(id)%ty == TY_DT .or. syms(id)%ptr_dt /= 0 .or. syms(id)%is_any) &
            call error(what//' of a variable of derived type or CLASS(*) is not supported yet')
        loc = .false.
        if (present(gnu_loc)) loc = gnu_loc
        if (loc) then
            v = temp(TY_I8)
            code_slot = S_LOC_SLOT
            code_elem = S_LOC_ELEM
            ! (The object's size in bytes: 0, not scaled, for CHARACTER.)
            k = kind_of(syms(id)%ty)
            if (is_complex(syms(id)%ty)) k = 2*k
            if (syms(id)%ty == TY_STR) k = 0
        else
            if (.not. (syms(id)%is_target .or. syms(id)%is_pointer .or. is_dummy_symbol(id))) &
                call error('the argument of '//what//' must have the TARGET or POINTER attribute')
            v = temp(TY_ENUM0 + cptr_eid)
            code_slot = S_CLOC_SLOT
            code_elem = S_CLOC_ELEM
            k = any_type_code(syms(id)%ty)
        end if
        if (nodes(x)%kind == N_NAME .and. syms(id)%rank == 0 .and. syms(id)%slot > 0) then
            pc = emit(OP_CALL_INTRINSIC, v%slot, syms(id)%slot, bank_of(syms(id)%ty), code_slot, k, at_line, at_col)
            return
        end if
        if (syms(id)%arr == 0) call error('the argument of '//what//' must be a variable')
        if (nodes(x)%kind == N_NAME .or. nodes(x)%ival == -1) then
            ! A whole array (its first element), or a scalar held as an
            ! array of one element (a pointer, an ALLOCATABLE scalar).
            z = constant_int(0_i8, TY_I8)
            idx = z%slot
        else
            if (rank_of(x) > 0) call error(what//' of an array section is not supported yet')
            idx = gen_index(x, id)
            call locate(x)
        end if
        pc = emit(OP_CALL_INTRINSIC, v%slot, syms(id)%arr, idx, code_elem, k, at_line, at_col)
    end function c_address

    !> The arguments of call n of ISO_C_BINDING procedure what, by position or
    !> by keyword (names), the first nreq required: a1, ... (0 when absent).
    subroutine c_args(n, what, names, nreq, a1, a2, a3, a4)
        integer, value :: n, nreq
        character(*), intent(in) :: what, names(:)
        integer, intent(out) :: a1
        integer, intent(out), optional :: a2, a3, a4
        integer :: got(4), q, j, arg
        logical :: kw
        got = 0
        kw = .false.
        if (nkids(n) > size(names)) call error_at(n, 'too many arguments to '//what)
        do q = 1, nkids(n)
            arg = kid(n, q)
            if (nodes(arg)%kind == N_KWARG) then
                kw = .true.
                j = findloc(names, nodes(arg)%name, dim=1)
                if (j == 0) call error_at(arg, what//' has no argument '//upper(nodes(arg)%name)//'=')
                if (got(j) /= 0) call error_at(arg, 'argument '//upper(trim(names(j)))//' is given twice')
                got(j) = nodes(arg)%a
            else
                if (kw) call error_at(arg, 'a positional argument cannot follow a keyword argument')
                got(q) = arg
            end if
        end do
        do q = 1, nreq
            if (got(q) == 0) call error_at(n, what//' requires the '//upper(trim(names(q)))//' argument')
        end do
        a1 = got(1)
        if (present(a2)) a2 = got(2)
        if (present(a3)) a3 = got(3)
        if (present(a4)) a4 = got(4)
    end subroutine c_args

    module function c_pointer_message(k) result(msg)
        integer, value :: k
        character(:), allocatable :: msg
        msg = upper(trim(CBIND_NAMES(k)))//' (Fortran 2023) is not supported yet'
    end function c_pointer_message

    module logical function is_ieee_call(name)
        character(*), intent(in) :: name
        is_ieee_call = .false.
        if (len(name) > 6) is_ieee_call = name(1:6) == '$ieee_'
    end function is_ieee_call

    !> A value of an opaque type (IEEE_CLASS_TYPE, IEEE_ROUND_TYPE) used
    !> where only assignment and == and /= are allowed.
    module subroutine check_opaque(ty, what)
        integer, value :: ty
        character(*), intent(in) :: what
        if (.not. is_enum(ty)) return
        if (enums(ty - TY_ENUM0)%opaque) call error('a value of '//type_name(ty)//' cannot be '//what)
    end subroutine check_opaque

    !> A reference n to a procedure of the IEEE intrinsic modules (renamed
    !> "$ieee_..." when the program uses them): IEEE_IS_NAN, IEEE_CLASS,
    !> IEEE_VALUE, IEEE_FMA, the IEEE_SUPPORT_ inquiries and the rest. Most
    !> become OP_CALL_INTRINSIC with an S_IEEE_ code.
    module recursive function gen_ieee(n) result(v)
        integer, value :: n
        type(val_t) :: v
        character(:), allocatable :: name, uname
        integer :: actual(3), pc, k, code
        type(val_t) :: x, y, z
        name = nodes(n)%name(2:)
        uname = upper(name)
        call locate(n)
        if (findloc(IEEE_NAMES, name, dim=1) >= IEEE_FIRST_UNSUPPORTED) &
            call error(uname//' is not supported yet')
        if (const_mode .and. name /= 'ieee_selected_real_kind') &
            call error(uname//' cannot be used in a constant expression')
        select case (name)
        case ('ieee_is_nan', 'ieee_is_finite', 'ieee_is_negative', 'ieee_is_normal', 'ieee_signbit')
            call args1('x')
            x = real_arg(1)
            select case (name)
            case ('ieee_is_nan'); code = S_IEEE_IS_NAN
            case ('ieee_is_finite'); code = S_IEEE_IS_FINITE
            case ('ieee_is_negative'); code = S_IEEE_IS_NEGATIVE
            case ('ieee_is_normal'); code = S_IEEE_IS_NORMAL
            case default; code = S_IEEE_SIGNBIT
            end select
            v = temp(TY_L)
            pc = emit(OP_CALL_INTRINSIC, v%slot, x%slot, 0, code, kind_of(x%ty), at_line, at_col)

        case ('ieee_class')
            call args1('x')
            x = real_arg(1)
            v = temp(TY_ENUM0 + class_eid)
            pc = emit(OP_CALL_INTRINSIC, v%slot, x%slot, 0, S_IEEE_CLASS, kind_of(x%ty), at_line, at_col)

        case ('ieee_value')
            ! Only the type of X matters: it need not be defined.
            call args2('x', 'class', 2)
            k = value_type(actual(1))
            call locate(n)
            if (.not. is_real(k)) call error('the X argument of '//uname//' must be REAL, not '//type_name(k))
            y = gen_expr(actual(2))
            call locate(n)
            if (y%ty /= TY_ENUM0 + class_eid) &
                call error('the CLASS argument of '//uname//' must be TYPE(ieee_class_type), not '//type_name(y%ty))
            v = temp(k)
            pc = emit(OP_CALL_INTRINSIC, v%slot, y%slot, 0, S_IEEE_VALUE, kind_of(k), at_line, at_col)

        case ('ieee_unordered')
            call args2('x', 'y', 2)
            x = real_arg(1)
            y = real_arg(2)
            v = temp(TY_L)
            if (x%ty == TY_R16 .or. y%ty == TY_R16) then
                ! (Both REAL(16), which holds the other's values exactly.)
                x = convert(x, TY_R16)
                y = convert(y, TY_R16)
            end if
            pc = emit(OP_CALL_INTRINSIC, v%slot, x%slot, y%slot, S_IEEE_UNORDERED, merge(16, 8, x%ty == TY_R16), &
                      at_line, at_col)

        case ('ieee_copy_sign', 'ieee_next_after', 'ieee_rem')
            call args2('x', 'y', 2)
            x = real_arg(1)
            y = real_arg(2)
            select case (name)
            case ('ieee_copy_sign'); code = S_IEEE_COPY_SIGN
            case ('ieee_next_after'); code = S_IEEE_NEXT_AFTER
            case default; code = S_IEEE_REM
            end select
            k = x%ty
            ! IEEE_REM has the kind of the more precise argument.
            if (name == 'ieee_rem' .and. y%ty == TY_R8 .and. k /= TY_R16) k = TY_R8
            if (name == 'ieee_rem' .and. y%ty == TY_R16) k = TY_R16
            ! (The VM has Y of kind 4 or 8 in the REAL bank; with a REAL(16)
            ! one, Y of the result's kind, as gfortran converts it.)
            if (x%ty == TY_R16 .or. y%ty == TY_R16) then
                x = convert(x, k)
                y = convert(y, k)
            end if
            v = temp(k)
            pc = emit(OP_CALL_INTRINSIC, v%slot, x%slot, y%slot, code, kind_of(k), at_line, at_col)

        case ('ieee_logb', 'ieee_rint')
            if (name == 'ieee_rint') then
                call args2('x', 'round', 1)
                if (actual(2) /= 0) call error('the ROUND argument of IEEE_RINT is not supported')
            else
                call args1('x')
            end if
            x = real_arg(1)
            v = temp(x%ty)
            pc = emit(OP_CALL_INTRINSIC, v%slot, x%slot, 0, merge(S_IEEE_LOGB, S_IEEE_RINT, name == 'ieee_logb'), &
                      kind_of(x%ty), at_line, at_col)

        case ('ieee_scalb')
            call args2('x', 'i', 2)
            x = real_arg(1)
            y = gen_expr(actual(2))
            call locate(n)
            if (.not. is_int(y%ty)) call error('the I argument of '//uname//' must be INTEGER, not '//type_name(y%ty))
            v = temp(x%ty)
            pc = emit(OP_CALL_INTRINSIC, v%slot, x%slot, y%slot, S_IEEE_SCALB, kind_of(x%ty), at_line, at_col)

        case ('ieee_fma')
            call match_args(n, [character(1) :: 'a', 'b', 'c'], actual)
            call require(3)
            x = real_arg(1)
            y = real_arg(2)
            z = real_arg(3)
            if (x%ty /= y%ty .or. x%ty /= z%ty) call error('the arguments of '//uname//' must have the same kind')
            v = temp(x%ty)
            ! C first, kept by the VM for the next instruction.
            pc = emit(OP_CALL_INTRINSIC, 0, z%slot, 0, S_IEEE_FMA_C, kind_of(x%ty), at_line, at_col)
            pc = emit(OP_CALL_INTRINSIC, v%slot, x%slot, y%slot, S_IEEE_FMA, kind_of(x%ty), at_line, at_col)

        case ('ieee_max_num', 'ieee_min_num', 'ieee_max_num_mag', 'ieee_min_num_mag', 'ieee_max', 'ieee_min', &
              'ieee_max_mag', 'ieee_min_mag')
            call args2('x', 'y', 2)
            x = real_arg(1)
            y = real_arg(2)
            if (x%ty /= y%ty) call error('the arguments of '//uname//' must have the same kind')
            select case (name)
            case ('ieee_max_num'); code = S_IEEE_MAX_NUM
            case ('ieee_min_num'); code = S_IEEE_MIN_NUM
            case ('ieee_max_num_mag'); code = S_IEEE_MAX_NUM_MAG
            case ('ieee_min_num_mag'); code = S_IEEE_MIN_NUM_MAG
            case ('ieee_max'); code = S_IEEE_MAX
            case ('ieee_min'); code = S_IEEE_MIN
            case ('ieee_max_mag'); code = S_IEEE_MAX_MAG
            case default; code = S_IEEE_MIN_MAG
            end select
            v = temp(x%ty)
            pc = emit(OP_CALL_INTRINSIC, v%slot, x%slot, y%slot, code, kind_of(x%ty), at_line, at_col)

        case ('ieee_quiet_eq', 'ieee_quiet_ne', 'ieee_quiet_lt', 'ieee_quiet_le', 'ieee_quiet_gt', 'ieee_quiet_ge', &
              'ieee_signaling_eq', 'ieee_signaling_ne', 'ieee_signaling_lt', 'ieee_signaling_le', &
              'ieee_signaling_gt', 'ieee_signaling_ge')
            ! The comparisons of REAL values (the exceptions they signal are not kept).
            call args2('a', 'b', 2)
            x = real_arg(1)
            y = real_arg(2)
            if (x%ty /= y%ty) call error('the arguments of '//uname//' must have the same kind')
            select case (name(len(name) - 1:))
            case ('eq'); code = OP_EQ
            case ('ne'); code = OP_NE
            case ('lt'); code = OP_LT
            case ('le'); code = OP_LE
            case ('gt'); code = OP_GT
            case default; code = OP_GE
            end select
            v = temp(TY_L)
            pc = emit(compare_op(code, .false.), v%slot, x%slot, y%slot, 0, merge(16, 0, x%ty == TY_R16), at_line, &
                      at_col)

        case ('ieee_support_rounding')
            ! Every rounding mode but IEEE_AWAY, as in gfortran.
            call args2('round_value', 'x', 1)
            if (actual(2) /= 0) call real_inquiry(2)
            x = gen_expr(actual(1))
            call locate(n)
            if (x%ty /= TY_ENUM0 + round_eid) call error('the ROUND_VALUE argument of '//uname// &
                                                         ' must be TYPE(ieee_round_type), not '//type_name(x%ty))
            y = constant_int(int(ROUND_AWAY, kind=i8), TY_I4)
            v = temp(TY_L)
            pc = emit(compare_op(OP_NE, .true.), v%slot, x%slot, y%slot, 0, 0, at_line, at_col)

        case ('ieee_selected_real_kind')
            v = selected_kind()

        case default
            ! IEEE_SUPPORT_DATATYPE, IEEE_SUPPORT_NAN, ...: true for both REAL kinds.
            call args1('x')
            if (actual(1) /= 0) call real_inquiry(1)
            v%ty = TY_L
            v%slot = new_slot(BANK_LOGICAL, '', .true., lval=.true.)
        end select
    contains
        !> One argument, named d1 (required unless it is the optional X of an inquiry).
        subroutine args1(d1)
            character(*), intent(in) :: d1
            actual = 0
            call match_args(n, [character(len(d1)) :: d1], actual(1:1))
            if (name(1:min(13, len(name))) /= 'ieee_support_') call require(1)
        end subroutine args1

        subroutine args2(d1, d2, nreq)
            character(*), intent(in) :: d1, d2
            integer, value :: nreq
            character(11) :: dummies(2)
            ! (Not [character(11) :: d1, d2], which gfortran sizes by LEN(d1).)
            dummies(1) = d1
            dummies(2) = d2
            actual = 0
            call match_args(n, dummies, actual(1:2))
            call require(nreq)
        end subroutine args2

        subroutine require(nreq)
            integer, value :: nreq
            integer :: i
            do i = 1, nreq
                if (actual(i) == 0) call error_at(n, uname//' requires '//int_str(int(nreq, kind=i8))// &
                                                  trim(merge(' argument ', ' arguments', nreq == 1)))
            end do
        end subroutine require

        recursive function real_arg(i) result(r)
            integer, value :: i
            type(val_t) :: r
            r = gen_expr(actual(i))
            call locate(n)
            if (.not. is_real(r%ty)) call error('the arguments of '//uname//' must be REAL, not '//type_name(r%ty))
        end function real_arg

        !> The X of an inquiry: only its type matters.
        subroutine real_inquiry(i)
            integer, value :: i
            integer :: t
            t = value_type(actual(i))
            call locate(n)
            if (.not. is_real(t)) call error('the X argument of '//uname//' must be REAL, not '//type_name(t))
        end subroutine real_inquiry

        !> IEEE_SELECTED_REAL_KIND([P, R, RADIX]): as SELECTED_REAL_KIND.
        function selected_kind() result(r)
            type(val_t) :: r
            integer(i8) :: prec, rng, radix
            integer :: sel(3)
            call match_args(n, [character(5) :: 'p', 'r', 'radix'], sel)
            prec = 0
            rng = 0
            radix = 2
            if (sel(1) /= 0) prec = const_int(sel(1))
            if (sel(2) /= 0) rng = const_int(sel(2))
            if (sel(3) /= 0) radix = const_int(sel(3))
            call locate(n)
            if (all(sel == 0)) call error(uname//' requires at least one of P, R and RADIX')
            r = constant_int(int(real_kind_for(prec, rng, radix), kind=i8), TY_I4)
        end function selected_kind
    end function gen_ieee

end submodule sf_compiler_ieee
