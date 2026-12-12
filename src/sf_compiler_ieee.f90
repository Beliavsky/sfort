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
    integer, parameter :: IEEE_FIRST_UNSUPPORTED = findloc(IEEE_NAMES, 'ieee_get_rounding_mode', 1)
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
            type(enum_t), allocatable :: tmp(:)
            integer :: j, id
            if (.not. allocated(enums)) allocate (enums(8))
            if (nenums == size(enums)) then
                allocate (tmp(2*nenums))
                tmp(1:nenums) = enums(1:nenums)
                call move_alloc(tmp, enums)
            end if
            nenums = nenums + 1
            eid = nenums
            enums(eid)%name = name
            enums(eid)%n = size(values)
            enums(eid)%opaque = .true.
            id = add_symbol(name, TY_NONE, 0, .false.)
            syms(id)%enum = eid
            do j = 1, size(values)
                id = enumerator(trim(values(j)), eid, j)
            end do
        end function opaque_type

        integer function enumerator(name, eid, ordinal) result(id)
            character(*), intent(in) :: name
            integer, value :: eid, ordinal
            id = add_symbol(name, TY_ENUM0 + eid, new_slot(BANK_INT, name, .true., ival=int(ordinal, i8)), .true.)
        end function enumerator
    end function intrinsic_ieee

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
        if (syms(id)%ieee < 0) then
            ! ISO_C_BINDING: C_SIZEOF, or a part of C pointers.
            if (syms(id)%ieee /= -1) call error_at(n, c_pointer_message(-syms(id)%ieee))
            nodes(n)%name = '$c_sizeof'
            return
        end if
        if (syms(id)%ieee <= 0) return
        nodes(n)%name = '$'//trim(IEEE_NAMES(syms(id)%ieee))
    end subroutine ieee_resolve

    module function c_pointer_message(k) result(msg)
        integer, value :: k
        character(:), allocatable :: msg
        msg = upper(trim(CBIND_NAMES(k)))//': C pointers (C_PTR, C_LOC, C_F_POINTER, ...) are not supported yet'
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
        if (findloc(IEEE_NAMES, name, 1) >= IEEE_FIRST_UNSUPPORTED) &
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
            pc = emit(OP_CALL_INTRINSIC, v%slot, x%slot, y%slot, S_IEEE_UNORDERED, 8, at_line, at_col)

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
            if (name == 'ieee_rem' .and. y%ty == TY_R8) k = TY_R8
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
            pc = emit(compare_op(code, .false.), v%slot, x%slot, y%slot, 0, 0, at_line, at_col)

        case ('ieee_support_rounding')
            ! Every rounding mode but IEEE_AWAY, as in gfortran.
            call args2('round_value', 'x', 1)
            if (actual(2) /= 0) call real_inquiry(2)
            x = gen_expr(actual(1))
            call locate(n)
            if (x%ty /= TY_ENUM0 + round_eid) call error('the ROUND_VALUE argument of '//uname// &
                                                         ' must be TYPE(ieee_round_type), not '//type_name(x%ty))
            y = constant_int(int(ROUND_AWAY, i8), TY_I4)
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
                if (actual(i) == 0) call error_at(n, uname//' requires '//int_str(int(nreq, i8))// &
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
            if (radix /= 2) then
                r = constant_int(-5_i8, TY_I4)
            else if (prec <= 6 .and. rng <= 37) then
                r = constant_int(4_i8, TY_I4)
            else if (prec <= 15 .and. rng <= 307) then
                r = constant_int(8_i8, TY_I4)
            else if (prec > 15 .and. rng > 307) then
                r = constant_int(-3_i8, TY_I4)
            else if (prec > 15) then
                r = constant_int(-1_i8, TY_I4)
            else
                r = constant_int(-2_i8, TY_I4)
            end if
        end function selected_kind
    end function gen_ieee

end submodule sf_compiler_ieee
