! SPDX-License-Identifier: MIT
! Semantic analysis and bytecode generation.
!
! Every expression is compiled to instructions whose result lands in a typed
! slot. Constant expressions (PARAMETER values, initializers, kind selectors)
! are compiled the same way, executed immediately on the VM and then
! discarded, so compile-time and run-time arithmetic cannot disagree.
module sf_compiler
    use sf_base
    use sf_ast
    use sf_bytecode
    use sf_vm, only: vm_run, ib, rb, lb
    implicit none
    private
    public :: compile_program

    integer, parameter :: TY_NONE = 0, TY_I4 = 1, TY_I8 = 2, TY_R4 = 3, TY_R8 = 4, TY_L = 5, TY_STR = 6

    type :: val_t
        integer :: slot = 0, ty = TY_NONE
    end type val_t

    type :: sym_t
        character(:), allocatable :: name
        integer :: ty = TY_NONE, slot = 0, scope = 0
        logical :: is_param = .false.
        logical :: active_do = .false.
    end type sym_t

    type :: scope_t
        integer :: parent = 0
        logical :: implicit_none = .false.
    end type scope_t

    ! Enclosing DO constructs, for EXIT and CYCLE.
    type :: construct_t
        character(:), allocatable :: name
        integer :: exits(256) = 0, cycles(256) = 0
        integer :: nexit = 0, ncycle = 0
    end type construct_t

    type(sym_t), allocatable :: syms(:)
    integer :: nsyms = 0
    type(scope_t) :: scopes(64)
    integer :: nscopes = 0, cur_scope = 0
    type(construct_t), allocatable :: cstack(:)
    integer :: depth = 0
    logical :: const_mode = .false.
    ! Source position of the statement or expression being compiled.
    integer :: at_line = 0, at_col = 0

contains

    subroutine compile_program(root)
        integer, intent(in) :: root
        integer :: i, s, pc
        logical :: in_spec, seen_decl
        allocate (cstack(64))
        nscopes = 1
        cur_scope = 1
        in_spec = .true.
        seen_decl = .false.
        do i = 1, nkids(root)
            s = kid(root, i)
            call locate(s)
            select case (nodes(s)%kind)
            case (N_IMPLICIT_NONE)
                if (.not. in_spec .or. seen_decl) call error('IMPLICIT NONE must come before other declarations')
                scopes(cur_scope)%implicit_none = .true.
            case (N_DECL)
                if (.not. in_spec) call error('declarations must come before executable statements')
                seen_decl = .true.
                call declare(s)
            case default
                in_spec = .false.
                call gen_stmt(s)
            end select
        end do
        pc = emit(OP_HALT, 0, 0, 0, 0, 0, at_line, at_col)
    end subroutine compile_program

    ! ------------------------------------------------------------ diagnostics
    subroutine locate(n)
        integer, intent(in) :: n
        at_line = nodes(n)%line
        at_col = nodes(n)%col
    end subroutine locate

    subroutine error(msg)
        character(*), intent(in) :: msg
        call die(at_line, at_col, msg, EXIT_SOURCE_ERROR)
    end subroutine error

    subroutine error_at(n, msg)
        integer, intent(in) :: n
        character(*), intent(in) :: msg
        call die(nodes(n)%line, nodes(n)%col, msg, EXIT_SOURCE_ERROR)
    end subroutine error_at

    function type_name(ty) result(s)
        integer, intent(in) :: ty
        character(:), allocatable :: s
        select case (ty)
        case (TY_I4); s = 'INTEGER(4)'
        case (TY_I8); s = 'INTEGER(8)'
        case (TY_R4); s = 'REAL(4)'
        case (TY_R8); s = 'REAL(8)'
        case (TY_L); s = 'LOGICAL'
        case (TY_STR); s = 'CHARACTER'
        case default; s = 'untyped'
        end select
    end function type_name

    function upper(s) result(r)
        character(*), intent(in) :: s
        character(len(s)) :: r
        integer :: i, c
        r = s
        do i = 1, len(s)
            c = iachar(s(i:i))
            if (c >= iachar('a') .and. c <= iachar('z')) r(i:i) = achar(c - 32)
        end do
    end function upper

    ! ------------------------------------------------------------ types
    logical function is_int(ty)
        integer, intent(in) :: ty
        is_int = ty == TY_I4 .or. ty == TY_I8
    end function is_int

    logical function is_real(ty)
        integer, intent(in) :: ty
        is_real = ty == TY_R4 .or. ty == TY_R8
    end function is_real

    logical function is_numeric(ty)
        integer, intent(in) :: ty
        is_numeric = is_int(ty) .or. is_real(ty)
    end function is_numeric

    integer function kind_of(ty)
        integer, intent(in) :: ty
        select case (ty)
        case (TY_I8, TY_R8); kind_of = 8
        case default; kind_of = 4
        end select
    end function kind_of

    integer function bank_of(ty)
        integer, intent(in) :: ty
        if (is_int(ty)) then
            bank_of = BANK_INT
        else if (is_real(ty)) then
            bank_of = BANK_REAL
        else
            bank_of = BANK_LOGICAL
        end if
    end function bank_of

    integer function int_type(k)
        integer, intent(in) :: k
        int_type = merge(TY_I8, TY_I4, k == 8)
    end function int_type

    integer function real_type(k)
        integer, intent(in) :: k
        real_type = merge(TY_R8, TY_R4, k == 8)
    end function real_type

    ! Fortran's result type for mixed numeric operands: the "higher" of the two
    ! in the order INTEGER(4) < INTEGER(8) < REAL(4) < REAL(8).
    integer function common_type(t1, t2)
        integer, intent(in) :: t1, t2
        common_type = max(t1, t2)
    end function common_type

    function temp(ty) result(v)
        integer, intent(in) :: ty
        type(val_t) :: v
        v%ty = ty
        v%slot = new_slot(bank_of(ty), '', .false.)
    end function temp

    function convert(v, ty) result(r)
        type(val_t), intent(in) :: v
        integer, intent(in) :: ty
        type(val_t) :: r
        integer :: pc
        if (v%ty == ty) then
            r = v
            return
        end if
        if (.not. is_numeric(v%ty) .or. .not. is_numeric(ty)) &
            call error('cannot convert '//type_name(v%ty)//' to '//type_name(ty))
        if (is_int(v%ty) .and. is_int(ty)) then
            if (ty == TY_I8) then
                r = val_t(v%slot, TY_I8)      ! same bank, value already exact
                return
            end if
            r = temp(ty)
            pc = emit(OP_CVT_I_I, r%slot, v%slot, 0, 0, 4, at_line, at_col)
        else if (is_int(v%ty)) then
            r = temp(ty)
            pc = emit(OP_CVT_I_R, r%slot, v%slot, 0, 0, kind_of(ty), at_line, at_col)
        else if (is_real(ty)) then
            if (ty == TY_R8) then
                r = val_t(v%slot, TY_R8)      ! REAL(4) values are exact in REAL(8)
                return
            end if
            r = temp(ty)
            pc = emit(OP_CVT_R_R, r%slot, v%slot, 0, 0, 4, at_line, at_col)
        else
            r = temp(ty)
            pc = emit(OP_CVT_R_I, r%slot, v%slot, 0, 0, kind_of(ty), at_line, at_col)
        end if
    end function convert

    ! ------------------------------------------------------------ symbols
    integer function lookup(name) result(id)
        character(*), intent(in) :: name
        integer :: sc
        sc = cur_scope
        do while (sc > 0)
            do id = nsyms, 1, -1
                if (syms(id)%scope == sc) then
                    if (syms(id)%name == name) return
                end if
            end do
            sc = scopes(sc)%parent
        end do
        id = 0
    end function lookup

    integer function add_symbol(name, ty, slot, is_param) result(id)
        character(*), intent(in) :: name
        integer, intent(in) :: ty, slot
        logical, intent(in) :: is_param
        type(sym_t), allocatable :: tmp(:)
        if (.not. allocated(syms)) allocate (syms(64))
        if (nsyms == size(syms)) then
            allocate (tmp(2*size(syms)))
            tmp(1:nsyms) = syms(1:nsyms)
            call move_alloc(tmp, syms)
        end if
        nsyms = nsyms + 1
        id = nsyms
        syms(id)%name = name
        syms(id)%ty = ty
        syms(id)%slot = slot
        syms(id)%scope = cur_scope
        syms(id)%is_param = is_param
        syms(id)%active_do = .false.
    end function add_symbol

    ! Resolve a variable reference, applying implicit typing when allowed.
    integer function variable(name) result(id)
        character(*), intent(in) :: name
        integer :: ty
        id = lookup(name)
        if (id > 0) return
        if (scopes(cur_scope)%implicit_none) call error('undeclared variable "'//name//'"')
        if (const_mode) call error('"'//name//'" is not a named constant')
        if (index('ijklmn', name(1:1)) > 0) then
            ty = TY_I4
        else
            ty = TY_R4
        end if
        id = add_symbol(name, ty, new_slot(bank_of(ty), name, .false.), .false.)
    end function variable

    ! ------------------------------------------------------------ declarations
    subroutine declare(s)
        integer, intent(in) :: s
        integer :: base, k, ty, i, e, id, slot
        logical :: is_param
        character(:), allocatable :: name
        base = nodes(s)%op
        select case (base)
        case (BASE_DOUBLE); k = 8
        case default; k = 4
        end select
        if (nodes(s)%a /= 0) k = int(const_int(nodes(s)%a))
        call locate(s)
        select case (base)
        case (BASE_INTEGER)
            if (k /= 4 .and. k /= 8) call error('INTEGER kind '//int_str(int(k, i8))//' is not supported (use 4 or 8)')
            ty = int_type(k)
        case (BASE_REAL, BASE_DOUBLE)
            if (k /= 4 .and. k /= 8) call error('REAL kind '//int_str(int(k, i8))//' is not supported (use 4 or 8)')
            ty = real_type(k)
        case default
            if (k /= 4) call error('LOGICAL kind '//int_str(int(k, i8))//' is not supported (use 4)')
            ty = TY_L
        end select
        is_param = nodes(s)%ival == 1
        do i = 1, nkids(s)
            e = kid(s, i)
            call locate(e)
            name = nodes(e)%name
            id = lookup(name)
            if (id > 0) then
                if (syms(id)%scope == cur_scope) call error('"'//name//'" is already declared')
            end if
            if (nodes(e)%a /= 0) then
                slot = const_value(nodes(e)%a, ty, name)
            else
                slot = new_slot(bank_of(ty), name, .false.)
            end if
            id = add_symbol(name, ty, slot, is_param)
        end do
    end subroutine declare

    ! ------------------------------------------------------------ constant evaluation
    ! Compile expression n converted to type ty, run it, and return a new
    ! defined slot holding the result. The generated code is discarded.
    integer function const_value(n, ty, name) result(slot)
        integer, intent(in) :: n, ty
        character(*), intent(in) :: name
        integer :: saved, pc
        logical :: saved_mode
        type(val_t) :: v
        saved = prog%nc
        saved_mode = const_mode
        const_mode = .true.
        call locate(n)
        v = gen_expr(n)
        if (v%ty == TY_STR) call error_at(n, 'CHARACTER values are not supported yet')
        if (ty == TY_L .neqv. v%ty == TY_L) &
            call error_at(n, 'cannot initialize '//type_name(ty)//' "'//name//'" with a '//type_name(v%ty)//' value')
        v = convert(v, ty)
        pc = emit(OP_HALT, 0, 0, 0, 0, 0, at_line, at_col)
        call vm_run(saved + 1, .true.)
        select case (bank_of(ty))
        case (BANK_INT)
            slot = new_slot(BANK_INT, name, .true., ival=ib(v%slot))
        case (BANK_REAL)
            slot = new_slot(BANK_REAL, name, .true., rval=rb(v%slot))
        case default
            slot = new_slot(BANK_LOGICAL, name, .true., lval=lb(v%slot))
        end select
        prog%nc = saved
        const_mode = saved_mode
    end function const_value

    integer(i8) function const_int(n) result(value)
        integer, intent(in) :: n
        integer :: saved, pc
        logical :: saved_mode
        type(val_t) :: v
        saved = prog%nc
        saved_mode = const_mode
        const_mode = .true.
        call locate(n)
        v = gen_expr(n)
        if (.not. is_int(v%ty)) call error_at(n, 'a constant INTEGER expression is required here')
        pc = emit(OP_HALT, 0, 0, 0, 0, 0, at_line, at_col)
        call vm_run(saved + 1, .true.)
        value = ib(v%slot)
        prog%nc = saved
        const_mode = saved_mode
    end function const_int

    function constant_int(value, ty) result(v)
        integer(i8), intent(in) :: value
        integer, intent(in) :: ty
        type(val_t) :: v
        v%ty = ty
        v%slot = new_slot(BANK_INT, '', .true., ival=value)
    end function constant_int

    function constant_real(value, ty) result(v)
        real(dp), intent(in) :: value
        integer, intent(in) :: ty
        type(val_t) :: v
        v%ty = ty
        v%slot = new_slot(BANK_REAL, '', .true., rval=value)
    end function constant_real

    ! ------------------------------------------------------------ statements
    recursive subroutine gen_stmt(s)
        integer, intent(in) :: s
        call locate(s)
        select case (nodes(s)%kind)
        case (N_ASSIGN)
            call gen_assign(s)
        case (N_IF)
            call gen_if(s)
        case (N_DO)
            call gen_do(s)
        case (N_DO_WHILE, N_DO_FOREVER)
            call gen_loop(s)
        case (N_EXIT, N_CYCLE)
            call gen_exit_cycle(s)
        case (N_PRINT)
            call gen_print(s)
        case (N_STOP)
            call gen_stop(s)
        case (N_CALL_STMT)
            call gen_call_stmt(s)
        case (N_CONTINUE)
            continue
        case (N_DECL)
            call error('declarations must come before executable statements')
        case (N_IMPLICIT_NONE)
            call error('IMPLICIT NONE must come before other declarations')
        case default
            call error('internal error: unexpected statement node')
        end select
    end subroutine gen_stmt

    recursive subroutine gen_block(parent)
        integer, intent(in) :: parent
        integer :: i
        do i = 1, nkids(parent)
            call gen_stmt(kid(parent, i))
        end do
    end subroutine gen_block

    subroutine gen_assign(s)
        integer, intent(in) :: s
        integer :: id, pc, t
        type(val_t) :: v
        t = nodes(s)%a
        call locate(t)
        id = variable(nodes(t)%name)
        if (syms(id)%is_param) call error('cannot assign to PARAMETER "'//syms(id)%name//'"')
        if (syms(id)%active_do) call error('cannot assign to DO variable "'//syms(id)%name//'" inside its loop')
        v = gen_expr(nodes(s)%b)
        call locate(s)
        if (v%ty == TY_STR) call error('CHARACTER values are not supported yet')
        if ((syms(id)%ty == TY_L) .neqv. (v%ty == TY_L)) &
            call error('cannot assign a '//type_name(v%ty)//' value to '//type_name(syms(id)%ty)//' "'// &
                       syms(id)%name//'"')
        v = convert(v, syms(id)%ty)
        select case (bank_of(syms(id)%ty))
        case (BANK_INT); pc = emit(OP_MOVI, syms(id)%slot, v%slot, 0, 0, 0, at_line, at_col)
        case (BANK_REAL); pc = emit(OP_MOVR, syms(id)%slot, v%slot, 0, 0, 0, at_line, at_col)
        case default; pc = emit(OP_MOVL, syms(id)%slot, v%slot, 0, 0, 0, at_line, at_col)
        end select
    end subroutine gen_assign

    ! CALL of an intrinsic subroutine. Arguments are matched to dummy names by
    ! position or keyword; each present argument is a variable the call sets.
    subroutine gen_call_stmt(s)
        integer, intent(in) :: s
        character(:), allocatable :: name
        integer :: i, j, n, arg, pos, pc
        integer :: actual(3)
        character(len=10) :: dummies(3)
        integer :: ndummy, nrequired
        name = nodes(s)%name
        select case (name)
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
        case default
            call error('unknown subroutine "'//name//'" (user-defined procedures are not supported yet)')
        end select

        actual = 0
        n = nkids(s)
        if (n > ndummy) call error('too many arguments to '//name)
        pos = 0
        do i = 1, n
            arg = kid(s, i)
            if (nodes(arg)%kind == N_KWARG) then
                j = findloc(dummies(1:ndummy), nodes(arg)%name, 1)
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
            if (any(actual /= 0)) call error('RANDOM_SEED arguments are not supported yet (they are arrays)')
            pc = emit(OP_CALL_INTRINSIC, 0, 0, 0, S_RANDOM_SEED, 0, at_line, at_col)
        case ('system_clock')
            if (actual(1) /= 0) call set_by_call(actual(1), S_CLOCK_COUNT, .false.)
            if (actual(2) /= 0) call set_by_call(actual(2), S_CLOCK_RATE, .false.)
            if (actual(3) /= 0) call set_by_call(actual(3), S_CLOCK_MAX, .false.)
        end select
    end subroutine gen_call_stmt

    ! Emit an intrinsic subroutine call that sets the variable named by node n.
    subroutine set_by_call(n, which, want_real)
        integer, intent(in) :: n, which
        logical, intent(in) :: want_real
        integer :: id, pc
        call locate(n)
        if (nodes(n)%kind /= N_NAME) call error('this argument must be a variable')
        id = variable(nodes(n)%name)
        if (syms(id)%is_param) call error('cannot pass PARAMETER "'//syms(id)%name//'" as an argument that is set')
        if (syms(id)%active_do) call error('cannot pass DO variable "'//syms(id)%name// &
                                           '" as an argument that is set inside its loop')
        if (want_real) then
            if (syms(id)%ty /= TY_R4 .and. syms(id)%ty /= TY_R8) &
                call error('this argument must be a REAL variable, not '//type_name(syms(id)%ty))
        else
            if (syms(id)%ty /= TY_I4 .and. syms(id)%ty /= TY_I8) &
                call error('this argument must be an INTEGER variable, not '//type_name(syms(id)%ty))
        end if
        pc = emit(OP_CALL_INTRINSIC, syms(id)%slot, 0, 0, which, kind_of(syms(id)%ty), at_line, at_col)
    end subroutine set_by_call

    function gen_condition(n) result(v)
        integer, intent(in) :: n
        type(val_t) :: v
        v = gen_expr(n)
        if (v%ty /= TY_L) call error_at(n, 'a LOGICAL condition is required, not '//type_name(v%ty))
    end function gen_condition

    recursive subroutine gen_if(s)
        integer, intent(in) :: s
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

    subroutine push_construct(name)
        character(*), intent(in) :: name
        if (depth == size(cstack)) call error('DO constructs are nested too deeply')
        depth = depth + 1
        cstack(depth)%name = name
        cstack(depth)%nexit = 0
        cstack(depth)%ncycle = 0
    end subroutine push_construct

    subroutine pop_construct(cycle_target, exit_target)
        integer, intent(in) :: cycle_target, exit_target
        integer :: i
        do i = 1, cstack(depth)%ncycle
            call patch_target(cstack(depth)%cycles(i), cycle_target)
        end do
        do i = 1, cstack(depth)%nexit
            call patch_target(cstack(depth)%exits(i), exit_target)
        end do
        depth = depth - 1
    end subroutine pop_construct

    recursive subroutine gen_do(s)
        integer, intent(in) :: s
        integer :: id, k, pc, test, body, next, var
        type(val_t) :: start, finish, step, trips
        var = nodes(s)%a
        call locate(var)
        id = variable(nodes(var)%name)
        if (.not. is_int(syms(id)%ty)) call error('the DO variable must be INTEGER, not '//type_name(syms(id)%ty))
        if (syms(id)%is_param) call error('PARAMETER "'//syms(id)%name//'" cannot be a DO variable')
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
        pc = emit(OP_MOVI, syms(id)%slot, start%slot, 0, 0, 0, at_line, at_col)
        test = emit(OP_DO_TEST, 0, trips%slot, 0, 0, 0, at_line, at_col)
        body = prog%nc + 1
        call push_construct(nodes(s)%name)
        syms(id)%active_do = .true.
        call gen_block(s)
        syms(id)%active_do = .false.
        call locate(s)
        next = emit(OP_DO_NEXT, body, trips%slot, syms(id)%slot, step%slot, k, at_line, at_col)
        call patch_target(test, prog%nc + 1)
        call pop_construct(next, prog%nc + 1)
    end subroutine gen_do

    function numeric_operand(n, what) result(v)
        integer, intent(in) :: n
        character(*), intent(in) :: what
        type(val_t) :: v
        v = gen_expr(n)
        if (.not. is_int(v%ty)) call error_at(n, 'the '//what//' expression must be INTEGER, not '//type_name(v%ty))
    end function numeric_operand

    recursive subroutine gen_loop(s)
        integer, intent(in) :: s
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

    subroutine gen_exit_cycle(s)
        integer, intent(in) :: s
        integer :: level, pc
        character(:), allocatable :: what
        what = merge('EXIT ', 'CYCLE', nodes(s)%kind == N_EXIT)
        if (depth == 0) call error(trim(what)//' outside a DO loop')
        level = depth
        if (nodes(s)%name /= '') then
            do while (level > 0)
                if (cstack(level)%name == nodes(s)%name) exit
                level = level - 1
            end do
            if (level == 0) call error('no enclosing DO construct is named "'//nodes(s)%name//'"')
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

    subroutine gen_print(s)
        integer, intent(in) :: s
        integer :: i, pc, n
        type(val_t) :: items(nkids(s))
        n = nkids(s)
        do i = 1, n
            items(i) = gen_expr(kid(s, i))
        end do
        call locate(s)
        pc = emit(OP_PRINT_BEGIN, 0, 0, 0, 0, 0, at_line, at_col)
        do i = 1, n
            select case (items(i)%ty)
            case (TY_I4, TY_I8)
                pc = emit(OP_PRINT_INT, 0, items(i)%slot, 0, 0, kind_of(items(i)%ty), at_line, at_col)
            case (TY_R4, TY_R8)
                pc = emit(OP_PRINT_REAL, 0, items(i)%slot, 0, 0, kind_of(items(i)%ty), at_line, at_col)
            case (TY_L)
                pc = emit(OP_PRINT_LOGICAL, 0, items(i)%slot, 0, 0, 0, at_line, at_col)
            case (TY_STR)
                pc = emit(OP_PRINT_STR, 0, items(i)%slot, 0, 0, 0, at_line, at_col)
            end select
        end do
        pc = emit(OP_PRINT_END, 0, 0, 0, 0, 0, at_line, at_col)
    end subroutine gen_print

    subroutine gen_stop(s)
        integer, intent(in) :: s
        integer :: pc, how, a, d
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
        pc = emit(OP_STOP, d, a, 0, 0, how, at_line, at_col)
    end subroutine gen_stop

    ! ------------------------------------------------------------ expressions
    recursive function gen_expr(n) result(v)
        integer, intent(in) :: n
        type(val_t) :: v
        integer :: id
        call locate(n)
        select case (nodes(n)%kind)
        case (N_INT)
            v = int_literal(n)
        case (N_REAL)
            v = real_literal(n)
        case (N_LOGIC)
            v%ty = TY_L
            v%slot = new_slot(BANK_LOGICAL, '', .true., lval=nodes(n)%ival == 1)
        case (N_STR)
            v%ty = TY_STR
            v%slot = new_string(nodes(n)%name)
        case (N_NAME)
            if (const_mode) then
                id = lookup(nodes(n)%name)
                if (id == 0) call error('"'//nodes(n)%name//'" is not a named constant')
                if (.not. syms(id)%is_param) call error('"'//nodes(n)%name//'" is a variable, not a named constant')
            else
                id = variable(nodes(n)%name)
            end if
            v = val_t(syms(id)%slot, syms(id)%ty)
        case (N_UNARY)
            v = gen_unary(n)
        case (N_BINARY)
            v = gen_binary(n)
        case (N_CALL)
            v = gen_call(n)
        case default
            call error('keyword arguments are only valid in an argument list')
        end select
    end function gen_expr

    function int_literal(n) result(v)
        integer, intent(in) :: n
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
        if (k /= 4 .and. k /= 8) call error('INTEGER kind '//int_str(int(k, i8))//' is not supported (use 4 or 8)')
        value = 0
        do i = 1, len(digits)
            dig = iachar(digits(i:i)) - iachar('0')
            if (value > (huge(value) - dig)/10) call error('INTEGER literal '//digits//' is too large for any kind')
            value = value*10 + dig
        end do
        if (k == 4 .and. value > 2147483647_i8) &
            call error('INTEGER literal '//digits//' is too large for INTEGER(4); use an _8 kind suffix')
        v = constant_int(value, int_type(k))
    end function int_literal

    ! Kind from a literal suffix: digits or the name of an INTEGER PARAMETER.
    integer function literal_kind(suffix) result(k)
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

    function real_literal(n) result(v)
        integer, intent(in) :: n
        type(val_t) :: v
        character(:), allocatable :: text
        integer :: u, k, i, ios
        real(sp) :: x4
        real(dp) :: x8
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
            v = constant_real(real(x4, dp), TY_R4)
        else if (k == 8) then
            read (text, *, iostat=ios) x8
            if (ios /= 0) call error('invalid REAL literal')
            v = constant_real(x8, TY_R8)
        else
            call error('REAL kind '//int_str(int(k, i8))//' is not supported (use 4 or 8)')
        end if
    end function real_literal

    recursive function gen_unary(n) result(v)
        integer, intent(in) :: n
        type(val_t) :: v
        type(val_t) :: x
        integer :: pc
        x = gen_expr(nodes(n)%a)
        call locate(n)
        select case (nodes(n)%op)
        case (OP_NOT)
            if (x%ty /= TY_L) call error('the operand of .NOT. must be LOGICAL, not '//type_name(x%ty))
            v = temp(TY_L)
            pc = emit(OP_LNOT, v%slot, x%slot, 0, 0, 0, at_line, at_col)
        case (OP_PLUS)
            if (.not. is_numeric(x%ty)) call error('the operand of unary + must be numeric, not '//type_name(x%ty))
            v = x
        case default
            if (.not. is_numeric(x%ty)) call error('the operand of unary - must be numeric, not '//type_name(x%ty))
            v = temp(x%ty)
            if (is_int(x%ty)) then
                pc = emit(OP_INEG, v%slot, x%slot, 0, 0, kind_of(x%ty), at_line, at_col)
            else
                pc = emit(OP_RNEG, v%slot, x%slot, 0, 0, kind_of(x%ty), at_line, at_col)
            end if
        end select
    end function gen_unary

    function op_symbol(op) result(s)
        integer, intent(in) :: op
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

    recursive function gen_binary(n) result(v)
        integer, intent(in) :: n
        type(val_t) :: v
        type(val_t) :: x, y
        integer :: op, pc, t, jump

        op = nodes(n)%op
        if (op == OP_AND .or. op == OP_OR) then
            ! Short-circuit: the right operand is evaluated only when needed.
            x = gen_expr(nodes(n)%a)
            call locate(n)
            if (x%ty /= TY_L) call error('the operands of '//op_symbol(op)//' must be LOGICAL, not '//type_name(x%ty))
            v = temp(TY_L)
            pc = emit(OP_MOVL, v%slot, x%slot, 0, 0, 0, at_line, at_col)
            if (op == OP_AND) then
                jump = emit(OP_JMPF, 0, x%slot, 0, 0, 0, at_line, at_col)
            else
                jump = emit(OP_JMPT, 0, x%slot, 0, 0, 0, at_line, at_col)
            end if
            y = gen_expr(nodes(n)%b)
            call locate(n)
            if (y%ty /= TY_L) call error('the operands of '//op_symbol(op)//' must be LOGICAL, not '//type_name(y%ty))
            pc = emit(OP_MOVL, v%slot, y%slot, 0, 0, 0, at_line, at_col)
            call patch_target(jump, prog%nc + 1)
            return
        end if

        x = gen_expr(nodes(n)%a)
        y = gen_expr(nodes(n)%b)
        call locate(n)

        select case (op)
        case (OP_EQV, OP_NEQV)
            if (x%ty /= TY_L .or. y%ty /= TY_L) &
                call error('the operands of '//op_symbol(op)//' must be LOGICAL')
            v = temp(TY_L)
            pc = emit(merge(OP_LEQV, OP_LNEQV, op == OP_EQV), v%slot, x%slot, y%slot, 0, 0, at_line, at_col)
        case (OP_CONCAT)
            call error('CHARACTER concatenation is not supported yet')
        case (OP_EQ, OP_NE, OP_LT, OP_LE, OP_GT, OP_GE)
            if (x%ty == TY_L .and. y%ty == TY_L) &
                call error('LOGICAL values are compared with .EQV. or .NEQV., not '//op_symbol(op))
            if (x%ty == TY_STR .or. y%ty == TY_STR) call error('CHARACTER comparisons are not supported yet')
            if (.not. is_numeric(x%ty) .or. .not. is_numeric(y%ty)) &
                call error('cannot compare '//type_name(x%ty)//' with '//type_name(y%ty))
            t = common_type(x%ty, y%ty)
            x = convert(x, t)
            y = convert(y, t)
            v = temp(TY_L)
            pc = emit(compare_op(op, is_int(t)), v%slot, x%slot, y%slot, 0, 0, at_line, at_col)
        case (OP_POW)
            v = gen_power(x, y)
        case default
            if (.not. is_numeric(x%ty) .or. .not. is_numeric(y%ty)) &
                call error('the operands of '//op_symbol(op)//' must be numeric, not '// &
                           type_name(x%ty)//' and '//type_name(y%ty))
            t = common_type(x%ty, y%ty)
            x = convert(x, t)
            y = convert(y, t)
            v = temp(t)
            pc = emit(arith_op(op, is_int(t)), v%slot, x%slot, y%slot, 0, kind_of(t), at_line, at_col)
        end select
    end function gen_binary

    integer function compare_op(op, int_operands) result(code)
        integer, intent(in) :: op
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

    integer function arith_op(op, int_operands) result(code)
        integer, intent(in) :: op
        logical, intent(in) :: int_operands
        select case (op)
        case (OP_ADD); code = merge(OP_IADD, OP_RADD, int_operands)
        case (OP_SUB); code = merge(OP_ISUB, OP_RSUB, int_operands)
        case (OP_MUL); code = merge(OP_IMUL, OP_RMUL, int_operands)
        case default; code = merge(OP_IDIV, OP_RDIV, int_operands)
        end select
    end function arith_op

    ! x ** y: INTEGER ** INTEGER stays INTEGER; REAL ** INTEGER uses repeated
    ! multiplication like compiled code; otherwise both become REAL.
    function gen_power(x0, y0) result(v)
        type(val_t), intent(in) :: x0, y0
        type(val_t) :: v, x, y
        integer :: pc, t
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
            v = temp(x%ty)
            pc = emit(OP_RPOWI, v%slot, x%slot, y%slot, kind_of(y%ty), kind_of(x%ty), at_line, at_col)
        else
            t = common_type(x%ty, y%ty)
            x = convert(x, t)
            y = convert(y, t)
            v = temp(t)
            pc = emit(OP_RPOW, v%slot, x%slot, y%slot, 0, kind_of(t), at_line, at_col)
        end if
    end function gen_power

    ! ------------------------------------------------------------ intrinsic functions
    recursive function gen_call(n) result(v)
        integer, intent(in) :: n
        type(val_t) :: v
        character(:), allocatable :: name
        integer :: nargs, i, a, kind_node, pc, op, f, k, t, id
        integer :: args(16)
        type(val_t) :: x, y

        name = nodes(n)%name
        id = lookup(name)
        if (id > 0) call error('"'//name//'" is a variable; arrays are not supported yet')

        ! Separate positional arguments from the KIND= keyword.
        nargs = 0
        kind_node = 0
        do i = 1, nkids(n)
            a = kid(n, i)
            if (nodes(a)%kind == N_KWARG) then
                select case (nodes(a)%name)
                case ('kind')
                    kind_node = nodes(a)%a
                case ('p', 'r')
                    ! P= and R= are read directly by SELECTED_REAL_KIND.
                    if (name /= 'selected_real_kind') call error_at(a, 'keyword argument '// &
                        upper(nodes(a)%name)//'= is not supported for '//upper(name))
                case default
                    call error_at(a, 'keyword argument '//upper(nodes(a)%name)//'= is not supported for '//upper(name))
                end select
            else
                if (kind_node /= 0) call error_at(a, 'a positional argument cannot follow a keyword argument')
                if (nargs == size(args)) call error('too many arguments')
                nargs = nargs + 1
                args(nargs) = a
            end if
        end do
        call locate(n)

        select case (name)
        case ('abs')
            call want_args(1)
            x = numeric_arg(1)
            v = temp(x%ty)
            pc = emit(merge(OP_IABS, OP_RABS, is_int(x%ty)), v%slot, x%slot, 0, 0, kind_of(x%ty), at_line, at_col)

        case ('sqrt', 'exp', 'log', 'log10', 'sin', 'cos', 'tan', 'asin', 'acos', 'sinh', 'cosh', 'tanh', &
              'aint', 'anint', 'atan')
            if (name == 'atan' .and. nargs == 2) then
                v = real_pair(OP_RATAN2)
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
                case default; f = F_ANINT
                end select
                t = x%ty
                if (kind_node /= 0) t = real_type(supported_kind('REAL'))
                v = temp(t)
                pc = emit(OP_RFUNC, v%slot, x%slot, 0, f, kind_of(x%ty), at_line, at_col)
                if (t /= x%ty) v = convert(v, t)
            end if

        case ('atan2')
            v = real_pair(OP_RATAN2)

        case ('mod', 'modulo', 'sign', 'dim')
            if (name == 'dim') call error('DIM is not supported yet')
            call want_args(2)
            x = numeric_arg(1)
            y = numeric_arg(2)
            if (is_int(x%ty) .neqv. is_int(y%ty)) &
                call error('the arguments of '//upper(name)//' must have the same type')
            t = common_type(x%ty, y%ty)
            if (is_real(t) .and. x%ty /= y%ty) call error('the arguments of '//upper(name)//' must have the same kind')
            x = convert(x, t)
            y = convert(y, t)
            v = temp(t)
            select case (name)
            case ('mod'); op = merge(OP_IMOD, OP_RMOD, is_int(t))
            case ('modulo'); op = merge(OP_IMODULO, OP_RMODULO, is_int(t))
            case default; op = merge(OP_ISIGN, OP_RSIGN, is_int(t))
            end select
            pc = emit(op, v%slot, x%slot, y%slot, 0, kind_of(t), at_line, at_col)

        case ('min', 'max')
            if (nargs < 2) call error(upper(name)//' requires at least two arguments')
            v = numeric_arg(1)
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
                pc = emit(op, v%slot, x%slot, 0, 0, k, at_line, at_col)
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
            v = convert(x, real_type(k))

        case ('huge', 'tiny', 'epsilon', 'kind', 'digits', 'precision', 'range', 'radix', 'bit_size')
            call want_args(1)
            t = arg_type(args(1))
            v = inquiry(name, t)

        case ('selected_int_kind')
            call want_args(1)
            if (int_arg_const(1) <= 9) then
                v = constant_int(4_i8, TY_I4)
            else if (int_arg_const(1) <= 18) then
                v = constant_int(8_i8, TY_I4)
            else
                v = constant_int(-1_i8, TY_I4)
            end if

        case ('selected_real_kind')
            v = selected_real_kind_value()

        case default
            call error('unknown function "'//name//'" (user-defined procedures are not supported yet)')
        end select

    contains

        subroutine want_args(count)
            integer, intent(in) :: count
            if (nargs /= count) call error(upper(name)//' requires '//int_str(int(count, i8))//' argument'// &
                                           trim(merge('s', ' ', count /= 1)))
        end subroutine want_args

        recursive function numeric_arg(i) result(r)
            integer, intent(in) :: i
            type(val_t) :: r
            r = gen_expr(args(i))
            call locate(n)
            if (.not. is_numeric(r%ty)) &
                call error('the arguments of '//upper(name)//' must be numeric, not '//type_name(r%ty))
        end function numeric_arg

        recursive function real_arg(i) result(r)
            integer, intent(in) :: i
            type(val_t) :: r
            r = gen_expr(args(i))
            call locate(n)
            if (.not. is_real(r%ty)) &
                call error('the argument of '//upper(name)//' must be REAL, not '//type_name(r%ty))
        end function real_arg

        recursive function real_pair(code) result(r)
            integer, intent(in) :: code
            type(val_t) :: r, p, q
            integer :: ipc
            call want_args(2)
            p = real_arg(1)
            q = real_arg(2)
            if (p%ty /= q%ty) call error('the arguments of '//upper(name)//' must have the same kind')
            r = temp(p%ty)
            ipc = emit(code, r%slot, p%slot, q%slot, 0, kind_of(p%ty), at_line, at_col)
        end function real_pair

        integer function supported_kind(what) result(kk)
            character(*), intent(in) :: what
            kk = int(const_int(kind_node))
            call locate(n)
            if (kk /= 4 .and. kk /= 8) &
                call error(what//' kind '//int_str(int(kk, i8))//' is not supported (use 4 or 8)')
        end function supported_kind

        integer(i8) function int_arg_const(i)
            integer, intent(in) :: i
            int_arg_const = const_int(args(i))
            call locate(n)
        end function int_arg_const

        function selected_real_kind_value() result(r)
            type(val_t) :: r
            integer(i8) :: prec, rng
            integer :: j, ak
            prec = 0
            rng = 0
            if (nargs > 2) call error('SELECTED_REAL_KIND accepts at most P and R')
            if (nargs >= 1) prec = const_int(args(1))
            if (nargs == 2) rng = const_int(args(2))
            do j = 1, nkids(n)
                ak = kid(n, j)
                if (nodes(ak)%kind == N_KWARG) then
                    select case (nodes(ak)%name)
                    case ('p'); prec = const_int(nodes(ak)%a)
                    case ('r'); rng = const_int(nodes(ak)%a)
                    end select
                end if
            end do
            call locate(n)
            if (prec <= 6 .and. rng <= 37) then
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
        end function selected_real_kind_value

    end function gen_call

    ! Type of an expression without keeping its code (for inquiry functions,
    ! whose argument is not evaluated and may be a variable even in a constant
    ! expression).
    integer function arg_type(a) result(t)
        integer, intent(in) :: a
        integer :: saved, id
        logical :: saved_mode
        type(val_t) :: v
        if (nodes(a)%kind == N_NAME) then
            id = variable(nodes(a)%name)
            t = syms(id)%ty
            return
        end if
        saved = prog%nc
        saved_mode = const_mode
        v = gen_expr(a)
        prog%nc = saved
        const_mode = saved_mode
        t = v%ty
    end function arg_type

    function inquiry(name, t) result(v)
        character(*), intent(in) :: name
        integer, intent(in) :: t
        type(val_t) :: v
        if (name == 'kind') then
            if (t == TY_STR) then
                v = constant_int(1_i8, TY_I4)
            else
                v = constant_int(int(kind_of(t), i8), TY_I4)
            end if
            return
        end if
        if (.not. is_numeric(t)) call error('the argument of '//upper(name)//' must be numeric')
        select case (name)
        case ('huge')
            select case (t)
            case (TY_I4); v = constant_int(int(huge(1_i4), i8), TY_I4)
            case (TY_I8); v = constant_int(huge(1_i8), TY_I8)
            case (TY_R4); v = constant_real(real(huge(1.0_sp), dp), TY_R4)
            case default; v = constant_real(huge(1.0_dp), TY_R8)
            end select
        case ('tiny', 'epsilon')
            if (.not. is_real(t)) call error('the argument of '//upper(name)//' must be REAL')
            if (name == 'tiny') then
                v = constant_real(merge(real(tiny(1.0_sp), dp), tiny(1.0_dp), t == TY_R4), t)
            else
                v = constant_real(merge(real(epsilon(1.0_sp), dp), epsilon(1.0_dp), t == TY_R4), t)
            end if
        case ('digits')
            select case (t)
            case (TY_I4); v = constant_int(int(digits(1_i4), i8), TY_I4)
            case (TY_I8); v = constant_int(int(digits(1_i8), i8), TY_I4)
            case (TY_R4); v = constant_int(int(digits(1.0_sp), i8), TY_I4)
            case default; v = constant_int(int(digits(1.0_dp), i8), TY_I4)
            end select
        case ('precision')
            if (.not. is_real(t)) call error('the argument of PRECISION must be REAL')
            v = constant_int(merge(int(precision(1.0_sp), i8), int(precision(1.0_dp), i8), t == TY_R4), TY_I4)
        case ('range')
            select case (t)
            case (TY_I4); v = constant_int(int(range(1_i4), i8), TY_I4)
            case (TY_I8); v = constant_int(int(range(1_i8), i8), TY_I4)
            case (TY_R4); v = constant_int(int(range(1.0_sp), i8), TY_I4)
            case default; v = constant_int(int(range(1.0_dp), i8), TY_I4)
            end select
        case ('radix')
            v = constant_int(2_i8, TY_I4)
        case default
            if (.not. is_int(t)) call error('the argument of BIT_SIZE must be INTEGER')
            v = constant_int(int(8*kind_of(t), i8), int_type(kind_of(t)))
        end select
    end function inquiry

end module sf_compiler
