! SPDX-License-Identifier: MIT
!> Part of the compiler (see sf_compiler.f90): DO CONCURRENT (F2008), with
!> locality specifiers (F2018) and REDUCE (F2023).
!>
!> The iterations run in order, as gfortran runs them without OpenMP, so
!> results agree with it. The construct becomes nested DO loops over hidden
!> copies of the bounds (evaluated once, before any iteration), in a scope
!> holding the indices, with the mask as an IF. Variables that are LOCAL or
!> LOCAL_INIT are declared again in a BLOCK around each iteration's
!> statements: a BLOCK's variables are new (undefined) on every entry, and a
!> LOCAL_INIT one is then assigned the outer variable's value. SHARED and
!> REDUCE variables are the outer ones (a reduction accumulates directly in
!> iteration order, as gfortran's does). The standard's restrictions on
!> branches, impure references and DEFAULT (NONE) are checked first.
submodule (sf_compiler) sf_compiler_concurrent
    implicit none

    !> `check_body`: the construct, the dc_labels of its statements and the names of
    !> the constructs enclosing the statement being checked.
    integer :: dc_cons = 0, nl = 0, ni = 0
    integer, allocatable :: dc_labels(:)
    character(len=64), allocatable :: inner(:)
    !> `check_default_none`: the names that need no locality.
    character(len=64), allocatable :: dc_own(:)
    integer :: no = 0

contains

    !> The type of index sp of FORALL or DO CONCURRENT header h: the header's
    !> INTEGER kind, or else that of the variable of the same name in the
    !> enclosing scope (cur_scope), which must be a scalar INTEGER.
    module integer function concurrent_index_type(h, sp, what) result(ty)
        integer, value :: h, sp
        character(*), intent(in) :: what
        integer :: id, k
        call locate(sp)
        if (nodes(h)%ival == 1) then
            ty = TY_I4
            if (nodes(h)%b /= 0) then
                k = int(const_int(nodes(h)%b))
                call locate(sp)
                if (k /= 1 .and. k /= 2 .and. k /= 4 .and. k /= 8) call error(kind_message('INTEGER', k))
                ty = int_type(k)
            end if
            return
        end if
        if (what == 'FORALL') then
            ty = TY_I4
            return
        end if
        id = lookup(nodes(sp)%name)
        if (id == 0) then
            if (scopes(cur_scope)%implicit_none) &
                call error('the '//what//' index "'//nodes(sp)%name//'" has no type; declare it, or give the '// &
                           'type in the header, as in ('//'integer :: '//nodes(sp)%name//' = 1:n)'//implicit_hint())
            ty = implicit_type(nodes(sp)%name)
        else
            ty = syms(id)%ty
            if (syms(id)%rank > 0 .or. syms(id)%proc > 0 .or. syms(id)%is_type) ty = TY_NONE
        end if
        if (.not. is_int(ty)) call error('the '//what//' index "'//nodes(sp)%name//'" must be a scalar INTEGER')
    end function concurrent_index_type

    !> DO CONCURRENT construct s: checks its indices and locality specifiers
    !> (LOCAL, LOCAL_INIT, SHARED, REDUCE, DEFAULT(NONE)), evaluates the
    !> bounds once, and compiles it as nested DO loops, the body in a BLOCK
    !> when variables are LOCAL; REDUCE variables are combined with their
    !> operator.
    module recursive subroutine gen_do_concurrent(s)
        integer, value :: s
        integer :: saved, sc, h, loc, i, j, k, sp, id, it, nspec, top, d, v, arm, blk, nloc
        integer, allocatable :: types(:), outer(:), bound(:, :)
        character(:), allocatable :: name
        h = nodes(s)%a
        loc = nodes(s)%c
        nloc = 0
        if (loc /= 0) nloc = nkids(loc)
        nspec = nkids(h)
        saved = cur_scope
        allocate (types(nspec), bound(3, nspec))
        bound = 0
        ! The indices: distinct, not used in the bounds of the same header.
        do i = 1, nspec
            sp = kid(h, i)
            call locate(sp)
            do j = 1, i - 1
                if (nodes(kid(h, j))%name == nodes(sp)%name) &
                    call error('DO CONCURRENT index "'//nodes(sp)%name//'" is given twice')
            end do
            do j = 1, nspec
                if (refers_to(nodes(sp)%a, nodes(kid(h, j))%name) .or. refers_to(nodes(sp)%b, nodes(kid(h, j))%name) &
                    .or. refers_to(nodes(sp)%c, nodes(kid(h, j))%name)) &
                    call error('the bounds of DO CONCURRENT index "'//nodes(sp)%name//'" cannot use the index "'// &
                               nodes(kid(h, j))%name//'" of the same header')
            end do
            types(i) = concurrent_index_type(h, sp, 'DO CONCURRENT')
        end do
        ! The locality specifiers.
        allocate (outer(max(nloc, 1)))
        outer = 0
        do k = 1, nloc
            it = kid(loc, k)
            call locate(it)
            name = nodes(it)%name
            do i = 1, nspec
                if (nodes(kid(h, i))%name == name) &
                    call error('the index "'//name//'" cannot be in a locality specifier')
            end do
            do j = 1, k - 1
                if (nodes(kid(loc, j))%name == name) call error('"'//name//'" is given more than one locality')
            end do
            id = lookup(name)
            if (id == 0) call error('undeclared variable "'//name//'"'//implicit_hint())
            if (.not. is_variable(id)) call error('"'//name//'" is not a variable, so it cannot have a locality')
            outer(k) = id
            select case (int(nodes(it)%ival))
            case (LOC_LOCAL, LOC_LOCAL_INIT)
                if (syms(id)%is_alloc) call error('the ALLOCATABLE variable "'//name//'" cannot be LOCAL or LOCAL_INIT')
                if (syms(id)%intent_in) call error('the INTENT(IN) argument "'//name//'" cannot be LOCAL or LOCAL_INIT')
                if (syms(id)%pres > 0) call error('the OPTIONAL argument "'//name//'" cannot be LOCAL or LOCAL_INIT')
                if (syms(id)%is_class .or. syms(id)%ragged .or. syms(id)%cdeferred) &
                    call error('a LOCAL or LOCAL_INIT variable such as "'//name//'" is not supported yet when it is '// &
                               'polymorphic or of deferred length')
                if (syms(id)%ty == TY_DT .and. syms(id)%is_pointer) &
                    call error('a LOCAL or LOCAL_INIT pointer to a structure ("'//name//'") is not supported yet')
                if (syms(id)%ty == TY_DT) then
                    if (has_alloc_components(syms(id)%dt)) call error('"'//name//'" has ALLOCATABLE components, '// &
                                                                      'so it cannot be LOCAL or LOCAL_INIT')
                end if
            case (LOC_REDUCE)
                call check_reduce(it, id)
            end select
        end do
        call check_body(s)
        if (loc /= 0) then
            if (nodes(loc)%ival == 1) call check_default_none(s)
        end if

        sc = push_scope(saved)
        cur_scope = sc
        do i = 1, nspec
            sp = kid(h, i)
            id = add_symbol(nodes(sp)%name, types(i), new_slot(BANK_INT, nodes(sp)%name, .false.), .false.)
        end do
        ! The bounds, evaluated once, before any iteration.
        do i = 1, nspec
            sp = kid(h, i)
            bound(1, i) = hidden_bound(nodes(sp)%a, types(i))
            bound(2, i) = hidden_bound(nodes(sp)%b, types(i))
            if (nodes(sp)%c /= 0) bound(3, i) = hidden_bound(nodes(sp)%c, types(i))
        end do
        ! The statements of an iteration, in a BLOCK if some variables are LOCAL.
        blk = 0
        do k = 1, nloc
            it = kid(loc, k)
            if (nodes(it)%ival /= LOC_LOCAL .and. nodes(it)%ival /= LOC_LOCAL_INIT) cycle
            if (blk == 0) then
                blk = new_node(N_BLOCK, nodes(s)%line, nodes(s)%col)
                nodes(blk)%ival = 1
            end if
            call import_symbol(outer(k), '$o_'//nodes(it)%name)
            call add_kid(blk, local_decl(it, outer(k)))
        end do
        if (blk /= 0) then
            do k = 1, nloc
                it = kid(loc, k)
                if (nodes(it)%ival /= LOC_LOCAL_INIT) cycle
                call add_kid(blk, assignment(nodes(it)%name, '$o_'//nodes(it)%name, it))
            end do
            do i = 1, nkids(s)
                call add_kid(blk, kid(s, i))
            end do
        end if
        top = new_node(N_ARM, nodes(s)%line, nodes(s)%col)
        if (blk /= 0) then
            call add_kid(top, blk)
        else
            do i = 1, nkids(s)
                call add_kid(top, kid(s, i))
            end do
        end if
        if (nodes(s)%b /= 0) then
            nodes(top)%a = nodes(s)%b
            arm = top
            top = new_node(N_IF, nodes(s)%line, nodes(s)%col)
            call add_kid(top, arm)
        end if
        ! Nested DO loops, the innermost with the construct's name (for CYCLE).
        do i = nspec, 1, -1
            sp = kid(h, i)
            v = new_node(N_NAME, nodes(sp)%line, nodes(sp)%col)
            nodes(v)%name = nodes(sp)%name
            d = new_node(N_DO, nodes(s)%line, nodes(s)%col)
            nodes(d)%a = v
            call set_b(d, name_node(bound(1, i), sp))
            call set_c(d, name_node(bound(2, i), sp))
            if (bound(3, i) /= 0) call set_d(d, name_node(bound(3, i), sp))
            nodes(d)%name = ''
            if (i == nspec) nodes(d)%name = nodes(s)%name
            if (nodes(top)%kind == N_ARM) then
                do j = 1, nkids(top)
                    call add_kid(d, kid(top, j))
                end do
            else
                call add_kid(d, top)
            end if
            nodes(d)%label = 0
            top = d
        end do
        concurrent_depth = concurrent_depth + 1
        call gen_stmt(top)
        concurrent_depth = concurrent_depth - 1
        cur_scope = saved
    contains

        logical function has_alloc_components(dt) result(yes)
            integer, value :: dt
            integer :: m
            yes = .false.
            do m = 1, dtypes(dt)%nleaf
                associate (lf => dtypes(dt)%leaves(m))
                    if (lf%alloc .or. lf%deferred .or. lf%ragged .or. lf%owned) yes = .true.
                end associate
            end do
        end function has_alloc_components

        subroutine check_reduce(it, id)
            integer, value :: it, id
            integer :: ty
            character(:), allocatable :: want
            ty = syms(id)%ty
            want = ''
            select case (nodes(it)%op)
            case (OP_ADD, OP_MUL)
                if (.not. is_numeric(ty)) want = 'numeric'
            case (OP_AND, OP_OR, OP_EQV, OP_NEQV)
                if (.not. is_logical(ty)) want = 'LOGICAL'
            case (RED_MAX, RED_MIN)
                if (.not. (is_int(ty) .or. is_real(ty))) want = 'INTEGER or REAL'
            case default
                if (.not. is_int(ty)) want = 'INTEGER'
            end select
            if (want /= '') call error('the REDUCE variable "'//nodes(it)%name//'" must be '//want//' for its '// &
                                       'operation, not '//type_name(ty))
        end subroutine check_reduce

        !> A hidden variable of type ty holding the value of bound expression e.
        integer function hidden_bound(e, ty) result(id)
            integer, value :: e, ty
            integer :: asg, t
            t = arg_type(e)
            call locate(e)
            if (.not. is_int(t)) call error_at(e, 'the bounds and stride of a DO CONCURRENT index must be INTEGER, '// &
                                               'not '//type_name(t))
            if (rank_of(e) > 0) call error_at(e, 'the bounds and stride of a DO CONCURRENT index must be scalars')
            nhidden = nhidden + 1
            id = add_symbol('$dc'//int_str(int(nhidden, kind=i8)), ty, new_slot(BANK_INT, '', .false.), .false.)
            asg = new_node(N_ASSIGN, nodes(e)%line, nodes(e)%col)
            call set_a(asg, new_node(N_NAME, nodes(e)%line, nodes(e)%col))
            nodes(nodes(asg)%a)%name = syms(id)%name
            nodes(asg)%b = e
            call gen_stmt(asg)
        end function hidden_bound

        integer function name_node(id, at) result(n)
            integer, value :: id, at
            n = new_node(N_NAME, nodes(at)%line, nodes(at)%col)
            nodes(n)%name = syms(id)%name
        end function name_node

        integer function assignment(target, source, at) result(a)
            character(*), intent(in) :: target, source
            integer, value :: at
            a = new_node(N_ASSIGN, nodes(at)%line, nodes(at)%col)
            call set_a(a, new_node(N_NAME, nodes(at)%line, nodes(at)%col))
            nodes(nodes(a)%a)%name = target
            call set_b(a, new_node(N_NAME, nodes(at)%line, nodes(at)%col))
            nodes(nodes(a)%b)%name = source
        end function assignment

    end subroutine gen_do_concurrent

    logical function is_variable(id)
        integer, value :: id
        is_variable = syms(id)%proc == 0 .and. .not. syms(id)%is_param .and. .not. syms(id)%is_type .and. &
                      syms(id)%enum == 0 .and. syms(id)%gen == 0 .and. syms(id)%ieee == 0 .and. &
                      syms(id)%ty /= TY_NONE
    end function is_variable

    !> The declaration of LOCAL variable it, like the outer variable id: of
    !> its type, and of the bounds and length the outer one has.
    integer function local_decl(it, id) result(dn)
        integer, value :: it, id
        integer :: ty, e, shp, r, rg, l, c, clen, arr
        l = nodes(it)%line
        c = nodes(it)%col
        ty = syms(id)%ty
        dn = new_node(N_DECL, l, c)
        if (is_int(ty)) then
            nodes(dn)%op = BASE_INTEGER
            call set_a(dn, dc_int(kind_of(ty), l, c))
        else if (is_real(ty)) then
            nodes(dn)%op = BASE_REAL
            call set_a(dn, dc_int(kind_of(ty), l, c))
        else if (is_complex(ty)) then
            nodes(dn)%op = BASE_COMPLEX
            call set_a(dn, dc_int(kind_of(ty), l, c))
        else if (is_logical(ty)) then
            nodes(dn)%op = BASE_LOGICAL
        else if (ty == TY_STR) then
            nodes(dn)%op = BASE_CHARACTER
            ! The outer variable's declared length (sfort's BLOCKs need constant lengths).
            clen = -1
            if (syms(id)%rank > 0 .and. syms(id)%arr > 0) then
                clen = prog%arrays(syms(id)%arr)%clen
            else if (syms(id)%rank == 0 .and. .not. is_dummy_symbol(id) .and. syms(id)%slot > 0) then
                clen = len(prog%cinit(syms(id)%slot)%s)
            end if
            if (cur_proc > 0) then
                ! In a procedure, declarations in a BLOCK are evaluated on entry.
                call set_c(dn, new_node(N_CALL, l, c))
                nodes(nodes(dn)%c)%name = 'len'
                call add_kid(nodes(dn)%c, dc_name('$o_'//nodes(it)%name, l, c))
            else
                if (clen < 0) call error('a LOCAL or LOCAL_INIT CHARACTER variable such as "'// &
                                         nodes(it)%name//'" must have a constant length, for now')
                call set_c(dn, dc_const(int(clen, kind=i8), l, c))
            end if
        else if (is_enum(ty)) then
            nodes(dn)%op = BASE_DERIVED
            nodes(dn)%name = enums(ty - TY_ENUM0)%name
        else if (ty == TY_DT) then
            nodes(dn)%op = BASE_DERIVED
            nodes(dn)%name = dtypes(syms(id)%dt)%name
        else
            call error('a LOCAL variable of '//type_name(ty)//' is not supported yet')
        end if
        if (syms(id)%is_pointer) nodes(dn)%ival = ior(nodes(dn)%ival, int(DECL_POINTER, kind=i8))
        if (syms(id)%is_target) nodes(dn)%ival = ior(nodes(dn)%ival, int(DECL_TARGET, kind=i8))
        e = new_node(N_ENTITY, l, c)
        nodes(e)%name = nodes(it)%name
        if (syms(id)%rank > 0 .and. .not. (syms(id)%is_pointer .and. syms(id)%ptr_scalar)) then
            ! A pointer has a deferred shape; an array, the outer one's constant bounds.
            arr = syms(id)%arr
            if (.not. syms(id)%is_pointer) then
                if (ty == TY_DT .or. arr == 0) call error('a LOCAL or LOCAL_INIT array of derived type ("'// &
                                                          nodes(it)%name//'") is not supported yet')
                if (.not. prog%arrays(arr)%is_static .and. cur_proc == 0) &
                    call error('a LOCAL or LOCAL_INIT array such as "'//nodes(it)%name//'" must have '// &
                               'constant bounds, for now')
            end if
            shp = new_node(N_SHAPE, l, c)
            do r = 1, syms(id)%rank
                rg = new_node(N_RANGE, l, c)
                if (syms(id)%is_pointer) then
                    continue
                else if (prog%arrays(arr)%is_static) then
                    call set_a(rg, dc_const(prog%arrays(arr)%lo(r), l, c))
                    call set_b(rg, dc_const(prog%arrays(arr)%lo(r) + prog%arrays(arr)%ext(r) - 1, l, c))
                else
                    call set_a(rg, dc_bound('lbound', '$o_'//nodes(it)%name, r, l, c))
                    call set_b(rg, dc_bound('ubound', '$o_'//nodes(it)%name, r, l, c))
                end if
                call add_kid(shp, rg)
            end do
            nodes(e)%b = shp
        end if
        call add_kid(dn, e)
    end function local_decl

    integer function dc_int(k, l, c) result(n)
        integer, value :: k, l, c
        n = new_node(N_INT, l, c)
        nodes(n)%name = int_str(int(k, kind=i8))
        nodes(n)%ival = k
    end function dc_int

    integer function dc_name(nm, l, c) result(n)
        character(*), intent(in) :: nm
        integer, value :: l, c
        n = new_node(N_NAME, l, c)
        nodes(n)%name = nm
    end function dc_name

    !> LBOUND or UBOUND (fn) of array alias in dimension dim.
    integer function dc_bound(fn, alias, dim, l, c) result(n)
        character(*), intent(in) :: fn, alias
        integer, value :: dim, l, c
        n = new_node(N_CALL, l, c)
        nodes(n)%name = fn
        call add_kid(n, dc_name(alias, l, c))
        call add_kid(n, dc_const(int(dim, kind=i8), l, c))
    end function dc_bound

    !> An INTEGER constant, which may be negative.
    integer function dc_const(v, l, c) result(n)
        integer(i8), intent(in) :: v
        integer, value :: l, c
        n = new_node(N_INT, l, c)
        nodes(n)%name = int_str(abs(v))
        nodes(n)%ival = abs(v)
        if (v < 0) then
            n = new_node(N_UNARY, l, c)
            nodes(n)%op = OP_NEG
            call set_a(n, new_node(N_INT, l, c))
            nodes(nodes(n)%a)%name = int_str(abs(v))
            nodes(nodes(n)%a)%ival = abs(v)
        end if
    end function dc_const

    !> Branches out of the construct, RETURN and STOP are not allowed.
    subroutine check_body(s)
        integer, value :: s
        integer :: q
        if (allocated(dc_labels)) deallocate (dc_labels)
        if (allocated(inner)) deallocate (inner)
        allocate (dc_labels(16), inner(16))
        nl = 0
        ni = 0
        dc_cons = s
        do q = 1, nkids(s)
            call collect_labels(kid(s, q))
        end do
        do q = 1, nkids(s)
            call walk(kid(s, q), 0)
        end do
    end subroutine check_body

    recursive subroutine collect_labels(n)
        integer, value :: n
        integer :: m
        integer, allocatable :: tmp(:)
        if (n <= 0) return
        if (nodes(n)%label /= 0) then
            if (nl == size(dc_labels)) then
                allocate (tmp(2*nl))
                tmp(1:nl) = dc_labels(1:nl)
                call move_alloc(tmp, dc_labels)
            end if
            nl = nl + 1
            dc_labels(nl) = nodes(n)%label
        end if
        do m = 1, nkids(n)
            call collect_labels(kid(n, m))
        end do
    end subroutine collect_labels

    !> Check the statements under n for branches out of the DO CONCURRENT
    !> construct (EXIT and CYCLE of loops outside it, GO TO a label outside),
    !> RETURN and STOP; loops is how many loops inside the construct enclose n.
    recursive subroutine walk(n, loops)
        integer, value :: n, loops
        integer :: m, inner_loops
        character(len=64), allocatable :: tmp(:)
        logical :: pushed
        if (n <= 0) return
        call locate(n)
        inner_loops = loops
        pushed = .false.
        select case (nodes(n)%kind)
        case (N_EXIT)
            if (nodes(n)%name == '') then
                if (loops == 0) call error('EXIT cannot leave a DO CONCURRENT construct')
            else if (.not. any(inner(1:ni) == nodes(n)%name)) then
                call error('EXIT cannot leave a DO CONCURRENT construct')
            end if
        case (N_CYCLE)
            if (nodes(n)%name /= '' .and. nodes(n)%name /= nodes(dc_cons)%name) then
                if (.not. any(inner(1:ni) == nodes(n)%name)) &
                    call error('CYCLE cannot leave a DO CONCURRENT construct')
            end if
        case (N_RETURN)
            call error('RETURN is not allowed in a DO CONCURRENT construct')
        case (N_STOP)
            if (nodes(n)%ival /= 1) call error('STOP is not allowed in a DO CONCURRENT construct; ERROR STOP is')
        case (N_GOTO)
            if (nodes(n)%op == 1) then
                do m = 1, nkids(n)
                    call check_label(int(nodes(kid(n, m))%ival))
                end do
            else
                call check_label(int(nodes(n)%ival))
            end if
        case (N_ARITH_IF)
            do m = 1, nkids(n)
                call check_label(int(nodes(kid(n, m))%ival))
            end do
        case (N_DO, N_DO_WHILE, N_DO_FOREVER, N_DO_CONCURRENT)
            inner_loops = loops + 1
            pushed = .true.
        case (N_IF, N_SELECT, N_BLOCK, N_ASSOCIATE, N_SELECT_TYPE, N_WHERE, N_FORALL)
            pushed = .true.
        end select
        if (pushed) then
            if (ni == size(inner)) then
                allocate (tmp(2*ni))
                tmp(1:ni) = inner(1:ni)
                call move_alloc(tmp, inner)
            end if
            ni = ni + 1
            inner(ni) = ''
            if (allocated(nodes(n)%name)) inner(ni) = nodes(n)%name
        end if
        do m = 1, nkids(n)
            call walk(kid(n, m), inner_loops)
        end do
        if (pushed) ni = ni - 1
    end subroutine walk

    subroutine check_label(lbl)
        integer, value :: lbl
        if (.not. any(dc_labels(1:nl) == lbl)) &
            call error('GO TO cannot branch out of a DO CONCURRENT construct (to label '// &
                       int_str(int(lbl, kind=i8))//')')
    end subroutine check_label

    !> DEFAULT (NONE): every variable used in the statements has a locality,
    !> except the indices and the variables of the construct's own BLOCKs,
    !> DO CONCURRENT headers and implied DOs.
    subroutine check_default_none(s)
        integer, value :: s
        integer :: q
        if (allocated(dc_own)) deallocate (dc_own)
        allocate (dc_own(16))
        no = 0
        do q = 1, nkids(nodes(s)%a)
            call add_own(nodes(kid(nodes(s)%a, q))%name)
        end do
        do q = 1, nkids(nodes(s)%c)
            call add_own(nodes(kid(nodes(s)%c, q))%name)
        end do
        do q = 1, nkids(s)
            call walk_names(kid(s, q))
        end do
    end subroutine check_default_none

    subroutine add_own(nm)
        character(*), intent(in) :: nm
        character(len=64), allocatable :: tmp(:)
        if (no == size(dc_own)) then
            allocate (tmp(2*no))
            tmp(1:no) = dc_own(1:no)
            call move_alloc(tmp, dc_own)
        end if
        no = no + 1
        dc_own(no) = nm
    end subroutine add_own

    !> For check_default_none: the names under n used as variables, each
    !> checked to have a locality, other than those the construct itself
    !> declares (in its BLOCKs, nested DO CONCURRENT headers and implied DOs).
    recursive subroutine walk_names(n)
        integer, value :: n
        integer :: m, mark, e, idn
        if (n <= 0) return
        mark = no
        select case (nodes(n)%kind)
        case (N_BLOCK)
            do m = 1, nkids(n)
                if (nodes(kid(n, m))%kind /= N_DECL) cycle
                do e = 1, nkids(kid(n, m))
                    call add_own(nodes(kid(kid(n, m), e))%name)
                end do
            end do
        case (N_DO_CONCURRENT)
            do m = 1, nkids(nodes(n)%a)
                call add_own(nodes(kid(nodes(n)%a, m))%name)
            end do
        case (N_IMPLIED_DO)
            call add_own(nodes(nodes(n)%a)%name)
        case (N_NAME, N_CALL)
            if (.not. any(dc_own(1:no) == nodes(n)%name)) then
                idn = lookup(nodes(n)%name)
                if (idn > 0) then
                    if (is_variable(idn)) then
                        call locate(n)
                        call error('"'//nodes(n)%name//'" needs a locality (LOCAL, LOCAL_INIT, SHARED or '// &
                                   'REDUCE), since the DO CONCURRENT construct has DEFAULT (NONE)')
                    end if
                end if
            end if
        end select
        if (nodes(n)%kind /= N_DECL) then
            call walk_names(nodes(n)%a)
            call walk_names(nodes(n)%b)
            call walk_names(nodes(n)%c)
            call walk_names(nodes(n)%d)
            do m = 1, nkids(n)
                call walk_names(kid(n, m))
            end do
        end if
        no = mark
    end subroutine walk_names

end submodule sf_compiler_concurrent
