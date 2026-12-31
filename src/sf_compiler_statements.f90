! SPDX-License-Identifier: MIT
!> Part of the compiler (see sf_compiler.f90): statements.
submodule (sf_compiler) sf_compiler_statements
    implicit none

contains

    ! ------------------------------------------------------------ declarations
    !> TYPEOF(x) or CLASSOF(x) (F2023) that the parser left (x declared
    !> elsewhere, as by USE): declaration d gets x's type from its symbol, a
    !> CHARACTER one the length LEN(x) (or deferred, if x's is).
    module subroutine typeof_from_symbol(d)
        integer, value :: d
        integer :: id, ty, k
        character(:), allocatable :: x
        logical :: classof
        if (nodes(d)%op /= BASE_TYPEOF) return
        x = nodes(d)%name
        classof = iand(nodes(d)%ival, int(DECL_CLASS, kind=i8)) /= 0
        id = lookup(x)
        if (id == 0) call error_at(d, '"'//x//'" must be declared before TYPEOF('//x//') or CLASSOF('//x//')')
        if (syms(id)%proc > 0 .or. syms(id)%is_type) &
            call error_at(d, 'TYPEOF and CLASSOF need a variable or named constant, and "'//x//'" is not')
        ty = syms(id)%ty
        if (classof .and. ty /= TY_DT) &
            call error_at(d, 'CLASSOF needs an object of derived type, and "'//x//'" is not')
        if (ty == TY_DT) then
            if (syms(id)%is_any) call error_at(d, 'TYPEOF cannot name the unlimited polymorphic "'//x//'"')
            nodes(d)%op = BASE_DERIVED
            nodes(d)%name = dtypes(syms(id)%dt)%name
            return
        end if
        if (ty == TY_STR) then
            nodes(d)%op = BASE_CHARACTER
            if (syms(id)%cdeferred .or. (syms(id)%rank > 0 .and. syms(id)%is_alloc)) then
                nodes(d)%ival = ior(nodes(d)%ival, int(DECL_LEN_COLON, kind=i8))
            else if (.not. is_dummy_or_result(x) .and. known_len() >= 0) then
                k = new_node(N_INT, nodes(d)%line, nodes(d)%col)
                nodes(k)%name = int_str(int(known_len(), kind=i8))
                nodes(d)%c = k
            else
                k = new_node(N_CALL, nodes(d)%line, nodes(d)%col)
                nodes(k)%name = 'len'
                call add_kid(k, name_node_of(id))
                nodes(d)%c = k
            end if
            return
        end if
        if (is_logical(ty)) then
            nodes(d)%op = BASE_LOGICAL
        else if (is_complex(ty)) then
            nodes(d)%op = BASE_COMPLEX
        else if (is_real(ty)) then
            nodes(d)%op = BASE_REAL
        else if (is_int(ty)) then
            nodes(d)%op = BASE_INTEGER
        else
            call error_at(d, 'TYPEOF('//x//') is not supported yet for its type')
        end if
        k = new_node(N_INT, nodes(d)%line, nodes(d)%col)
        nodes(k)%name = int_str(int(kind_of(ty), kind=i8))
        nodes(d)%a = k
    contains
        !> A fixed CHARACTER length of x, or -1.
        integer function known_len() result(n)
            n = -1
            if (syms(id)%rank > 0) then
                if (syms(id)%arr > 0) n = prog%arrays(syms(id)%arr)%clen
            else if (syms(id)%slot > 0) then
                if (allocated(prog%cinit(syms(id)%slot)%s)) n = len(prog%cinit(syms(id)%slot)%s)
            end if
        end function known_len
    end subroutine typeof_from_symbol

    !> A type declaration statement s (N_DECL): each entity becomes a symbol of
    !> its type, kind and rank, with its storage (a slot, an array, or for a
    !> derived type its leaves), its attributes, and its initial value; also
    !> named constants and enumeration types. (A procedure's dummies and
    !> result were declared with its signature.)
    module recursive subroutine declare(s)
        integer, value :: s
        logical :: keep
        integer :: base, k, ty, i, e, id, slot, shape, pc, enum_ty
        logical :: is_param, is_alloc
        character(:), allocatable :: name
        call note_coshapes(s)
        call typeof_from_symbol(s)
        ! Array bounds (F2023): a(lo:hi), lo and hi rank-1 arrays.
        if (nodes(s)%b /= 0) call expand_bounds(nodes(s)%b)
        do i = 1, nkids(s)
            if (nodes(kid(s, i))%b /= 0) call expand_bounds(nodes(kid(s, i))%b)
        end do
        if (iand(int(nodes(s)%ival), DECL_KIND + DECL_LEN) /= 0) &
            call error_at(s, 'KIND and LEN are only for the type parameters of a parameterized derived type')
        enum_ty = 0
        if (nodes(s)%op == BASE_DERIVED) enum_ty = enum_decl_type(nodes(s)%name)
        do i = 1, nkids(s)
            e = kid(s, i)
            if (is_dummy_or_result(nodes(e)%name)) cycle
            shape = nodes(e)%b
            if (shape == 0) shape = nodes(s)%b
            call locate(e)
            if (shape /= 0) then
                if (nodes(shape)%ival == 1) call error_at(e, 'only a dummy argument can be assumed-rank, (..)')
            end if
            call check_volatile_contiguous(int(nodes(s)%ival), shape, nodes(e)%name, .false., in_pure())
        end do
        if (nodes(s)%op == BASE_DERIVED .and. enum_ty == 0) then
            call declare_dt(s)
            call mark_targets()
            call mark_contiguous()
            return
        end if
        if (nodes(s)%op == BASE_PROCEDURE) then
            call declare_procvar(s)
            return
        end if
        base = nodes(s)%op
        ! EXTERNAL name, without a type: nothing to declare here.
        if (base == BASE_IMPLICIT .and. iand(int(nodes(s)%ival), DECL_EXTERNAL) /= 0) then
            ! It declares an external procedure here (for IMPLICIT NONE (EXTERNAL)).
            do i = 1, nkids(s)
                if (is_dummy_or_result(nodes(kid(s, i))%name)) cycle
                id = find_in_scope(ext_scope, nodes(kid(s, i))%name)
                if (id > 0) then
                    if (syms(id)%proc > 0) call declare_external_here(id, .false.)
                end if
            end do
            return
        end if
        if (base == BASE_IMPLICIT) then
            if (all([(is_dummy_or_result(nodes(kid(s, i))%name), i=1, nkids(s))])) then
                ! (Attributes of dummies or the result, as dimension zz(3) for a
                ! result whose type the FUNCTION statement gives: declared with
                ! the signature.)
                if (iand(int(nodes(s)%ival), DECL_ALLOCATABLE) /= 0) &
                    call std_require(2003, 'an ALLOCATABLE dummy argument or function result', nodes(s)%line, &
                                     nodes(s)%col)
                return
            end if
            ! (The implicit type and kind of the name, by IMPLICIT too.)
            call implicit_decl(s, base, k)
            if (base == BASE_DERIVED) return
        else
            select case (base)
            case (BASE_DOUBLE, BASE_DCOMPLEX); k = 8
            case (BASE_CHARACTER); k = 1
            case default; k = 4
            end select
            if (nodes(s)%a /= 0) k = int(const_int(nodes(s)%a))
        end if
        call locate(s)
        select case (base)
        case (BASE_CHARACTER)
            if (k /= 1) call error('CHARACTER kind '//int_str(int(k, kind=i8))//' is not supported (use 1)')
            ty = TY_STR
        case (BASE_INTEGER)
            if (k /= 1 .and. k /= 2 .and. k /= 4 .and. k /= 8) call error(kind_message('INTEGER', k))
            ty = int_type(k)
        case (BASE_REAL, BASE_DOUBLE)
            if (k /= 4 .and. k /= 8 .and. k /= 16) call error(kind_message('REAL', k))
            ty = real_type(k)
        case (BASE_COMPLEX, BASE_DCOMPLEX)
            if (k /= 4 .and. k /= 8 .and. k /= 16) call error(kind_message('COMPLEX', k))
            ty = complex_type(k)
        case default
            if (k /= 1 .and. k /= 2 .and. k /= 4 .and. k /= 8) &
                call error('LOGICAL kind '//int_str(int(k, kind=i8))//' is not supported; sfort has LOGICAL kinds 1, 2, '// &
                           '4 and 8')
            ty = logical_type(k)
        end select
        ! TYPE(name) of an enumeration type: stored as INTEGER(4) ordinals.
        if (enum_ty /= 0) ty = enum_ty
        is_param = iand(int(nodes(s)%ival), DECL_PARAMETER) /= 0
        is_alloc = iand(int(nodes(s)%ival), DECL_ALLOCATABLE) /= 0
        ! (A deferred length is for ALLOCATABLE entities and pointers.)
        call char_length(s, is_param, is_alloc .or. iand(int(nodes(s)%ival), DECL_POINTER) /= 0)
        do i = 1, nkids(s)
            e = kid(s, i)
            call locate(e)
            name = nodes(e)%name
            ! A function's arguments and result were declared with its signature.
            if (is_dummy_or_result(name)) then
                if (is_alloc) call std_require(2003, 'an ALLOCATABLE dummy argument or function result', &
                                               nodes(e)%line, nodes(e)%col)
                cycle
            end if
            if (intrinsic_type_decl(s, e)) cycle
            if (external_type_decl(s, e, ty)) cycle
            if (iand(int(nodes(s)%ival), DECL_INTENT_IN + DECL_INTENT_OUT + DECL_INTENT_INOUT) /= 0) &
                call error('"'//name//'" is not a dummy argument, so it cannot have INTENT')
            if (iand(int(nodes(s)%ival), DECL_OPTIONAL) /= 0) &
                call error('"'//name//'" is not a dummy argument, so it cannot be OPTIONAL')
            id = lookup(name)
            if (id > 0) then
                if (syms(id)%scope == cur_scope) call error('"'//name//'" is already declared')
            end if
            ! A local with an initializer or SAVE keeps its value between calls
            ! (only in an impure procedure).
            static_decl = cur_proc == 0 .or. is_param .or. iand(int(nodes(s)%ival), DECL_SAVE) /= 0 .or. &
                          nodes(e)%a /= 0
            ! (-fno-automatic: every local of a procedure neither RECURSIVE
            ! nor PURE, as if SAVE, where its size is constant.)
            if (no_automatic .and. .not. static_decl) static_decl = saved_by_option()
            ! A SAVE variable of a recursive procedure is shared by its
            ! activations: its frame keeps it.
            keep = .false.
            if (cur_proc > 0 .and. .not. is_param .and. static_decl) keep = procs(cur_proc)%recursive
            if (in_pure() .and. .not. is_param .and. (nodes(e)%a /= 0 .or. iand(int(nodes(s)%ival), DECL_SAVE) /= 0)) &
                call error('local variable "'//name//'" of '//unit_name()//' cannot have an initializer or SAVE, '// &
                           'which would keep its value between calls')
            shape = nodes(e)%b
            if (shape == 0) shape = nodes(s)%b
            if (iand(int(nodes(s)%ival), DECL_POINTER) /= 0) then
                if (keep) call error('a SAVE pointer of a recursive procedure is not supported yet')
                if (in_pure() .and. static_decl .and. cur_proc > 0) &
                    call error('local variable "'//name//'" of '//unit_name()//' cannot have an initializer or SAVE')
                call declare_pointer(e, name, ty, shape, decl_clen, int(nodes(s)%ival))
                call set_access(name, int(nodes(s)%ival))
                call set_protected(name, int(nodes(s)%ival))
                cycle
            end if
            if (shape /= 0) then
                call declare_array(e, name, ty, shape, is_param, is_alloc)
                if (keep) call frame_keep(0, syms(find_in_scope(cur_scope, name))%arr)
                call set_access(name, int(nodes(s)%ival))
                call set_protected(name, int(nodes(s)%ival))
                cycle
            end if
            if (ty == TY_STR .and. len_is_star .and. .not. is_param) &
                call error('only a PARAMETER or a dummy argument can have an assumed length (len=*); "'// &
                           name//'" is neither')
            if (is_alloc .and. .not. (ty == TY_STR .and. len_is_colon)) then
                ! An ALLOCATABLE scalar: an ALLOCATABLE array of one element.
                shape = new_node(N_SHAPE, nodes(e)%line, nodes(e)%col)
                call add_kid(shape, new_node(N_RANGE, nodes(e)%line, nodes(e)%col))
                call declare_array(e, name, ty, shape, is_param, is_alloc)
                id = find_in_scope(cur_scope, name)
                syms(id)%alloc_scalar = .true.
                prog%arrays(syms(id)%arr)%is_scalar = .true.
                if (keep) call frame_keep(0, syms(id)%arr)
                call set_access(name, int(nodes(s)%ival))
                call set_protected(name, int(nodes(s)%ival))
                cycle
            end if
            if (nodes(e)%a /= 0) then
                if (nodes(e)%ival == 2) then
                    if (.not. is_int(arg_type(nodes(e)%a))) &
                        call error_at(nodes(e)%a, 'enumerator "'//name//'" must have an INTEGER value')
                    call locate(e)
                end if
                slot = const_value(nodes(e)%a, ty, name)
                ! A CHARACTER constant takes the declared length (or its own for len=*).
                if (ty == TY_STR .and. decl_clen >= 0) &
                    prog%cinit(slot)%s = fit_text(prog%cinit(slot)%s, decl_clen)
            else if (ty == TY_STR) then
                slot = new_slot(BANK_CHAR, name, .false., sval=repeat(' ', max(decl_clen, 0)))
                if (.not. static_decl) then
                    if (decl_len_node /= 0) then
                        call init_length(slot, decl_len_node)
                        if (finit_char .and. .not. decl_in_module) &
                            pc = emit(OP_UNDEF, 0, slot, BANK_CHAR, 1, 0, at_line, at_col)
                    else
                        pc = emit(OP_UNDEF, 0, slot, BANK_CHAR, merge(1, 0, .not. decl_in_module), 0, at_line, at_col)
                    end if
                else if (.not. decl_in_module .and. .not. is_param) then
                    call finit_static(BANK_CHAR, slot)
                end if
            else
                slot = new_slot(bank_of(ty), name, .false.)
                ! Locals of a function are undefined on every entry (or take
                ! their -finit-... value: c = 1).
                if (.not. static_decl) then
                    pc = emit(OP_UNDEF, 0, slot, bank_of(ty), merge(1, 0, .not. decl_in_module), 0, at_line, at_col)
                else if (.not. decl_in_module .and. .not. is_param) then
                    call finit_static(bank_of(ty), slot)
                end if
            end if
            id = add_symbol(name, ty, slot, is_param)
            syms(id)%cdeferred = ty == TY_STR .and. len_is_colon
            if (keep) call frame_keep(bank_of(ty), slot)
            call set_access(name, int(nodes(s)%ival))
            call set_protected(name, int(nodes(s)%ival))
        end do
        call mark_targets()
        call mark_contiguous()
    contains
        !> Whether -fno-automatic makes entity e of declaration s static: a
        !> local of a procedure neither RECURSIVE nor PURE, of constant size
        !> (CHARACTER length and array bounds).
        logical function saved_by_option() result(yes)
            integer :: sh, dm, sp
            yes = .false.
            if (cur_proc <= 0 .or. is_param) return
            if (procs(cur_proc)%recursive .or. in_pure()) return
            if (decl_len_node /= 0) return
            sh = nodes(e)%b
            if (sh == 0) sh = nodes(s)%b
            if (sh /= 0 .and. .not. is_alloc) then
                do dm = 1, nkids(sh)
                    sp = kid(sh, dm)
                    if (nodes(sp)%kind == N_RANGE) then
                        if (nodes(sp)%b == 0 .or. nodes(sp)%ival /= 0) return
                        if (.not. is_const_scalar(nodes(sp)%b)) return
                        if (nodes(sp)%a /= 0) then
                            if (.not. is_const_scalar(nodes(sp)%a)) return
                        end if
                    else if (.not. is_const_scalar(sp)) then
                        return
                    end if
                end do
            end if
            yes = .true.
        end function saved_by_option

        subroutine mark_contiguous()
            integer :: q, qid
            if (iand(int(nodes(s)%ival), DECL_CONTIGUOUS) == 0) return
            do q = 1, nkids(s)
                qid = find_in_scope(cur_scope, nodes(kid(s, q))%name)
                if (qid > 0) syms(qid)%contiguous = .true.
            end do
        end subroutine mark_contiguous

        subroutine mark_targets()
            integer :: j, t
            if (iand(int(nodes(s)%ival), DECL_TARGET) /= 0) then
                do j = 1, nkids(s)
                    t = find_in_scope(cur_scope, nodes(kid(s, j))%name)
                    if (t > 0) syms(t)%is_target = .true.
                end do
            end if
        end subroutine mark_targets
    end subroutine declare

    !> The CHARACTER length of declaration s, into decl_clen and friends. A
    !> constant length is evaluated now; in a procedure a length that depends
    !> on the arguments is computed on entry (decl_len_node).
    module subroutine char_length(s, is_param, is_alloc)
        integer, value :: s
        logical, intent(in) :: is_param, is_alloc
        integer(i8) :: n
        decl_clen = 1
        decl_len_node = 0
        len_is_star = iand(int(nodes(s)%ival), DECL_LEN_STAR) /= 0
        len_is_colon = iand(int(nodes(s)%ival), DECL_LEN_COLON) /= 0
        if (nodes(s)%op /= BASE_CHARACTER) return
        call locate(s)
        if (len_is_colon) then
            if (.not. is_alloc) call error('a CHARACTER entity of deferred length (len=:) must be ALLOCATABLE '// &
                                           'or a POINTER')
            decl_clen = -1
        else if (len_is_star) then
            ! Checked per entity: only PARAMETERs and dummy arguments may have it.
            decl_clen = -1
        else if (nodes(s)%c /= 0) then
            ! (A constant length is known now, also in a procedure, as COMMON
            ! needs: CHARACTER FMT*7.)
            if (cur_proc > 0 .and. .not. is_param .and. iand(int(nodes(s)%ival), DECL_SAVE) == 0 .and. &
                .not. is_const_scalar(nodes(s)%c)) then
                decl_clen = -1
                decl_len_node = nodes(s)%c
            else
                n = const_int(nodes(s)%c)
                call locate(s)
                if (n > 100000000_i8) call error('the CHARACTER length is too large')
                decl_clen = int(max(n, 0_i8))
            end if
        end if
    end subroutine char_length

    !> On entry to a procedure, CHARACTER slot gets the length given by
    !> expression len_node, as blanks (still undefined).
    !> A COMMON statement of the unit being compiled, applied at the end of its
    !> specification part (its objects may be declared after it).
    module subroutine pend_common(s)
        integer, value :: s
        integer, allocatable :: tmp(:)
        if (.not. allocated(pend_commons)) allocate (pend_commons(8))
        if (npend_common == size(pend_commons)) then
            allocate (tmp(2*npend_common))
            tmp(1:npend_common) = pend_commons(1:npend_common)
            call move_alloc(tmp, pend_commons)
        end if
        npend_common = npend_common + 1
        pend_commons(npend_common) = s
    end subroutine pend_common

    !> An EQUIVALENCE statement of the unit being compiled, applied with its
    !> COMMON statements (by apply_commons).
    module subroutine pend_equivalence(s)
        integer, value :: s
        if (.not. allocated(pend_equivs)) allocate (pend_equivs(0))
        pend_equivs = [pend_equivs(1:npend_equiv), s]
        npend_equiv = npend_equiv + 1
    end subroutine pend_equivalence

    !> The COMMON objects of the unit: each the variable of that name, now
    !> the storage of its block's object in that position, which every unit
    !> with the block shares (created the first time). Scalars of one type in
    !> every unit; not arrays yet.
    !> A name assigned to (or a DO variable) in unit f that the unit does not
    !> declare is a variable of the unit, implicitly typed, even where an
    !> external procedure of the file has that name: old code has KM a local
    !> INTEGER in one unit and COMPLEX FUNCTION KM elsewhere. So is such a
    !> name passed as an actual argument: only EXTERNAL would make it the
    !> procedure. Each such name
    !> becomes a variable before the unit's statements are compiled, so that
    !> a use of it before the assignment (in a loop) finds it too.
    module subroutine shadow_externals(f)
        integer, value :: f
        integer :: k
        if (scopes(unit_scope)%implicit_none) return
        do k = 1, nkids(f)
            if (nodes(kid(f, k))%kind == N_CONTAINS) exit
            call walk(kid(f, k))
        end do
    contains
        !> The variables assigned to under n (assignments, DO loops), and the
        !> names passed as actual arguments.
        recursive subroutine walk(n)
            integer, value :: n
            integer :: j
            if (n <= 0) return
            select case (nodes(n)%kind)
            case (N_ASSIGN, N_DO)
                call local(nodes(n)%a)
            case (N_CALL_STMT, N_CALL)
                do j = 1, nkids(n)
                    call local(kid(n, j))
                end do
            case (N_FUNCTION)
                return
            end select
            do j = 1, nkids(n)
                call walk(kid(n, j))
            end do
        end subroutine walk

        !> Target t: a name of an external procedure of the file, undeclared
        !> in the unit, made a variable of it.
        subroutine local(t)
            integer, value :: t
            integer :: id, ty, saved
            if (t <= 0) return
            if (nodes(t)%kind /= N_NAME) return
            id = lookup(nodes(t)%name)
            if (id == 0) return
            if (syms(id)%proc == 0 .or. syms(id)%scope == unit_scope) return
            if (scopes(syms(id)%scope)%parent /= 0 .or. syms(id)%is_global .or. syms(id)%iface) return
            ty = implicit_type(nodes(t)%name)
            saved = cur_scope
            cur_scope = unit_scope
            id = add_symbol(nodes(t)%name, ty, new_slot(bank_of(ty), nodes(t)%name, .false.), .false.)
            cur_scope = saved
            call implicit_finit(id)
        end subroutine local
    end subroutine shadow_externals

    module subroutine apply_commons()
        integer :: i, g, j, x, id, k, slot, bi, nseen, ty
        character(:), allocatable :: key
        !> The blocks seen in the unit, and how many objects each has had: a
        !> block may be continued by another COMMON statement, COMMON /B/ X
        !> ... COMMON /B/ Y, Y the second object.
        type(name_t), allocatable :: seen(:)
        integer, allocatable :: count(:)
        !> A sequenced block: the offset (storage units) of the next object.
        integer(i8), allocatable :: next_off(:)
        allocate (seen(0), count(0), next_off(0))
        nseen = 0
        do i = 1, npend_common
            do g = 1, nkids(pend_commons(i))
                bi = 0
                do k = 1, nseen
                    if (seen(k)%s == nodes(kid(pend_commons(i), g))%name) bi = k
                end do
                if (bi == 0) then
                    seen = [seen, name_t(nodes(kid(pend_commons(i), g))%name)]
                    count = [count, 0]
                    next_off = [next_off, 0_i8]
                    nseen = nseen + 1
                    bi = nseen
                end if
                do j = 1, nkids(kid(pend_commons(i), g))
                    x = kid(kid(pend_commons(i), g), j)
                    call locate(x)
                    id = find_in_scope(cur_scope, nodes(x)%name)
                    if (id == 0 .and. .not. scopes(cur_scope)%implicit_none) then
                        ! (A scalar typed implicitly, declared by the COMMON
                        ! statement.)
                        ty = implicit_type(nodes(x)%name)
                        id = add_symbol(nodes(x)%name, ty, new_slot(bank_of(ty), nodes(x)%name, .false.), .false.)
                    end if
                    if (id == 0) call error_at(x, '"'//nodes(x)%name//'" in a COMMON statement is not declared'// &
                                               implicit_hint())
                    count(bi) = count(bi) + 1
                    key = nodes(kid(pend_commons(i), g))%name//'#'//int_str(int(count(bi), kind=i8))
                    syms(id)%in_common = .true.
                    if (sequenced(seen(bi)%s) > 0) then
                        call seq_object(x, id, sequenced(seen(bi)%s), next_off(bi))
                        cycle
                    end if
                    if (syms(id)%rank > 0) then
                        call common_array(x, id, key)
                        cycle
                    end if
                    if (syms(id)%ty == TY_DT) &
                        call error_at(x, 'COMMON objects of '//type_name(syms(id)%ty)//' are not supported yet')
                    if (syms(id)%ty == TY_STR .and. syms(id)%cdeferred) &
                        call error_at(x, '"'//syms(id)%name//'" cannot be in a COMMON block')
                    if (syms(id)%ptr_scalar .and. .not. is_dummy_or_result(syms(id)%name)) then
                        call common_pointer(x, id, key)
                        cycle
                    end if
                    if (syms(id)%is_param .or. syms(id)%is_pointer .or. syms(id)%is_alloc .or. syms(id)%proc /= 0 .or. &
                        syms(id)%slot <= 0 .or. is_dummy_or_result(syms(id)%name)) &
                        call error_at(x, '"'//syms(id)%name//'" cannot be in a COMMON block')
                    slot = 0
                    do k = 1, ncommon_obj
                        if (common_key(k)%s == key) then
                            if (common_slot(k) < 0) &
                                call error_at(x, '"'//syms(id)%name//'" is a scalar, but this object of the '// &
                                              'COMMON block is an array elsewhere; that is not supported yet')
                            if (common_ty(k) /= syms(id)%ty) &
                                call error_at(x, '"'//syms(id)%name//'" is '//type_name(syms(id)%ty)// &
                                              ', but this object of the COMMON block is '//type_name(common_ty(k))// &
                                              ' elsewhere; storage shared by different types is not supported')
                            slot = common_slot(k)
                            if (syms(id)%ty == TY_STR) then
                                if (len(prog%cinit(slot)%s) /= len(prog%cinit(syms(id)%slot)%s)) &
                                    call error_at(x, '"'//syms(id)%name//'" has a different length from this object '// &
                                                  'of the COMMON block elsewhere; that is not supported yet')
                            end if
                        end if
                    end do
                    if (slot == 0 .and. syms(id)%ty == TY_STR) then
                        ! (Its length: that of the declaration.)
                        slot = new_slot(BANK_CHAR, syms(id)%name, .false., sval=prog%cinit(syms(id)%slot)%s)
                        call add_common(key, slot, syms(id)%ty)
                    else if (slot == 0) then
                        slot = new_slot(bank_of(syms(id)%ty), syms(id)%name, .false.)
                        call add_common(key, slot, syms(id)%ty)
                    end if
                    syms(id)%slot = slot
                end do
            end do
        end do
        npend_common = 0
        ! Then the EQUIVALENCE statements, which may name COMMON objects.
        do i = 1, npend_equiv
            call gen_equivalence(pend_equivs(i))
        end do
        npend_equiv = 0
    contains
        !> Object id (node x) of sequenced block b, at storage unit off (then
        !> after it): a name of the elements of the block's array of its type
        !> there.
        subroutine seq_object(x, id, b, off)
            integer, value :: x, id, b
            integer(i8), intent(inout) :: off
            integer(i8) :: lo(MAX_RANK), ext(MAX_RANK), n
            integer :: r
            if (syms(id)%is_param .or. syms(id)%is_pointer .or. syms(id)%is_alloc .or. syms(id)%proc /= 0 .or. &
                is_dummy_or_result(syms(id)%name)) &
                call error_at(x, '"'//syms(id)%name//'" cannot be in a COMMON block')
            r = syms(id)%rank
            n = 1
            if (r > 0) then
                call const_shape(x, id, lo, ext)
                n = product(ext(1:r))
            end if
            call seq_place(x, id, b, off, n, lo, ext)
            off = off + n*storage_units(x, syms(id)%ty)
        end subroutine seq_object

        !> Array id in a COMMON block (its object key): every unit's array of
        !> that object is one static array (entered as -its number), of the
        !> same type and shape in each.
        subroutine common_array(x, id, key)
            integer, value :: x, id
            character(*), intent(in) :: key
            integer :: sh, r, dm, spec, k, arr
            integer(i8) :: lo(MAX_RANK), ext(MAX_RANK), hi
            sh = syms(id)%decl_shape
            if (syms(id)%ty == TY_DT) &
                call error_at(x, 'COMMON objects of '//type_name(syms(id)%ty)//' are not supported yet')
            if (syms(id)%ty == TY_STR .and. prog%arrays(syms(id)%arr)%clen < 0) &
                call error_at(x, '"'//syms(id)%name//'" cannot be in a COMMON block')
            if (syms(id)%is_pointer .and. .not. syms(id)%is_param .and. syms(id)%proc == 0 .and. &
                .not. is_dummy_or_result(syms(id)%name)) then
                call common_pointer(x, id, key)
                return
            end if
            if (sh == 0 .or. syms(id)%is_param .or. syms(id)%is_pointer .or. syms(id)%is_alloc .or. &
                is_dummy_or_result(syms(id)%name)) &
                call error_at(x, '"'//syms(id)%name//'" cannot be in a COMMON block')
            r = syms(id)%rank
            do dm = 1, r
                spec = kid(sh, dm)
                if (nodes(spec)%kind == N_RANGE) then
                    if (nodes(spec)%ival /= 0 .or. nodes(spec)%b == 0) &
                        call error_at(x, 'an array in a COMMON block needs an explicit shape')
                    lo(dm) = 1
                    if (nodes(spec)%a /= 0) lo(dm) = const_int(nodes(spec)%a)
                    hi = const_int(nodes(spec)%b)
                else
                    lo(dm) = 1
                    hi = const_int(spec)
                end if
                ext(dm) = max(hi - lo(dm) + 1, 0_i8)
            end do
            do k = 1, ncommon_obj
                if (common_key(k)%s /= key) cycle
                if (common_slot(k) > 0) &
                    call error_at(x, '"'//syms(id)%name//'" is an array, but this object of the COMMON block '// &
                                  'is a scalar elsewhere; that is not supported yet')
                arr = -common_slot(k)
                if (common_ty(k) /= syms(id)%ty) &
                    call error_at(x, '"'//syms(id)%name//'" is '//type_name(syms(id)%ty)// &
                                  ', but this object of the COMMON block is '//type_name(common_ty(k))// &
                                  ' elsewhere; storage shared by different types is not supported')
                if (prog%arrays(arr)%rank /= r) then
                    call error_at(x, 'array "'//syms(id)%name//'" has a different shape from this object of '// &
                                  'the COMMON block elsewhere; that is not supported yet')
                else if (any(prog%arrays(arr)%lo(1:r) /= lo(1:r)) .or. any(prog%arrays(arr)%ext(1:r) /= ext(1:r))) then
                    call error_at(x, 'array "'//syms(id)%name//'" has a different shape from this object of '// &
                                  'the COMMON block elsewhere; that is not supported yet')
                else if (prog%arrays(arr)%clen /= prog%arrays(syms(id)%arr)%clen) then
                    call error_at(x, '"'//syms(id)%name//'" has a different length from this object of the '// &
                                  'COMMON block elsewhere; that is not supported yet')
                end if
                syms(id)%arr = arr
                return
            end do
            arr = new_array(syms(id)%name, r)
            prog%arrays(arr)%bank = prog%arrays(syms(id)%arr)%bank
            prog%arrays(arr)%kind = prog%arrays(syms(id)%arr)%kind
            prog%arrays(arr)%clen = prog%arrays(syms(id)%arr)%clen
            prog%arrays(arr)%lo(1:r) = lo(1:r)
            prog%arrays(arr)%ext(1:r) = ext(1:r)
            prog%arrays(arr)%is_static = .true.
            call add_common(key, -arr, syms(id)%ty)
            syms(id)%arr = arr
        end subroutine common_array

        !> POINTER id (scalar or array) in a COMMON block (its object key):
        !> every unit's pointer of that object is one pointer, of the same
        !> type, rank and length in each.
        subroutine common_pointer(x, id, key)
            integer, value :: x, id
            character(*), intent(in) :: key
            integer :: k, arr
            character(:), allocatable :: aname
            do k = 1, ncommon_obj
                if (common_key(k)%s /= key) cycle
                if (common_slot(k) > 0) &
                    call error_at(x, '"'//syms(id)%name//'" is a pointer, but this object of the COMMON block '// &
                                  'is a scalar elsewhere; that is not supported yet')
                arr = -common_slot(k)
                if (common_ty(k) /= syms(id)%ty .or. prog%arrays(arr)%rank /= prog%arrays(syms(id)%arr)%rank .or. &
                    prog%arrays(arr)%clen /= prog%arrays(syms(id)%arr)%clen) &
                    call error_at(x, 'the pointer "'//syms(id)%name//'" differs in type, rank or length from this '// &
                                  'object of the COMMON block elsewhere; that is not supported')
                syms(id)%arr = arr
                return
            end do
            aname = syms(id)%name
            arr = new_array(aname, prog%arrays(syms(id)%arr)%rank)
            prog%arrays(arr) = prog%arrays(syms(id)%arr)
            prog%arrays(arr)%name = aname
            call add_common(key, -arr, syms(id)%ty)
            syms(id)%arr = arr
        end subroutine common_pointer

        subroutine add_common(kname, kslot, kty)
            character(*), intent(in) :: kname
            integer, value :: kslot, kty
            type(name_t), allocatable :: tk2(:)
            integer, allocatable :: ts(:), tt(:)
            if (.not. allocated(common_key)) allocate (common_key(8), common_slot(8), common_ty(8))
            if (ncommon_obj == size(common_key)) then
                allocate (tk2(2*ncommon_obj), ts(2*ncommon_obj), tt(2*ncommon_obj))
                tk2(1:ncommon_obj) = common_key(1:ncommon_obj)
                ts(1:ncommon_obj) = common_slot(1:ncommon_obj)
                tt(1:ncommon_obj) = common_ty(1:ncommon_obj)
                call move_alloc(tk2, common_key)
                call move_alloc(ts, common_slot)
                call move_alloc(tt, common_ty)
            end if
            ncommon_obj = ncommon_obj + 1
            common_key(ncommon_obj)%s = kname
            common_slot(ncommon_obj) = kslot
            common_ty(ncommon_obj) = kty
        end subroutine add_common
    end subroutine apply_commons

    !> EQUIVALENCE (a, b, ...) ...: in each group, one object (an element of an
    !> array with constant subscripts, an array, which is its first element,
    !> or a scalar) keeps its storage, and the others, scalar variables of the
    !> same type and kind, become names of that storage: pointers to it,
    !> associated here (on entry, or at the start of the program). sfort's
    !> values are typed, so objects of different types (storage of one read
    !> as another) cannot share storage. Arrays with each other: the one that
    !> holds the others keeps its storage, and they are laid over it.
    module subroutine gen_equivalence(s)
        integer, value :: s
        integer :: g, j, x, anchor, aid, id, arr, pc, idx
        type(val_t) :: z
        call locate(s)
        do g = 1, nkids(s)
            anchor = 0
            ! The object that keeps its storage: an object of a COMMON block
            ! if any (whose storage is shared), else an array (element).
            do j = 1, nkids(kid(s, g))
                x = kid(kid(s, g), j)
                id = equiv_symbol(x)
                if (.not. syms(id)%in_common) cycle
                if (anchor /= 0) call error_at(x, 'EQUIVALENCE of two objects of COMMON blocks is not allowed')
                anchor = x
            end do
            if (anchor /= 0) then
                aid = equiv_symbol(anchor)
                if (syms(aid)%seq_blk > 0) then
                    ! (Its block is a sequence of storage units: the others are
                    ! placed in it, IVAR(1) over SUNIT.)
                    do j = 1, nkids(kid(s, g))
                        x = kid(kid(s, g), j)
                        if (x /= anchor) call seq_member(x, anchor, aid)
                    end do
                    cycle
                end if
                ! (An array laid over a COMMON scalar or array.)
                do j = 1, nkids(kid(s, g))
                    x = kid(kid(s, g), j)
                    if (x == anchor) cycle
                    if (syms(equiv_symbol(x))%rank > 0) call error_at(x, 'an array in an EQUIVALENCE group with '// &
                        'an object of a COMMON block is not supported yet')
                end do
            end if
            if (anchor == 0) then
            do j = 1, nkids(kid(s, g))
                x = kid(kid(s, g), j)
                id = equiv_symbol(x)
                if (syms(id)%rank > 0) then
                    if (anchor /= 0) then
                        if (syms(equiv_symbol(anchor))%rank > 0) then
                            ! (Arrays with each other.)
                            call array_group(kid(s, g))
                            anchor = -1
                            exit
                        end if
                    end if
                    anchor = x
                end if
            end do
            if (anchor == -1) cycle
            end if
            if (anchor == 0) anchor = kid(kid(s, g), 1)
            aid = equiv_symbol(anchor)
            do j = 1, nkids(kid(s, g))
                x = kid(kid(s, g), j)
                if (x == anchor) cycle
                call locate(x)
                id = equiv_symbol(x)
                if (nodes(x)%kind /= N_NAME .or. syms(id)%rank > 0) &
                    call error_at(x, 'EQUIVALENCE of arrays with each other is not supported yet')
                if (syms(id)%ty /= syms(aid)%ty) &
                    call error_at(x, 'EQUIVALENCE of "'//syms(id)%name//'" ('//type_name(syms(id)%ty)//') with "'// &
                                  syms(aid)%name//'" ('//type_name(syms(aid)%ty)//'), objects of different types, '// &
                                  'is not supported: sfort keeps values typed')
                if (syms(id)%ty == TY_STR) then
                    if (scalar_clen(id) < 0 .or. scalar_clen(id) /= anchor_clen(aid)) &
                        call error_at(x, 'EQUIVALENCE of CHARACTER variables of different lengths is not supported yet')
                end if
                if (syms(id)%is_param .or. syms(id)%is_pointer .or. syms(id)%is_alloc .or. syms(id)%proc /= 0 .or. &
                    syms(id)%pres /= 0 .or. syms(id)%intent_in .or. is_dummy_or_result(syms(id)%name)) &
                    call error_at(x, '"'//syms(id)%name//'" cannot be in an EQUIVALENCE group')
                ! x becomes a pointer to the anchor's storage.
                arr = new_array(syms(id)%name, 1)
                call set_array_type(arr, syms(id)%ty)
                if (syms(id)%ty == TY_STR) prog%arrays(arr)%clen = anchor_clen(aid)
                prog%arrays(arr)%is_pointer = .true.
                syms(id)%rank = 1
                syms(id)%arr = arr
                syms(id)%slot = 0
                syms(id)%is_pointer = .true.
                syms(id)%ptr_scalar = .true.
                syms(id)%in_equiv = .true.
                if (syms(aid)%rank == 0) then
                    pc = emit(OP_PASSOC_SLOT, arr, syms(aid)%slot, bank_of(syms(aid)%ty), 0, 0, at_line, at_col)
                else if (nodes(anchor)%kind == N_NAME) then
                    z = constant_int(0_i8, TY_I8)
                    pc = emit(OP_PASSOC_ELEM, arr, syms(aid)%arr, z%slot, 0, 0, at_line, at_col)
                else
                    idx = gen_index(anchor, aid)
                    call locate(x)
                    pc = emit(OP_PASSOC_ELEM, arr, syms(aid)%arr, idx, 0, 0, at_line, at_col)
                end if
            end do
        end do
    contains
        !> EQUIVALENCE group grp of more than one array: the array whose
        !> storage holds all the others' keeps it; the other arrays are bound
        !> to its elements from where they start, and scalars become pointers
        !> to an element. All must be of one type (and length).
        subroutine array_group(grp)
            integer, value :: grp
            integer :: j, x, id, aid, anchor, pc, dm, r, arr
            integer(i8) :: start(nkids(grp)), last(nkids(grp)), lo(MAX_RANK), ext(MAX_RANK), off
            type(val_t) :: z, vlo, vhi
            ! Each object's elements, counted from the element all share.
            anchor = 0
            do j = 1, nkids(grp)
                x = kid(grp, j)
                id = equiv_symbol(x)
                last(j) = 1
                if (syms(id)%rank > 0) then
                    call const_shape(x, id, lo, ext)
                    last(j) = product(ext(1:syms(id)%rank))
                end if
                start(j) = -elem_offset(x, id)
                last(j) = start(j) + last(j)
                if (syms(id)%rank == 0) cycle
                if (anchor == 0) then
                    anchor = j
                else if (start(j) < start(anchor) .or. (start(j) == start(anchor) .and. last(j) > last(anchor))) then
                    anchor = j
                end if
            end do
            aid = equiv_symbol(kid(grp, anchor))
            do j = 1, nkids(grp)
                if (start(j) < start(anchor) .or. last(j) > last(anchor)) &
                    call error_at(kid(grp, j), 'EQUIVALENCE of arrays where none holds all the others is not '// &
                                  'supported yet')
            end do
            do j = 1, nkids(grp)
                if (j == anchor) cycle
                x = kid(grp, j)
                id = equiv_symbol(x)
                call locate(x)
                if (syms(id)%ty /= syms(aid)%ty) &
                    call error_at(x, 'EQUIVALENCE of "'//syms(id)%name//'" ('//type_name(syms(id)%ty)//') with "'// &
                                  syms(aid)%name//'" ('//type_name(syms(aid)%ty)//'), objects of different types, '// &
                                  'is not supported: sfort keeps values typed')
                if (syms(id)%ty == TY_STR) call error_at(x, 'EQUIVALENCE of CHARACTER arrays with each other is '// &
                                                         'not supported yet')
                if (syms(id)%is_param .or. syms(id)%is_pointer .or. syms(id)%is_alloc .or. syms(id)%proc /= 0 .or. &
                    syms(id)%pres /= 0 .or. syms(id)%intent_in .or. is_dummy_or_result(syms(id)%name)) &
                    call error_at(x, '"'//syms(id)%name//'" cannot be in an EQUIVALENCE group')
                if (syms(id)%rank > 0) then
                    if (prog%arrays(syms(id)%arr)%is_static .and. .not. prog%arrays(syms(aid)%arr)%is_static) &
                        call error_at(x, 'EQUIVALENCE of "'//syms(id)%name//'", which is saved, with "'// &
                                      syms(aid)%name//'", which is not, is not supported')
                end if
                off = start(j) - start(anchor)
                z = constant_int(off, TY_I8)
                syms(id)%in_equiv = .true.
                r = syms(id)%rank
                if (r == 0) then
                    ! A scalar: a pointer to the element.
                    arr = new_array(syms(id)%name, 1)
                    call set_array_type(arr, syms(id)%ty)
                    prog%arrays(arr)%is_pointer = .true.
                    syms(id)%rank = 1
                    syms(id)%arr = arr
                    syms(id)%slot = 0
                    syms(id)%is_pointer = .true.
                    syms(id)%ptr_scalar = .true.
                    pc = emit(OP_PASSOC_ELEM, arr, syms(aid)%arr, z%slot, 0, 0, at_line, at_col)
                else
                    ! An array: its elements from there, with its own bounds.
                    call const_shape(x, id, lo, ext)
                    syms(id)%eq_arr = syms(aid)%arr
                    syms(id)%eq_off = off
                    pc = emit(OP_BIND_AT, syms(id)%arr, syms(aid)%arr, z%slot, 0, 0, at_line, at_col)
                    do dm = 1, r
                        vlo = constant_int(lo(dm), TY_I8)
                        vhi = constant_int(lo(dm) + ext(dm) - 1, TY_I8)
                        pc = emit(OP_ADIM, 0, dm, vlo%slot, vhi%slot, 0, at_line, at_col)
                    end do
                    pc = emit(OP_REBOUND, syms(id)%arr, 0, 0, 0, 0, at_line, at_col)
                end if
            end do
            ! (Its descriptors share the storage, not flags of definition.)
            prog%arrays(syms(aid)%arr)%untracked = .true.
        end subroutine array_group

        !> EQUIVALENCE object x with anchor (variable aid), an object of a
        !> sequenced COMMON block: x's variable is placed in the block so
        !> that the two share their first storage unit.
        subroutine seq_member(x, anchor, aid)
            integer, value :: x, anchor, aid
            integer :: id
            integer(i8) :: at, n, lo(MAX_RANK), ext(MAX_RANK)
            id = equiv_symbol(x)
            if (syms(id)%seq_blk > 0 .or. syms(id)%in_common) &
                call error_at(x, 'EQUIVALENCE of two objects of COMMON blocks is not allowed')
            if (syms(id)%is_param .or. syms(id)%is_pointer .or. syms(id)%is_alloc .or. syms(id)%proc /= 0 .or. &
                syms(id)%pres /= 0 .or. syms(id)%intent_in .or. is_dummy_or_result(syms(id)%name)) &
                call error_at(x, '"'//syms(id)%name//'" cannot be in an EQUIVALENCE group')
            ! The storage unit both share.
            at = syms(aid)%seq_off + elem_offset(anchor, aid)*storage_units(anchor, syms(aid)%ty)
            n = 1
            lo = 1
            ext = 0
            if (syms(id)%rank > 0) then
                call const_shape(x, id, lo, ext)
                n = product(ext(1:syms(id)%rank))
            end if
            at = at - elem_offset(x, id)*storage_units(x, syms(id)%ty)
            call locate(x)
            call seq_place(x, id, syms(aid)%seq_blk, at, n, lo, ext)
        end subroutine seq_member

        !> The 0-based position of element x (constant subscripts) in its
        !> array id; 0 for a whole array or scalar.
        integer(i8) function elem_offset(x, id) result(k)
            integer, value :: x, id
            integer(i8) :: lo(MAX_RANK), ext(MAX_RANK), m
            integer :: dm
            k = 0
            if (nodes(x)%kind /= N_CALL) return
            call const_shape(x, id, lo, ext)
            m = 1
            do dm = 1, syms(id)%rank
                k = k + (const_int(kid(x, dm)) - lo(dm))*m
                m = m*ext(dm)
            end do
        end function elem_offset

        !> The declared length of CHARACTER scalar id (-1: not a constant).
        integer function scalar_clen(id) result(n)
            integer, value :: id
            n = -1
            if (syms(id)%slot <= 0 .or. syms(id)%cdeferred) return
            if (.not. allocated(prog%cinit)) return
            if (syms(id)%slot > size(prog%cinit)) return
            if (.not. allocated(prog%cinit(syms(id)%slot)%s)) return
            n = len(prog%cinit(syms(id)%slot)%s)
        end function scalar_clen

        !> The length of the anchor's CHARACTER storage: of its elements, or
        !> of the scalar.
        integer function anchor_clen(aid) result(n)
            integer, value :: aid
            if (syms(aid)%rank > 0) then
                n = prog%arrays(syms(aid)%arr)%clen
            else
                n = scalar_clen(aid)
            end if
        end function anchor_clen

        !> The variable of EQUIVALENCE object x (a name, or an array element
        !> with constant subscripts).
        integer function equiv_symbol(x) result(id)
            integer, value :: x
            integer :: k
            call locate(x)
            if (nodes(x)%kind /= N_NAME .and. nodes(x)%kind /= N_CALL) &
                call error_at(x, 'an EQUIVALENCE object must be a variable or an array element')
            id = lookup(nodes(x)%name)
            if (id == 0 .and. nodes(x)%kind == N_NAME .and. .not. scopes(unit_scope)%implicit_none) then
                ! (An undeclared scalar, of its implicit type.)
                block
                    integer :: ty, saved
                    ty = implicit_type(nodes(x)%name)
                    saved = cur_scope
                    cur_scope = unit_scope
                    id = add_symbol(nodes(x)%name, ty, new_slot(bank_of(ty), nodes(x)%name, .false.), .false.)
                    cur_scope = saved
                end block
            end if
            if (id == 0) call error_at(x, '"'//nodes(x)%name//'" in an EQUIVALENCE statement is not declared (yet)'// &
                                       implicit_hint())
            if (syms(id)%ty == TY_DT) call error_at(x, 'EQUIVALENCE of derived-type variables is not supported yet')
            if (syms(id)%is_global) call error_at(x, 'EQUIVALENCE of module variables is not supported yet')
            if (nodes(x)%kind == N_CALL) then
                if (syms(id)%rank == 0 .or. syms(id)%proc /= 0) &
                    call error_at(x, 'an EQUIVALENCE object must be a variable or an array element')
                if (nkids(x) /= syms(id)%rank) call error_at(x, 'this array element needs '// &
                                                             int_str(int(syms(id)%rank, kind=i8))//' subscripts')
                do k = 1, nkids(x)
                    if (.not. is_const_scalar(kid(x, k))) &
                        call error_at(kid(x, k), 'the subscripts of an EQUIVALENCE object must be constants')
                end do
            end if
        end function equiv_symbol
    end subroutine gen_equivalence

    !> The COMMON blocks that are held as sequences of storage units: those of
    !> which some unit lays an array over an object with EQUIVALENCE
    !> (EQUIVALENCE (IVAR(1), SUNIT) with SUNIT in COMMON and IVAR not), found
    !> in the syntax tree before any unit is compiled, as every unit with the
    !> block must hold it so.
    module subroutine find_sequenced_commons(root)
        integer, value :: root
        integer :: i
        !> Each block's name and the signature of its objects in the first
        !> unit that has it.
        type(name_t), allocatable :: bnames(:), bsigs(:)
        nseqblk = 0
        if (allocated(seqblks)) deallocate (seqblks)
        allocate (seqblks(0))
        allocate (bnames(0), bsigs(0))
        do i = 1, nkids(root)
            call scan_unit(kid(root, i))
        end do
    contains
        recursive subroutine scan_unit(u)
            integer, value :: u
            integer :: q, s, g, j, x, y
            character(:), allocatable :: b
            do q = 1, nkids(u)
                s = kid(u, q)
                if (nodes(s)%kind == N_FUNCTION .or. nodes(s)%kind == N_MODULE) call scan_unit(s)
                if (nodes(s)%kind == N_COMMON) call compare_layout(u, s)
                if (nodes(s)%kind /= N_EQUIV) cycle
                do g = 1, nkids(s)
                    do j = 1, nkids(kid(s, g))
                        x = kid(kid(s, g), j)
                        if (.not. block_of(u, nodes(x)%name, b)) cycle
                        do y = 1, nkids(kid(s, g))
                            if (y == j) cycle
                            if (block_of(u, nodes(kid(kid(s, g), y))%name)) cycle
                            if (nodes(kid(kid(s, g), y))%kind == N_CALL .or. &
                                declared_array(u, nodes(kid(kid(s, g), y))%name)) call mark(b)
                        end do
                    end do
                end do
            end do
        end subroutine scan_unit

        !> Whether name is an object of a COMMON block of unit u (bname: its name).
        logical function block_of(u, name, bname) result(yes)
            integer, value :: u
            character(*), intent(in) :: name
            character(:), allocatable, intent(out), optional :: bname
            integer :: q, g, j
            yes = .false.
            do q = 1, nkids(u)
                if (nodes(kid(u, q))%kind /= N_COMMON) cycle
                do g = 1, nkids(kid(u, q))
                    do j = 1, nkids(kid(kid(u, q), g))
                        if (nodes(kid(kid(kid(u, q), g), j))%name /= name) cycle
                        yes = .true.
                        if (present(bname)) bname = nodes(kid(kid(u, q), g))%name
                        return
                    end do
                end do
            end do
        end function block_of

        !> Whether unit u declares name with a shape.
        logical function declared_array(u, name) result(yes)
            integer, value :: u
            character(*), intent(in) :: name
            integer :: q, e
            yes = .false.
            do q = 1, nkids(u)
                if (nodes(kid(u, q))%kind /= N_DECL) cycle
                do e = 1, nkids(kid(u, q))
                    if (nodes(kid(kid(u, q), e))%name /= name) cycle
                    yes = nodes(kid(kid(u, q), e))%b /= 0 .or. nodes(kid(u, q))%b /= 0
                    return
                end do
            end do
        end function declared_array

        !> The blocks of COMMON statement s of unit u whose objects (their
        !> types and shapes) differ from those of the block in another unit,
        !> as LSODE's COMMON /LS0001/ RLS(218), ILS(39) in one unit and
        !> ROWND, ROWNS(209), ... in others: held as sequences of storage
        !> units, which each unit's objects are laid over.
        subroutine compare_layout(u, s)
            integer, value :: u, s
            integer :: g, j, k
            character(:), allocatable :: sig, b
            do g = 1, nkids(s)
                b = nodes(kid(s, g))%name
                sig = ''
                do j = 1, nkids(kid(s, g))
                    sig = sig//object_sig(u, kid(kid(s, g), j))//';'
                end do
                ! (Objects added to the block by another COMMON statement of
                ! the unit make another signature: sequenced, which works.)
                do k = 1, size(bnames)
                    if (bnames(k)%s /= b) cycle
                    ! (The objects of one the start of the other's, as in
                    ! COMMON /C/ N where others have N, X, K: the same.)
                    if (len(sig) > len(bsigs(k)%s)) then
                        if (sig(1:len(bsigs(k)%s)) /= bsigs(k)%s) call mark(b)
                        bsigs(k)%s = sig
                    else if (bsigs(k)%s(1:len(sig)) /= sig) then
                        call mark(b)
                    end if
                    exit
                end do
                if (k > size(bnames)) then
                    bnames = [bnames, name_t(b)]
                    bsigs = [bsigs, name_t(sig)]
                end if
            end do
        end subroutine compare_layout

        !> The type and shape of COMMON object x of unit u, as text.
        function object_sig(u, x) result(sig)
            integer, value :: u, x
            character(:), allocatable :: sig
            integer :: q, e, sh, d
            character(1) :: c
            sh = nodes(x)%b
            sig = ''
            do q = 1, nkids(u)
                if (nodes(kid(u, q))%kind /= N_DECL) cycle
                do e = 1, nkids(kid(u, q))
                    if (nodes(kid(kid(u, q), e))%name /= nodes(x)%name) cycle
                    if (nodes(kid(u, q))%op /= BASE_IMPLICIT) sig = type_sig(nodes(kid(u, q))%op, nodes(kid(u, q))%a)
                    if (sh == 0) sh = nodes(kid(kid(u, q), e))%b
                    if (sh == 0) sh = nodes(kid(u, q))%b
                end do
            end do
            if (len(sig) == 0) then
                ! (Typed implicitly: by an IMPLICIT statement of the unit,
                ! or by the first letter.)
                c = nodes(x)%name(1:1)
                sig = merge('i4', 'r4', c >= 'i' .and. c <= 'n')
                do q = 1, nkids(u)
                    if (nodes(kid(u, q))%kind /= N_IMPLICIT_NONE) cycle
                    if (iand(int(nodes(kid(u, q))%ival), IMPLICIT_MAP) == 0) cycle
                    do e = 1, nkids(kid(u, q))
                        d = kid(kid(u, q), e)
                        if (c >= nodes(d)%name(1:1) .and. c <= nodes(d)%name(2:2)) sig = type_sig(nodes(d)%op, nodes(d)%a)
                    end do
                end do
            end if
            if (sh == 0) return
            sig = sig//'('
            do d = 1, nkids(sh)
                select case (nodes(kid(sh, d))%kind)
                case (N_INT)
                    sig = sig//int_str(nodes(kid(sh, d))%ival)//','
                case (N_NAME)
                    ! (A named constant of the unit by its value, as KV(L)
                    ! with L = 3 is KV(3) elsewhere.)
                    sig = sig//param_value(u, nodes(kid(sh, d))%name)//','
                case default
                    sig = sig//'?,'
                end select
            end do
            sig = sig//')'
        end function object_sig

        !> Intrinsic type base of kind expression k (0: the default) as text
        !> that two declarations of the type share: "r8" for DOUBLE
        !> PRECISION, REAL(8) and REAL*8 alike.
        function type_sig(base, k) result(s)
            integer, value :: base, k
            character(:), allocatable :: s, kv
            if (k == 0) then
                kv = '4'
            else if (nodes(k)%kind == N_INT) then
                kv = int_str(nodes(k)%ival)
            else
                ! (Another expression: this one only.)
                kv = '#'//int_str(int(k, kind=i8))
            end if
            select case (base)
            case (BASE_INTEGER); s = 'i'//kv
            case (BASE_REAL); s = 'r'//kv
            case (BASE_DOUBLE); s = 'r8'
            case (BASE_COMPLEX); s = 'c'//kv
            case (BASE_DCOMPLEX); s = 'c8'
            case (BASE_LOGICAL); s = 'l'//kv
            case default; s = int_str(int(base, kind=i8))//':'//int_str(int(k, kind=i8))
            end select
        end function type_sig

        !> The value of name where unit u declares it a named constant of an
        !> integer literal, else name.
        function param_value(u, name) result(s)
            integer, value :: u
            character(*), intent(in) :: name
            character(:), allocatable :: s
            integer :: q, e, d, v
            s = name
            do q = 1, nkids(u)
                d = kid(u, q)
                if (nodes(d)%kind /= N_DECL) cycle
                if (iand(nodes(d)%ival, int(DECL_PARAMETER, kind=i8)) == 0) cycle
                do e = 1, nkids(d)
                    if (nodes(kid(d, e))%name /= name) cycle
                    v = nodes(kid(d, e))%a
                    if (v == 0) return
                    if (nodes(v)%kind == N_INT) s = int_str(nodes(v)%ival)
                    return
                end do
            end do
        end function param_value

        subroutine mark(b)
            character(*), intent(in) :: b
            type(seqblk_t) :: t
            if (sequenced(b) > 0) return
            t%name = b
            allocate (t%lo(0), t%hi(0), t%ty(0))
            seqblks = [seqblks, t]
            nseqblk = nseqblk + 1
        end subroutine mark
    end subroutine find_sequenced_commons

    !> The sequenced COMMON block named b (0: none).
    module integer function sequenced(b) result(k)
        character(*), intent(in) :: b
        do k = 1, nseqblk
            if (seqblks(k)%name == b) return
        end do
        k = 0
    end function sequenced

    !> The storage units of a value of type ty in a sequenced COMMON block
    !> (numeric storage units: 1 for default INTEGER, REAL and LOGICAL, 2 for
    !> DOUBLE PRECISION and default COMPLEX); other types there are errors.
    module integer function storage_units(x, ty) result(u)
        integer, value :: x, ty
        select case (ty)
        case (TY_I4, TY_R4, TY_L); u = 1
        case (TY_I8, TY_R8, TY_C4); u = 2
        case (TY_C8, TY_R16); u = 4
        case default
            u = 0
            call error_at(x, 'a COMMON block with an array laid over its objects by EQUIVALENCE can only have '// &
                          'numeric and default LOGICAL objects; '//type_name(ty)//' is not supported yet')
        end select
    end function storage_units

    !> The constant bounds of array id (node x), as COMMON and EQUIVALENCE
    !> need them.
    module subroutine const_shape(x, id, lo, ext)
        integer, value :: x, id
        integer(i8), intent(out) :: lo(MAX_RANK), ext(MAX_RANK)
        integer :: sh, dm, spec
        integer(i8) :: hi
        lo = 1
        ext = 0
        sh = syms(id)%decl_shape
        if (sh == 0) call error_at(x, '"'//syms(id)%name//'" needs an explicit shape of constant bounds here')
        do dm = 1, syms(id)%rank
            spec = kid(sh, dm)
            if (nodes(spec)%kind == N_RANGE) then
                if (nodes(spec)%ival /= 0 .or. nodes(spec)%b == 0) &
                    call error_at(x, '"'//syms(id)%name//'" needs an explicit shape of constant bounds here')
                if (nodes(spec)%a /= 0) lo(dm) = const_int(nodes(spec)%a)
                hi = const_int(nodes(spec)%b)
            else
                hi = const_int(spec)
            end if
            ext(dm) = max(hi - lo(dm) + 1, 0_i8)
        end do
    end subroutine const_shape

    !> Variable id (node x; n elements, of bounds lo, ext if an array) becomes
    !> the storage of sequenced COMMON block b from storage unit off: a name
    !> of the element (a scalar) or the elements (an array) of the block's
    !> array of its type there, associated on entry. The units' type is
    !> recorded, and a range already held as another type is an error.
    module subroutine seq_place(x, id, b, off, n, lo, ext)
        integer, value :: x, id, b
        integer(i8), value :: off, n
        integer(i8), intent(in) :: lo(MAX_RANK), ext(MAX_RANK)
        integer :: ty, u, arr, k, pc, dm, r
        integer(i8) :: first
        type(val_t) :: z, vlo, vhi
        ty = syms(id)%ty
        u = storage_units(x, ty)
        if (off < 0) call error_at(x, '"'//syms(id)%name//'" would start before its COMMON block')
        if (mod(off, int(u, kind=i8)) /= 0) call error_at(x, '"'//syms(id)%name//'" ('//type_name(ty)// &
            ') does not start at a multiple of its size in its COMMON block; that is not supported')
        do k = 1, size(seqblks(b)%ty)
            if (seqblks(b)%ty(k) == ty) cycle
            if (off < seqblks(b)%hi(k) .and. seqblks(b)%lo(k) < off + n*u) &
                call error_at(x, '"'//syms(id)%name//'" ('//type_name(ty)//') shares storage of COMMON block "'// &
                              seqblks(b)%name//'" with an object of type '//type_name(seqblks(b)%ty(k))// &
                              '; storage shared by different types is not supported')
        end do
        seqblks(b)%lo = [seqblks(b)%lo, off]
        seqblks(b)%hi = [seqblks(b)%hi, off + n*u]
        seqblks(b)%ty = [seqblks(b)%ty, ty]
        first = off/u
        ! The block's array of this type: long enough for every unit's objects.
        arr = seqblks(b)%arr(ty)
        if (arr == 0) then
            arr = new_array('/'//seqblks(b)%name//'/', 1)
            call set_array_type(arr, ty)
            prog%arrays(arr)%lo(1) = 1
            prog%arrays(arr)%ext(1) = 0
            prog%arrays(arr)%is_static = .true.
            ! (Its descriptors share the storage, not flags of definition.)
            prog%arrays(arr)%untracked = .true.
            seqblks(b)%arr(ty) = arr
        end if
        prog%arrays(arr)%ext(1) = max(prog%arrays(arr)%ext(1), first + n)
        syms(id)%seq_blk = b
        syms(id)%seq_off = off
        syms(id)%in_common = .true.
        z = constant_int(first, TY_I8)
        r = syms(id)%rank
        if (r == 0) then
            ! A scalar: a pointer to the element.
            k = new_array(syms(id)%name, 1)
            call set_array_type(k, ty)
            prog%arrays(k)%is_pointer = .true.
            syms(id)%rank = 1
            syms(id)%arr = k
            syms(id)%slot = 0
            syms(id)%is_pointer = .true.
            syms(id)%ptr_scalar = .true.
            pc = emit(OP_PASSOC_ELEM, k, arr, z%slot, 0, 0, at_line, at_col)
        else
            ! An array: its elements from there, with its own bounds.
            pc = emit(OP_BIND_AT, syms(id)%arr, arr, z%slot, 0, 0, at_line, at_col)
            do dm = 1, r
                vlo = constant_int(lo(dm), TY_I8)
                vhi = constant_int(lo(dm) + ext(dm) - 1, TY_I8)
                pc = emit(OP_ADIM, 0, dm, vlo%slot, vhi%slot, 0, at_line, at_col)
            end do
            pc = emit(OP_REBOUND, syms(id)%arr, 0, 0, 0, 0, at_line, at_col)
        end if
    end subroutine seq_place

    module subroutine init_length(slot, len_node)
        integer, value :: slot, len_node
        integer :: pc
        type(val_t) :: v
        v = gen_expr(canon_expr(len_node))
        if (.not. is_int(v%ty)) call error_at(len_node, 'a CHARACTER length must be INTEGER')
        pc = emit(OP_CINIT, slot, v%slot, 0, 0, 0, at_line, at_col)
    end subroutine init_length

    !> Why kind k of type what (INTEGER, REAL, COMPLEX, LOGICAL) cannot be
    !> used: sfort has INTEGER kinds 1, 2, 4 and 8, and REAL kinds 4 and 8
    !> (gfortran also has INTEGER kind 16, REAL kinds 10 and 16); a negative
    !> kind is what SELECTED_REAL_KIND or SELECTED_INT_KIND gives when no kind
    !> fits.
    module function kind_message(what, k) result(msg)
        character(*), intent(in) :: what
        integer, value :: k
        character(:), allocatable :: msg, has
        if (what == 'INTEGER') then
            has = '; sfort has INTEGER kinds 1, 2, 4 and 8'
        else if (what == 'REAL' .or. what == 'COMPLEX') then
            has = '; sfort has '//what//' kinds 4, 8 and 16'
        else
            has = '; sfort has '//what//' kinds 4 and 8'
        end if
        if (k < 0) then
            select case (k)
            case (-1)
                if (what == 'INTEGER') then
                    msg = 'INTEGER kind -1: no INTEGER kind has the range asked for, as SELECTED_INT_KIND reports'
                else
                    msg = what//' kind -1: no REAL kind has the precision asked for, as SELECTED_REAL_KIND reports'
                end if
            case (-2)
                msg = what//' kind -2: no REAL kind has the exponent range asked for, as SELECTED_REAL_KIND reports'
            case default
                msg = what//' kind '//int_str(int(k, kind=i8))//': no REAL kind has the precision and range asked for, '// &
                      'as SELECTED_REAL_KIND reports'
            end select
            msg = trim(msg)//has
            return
        end if
        select case (what)
        case ('REAL', 'COMPLEX')
            select case (k)
            case (10); msg = what//' kind 10 (extended precision) is not supported'//has
            case (16); msg = what//' kind 16 (quadruple precision) is not supported'//has
            case default; msg = what//' kind '//int_str(int(k, kind=i8))//' is not supported'//has
            end select
        case default
            msg = what//' kind '//int_str(int(k, kind=i8))//' is not supported'//has
        end select
    end function kind_message

    module function fit_text(s, n) result(r)
        character(*), intent(in) :: s
        integer, value :: n
        character(:), allocatable :: r
        if (n >= len(s)) then
            r = s//repeat(' ', n - len(s))
        else
            r = s(1:n)
        end if
    end function fit_text

    !> A PROTECTED attribute: the variable (and, for a structure, its
    !> components) cannot be changed outside its module.
    !> VOLATILE and CONTIGUOUS are checked; neither changes what sfort does:
    !> the VM reads every variable from its storage, and how an array is
    !> stored is not visible except through pointers to sections.
    module subroutine check_volatile_contiguous(attrs, shape, nm, dummy, pure_unit)
        integer, value :: attrs, shape
        character(*), intent(in) :: nm
        logical, intent(in) :: dummy, pure_unit
        logical :: ok
        if (iand(attrs, DECL_VOLATILE) /= 0) then
            if (iand(attrs, DECL_PARAMETER) /= 0) call error('PARAMETER "'//nm//'" cannot be VOLATILE')
            if (pure_unit) call error('"'//nm//'" cannot be VOLATILE in a PURE or ELEMENTAL procedure')
        end if
        if (iand(attrs, DECL_CONTIGUOUS) /= 0) then
            ok = shape /= 0 .and. iand(attrs, DECL_ALLOCATABLE + DECL_PARAMETER) == 0
            if (ok) ok = is_assumed_shape(shape)
            if (ok .and. iand(attrs, DECL_POINTER) == 0) ok = dummy
            if (.not. ok) call error('"'//nm//'" has the CONTIGUOUS attribute but is not an array pointer or '// &
                                     'an assumed-shape array')
        end if
    end subroutine check_volatile_contiguous

    module subroutine set_protected(name, attrs)
        character(*), intent(in) :: name
        integer, value :: attrs
        integer :: id, m, dt, lid
        if (iand(attrs, DECL_PROTECTED) == 0) return
        if (.not. in_module) call error('the PROTECTED attribute is only allowed in a module')
        id = find_in_scope(cur_scope, name)
        if (syms(id)%is_param) call error('a PARAMETER cannot be PROTECTED')
        syms(id)%protected_decl = .true.
        if (syms(id)%ty == TY_DT) then
            dt = syms(id)%dt
            do m = 1, dtypes(dt)%nleaf
                lid = find_in_scope(cur_scope, name//'%'//dtypes(dt)%leaves(m)%path)
                if (lid > 0) syms(lid)%protected_decl = .true.
            end do
        end if
    end subroutine set_protected

    !> A SAVE variable (bank, slot; or 0, array) of the recursive procedure being
    !> compiled: its frame keeps it when an activation returns.
    module subroutine frame_keep(bank, at)
        integer, value :: bank, at
        integer :: f
        f = procs(cur_proc)%frame
        if (f == 0) return
        if (.not. allocated(prog%frames(f)%keep_at)) allocate (prog%frames(f)%keep_at(0), prog%frames(f)%keep_bank(0))
        prog%frames(f)%keep_at = [prog%frames(f)%keep_at, at]
        prog%frames(f)%keep_bank = [prog%frames(f)%keep_bank, bank]
    end subroutine frame_keep

    !> A PUBLIC or PRIVATE attribute, valid only in a module.
    module subroutine set_access(name, attrs)
        character(*), intent(in) :: name
        integer, value :: attrs
        integer :: id
        if (iand(attrs, DECL_PUBLIC + DECL_PRIVATE) == 0) return
        if (.not. in_module) call error('PUBLIC and PRIVATE attributes are only allowed in a module')
        id = find_in_scope(cur_scope, name)
        syms(id)%access = merge(2, 1, iand(attrs, DECL_PRIVATE) /= 0)
    end subroutine set_access

    !> Declare entity e, name, an array of type ty and shape (an N_SHAPE):
    !> explicit shape (constant bounds, or bounds computed on entry for a
    !> procedure's local array), deferred shape for ALLOCATABLE and POINTER,
    !> assumed size or implied shape; is_param for a named constant.
    module subroutine declare_array(e, name, ty, shape, is_param, is_alloc)
        integer, value :: e, ty, shape
        character(*), intent(in) :: name
        logical, intent(in) :: is_param, is_alloc
        integer :: r, dm, spec, ndeferred, nimplied, arr, id, pc
        integer(i8) :: lo, hi
        type(val_t) :: lv
        r = nkids(shape)
        call locate(e)
        if (r > MAX_RANK) call error('array "'//name//'" has rank '//int_str(int(r, kind=i8))//'; the maximum is 15')
        ndeferred = 0
        nimplied = 0
        do dm = 1, r
            spec = kid(shape, dm)
            if (nodes(spec)%kind == N_RANGE) then
                if (nodes(spec)%ival == 1) then
                    nimplied = nimplied + 1
                else if (nodes(spec)%a == 0 .and. nodes(spec)%b == 0) then
                    ndeferred = ndeferred + 1
                else if (nodes(spec)%b == 0) then
                    call error_at(spec, 'array "'//name//'" has assumed shape, which only a dummy argument can have')
                end if
            end if
        end do
        arr = new_array(name, r)
        call set_array_type(arr, ty)
        if (ty == TY_STR) then
            prog%arrays(arr)%clen = decl_clen
            if (decl_len_node /= 0) then
                ! The element length of a local array, computed on entry.
                lv = gen_expr(canon_expr(decl_len_node))
                if (.not. is_int(lv%ty)) call error_at(decl_len_node, 'a CHARACTER length must be INTEGER')
                pc = emit(OP_ACLEN, arr, lv%slot, 0, 0, 0, at_line, at_col)
            end if
        end if
        if (is_alloc) then
            if (ndeferred /= r) call error('ALLOCATABLE array "'//name//'" must have a deferred shape, such as (:)')
            if (nodes(e)%a /= 0) call error('ALLOCATABLE array "'//name//'" cannot have an initializer')
            if (is_param) call error('a PARAMETER cannot be ALLOCATABLE')
            prog%arrays(arr)%is_allocatable = .true.
            if (.not. static_decl) call emit_afree(arr)
        else if (ndeferred > 0) then
            call error('array "'//name//'" with a deferred shape (:) must be ALLOCATABLE')
        else if (nimplied > 0) then
            call std_require(2008, 'an implied-shape array', at_line, at_col)
            if (.not. is_param) call error('implied-shape array "'//name//'" must be a PARAMETER')
            if (nimplied /= r) call error('every bound of implied-shape array "'//name//'" must be "*"')
        else if (.not. static_decl) then
            ! A local array of a function: allocated on entry, so its bounds
            ! may depend on the arguments.
            call allocate_automatic(arr, shape, name)
            ! (-finit-...: filled on entry.)
            if (nodes(e)%a == 0 .and. .not. is_param .and. .not. decl_in_module .and. &
                (finit_int .or. finit_real .or. finit_log .or. finit_char)) &
                pc = emit(OP_AUNDEF, 0, arr, 0, 1, 0, at_line, at_col)
        else
            do dm = 1, r
                spec = kid(shape, dm)
                if (nodes(spec)%kind == N_RANGE) then
                    lo = const_int(nodes(spec)%a)
                    hi = const_int(nodes(spec)%b)
                else
                    lo = 1
                    hi = const_int(spec)
                end if
                prog%arrays(arr)%lo(dm) = lo
                prog%arrays(arr)%ext(dm) = max(hi - lo + 1, 0_i8)
            end do
            prog%arrays(arr)%is_static = .true.
            ! (-finit-...: filled at the start of the run.)
            prog%arrays(arr)%finit = nodes(e)%a == 0 .and. .not. is_param .and. .not. decl_in_module
        end if
        call locate(e)
        if (nodes(e)%a /= 0) call init_array(arr, ty, r, nodes(e)%a, name, nimplied > 0)
        if (nimplied > 0) then
            ! Its lower bounds are those declared, (0:*), else 1; its
            ! extents are the value's.
            do dm = 1, r
                spec = kid(shape, dm)
                lo = 1
                if (nodes(spec)%a /= 0) lo = const_int(nodes(spec)%a)
                prog%arrays(arr)%lo(dm) = lo
            end do
        end if
        id = add_symbol(name, ty, 0, is_param)
        syms(id)%rank = r
        syms(id)%arr = arr
        syms(id)%decl_shape = shape
        syms(id)%is_alloc = is_alloc
        ! (The size of a rank-1 array whose bounds are constants.)
        if (r == 1 .and. .not. is_alloc .and. ndeferred == 0 .and. nimplied == 0) then
            spec = kid(shape, 1)
            if (nodes(spec)%kind == N_RANGE) then
                if (nodes(spec)%b /= 0 .and. nodes(spec)%ival == 0) then
                    if (is_const_scalar(nodes(spec)%b) .and. (nodes(spec)%a == 0 .or. is_const_scalar(nodes(spec)%a))) then
                        lo = 1
                        if (nodes(spec)%a /= 0) lo = const_int(nodes(spec)%a)
                        ! (const_int first: it may add symbols, moving syms.)
                        hi = const_int(nodes(spec)%b)
                        syms(id)%const_size = int(max(hi - lo + 1, 0_i8))
                    end if
                end if
            else if (is_const_scalar(spec)) then
                hi = const_int(spec)
                syms(id)%const_size = int(max(hi, 0_i8))
            end if
        end if
    end subroutine declare_array

    module subroutine emit_afree(arr)
        integer, value :: arr
        integer :: pc
        pc = emit(OP_AFREE, 0, arr, 0, 0, 0, at_line, at_col)
    end subroutine emit_afree

    !> Evaluate the initializer of an array at compile time and keep its values.
    module subroutine init_array(arr, ty, r, rhs, name, implied)
        integer, value :: arr, ty, r, rhs
        character(*), intent(in) :: name
        logical, intent(in) :: implied
        integer :: saved, pc, saved_loop, saved_idx, v
        integer(i8) :: n
        logical :: saved_mode
        ! (Canonicalized as statements are: BESSEL_JN(N1, N2, X), an array.)
        v = canon_expr(rhs)
        saved = prog%nc
        saved_mode = const_mode
        saved_loop = cur_loop
        saved_idx = cur_idx
        cur_loop = 0
        const_mode = .true.
        prog%arrays(arr)%has_init = .true.
        if (implied) prog%arrays(arr)%is_allocatable = .true.
        call assign_whole_array(arr, ty, r, implied, boz_as(v, ty), name)
        pc = emit(OP_HALT, 0, 0, 0, 0, 0, at_line, at_col)
        call vm_run(saved + 1, .true.)
        n = arrs(arr)%n
        if (arrs(arr)%ndef < n) call error_at(v, 'internal error: initializer of "'//name//'" left elements undefined')
        prog%arrays(arr)%lo(1:r) = arrs(arr)%lo(1:r)
        prog%arrays(arr)%ext(1:r) = arrs(arr)%ext(1:r)
        select case (bank_of(ty))
        case (BANK_INT); prog%arrays(arr)%iv = arrs(arr)%iv(1:n)
        case (BANK_REAL); prog%arrays(arr)%rv = arrs(arr)%rv(1:n)
        case (BANK_COMPLEX); prog%arrays(arr)%zv = arrs(arr)%zv(1:n)
        case (BANK_CHAR)
            prog%arrays(arr)%sv = arrs(arr)%sv(1:n)
            ! len=*: the elements' length is that of the initializer.
            if (prog%arrays(arr)%clen < 0 .and. n > 0) prog%arrays(arr)%clen = len(arrs(arr)%sv(1)%s)
        case default; prog%arrays(arr)%lv = arrs(arr)%lv(1:n)
        end select
        if (implied) then
            prog%arrays(arr)%is_allocatable = .false.
            prog%arrays(arr)%is_static = .true.
        end if
        call truncate_code(saved)
        const_mode = saved_mode
        cur_loop = saved_loop
        cur_idx = saved_idx
    end subroutine init_array

    ! ------------------------------------------------------------ constant evaluation
    !> Compile expression n converted to type ty, run it, and return a new
    !> defined slot holding the result. The generated code is discarded.
    module recursive integer function const_value(n, ty, name) result(slot)
        integer, value :: n, ty
        character(*), intent(in) :: name
        integer :: saved, pc, saved_loop
        logical :: saved_mode
        type(val_t) :: v
        saved = prog%nc
        saved_mode = const_mode
        saved_loop = cur_loop
        cur_loop = 0
        const_mode = .true.
        call locate(n)
        if (rank_of(n) > 0) call error_at(n, 'an array cannot initialize the scalar "'//name//'"')
        ! (A component of a structure constant, t%n, is its leaf.)
        v = gen_expr(canon_expr(boz_as(n, ty)))
        if ((ty == TY_STR) .neqv. (v%ty == TY_STR)) &
            call error_at(n, 'cannot initialize '//type_name(ty)//' "'//name//'" with a '//type_name(v%ty)//' value')
        if (is_logical(ty) .neqv. is_logical(v%ty)) &
            call error_at(n, 'cannot initialize '//type_name(ty)//' "'//name//'" with a '//type_name(v%ty)//' value')
        v = convert(v, ty)
        if (prog%nc == saved) then
            ! (A literal or named constant, which needs no code: its value
            ! is its slot's initial value, which is what running would give.
            ! Running costs as much as the program compiled so far.)
            select case (bank_of(ty))
            case (BANK_INT)
                slot = new_slot(BANK_INT, name, .true., ival=prog%iinit(v%slot))
            case (BANK_REAL)
                slot = new_slot(BANK_REAL, name, .true., rval=prog%rinit(v%slot))
            case (BANK_COMPLEX)
                slot = new_slot(BANK_COMPLEX, name, .true., zval=prog%zinit(v%slot))
            case (BANK_CHAR)
                slot = new_slot(BANK_CHAR, name, .true., sval=prog%cinit(v%slot)%s)
            case default
                slot = new_slot(BANK_LOGICAL, name, .true., lval=prog%linit(v%slot))
            end select
            const_mode = saved_mode
            cur_loop = saved_loop
            return
        end if
        pc = emit(OP_HALT, 0, 0, 0, 0, 0, at_line, at_col)
        call vm_run(saved + 1, .true.)
        select case (bank_of(ty))
        case (BANK_INT)
            slot = new_slot(BANK_INT, name, .true., ival=ib(v%slot))
        case (BANK_REAL)
            slot = new_slot(BANK_REAL, name, .true., rval=rb(v%slot))
        case (BANK_COMPLEX)
            slot = new_slot(BANK_COMPLEX, name, .true., zval=zb(v%slot))
        case (BANK_CHAR)
            slot = new_slot(BANK_CHAR, name, .true., sval=cb(v%slot)%s)
        case default
            slot = new_slot(BANK_LOGICAL, name, .true., lval=lb(v%slot))
        end select
        call truncate_code(saved)
        const_mode = saved_mode
        cur_loop = saved_loop
    end function const_value

    module recursive integer(i8) function const_int(n) result(value)
        integer, value :: n
        integer :: saved, pc, saved_loop
        logical :: saved_mode
        type(val_t) :: v
        saved = prog%nc
        saved_mode = const_mode
        saved_loop = cur_loop
        cur_loop = 0
        const_mode = .true.
        call locate(n)
        v = gen_expr(canon_expr(n))
        if (.not. is_int(v%ty)) call error_at(n, 'a constant INTEGER expression is required here')
        if (prog%nc == saved) then
            ! (A literal or named constant: its slot's initial value, as in
            ! const_value.)
            value = prog%iinit(v%slot)
            const_mode = saved_mode
            cur_loop = saved_loop
            return
        end if
        pc = emit(OP_HALT, 0, 0, 0, 0, 0, at_line, at_col)
        call vm_run(saved + 1, .true.)
        value = ib(v%slot)
        call truncate_code(saved)
        const_mode = saved_mode
        cur_loop = saved_loop
    end function const_int

    module function constant_int(value, ty) result(v)
        integer(i8), intent(in) :: value
        integer, value :: ty
        type(val_t) :: v
        v%ty = ty
        v%slot = new_slot(BANK_INT, CONST_SLOT_NAME, .true., ival=value)
    end function constant_int

    module function constant_real(value, ty) result(v)
        real(dp), intent(in) :: value
        integer, value :: ty
        type(val_t) :: v
        v%ty = ty
        if (ty == TY_R16) then
            v = constant_quad(real(value, kind=qp))
        else if (ty == TY_C16) then
            ! (A CHARACTER-bank slot holding the bytes of the COMPLEX(16) value.)
            block
                character(len=32) :: bytes
                bytes = transfer(cmplx(value, 0.0_qp, kind=qp), bytes)
                v%slot = new_slot(BANK_CHAR, '', .true., sval=bytes)
            end block
        else if (is_complex(ty)) then
            v%slot = new_slot(BANK_COMPLEX, '', .true., zval=cmplx(value, 0.0_dp, kind=dp))
        else
            v%slot = new_slot(BANK_REAL, CONST_SLOT_NAME, .true., rval=value)
        end if
    end function constant_real

    !> A REAL(16) constant: a COMPLEX-bank slot holding its bits.
    module function constant_quad(value) result(v)
        real(qp), intent(in) :: value
        type(val_t) :: v
        v%ty = TY_R16
        v%slot = new_slot(BANK_COMPLEX, '', .true., zval=transfer(value, (0.0_dp, 0.0_dp)))
    end function constant_quad

    ! ------------------------------------------------------------ statements
    !> A statement; afterwards the function results it made are finalized.
    module recursive subroutine gen_stmt(s)
        integer, value :: s
        integer :: mark
        mark = npend_fin
        ! (An assignment the program writes, not one the compiler makes: what
        ! finalization and the check of its right side apply to.)
        user_assign = nodes(s)%kind == N_ASSIGN
        call gen_stmt1(s)
        user_assign = .false.
        if (npend_fin > mark) call flush_results(mark)
    end subroutine gen_stmt

    !> Compile executable statement s: defines its label, rewrites what needs it
    !> in the tree (canonicalization), then dispatches by statement kind to the
    !> procedure that compiles it.
    module recursive subroutine gen_stmt1(s)
        integer, value :: s
        integer :: id, wmark
        call locate(s)
        if (nodes(s)%label /= 0) call define_label(s)
        wmark = nbound
        call lower_box_implied_dos(s, .true.)
        canonicalizing = .true.
        call canon_tree(s)
        canonicalizing = .false.
        call lower_box_implied_dos(s, .false.)
        if (nwindows > 0) call bind_statement_windows(s)
        if (nodes(s)%kind /= N_ASSIGN) user_assign = .false.
        call grow_prep()
        select case (nodes(s)%kind)
        case (N_GOTO, N_ARITH_IF)
            call gen_goto(s)
        case (N_BLOCK)
            ! (CRITICAL, ival = 2: its STAT= is 0 on one image.)
            if (nodes(s)%ival == 2) call gen_caf_stmt(s)
            call gen_block_construct(s)
        case (N_SELECT_TYPE)
            call named_construct(.true.)
            call gen_select_type(s)
            call named_construct(.false.)
        case (N_SELECT_RANK)
            call named_construct(.true.)
            call gen_select_rank(s)
            call named_construct(.false.)
        case (N_PTR_ASSIGN)
            if (in_pure()) call check_pure_pointer(nodes(s)%a)
            call gen_ptr_assign(nodes(s)%a, nodes(s)%b)
        case (N_SYNC, N_LOCK, N_EVENT)
            call gen_caf_stmt(s)
        case (N_NULLIFY)
            call gen_nullify(s)
        case (N_ASSOCIATE)
            call gen_associate(s)
        case (N_ASSIGN)
            call gen_assign(s)
        case (N_FORALL)
            call gen_forall(s)
        case (N_DO_CONCURRENT)
            call gen_do_concurrent(s)
        case (N_FORALL_PUSH)
            call gen_forall_push(s)
        case (N_IF)
            call named_construct(.true.)
            call gen_if(s)
            call named_construct(.false.)
        case (N_DO)
            call gen_do(s)
        case (N_DO_WHILE, N_DO_FOREVER)
            call gen_loop(s)
        case (N_SELECT)
            call named_construct(.true.)
            call gen_select(s)
            call named_construct(.false.)
        case (N_WHERE)
            call gen_where(s)
        case (N_EXIT, N_CYCLE)
            call gen_exit_cycle(s)
        case (N_READ)
            if (in_pure()) then
                if (nodes(s)%b == 0) call error('READ from standard input is not allowed in '//unit_name())
                if (.not. is_char_designator(nodes(s)%b)) call error('READ from a unit is not allowed in '//unit_name())
            end if
            call gen_read(s)
        case (N_PRINT)
            ! An internal WRITE (to a CHARACTER variable) is allowed in a pure procedure.
            if (in_pure()) then
                if (nodes(s)%b == 0) call error('PRINT is not allowed in '//unit_name())
                if (.not. is_char_designator(nodes(s)%b)) call error('WRITE to a unit is not allowed in '//unit_name())
            end if
            call gen_print(s)
        case (N_IOCTL)
            if (in_pure()) call error(upper(nodes(s)%name)//' is not allowed in '//unit_name())
            call gen_ioctl(s)
        case (N_DATA)
            ! Initial values, set at compile time wherever the statement is.
            call gen_data(s)
        case (N_EQUIV)
            call gen_equivalence(s)
        case (N_STOP)
            if (in_pure() .and. nodes(s)%ival == 2) call error('PAUSE is not allowed in '//unit_name())
            if (in_pure() .and. nodes(s)%ival /= 1) call error('STOP is not allowed in '//unit_name()//'; ERROR STOP is')
            call gen_stop(s)
        case (N_CALL_STMT)
            ! Conditional arguments (F2023) that are variables or .NIL.: a
            ! call for each alternative.
            if (lower_conditional_call(s)) return
            id = lookup(nodes(s)%name)
            if (id > 0) then
                if (syms(id)%proc == 0) call error('"'//nodes(s)%name//'" is not a subroutine')
                if (.not. procs(syms(id)%proc)%is_sub) &
                    call error('"'//nodes(s)%name//'" is a function; use it in an expression, not with CALL')
                if (procs(syms(id)%proc)%elemental .and. has_array_arg(s)) then
                    call gen_elemental_call(s)
                else
                    call gen_sub_call(s, syms(id)%proc)
                end if
            else
                ! (MOVE_ALLOC, MVBITS, SPLIT and TOKENIZE are simple, so pure.)
                if (in_pure() .and. .not. any(nodes(s)%name == ['move_alloc', 'split     ', 'tokenize  ', &
                                                               'mvbits    '])) then
                    if (in_simple()) &
                        call error('"'//nodes(s)%name//'" is not simple, so '//unit_name()//' cannot call it')
                    call error('"'//nodes(s)%name//'" is not pure, so '//unit_name()//' cannot call it')
                end if
                if (concurrent_depth > 0 .and. nodes(s)%name /= 'move_alloc' .and. nodes(s)%name /= 'mvbits') &
                    call error('"'//nodes(s)%name//'" is not pure, so a DO CONCURRENT construct cannot call it')
                call gen_call_stmt(s)
            end if
        case (N_RETURN)
            if (cur_proc == 0) then
                ! In the main program (an extension of gfortran's and ifx's):
                ! the program ends, as at its END statement.
                call std_extension('RETURN in a main program', at_line, at_col)
                id = emit(OP_HALT, 0, 0, 0, 0, 0, at_line, at_col)
            else
                call emit_return()
            end if
        case (N_USE)
            call error('USE statements must come first')
        case (N_ACCESS)
            call error('PUBLIC and PRIVATE statements are only allowed in a module, before CONTAINS')
        case (N_ALLOCATE, N_DEALLOCATE)
            call gen_allocate(s)
        case (N_CONTINUE)
            continue
        case (N_DECL, N_ATTR)
            call error('declarations must come before executable statements')
        case (N_NAMELIST)
            call error('NAMELIST statements must come before executable statements')
        case (N_IMPLICIT_NONE)
            call error('IMPLICIT NONE must come before other declarations')
        case default
            call error('internal error: unexpected statement node')
        end select
        call locate(s)
        if (nbound > wmark) call unbind_windows(wmark)
    contains
        !> A named IF, SELECT CASE or SELECT TYPE construct can be left with
        !> EXIT name: it is on the construct stack while its body is compiled.
        subroutine named_construct(start)
            logical, intent(in) :: start
            if (nodes(s)%name == '') return
            if (start) then
                call push_construct(nodes(s)%name, .false.)
            else
                call pop_construct(0, prog%nc + 1)
            end if
        end subroutine named_construct
    end subroutine gen_stmt1

    module recursive subroutine gen_block(parent)
        integer, value :: parent
        integer :: i
        if (blk_depth == size(blk_stack)) call error('blocks are nested too deeply')
        blk_count = blk_count + 1
        blk_depth = blk_depth + 1
        blk_stack(blk_depth) = blk_count
        do i = 1, nkids(parent)
            call gen_stmt(kid(parent, i))
        end do
        blk_depth = blk_depth - 1
    end subroutine gen_block

    ! ------------------------------------------------------------ SELECT TYPE
    ! The dynamic type of the selector's object selects a block: TYPE IS for
    ! that type, else CLASS IS for the most extended type it extends, else
    ! CLASS DEFAULT. In the block the associate name (or the selector's
    ! name) is the object, with the guard's type.
    ! ------------------------------------------------------------ conditional expressions
    !> (c1 ? e1 : c2 ? e2 : ... : e), a scalar: the conditions in turn until
    !> one is true, then only its alternative is evaluated (or the last). The
    !> alternatives must have the same type and kind (CHARACTER lengths may
    !> differ: the result has the chosen one's).
    module recursive function gen_conditional(n) result(v)
        integer, value :: n
        type(val_t) :: v
        type(val_t) :: c, x
        integer :: i, pc, jf, nend, sdt
        integer, allocatable :: ends(:)
        logical :: first
        allocate (ends(nkids(n)))
        nend = 0
        first = .true.
        do i = 1, nkids(n), 2
            if (is_struct(kid(n, min(i + 1, nkids(n))), sdt)) &
                call error_at(n, 'conditional expressions of derived type are not supported yet')
            if (i == nkids(n)) then
                x = gen_expr(kid(n, i))
                call take(x, kid(n, i))
                exit
            end if
            c = gen_expr(kid(n, i))
            call locate(kid(n, i))
            if (.not. is_logical(c%ty) .or. rank_of(kid(n, i)) > 0) &
                call error('the condition of a conditional expression must be a scalar LOGICAL')
            jf = emit(OP_JMPF, 0, c%slot, 0, 0, 0, at_line, at_col)
            x = gen_expr(kid(n, i + 1))
            call take(x, kid(n, i + 1))
            nend = nend + 1
            ends(nend) = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
            call patch_target(jf, prog%nc + 1)
        end do
        do i = 1, nend
            call patch_target(ends(i), prog%nc + 1)
        end do
    contains
        subroutine take(val, at)
            type(val_t), intent(in) :: val
            integer, value :: at
            if (first) then
                v = temp(val%ty)
                first = .false.
            else if (val%ty /= v%ty) then
                call error_at(at, 'the alternatives of a conditional expression must have the same type and '// &
                              'kind, not '//type_name(v%ty)//' and '//type_name(val%ty))
            end if
            call locate(at)
            pc = emit(mov_op(v%ty), v%slot, val%slot, 0, 0, 0, at_line, at_col)
        end subroutine take
    end function gen_conditional

    !> An array-valued conditional expression: the chosen alternative assigned
    !> to a hidden ALLOCATABLE array (the alternatives may differ in shape).
    module recursive function gen_conditional_array(n) result(av)
        integer, value :: n
        type(val_t) :: av
        type(val_t) :: c
        integer :: i, pc, jf, nend, r, ty, arr, id
        integer, allocatable :: ends(:)
        r = rank_of(n)
        ty = value_type(kid(n, 2))
        arr = new_array('', r)
        call set_array_type(arr, ty)
        if (ty == TY_STR) prog%arrays(arr)%clen = -1
        prog%arrays(arr)%is_allocatable = .true.
        nhidden = nhidden + 1
        id = add_symbol('$cond'//int_str(int(nhidden, kind=i8)), ty, 0, .false.)
        syms(id)%rank = r
        syms(id)%arr = arr
        syms(id)%is_alloc = .true.
        call locate(n)
        pc = emit(OP_AFREE, 0, arr, 0, 0, 0, at_line, at_col)
        allocate (ends(nkids(n)))
        nend = 0
        do i = 1, nkids(n), 2
            if (i == nkids(n)) then
                call take(kid(n, i))
                exit
            end if
            c = gen_expr(kid(n, i))
            call locate(kid(n, i))
            if (.not. is_logical(c%ty) .or. rank_of(kid(n, i)) > 0) &
                call error('the condition of a conditional expression must be a scalar LOGICAL')
            jf = emit(OP_JMPF, 0, c%slot, 0, 0, 0, at_line, at_col)
            call take(kid(n, i + 1))
            nend = nend + 1
            ends(nend) = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
            call patch_target(jf, prog%nc + 1)
        end do
        do i = 1, nend
            call patch_target(ends(i), prog%nc + 1)
        end do
        av = val_t(arr, ty)
    contains
        recursive subroutine take(x)
            integer, value :: x
            if (rank_of(x) /= r) call error_at(x, 'the alternatives of a conditional expression must have the '// &
                                               'same rank')
            if (value_type(x) /= ty) call error_at(x, 'the alternatives of a conditional expression must have '// &
                                                   'the same type and kind')
            call emit_assignment(name_node_of(id), x)
        end subroutine take
    end function gen_conditional_array

    !> CALL with a conditional argument (F2023) whose alternatives are all
    !> variables, or include .NIL. (absent): an IF construct with the call for
    !> each alternative, so that a variable is passed as such (it may be
    !> defined) and .NIL. leaves its argument out. (Other conditional
    !> arguments are values.)
    module recursive logical function lower_conditional_call(s) result(done)
        integer, value :: s
        integer :: j, k, arg, ifn, arm, i, nk
        done = .false.
        do j = 1, nkids(s)
            arg = kid(s, j)
            if (nodes(arg)%kind == N_KWARG) arg = nodes(arg)%a
            if (nodes(arg)%kind /= N_COND) cycle
            if (.not. needs_calls(arg)) cycle
            ! An IF construct: one arm per alternative.
            ifn = new_node(N_IF, nodes(s)%line, nodes(s)%col)
            nodes(ifn)%name = ''
            nodes(ifn)%label = nodes(s)%label
            nk = nkids(arg)
            do i = 1, nk, 2
                arm = new_node(N_ARM, nodes(s)%line, nodes(s)%col)
                if (i < nk) nodes(arm)%a = kid(arg, i)
                k = call_with(j, kid(arg, min(i + 1, nk)))
                if (i == nk) k = call_with(j, kid(arg, i))
                call add_kid(arm, k)
                call add_kid(ifn, arm)
            end do
            call gen_stmt(ifn)
            done = .true.
            return
        end do
    contains
        logical function needs_calls(c) result(yes)
            integer, value :: c
            integer :: q, x
            logical :: all_vars
            yes = .false.
            all_vars = .true.
            do q = 2, nkids(c) + 1, 2
                x = kid(c, min(q, nkids(c)))
                if (nodes(x)%kind == N_NAME .and. nodes(x)%name == '$nil') then
                    yes = .true.
                else if (.not. (nodes(x)%kind == N_NAME .or. nodes(x)%kind == N_CALL .or. &
                                nodes(x)%kind == N_COMPONENT .or. nodes(x)%kind == N_SUBSTR)) then
                    all_vars = .false.
                end if
            end do
            yes = yes .or. all_vars
        end function needs_calls

        !> A copy of the call with argument j given by v (.NIL.: left out; a
        !> positional argument after it then needs its keyword).
        integer function call_with(j0, v) result(c)
            integer, value :: j0, v
            integer :: q, a, pid, npos, id, kw
            logical :: drop
            c = new_node(N_CALL_STMT, nodes(s)%line, nodes(s)%col)
            nodes(c)%name = nodes(s)%name
            nodes(c)%a = nodes(s)%a
            drop = nodes(v)%kind == N_NAME .and. nodes(v)%name == '$nil'
            pid = 0
            id = lookup(nodes(s)%name)
            if (id > 0) pid = syms(id)%proc
            npos = 0
            do q = 1, nkids(s)
                a = kid(s, q)
                if (nodes(a)%kind /= N_KWARG) npos = npos + 1
                if (q == j0) then
                    if (drop) cycle
                    if (nodes(a)%kind == N_KWARG) then
                        kw = new_node(N_KWARG, nodes(a)%line, nodes(a)%col)
                        nodes(kw)%name = nodes(a)%name
                        nodes(kw)%a = v
                        call add_kid(c, kw)
                    else
                        call add_kid(c, v)
                    end if
                    cycle
                end if
                if (drop .and. q > j0 .and. nodes(a)%kind /= N_KWARG) then
                    ! (After a left-out argument: by keyword.)
                    if (pid == 0) call error_at(a, '.NIL. before other positional arguments needs them given '// &
                                                'by keyword here')
                    if (npos > procs(pid)%ono) call error_at(a, 'too many arguments')
                    kw = new_node(N_KWARG, nodes(a)%line, nodes(a)%col)
                    nodes(kw)%name = procs(pid)%oname(npos)%s
                    nodes(kw)%a = a
                    call add_kid(c, kw)
                    cycle
                end if
                call add_kid(c, a)
            end do
        end function call_with
    end function lower_conditional_call

    ! ------------------------------------------------------------ assumed rank
    !> A scalar or array actual argument for an assumed-rank dummy: an array
    !> is passed as it is (a section, copied); a scalar in a temporary array
    !> of rank 0. With out (an INTENT(OUT) dummy), the scalar (a variable or
    !> an array element) need not be defined: the temporary gets its value
    !> and whether it is defined, unchecked.
    module recursive function assumed_rank_actual(k, out) result(v)
        integer, value :: k
        logical, intent(in), optional :: out
        type(val_t) :: v
        type(val_t) :: sv, zero
        integer :: t, pc, id, src
        type(val_t) :: tv
        logical :: plain
        if (rank_of(k) > 0 .or. is_assumed_rank_name(k)) then
            v = gen_array(k, TY_NONE)
            return
        end if
        ! (A scalar variable need not be defined: its value and whether it
        ! is defined are copied, as for an INTENT(OUT) dummy.)
        plain = .false.
        if (present(out)) plain = out
        if (nodes(k)%kind == N_NAME) then
            id = lookup(nodes(k)%name)
            if (id > 0) then
                if (syms(id)%slot > 0 .and. syms(id)%rank == 0 .and. .not. syms(id)%is_param .and. &
                    syms(id)%proc == 0 .and. syms(id)%ty /= TY_DT .and. .not. is_enum(syms(id)%ty)) plain = .true.
            end if
        end if
        if (plain) then
            call locate(k)
            v%ty = value_type(k)
            t = new_temp_array(0, v%ty)
            if (v%ty == TY_STR) prog%arrays(t)%clen = -1
            pc = emit(OP_AFREE, 0, t, 0, 0, 0, at_line, at_col)
            pc = emit(OP_ALLOC, 0, t, 0, 0, 0, at_line, at_col)
            id = lookup(nodes(k)%name)
            if (nodes(k)%kind == N_NAME) then
                src = syms(id)%slot
            else
                tv = temp(v%ty)
                src = tv%slot
                pc = emit(OP_ALOADX, src, syms(id)%arr, gen_index(k, id), 0, 0, at_line, at_col)
            end if
            zero = constant_int(0_i8, TY_I8)
            pc = emit(OP_ASTOREX, 0, t, zero%slot, src, 0, at_line, at_col)
            v%slot = t
            return
        end if
        sv = gen_expr(k)
        call locate(k)
        t = new_temp_array(0, sv%ty)
        if (sv%ty == TY_STR) prog%arrays(t)%clen = -1
        pc = emit(OP_AFREE, 0, t, 0, 0, 0, at_line, at_col)
        pc = emit(OP_ALLOC, 0, t, 0, 0, 0, at_line, at_col)
        zero = constant_int(0_i8, TY_I8)
        pc = emit(OP_ASTORE, 0, t, zero%slot, sv%slot, 0, at_line, at_col)
        v = val_t(t, sv%ty)
    end function assumed_rank_actual

    module logical function is_assumed_rank_name(k) result(yes)
        integer, value :: k
        integer :: id
        yes = .false.
        if (nodes(k)%kind /= N_NAME) return
        id = lookup(nodes(k)%name)
        if (id == 0) return
        yes = syms(id)%assumed_rank
    end function is_assumed_rank_name

    !> Procedure f has assumed-rank dummies: each may only be the argument of
    !> an inquiry (RANK, SIZE, SHAPE, LBOUND, UBOUND, KIND, PRESENT, LEN,
    !> IS_CONTIGUOUS, STORAGE_SIZE), an actual argument (to an assumed-rank
    !> dummy: checked at the call), or the selector of SELECT RANK, in whose
    !> blocks its name (if not given another) has a known rank.
    module subroutine check_assumed_rank_uses(f)
        integer, value :: f
        integer :: j
        do j = 1, nkids(f)
            call walk(kid(f, j), 0, '')
        end do
    contains
        !> For check_assumed_rank_uses: check each use of an assumed-rank dummy
        !> under n (parent: the node above n; shadow: a name SELECT RANK gives a
        !> rank to, which is not checked).
        recursive subroutine walk(n, parent, shadow)
            integer, value :: n, parent
            character(*), intent(in) :: shadow
            integer :: j, g
            if (n == 0) return
            select case (nodes(n)%kind)
            case (N_TYPEDEF, N_INTERFACE, N_USE, N_CONTAINS, N_FUNCTION, N_ACCESS, N_ATTR, N_IMPLICIT_NONE, &
                  N_INT, N_REAL, N_STR, N_LOGIC, N_BOZ)
                return
            case (N_NAME)
                if (nodes(n)%name == shadow) return
                if (is_assumed_rank_name(n) .and. .not. allowed(parent)) &
                    call error_at(n, 'assumed-rank array "'//nodes(n)%name//'" can only be used in an inquiry '// &
                                  '(RANK, SIZE, SHAPE, ...), as an argument or in SELECT RANK')
                return
            case (N_CALL)
                if (nodes(n)%name /= shadow) then
                    if (assumed_rank_sym(nodes(n)%name)) &
                        call error_at(n, 'assumed-rank array "'//nodes(n)%name//'" cannot be subscripted; '// &
                                      'use SELECT RANK')
                end if
            case (N_KWARG)
                call walk(nodes(n)%a, parent, shadow)
                return
            case (N_SELECT_RANK)
                ! (The selector itself is checked by SELECT RANK; in the
                ! blocks its name, unless an associate name is given, has a
                ! rank.)
                if (nodes(nodes(n)%a)%kind /= N_NAME) call walk(nodes(n)%a, n, shadow)
                do j = 1, nkids(n)
                    g = kid(n, j)
                    if (nodes(n)%c == 0 .and. nodes(nodes(n)%a)%kind == N_NAME) then
                        call walk_kids(g, nodes(nodes(n)%a)%name)
                    else
                        call walk_kids(g, shadow)
                    end if
                end do
                return
            end select
            call walk(nodes(n)%a, n, shadow)
            call walk(nodes(n)%b, n, shadow)
            if (nodes(n)%kind /= N_FUNCTION) call walk(nodes(n)%c, n, shadow)
            call walk(nodes(n)%d, n, shadow)
            do j = 1, nkids(n)
                call walk(kid(n, j), n, shadow)
            end do
        end subroutine walk

        recursive subroutine walk_kids(g, shadow)
            integer, value :: g
            character(*), intent(in) :: shadow
            integer :: j
            do j = 1, nkids(g)
                call walk(kid(g, j), g, shadow)
            end do
        end subroutine walk_kids

        logical function assumed_rank_sym(nm) result(yes)
            character(*), intent(in) :: nm
            integer :: id
            yes = .false.
            id = lookup(nm)
            if (id > 0) yes = syms(id)%assumed_rank
        end function assumed_rank_sym

        logical function allowed(p) result(yes)
            integer, value :: p
            integer :: id
            yes = .false.
            if (p == 0) return
            if (nodes(p)%kind == N_CALL_STMT) then
                yes = .true.
            else if (nodes(p)%kind == N_CALL) then
                select case (nodes(p)%name)
                case ('rank', 'size', 'shape', 'lbound', 'ubound', 'kind', 'present', 'len', 'is_contiguous', &
                      'storage_size')
                    yes = .true.
                case default
                    ! A procedure: the call checks the dummy.
                    id = lookup(nodes(p)%name)
                    yes = .true.
                    if (id > 0) yes = syms(id)%rank == 0 .or. syms(id)%proc > 0
                end select
            end if
        end function allowed
    end subroutine check_assumed_rank_uses

    !> SELECT RANK: the selector's rank at run time, and the block of the
    !> RANK (n) that matches it (or RANK DEFAULT), in which the selector (or
    !> the associate name) is the same storage as an array of rank n (n = 0:
    !> a scalar, a one-element view used as ALLOCATABLE scalars are); in RANK
    !> DEFAULT it stays assumed-rank. RANK (*) is for assumed-size actual
    !> arguments, which sfort does not pass to assumed-rank dummies: it never
    !> matches.
    module recursive subroutine gen_select_rank(s)
        integer, value :: s
        integer :: sel, xid, i, g, n, pc, jskip, nend, ends(MAX_RANK + 3), dflt
        logical :: seen(0:MAX_RANK), star
        type(val_t) :: r, c, cv
        character(:), allocatable :: an
        call locate(s)
        sel = nodes(s)%a
        if (.not. is_assumed_rank_name(sel)) &
            call error_at(sel, 'the selector of SELECT RANK must be an assumed-rank array')
        xid = lookup(nodes(sel)%name)
        an = nodes(sel)%name
        if (nodes(s)%c /= 0) an = nodes(nodes(s)%c)%name
        r = temp(TY_I4)
        pc = emit(OP_RANK, r%slot, syms(xid)%arr, 0, 0, 0, at_line, at_col)
        c = temp(TY_L)
        seen = .false.
        star = .false.
        dflt = 0
        nend = 0
        do i = 1, nkids(s)
            g = kid(s, i)
            call locate(g)
            if (nodes(g)%ival == 1) then
                if (dflt /= 0) call error_at(g, 'RANK DEFAULT is given twice')
                dflt = g
                cycle
            end if
            if (nodes(g)%op == 1) then
                if (star) call error_at(g, 'RANK (*) is given twice')
                star = .true.
                cycle
            end if
            if (.not. is_const_scalar(nodes(g)%a)) call error_at(nodes(g)%a, 'a RANK value must be a constant')
            n = int(const_int(nodes(g)%a))
            call locate(g)
            if (n < 0 .or. n > MAX_RANK) call error_at(nodes(g)%a, 'a RANK value must be from 0 to '// &
                                                       int_str(int(MAX_RANK, kind=i8)))
            if (seen(n)) call error_at(g, 'RANK ('//int_str(int(n, kind=i8))//') is given twice')
            seen(n) = .true.
            cv = constant_int(int(n, kind=i8), TY_I4)
            pc = emit(OP_IEQ, c%slot, r%slot, cv%slot, 0, 0, at_line, at_col)
            jskip = emit(OP_JMPF, 0, c%slot, 0, 0, 0, at_line, at_col)
            call rank_block(g, n)
            nend = nend + 1
            ends(nend) = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
            call patch_target(jskip, prog%nc + 1)
        end do
        if (dflt /= 0) call rank_block(dflt, -1)
        do i = 1, nend
            call patch_target(ends(i), prog%nc + 1)
        end do
    contains
        !> The block of guard g, with the name an of rank rk (-1: assumed).
        recursive subroutine rank_block(g, rk)
            integer, value :: g, rk
            integer :: saved, arr, id, x
            x = syms(xid)%arr
            saved = cur_scope
            cur_scope = push_scope(saved)
            arr = new_array(an, max(rk, 1))
            prog%arrays(arr)%bank = prog%arrays(x)%bank
            prog%arrays(arr)%kind = prog%arrays(x)%kind
            prog%arrays(arr)%clen = prog%arrays(x)%clen
            prog%arrays(arr)%assumed_rank = rk < 0
            prog%arrays(arr)%is_scalar = rk == 0
            id = add_symbol(an, syms(xid)%ty, 0, .false.)
            syms(id)%rank = max(rk, 1)
            syms(id)%arr = arr
            syms(id)%intent_in = syms(xid)%intent_in
            syms(id)%alloc_scalar = rk == 0
            syms(id)%assumed_rank = rk < 0
            call locate(g)
            pc = emit(OP_BIND, arr, x, 0, 0, 0, at_line, at_col)
            call gen_block(g)
            cur_scope = saved
        end subroutine rank_block
    end subroutine gen_select_rank

    !> SELECT TYPE construct s: the selector's dynamic type (from its handle, or
    !> from a CLASS(*) value) is tested against the TYPE IS guards, then the CLASS
    !> IS guards from the most extended type, then CLASS DEFAULT; the chosen
    !> block runs with the associate name as an object of the guard's type.
    module recursive subroutine gen_select_type(s)
        integer, value :: s
        integer, parameter :: NO_SUCH_KIND = -1 !! (guard_type: a kind sfort lacks)
        integer :: h, sdt, hid, g, i, pc, t, best, depth, bd, ndone, k, an_node, jskip, gt, k2
        integer :: ends(512), nend, jumps(512), njump, xid
        integer, allocatable :: order(:)
        logical :: poly, used(256), anysel, anyarr
        type(val_t) :: tid, c, cv, aval
        character(:), allocatable :: an
        call locate(s)
        anysel = is_any_node(nodes(s)%a)
        ! A CLASS(*) array: its dynamic type is that of the array it is bound to.
        xid = any_array_sym(nodes(s)%a)
        anyarr = xid > 0
        if (anyarr) then
            if (nodes(nodes(s)%a)%kind /= N_NAME) &
                call error_at(nodes(s)%a, 'SELECT TYPE of a part of a CLASS(*) array is not supported yet')
            anysel = .true.
        end if
        if (anyarr) then
            h = nodes(s)%a
            sdt = 0
            poly = .true.
        else if (anysel) then
            h = nodes(s)%a
            sdt = 0
            poly = .true.
        else
            h = dt_handle(nodes(s)%a, sdt, poly)
        end if
        if (class_array_dt(nodes(s)%a) /= 0) &
            call error_at(nodes(s)%a, 'SELECT TYPE of a whole CLASS array is not supported yet; select an element')
        if (h == 0 .or. .not. poly) call error_at(nodes(s)%a, 'the selector of SELECT TYPE must be polymorphic (CLASS)')
        if (nkids(s) > size(used)) call error('too many guards in SELECT TYPE')
        an = ''
        if (nodes(s)%c /= 0) then
            an = nodes(nodes(s)%c)%name
        else if (nodes(nodes(s)%a)%kind == N_NAME) then
            an = nodes(nodes(s)%a)%name
        end if
        ! The handle, fixed now, and the dynamic type.
        hid = hidden_handle()
        if (anyarr) then
            tid = any_array_type(xid)
        else if (anysel) then
            ! CLASS(*): the value is type * ANY_SHIFT + the object.
            aval = gen_expr(h)
            call locate(s)
            cv = constant_int(ANY_SHIFT, TY_I8)
            tid = temp(TY_I8)
            pc = emit(OP_IDIV, tid%slot, aval%slot, cv%slot, 0, 8, at_line, at_col)
            pc = emit(OP_IMOD, syms(hid)%slot, aval%slot, cv%slot, 0, 8, at_line, at_col)
        else
            call emit_assignment(name_node_of(hid), h)
            t = new_node(N_CALL, at_line, at_col)
            nodes(t)%name = tid_name(sdt)
            call add_kid(t, name_node_of(hid))
            tid = gen_expr(t)
        end if
        call locate(s)
        c = temp(TY_L)
        nend = 0
        do i = 1, nkids(s)
            g = kid(s, i)
            if (nodes(g)%op == 3) cycle
            call locate(g)
            gt = guard_type(g)
            if (gt == NO_SUCH_KIND) cycle
            if (gt > 0 .and. any(wrapper == gt) .and. .not. anysel) &
                call error_at(g, 'an intrinsic type in a type guard needs a CLASS(*) selector')
            if (gt > 0 .and. any(wrapper == gt) .and. nodes(g)%op == 2) &
                call error_at(g, 'CLASS IS needs a derived type')
            if (.not. anysel) then
                if (.not. extends_type(gt, sdt)) call error_at(g, dt_name(gt)//' does not extend '//dt_name(sdt))
            end if
            do k = 1, i - 1
                if (nodes(kid(s, k))%op == nodes(g)%op .and. nodes(kid(s, k))%op /= 3) then
                    if (guard_type(kid(s, k)) == gt .and. gt /= NO_SUCH_KIND) &
                        call error_at(g, 'this type guard is given twice')
                end if
                if (nodes(kid(s, k))%op == 3 .and. nodes(g)%op == 3) &
                    call error_at(g, 'this type guard is given twice')
            end do
        end do
        ! The order of the tests: TYPE IS, then CLASS IS from the most extended.
        allocate (order(nkids(s)))
        ndone = 0
        used = .false.
        do i = 1, nkids(s)
            if (nodes(kid(s, i))%op == 1) then
                ndone = ndone + 1
                order(ndone) = i
                used(i) = .true.
            end if
        end do
        do
            best = 0
            bd = -1
            do i = 1, nkids(s)
                if (used(i) .or. nodes(kid(s, i))%op /= 2) cycle
                depth = 0
                t = guard_type(kid(s, i))
                do while (dtypes(t)%parent /= 0)
                    depth = depth + 1
                    t = dtypes(t)%parent
                end do
                if (depth > bd) then
                    bd = depth
                    best = i
                end if
            end do
            if (best == 0) exit
            ndone = ndone + 1
            order(ndone) = best
            used(best) = .true.
        end do
        do i = 1, nkids(s)
            if (.not. used(i)) then
                ndone = ndone + 1
                order(ndone) = i
            end if
        end do
        do k = 1, ndone
            g = kid(s, order(k))
            call locate(g)
            njump = 0
            jskip = 0
            if (nodes(g)%op /= 3) then
                gt = guard_type(g)
                ! (No value has a kind sfort lacks: the block is never run.)
                if (gt == NO_SUCH_KIND) cycle
                do t = 1, ndtypes
                    if (anyarr) then
                        ! (An intrinsic type by its bank and kind; a derived
                        ! type's objects have handles, see ANY_ARR_DT.)
                        if (nodes(g)%op == 1 .and. t /= gt) cycle
                        if (nodes(g)%op == 2 .and. .not. extends_type(t, gt)) cycle
                        if (any(wrapper == t)) then
                            cv = constant_int(int(any_type_code(dtypes(t)%leaves(1)%ty), kind=i8), TY_I8)
                        else
                            if (dtypes(t)%heap == 0) cycle
                            cv = constant_int(int(ANY_ARR_DT + t, kind=i8), TY_I8)
                        end if
                        pc = emit(OP_IEQ, c%slot, tid%slot, cv%slot, 0, 0, at_line, at_col)
                        njump = njump + 1
                        jumps(njump) = emit(OP_JMPT, 0, c%slot, 0, 0, 0, at_line, at_col)
                        cycle
                    end if
                    if (nodes(g)%op == 1 .and. t /= gt) cycle
                    if (nodes(g)%op == 2 .and. .not. extends_type(t, gt)) cycle
                    cv = constant_int(int(t, kind=i8), TY_I8)
                    pc = emit(OP_IEQ, c%slot, tid%slot, cv%slot, 0, 0, at_line, at_col)
                    njump = njump + 1
                    jumps(njump) = emit(OP_JMPT, 0, c%slot, 0, 0, 0, at_line, at_col)
                end do
                jskip = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
                do i = 1, njump
                    call patch_target(jumps(i), prog%nc + 1)
                end do
            else
                gt = sdt
            end if
            ! The block, with the associate name of the guard's type.
            an_node = cur_scope
            cur_scope = push_scope(an_node)
            if (len(an) > 0 .and. anyarr) then
                call array_guard_name(an, gt, nodes(g)%op == 3)
            else if (len(an) > 0) then
                if (anysel .and. nodes(g)%op == 3) then
                    ! CLASS DEFAULT of a CLASS(*) selector: still CLASS(*).
                    k2 = add_symbol(an, TY_I8, aval%slot, .false.)
                    syms(k2)%is_any = .true.
                else if (any(wrapper == gt)) then
                    call intrinsic_guard_name(an, gt, hid)
                else
                    call guard_name(an, gt, nodes(g)%op /= 1, hid)
                end if
            end if
            call gen_block(g)
            cur_scope = an_node
            nend = nend + 1
            ends(nend) = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
            if (jskip /= 0) call patch_target(jskip, prog%nc + 1)
        end do
        do i = 1, nend
            call patch_target(ends(i), prog%nc + 1)
        end do
    contains
        !> The type of guard gg (a wrapper type for an intrinsic type), or
        !> NO_SUCH_KIND for an intrinsic type of a kind that gfortran has and
        !> sfort lacks, which no value can have: real(10), complex(10) or
        !> integer(16). (An extension: a processor rejects a kind it lacks, so
        !> with -std= it is an error. M_io has such guards.)
        integer function guard_type(gg) result(gty)
            integer, value :: gg
            integer :: bt, ity
            integer(i8) :: kk
            if (nodes(gg)%name(1:1) /= '$') then
                gty = find_type(nodes(gg)%name)
                return
            end if
            select case (nodes(gg)%name)
            case ('$integer'); bt = BASE_INTEGER
            case ('$real'); bt = BASE_REAL
            case ('$doubleprecision'); bt = BASE_DOUBLE
            case ('$complex'); bt = BASE_COMPLEX
            case ('$logical'); bt = BASE_LOGICAL
            case default; bt = BASE_CHARACTER
            end select
            if (bt /= BASE_CHARACTER .and. nodes(gg)%a /= 0) then
                kk = const_int(nodes(gg)%a)
                gty = NO_SUCH_KIND
                if ((bt == BASE_REAL .and. (kk == 10 .or. kk < 0)) .or. &
                    (bt == BASE_COMPLEX .and. (kk == 10 .or. kk < 0)) .or. &
                    ((bt == BASE_INTEGER .or. bt == BASE_LOGICAL) .and. (kk == 16 .or. kk < 0))) then
                    call std_extension('a TYPE IS guard of a kind sfort lacks', at_line, at_col)
                    return
                end if
            end if
            if (bt == BASE_CHARACTER) then
                ity = TY_STR
            else
                ity = base_type(bt, nodes(gg)%a)
            end if
            gty = wrapper(ity)
        end function guard_type

        !> In TYPE IS (an intrinsic type): the name is the value itself, a
        !> scalar pointer to the wrapper object's component.
        subroutine intrinsic_guard_name(name, w, hsym)
            character(*), intent(in) :: name
            integer, value :: w, hsym
            integer :: arr, id2, col, ipc
            type(val_t) :: one, idx
            arr = new_array(name, 1)
            call set_array_type(arr, dtypes(w)%leaves(1)%ty)
            if (dtypes(w)%leaves(1)%ty == TY_STR) prog%arrays(arr)%clen = -1
            prog%arrays(arr)%is_pointer = .true.
            id2 = add_symbol(name, dtypes(w)%leaves(1)%ty, 0, .false.)
            syms(id2)%rank = 1
            syms(id2)%arr = arr
            syms(id2)%is_pointer = .true.
            syms(id2)%ptr_scalar = .true.
            col = lookup(heap_name(w)//'%v')
            one = constant_int(1_i8, TY_I8)
            idx = temp(TY_I8)
            ipc = emit(OP_ISUB, idx%slot, syms(hsym)%slot, one%slot, 0, 8, at_line, at_col)
            ipc = emit(OP_PASSOC_ELEM, arr, syms(col)%arr, idx%slot, 0, 0, at_line, at_col)
        end subroutine intrinsic_guard_name

        !> In a guard of a CLASS(*) array selector (symbol xid): the name is a
        !> view of the same array, of the guard's intrinsic type w (still
        !> CLASS(*) in CLASS DEFAULT; a derived type's guard never runs).
        subroutine array_guard_name(name, w, dflt)
            character(*), intent(in) :: name
            integer, value :: w
            logical, intent(in) :: dflt
            integer :: arr, id2, ity, ipc
            if (.not. dflt .and. .not. any(wrapper == w)) then
                ! A derived type: a CLASS array of the same handles.
                if (syms(xid)%rank /= 1) call error('a CLASS(*) array of rank above 1 cannot hold '//dt_name(w)// &
                                                    ' yet')
                id2 = add_symbol(name, TY_I8, 0, .false.)
                syms(id2)%rank = 1
                syms(id2)%arr = syms(xid)%arr
                syms(id2)%ptr_dt = w
                syms(id2)%is_class = .true.
                syms(id2)%intent_in = syms(xid)%intent_in
                id2 = add_symbol(name//'$h', TY_I8, 0, .false.)
                syms(id2)%rank = 1
                syms(id2)%arr = syms(xid)%arr
                syms(id2)%intent_in = syms(xid)%intent_in
                return
            end if
            if (dflt) then
                id2 = add_symbol(name, TY_I8, 0, .false.)
                syms(id2)%is_any = .true.
                syms(id2)%rank = syms(xid)%rank
                syms(id2)%arr = syms(xid)%arr
                syms(id2)%intent_in = syms(xid)%intent_in
                return
            end if
            ity = dtypes(w)%leaves(1)%ty
            arr = new_array(name, syms(xid)%rank)
            call set_array_type(arr, ity)
            id2 = add_symbol(name, ity, 0, .false.)
            syms(id2)%rank = syms(xid)%rank
            syms(id2)%arr = arr
            syms(id2)%intent_in = syms(xid)%intent_in
            prog%arrays(arr)%keep_bounds = .true.
            ipc = emit(OP_BIND, arr, syms(xid)%arr, 0, 0, 0, at_line, at_col)
        end subroutine array_guard_name

        subroutine guard_name(name, t, is_poly, hsym)
            character(*), intent(in) :: name
            integer, value :: t, hsym
            logical, intent(in) :: is_poly
            integer :: id2
            id2 = add_symbol(name, TY_DT, syms(hsym)%slot, .false.)
            syms(id2)%dt = t
            syms(id2)%ptr_dt = t
            syms(id2)%is_class = is_poly
            id2 = add_symbol(name//'$h', TY_I8, syms(hsym)%slot, .false.)
            syms(id2)%ptr_dt = t
            syms(id2)%intent_in = .true.
        end subroutine guard_name
    end subroutine gen_select_type

    ! ------------------------------------------------------------ pointers
    !> A POINTER entity: an array entry with no storage of its own until it is
    !> associated (a scalar pointer is an array of one element).
    module subroutine declare_pointer(e, name, ty, shape, clen, attrs)
        integer, value :: e, ty, shape, clen, attrs
        character(*), intent(in) :: name
        integer :: r, dm, spec, arr, id, pc
        r = 0
        if (shape /= 0) then
            r = nkids(shape)
            do dm = 1, r
                spec = kid(shape, dm)
                if (nodes(spec)%kind /= N_RANGE .or. nodes(spec)%a /= 0 .or. nodes(spec)%b /= 0 .or. &
                    nodes(spec)%ival /= 0) &
                    call error_at(e, 'POINTER array "'//name//'" must have a deferred shape, such as (:)')
            end do
        end if
        if (iand(attrs, DECL_ALLOCATABLE + DECL_PARAMETER + DECL_TARGET) /= 0) &
            call error_at(e, 'a POINTER cannot also be ALLOCATABLE, a PARAMETER or a TARGET')
        if (nodes(e)%a /= 0 .and. nodes(e)%ival /= 1) &
            call error_at(e, 'a pointer is initialized with "=> null()"')
        arr = new_array(name, max(r, 1))
        call set_array_type(arr, ty)
        if (ty == TY_STR) prog%arrays(arr)%clen = clen
        prog%arrays(arr)%is_pointer = .true.
        if (.not. static_decl) pc = emit(OP_PNULLIFY, 0, arr, 0, 0, 0, at_line, at_col)
        id = add_symbol(name, ty, 0, .false.)
        syms(id)%rank = max(r, 1)
        syms(id)%arr = arr
        syms(id)%is_pointer = .true.
        syms(id)%ptr_scalar = r == 0
    end subroutine declare_pointer

    module subroutine check_pure_pointer(t)
        integer, value :: t
        integer :: id
        id = pointer_of(t)
        if (id > 0) call check_not_intent_in(id, association=.true.)
    end subroutine check_pure_pointer

    !> t => v: v is null(), a pointer, or a variable (or element, contiguous
    !> section or component) with the TARGET attribute.
    module recursive subroutine gen_ptr_assign(t, v)
        integer, value :: t, v
        integer :: id, vid, pc, idx, r, hd, hdt
        type(subs_t) :: ss
        call locate(t)
        if (nodes(t)%kind == N_CALL) then
            ! p(lo:) => t or p(lo:hi, ...) => t (F2003): bounds for the pointer.
            id = lookup(nodes(t)%name)
            if (id > 0) then
                if (syms(id)%is_pointer .and. syms(id)%rank > 0 .and. .not. syms(id)%ptr_scalar .and. &
                    syms(id)%ppc_iface == 0) then
                    call ptr_with_bounds(id)
                    return
                end if
            end if
        end if
        if (nodes(t)%kind == N_NAME .or. nodes(t)%kind == N_CALL) then
            id = lookup(nodes(t)%name)
            if (id > 0) then
                if (syms(id)%ppc_iface > 0) then
                    ! A procedure pointer component (its leaf).
                    call emit_assignment(t, proc_value(v, ppc_proc(syms(id)%ppc_iface), &
                                                       '"'//nodes(t)%name//'"'))
                    return
                end if
            end if
        end if
        if (nodes(t)%kind == N_NAME) then
            id = lookup(nodes(t)%name)
            if (id > 0) then
                if (syms(id)%pslot > 0) then
                    ! A procedure pointer: the number of the procedure.
                    if (.not. syms(id)%is_pointer) call error('"'//nodes(t)%name//'" is not a procedure pointer')
                    if (syms(lookup(nodes(t)%name//'$pv'))%intent_in) &
                        call error('cannot change the association of INTENT(IN) pointer "'//nodes(t)%name//'"')
                    if (syms(id)%is_protected) &
                        call error('"'//syms(id)%name//'" is PROTECTED, so only its module can change it')
                    vid = proc_value(v, syms(id)%proc, '"'//nodes(t)%name//'"')
                    hd = new_node(N_NAME, nodes(t)%line, nodes(t)%col)
                    nodes(hd)%name = nodes(t)%name//'$pv'
                    call emit_assignment(hd, vid)
                    return
                end if
            end if
        end if
        if (nodes(v)%kind == N_CALL) then
            ! (z%re or z%im, a part of a COMPLEX, made AIMAG(z) or REAL(z).)
            if ((nodes(v)%name == 'aimag' .or. nodes(v)%name == 'real') .and. lookup(nodes(v)%name) == 0) &
                call error_at(v, 'a pointer to the real or imaginary part of a COMPLEX (z%re, z%im) is not '// &
                              'supported yet')
            ! (An ALLOCATABLE CLASS result is not a pointer.)
            vid = lookup(nodes(v)%name)
            if (vid > 0) then
                if (syms(vid)%proc > 0) then
                    if (procs(syms(vid)%proc)%ralloc_cls) &
                        call error_at(v, 'the target of => must be a variable, a pointer or null(); "'// &
                                      nodes(v)%name//'" does not return a pointer')
                end if
            end if
        end if
        if (is_any_node(t)) then
            call any_ptr_assign()
            return
        end if
        if (ptr_struct_op(t, v, 1)) return
        hd = dt_handle(t, hdt)
        if (hd /= 0) then
            call gen_dt_ptr_assign(hd, hdt, v)
            return
        end if
        id = pointer_of(t)
        if (id == 0) call error('the left side of => must be a pointer')
        if (syms(id)%intent_in) call error('cannot change the association of INTENT(IN) pointer "'// &
                                           syms(id)%name//'"')
        if (syms(id)%is_protected) call error('"'//syms(id)%name//'" is PROTECTED, so only its module can change it')
        call locate(v)
        if (nodes(v)%kind == N_CALL .and. nodes(v)%name == 'null') then
            if (nkids(v) /= 0) call error('null() with an argument is not supported yet')
            pc = emit(OP_PNULLIFY, 0, syms(id)%arr, 0, 0, 0, at_line, at_col)
            return
        end if
        if (nodes(v)%kind /= N_NAME .and. nodes(v)%kind /= N_CALL) &
            call error('the target of => must be a variable, a pointer or null()')
        vid = lookup(nodes(v)%name)
        if (vid == 0) call error('"'//nodes(v)%name//'" is not declared')
        if (syms(vid)%proc > 0) then
            ! p => f(...) for a function with a POINTER result: p takes over
            ! the result's storage (for a scalar one, the pointer to its
            ! target, as p => x would make it).
            if (.not. procs(syms(vid)%proc)%rpointer) call error('pointers to functions (results) are not supported yet')
            if (procs(syms(vid)%proc)%rty /= syms(id)%ty) &
                call error('pointer "'//syms(id)%name//'" is '//type_name(syms(id)%ty)//', but the result of "'// &
                           nodes(v)%name//'" is '//type_name(procs(syms(vid)%proc)%rty))
            if (procs(syms(vid)%proc)%rptr_scalar) then
                if (.not. syms(id)%ptr_scalar) &
                    call error('pointer "'//syms(id)%name//'" and the result of "'//nodes(v)%name//'" differ in rank')
                block
                    type(val_t) :: av
                    ptr_result_array = .true.
                    av = gen_expr(v)
                    ptr_result_array = .false.
                    call locate(v)
                    pc = emit(OP_AMOVE, syms(id)%arr, av%slot, 0, 0, 0, at_line, at_col)
                end block
                return
            end if
            if (syms(id)%ptr_scalar .or. procs(syms(vid)%proc)%rrank /= syms(id)%rank) &
                call error('pointer "'//syms(id)%name//'" and the result of "'//nodes(v)%name//'" differ in rank')
            block
                type(val_t) :: av
                av = gen_array(v, TY_NONE)
                call locate(v)
                pc = emit(OP_AMOVE, syms(id)%arr, av%slot, 0, 0, 0, at_line, at_col)
            end block
            return
        end if
        if (syms(vid)%is_param) call error('a PARAMETER cannot be a pointer target')
        if (syms(vid)%ty == TY_DT) call error('pointers to derived types are not supported yet')
        if (syms(vid)%ty /= syms(id)%ty) call error('pointer "'//syms(id)%name//'" is '//type_name(syms(id)%ty)// &
                                                    ', but its target is '//type_name(syms(vid)%ty))
        ! (A component of an object in a heap of derived-type objects, $heap#dt:
        ! of a TARGET or a pointer's target, as only those are held there.)
        if (.not. (syms(vid)%is_pointer .or. syms(vid)%is_target .or. syms(vid)%intent_in .or. &
                   is_dummy_symbol(vid) .or. leaf_ptr_assign .or. index(syms(vid)%name, '$heap#') == 1 .or. &
                   target_owner(syms(vid)%name))) &
            call error('"'//syms(vid)%name//'" needs the TARGET attribute to be the target of a pointer')
        if (syms(vid)%is_pointer .and. (nodes(v)%kind == N_NAME .or. nodes(v)%ival == -1)) then
            if (syms(vid)%ptr_scalar .neqv. syms(id)%ptr_scalar .or. syms(vid)%rank /= syms(id)%rank) &
                call error('pointer "'//syms(id)%name//'" and pointer "'//syms(vid)%name//'" differ in rank')
            pc = emit(OP_PASSOC, syms(id)%arr, syms(vid)%arr, 0, 0, 0, at_line, at_col)
            return
        end if
        if (nodes(v)%kind == N_NAME) then
            if (syms(vid)%rank == 0) then
                if (.not. syms(id)%ptr_scalar) call error('array pointer "'//syms(id)%name// &
                                                          '" needs an array target')
                pc = emit(OP_PASSOC_SLOT, syms(id)%arr, syms(vid)%slot, bank_of(syms(vid)%ty), 0, 0, at_line, at_col)
            else
                if (syms(id)%ptr_scalar .or. syms(vid)%rank /= syms(id)%rank) &
                    call error('pointer "'//syms(id)%name//'" and its target differ in rank')
                pc = emit(OP_PASSOC, syms(id)%arr, syms(vid)%arr, 0, 0, 0, at_line, at_col)
            end if
            return
        end if
        if (syms(vid)%rank == 0) call error('substrings as pointer targets are not supported yet')
        r = rank_of(v)
        if (r == 0) then
            if (.not. syms(id)%ptr_scalar) call error('array pointer "'//syms(id)%name//'" needs an array target')
            idx = gen_index(v, vid)
            pc = emit(OP_PASSOC_ELEM, syms(id)%arr, syms(vid)%arr, idx, 0, 0, at_line, at_col)
        else
            if (syms(id)%ptr_scalar .or. r /= syms(id)%rank) &
                call error('pointer "'//syms(id)%name//'" and its target differ in rank')
            if (syms(id)%contiguous) call check_contiguous_target()
            ss = eval_subscripts(v, vid)
            call locate(v)
            call emit_section(syms(vid)%arr, ss)
            pc = emit(OP_PASSOC_SEC, syms(id)%arr, 0, 0, 0, 0, at_line, at_col)
        end if
    contains
        !> Pointer id with bounds t: lower bounds alone (the target's shape),
        !> or lower and upper bounds for each dimension, remapping the
        !> elements of a contiguous target of any rank.
        recursive subroutine ptr_with_bounds(id)
            integer, value :: id
            integer :: q, sub, pn, nr, nlo, tid
            type(val_t) :: lo, hi, sz, one, dq
            type(subs_t) :: ts
            logical :: remap
            if (syms(id)%ty == TY_DT) call error('bounds for a pointer to derived type are not supported yet')
            if (nkids(t) /= syms(id)%rank) call error('pointer "'//syms(id)%name//'" has rank '// &
                                                    int_str(int(syms(id)%rank, kind=i8))//', but '// &
                                                    int_str(int(nkids(t), kind=i8))//' bounds are given')
            nr = 0
            nlo = 0
            do q = 1, nkids(t)
                sub = kid(t, q)
                if (nodes(sub)%kind /= N_RANGE .or. nodes(sub)%a == 0 .or. nodes(sub)%c /= 0) &
                    call error_at(sub, 'the bounds of a pointer are lo: or lo:hi')
                if (nodes(sub)%b /= 0) then
                    nr = nr + 1
                else
                    nlo = nlo + 1
                end if
            end do
            if (nr > 0 .and. nlo > 0) call error('the bounds of a pointer are all lo: or all lo:hi')
            remap = nr > 0
            pn = new_node(N_NAME, nodes(t)%line, nodes(t)%col)
            nodes(pn)%name = nodes(t)%name
            if (.not. remap) then
                ! The usual association, then the lower bounds.
                call gen_ptr_assign(pn, v)
            else
                ! Its storage: the target's elements (rank 1, or contiguous).
                call locate(v)
                if (nodes(v)%kind /= N_NAME .and. nodes(v)%kind /= N_CALL) &
                    call error('the target of => must be a variable or a pointer')
                tid = lookup(nodes(v)%name)
                if (tid == 0) call error('"'//nodes(v)%name//'" is not declared')
                if (syms(tid)%ty /= syms(id)%ty) call error('pointer "'//syms(id)%name//'" is '// &
                                                            type_name(syms(id)%ty)//', but its target is '// &
                                                            type_name(syms(tid)%ty))
                if (syms(tid)%rank == 0 .or. rank_of(v) == 0) call error('the target of a pointer with bounds '// &
                                                                         'must be an array')
                if (.not. (syms(tid)%is_pointer .or. syms(tid)%is_target .or. is_dummy_symbol(tid))) &
                    call error('"'//syms(tid)%name//'" needs the TARGET attribute to be the target of a pointer')
                ! (A whole array of any rank, whose elements in array element
                ! order are the pointer's; a section only of rank 1.)
                if (rank_of(v) > 1 .and. nodes(v)%kind /= N_NAME) &
                    call error('the target of a pointer with lower and upper bounds must have rank 1, or be a '// &
                               'whole array (sfort does not remap other sections yet)')
                if (rank_of(v) > 1 .and. syms(tid)%is_pointer .and. .not. syms(tid)%contiguous) &
                    call error('the target of a pointer with lower and upper bounds must have rank 1 or be '// &
                               'simply contiguous; pointer "'//syms(tid)%name//'" is not CONTIGUOUS')
                if (nodes(v)%kind == N_NAME) then
                    pc = emit(OP_PASSOC, syms(id)%arr, syms(tid)%arr, 0, 0, 0, at_line, at_col)
                else
                    ts = eval_subscripts(v, tid)
                    call locate(v)
                    call emit_section(syms(tid)%arr, ts)
                    pc = emit(OP_PASSOC_SEC, syms(id)%arr, 0, 0, 0, 0, at_line, at_col)
                end if
            end if
            one = constant_int(1_i8, TY_I8)
            do q = 1, nkids(t)
                sub = kid(t, q)
                lo = convert(gen_expr(nodes(sub)%a), TY_I8)
                if (remap) then
                    hi = convert(gen_expr(nodes(sub)%b), TY_I8)
                else
                    ! hi = lo + size(p, q) - 1
                    sz = temp(TY_I8)
                    dq = constant_int(int(q, kind=i8), TY_I4)
                    pc = emit(OP_SIZE, sz%slot, syms(id)%arr, dq%slot, 0, 0, at_line, at_col)
                    hi = temp(TY_I8)
                    pc = emit(OP_IADD, hi%slot, lo%slot, sz%slot, 0, 8, at_line, at_col)
                    pc = emit(OP_ISUB, hi%slot, hi%slot, one%slot, 0, 8, at_line, at_col)
                end if
                call locate(t)
                pc = emit(OP_ADIM, 0, q, lo%slot, hi%slot, 0, at_line, at_col)
            end do
            pc = emit(OP_REBOUND, syms(id)%arr, 0, 0, 0, 2, at_line, at_col)
        end subroutine ptr_with_bounds

        !> A CONTIGUOUS pointer cannot point to a section whose stride is a
        !> constant other than 1 (as gfortran checks at compile time).
        subroutine check_contiguous_target()
            integer :: q, sub
            do q = 1, nkids(v)
                sub = kid(v, q)
                if (nodes(sub)%kind /= N_RANGE) cycle
                if (nodes(sub)%c == 0) cycle
                if (.not. is_const_scalar(nodes(sub)%c)) cycle
                if (const_int(nodes(sub)%c) == 1) cycle
                call error_at(sub, 'CONTIGUOUS pointer "'//syms(id)%name//'" cannot point to a section '// &
                              'with strides, which is not contiguous')
            end do
        end subroutine check_contiguous_target

        !> A CLASS(*) pointer t (a variable or component) => v: v's value, the
        !> dynamic type and the object, when v is a CLASS(*) entity that lives
        !> in a heap (ALLOCATABLE, a pointer, or a component of one), so that
        !> both designate the same object; null() gives 0.
        subroutine any_ptr_assign()
            integer :: tid, bid, z, hid
            character(:), allocatable :: nm
            tid = lookup(nodes(t)%name)
            nm = syms(tid)%name
            if (any_attr(t) /= 2) call error('the left side of => must be a pointer')
            if (syms(tid)%intent_in) call error('cannot change the association of INTENT(IN) pointer "'// &
                                                handle_owner(nm)//'"')
            call locate(v)
            if (nodes(v)%kind == N_CALL .and. nodes(v)%name == 'null' .and. nkids(v) == 0) then
                z = new_node(N_INT, nodes(v)%line, nodes(v)%col)
                nodes(z)%name = '0'
            else
                if (.not. is_any_node(v)) then
                    call ptr_to_object()
                    return
                end if
                bid = lookup(nodes(v)%name)
                if (nodes(v)%kind == N_CALL .and. syms(bid)%proc > 0) then
                    if (any_attr(v) /= 2) call error('the target of => must be a variable, a pointer or null(); "'// &
                                                     nodes(v)%name//'" does not return a pointer')
                end if
                ! (A TARGET CLASS(*) dummy: its value, a view of the actual
                ! when that is a variable of intrinsic type (any_view), or the
                ! actual's own object when it is CLASS(*).)
                if (any_attr(v) == 0 .and. .not. syms(bid)%is_target) &
                    call error('"'//syms(bid)%name//'" needs the TARGET attribute to be the target of a pointer')
                z = v
                if (nodes(v)%kind == N_CALL .and. syms(bid)%proc > 0) then
                    ! (The call first: its arguments are copied as usual.)
                    hid = hidden_handle()
                    z = name_node_of(hid)
                    call emit_assignment(z, v)
                end if
            end if
            raw_any = .true.
            call emit_assignment(t, z)
            raw_any = .false.
        end subroutine any_ptr_assign

        !> A CLASS(*) pointer t => v, v an object of derived type in a heap
        !> (a pointer, an ALLOCATABLE scalar, a TARGET variable held there, or
        !> such a component): t's value is v's dynamic type and v's own object,
        !> not a copy, so that both designate the same object.
        subroutine ptr_to_object()
            integer :: hv, vdt, hid, row, q, vid, pc, jf
            logical :: poly
            type(val_t) :: tv, c, zero
            hv = dt_handle(v, vdt, poly)
            if (hv == 0) then
                if (.not. is_struct(v, vdt)) call error('pointers of CLASS(*) to targets of intrinsic type are not '// &
                                                       'supported yet')
                if (nodes(v)%kind == N_NAME) then
                    vid = lookup(nodes(v)%name)
                    if (vid > 0) then
                        if (.not. (syms(vid)%is_target .or. is_dummy_symbol(vid))) &
                            call error('"'//syms(vid)%name//'" needs the TARGET attribute to be the target of a pointer')
                    end if
                end if
                call error('pointing to a '//dt_name(vdt)//' variable is not supported yet, except to a TARGET '// &
                           'scalar of a module or the main program')
            end if
            if (nodes(v)%kind == N_NAME .or. nodes(v)%kind == N_CALL) then
                vid = lookup(nodes(v)%name)
                if (vid > 0) then
                    if (syms(vid)%proc > 0 .and. nodes(v)%kind == N_CALL) then
                        continue
                    else if (nodes(v)%kind == N_NAME .and. .not. (syms(vid)%is_pointer .or. syms(vid)%is_target &
                             .or. is_dummy_symbol(vid))) then
                        call error('"'//syms(vid)%name//'" needs the TARGET attribute to be the target of a pointer')
                    end if
                end if
            end if
            row = hidden_handle()
            call emit_assignment(name_node_of(row), hv)
            call locate(v)
            hid = hidden_handle()
            ! (A disassociated pointer: 0, a disassociated CLASS(*) pointer.)
            zero = constant_int(0_i8, TY_I8)
            pc = emit(OP_MOVI, syms(hid)%slot, zero%slot, 0, 0, 0, at_line, at_col)
            c = temp(TY_L)
            pc = emit(OP_INE, c%slot, syms(row)%slot, zero%slot, 0, 8, at_line, at_col)
            jf = emit(OP_JMPF, 0, c%slot, 0, 0, 0, at_line, at_col)
            if (poly) then
                q = new_node(N_CALL, at_line, at_col)
                nodes(q)%name = tid_name(vdt)
                call add_kid(q, name_node_of(row))
                tv = gen_expr(q)
            else
                tv = constant_int(int(vdt, kind=i8), TY_I8)
            end if
            call any_combine(hid, tv, row)
            call patch_target(jf, prog%nc + 1)
            raw_any = .true.
            call emit_assignment(t, name_node_of(hid))
            raw_any = .false.
        end subroutine ptr_to_object
        !> Whether leaf name x%c... is a component of a TARGET (or POINTER)
        !> structure x, and so a target itself.
        logical function target_owner(name) result(yes)
            character(*), intent(in) :: name
            integer :: q, oid
            yes = .false.
            q = index(name, '%')
            if (q <= 1) return
            oid = lookup(name(:q - 1))
            if (oid == 0) return
            yes = syms(oid)%is_target .or. syms(oid)%is_pointer
        end function target_owner
    end subroutine gen_ptr_assign

    module logical function is_dummy_symbol(id)
        integer, value :: id
        integer :: i
        is_dummy_symbol = .false.
        if (cur_proc == 0) return
        do i = 1, procs(cur_proc)%nd
            if (procs(cur_proc)%dname(i)%s == syms(id)%name) is_dummy_symbol = .true.
        end do
    end function is_dummy_symbol

    module recursive subroutine gen_nullify(s)
        integer, value :: s
        integer :: i, id, pc, h, hdt, z
        do i = 1, nkids(s)
            call locate(kid(s, i))
            if (ptr_struct_op(kid(s, i), 0, 2)) cycle
            h = dt_handle(kid(s, i), hdt)
            if (nodes(kid(s, i))%kind == N_NAME .or. nodes(kid(s, i))%kind == N_CALL) then
                id = lookup(nodes(kid(s, i))%name)
                if (id > 0) then
                    if (syms(id)%pslot > 0 .or. syms(id)%ppc_iface > 0 .or. is_any_node(kid(s, i))) then
                        ! (A procedure pointer, or a CLASS(*) one: => null().)
                        z = new_node(N_CALL, nodes(kid(s, i))%line, nodes(kid(s, i))%col)
                        nodes(z)%name = 'null'
                        call gen_ptr_assign(kid(s, i), z)
                        cycle
                    end if
                end if
            end if
            if (h /= 0) then
                z = new_node(N_INT, nodes(kid(s, i))%line, nodes(kid(s, i))%col)
                nodes(z)%name = '0'
                call emit_assignment(h, z)
                cycle
            end if
            id = pointer_of(kid(s, i))
            if (id == 0) call error('NULLIFY takes pointers')
            if (syms(id)%intent_in) call error('cannot nullify INTENT(IN) pointer "'//syms(id)%name//'"')
            pc = emit(OP_PNULLIFY, 0, syms(id)%arr, 0, 0, 0, at_line, at_col)
        end do
    end subroutine gen_nullify

    !> ASSOCIATED(pointer [, target]).
    module recursive function gen_associated(n) result(v)
        integer, value :: n
        type(val_t) :: v
        integer :: p, t, id, tid, pc, idx, h, hdt, ht, tdt, parr, pty, fid, sec
        type(subs_t) :: ss
        type(val_t) :: x, y, z, c
        if (nkids(n) < 1 .or. nkids(n) > 2) call error_at(n, 'ASSOCIATED requires 1 or 2 arguments')
        p = kid(n, 1)
        if (nodes(p)%kind == N_KWARG) p = nodes(p)%a
        if (nodes(p)%kind == N_NAME) then
            id = lookup(nodes(p)%name)
            if (id > 0) then
                if (syms(id)%ptr_leaves) then
                    ! An array of pointers to a derived type: by its first leaf.
                    block
                        type(sref_t) :: sr
                        logical :: found
                        integer :: q, a1
                        q = new_node(N_CALL, nodes(n)%line, nodes(n)%col)
                        nodes(q)%name = 'associated'
                        a1 = new_node(N_NAME, nodes(p)%line, nodes(p)%col)
                        nodes(a1)%name = syms(id)%name//'%'//dtypes(syms(id)%dt)%leaves(1)%path
                        call add_kid(q, a1)
                        if (nkids(n) == 2) then
                            t = kid(n, 2)
                            if (nodes(t)%kind == N_KWARG) t = nodes(t)%a
                            call resolve(t, sr, found)
                            if (.not. found .or. sr%dt /= syms(id)%dt) &
                                call error_at(t, 'the target in ASSOCIATED must be a '//dt_name(syms(id)%dt))
                            call add_kid(q, leaf_node(sr, 1))
                        end if
                        leaf_ptr_assign = .true.
                        v = gen_associated(q)
                        leaf_ptr_assign = .false.
                    end block
                    return
                end if
            end if
        end if
        if (nodes(p)%kind == N_COMPONENT) then
            call canon_tree(p)
            p = canon_leaf(p)
        end if
        if (nodes(p)%kind == N_NAME .or. nodes(p)%kind == N_CALL) then
            id = lookup(nodes(p)%name)
            if (id > 0) then
                if (syms(id)%pslot > 0 .or. syms(id)%ppc_iface > 0) then
                    ! A procedure pointer: its number is not 0, or that of the target.
                    if (syms(id)%pslot > 0) then
                        h = new_node(N_NAME, nodes(p)%line, nodes(p)%col)
                        nodes(h)%name = nodes(p)%name//'$pv'
                    else
                        h = p
                    end if
                    x = gen_expr(h)
                    call locate(n)
                    if (syms(id)%pslot == 0) then
                        ! (A component's default may be a forward value.)
                        y = temp(TY_I8)
                        pc = emit(OP_CALL_INTRINSIC, y%slot, x%slot, 0, S_PROC_VALUE, 0, at_line, at_col)
                        x = y
                    end if
                    if (nkids(n) == 2) then
                        t = kid(n, 2)
                        if (nodes(t)%kind == N_KWARG) t = nodes(t)%a
                        if (syms(id)%pslot > 0) then
                            y = gen_expr(proc_value(t, syms(id)%proc, 'the target in ASSOCIATED'))
                        else
                            y = gen_expr(proc_value(t, ppc_proc(syms(id)%ppc_iface), 'the target in ASSOCIATED'))
                        end if
                        call locate(n)
                        c = temp(TY_L)
                        z = constant_int(0_i8, TY_I8)
                        v = temp(TY_L)
                        pc = emit(OP_IEQ, v%slot, x%slot, y%slot, 0, 0, at_line, at_col)
                        pc = emit(OP_INE, c%slot, x%slot, z%slot, 0, 0, at_line, at_col)
                        idx = emit(OP_JMPT, 0, c%slot, 0, 0, 0, at_line, at_col)
                        y = logical_const(.false.)
                        pc = emit(OP_MOVL, v%slot, y%slot, 0, 0, 0, at_line, at_col)
                        call patch_target(idx, prog%nc + 1)
                    else
                        z = constant_int(0_i8, TY_I8)
                        v = temp(TY_L)
                        pc = emit(OP_INE, v%slot, x%slot, z%slot, 0, 0, at_line, at_col)
                    end if
                    return
                end if
            end if
        end if
        h = dt_handle(p, hdt)
        if (is_any_node(p)) h = p
        if (h /= 0) then
            ! A handle other than 0, or equal to the other pointer's.
            x = gen_expr(h)
            call locate(n)
            if (nkids(n) == 1) then
                y = constant_int(0_i8, x%ty)
                v = temp(TY_L)
                pc = emit(OP_INE, v%slot, x%slot, y%slot, 0, 0, at_line, at_col)
                return
            end if
            t = kid(n, 2)
            if (nodes(t)%kind == N_KWARG) t = nodes(t)%a
            ht = dt_handle(t, tdt)
            ! (A CLASS(*) target: its value, type and object, as the pointer's.)
            if (is_any_node(t)) ht = t
            if (ht == 0 .and. is_struct(t, tdt)) then
                ! A structure: its view, which is the pointer's when the
                ! pointer points to it (views of a target are reused).
                ht = name_node_of(hidden_handle())
                call gen_dt_ptr_assign(ht, hdt, t)
            end if
            if (ht == 0) call error_at(t, 'the TARGET argument of ASSOCIATED must be a pointer to '//dt_name(hdt))
            y = gen_expr(ht)
            z = constant_int(0_i8, x%ty)
            call locate(n)
            v = temp(TY_L)
            c = temp(TY_L)
            ! Equal handles, and not null.
            pc = emit(OP_IEQ, v%slot, x%slot, y%slot, 0, 0, at_line, at_col)
            pc = emit(OP_INE, c%slot, x%slot, z%slot, 0, 0, at_line, at_col)
            pc = emit(OP_JMPT, 0, c%slot, 0, 0, 0, at_line, at_col)
            idx = emit(OP_MOVL, v%slot, c%slot, 0, 0, 0, at_line, at_col)
            call patch_target(pc, prog%nc + 1)
            return
        end if
        id = pointer_of(p)
        if (id > 0) then
            parr = syms(id)%arr
            pty = syms(id)%ty
        else
            ! A reference to a function with a POINTER array result: the
            ! temporary that takes it over has its association.
            fid = 0
            if (nodes(p)%kind == N_CALL) fid = lookup(nodes(p)%name)
            if (fid > 0) then
                if (syms(fid)%proc <= 0) fid = 0
            end if
            if (fid > 0) then
                if (.not. procs(syms(fid)%proc)%rpointer) fid = 0
            end if
            if (fid == 0) call error_at(p, 'the first argument of ASSOCIATED must be a pointer')
            if (procs(syms(fid)%proc)%rptr_scalar) then
                ! (A scalar POINTER result: the pointer, not its target's value.)
                ptr_result_array = .true.
                x = gen_expr(p)
                ptr_result_array = .false.
            else
                x = gen_array(p, TY_NONE)
            end if
            parr = x%slot
            pty = x%ty
        end if
        v = temp(TY_L)
        call locate(n)
        if (nkids(n) == 1) then
            pc = emit(OP_ALLOCATED, v%slot, parr, 0, 0, 0, at_line, at_col)
            return
        end if
        t = kid(n, 2)
        if (nodes(t)%kind == N_KWARG) t = nodes(t)%a
        tid = 0
        if (nodes(t)%kind == N_NAME .or. nodes(t)%kind == N_CALL) tid = lookup(nodes(t)%name)
        if (tid == 0) call error_at(t, 'the TARGET argument of ASSOCIATED must be a variable or a pointer')
        if (syms(tid)%ty /= pty) call error_at(t, 'the arguments of ASSOCIATED must have the same type')
        call locate(n)
        if (nodes(t)%kind == N_CALL .and. nodes(t)%ival /= -1 .and. rank_of(t) > 0) then
            ! A section: compared as a pointer to it would be.
            sec = new_temp_array(rank_of(t), syms(tid)%ty)
            ss = eval_subscripts(t, tid)
            call locate(n)
            call emit_section(syms(tid)%arr, ss)
            pc = emit(OP_PASSOC_SEC, sec, 0, 0, 0, 0, at_line, at_col)
            pc = emit(OP_PASSOC_TEST, v%slot, parr, sec, 0, 1, at_line, at_col)
        else if ((syms(tid)%is_pointer .and. (nodes(t)%kind == N_NAME .or. nodes(t)%ival == -1)) .or. &
                 (nodes(t)%kind == N_NAME .and. syms(tid)%rank > 0)) then
            pc = emit(OP_PASSOC_TEST, v%slot, parr, syms(tid)%arr, 0, 1, at_line, at_col)
        else if (nodes(t)%kind == N_NAME) then
            pc = emit(OP_PASSOC_TEST, v%slot, parr, syms(tid)%slot, bank_of(syms(tid)%ty), 2, at_line, at_col)
        else
            idx = gen_index(t, tid)
            call locate(n)
            pc = emit(OP_PASSOC_TEST, v%slot, parr, syms(tid)%arr, idx, 3, at_line, at_col)
        end if
    end function gen_associated

end submodule sf_compiler_statements
