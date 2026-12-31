! SPDX-License-Identifier: MIT
!> Part of the compiler (see sf_compiler.f90): symbols.
submodule (sf_compiler) sf_compiler_symbols
    implicit none

contains

    ! ------------------------------------------------------------ diagnostics
    module subroutine locate(n)
        integer, value :: n
        at_line = nodes(n)%line
        at_col = nodes(n)%col
    end subroutine locate

    module subroutine error(msg)
        character(*), intent(in) :: msg
        call die(at_line, at_col, msg, EXIT_SOURCE_ERROR)
    end subroutine error

    module subroutine error_at(n, msg)
        integer, value :: n
        character(*), intent(in) :: msg
        call die(nodes(n)%line, nodes(n)%col, msg, EXIT_SOURCE_ERROR)
    end subroutine error_at

    module function type_name(ty) result(s)
        integer, value :: ty
        character(:), allocatable :: s
        select case (ty)
        case (TY_I4); s = 'INTEGER(4)'
        case (TY_I8); s = 'INTEGER(8)'
        case (TY_I1); s = 'INTEGER(1)'
        case (TY_I2); s = 'INTEGER(2)'
        case (TY_R4); s = 'REAL(4)'
        case (TY_R8); s = 'REAL(8)'
        case (TY_R16); s = 'REAL(16)'
        case (TY_C4); s = 'COMPLEX(4)'
        case (TY_C8); s = 'COMPLEX(8)'
        case (TY_C16); s = 'COMPLEX(16)'
        case (TY_L); s = 'LOGICAL(4)'
        case (TY_L1); s = 'LOGICAL(1)'
        case (TY_L2); s = 'LOGICAL(2)'
        case (TY_L8); s = 'LOGICAL(8)'
        case (TY_STR); s = 'CHARACTER'
        case (TY_DT); s = 'derived type'
        case default
            s = 'untyped'
            if (is_enum(ty)) s = 'TYPE('//enums(ty - TY_ENUM0)%name//')'
        end select
    end function type_name

    module logical function is_enum(ty)
        integer, value :: ty
        is_enum = ty > TY_ENUM0
    end function is_enum

    !> The type of TYPE(name) when name is an enumeration type, or 0.
    module integer function enum_decl_type(name) result(ty)
        character(*), intent(in) :: name
        integer :: id
        ty = 0
        id = lookup(name)
        if (id == 0) return
        if (syms(id)%enum > 0) ty = TY_ENUM0 + syms(id)%enum
    end function enum_decl_type

    module function upper(s) result(r)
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
    module logical function is_int(ty)
        integer, value :: ty
        is_int = ty == TY_I4 .or. ty == TY_I8 .or. ty == TY_I1 .or. ty == TY_I2
    end function is_int

    module logical function is_logical(ty)
        integer, value :: ty
        is_logical = ty == TY_L .or. ty == TY_L1 .or. ty == TY_L2 .or. ty == TY_L8
    end function is_logical

    !> LOGICAL(k), for k = 1, 2, 4 or 8.
    module integer function logical_type(k)
        integer, value :: k
        select case (k)
        case (1); logical_type = TY_L1
        case (2); logical_type = TY_L2
        case (8); logical_type = TY_L8
        case default; logical_type = TY_L
        end select
    end function logical_type

    module logical function is_real(ty)
        integer, value :: ty
        is_real = ty == TY_R4 .or. ty == TY_R8 .or. ty == TY_R16
    end function is_real

    module logical function is_complex(ty)
        integer, value :: ty
        is_complex = ty == TY_C4 .or. ty == TY_C8 .or. ty == TY_C16
    end function is_complex

    module logical function is_numeric(ty)
        integer, value :: ty
        is_numeric = is_int(ty) .or. is_real(ty) .or. is_complex(ty)
    end function is_numeric

    module integer function complex_type(k)
        integer, value :: k
        complex_type = merge(TY_C8, TY_C4, k == 8)
        if (k == 16) complex_type = TY_C16
    end function complex_type

    module integer function kind_of(ty)
        integer, value :: ty
        select case (ty)
        case (TY_I8, TY_R8, TY_C8, TY_L8); kind_of = 8
        case (TY_R16, TY_C16); kind_of = 16
        case (TY_STR, TY_L1, TY_I1); kind_of = 1
        case (TY_L2, TY_I2); kind_of = 2
        case default; kind_of = 4
        end select
    end function kind_of

    module integer function bank_of(ty)
        integer, value :: ty
        if (is_int(ty) .or. ty > TY_ENUM0) then
            bank_of = BANK_INT
        else if (ty == TY_R16) then
            bank_of = BANK_COMPLEX
        else if (ty == TY_C16) then
            bank_of = BANK_CHAR
        else if (is_real(ty)) then
            bank_of = BANK_REAL
        else if (is_complex(ty)) then
            bank_of = BANK_COMPLEX
        else if (ty == TY_STR) then
            bank_of = BANK_CHAR
        else
            bank_of = BANK_LOGICAL
        end if
    end function bank_of

    module integer function int_type(k)
        integer, value :: k
        select case (k)
        case (1); int_type = TY_I1
        case (2); int_type = TY_I2
        case (8); int_type = TY_I8
        case default; int_type = TY_I4
        end select
    end function int_type

    module integer function real_type(k)
        integer, value :: k
        real_type = merge(TY_R8, TY_R4, k == 8)
        if (k == 16) real_type = TY_R16
    end function real_type

    !> Fortran's result type for mixed numeric operands: the "higher" of the two
    !> in the order INTEGER(1) < INTEGER(2) < INTEGER(4) < INTEGER(8) < REAL(4)
    !> < REAL(8).
    !> With a COMPLEX operand the result is COMPLEX, of the larger kind of the
    !> REAL or COMPLEX operands.
    module integer function common_type(t1, t2)
        integer, value :: t1, t2
        integer :: k
        if (is_complex(t1) .or. is_complex(t2)) then
            k = 4
            if (.not. is_int(t1)) k = max(k, kind_of(t1))
            if (.not. is_int(t2)) k = max(k, kind_of(t2))
            common_type = complex_type(k)
        else if (is_int(t1) .and. is_int(t2)) then
            common_type = int_type(max(kind_of(t1), kind_of(t2)))
        else if (is_int(t1)) then
            common_type = t2
        else if (is_int(t2)) then
            common_type = t1
        else
            common_type = max(t1, t2)
        end if
    end function common_type

    module function temp(ty) result(v)
        integer, value :: ty
        type(val_t) :: v
        v%ty = ty
        v%slot = new_slot(bank_of(ty), '', .false.)
    end function temp

    !> Value v converted to type ty (INTEGER, REAL, COMPLEX or LOGICAL of any
    !> kind), as assignment converts it: v itself when it already has that type,
    !> else a temporary.
    module recursive function convert(v, ty) result(r)
        type(val_t), intent(in) :: v
        integer, value :: ty
        type(val_t) :: r
        integer :: pc
        if (v%ty == ty) then
            r = v
            return
        end if
        if (is_logical(v%ty) .and. is_logical(ty)) then
            ! (LOGICAL of another kind: the same value, in the same bank.)
            r = val_t(v%slot, ty)
            return
        end if
        if (.not. is_numeric(v%ty) .or. .not. is_numeric(ty)) &
            call error('cannot convert '//type_name(v%ty)//' to '//type_name(ty))
        if (v%ty == TY_C16) then
            ! (Of a COMPLEX(16) value: another COMPLEX kind directly; else its
            ! real part, REAL(16), converted.)
            if (is_complex(ty)) then
                r = temp(ty)
                pc = emit(OP_CQUAD, r%slot, v%slot, 0, kind_of(ty), OP_ZCVT_Z, at_line, at_col)
            else
                r = temp(TY_R16)
                pc = emit(OP_ZREAL, r%slot, v%slot, 0, 0, 16, at_line, at_col)
                r = convert(r, ty)
            end if
            return
        end if
        if (is_complex(ty) .and. is_real(v%ty) .and. kind_of(v%ty) /= kind_of(ty)) then
            ! (The real part of the COMPLEX kind first: CMPLX takes REAL parts
            ! of its own kind.)
            r = convert(convert(v, real_type(kind_of(ty))), ty)
            return
        end if
        if (is_complex(ty)) then
            r = temp(ty)
            if (is_complex(v%ty)) then
                pc = emit(OP_ZCVT_Z, r%slot, v%slot, 0, 0, kind_of(ty), at_line, at_col)
            else if (is_int(v%ty)) then
                pc = emit(OP_ZCVT_I, r%slot, v%slot, 0, 0, kind_of(ty), at_line, at_col)
            else
                pc = emit(OP_ZCMPLX, r%slot, v%slot, 0, 0, kind_of(ty), at_line, at_col)
            end if
            return
        end if
        if (v%ty == TY_R16 .and. .not. is_real(ty)) then
            ! (Of a REAL(16) value: an INTEGER directly; a COMPLEX through
            ! REAL(8), sfort's largest COMPLEX kind.)
            if (is_int(ty)) then
                r = temp(ty)
                pc = emit(OP_QUAD, r%slot, v%slot, 0, kind_of(ty), OP_CVT_R_I, at_line, at_col)
            else
                r = convert(convert(v, TY_R8), ty)
            end if
            return
        end if
        if (v%ty == TY_R16) then
            r = temp(ty)
            pc = emit(OP_QUAD, r%slot, v%slot, 0, kind_of(ty), OP_CVT_R_R, at_line, at_col)
            return
        end if
        if (ty == TY_R16 .and. is_complex(v%ty)) then
            r = convert(convert(v, TY_R8), ty)
            return
        end if
        if (is_complex(v%ty)) then
            ! The real part, then as for a REAL value.
            r = temp(real_type(kind_of(v%ty)))
            pc = emit(OP_ZREAL, r%slot, v%slot, 0, 0, kind_of(v%ty), at_line, at_col)
            r = convert(r, ty)
            return
        end if
        if (is_int(v%ty) .and. is_int(ty)) then
            if (kind_of(ty) >= kind_of(v%ty)) then
                r = val_t(v%slot, ty)      ! same bank, value already exact
                return
            end if
            r = temp(ty)
            pc = emit(OP_CVT_I_I, r%slot, v%slot, 0, 0, kind_of(ty), at_line, at_col)
        else if (is_int(v%ty)) then
            r = temp(ty)
            pc = emit(OP_CVT_I_R, r%slot, v%slot, 0, 0, kind_of(ty), at_line, at_col)
        else if (is_real(ty)) then
            if (ty == TY_R8) then
                r = val_t(v%slot, TY_R8)      ! REAL(4) values are exact in REAL(8)
                return
            end if
            r = temp(ty)
            pc = emit(OP_CVT_R_R, r%slot, v%slot, 0, 0, kind_of(ty), at_line, at_col)
        else
            r = temp(ty)
            pc = emit(OP_CVT_R_I, r%slot, v%slot, 0, 0, kind_of(ty), at_line, at_col)
        end if
    end function convert

    ! ------------------------------------------------------------ symbols
    module integer function lookup(name) result(id)
        character(*), intent(in) :: name
        integer :: sc
        sc = cur_scope
        do while (sc > 0)
            id = find_symbol(sc, name, .false.)
            if (id > 0) then
                if (syms(id)%intrinsic_name) exit
                if (syms(id)%ambiguous) call error('"'//name//'" is ambiguous: modules it is used from '// &
                                                   'have different entities of that name')
                return
            end if
            sc = scopes(sc)%parent
        end do
        id = 0
    end function lookup

    !> The symbol of scope sc named name: the first declared if first, else
    !> the last; 0 if there is none. (Through an index: programs of a
    !> thousand procedures have hundreds of thousands of symbols.)
    module integer function find_symbol(sc, name, first) result(id)
        integer, value :: sc
        character(*), intent(in) :: name
        logical, intent(in) :: first
        integer :: e, s
        if (nsym_indexed > nsyms .or. .not. allocated(sym_head)) call rebuild_symbol_index()
        do while (nsym_indexed < nsyms)
            nsym_indexed = nsym_indexed + 1
            call index_symbol(nsym_indexed)
        end do
        id = 0
        e = sym_head(symbol_hash(sc, name, size(sym_head)))
        do while (e > 0)
            s = sym_ent(e)
            if (syms(s)%scope == sc) then
                if (syms(s)%name == name) then
                    if (id == 0) then
                        id = s
                    else if (first .eqv. (s < id)) then
                        id = s
                    end if
                end if
            end if
            e = sym_next(e)
        end do
    end function find_symbol

    !> Symbol id into the index under its present scope and name: after
    !> add_symbol (done by find_symbol), and after renaming a symbol.
    module subroutine index_symbol(id)
        integer, value :: id
        integer, allocatable :: t(:)
        if (.not. allocated(sym_head)) call rebuild_symbol_index()
        if (id > nsym_indexed) return
        if (2*nsym_ent > 3*size(sym_head)) then
            call rebuild_symbol_index()
            return
        end if
        if (nsym_ent == size(sym_ent)) then
            allocate (t(2*size(sym_ent)))
            t(1:nsym_ent) = sym_ent(1:nsym_ent)
            call move_alloc(t, sym_ent)
            allocate (t(2*size(sym_next)))
            t(1:nsym_ent) = sym_next(1:nsym_ent)
            call move_alloc(t, sym_next)
        end if
        call insert_symbol(id)
    end subroutine index_symbol

    !> Symbol id into its bucket of the index, which has room for it.
    subroutine insert_symbol(id)
        integer, value :: id
        integer :: h
        nsym_ent = nsym_ent + 1
        h = symbol_hash(syms(id)%scope, syms(id)%name, size(sym_head))
        sym_ent(nsym_ent) = id
        sym_next(nsym_ent) = sym_head(h)
        sym_head(h) = nsym_ent
    end subroutine insert_symbol

    !> The index of symbols made again, for symbols 1..nsyms, with room for
    !> twice as many.
    subroutine rebuild_symbol_index()
        integer :: n, id
        n = 1024
        do while (n < 2*nsyms)
            n = 2*n
        end do
        if (allocated(sym_head)) deallocate (sym_head, sym_ent, sym_next)
        allocate (sym_head(n), sym_ent(n), sym_next(n))
        sym_head = 0
        nsym_ent = 0
        nsym_indexed = nsyms
        do id = 1, nsyms
            call insert_symbol(id)
        end do
    end subroutine rebuild_symbol_index

    !> The bucket (1..n, n a power of 2) of scope sc and name s.
    pure integer function symbol_hash(sc, s, n) result(h)
        integer, intent(in) :: sc, n
        character(*), intent(in) :: s
        integer(i8) :: x
        integer :: i
        x = int(sc, kind=i8)
        do i = 1, len(s)
            x = iand(x*31_i8 + ichar(s(i:i)), int(z'3FFFFFFF', kind=i8))
        end do
        h = int(iand(x, int(n - 1, kind=i8))) + 1
    end function symbol_hash

    module integer function add_symbol(name, ty, slot, is_param) result(id)
        character(*), intent(in) :: name
        integer, value :: ty, slot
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
        syms(id)%is_global = in_module .and. cur_proc == 0
        block
            integer :: q
            do q = 1, npend_co
                if (pend_co_scope(q) /= cur_scope) cycle
                if (pend_co_name(q)%s /= name) cycle
                syms(id)%coshape = pend_co_shape(q)
                pend_co_scope(q) = -1
                exit
            end do
        end block
    end function add_symbol

    !> For an undeclared name when IMPLICIT NONE is only sfort's default.
    module function implicit_hint() result(s)
        character(:), allocatable :: s
        s = ''
        if (.not. scopes(cur_scope)%none_stated) &
            s = ' (sfort assumes IMPLICIT NONE; run with --implicit-typing to allow implicit typing)'
    end function implicit_hint

    !> Resolve a variable reference, applying implicit typing when allowed.
    module integer function variable(name) result(id)
        character(*), intent(in) :: name
        integer :: ty, saved
        id = lookup(name)
        if (id > 0) return
        if (scopes(cur_scope)%implicit_none) call error('undeclared variable "'//name//'"'//private_hint(name)//implicit_hint())
        if (const_mode) call error('"'//name//'" is not a named constant')
        ty = implicit_type(name)
        ! Implicitly typed variables belong to the program unit, not to an inner scope.
        saved = cur_scope
        cur_scope = unit_scope
        id = add_symbol(name, ty, new_slot(bank_of(ty), name, .false.), .false.)
        cur_scope = saved
        call implicit_finit(id)
    end function variable

    !> Implicitly typed variable id under -finit-...: it starts with the
    !> value (enough for the main program, and for a procedure with
    !> -fno-automatic or a SAVE naming nothing), and a local of a procedure
    !> is also set on each entry (implicit_entry_init).
    module subroutine implicit_finit(id)
        integer, value :: id
        if (in_module_scope(unit_scope)) return
        call finit_static(bank_of(syms(id)%ty), syms(id)%slot)
        if (cur_proc > 0) syms(id)%implicit_local = .true.
    end subroutine implicit_finit

    !> When name is a PRIVATE entity of some module, say so.
    module function private_hint(name) result(s)
        character(*), intent(in) :: name
        character(:), allocatable :: s
        integer :: i, id
        s = ''
        do i = 1, nmods
            id = find_in_scope(mods(i)%scope, name)
            if (id > 0) then
                if (syms(id)%is_private) then
                    s = ' ("'//name//'" is PRIVATE in module "'//mods(i)%name//'")'
                    return
                end if
            end if
        end do
    end function private_hint

    module integer function implicit_type(name, scope) result(ty)
        character(*), intent(in) :: name
        integer, intent(in), optional :: scope
        integer :: sc, letter
        ! (An IMPLICIT statement of the scope, or of its host.)
        sc = cur_scope
        if (present(scope)) sc = scope
        letter = iachar(name(1:1)) - iachar('a') + 1
        if (letter >= 1 .and. letter <= 26 .and. sc > 0) then
            if (scopes(sc)%imp(letter) /= 0) then
                ty = scopes(sc)%imp(letter)
                return
            end if
        end if
        if (index('ijklmn', name(1:1)) > 0) then
            ty = TY_I4
        else
            ty = TY_R4
        end if
    end function implicit_type

    !> An interface block, generic (with a name, operator or assignment) or
    !> not. Interface bodies describe external procedures.
    module subroutine declare_interface(s)
        integer, value :: s
        integer :: i, k, gid, id, j, saved, imported
        type(generic_t), allocatable :: tmp(:)
        type(name_t), allocatable :: ntmp(:)
        integer, allocatable :: ptmp(:)
        integer :: ieee_op
        logical :: type_gen
        if (nodes(s)%op == 1) then
            ! An abstract interface: a procedure without a body, called only
            ! through dispatch for a DEFERRED binding.
            saved = cur_scope
            do i = 1, nkids(s)
                call declare_function(kid(s, i), saved)
                procs(nprocs)%abstract_iface = .true.
                cur_scope = saved
                unit_scope = saved
            end do
            return
        end if
        call check_interface(s)
        if (nodes(s)%name == '') return
        call locate(s)
        ! The generic: a new one, or more specifics for one of this scope.
        gid = 0
        id = find_in_scope(cur_scope, nodes(s)%name)
        if (id > 0) gid = syms(id)%gen
        ! OPERATOR(==) or (/=) of IEEE_ARITHMETIC: this generic is added to it.
        ieee_op = 0
        if (id > 0 .and. gid == 0) then
            if (syms(id)%ieee > 0) ieee_op = id
        end if
        ! (A generic with the name of a derived type of this scope: its
        ! constructors, besides the structure constructor.)
        type_gen = .false.
        if (id > 0 .and. gid == 0 .and. ieee_op == 0) type_gen = syms(id)%is_type
        if (id > 0 .and. gid == 0 .and. ieee_op == 0 .and. .not. type_gen) &
            call error('"'//nodes(s)%name//'" is already declared, so it cannot be a generic name here')
        ! A generic imported by USE is extended by a new one of this scope,
        ! which starts with its specifics.
        imported = 0
        if (gid > 0) then
            if (generics(gid)%scope /= cur_scope) then
                imported = gid
                gid = 0
            end if
        end if
        if (gid == 0) then
            if (.not. allocated(generics)) allocate (generics(8))
            if (ngenerics == size(generics)) then
                allocate (tmp(2*ngenerics))
                tmp(1:ngenerics) = generics(1:ngenerics)
                call move_alloc(tmp, generics)
            end if
            ngenerics = ngenerics + 1
            gid = ngenerics
            generics(gid)%name = nodes(s)%name
            generics(gid)%scope = cur_scope
            generics(gid)%line = nodes(s)%line
            generics(gid)%col = nodes(s)%col
            allocate (generics(gid)%names(0), generics(gid)%pids(0))
            ! A generic of the same name from a module is extended.
            if (imported > 0) then
                call resolve_generic(imported)
                generics(gid)%pids = generics(imported)%pids
                syms(id)%gen = gid
            else if (ieee_op > 0) then
                syms(ieee_op)%gen = gid
            else if (type_gen) then
                syms(id)%gen = gid
            else
                j = lookup(nodes(s)%name)
                if (j > 0) then
                    if (syms(j)%gen > 0) then
                        call resolve_generic(syms(j)%gen)
                        generics(gid)%pids = generics(syms(j)%gen)%pids
                    end if
                end if
                id = add_symbol(nodes(s)%name, TY_NONE, 0, .false.)
                syms(id)%gen = gid
            end if
        end if
        generics(gid)%resolved = .false.
        do i = 1, nkids(s)
            k = kid(s, i)
            if (nodes(k)%kind == N_FUNCTION) then
                j = find_in_scope(ext_scope, nodes(k)%name)
                if (j == 0) cycle
                if (syms(j)%proc == 0) cycle
                ptmp = [generics(gid)%pids, syms(j)%proc]
                call move_alloc(ptmp, generics(gid)%pids)
            else
                ntmp = [generics(gid)%names, name_t(nodes(k)%name)]
                call move_alloc(ntmp, generics(gid)%names)
            end if
        end do
    end subroutine declare_interface

    !> A generic in the current scope with the specifics of generics g1 and g2.
    module integer function merged_generic(g1, g2, name) result(gid)
        integer, value :: g1, g2
        character(*), intent(in) :: name
        type(generic_t), allocatable :: tmp(:)
        integer :: i
        integer, allocatable :: ptmp(:)
        call resolve_generic(g1)
        call resolve_generic(g2)
        if (ngenerics == size(generics)) then
            allocate (tmp(2*ngenerics))
            tmp(1:ngenerics) = generics(1:ngenerics)
            call move_alloc(tmp, generics)
        end if
        ngenerics = ngenerics + 1
        gid = ngenerics
        generics(gid)%name = name
        generics(gid)%scope = cur_scope
        generics(gid)%resolved = .true.
        allocate (generics(gid)%names(0))
        generics(gid)%pids = generics(g1)%pids
        do i = 1, size(generics(g2)%pids)
            if (any(generics(gid)%pids == generics(g2)%pids(i))) cycle
            ptmp = [generics(gid)%pids, generics(g2)%pids(i)]
            call move_alloc(ptmp, generics(gid)%pids)
        end do
    end function merged_generic

    !> Look up the specific names of generic gid (once its scope's procedures
    !> are declared).
    module subroutine resolve_generic(gid)
        integer, value :: gid
        integer :: i, id, saved, pid
        integer, allocatable :: ptmp(:)
        if (generics(gid)%resolved) return
        saved = cur_scope
        cur_scope = generics(gid)%scope
        do i = 1, size(generics(gid)%names)
            id = lookup(generics(gid)%names(i)%s)
            pid = 0
            if (id > 0) pid = syms(id)%proc
            cur_scope = saved
            if (pid == 0) call die(generics(gid)%line, generics(gid)%col, '"'//generics(gid)%names(i)%s// &
                                   '" in generic interface "'//generics(gid)%name//'" is not a procedure', &
                                   EXIT_SOURCE_ERROR)
            cur_scope = generics(gid)%scope
            if (any(generics(gid)%pids == pid)) cycle
            ptmp = [generics(gid)%pids, pid]
            call move_alloc(ptmp, generics(gid)%pids)
        end do
        cur_scope = saved
        deallocate (generics(gid)%names)
        allocate (generics(gid)%names(0))
        generics(gid)%resolved = .true.
        ! Operators are functions of one or two arguments; assignment is a
        ! subroutine of two.
        do i = 1, size(generics(gid)%pids)
            pid = generics(gid)%pids(i)
            if (generics(gid)%name == 'assignment(=)') then
                if (.not. procs(pid)%is_sub .or. procs(pid)%ono /= 2) &
                    call die(generics(gid)%line, generics(gid)%col, '"'//procs(pid)%name//'" in ASSIGNMENT(=) '// &
                             'must be a subroutine of two arguments', EXIT_SOURCE_ERROR)
            else if (index(generics(gid)%name, 'operator(') == 1) then
                if (procs(pid)%is_sub .or. procs(pid)%ono < 1 .or. procs(pid)%ono > 2) &
                    call die(generics(gid)%line, generics(gid)%col, '"'//procs(pid)%name//'" in '// &
                             generics(gid)%name//' must be a function of one or two arguments', EXIT_SOURCE_ERROR)
            end if
        end do
    end subroutine resolve_generic

    !> The specific procedure of generic gid matching actual arguments args
    !> (by type, kind and rank, as the standard requires), or 0.
    module recursive integer function choose_specific(gid, args) result(pid)
        integer, value :: gid
        integer, intent(in) :: args(:)
        integer :: c
        call resolve_generic(gid)
        ! A nonelemental specific that matches is chosen over an elemental one
        ! (which matches arrays too).
        do c = 1, size(generics(gid)%pids)
            pid = generics(gid)%pids(c)
            if (procs(pid)%elemental) cycle
            if (specific_matches(pid, args)) return
        end do
        do c = 1, size(generics(gid)%pids)
            pid = generics(gid)%pids(c)
            if (.not. procs(pid)%elemental) cycle
            if (specific_matches(pid, args)) return
        end do
        pid = 0
    end function choose_specific

    !> Whether a call with actual arguments args (nodes, keyword arguments
    !> included) matches specific procedure pid of a generic: each actual
    !> corresponds to a dummy, of its type, kind and rank (any rank for a
    !> scalar dummy of an elemental procedure), and every nonoptional dummy
    !> has one.
    module recursive logical function specific_matches(pid, args) result(ok)
        integer, value :: pid
        integer, intent(in) :: args(:)
        integer :: no, i, j, a, pos, dt, ty, r, e, dr, id
        integer, allocatable :: actual(:)
        no = procs(pid)%ono
        ok = .false.
        allocate (actual(no))
        actual = 0
        pos = 0
        do i = 1, size(args)
            a = args(i)
            if (nodes(a)%kind == N_KWARG) then
                j = 0
                do e = 1, no
                    if (procs(pid)%oname(e)%s == nodes(a)%name) j = e
                end do
                if (j == 0) return
                if (actual(j) /= 0) return
                actual(j) = nodes(a)%a
                pos = no + 1
            else
                pos = pos + 1
                if (pos > no) return
                actual(pos) = a
            end if
        end do
        do j = 1, no
            e = procs(pid)%ofirst(j)
            if (actual(j) == 0) then
                ! (An OPTIONAL dummy of derived type too: its first leaf's flag.)
                if (.not. procs(pid)%dopt(e)) return
                cycle
            end if
            a = actual(j)
            r = rank_of(a)
            dr = procs(pid)%orank(j)
            ! (A POINTER scalar, dummy or actual, is held as an array of one
            ! element: its rank as declared is 0.)
            if (procs(pid)%dptr_scalar(e)) dr = 0
            if (nodes(a)%kind == N_NAME) then
                id = lookup(nodes(a)%name)
                if (id > 0) then
                    if (syms(id)%ptr_scalar) r = 0
                end if
            end if
            ! (An assumed-rank dummy takes an actual of any rank.)
            if (r /= dr .and. .not. (procs(pid)%elemental .and. dr == 0) .and. &
                .not. procs(pid)%dassumed_rank(e)) return
            ! (A CLASS(*) dummy takes any type.)
            if (procs(pid)%odt(j) == 0 .and. procs(pid)%dany(e)) cycle
            ! (A dummy passed as a handle: CLASS, or a pointer to derived type.
            ! A structure dummy's first leaf may be such a pointer component.)
            if (procs(pid)%odt(j) == 0 .and. procs(pid)%dptr_dt(e) > 0) then
                dt = class_array_dt(a)
                if (dt == 0) then
                    if (.not. is_struct(a, dt)) return
                end if
                if (procs(pid)%dcls(e)) then
                    if (.not. extends_type(dt, procs(pid)%dptr_dt(e))) return
                else if (dt /= procs(pid)%dptr_dt(e)) then
                    return
                end if
            else if (is_struct(a, dt)) then
                if (.not. pdt_compatible(procs(pid)%odt(j), dt)) return
            else
                if (procs(pid)%odt(j) /= 0) return
                ty = value_type(a)
                if (ty /= procs(pid)%dty(e)) return
            end if
        end do
        ok = .true.
    end function specific_matches

    !> A hidden name of procedure pid in the current scope (which may not see
    !> the procedure itself, if it is PRIVATE to its module).
    module function proc_alias(pid) result(alias)
        integer, value :: pid
        character(:), allocatable :: alias
        integer :: id, aid, sc
        alias = '$'//procs(pid)%name//'#'//int_str(int(pid, kind=i8))
        if (find_in_scope(cur_scope, alias) > 0) return
        id = find_in_scope(procs(pid)%scope, procs(pid)%name)
        aid = add_symbol(alias, procs(pid)%rty, 0, .false.)
        sc = syms(aid)%scope
        syms(aid) = syms(id)
        syms(aid)%name = alias
        syms(aid)%scope = sc
        syms(aid)%access = 0
        syms(aid)%gen = 0
        syms(aid)%iface = .true.
    end function proc_alias

    !> Calls of generic names, defined operators and defined assignment become
    !> calls of the matching specific procedure (n is rewritten in place).
    module recursive subroutine resolve_generic_use(n)
        integer, value :: n
        integer :: id, pid, dt, a, b, i
        integer, allocatable :: args(:)
        logical :: intrinsic_operands
        character(:), allocatable :: gname
        select case (nodes(n)%kind)
        case (N_CALL, N_CALL_STMT)
            ! (A call sfort made of the intrinsic itself, as z%re is REAL(z).)
            if (nodes(n)%kind == N_CALL .and. nodes(n)%ival == INTRINSIC_CALL) return
            id = lookup(nodes(n)%name)
            if (id == 0) return
            if (syms(id)%gen == 0) return
            allocate (args(nkids(n)))
            do i = 1, nkids(n)
                args(i) = kid(n, i)
            end do
            pid = choose_specific(syms(id)%gen, args)
            call locate(n)
            ! A generic with the name of an intrinsic function extends it: a
            ! call that no specific matches is the intrinsic's.
            if (pid == 0 .and. nodes(n)%kind == N_CALL .and. &
                index(STANDARD_FUNCTIONS, ' '//nodes(n)%name//' ') > 0) return
            ! (A generic named as a derived type: otherwise its structure
            ! constructor.)
            if (pid == 0 .and. nodes(n)%kind == N_CALL .and. syms(id)%is_type) return
            if (pid == 0) call error('no specific procedure of generic "'//nodes(n)%name// &
                                     '" matches these arguments')
            nodes(n)%name = proc_alias(pid)
        case (N_BINARY, N_UNARY)
            ! ((x), a copy of a variable, is not a unary +.)
            if (nodes(n)%kind == N_UNARY .and. nodes(n)%ival == 1) return
            a = nodes(n)%a
            b = 0
            if (nodes(n)%kind == N_BINARY) b = nodes(n)%b
            if (nodes(n)%op /= OP_DEFINED) then
                gname = 'operator('//op_symbol_of(nodes(n)%op, b == 0)//')'
                ! Operands of intrinsic types: a defined meaning only where
                ! the intrinsic one does not apply (+ of CHARACTER values,
                ! say), which is when a specific matches them (one cannot
                ! overlap an intrinsic meaning).
                if (.not. is_struct(a, dt)) then
                    if (b == 0) then
                        intrinsic_operands = .true.
                    else
                        intrinsic_operands = .not. is_struct(b, dt)
                    end if
                    if (intrinsic_operands) then
                        id = lookup(gname)
                        if (id == 0) return
                        if (syms(id)%gen == 0) return
                        if (b == 0) then
                            args = [a]
                        else
                            args = [a, b]
                        end if
                        if (choose_specific(syms(id)%gen, args) == 0) return
                    end if
                end if
            else
                gname = 'operator('//nodes(n)%name//')'
            end if
            id = lookup(gname)
            call locate(n)
            if (b == 0) then
                args = [a]
            else
                args = [a, b]
            end if
            pid = 0
            if (id > 0) then
                if (syms(id)%gen > 0) pid = choose_specific(syms(id)%gen, args)
            end if
            if (pid == 0) then
                if (type_bound_use(n, gname, args)) return
            end if
            call locate(n)
            if (id == 0) then
                if (nodes(n)%op == OP_DEFINED) call error('operator '//nodes(n)%name//' is not defined; it needs '// &
                                                         'an INTERFACE OPERATOR('//nodes(n)%name//') block')
                return
            end if
            if (syms(id)%gen == 0) return
            if (pid == 0) call error('no specific function of '//gname//' matches these operands')
            if (procs(pid)%is_sub) call error(gname//' needs a function')
            nodes(n)%kind = N_CALL
            nodes(n)%name = proc_alias(pid)
            nodes(n)%a = 0
            nodes(n)%b = 0
            nodes(n)%nk = 0
            call add_kid(n, a)
            if (b /= 0) call add_kid(n, b)
        case (N_ASSIGN)
            a = nodes(n)%a
            b = nodes(n)%b
            id = lookup('assignment(=)')
            pid = 0
            if (id > 0) then
                if (syms(id)%gen > 0) pid = choose_specific(syms(id)%gen, [a, b])
            end if
            if (pid == 0) then
                if (type_bound_use(n, 'assignment(=)', [a, b])) return
                return
            end if
            call locate(n)
            if (.not. procs(pid)%is_sub) call error('ASSIGNMENT(=) needs a subroutine')
            nodes(n)%kind = N_CALL_STMT
            nodes(n)%name = proc_alias(pid)
            nodes(n)%a = 0
            nodes(n)%b = 0
            nodes(n)%nk = 0
            call add_kid(n, a)
            call add_kid(n, b)
        end select
    end subroutine resolve_generic_use

    !> An operator or assignment n given by a GENERIC binding of the type of
    !> one of its operands: n becomes the call of that binding, with that
    !> operand as the object (so that the call is dispatched if it is
    !> polymorphic). False if no such binding fits.
    module recursive logical function type_bound_use(n, gname, args) result(done)
        integer, value :: n
        character(*), intent(in) :: gname
        integer, intent(in) :: args(:)
        integer :: i, dt, g, b, pid, j, k, comp
        character(:), allocatable :: bn
        integer, allocatable :: rest(:)
        done = .false.
        if (ntgens_total == 0) return
        do i = 1, size(args)
            if (.not. is_struct(args(i), dt)) cycle
            g = find_tgen(dt, gname)
            if (g == 0) cycle
            rest = [args(1:i - 1), args(i + 1:)]
            bn = choose_tbinding(dt, g, args(i), rest)
            if (len(bn) == 0) cycle
            b = find_binding(dt, bn)
            pid = binding_proc(dt, b)
            ! The object must be the operand at the binding's PASS position.
            j = 1
            if (len(dtypes(dt)%binds(b)%pass_arg) > 0) then
                do k = 1, procs(pid)%ono
                    if (procs(pid)%oname(k)%s == dtypes(dt)%binds(b)%pass_arg) j = k
                end do
            end if
            if (j /= i) cycle
            comp = new_node(N_COMPONENT, nodes(n)%line, nodes(n)%col)
            nodes(comp)%name = bn
            nodes(comp)%a = args(i)
            do k = 1, size(rest)
                call add_kid(comp, rest(k))
            end do
            if (nodes(n)%kind == N_ASSIGN) then
                if (.not. procs(pid)%is_sub) call error_at(n, 'ASSIGNMENT(=) needs a subroutine')
                nodes(n)%kind = N_CALL_STMT
                nodes(n)%name = bn
                nodes(n)%a = comp
                nodes(n)%b = 0
                nodes(n)%nk = 0
            else
                if (procs(pid)%is_sub) call error_at(n, gname//' needs a function')
                nodes(n) = nodes(comp)
            end if
            call canon_tree(n)
            done = .true.
            return
        end do
    end function type_bound_use

    !> The symbol of operator op as written in an OPERATOR(...) interface.
    module function op_symbol_of(op, unary) result(t)
        integer, value :: op
        logical, intent(in) :: unary
        character(:), allocatable :: t
        select case (op)
        case (OP_NOT); t = '.not.'
        case (OP_NEG); t = '-'
        case (OP_PLUS); t = '+'
        case (OP_AND); t = '.and.'
        case (OP_OR); t = '.or.'
        case (OP_EQV); t = '.eqv.'
        case (OP_NEQV); t = '.neqv.'
        case (OP_CONCAT); t = '//'
        case default; t = op_symbol(op)
        end select
        if (unary .and. op == OP_NEG) t = '-'
    end function op_symbol_of

    !> The external procedure of interface body f, declared from it (without a
    !> body) in the scope of external procedures.
    subroutine forward_external(f)
        integer, value :: f
        integer :: saved_scope, saved_unit, saved_proc, id
        saved_scope = cur_scope
        saved_unit = unit_scope
        saved_proc = cur_proc
        cur_scope = ext_scope
        unit_scope = ext_scope
        cur_proc = 0
        ! (Declared among the external procedures, its declarations seen from
        ! the scope of the interface block: PROCEDURE(name) of an abstract
        ! interface of the module.)
        iface_host = saved_scope
        call declare_function(f, ext_scope)
        iface_host = 0
        cur_scope = saved_scope
        unit_scope = saved_unit
        cur_proc = saved_proc
        id = find_in_scope(ext_scope, nodes(f)%name)
        procs(syms(id)%proc)%fwd_iface = .true.
        ! (Until fix_forward_interfaces finds the procedure: interface bodies
        ! met after it, as in the main program, describe none in the file.)
        procs(syms(id)%proc)%missing = .true.
    end subroutine forward_external

    !> References to procedures declared from interface bodies become
    !> references to the external procedures declared since; one the program
    !> lacks is missing (calling it is an error).
    module subroutine fix_forward_interfaces()
        integer :: p, e, np, i, g
        do p = 1, nprocs
            if (.not. procs(p)%fwd_iface) cycle
            e = find_in_scope(ext_scope, procs(p)%name)
            np = 0
            if (e > 0) np = syms(e)%proc
            if (np == p .or. np == 0) then
                procs(p)%missing = .true.
                cycle
            end if
            call check_pure_interface(procs(p)%node, np)
            do i = 1, nsyms
                if (syms(i)%proc == p) syms(i)%proc = np
            end do
            do g = 1, ngenerics
                if (.not. allocated(generics(g)%pids)) cycle
                where (generics(g)%pids == p) generics(g)%pids = np
            end do
        end do
    end subroutine fix_forward_interfaces

    !> Interface body f of external procedure pid: it may leave out PURE,
    !> but not give it to a procedure that is not pure (F2018 15.4.3.2: the
    !> characteristics of an interface body are those of the procedure,
    !> except that it may say a pure procedure is not pure).
    subroutine check_pure_interface(f, pid)
        integer, value :: f, pid
        if (f <= 0) return
        if (iand(int(nodes(f)%ival), FN_PURE + FN_ELEMENTAL) == 0 .or. &
            iand(int(nodes(f)%ival), FN_IMPURE) /= 0) return
        if (procs(pid)%pure) return
        call error_at(f, 'the interface of '//kind_word(pid)//' "'//procs(pid)%name//'" says it is pure, '// &
                      'but the '//kind_word(pid)//' is not')
    end subroutine check_pure_interface

    !> An interface block: each body must describe an external procedure
    !> defined in this file, which is what calls use.
    module subroutine check_interface(s)
        integer, value :: s
        integer :: i, f, id, pid
        character(:), allocatable :: what
        do i = 1, nkids(s)
            f = kid(s, i)
            if (nodes(f)%kind /= N_FUNCTION) cycle
            call locate(f)
            what = trim(merge('subroutine', 'function  ', nodes(f)%op == 1))
            id = find_in_scope(ext_scope, nodes(f)%name)
            pid = 0
            if (id > 0) pid = syms(id)%proc
            if (pid == 0 .and. iand(nodes(f)%ival, int(FN_MODULE, kind=i8)) /= 0) &
                call error('separate module procedure "'//nodes(f)%name//'" is not defined: no submodule (or '// &
                           'the module itself) has MODULE PROCEDURE '//nodes(f)%name)
            if (pid == 0) then
                ! An external procedure not declared yet (a module's interface
                ! bodies come first) or that the program lacks (a module of
                ! interfaces for a whole library): declared from the interface,
                ! to be replaced by the procedure itself.
                call forward_external(f)
                id = find_in_scope(ext_scope, nodes(f)%name)
                pid = syms(id)%proc
            end if
            if (procs(pid)%is_sub .neqv. nodes(f)%op == 1) &
                call error('"'//nodes(f)%name//'" is a '//kind_word(pid)//', but its interface describes a '//what)
            call declare_external_here(id, .true.)
            if (.not. procs(pid)%fwd_iface) call check_pure_interface(f, pid)
            if (nkids(nodes(f)%a) /= procs(pid)%ono) &
                call error('the interface of "'//nodes(f)%name//'" has '//int_str(int(nkids(nodes(f)%a), kind=i8))// &
                           ' arguments, but the '//kind_word(pid)//' has '//int_str(int(procs(pid)%ono, kind=i8)))
        end do
    end subroutine check_interface

    !> `DATA`: initial values of variables, array elements (constant subscripts)
    !> and implied-DO lists of them, set in the static storage at compile time.
    module subroutine gen_data(s)
        integer, value :: s
        integer :: i, j, objs, vals, nv, iv, left
        integer, allocatable :: vnode(:)
        integer(i8), allocatable :: vrep(:)
        do i = 1, nkids(s)
            objs = nodes(kid(s, i))%a
            vals = nodes(kid(s, i))%b
            nv = nkids(vals)
            allocate (vnode(nv), vrep(nv))
            do j = 1, nv
                if (nodes(kid(vals, j))%kind == N_KWARG) then
                    vrep(j) = const_int(nodes(kid(vals, j))%a)
                    if (vrep(j) < 1) call error_at(kid(vals, j), 'a DATA repeat count must be positive')
                    vnode(j) = nodes(kid(vals, j))%b
                else
                    vrep(j) = 1
                    vnode(j) = kid(vals, j)
                end if
            end do
            iv = 1
            left = int(vrep(1))
            do j = 1, nkids(objs)
                call data_object(kid(objs, j))
            end do
            if (iv <= nv) call error_at(vnode(iv), 'DATA has more values than variables')
            deallocate (vnode, vrep)
        end do
    contains
        !> The next value, as a constant slot of type ty.
        integer function next_value(ty, name, at) result(slot)
            integer, value :: ty, at
            character(*), intent(in) :: name
            if (iv > nv) call error_at(at, 'DATA has fewer values than variables')
            if (nodes(vnode(iv))%kind == N_BOZ) then
                ! Its bits, as an INTEGER of the variable's kind.
                if (.not. is_int(ty)) call error_at(vnode(iv), 'a BOZ literal constant in DATA can only '// &
                    'give a value to an INTEGER variable, not the '//type_name(ty)//' "'//name//'"')
                slot = new_slot(BANK_INT, name, .true., ival=boz_int(vnode(iv), kind_of(ty)))
            else
                slot = const_value(vnode(iv), ty, name)
            end if
            left = left - 1
            if (left == 0) then
                iv = iv + 1
                if (iv <= nv) left = int(vrep(iv))
            end if
        end function next_value

        !> One object of a DATA statement: a variable, an element or a section with
        !> constant subscripts, or an implied DO of them; it takes the next values
        !> of the list, stored in its initial value.
        recursive subroutine data_object(o)
            integer, value :: o
            integer :: id, sl, arr, k, dm, saved_scope, cid, tarr
            integer(i8) :: n, lin, sub, lo, hi, st, ival, toff
            call locate(o)
            select case (nodes(o)%kind)
            case (N_IMPLIED_DO)
                lo = const_int(nodes(o)%b)
                hi = const_int(nodes(o)%c)
                st = 1
                if (nodes(o)%d /= 0) st = const_int(nodes(o)%d)
                if (st == 0) call error_at(o, 'the step of an implied DO cannot be zero')
                ival = lo
                do while ((st > 0 .and. ival <= hi) .or. (st < 0 .and. ival >= hi))
                    ! The DO variable is a named constant while the items are expanded.
                    saved_scope = cur_scope
                    cur_scope = push_scope(saved_scope)
                    cid = add_symbol(nodes(nodes(o)%a)%name, TY_I8, &
                                     new_slot(BANK_INT, nodes(nodes(o)%a)%name, .true., ival=ival), .true.)
                    do k = 1, nkids(o)
                        call data_object(kid(o, k))
                    end do
                    cur_scope = saved_scope
                    ival = ival + st
                end do
                return
            case (N_NAME, N_CALL)
                continue
            case default
                call error('a DATA object must be a variable, an array element or an implied DO')
            end select
            id = lookup(nodes(o)%name)
            if (id == 0) call error('"'//nodes(o)%name//'" is not declared')
            if (syms(id)%is_param) call error('cannot give PARAMETER "'//syms(id)%name//'" a value with DATA')
            if (syms(id)%proc > 0 .or. syms(id)%is_type) call error('"'//syms(id)%name//'" is not a variable')
            if (syms(id)%is_pointer) then
                call data_pointer(o, id)
                return
            end if
            if (syms(id)%ty == TY_DT) call error('DATA for variables of derived type is not supported yet')
            if (syms(id)%is_alloc) call error('an ALLOCATABLE array cannot be given values with DATA')
            if (syms(id)%seq_blk > 0) call error('DATA for "'//syms(id)%name//'", in a COMMON block that '// &
                                                 'EQUIVALENCE lays an array over, is not supported yet')
            if (syms(id)%rank == 0) then
                if (nodes(o)%kind == N_CALL) call error('substrings in DATA are not supported yet')
                sl = next_value(syms(id)%ty, syms(id)%name, o)
                if (syms(id)%ty == TY_STR .and. .not. syms(id)%cdeferred) &
                    prog%cinit(sl)%s = fit_text(prog%cinit(sl)%s, len(prog%cinit(syms(id)%slot)%s))
                call copy_initial(syms(id)%slot, sl, syms(id)%ty)
                return
            end if
            arr = syms(id)%arr
            if (.not. prog%arrays(arr)%is_static) call error('"'//syms(id)%name//'" cannot be given values with DATA')
            n = product(prog%arrays(arr)%ext(1:syms(id)%rank))
            ! (An array laid over another by EQUIVALENCE: the values go to
            ! that one's storage.)
            tarr = arr
            toff = 0
            if (syms(id)%eq_arr > 0) then
                tarr = syms(id)%eq_arr
                toff = syms(id)%eq_off
            end if
            call ensure_init(tarr, product(prog%arrays(tarr)%ext(1:prog%arrays(tarr)%rank)), syms(id)%ty)
            if (nodes(o)%kind == N_NAME) then
                do lin = 1, n
                    call set_element(tarr, lin + toff, next_value(syms(id)%ty, syms(id)%name, o), syms(id)%ty)
                end do
                return
            end if
            if (nkids(o) /= syms(id)%rank) call error('"'//syms(id)%name//'" needs '// &
                                                     int_str(int(syms(id)%rank, kind=i8))//' subscripts')
            ! An element, or a section (subscript triplets of constant bounds):
            ! its elements in array element order, the first subscript fastest.
            ! first, last, step: each subscript's triplet; at: the current one.
            block
                integer(i8) :: first(MAX_RANK), last(MAX_RANK), step(MAX_RANK), at(MAX_RANK), up
                integer :: r, ks
                r = syms(id)%rank
                do dm = 1, r
                    ks = kid(o, dm)
                    lo = prog%arrays(arr)%lo(dm)
                    up = lo + prog%arrays(arr)%ext(dm) - 1
                    if (nodes(ks)%kind == N_RANGE) then
                        first(dm) = lo
                        last(dm) = up
                        step(dm) = 1
                        if (nodes(ks)%a /= 0) first(dm) = const_int(nodes(ks)%a)
                        if (nodes(ks)%b /= 0) last(dm) = const_int(nodes(ks)%b)
                        if (nodes(ks)%c /= 0) step(dm) = const_int(nodes(ks)%c)
                        call locate(o)
                        if (step(dm) == 0) call error('the stride of a section of "'//syms(id)%name// &
                                                      '" in DATA is zero')
                        ! (An empty section gives no values.)
                        if ((step(dm) > 0 .and. first(dm) > last(dm)) .or. &
                            (step(dm) < 0 .and. first(dm) < last(dm))) return
                        ! (Its last element, on the stride.)
                        last(dm) = first(dm) + ((last(dm) - first(dm))/step(dm))*step(dm)
                    else
                        first(dm) = const_int(ks)
                        call locate(o)
                        last(dm) = first(dm)
                        step(dm) = 1
                    end if
                    if (min(first(dm), last(dm)) < lo .or. max(first(dm), last(dm)) > up) &
                        call error('subscript '//int_str(merge(first(dm), last(dm), &
                                   first(dm) < lo .or. first(dm) > up))//' of "'//syms(id)%name// &
                                   '" is out of bounds in DATA')
                end do
                at(1:r) = first(1:r)
                do
                    lin = 0
                    sub = 1
                    do dm = 1, r
                        lin = lin + (at(dm) - prog%arrays(arr)%lo(dm))*sub
                        sub = sub*prog%arrays(arr)%ext(dm)
                    end do
                    call set_element(tarr, lin + 1 + toff, next_value(syms(id)%ty, syms(id)%name, o), syms(id)%ty)
                    ! The next subscripts: the first that is not at its last
                    ! steps on, those before it start again.
                    dm = 1
                    do while (dm <= r)
                        if (at(dm) /= last(dm)) exit
                        at(dm) = first(dm)
                        dm = dm + 1
                    end do
                    if (dm > r) exit
                    at(dm) = at(dm) + step(dm)
                end do
            end block
        end subroutine data_object

        !> Pointer id as DATA object o (F2008 5.4.7): its value is NULL() or a
        !> target, which it is associated with as by the initialization => t
        !> in its declaration.
        subroutine data_pointer(o, id)
            integer, value :: o, id
            integer :: v, e, decl
            if (nodes(o)%kind /= N_NAME) call error('a pointer in DATA must be a whole variable, "'// &
                                                    syms(id)%name//'"')
            call std_require(2008, 'a pointer in DATA', nodes(o)%line, nodes(o)%col)
            if (iv > nv) call error_at(o, 'DATA has fewer values than variables')
            v = vnode(iv)
            left = left - 1
            if (left == 0) then
                iv = iv + 1
                if (iv <= nv) left = int(vrep(iv))
            end if
            if (nodes(v)%kind == N_CALL .and. nodes(v)%name == 'null' .and. nkids(v) == 0) return
            if (all(nodes(v)%kind /= [N_NAME, N_COMPONENT, N_CALL])) call error_at(v, 'the value of pointer "'//syms(id)%name// &
                                                       '" in DATA must be NULL() or a target')
            e = new_node(N_ENTITY, nodes(o)%line, nodes(o)%col)
            nodes(e)%name = syms(id)%name
            nodes(e)%ival = 1
            nodes(e)%a = v
            decl = new_node(N_DECL, nodes(o)%line, nodes(o)%col)
            call add_kid(decl, e)
            call note_ptr_inits(decl, in_module .and. cur_proc == 0)
        end subroutine data_pointer

        subroutine ensure_init(arr, n, ty)
            integer, value :: arr, ty
            integer(i8), intent(in) :: n
            integer(i8) :: q
            if (prog%arrays(arr)%has_init) return
            prog%arrays(arr)%has_init = .true.
            select case (bank_of(ty))
            case (BANK_INT); allocate (prog%arrays(arr)%iv(n)); prog%arrays(arr)%iv = 0
            case (BANK_REAL); allocate (prog%arrays(arr)%rv(n)); prog%arrays(arr)%rv = 0
            case (BANK_COMPLEX); allocate (prog%arrays(arr)%zv(n)); prog%arrays(arr)%zv = 0
            case (BANK_CHAR)
                allocate (prog%arrays(arr)%sv(n))
                do q = 1, n
                    prog%arrays(arr)%sv(q)%s = repeat(' ', max(prog%arrays(arr)%clen, 0))
                end do
            case default; allocate (prog%arrays(arr)%lv(n)); prog%arrays(arr)%lv = .false.
            end select
        end subroutine ensure_init

        subroutine set_element(arr, lin, sl, ty)
            integer, value :: arr, sl, ty
            integer(i8), intent(in) :: lin
            select case (bank_of(ty))
            case (BANK_INT); prog%arrays(arr)%iv(lin) = prog%iinit(sl)
            case (BANK_REAL); prog%arrays(arr)%rv(lin) = prog%rinit(sl)
            case (BANK_COMPLEX); prog%arrays(arr)%zv(lin) = prog%zinit(sl)
            case (BANK_CHAR); prog%arrays(arr)%sv(lin)%s = fit_text(prog%cinit(sl)%s, prog%arrays(arr)%clen)
            case default; prog%arrays(arr)%lv(lin) = prog%linit(sl)
            end select
        end subroutine set_element
    end subroutine gen_data

    !> Whether entity e of declaration s (of type ty) declares the type of an
    !> external function, as in "real :: f" or "real, external :: f", rather
    !> than a variable. The type must agree with the function's.
    module logical function external_type_decl(s, e, ty) result(yes)
        integer, value :: s, e, ty
        integer :: id, pid, u
        character(:), allocatable :: name
        integer :: wk
        yes = .false.
        name = nodes(e)%name
        id = find_in_scope(ext_scope, name)
        pid = 0
        if (id > 0) pid = syms(id)%proc
        if (pid == 0) then
            if (iand(int(nodes(s)%ival), DECL_EXTERNAL) /= 0) then
                if (is_dummy_or_result(name)) call error('dummy procedure "'//name//'" needs an explicit '// &
                                                         'interface: declare it with PROCEDURE(interface) or in '// &
                                                         'an interface block (implicit interfaces are not '// &
                                                         'supported yet)')
                ! (Harmless where the unit never refers to it, as
                ! M_calculator's "real, external :: c".)
                u = 0
                if (cur_proc > 0) then
                    u = procs(cur_proc)%node
                else if (cur_scope == main_scope) then
                    u = main_node
                end if
                if (u > 0) then
                    wk = walk_begin()
                    yes = .not. refers(u)
                    call walk_end(wk)
                    if (yes) return
                    call error('"'//name//'" is declared EXTERNAL, but there is no such external function in '// &
                               'this file')
                else if (in_module .and. cur_proc == 0) then
                    ! In a module, whose specification is compiled before the
                    ! external procedures are declared: one later in the file,
                    ! declared from its FUNCTION statement now, as from an
                    ! interface body; otherwise (as Fujitsu's "integer,
                    ! external :: v", which no unit calls) an entity of the
                    ! type, which USE can name, a call failing where it is.
                    u = later_function()
                    if (u == 0) return
                    call forward_external(u)
                    id = find_in_scope(ext_scope, name)
                    pid = syms(id)%proc
                else
                    call error('"'//name//'" is declared EXTERNAL, but there is no such external function in '// &
                               'this file')
                end if
            else
                return
            end if
        end if
        if (lookup(name) /= id) return
        if (nodes(e)%a /= 0 .or. nodes(e)%b /= 0 .or. nodes(s)%b /= 0) return
        if (iand(int(nodes(s)%ival), DECL_EXTERNAL) == 0 .and. .not. is_dummy_or_result(name)) then
            ! (A unit that does not call it has a variable named like an
            ! external procedure, as F77 programs often do: to pass a
            ! procedure as an argument needs EXTERNAL. NSWC's FXSHFR has SI
            ! in COMMON, and a function SI.)
            u = 0
            if (cur_proc > 0) then
                u = procs(cur_proc)%node
            else if (cur_scope == main_scope) then
                u = main_node
            end if
            if (u > 0) then
                if (.not. called_in(u, name, .false., no_args=.true.)) return
            end if
        end if
        if (procs(pid)%is_sub) call error('"'//name//'" is an external subroutine, so it has no type')
        if (procs(pid)%rty /= ty) call error('external function "'//name//'" returns '//type_name(procs(pid)%rty)// &
                                             ', not '//type_name(ty))
        call declare_external_here(id, .false.)
        yes = .true.
    contains
        !> The external FUNCTION of this name in the file, or 0.
        integer function later_function() result(fn)
            integer :: q
            fn = 0
            do q = 1, nkids(root_node)
                if (nodes(kid(root_node, q))%kind /= N_FUNCTION) cycle
                if (nodes(kid(root_node, q))%name == name) fn = kid(root_node, q)
            end do
        end function later_function

        !> Whether the statements under n refer to name: a reference to a
        !> function (with or without arguments) or the name itself, as an
        !> actual argument (not in declarations).
        recursive logical function refers(n) result(found)
            integer, value :: n
            integer :: i
            found = .false.
            if (n <= 0 .or. n > size(nodes)) return
            if (walk_seen(wk, n)) return
            if ((nodes(n)%kind == N_CALL .or. nodes(n)%kind == N_NAME) .and. nodes(n)%name == name) then
                found = .true.
                return
            end if
            if (nodes(n)%kind == N_DECL) return
            found = refers(nodes(n)%a) .or. refers(nodes(n)%b) .or. refers(nodes(n)%c) .or. refers(nodes(n)%d)
            do i = 1, nkids(n)
                if (found) exit
                found = refers(kid(n, i))
            end do
        end function refers
    end function external_type_decl

    !> An INTRINSIC statement: each name is an intrinsic procedure's here,
    !> which hides an entity of that name of the host or of a module used by
    !> the host (as `intrinsic char` in a procedure of a module with a
    !> constant CHAR).
    module subroutine intrinsic_stmt(s)
        integer, value :: s
        integer :: j, id
        character(:), allocatable :: name
        do j = 1, nkids(s)
            name = nodes(kid(s, j))%name
            id = lookup(name)
            if (id == 0) cycle
            if (syms(id)%scope == cur_scope) cycle
            id = add_symbol(name, TY_NONE, 0, .false.)
            syms(id)%intrinsic_name = .true.
        end do
    end subroutine intrinsic_stmt

    !> The functions unit u references that it does not declare, and that are
    !> both intrinsic functions and external functions of the program (as
    !> ERF): the intrinsic, as the standard has it (and gfortran); only a
    !> declaration in the unit, EXTERNAL or an interface, makes the name the
    !> program's. (Not an intrinsic newer than F2018, which programs written
    !> before it take as theirs, nor one of a later standard than asked for.)
    module subroutine intrinsic_references(u)
        integer, value :: u
        integer :: wk
        if (u <= 0) return
        wk = walk_begin()
        call walk(u)
        call walk_end(wk)
    contains
        recursive subroutine walk(n)
            integer, value :: n
            integer :: i, id, y
            if (n <= 0 .or. n > size(nodes)) return
            if (walk_seen(wk, n)) return
            if (nodes(n)%kind == N_DECL) return
            if (nodes(n)%kind == N_CALL .and. nkids(n) > 0) then
                id = lookup(nodes(n)%name)
                if (id > 0) then
                    if (syms(id)%scope == ext_scope .and. syms(id)%proc > 0) then
                        if (.not. procs(syms(id)%proc)%is_sub .and. &
                            index(STANDARD_FUNCTIONS, ' '//nodes(n)%name//' ') > 0) then
                            y = intrinsic_year(nodes(n)%name)
                            if (y >= 0 .and. y <= 2018 .and. (std_level == 0 .or. y <= std_level)) then
                                id = add_symbol(nodes(n)%name, TY_NONE, 0, .false.)
                                syms(id)%intrinsic_name = .true.
                            end if
                        end if
                    end if
                end if
            end if
            call walk(nodes(n)%a)
            call walk(nodes(n)%b)
            ! (In N_TYPEDEF and N_FUNCTION, c is a flag or a base type.)
            if (nodes(n)%kind /= N_FUNCTION .and. nodes(n)%kind /= N_TYPEDEF) call walk(nodes(n)%c)
            call walk(nodes(n)%d)
            do i = 1, nkids(n)
                call walk(kid(n, i))
            end do
        end subroutine walk
    end subroutine intrinsic_references

    !> Whether entity e of declaration s gives the type of an elemental
    !> intrinsic function the unit calls (and does not define), as in
    !> "LOGICAL btest" in FORTRAN 77 programs: it stays the intrinsic, as
    !> the standard has it, also when the program has an external function
    !> of that name (as Numerical Recipes' erf): only EXTERNAL makes the name
    !> that function's. (Unless the intrinsic is of a later standard than
    !> the one asked for.) Also a function of gfortran's with a standard
    !> equivalent, as "INTEGER IARGC" (gnu_function).
    module logical function intrinsic_type_decl(s, e) result(yes)
        integer, value :: s, e
        integer :: u, id, y
        character(:), allocatable :: name
        yes = .false.
        name = nodes(e)%name
        if (iand(int(nodes(s)%ival), DECL_EXTERNAL + DECL_PARAMETER) /= 0) return
        if (nodes(e)%a /= 0 .or. nodes(e)%b /= 0 .or. nodes(s)%b /= 0) return
        if (.not. is_elemental(name) .and. .not. gnu_function(name)) return
        id = lookup(name)
        if (id /= 0) then
            if (syms(id)%scope /= ext_scope .or. syms(id)%proc == 0) return
            ! (Not over an intrinsic newer than F2018, such as NEXT, which
            ! programs written before it, and gfortran, take as theirs.)
            y = intrinsic_year(name)
            if (y < 0 .or. y > 2018) return
            if (std_level /= 0 .and. y > std_level) return
        end if
        u = 0
        if (cur_proc > 0) then
            u = procs(cur_proc)%node
        else if (cur_scope == main_scope) then
            u = main_node
        end if
        if (u <= 0) return
        if (.not. called_in(u, name, .false., no_args=gnu_function(name))) return
        if (changes_dummy(u, name)) return
        yes = .true.
        if (id /= 0) then
            id = add_symbol(name, TY_NONE, 0, .false.)
            syms(id)%intrinsic_name = .true.
        end if
    end function intrinsic_type_decl

    !> The external procedure of symbol id is declared in the current scope
    !> (by a type declaration or an interface), which gives a function its type.
    module subroutine declare_external_here(id, iface)
        integer, value :: id
        logical, intent(in) :: iface
        integer :: aid, sc
        aid = find_in_scope(cur_scope, syms(id)%name)
        if (aid == 0) then
            aid = add_symbol(syms(id)%name, syms(id)%ty, 0, .false.)
            sc = syms(aid)%scope
            syms(aid) = syms(id)
            syms(aid)%scope = sc
        end if
        if (iface) syms(aid)%iface = .true.
    end subroutine declare_external_here

    !> A call of an external procedure that needs an explicit interface
    !> (assumed-shape, ALLOCATABLE or OPTIONAL arguments, an array or
    !> deferred-length result, keyword arguments) without one in scope.
    module subroutine check_external_interface(n, pid)
        integer, value :: n, pid
        integer :: id, i
        character(:), allocatable :: why
        logical, allocatable :: own(:)
        id = lookup(nodes(n)%name)
        if (id == 0) return
        ! IMPLICIT NONE (EXTERNAL): only the external scope declares it.
        if (scopes(cur_scope)%external_none .and. syms(id)%scope == ext_scope .and. syms(id)%proc == pid) &
            call error_at(n, kind_word(pid)//' "'//procs(pid)%name//'" is not explicitly declared; IMPLICIT '// &
                          'NONE (EXTERNAL) requires an EXTERNAL statement or attribute, or an interface block')
        if (syms(id)%iface .or. procs(pid)%scope /= ext_scope) return
        if (syms(id)%proc /= pid) return
        why = ''
        ! (Not the hidden dummies of the components of a derived-type
        ! argument, x%c: a POINTER or ALLOCATABLE component needs no
        ! explicit interface.)
        allocate (own(procs(pid)%nd))
        do i = 1, procs(pid)%nd
            own(i) = index(procs(pid)%dname(i)%s, '%') == 0
        end do
        if (any(own .and. procs(pid)%drank(1:procs(pid)%nd) > 0 .and. procs(pid)%dshape(1:procs(pid)%nd) == 0)) &
            why = 'it has an assumed-shape array argument'
        if (any(own .and. procs(pid)%dopt(1:procs(pid)%nd))) why = 'it has an OPTIONAL argument'
        if (any(own .and. procs(pid)%dalloc(1:procs(pid)%nd))) why = 'it has an ALLOCATABLE argument'
        if (any(own .and. (procs(pid)%dpointer(1:procs(pid)%nd) .or. procs(pid)%dptr_dt(1:procs(pid)%nd) > 0))) &
            why = 'it has a POINTER argument'
        if (procs(pid)%rrank > 0) why = 'its result is an array'
        if (procs(pid)%rcdeferred) why = 'its result has deferred length'
        do i = 1, nkids(n)
            if (nodes(kid(n, i))%kind == N_KWARG) why = 'it is called with a keyword argument'
        end do
        if (len(why) > 0) call error_at(n, 'calling '//kind_word(pid)//' "'//procs(pid)%name// &
                                        '" needs an interface block, since '//why)
    end subroutine check_external_interface

    !> A call of external function pid where only the external scope declares
    !> it: as in Fortran, its type must be known here, so it must be declared
    !> (or have its implicit type).
    module subroutine check_external_type(n, pid)
        integer, value :: n, pid
        integer :: id
        id = lookup(nodes(n)%name)
        if (id == 0) return
        if (syms(id)%scope /= ext_scope .or. procs(pid)%is_sub) return
        ! (In the function itself, a RECURSIVE one with a RESULT name: the
        ! result's type is its type.)
        if (pid == cur_proc) return
        if (scopes(cur_scope)%implicit_none) &
            call error_at(n, 'external function "'//procs(pid)%name//'" has no type here; declare it, as in '// &
                          lower(type_name(procs(pid)%rty))//' :: '//procs(pid)%name//', or give an interface block')
        if (implicit_type(procs(pid)%name) /= procs(pid)%rty) &
            call error_at(n, 'external function "'//procs(pid)%name//'" returns '//type_name(procs(pid)%rty)// &
                          ', but its implicit type here is '//type_name(implicit_type(procs(pid)%name)))
    end subroutine check_external_type

    !> A name given attributes (DIMENSION, PARAMETER, ...) but no type: the
    !> implicit type, unless IMPLICIT NONE is in effect.
    module subroutine implicit_decl(s, base, k)
        integer, value :: s
        integer, intent(out) :: base, k
        integer :: ty
        character(:), allocatable :: name
        name = nodes(kid(s, 1))%name
        call locate(kid(s, 1))
        if (scopes(cur_scope)%implicit_none) &
            call error('"'//name//'" has no type; declare it with a type'//implicit_hint())
        ty = implicit_type(name)
        k = kind_of(ty)
        if (is_int(ty)) then
            base = BASE_INTEGER
        else if (is_complex(ty)) then
            base = BASE_COMPLEX
        else if (is_logical(ty)) then
            base = BASE_LOGICAL
        else
            base = BASE_REAL
        end if
    end subroutine implicit_decl

end submodule sf_compiler_symbols
