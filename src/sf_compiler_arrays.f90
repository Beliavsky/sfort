! SPDX-License-Identifier: MIT
!> Part of the compiler (see sf_compiler.f90): arrays.
submodule (sf_compiler) sf_compiler_arrays
    implicit none

contains

    ! ------------------------------------------------------------ arrays: classification
    module logical function is_elemental(name)
        character(*), intent(in) :: name
        if (is_ieee_call(name)) then
            ! All but the inquiries.
            is_elemental = index(name, '$ieee_support_') /= 1 .and. name /= '$ieee_selected_real_kind'
            return
        end if
        select case (name)
        case ('abs', 'sqrt', 'exp', 'log', 'log10', 'sin', 'cos', 'tan', 'asin', 'acos', 'atan', 'atan2', &
              'sinh', 'cosh', 'tanh', 'aint', 'anint', 'mod', 'modulo', 'sign', 'dim', 'min', 'max', &
              'int', 'nint', 'floor', 'ceiling', 'real', 'dble', 'float', 'sngl', &
              'len_trim', 'adjustl', 'adjustr', 'index', 'scan', 'verify', 'achar', 'char', 'iachar', &
              'ichar', 'lge', 'lgt', 'lle', 'llt', 'merge', 'aimag', 'conjg', 'cmplx', 'dimag', 'dconjg', &
              'dcmplx', 'iand', 'ior', 'ieor', 'ishft', 'ishftc', 'ibits', 'ibset', 'ibclr', 'btest', &
              'not', 'popcnt', 'poppar', 'leadz', 'trailz', 'shiftl', 'shiftr', 'shifta', 'maskl', 'maskr', &
              'bge', 'bgt', 'ble', 'blt', 'merge_bits', 'dshiftl', 'dshiftr', 'dprod', 'fraction', 'exponent', 'scale', &
              'set_exponent', 'nearest', 'spacing', 'rrspacing', 'hypot', 'asinh', 'acosh', 'atanh', 'erf', &
              'erfc', 'erfc_scaled', 'gamma', 'log_gamma', 'bessel_j0', 'bessel_j1', 'bessel_y0', &
              'bessel_y1', 'bessel_jn', 'bessel_yn', 'iabs', 'dabs', 'cabs', 'dsqrt', 'csqrt', 'dexp', 'cexp', &
              'cdabs', 'zabs', 'cdsqrt', 'zsqrt', 'cdexp', 'zexp', 'cdlog', 'zlog', 'cdsin', 'zsin', 'cdcos', 'zcos', &
              'alog', 'dlog', 'clog', 'alog10', 'dlog10', 'dsin', 'csin', 'dcos', 'ccos', 'dtan', 'dasin', &
              'dacos', 'datan', 'datan2', 'dsinh', 'dcosh', 'dtanh', 'amod', 'dmod', 'isign', 'dsign', 'idim', &
              'ddim', 'max0', 'amax0', 'max1', 'amax1', 'dmax1', 'min0', 'amin0', 'min1', 'amin1', 'dmin1', &
              'ifix', 'idint', 'idnint', 'dnint', 'dint', '$mvbits', 'isnan', 'next', 'previous', 'sind', 'cosd', &
              'tand', 'asind', 'acosd', 'atand', 'atan2d', 'sinpi', 'cospi', 'tanpi', 'asinpi', 'acospi', &
              'atanpi', 'atan2pi', 'out_of_range', 'logical')
            is_elemental = .true.
        case default
            is_elemental = .false.
        end select
    end function is_elemental

    module logical function is_array_intrinsic(name)
        character(*), intent(in) :: name
        select case (name)
        case ('size', 'lbound', 'ubound', 'shape', 'allocated', 'sum', 'product', 'maxval', 'minval', &
              'count', 'any', 'all', 'dot_product', 'maxloc', 'minloc', 'matmul', 'transpose', 'reshape', &
              'pack', 'unpack', 'spread', 'cshift', 'eoshift', 'findloc', 'norm2', 'transfer', 'iany', 'iall', &
              'iparity', 'parity', '$bessel_jn3', '$bessel_yn3')
            is_array_intrinsic = .true.
        case default
            is_array_intrinsic = .false.
        end select
    end function is_array_intrinsic

    !> Match the arguments of call n to the dummy names, by position or keyword.
    !> actual(i) is the expression node for dummies(i), or 0.
    module subroutine match_args(n, dummies, actual, user, constructor)
        integer, value :: n
        character(*), intent(in) :: dummies(:)
        integer, intent(out) :: actual(:)
        logical, intent(in), optional :: user, constructor
        integer :: i, j, arg, pos
        character(:), allocatable :: fname
        fname = upper(nodes(n)%name)
        if (fname(1:1) == '$') fname = fname(2:)
        if (present(user)) fname = trim(merge('subroutine', 'function  ', nodes(n)%kind == N_CALL_STMT))//' "'// &
                                   nodes(n)%name//'"'
        if (present(constructor)) fname = 'type('//nodes(n)%name//')'
        actual = 0
        pos = 0
        do i = 1, nkids(n)
            arg = kid(n, i)
            if (nodes(arg)%kind == N_KWARG) then
                j = findloc(dummies, nodes(arg)%name, dim=1)
                if (j == 0) then
                    if (present(constructor)) call error_at(arg, fname//' has no component "'//nodes(arg)%name//'"')
                    if (present(user)) call error_at(arg, fname//' has no argument named "'//nodes(arg)%name//'"')
                    call error_at(arg, fname//' has no argument named '//upper(nodes(arg)%name))
                end if
                if (actual(j) /= 0) call error_at(arg, 'argument '//upper(trim(dummies(j)))//' of '//fname// &
                                                  ' is given twice')
                actual(j) = nodes(arg)%a
                pos = -1
            else
                if (pos < 0) call error_at(arg, 'a positional argument cannot follow a keyword argument')
                pos = pos + 1
                if (pos > size(dummies)) call error_at(arg, 'too many arguments to '//fname)
                actual(pos) = arg
            end if
        end do
        ! (-std: keywords in a structure constructor, and components left
        ! out, are Fortran 2003.)
        if (present(constructor) .and. std_level > 0) then
            if (pos < 0) call std_require(2003, 'a structure constructor with keywords', nodes(n)%line, nodes(n)%col)
            if (any(actual == 0)) call std_require(2003, 'a structure constructor that leaves out components', &
                                                   nodes(n)%line, nodes(n)%col)
        end if
    end subroutine match_args

    !> Arguments of an array intrinsic, in the order of its dummy arguments.
    module recursive subroutine array_args(n, actual)
        integer, value :: n
        integer, intent(out) :: actual(6)
        character(len=8) :: d(6)
        integer :: nd, nreq, i
        character(:), allocatable :: name
        name = nodes(n)%name
        d = ''
        select case (name)
        case ('size', 'lbound', 'ubound'); d(1:3) = [character(8) :: 'array', 'dim', 'kind']; nd = 3; nreq = 1
        case ('shape'); d(1:2) = [character(8) :: 'source', 'kind']; nd = 2; nreq = 1
        case ('allocated'); d(1) = 'array'; nd = 1; nreq = 1
        case ('sum', 'product', 'maxval', 'minval', 'iany', 'iall', 'iparity')
            d(1:3) = [character(8) :: 'array', 'dim', 'mask']; nd = 3; nreq = 1
        case ('parity'); d(1:2) = [character(8) :: 'mask', 'dim']; nd = 2; nreq = 1
        case ('norm2'); d(1:2) = [character(8) :: 'x', 'dim']; nd = 2; nreq = 1
        case ('count'); d(1:3) = [character(8) :: 'mask', 'dim', 'kind']; nd = 3; nreq = 1
        case ('any', 'all'); d(1:2) = [character(8) :: 'mask', 'dim']; nd = 2; nreq = 1
        case ('dot_product'); d(1:2) = [character(8) :: 'vector_a', 'vector_b']; nd = 2; nreq = 2
        case ('maxloc', 'minloc'); d(1:5) = [character(8) :: 'array', 'dim', 'mask', 'kind', 'back']; nd = 5; nreq = 1
        case ('matmul'); d(1:2) = [character(8) :: 'matrix_a', 'matrix_b']; nd = 2; nreq = 2
        case ('transpose'); d(1) = 'matrix'; nd = 1; nreq = 1
        case ('pack'); d(1:3) = [character(8) :: 'array', 'mask', 'vector']; nd = 3; nreq = 2
        case ('unpack'); d(1:3) = [character(8) :: 'vector', 'mask', 'field']; nd = 3; nreq = 3
        case ('spread'); d(1:3) = [character(8) :: 'source', 'dim', 'ncopies']; nd = 3; nreq = 3
        case ('cshift'); d(1:3) = [character(8) :: 'array', 'shift', 'dim']; nd = 3; nreq = 2
        case ('eoshift'); d(1:4) = [character(8) :: 'array', 'shift', 'boundary', 'dim']; nd = 4; nreq = 2
        case ('findloc'); d = [character(8) :: 'array', 'value', 'dim', 'mask', 'kind', 'back']; nd = 6; nreq = 2
        case ('transfer'); d(1:3) = [character(8) :: 'source', 'mold', 'size']; nd = 3; nreq = 2
        case ('$bessel_jn3', '$bessel_yn3'); d(1:3) = [character(8) :: 'n1', 'n2', 'x']; nd = 3; nreq = 3
        case default; d(1:4) = [character(8) :: 'source', 'shape', 'pad', 'order']; nd = 4; nreq = 2
        end select
        actual = 0
        call match_args(n, d(1:nd), actual(1:nd))
        do i = 1, nreq
            if (actual(i) == 0) call error_at(n, upper(name)//' requires the '//upper(trim(d(i)))//' argument')
        end do
        ! The second positional argument of SUM, MAXLOC and the like is MASK
        ! when it is an array, and DIM otherwise.
        select case (name)
        case ('sum', 'product', 'maxval', 'minval', 'maxloc', 'minloc', 'iany', 'iall', 'iparity')
            if (actual(2) /= 0 .and. actual(3) == 0 .and. nkids(n) >= 2) then
                if (actual(2) == kid(n, 2)) then
                    if (rank_of(actual(2)) > 0) then
                        actual(3) = actual(2)
                        actual(2) = 0
                    end if
                end if
            end if
        case ('findloc')
            ! FINDLOC(array, value, mask) as well as FINDLOC(array, value, dim, mask).
            if (actual(3) /= 0 .and. actual(4) == 0 .and. nkids(n) >= 3) then
                if (actual(3) == kid(n, 3)) then
                    if (rank_of(actual(3)) > 0) then
                        actual(4) = actual(3)
                        actual(3) = 0
                    end if
                end if
            end if
        end select
    end subroutine array_args

    ! ------------------------------------------------------------ arrays: rank
    !> Rank of expression n, known at compile time; 0 for a scalar.
    module recursive integer function rank_of(n) result(r)
        integer, value :: n
        integer :: id, i, k, rk
        r = 0
        if (n == 0) return
        select case (nodes(n)%kind)
        case (N_NAME)
            id = lookup(nodes(n)%name)
            if (id > 0) r = syms(id)%rank
            ! (A handle or CLASS(*) value component of a TARGET structure
            ! dummy, a pointer to the actual's, is a scalar: gen_expr takes
            ! its element.)
            if (id > 0) then
                if (syms(id)%ptr_scalar .and. syms(id)%target_dummy .and. &
                    (syms(id)%ptr_dt /= 0 .or. syms(id)%is_any)) r = 0
            end if
        case (N_UNARY)
            r = rank_of(nodes(n)%a)
        case (N_BINARY)
            r = conform_rank(rank_of(nodes(n)%a), rank_of(nodes(n)%b), n)
        case (N_ARRAY_CONS)
            r = 1
        case (N_COND)
            ! (Every alternative has the same rank; .NIL. has none.)
            r = 0
            do i = 2, nkids(n), 2
                if (nodes(kid(n, i))%kind == N_NAME .and. nodes(kid(n, i))%name == '$nil') cycle
                r = rank_of(kid(n, i))
                exit
            end do
            k = kid(n, nkids(n))
            if (nodes(k)%kind /= N_NAME .or. nodes(k)%name /= '$nil') then
                if (r == 0 .and. i > nkids(n)) r = rank_of(k)
            end if
        case (N_SUBSTR)
            r = rank_of(nodes(n)%a)
        case (N_COMPONENT)
            ! A structure that is a component, such as x%date for an array x.
            block
                type(sref_t) :: sr
                logical :: found
                call resolve(n, sr, found)
                if (found .and. sr%dt /= 0) r = struct_rank(sr)
            end block
        case (N_CALL)
            call ieee_resolve(n)
            if (nodes(n)%kind /= N_CALL) return
            id = lookup(nodes(n)%name)
            if (generic_intrinsic(n)) id = 0
            if (id > 0) then
                if (syms(id)%is_type) return
                if (syms(id)%proc > 0) then
                    r = user_call_rank(n, syms(id)%proc)
                    return
                end if
                if (syms(id)%rank == 0) return
                do i = 1, nkids(n)
                    k = kid(n, i)
                    if (nodes(k)%kind == N_RANGE) then
                        r = r + 1
                    else if (nodes(k)%kind /= N_KWARG) then
                        rk = rank_of(k)
                        if (rk > 1) call error_at(k, 'a vector subscript must be a rank-1 array')
                        r = r + rk
                    end if
                end do
            else
                r = intrinsic_rank(n)
            end if
        end select
    end function rank_of

    !> Whether call n is of an intrinsic function that a generic of the same
    !> name extends (a call that matched one of its specifics was rewritten).
    module logical function generic_intrinsic(n) result(yes)
        integer, value :: n
        integer :: id
        yes = .false.
        if (nodes(n)%kind /= N_CALL) return
        id = lookup(nodes(n)%name)
        if (id == 0) return
        if (syms(id)%gen == 0 .or. syms(id)%proc /= 0) return
        yes = index(STANDARD_FUNCTIONS, ' '//nodes(n)%name//' ') > 0
    end function generic_intrinsic

    module integer function conform_rank(r1, r2, n) result(r)
        integer, value :: r1, r2, n
        if (r1 > 0 .and. r2 > 0 .and. r1 /= r2) &
            call error_at(n, 'the operands are arrays of rank '//int_str(int(r1, kind=i8))//' and '// &
                          int_str(int(r2, kind=i8))//', which do not conform')
        r = max(r1, r2)
    end function conform_rank

    !> The rank of the result of intrinsic function reference n: for an
    !> elemental one, the largest rank of its arguments; for the others, by
    !> the rules of each.
    module recursive integer function intrinsic_rank(n) result(r)
        integer, value :: n
        integer :: actual(6), i, k, ra, rb
        character(:), allocatable :: name
        name = nodes(n)%name
        r = 0
        if (is_elemental(name)) then
            do i = 1, nkids(n)
                k = kid(n, i)
                if (nodes(k)%kind == N_KWARG) then
                    if (nodes(k)%name == 'kind') cycle
                    k = nodes(k)%a
                end if
                r = conform_rank(r, rank_of(k), n)
            end do
            return
        end if
        if (.not. is_array_intrinsic(name)) return
        call array_args(n, actual)
        select case (name)
        case ('lbound', 'ubound')
            if (actual(2) == 0) r = 1
        case ('shape')
            r = 1
        case ('sum', 'product', 'maxval', 'minval', 'count', 'any', 'all', 'norm2', 'iany', 'iall', 'iparity', &
              'parity')
            if (actual(2) /= 0) r = max(rank_of(actual(1)) - 1, 0)
        case ('maxloc', 'minloc')
            r = 1
            if (actual(2) /= 0) r = max(rank_of(actual(1)) - 1, 0)
        case ('matmul')
            ra = rank_of(actual(1))
            rb = rank_of(actual(2))
            if (ra < 1 .or. ra > 2 .or. rb < 1 .or. rb > 2 .or. (ra == 1 .and. rb == 1)) &
                call error_at(n, 'the arguments of MATMUL must be two matrices, or a matrix and a vector')
            r = ra + rb - 2
        case ('transpose')
            r = 2
        case ('reshape')
            r = static_size(actual(2))
        case ('pack')
            r = 1
        case ('unpack')
            r = rank_of(actual(2))
        case ('spread')
            r = rank_of(actual(1)) + 1
        case ('cshift', 'eoshift')
            r = rank_of(actual(1))
        case ('findloc')
            r = 1
            if (actual(3) /= 0) r = max(rank_of(actual(1)) - 1, 0)
        case ('transfer')
            ! A scalar for a scalar MOLD without SIZE, else rank 1.
            r = 0
            if (actual(3) /= 0 .or. rank_of(actual(2)) > 0) r = 1
        case ('$bessel_jn3', '$bessel_yn3')
            r = 1
        end select
    end function intrinsic_rank

    !> Number of elements of the SHAPE argument of RESHAPE, which must be
    !> known at compile time because it gives the rank of the result.
    module recursive integer function static_size(n) result(r)
        integer, value :: n
        integer :: i, id, actual(6)
        r = -1
        select case (nodes(n)%kind)
        case (N_ARRAY_CONS)
            r = nkids(n)
            do i = 1, nkids(n)
                if (nodes(kid(n, i))%kind == N_IMPLIED_DO) r = -1
                if (nodes(kid(n, i))%kind /= N_IMPLIED_DO) then
                    if (rank_of(kid(n, i)) /= 0) r = -1
                end if
            end do
        case (N_CALL)
            if (nodes(n)%name == 'shape' .and. lookup(nodes(n)%name) == 0) then
                call array_args(n, actual)
                r = rank_of(actual(1))
            end if
        case (N_NAME)
            id = lookup(nodes(n)%name)
            if (id > 0) then
                if (syms(id)%rank == 1 .and. prog%arrays(syms(id)%arr)%is_static) &
                    r = int(prog%arrays(syms(id)%arr)%ext(1))
                if (r < 0 .and. syms(id)%rank == 1) r = syms(id)%const_size
            end if
        end select
        if (r < 1 .or. r > MAX_RANK) &
            call error_at(n, 'the SHAPE argument of RESHAPE must have a size from 1 to 15 known at compile time')
    end function static_size

    !> An array-valued expression that is evaluated whole rather than element
    !> by element: a variable, section, constructor or transformational call.
    module logical function is_leaf(n)
        integer, value :: n
        select case (nodes(n)%kind)
        case (N_NAME, N_ARRAY_CONS, N_COND)
            is_leaf = .true.
        case (N_CALL)
            if (generic_intrinsic(n)) then
                is_leaf = .not. is_elemental(nodes(n)%name)
            else if (lookup(nodes(n)%name) > 0) then
                is_leaf = .true.
                if (syms(lookup(nodes(n)%name))%proc > 0) &
                    is_leaf = .not. procs(syms(lookup(nodes(n)%name))%proc)%elemental
            else
                is_leaf = .not. is_elemental(nodes(n)%name)
            end if
        case default
            is_leaf = .false.
        end select
    end function is_leaf

    ! ------------------------------------------------------------ arrays: element loops
    module subroutine push_leaf(a)
        integer, value :: a
        integer, allocatable :: tmp(:)
        if (nleaves == size(leaves)) then
            allocate (tmp(2*size(leaves)))
            tmp(1:nleaves) = leaves(1:nleaves)
            call move_alloc(tmp, leaves)
        end if
        nleaves = nleaves + 1
        leaves(nleaves) = a
    end subroutine push_leaf

    module subroutine record_prep(n, lid, what, v)
        integer, value :: n, lid, what
        type(val_t), intent(in) :: v
        call grow_prep()
        prep_loop(n) = lid
        prep_kind(n) = what
        prep_slot(n) = v%slot
        prep_ty(n) = v%ty
    end subroutine record_prep

    !> Evaluate, before element loop lid, everything in expression n that is
    !> not computed element by element.
    module recursive subroutine prepare(n, lid)
        integer, value :: n, lid
        type(val_t) :: v
        integer :: i, k
        logical :: user
        integer :: d
        if (rank_of(n) == 0) then
            ! (A scalar structure is passed as it is to the elemental procedure,
            ! and the intrinsic turns a BOZ literal constant into a constant.)
            if (is_struct(n, d)) return
            if (nodes(n)%kind == N_BOZ) return
            v = gen_expr(n)
            call record_prep(n, lid, 1, v)
            return
        end if
        if (nodes(n)%kind == N_COMPONENT) then
            if (is_struct(n, k)) then
                ! A structure component of an array of structures: one of its
                ! leaves gives the shape.
                block
                    type(sref_t) :: sr
                    logical :: found
                    call resolve(n, sr, found)
                    i = leaf_node(sr, 1)
                    v = gen_leaf(i)
                    call push_leaf(v%slot)
                end block
                return
            end if
        end if
        if (nodes(n)%kind == N_NAME .or. nodes(n)%kind == N_CALL) then
            k = lookup(nodes(n)%name)
            if (k > 0) then
                if (syms(k)%ty == TY_DT .and. syms(k)%proc == 0 .and. .not. syms(k)%is_type .and. &
                    syms(k)%rank > 0) then
                    ! An array of structures (or a section of one), passed element
                    ! by element to an elemental procedure: the same part of one
                    ! of its leaves gives the shape.
                    k = proxy_leaf(k)
                    if (nodes(n)%kind == N_NAME) then
                        call push_leaf(syms(k)%arr)
                    else
                        i = new_node(N_CALL, nodes(n)%line, nodes(n)%col)
                        nodes(i)%name = syms(k)%name
                        nodes(i)%kids = nodes(n)%kids
                        nodes(i)%nk = nodes(n)%nk
                        v = gen_leaf(i)
                        call push_leaf(v%slot)
                    end if
                    return
                end if
            end if
        end if
        if (is_leaf(n)) then
            v = gen_leaf(n)
            call record_prep(n, lid, 2, v)
            call push_leaf(v%slot)
            return
        end if
        select case (nodes(n)%kind)
        case (N_UNARY)
            call prepare(nodes(n)%a, lid)
        case (N_SUBSTR)
            ! a(:)(i:j): the substring of each element (its bounds are
            ! evaluated for each).
            call prepare(nodes(n)%a, lid)
        case (N_BINARY)
            call prepare(nodes(n)%a, lid)
            call prepare(nodes(n)%b, lid)
        case (N_CALL)
            ! An elemental intrinsic (whose keyword arguments are kinds) or an
            ! elemental function (whose keyword arguments are values).
            user = lookup(nodes(n)%name) > 0 .and. .not. generic_intrinsic(n)
            do i = 1, nkids(n)
                k = kid(n, i)
                if (user) call struct_cons_arg(n, i)
                k = kid(n, i)
                ! (An OPTIONAL dummy array, which may be absent, does not give
                ! the loop its shape when another argument is an array.)
                if (user) then
                    if (optional_array_arg(n, i)) cycle
                end if
                if (nodes(k)%kind /= N_KWARG) then
                    call prepare(k, lid)
                else if (user .or. nodes(k)%name /= 'kind') then
                    call prepare(nodes(k)%a, lid)
                end if
            end do
        end select
    contains
        !> Whether argument i of elemental call c is an OPTIONAL dummy array of
        !> the caller and another argument is an array.
        logical function optional_array_arg(c, i) result(yes)
            integer, value :: c, i
            integer :: a, id, j, b
            yes = .false.
            id = lookup(nodes(c)%name)
            if (id == 0) return
            if (syms(id)%proc <= 0) return
            if (.not. procs(syms(id)%proc)%elemental) return
            a = kid(c, i)
            if (nodes(a)%kind == N_KWARG) a = nodes(a)%a
            if (nodes(a)%kind /= N_NAME) return
            id = lookup(nodes(a)%name)
            if (id == 0) return
            if (syms(id)%pres == 0 .or. syms(id)%rank == 0) return
            do j = 1, nkids(c)
                if (j == i) cycle
                b = kid(c, j)
                if (nodes(b)%kind == N_KWARG) b = nodes(b)%a
                if (rank_of(b) > 0) yes = .true.
            end do
        end function optional_array_arg

        !> An array constructor of structures, or a function's array result of
        !> derived type, as argument i of elemental call c: assigned (before the
        !> element loop) to a hidden array of structures, the argument then.
        recursive subroutine struct_cons_arg(c, i)
            integer, value :: c, i
            integer :: a, kw, d, t, r, fid
            character(:), allocatable :: hn
            a = kid(c, i)
            kw = 0
            if (nodes(a)%kind == N_KWARG) then
                kw = a
                a = nodes(a)%a
            end if
            if (nodes(a)%kind == N_CALL) then
                fid = lookup(nodes(a)%name)
                if (fid == 0) return
                if (syms(fid)%proc == 0) return
                if (procs(syms(fid)%proc)%elemental .or. procs(syms(fid)%proc)%rty /= TY_DT) return
                if (rank_of(a) == 0) return
            else if (nodes(a)%kind /= N_ARRAY_CONS) then
                return
            end if
            if (.not. is_struct(a, d)) return
            hn = hidden_struct(d, 1)
            t = new_node(N_NAME, nodes(a)%line, nodes(a)%col)
            nodes(t)%name = hn
            call emit_assignment(t, a)
            r = new_node(N_NAME, nodes(a)%line, nodes(a)%col)
            nodes(r)%name = hn
            if (kw /= 0) then
                nodes(kw)%a = r
            else
                nodes(c)%kids(i) = r
            end if
        end subroutine struct_cons_arg
    end subroutine prepare

    !> Check at run time that the leaves above base all have one shape.
    module subroutine emit_conforms(base)
        integer, value :: base
        integer :: i, pc
        do i = base + 2, nleaves
            if (leaves(i) /= leaves(base + 1)) &
                pc = emit(OP_CONFORM, 0, leaves(base + 1), leaves(i), 0, 0, at_line, at_col)
        end do
    end subroutine emit_conforms

    module integer function new_temp_array(rank, ty) result(t)
        integer, value :: rank, ty
        t = new_array('', rank)
        if (ty /= TY_NONE) call set_array_type(t, ty)
    end function new_temp_array

    module subroutine set_array_type(t, ty)
        integer, value :: t, ty
        prog%arrays(t)%bank = bank_of(ty)
        prog%arrays(t)%kind = kind_of(ty)
        ! (COMPLEX(16): CHARACTER elements of its 32 bytes.)
        if (ty == TY_C16) prog%arrays(t)%clen = 32
    end subroutine set_array_type

    !> Start a loop over the elements of array src. Nodes prepared for loop lid
    !> become visible to gen_expr; cur_idx is the 0-based element index.
    module subroutine loop_open(src, lid, lp)
        integer, value :: src, lid
        type(loop_t), intent(out) :: lp
        lp%idx = new_slot(BANK_INT, '', .false.)
        lp%cnt = new_slot(BANK_INT, '', .false.)
        lp%init = emit(OP_ALOOP_INIT, lp%idx, src, lp%cnt, 0, 0, at_line, at_col)
        lp%body = prog%nc + 1
        lp%saved_loop = cur_loop
        lp%saved_idx = cur_idx
        cur_loop = lid
        cur_idx = lp%idx
    end subroutine loop_open

    module subroutine loop_close(lp)
        type(loop_t), intent(in) :: lp
        integer :: pc
        pc = emit(OP_ALOOP_NEXT, lp%body, lp%idx, lp%cnt, 0, 0, at_line, at_col)
        call patch_target(lp%init, prog%nc + 1)
        cur_loop = lp%saved_loop
        cur_idx = lp%saved_idx
    end subroutine loop_close

    module integer function mov_op(ty)
        integer, value :: ty
        select case (bank_of(ty))
        case (BANK_INT); mov_op = OP_MOVI
        case (BANK_REAL); mov_op = OP_MOVR
        case (BANK_COMPLEX); mov_op = OP_MOVZ
        case (BANK_CHAR); mov_op = OP_CMOV
        case default; mov_op = OP_MOVL
        end select
    end function mov_op

    module function logical_const(value) result(v)
        logical, intent(in) :: value
        type(val_t) :: v
        v%ty = TY_L
        v%slot = new_slot(BANK_LOGICAL, '', .true., lval=value)
    end function logical_const

    module subroutine check_assignable(vty, ty, name)
        integer, value :: vty, ty
        character(*), intent(in) :: name
        if ((ty == TY_STR) .neqv. (vty == TY_STR)) &
            call error('cannot assign a '//type_name(vty)//' value to '//type_name(ty)//' "'//name//'"')
        if ((is_logical(ty)) .neqv. (is_logical(vty))) &
            call error('cannot assign a '//type_name(vty)//' value to '//type_name(ty)//' "'//name//'"')
    end subroutine check_assignable

    ! ------------------------------------------------------------ arrays: values
    !> Evaluate array expression n into an array (a variable's own storage when
    !> n is a whole variable) and return its number in slot. A wanted type other
    !> than TY_NONE converts the elements.
    module recursive function gen_array(n, want) result(av)
        integer, value :: n, want
        type(val_t) :: av
        integer :: saved_loop, saved_idx
        saved_loop = cur_loop
        saved_idx = cur_idx
        cur_loop = 0
        if (rank_of(n) == 0) call error_at(n, 'internal error: scalar where an array was expected')
        if (is_leaf(n)) then
            av = gen_leaf(n)
        else
            av = gen_elemental(n)
        end if
        call locate(n)
        if (want /= TY_NONE .and. av%ty /= want) av = convert_array(av, want)
        cur_loop = saved_loop
        cur_idx = saved_idx
    end function gen_array

    module recursive function gen_leaf(n) result(av)
        integer, value :: n
        type(val_t) :: av
        integer :: id
        select case (nodes(n)%kind)
        case (N_NAME)
            id = named(n)
            av = val_t(syms(id)%arr, syms(id)%ty)
        case (N_ARRAY_CONS)
            av = gen_constructor(n)
        case (N_COND)
            av = gen_conditional_array(n)
        case default
            id = lookup(nodes(n)%name)
            if (generic_intrinsic(n)) id = 0
            if (id > 0) then
                if (syms(id)%proc > 0) then
                    av = gen_user_call(n, syms(id)%proc)
                else
                    av = gen_section_value(n, named(n))
                end if
            else
                if (.not. is_array_intrinsic(nodes(n)%name)) then
                    if (index(STANDARD_FUNCTIONS, ' '//nodes(n)%name//' ') > 0) &
                        call error_at(n, 'the intrinsic function "'//nodes(n)%name//'" is not supported yet')
                    call error_at(n, 'unknown function "'//nodes(n)%name//'"')
                end if
                av = gen_array_intrinsic_array(n)
            end if
        end select
    end function gen_leaf

    !> An elemental expression, computed element by element into a temporary.
    module recursive function gen_elemental(n) result(av)
        integer, value :: n
        type(val_t) :: av
        integer :: lid, base, t, pc, first
        type(loop_t) :: lp
        type(val_t) :: v
        nloops = nloops + 1
        lid = nloops
        base = nleaves
        call prepare(n, lid)
        call locate(n)
        if (nleaves == base) call error('internal error: array expression without array operands')
        call emit_conforms(base)
        first = leaves(base + 1)
        t = new_temp_array(rank_of(n), TY_NONE)
        pc = emit(OP_SHAPE_LIKE, t, first, 0, 0, 0, at_line, at_col)
        call loop_open(first, lid, lp)
        v = gen_expr(n)
        call locate(n)
        pc = emit(OP_ASTORE, 0, t, cur_idx, v%slot, 0, at_line, at_col)
        call loop_close(lp)
        call set_array_type(t, v%ty)
        nleaves = base
        av = val_t(t, v%ty)
    end function gen_elemental

    module recursive function convert_array(av, want) result(r)
        type(val_t), intent(in) :: av
        integer, value :: want
        type(val_t) :: r, x, y
        integer :: t, pc
        type(loop_t) :: lp
        if ((is_logical(av%ty)) .neqv. (is_logical(want))) &
            call error('cannot convert a '//type_name(av%ty)//' array to '//type_name(want))
        t = new_temp_array(prog%arrays(av%slot)%rank, want)
        pc = emit(OP_SHAPE_LIKE, t, av%slot, 0, 0, 0, at_line, at_col)
        call loop_open(av%slot, 0, lp)
        x = temp(av%ty)
        pc = emit(OP_ALOAD, x%slot, av%slot, cur_idx, 0, 0, at_line, at_col)
        y = convert(x, want)
        pc = emit(OP_ASTORE, 0, t, cur_idx, y%slot, 0, at_line, at_col)
        call loop_close(lp)
        r = val_t(t, want)
    end function convert_array

    ! ------------------------------------------------------------ arrays: assignment
    !> Assign expression rhs to the whole array arr. A scalar is broadcast. An
    !> allocatable array takes the shape of an array value, allocating or
    !> reallocating as needed.
    module recursive subroutine assign_whole_array(arr, ty, rank, is_alloc, rhs, name)
        integer, value :: arr, ty, rank, rhs
        logical, intent(in) :: is_alloc
        character(*), intent(in) :: name
        integer :: r, pc, lid, base, first, saved_loop, saved_idx
        type(val_t) :: v
        type(loop_t) :: lp
        r = rank_of(rhs)
        call locate(rhs)
        if (r == 0) then
            v = gen_expr(rhs)
            call locate(rhs)
            call check_assignable(v%ty, ty, name)
            v = convert(v, ty)
            pc = emit(OP_AFILL, 0, arr, v%slot, 0, 0, at_line, at_col)
            return
        end if
        if (r /= rank) call error('cannot assign an array of rank '//int_str(int(r, kind=i8))//' to "'//name// &
                                  '", which has rank '//int_str(int(rank, kind=i8)))
        saved_loop = cur_loop
        saved_idx = cur_idx
        cur_loop = 0
        nloops = nloops + 1
        lid = nloops
        base = nleaves
        call prepare(rhs, lid)
        call locate(rhs)
        call emit_conforms(base)
        first = leaves(base + 1)
        if (is_alloc) then
            pc = emit(OP_REALLOC_LIKE, arr, first, 0, 0, merge(1, 0, nodes(rhs)%kind == N_NAME), at_line, at_col)
        else if (first /= arr) then
            pc = emit(OP_CONFORM, 0, arr, first, 0, 0, at_line, at_col)
        end if
        call loop_open(first, lid, lp)
        v = gen_expr(rhs)
        call locate(rhs)
        call check_assignable(v%ty, ty, name)
        v = convert(v, ty)
        pc = emit(OP_ASTORE, 0, arr, cur_idx, v%slot, 0, at_line, at_col)
        call loop_close(lp)
        nleaves = base
        cur_loop = saved_loop
        cur_idx = saved_idx
    end subroutine assign_whole_array

    !> CHARACTER value v, to be stored in an element of array variable id: for
    !> one of deferred length, padded or cut to the length of its elements.
    module function fit_to_array(v, id) result(r)
        type(val_t), intent(in) :: v
        integer, value :: id
        type(val_t) :: r
        integer :: n, pc
        r = v
        if (.not. fitted_elements(id)) return
        n = new_slot(BANK_INT, '', .false.)
        pc = emit(OP_ALEN, n, syms(id)%arr, 0, 0, 0, at_line, at_col)
        r = temp(TY_STR)
        pc = emit(OP_CFUNC, r%slot, v%slot, n, CF_FIT, 0, at_line, at_col)
    end function fit_to_array

    !> Whether array variable id is CHARACTER of deferred length, its elements
    !> all of one length, which a value assigned to one of them is fitted to.
    module logical function fitted_elements(id) result(yes)
        integer, value :: id
        yes = .false.
        if (syms(id)%ty /= TY_STR .or. syms(id)%rank == 0 .or. syms(id)%arr <= 0) return
        if (prog%arrays(syms(id)%arr)%clen >= 0 .or. syms(id)%own_lengths) return
        yes = .true.
    end function fitted_elements

    module recursive subroutine store_element(t, id, rhs)
        integer, value :: t, id, rhs
        integer :: idx, pc
        type(val_t) :: v
        if (rank_of(rhs) > 0) call error('cannot assign an array to an element of "'//syms(id)%name//'"')
        v = gen_expr(rhs)
        call locate(t)
        call check_assignable(v%ty, syms(id)%ty, syms(id)%name)
        if (copy_undefined .and. v%ty == syms(id)%ty .and. nodes(rhs)%kind == N_NAME) then
            ! (A copy for a CLASS dummy: the value and whether it is defined.)
            idx = gen_index(t, id)
            pc = emit(OP_ASTOREX, 0, syms(id)%arr, idx, v%slot, 0, at_line, at_col)
            return
        end if
        v = convert(v, syms(id)%ty)
        v = fit_to_array(v, id)
        idx = gen_index(t, id)
        pc = emit(OP_ASTORE, 0, syms(id)%arr, idx, v%slot, 0, at_line, at_col)
    end subroutine store_element

    !> Assignment of rhs to section t of array variable id: a scalar fills
    !> every element; an array, of the section's rank, is copied in (through a
    !> temporary when it is the variable itself).
    module recursive subroutine store_section(t, id, rhs)
        integer, value :: t, id, rhs
        integer :: rt, rr, pc, c
        type(val_t) :: v
        type(subs_t) :: ss
        rt = rank_of(t)
        rr = rank_of(rhs)
        if (rr == 0) then
            v = gen_expr(rhs)
            call locate(t)
            call check_assignable(v%ty, syms(id)%ty, syms(id)%name)
            v = convert(v, syms(id)%ty)
            v = fit_to_array(v, id)
            ss = eval_subscripts(t, id)
            call emit_section(syms(id)%arr, ss)
            pc = emit(OP_SEC_SET, 0, 0, v%slot, 0, 0, at_line, at_col)
            return
        end if
        call locate(t)
        if (rr /= rt) call error('cannot assign an array of rank '//int_str(int(rr, kind=i8))// &
                                 ' to a section of rank '//int_str(int(rt, kind=i8)))
        c = copy_source(rhs, id)
        if (c /= 0 .and. c /= syms(id)%arr) then
            ss = eval_subscripts(t, id)
            call emit_section(syms(id)%arr, ss)
            ! (k = 1: the elements copied take their defined flags with them.)
            pc = emit(OP_SEC_SET, 0, c, 0, merge(1, 0, fitted_elements(id)), 1, at_line, at_col)
            return
        end if
        v = gen_array(rhs, TY_NONE)
        call locate(t)
        call check_assignable(v%ty, syms(id)%ty, syms(id)%name)
        if (v%ty /= syms(id)%ty) v = convert_array(v, syms(id)%ty)
        if (v%slot == syms(id)%arr) then
            ! x(...) = x: copy first, since the section overlaps the value.
            c = new_temp_array(rr, v%ty)
            pc = emit(OP_ACOPY, c, v%slot, 0, 0, 0, at_line, at_col)
            v%slot = c
        end if
        ss = eval_subscripts(t, id)
        call emit_section(syms(id)%arr, ss)
        ! (c = 1: elements of a deferred-length array take its length.)
        pc = emit(OP_SEC_SET, 0, v%slot, 0, merge(1, 0, fitted_elements(id)), 0, at_line, at_col)
    end subroutine store_section

    !> For an assignment to variable dest whose expression only names an
    !> array, or a section of one, of dest's type: the array holding its
    !> value with the defined flag of each element (the array itself, or a
    !> copy of the section), else 0. Such an assignment copies elements that
    !> are not defined without an error, which comes when one is used, as
    !> valgrind reports a copy of uninitialized memory only where it matters.
    !> The standard forbids the reference (F2018 19.6.6), but gfortran and ifx
    !> do not check it, and programs copy partly filled arrays whose elements
    !> not set are never used (Burkardt's linpack_bench: ALU(1:lda,1:n) =
    !> A(1:lda,1:n), row lda never set). Not for the result of the function
    !> being compiled, which is used as soon as it returns (the error stays
    !> where the value not defined is read), nor for a deferred-length
    !> CHARACTER array.
    module recursive integer function copy_source(rhs, dest) result(src)
        integer, value :: rhs, dest
        integer :: id, pc, ty
        type(subs_t) :: ss
        src = 0
        if (own_result(dest)) return
        ty = syms(dest)%ty
        ! (Not a deferred-length CHARACTER variable, which takes the value's
        ! length when it is assigned whole.)
        if (ty == TY_STR .and. syms(dest)%arr > 0) then
            if (prog%arrays(syms(dest)%arr)%clen < 0 .or. syms(dest)%own_lengths) return
        end if
        if (nodes(rhs)%kind /= N_NAME .and. nodes(rhs)%kind /= N_CALL) return
        if (nodes(rhs)%kind == N_CALL .and. nodes(rhs)%ival /= 0) return
        id = lookup(nodes(rhs)%name)
        if (id <= 0) return
        if (syms(id)%proc > 0 .or. syms(id)%rank == 0 .or. syms(id)%arr <= 0) return
        if (syms(id)%is_param) return
        ! (Of another type: numeric to numeric or LOGICAL to LOGICAL,
        ! converted keeping the defined flags.)
        if (syms(id)%ty /= ty) then
            if (.not. ((is_numeric(syms(id)%ty) .and. is_numeric(ty)) .or. &
                       (is_logical(syms(id)%ty) .and. is_logical(ty)))) return
        end if
        if (rank_of(rhs) /= syms(id)%rank .and. nodes(rhs)%kind == N_NAME) return
        if (nodes(rhs)%kind == N_NAME) then
            src = syms(id)%arr
        else
            if (rank_of(rhs) == 0) return
            ss = eval_subscripts(rhs, id)
            src = new_temp_array(rank_of(rhs), syms(id)%ty)
            call emit_section(syms(id)%arr, ss)
            pc = emit(OP_SEC_GETX, src, 0, 0, 0, 0, at_line, at_col)
        end if
        if (syms(id)%ty /= ty) src = convert_keeping(src, syms(id)%ty, ty)
    end function copy_source

    !> Array av of type from converted to type want, each element with its
    !> defined flag: an element not defined is not converted, and stays not
    !> defined (see copy_source).
    module integer function convert_keeping(av, from, want) result(t)
        integer, value :: av, from, want
        integer :: pc, skip
        type(val_t) :: x, y
        type(loop_t) :: lp
        t = new_temp_array(prog%arrays(av)%rank, want)
        pc = emit(OP_SHAPE_LIKE, t, av, 0, 0, 1, at_line, at_col)
        call loop_open(av, 0, lp)
        x = temp(from)
        pc = emit(OP_ALOADX, x%slot, av, cur_idx, 0, 0, at_line, at_col)
        skip = emit(OP_SKIP_UNDEF, 0, x%slot, bank_of(from), 0, 0, at_line, at_col)
        y = convert(x, want)
        ! (Not defined: y marked so, and stored as such.)
        prog%d(skip) = y%slot
        prog%k(skip) = bank_of(want)
        pc = emit(OP_ASTOREX, 0, t, cur_idx, y%slot, 0, at_line, at_col)
        call patch_target(skip, pc)
        call loop_close(lp)
    end function convert_keeping

    !> Whether variable id is the result of the function being compiled.
    module logical function own_result(id) result(yes)
        integer, value :: id
        yes = .false.
        if (cur_proc <= 0) return
        if (.not. allocated(procs(cur_proc)%rname)) return
        yes = procs(cur_proc)%rname /= '' .and. syms(id)%name == procs(cur_proc)%rname
    end function own_result

    !> Whole array variable id = array src, each element
    !> with its defined flag (see copy_source).
    module subroutine store_copy(id, src)
        integer, value :: id, src
        integer :: dm, pc
        type(subs_t) :: ss
        ss%nd = syms(id)%rank
        do dm = 1, ss%nd
            ss%kind(dm) = 2
        end do
        call emit_section(syms(id)%arr, ss)
        pc = emit(OP_SEC_SET, 0, src, 0, merge(1, 0, fitted_elements(id)), 1, at_line, at_col)
    end subroutine store_copy

    ! ------------------------------------------------------------ arrays: subscripts
    !> The subscripts of array reference n of variable id evaluated: each a
    !> scalar, a triplet or a vector subscript (see subs_t).
    module recursive function eval_subscripts(n, id) result(ss)
        integer, value :: n, id
        type(subs_t) :: ss
        integer :: dm, k
        type(val_t) :: v
        call check_subscript_count(n, id)
        ss%nd = nkids(n)
        do dm = 1, ss%nd
            k = kid(n, dm)
            call locate(k)
            select case (nodes(k)%kind)
            case (N_KWARG)
                call error('keyword arguments are not valid as array subscripts')
            case (N_RANGE)
                ss%kind(dm) = 2
                ss%s1(dm) = optional_subscript(nodes(k)%a)
                ss%s2(dm) = optional_subscript(nodes(k)%b)
                ss%s3(dm) = optional_subscript(nodes(k)%c)
            case default
                if (rank_of(k) == 0) then
                    ss%kind(dm) = 1
                    ss%s1(dm) = int_subscript(k)
                else
                    v = gen_array(k, TY_NONE)
                    call locate(k)
                    if (.not. is_int(v%ty)) call error('a vector subscript must be INTEGER, not '//type_name(v%ty))
                    ss%kind(dm) = 3
                    ss%s1(dm) = v%slot
                end if
            end select
        end do
        call locate(n)
    end function eval_subscripts

    module subroutine check_subscript_count(n, id)
        integer, value :: n, id
        if (nkids(n) /= syms(id)%rank) &
            call error_at(n, 'array "'//syms(id)%name//'" has rank '//int_str(int(syms(id)%rank, kind=i8))// &
                          ', but '//int_str(int(nkids(n), kind=i8))//trim(merge(' subscript is given  ', &
                          ' subscripts are given', nkids(n) == 1)))
    end subroutine check_subscript_count

    module recursive integer function optional_subscript(n) result(slot)
        integer, value :: n
        slot = 0
        if (n /= 0) slot = int_subscript(n)
    end function optional_subscript

    module recursive integer function int_subscript(n) result(slot)
        integer, value :: n
        type(val_t) :: v
        v = gen_expr(n)
        if (.not. is_int(v%ty)) call error_at(n, 'array subscripts must be INTEGER, not '//type_name(v%ty))
        slot = v%slot
    end function int_subscript

    module subroutine emit_section(arr, ss)
        integer, value :: arr
        type(subs_t), intent(in) :: ss
        integer :: dm, pc
        pc = emit(OP_SEC_BEGIN, 0, arr, 0, 0, 0, at_line, at_col)
        do dm = 1, ss%nd
            select case (ss%kind(dm))
            case (1); pc = emit(OP_SEC_SCALAR, 0, dm, ss%s1(dm), 0, 0, at_line, at_col)
            case (2); pc = emit(OP_SEC_RANGE, ss%s3(dm), dm, ss%s1(dm), ss%s2(dm), 0, at_line, at_col)
            case default; pc = emit(OP_SEC_VECTOR, 0, dm, ss%s1(dm), 0, 0, at_line, at_col)
            end select
        end do
    end subroutine emit_section

    module recursive function gen_section_value(n, id) result(av)
        integer, value :: n, id
        type(val_t) :: av
        integer :: t, pc
        type(subs_t) :: ss
        ss = eval_subscripts(n, id)
        t = new_temp_array(rank_of(n), syms(id)%ty)
        call emit_section(syms(id)%arr, ss)
        pc = emit(OP_SEC_GET, t, 0, 0, 0, 0, at_line, at_col)
        av = val_t(t, syms(id)%ty)
    end function gen_section_value

    !> Linear index slot of the element n (all subscripts scalar) of array id.
    module recursive integer function gen_index(n, id) result(idx)
        integer, value :: n, id
        integer :: dm, s, pc
        call check_subscript_count(n, id)
        idx = new_slot(BANK_INT, '', .false.)
        do dm = 1, nkids(n)
            s = int_subscript(kid(n, dm))
            call locate(n)
            pc = emit(OP_SUBSCRIPT, idx, syms(id)%arr, s, dm, 0, at_line, at_col)
        end do
    end function gen_index

    module recursive function gen_element(n, id) result(v)
        integer, value :: n, id
        type(val_t) :: v
        integer :: idx, pc
        idx = gen_index(n, id)
        v = temp(syms(id)%ty)
        pc = emit(OP_ALOAD, v%slot, syms(id)%arr, idx, 0, 0, at_line, at_col)
    end function gen_element

    ! ------------------------------------------------------------ arrays: constructors
    module integer function base_type(base, kexpr) result(ty)
        integer, value :: base, kexpr
        integer :: k
        k = merge(8, 4, base == BASE_DOUBLE .or. base == BASE_DCOMPLEX)
        if (base == BASE_CHARACTER) k = 1
        if (kexpr /= 0) k = int(const_int(kexpr))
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
    end function base_type

    !> Array constructor n, [ ... ] or (/ ... /), into a new temporary array:
    !> its type from the type-spec or the first item, the items in order
    !> (cons_items), with [character(len=n) :: ...] fitting each to length n.
    module recursive function gen_constructor(n) result(av)
        integer, value :: n
        type(val_t) :: av
        integer :: t, ty, pc
        integer(i8) :: k8
        logical :: typed, run_len
        type(val_t) :: lv
        t = new_temp_array(1, TY_NONE)
        ty = TY_NONE
        typed = nodes(n)%op /= 0
        if (nodes(n)%op == BASE_DERIVED) then
            ty = enum_decl_type(nodes(n)%name)
            if (ty == 0) call error_at(n, 'an array constructor with a derived type-spec, ['//nodes(n)%name// &
                                       ' :: ...], is not supported yet')
        else if (typed) then
            ty = base_type(nodes(n)%op, nodes(n)%a)
        end if
        if (typed .and. ty == TY_STR) then
            ! [character(len=n) :: ...]: elements padded or truncated to n.
            prog%arrays(t)%clen = 1
            ! (A length that is not a constant, as len(v): set at run time.)
            run_len = .false.
            if (nodes(n)%b /= 0) run_len = .not. is_const_scalar(nodes(n)%b)
            if (run_len) then
                lv = gen_expr(nodes(n)%b)
                call locate(n)
                if (.not. is_int(lv%ty)) call error('a CHARACTER length must be INTEGER')
            else if (nodes(n)%b /= 0) then
                ! (const_int first: it may make arrays, moving prog%arrays.)
                k8 = const_int(nodes(n)%b)
                prog%arrays(t)%clen = int(max(k8, 0_i8))
            end if
        else
            run_len = .false.
        end if
        call locate(n)
        pc = emit(OP_ACON_BEGIN, t, 0, 0, 0, 0, at_line, at_col)
        if (run_len) pc = emit(OP_ACLEN, t, lv%slot, 0, 0, 0, at_line, at_col)
        call cons_items(n, t, ty, typed)
        call locate(n)
        pc = emit(OP_ACON_END, t, 0, 0, 0, 0, at_line, at_col)
        call set_array_type(t, ty)
        av = val_t(t, ty)
    end function gen_constructor

    !> The items of array constructor parent (or of an implied DO in it) added
    !> to temporary t: scalars pushed, arrays appended, implied DOs as loops;
    !> ty is the element type (set by the first item unless typed).
    module recursive subroutine cons_items(parent, t, ty, typed)
        integer, value :: parent, t
        integer, intent(inout) :: ty
        logical, intent(in) :: typed
        integer :: i, item, pc
        type(val_t) :: v
        do i = 1, nkids(parent)
            item = kid(parent, i)
            if (nodes(item)%kind == N_IMPLIED_DO) then
                call gen_implied_do(item, 2, t, ty, typed)
            else if (rank_of(item) == 0) then
                if (typed) item = boz_as(item, ty)
                v = gen_expr(item)
                call locate(item)
                call item_type(v%ty)
                if (typed) v = convert(v, ty)
                pc = emit(OP_ACON_PUSH, t, v%slot, 0, 0, 0, at_line, at_col)
            else
                v = gen_array(item, TY_NONE)
                call locate(item)
                call item_type(v%ty)
                if (typed .and. v%ty /= ty) v = convert_array(v, ty)
                pc = emit(OP_ACON_APPEND, t, v%slot, 0, 0, 0, at_line, at_col)
            end if
        end do
    contains
        subroutine item_type(xt)
            integer, value :: xt
            if (typed) then
                if ((is_logical(xt)) .neqv. (is_logical(ty))) &
                    call error('a '//type_name(xt)//' item cannot be in a '//type_name(ty)//' array constructor')
            else if (ty == TY_NONE) then
                ty = xt
            else if (xt /= ty) then
                call error('the items of an array constructor must have the same type and kind, not '// &
                           type_name(ty)//' and '//type_name(xt)//'; give a type, as in [real(8) :: ...]')
            end if
        end subroutine item_type
    end subroutine cons_items

    !> Implied-DO in an output list (mode 1) or in array constructor t (mode 2).
    !> In an output list the DO variable is the program's variable; in a
    !> constructor it is a new variable whose scope is the implied-DO.
    module recursive subroutine gen_implied_do(n, mode, t, ty, typed)
        integer, value :: n, mode, t
        integer, intent(inout) :: ty
        logical, intent(in) :: typed
        integer :: var, vty, id, k, pc, test, body, next, saved_scope, slot
        type(val_t) :: start, finish, step, trips, zero
        character(:), allocatable :: vname
        logical :: held
        held = .false.
        var = nodes(n)%a
        vname = nodes(var)%name
        call locate(var)
        id = 0
        if (mode == 1 .or. mode == 3) then
            id = variable(vname)
            vty = syms(id)%ty
            if (syms(id)%is_param) call error('PARAMETER "'//vname//'" cannot be an implied-DO variable')
            if (syms(id)%active_do) call error('"'//vname//'" is already the variable of an enclosing DO')
            call check_not_intent_in(id)
        else
            id = lookup(vname)
            if (id > 0) then
                vty = syms(id)%ty
                if (syms(id)%is_param) call error('PARAMETER "'//vname//'" cannot be an implied-DO variable')
            else
                if (scopes(cur_scope)%implicit_none) call error('undeclared variable "'//vname//'"'//implicit_hint())
                vty = implicit_type(vname)
            end if
        end if
        if (id > 0) then
            ! (A scalar held as a pointer to an element, by EQUIVALENCE or a
            ! sequenced COMMON block: counted in a temporary, stored into it.)
            held = syms(id)%ptr_scalar .and. (syms(id)%in_equiv .or. syms(id)%seq_blk > 0) .and. mode /= 2
            if (syms(id)%rank > 0 .and. .not. held) call error('the implied-DO variable must be a scalar')
        end if
        if (.not. is_int(vty)) call error('the implied-DO variable must be INTEGER, not '//type_name(vty))
        k = kind_of(vty)
        start = numeric_operand(nodes(n)%b, 'implied-DO start')
        start = convert(start, vty)
        finish = numeric_operand(nodes(n)%c, 'implied-DO end')
        finish = convert(finish, vty)
        if (nodes(n)%d /= 0) then
            step = numeric_operand(nodes(n)%d, 'implied-DO step')
            step = convert(step, vty)
        else
            step = constant_int(1_i8, vty)
        end if
        call locate(n)
        trips = temp(TY_I8)
        pc = emit(OP_DO_TRIP, trips%slot, start%slot, finish%slot, step%slot, k, at_line, at_col)
        saved_scope = cur_scope
        if (mode == 2) then
            cur_scope = push_scope(cur_scope)
            id = add_symbol(vname, vty, new_slot(BANK_INT, vname, .false.), .false.)
            syms(id)%is_implied = .true.
        end if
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
        syms(id)%active_do = .true.
        if (mode == 1) then
            call print_items(n)
        else if (mode == 3) then
            call read_items(n)
        else
            call cons_items(n, t, ty, typed)
        end if
        syms(id)%active_do = .false.
        call locate(n)
        next = emit(OP_DO_NEXT, body, trips%slot, slot, step%slot, k, at_line, at_col)
        call patch_target(test, prog%nc + 1)
        if (held) pc = emit(OP_ASTOREX, 0, syms(id)%arr, zero%slot, slot, 0, at_line, at_col)
        cur_scope = saved_scope
    end subroutine gen_implied_do

    ! ------------------------------------------------------------ arrays: ALLOCATE
    !> ALLOCATE or DEALLOCATE statement s: STAT=, ERRMSG=, SOURCE= and MOLD=,
    !> a type-spec, and each object, of whatever kind (array or scalar,
    !> ALLOCATABLE or POINTER, intrinsic or derived type, CLASS, deferred-length
    !> CHARACTER, a component). Derived-type objects are allocated leaf by
    !> leaf, CLASS ones in their type's heap; finalization comes first where
    !> the type needs it.
    module recursive subroutine gen_allocate(s)
        integer, value :: s
        integer :: i, k, stat, id, dm, spec, pc, sid, source, adt, sdt2, hsrc, hdt2, jskip, mold, spec_ty, errmsg
        integer :: stat_ty, lo_node, oid, iv, top, jexit
        logical :: fpoly
        character(:), allocatable :: onm
        type(val_t) :: lo, hi, clen
        stat = 0
        source = 0
        mold = 0
        errmsg = 0
        stat_ty = TY_I4
        spec_ty = TY_NONE
        if (nodes(s)%kind == N_ALLOCATE .and. nodes(s)%op /= 0) spec_ty = typed_spec()
        do i = 1, nkids(s)
            k = kid(s, i)
            if (nodes(k)%kind /= N_KWARG) cycle
            call locate(k)
            select case (nodes(k)%name)
            case ('stat')
                if (nodes(nodes(k)%a)%kind /= N_NAME) call error('STAT= needs an INTEGER variable')
                sid = variable(nodes(nodes(k)%a)%name)
                if (syms(sid)%rank > 0 .or. .not. is_int(syms(sid)%ty) .or. syms(sid)%is_param .or. &
                    syms(sid)%intent_in .or. syms(sid)%proc > 0) &
                    call error('STAT= needs an INTEGER variable')
                call check_not_intent_in(sid, association=.true.)
                stat = syms(sid)%slot
                stat_ty = syms(sid)%ty
            case ('source')
                if (nodes(s)%kind /= N_ALLOCATE) call error('SOURCE= is only for ALLOCATE')
                source = nodes(k)%a
            case ('mold')
                if (nodes(s)%kind /= N_ALLOCATE) call error('MOLD= is only for ALLOCATE')
                mold = nodes(k)%a
            case ('errmsg')
                errmsg = nodes(k)%a
                if (arg_type(errmsg) /= TY_STR .or. rank_of(errmsg) > 0) &
                    call error('ERRMSG= needs a CHARACTER variable')
                call locate(k)
            case default
                call error('unknown option '//upper(nodes(k)%name)//'=')
            end select
        end do
        do i = 1, nkids(s)
            k = kid(s, i)
            if (nodes(k)%kind == N_KWARG) cycle
            call locate(k)
            if (mold /= 0 .and. (nodes(k)%kind == N_NAME .or. nodes(k)%kind == N_CALL)) then
                id = lookup(nodes(k)%name)
                if (id > 0) then
                    ! (A column of a heap, $heap#t%c, is a scalar component
                    ! of the object its subscript designates.)
                    if (syms(id)%is_class .and. syms(id)%rank > 0 .and. syms(id)%name(1:1) /= '$') &
                        call error('MOLD= for a CLASS array is not supported yet')
                    if ((syms(id)%ty == TY_DT .or. syms(id)%ptr_dt /= 0) .and. .not. syms(id)%is_class) then
                        ! TYPE(t): MOLD gives only the shape (its type must
                        ! be t's); the object is default-initialized, as by
                        ! a plain ALLOCATE.
                        if (.not. same_struct_type(id, mold)) &
                            call error('MOLD= must have the type of the object allocated')
                        if (nodes(k)%kind == N_NAME .and. syms(id)%rank > 0) then
                            if (rank_of(mold) /= syms(id)%rank) &
                                call error('MOLD= must have the rank of the array allocated')
                            call set_kid(s, i, bounds_from(k, mold, syms(id)%rank))
                        end if
                        k = kid(s, i)
                    end if
                end if
            end if
            if (nodes(k)%kind == N_NAME .and. nodes(s)%kind == N_DEALLOCATE .and. nfinals_total > 0) then
                ! An allocatable array of structures is finalized first.
                id = lookup(nodes(k)%name)
                if (id > 0) then
                    if (syms(id)%ty == TY_DT .and. syms(id)%rank > 0) then
                        if (fin_static(syms(id)%dt)) call finalize_entity(nodes(k)%name)
                    end if
                end if
            end if
            if (nodes(k)%kind == N_NAME .or. nodes(k)%kind == N_CALL) then
                id = lookup(nodes(k)%name)
                if (id > 0) then
                    if (is_class_array(id)) then
                        call class_array_alloc(k, id)
                        if (stat /= 0) then
                            lo = constant_int(0_i8, TY_I4)
                            pc = emit(OP_MOVI, stat, lo%slot, 0, 0, 0, at_line, at_col)
                        end if
                        cycle
                    end if
                end if
            end if
            if (nodes(s)%kind == N_ALLOCATE .and. any_array_sym(k) > 0 .and. nodes(s)%ival /= -9) then
                ! An ALLOCATABLE CLASS(*) array: its type first (then its
                ! storage, by an ALLOCATE marked ival = -9).
                call alloc_any_array(k, any_array_sym(k))
                call stat_zero()
                cycle
            end if
            if (is_any_node(k)) then
                if (nodes(s)%kind == N_ALLOCATE) then
                    if (source == 0 .and. nodes(s)%name == '') &
                        call error('ALLOCATE of CLASS(*) "'//nodes(k)%name//'" needs a type or SOURCE=')
                    ! (A pointer's old target is not freed: other pointers may
                    ! point to it.)
                    if (source /= 0) then
                        call any_store(k, source, any_pointer(k))
                    else
                        ! ALLOCATE (t :: x): a new object of t, with its default values.
                        adt = find_type(nodes(s)%name)
                        spec = new_node(N_CALL, nodes(k)%line, nodes(k)%col)
                        nodes(spec)%name = nodes(s)%name
                        call any_store(k, spec, any_pointer(k))
                    end if
                else
                    lo = gen_expr(k)
                    call locate(k)
                    call finalize_any(lo%slot)
                    pc = emit(OP_ANY_FREE, 0, lo%slot, 0, 0, 0, at_line, at_col)
                    spec = new_node(N_INT, nodes(k)%line, nodes(k)%col)
                    nodes(spec)%name = '0'
                    call raw_store(k, spec)
                end if
                cycle
            end if
            oid = owned_handles(k)
            if (oid > 0) then
                ! An ALLOCATABLE array component of the type's own type: its
                ! handles, and an object (with default values) for each.
                dm = syms(oid)%ptr_dt
                onm = syms(oid)%name
                call check_not_intent_in(oid, association=.true.)
                if (nodes(s)%kind == N_ALLOCATE) then
                    if (source /= 0 .or. mold /= 0 .or. nodes(s)%name /= '') &
                        call error('ALLOCATE of an array component of its own type with SOURCE=, MOLD= or a '// &
                                   'type-spec is not supported yet')
                    ! (The handles as an INTEGER(8) array.)
                    syms(oid)%ptr_dt = 0
                    call alloc_handles(N_ALLOCATE, onm, k)
                    syms(oid)%ptr_dt = dm
                    call loop_begin(onm, iv, top, jexit)
                    call heap_new(element_of(onm, iv), dm)
                    call loop_end(iv, top, jexit)
                else
                    ! Each object freed, then the handles (an array of the type
                    ! is finalized only by FINAL subroutines it may not have).
                    if (needs_final(dm, .false.)) call tree_final_check(dm)
                    call loop_begin(onm, iv, top, jexit)
                    lo = gen_expr(element_of(onm, iv))
                    call locate(k)
                    pc = emit(OP_HFREE, 0, dtypes(dm)%root, lo%slot, 0, 0, at_line, at_col)
                    call loop_end(iv, top, jexit)
                    syms(oid)%ptr_dt = 0
                    call alloc_handles(N_DEALLOCATE, onm, 0)
                    syms(oid)%ptr_dt = dm
                end if
                call stat_zero()
                cycle
            end if
            sid = dt_handle(k, dm)
            if (sid /= 0) then
                if (nodes(sid)%kind == N_NAME) then
                    ! (A pointer that points into an array of the type.)
                    id = lookup(nodes(sid)%name)
                    if (id > 0) then
                        if (syms(id)%alias_of > 0) &
                            call error('pointer "'//handle_owner(syms(id)%name)//'" points to elements of "'// &
                                       syms(syms(id)%alias_of)%name//'", so it cannot be allocated or '// &
                                       'deallocated (not supported yet)')
                    end if
                end if
                if (nodes(s)%kind == N_ALLOCATE) then
                    adt = dm
                    if (nodes(s)%name /= '') then
                        adt = find_type(nodes(s)%name)
                        if (.not. extends_type(adt, dm)) call error(dt_name(adt)//' does not extend '//dt_name(dm))
                    end if
                    if (mold /= 0 .and. nodes(s)%name == '') then
                        ! MOLD=: a new object of the mold's dynamic type, with
                        ! its default values (not the mold's).
                        if (.not. is_struct(mold, sdt2)) call error('MOLD= must be of derived type here')
                        hsrc = dt_handle(mold, hdt2)
                        if (hsrc /= 0) then
                            if (.not. extends_type(hdt2, dm)) &
                                call error('MOLD= of '//dt_name(hdt2)//' is not type compatible with "'// &
                                           nodes(k)%name//'" of '//dt_name(dm))
                            jskip = alloc_check(k, sid)
                            call new_like(sid, hsrc, hdt2, dm)
                            if (stat /= 0) then
                                lo = constant_int(0_i8, TY_I4)
                                pc = emit(OP_MOVI, stat, lo%slot, 0, 0, 0, at_line, at_col)
                            end if
                            if (jskip /= 0) call patch_target(jskip, prog%nc + 1)
                            cycle
                        end if
                        if (.not. extends_type(sdt2, dm)) call error(dt_name(sdt2)//' does not extend '//dt_name(dm))
                        adt = sdt2
                    end if
                    if (source /= 0) then
                        if (.not. is_struct(source, sdt2)) call error('SOURCE= must be of derived type here')
                        hsrc = dt_handle(source, hdt2)
                        if (hsrc /= 0 .and. nodes(s)%name == '') then
                            ! A polymorphic source: a copy of its object.
                            if (.not. extends_type(hdt2, dm)) call error(dt_name(hdt2)//' does not extend '//dt_name(dm))
                            jskip = alloc_check(k, sid)
                            ! (Nothing to free: an ALLOCATABLE is unallocated
                            ! here, and a pointer's old target is not its own.)
                            id = hidden_handle()
                            call clone_object(id, hsrc, hdt2)
                            call emit_assignment(sid, name_node_of(id))
                            if (stat /= 0) then
                                lo = constant_int(0_i8, TY_I4)
                                pc = emit(OP_MOVI, stat, lo%slot, 0, 0, 0, at_line, at_col)
                            end if
                            if (jskip /= 0) call patch_target(jskip, prog%nc + 1)
                            cycle
                        end if
                        if (nodes(s)%name == '') adt = sdt2
                        if (.not. extends_type(adt, dm)) call error(dt_name(adt)//' does not extend '//dt_name(dm))
                    end if
                    if (adt /= dm) then
                        ! An object of another (extended) type: only CLASS may hold it.
                        id = lookup(nodes(k)%name)
                        if (id > 0) then
                            if (.not. syms(id)%is_class) call error('"'//syms(id)%name//'" is not polymorphic (CLASS)')
                        end if
                    end if
                    jskip = alloc_check(k, sid)
                    call heap_new(sid, adt)
                    if (source /= 0) then
                        into_object = .true.
                        call emit_assignment(heap_element(adt, sid), source)
                        into_object = .false.
                    end if
                    if (stat /= 0) then
                        lo = constant_int(0_i8, TY_I4)
                        pc = emit(OP_MOVI, stat, lo%slot, 0, 0, 0, at_line, at_col)
                    end if
                    if (jskip /= 0) call patch_target(jskip, prog%nc + 1)
                    cycle
                else
                    ! The object is finalized and freed (for reuse); the pointer
                    ! becomes null.
                    sid = dt_handle(k, dm, fpoly)
                    if (needs_final(dm, fpoly)) call finalize_handle(sid, dm, fpoly)
                    lo = gen_expr(sid)
                    call locate(k)
                    pc = emit(OP_HFREE, 0, dtypes(dm)%root, lo%slot, 0, 0, at_line, at_col)
                    spec = new_node(N_INT, nodes(k)%line, nodes(k)%col)
                    nodes(spec)%name = '0'
                    call emit_assignment(sid, spec)
                end if
                if (stat /= 0) then
                    lo = constant_int(0_i8, TY_I4)
                    pc = emit(OP_MOVI, stat, lo%slot, 0, 0, 0, at_line, at_col)
                end if
                cycle
            end if
            if (nodes(s)%kind == N_ALLOCATE) then
                if (spec_ty /= TY_NONE) call check_spec(k)
                if (source /= 0 .and. mold /= 0) call error('ALLOCATE cannot have both SOURCE= and MOLD=')
                if (nodes(k)%kind == N_NAME) then
                    id = lookup(nodes(k)%name)
                    if (id > 0) then
                        if (syms(id)%rank == 0 .and. syms(id)%cdeferred .and. syms(id)%proc == 0) then
                            ! A deferred-length CHARACTER scalar: its length from the
                            ! type-spec or MOLD= (blanks) or its value from SOURCE=.
                            call check_not_intent_in(id, association=.true.)
                            if (source /= 0) then
                                call emit_assignment(k, source)
                            else if (spec_ty == TY_STR .and. nodes(s)%b /= 0) then
                                call emit_assignment(k, blanks(nodes(s)%b))
                            else if (mold /= 0) then
                                if (value_type(mold) /= TY_STR .or. rank_of(mold) /= 0) &
                                    call error('MOLD= for the CHARACTER scalar "'//syms(id)%name// &
                                               '" must be a CHARACTER scalar')
                                lo_node = new_node(N_CALL, nodes(mold)%line, nodes(mold)%col)
                                nodes(lo_node)%name = 'len'
                                call add_kid(lo_node, mold)
                                call emit_assignment(k, blanks(lo_node))
                            else
                                call error('ALLOCATE of the deferred-length "'//syms(id)%name//'" needs its length, '// &
                                           'as in allocate (character(len=n) :: '//syms(id)%name//')')
                            end if
                            call locate(k)
                            call stat_zero()
                            cycle
                        end if
                        if (syms(id)%rank > 0 .and. syms(id)%is_alloc .and. .not. syms(id)%alloc_scalar .and. &
                            syms(id)%ty /= TY_DT .and. (source /= 0 .or. mold /= 0)) then
                            ! The shape (and with SOURCE=, the values) of the source.
                            call check_not_intent_in(id, association=.true.)
                            if (rank_of(merge(source, mold, source /= 0)) /= syms(id)%rank) &
                                call error('SOURCE= or MOLD= for the array "'//syms(id)%name//'" must have its rank, '// &
                                           'when no bounds are given')
                            call emit_assignment(k, merge(source, mold, source /= 0))
                            call locate(k)
                            if (mold /= 0) pc = emit(OP_AUNDEF, 0, syms(id)%arr, 0, 0, 0, at_line, at_col)
                            call stat_zero()
                            cycle
                        end if
                        if (syms(id)%ptr_scalar .or. syms(id)%alloc_scalar) then
                            ! A scalar pointer: a new element of its own; an
                            ! ALLOCATABLE scalar: its element.
                            call check_not_intent_in(id, association=.true.)
                            if (syms(id)%ptr_scalar) pc = emit(OP_PNULLIFY, 0, syms(id)%arr, 0, 0, 0, at_line, at_col)
                            lo = constant_int(1_i8, TY_I8)
                            pc = emit(OP_ADIM, 0, 1, lo%slot, lo%slot, 0, at_line, at_col)
                            pc = emit(OP_ALLOC, 0, syms(id)%arr, stat, 0, 0, at_line, at_col)
                            ! (A dummy whose length is not deferred keeps its actual
                            ! argument's.)
                            if (syms(id)%ty == TY_STR .and. prog%arrays(syms(id)%arr)%clen < 0 .and. &
                                .not. syms(id)%len_given) then
                                ! Deferred length: from the type-spec, or the
                                ! SOURCE= or MOLD= value.
                                if (spec_ty == TY_STR .and. nodes(s)%b /= 0) then
                                    lo_node = nodes(s)%b
                                else if (source /= 0 .or. mold /= 0) then
                                    lo_node = new_node(N_CALL, nodes(k)%line, nodes(k)%col)
                                    nodes(lo_node)%name = 'len'
                                    call add_kid(lo_node, merge(source, mold, source /= 0))
                                else
                                    call error('ALLOCATE of the deferred-length "'//syms(id)%name// &
                                               '" needs its length, as in allocate (character(len=n) :: '// &
                                               syms(id)%name//')')
                                end if
                                clen = gen_expr(lo_node)
                                call locate(k)
                                pc = emit(OP_ACLEN, syms(id)%arr, clen%slot, 0, 0, 1, at_line, at_col)
                            end if
                            if (source /= 0) call scalar_source(id)
                            cycle
                        end if
                    end if
                    k = bounds_from_source(k, merge(source, mold, source /= 0))
                    if (k == 0) call error('ALLOCATE of "'//nodes(kid(s, i))%name//'" needs bounds, as in '// &
                                           nodes(kid(s, i))%name//'(n)')
                end if
                if (nodes(k)%kind /= N_CALL) call error('expected an array to allocate')
                id = alloc_target(k)
                ! A pointer gets new storage, whatever it was associated with
                ! (an array of pointers to a derived type: each leaf).
                if (syms(id)%is_pointer .and. syms(id)%ty == TY_DT) then
                    do dm = 1, dtypes(syms(id)%dt)%nleaf
                        sid = lookup(syms(id)%name//'%'//dtypes(syms(id)%dt)%leaves(dm)%path)
                        if (sid > 0) pc = emit(OP_PNULLIFY, 0, syms(sid)%arr, 0, 0, 0, at_line, at_col)
                    end do
                else if (syms(id)%is_pointer) then
                    pc = emit(OP_PNULLIFY, 0, syms(id)%arr, 0, 0, 0, at_line, at_col)
                end if
                call check_subscript_count(k, id)
                if (syms(id)%ty == TY_DT) then
                    call allocate_dt(k, id, stat)
                    if (source /= 0) then
                        ! SOURCE=: the source's values (a scalar fills it).
                        sid = new_node(N_NAME, nodes(k)%line, nodes(k)%col)
                        nodes(sid)%name = syms(id)%name
                        call emit_assignment(sid, source)
                        call locate(k)
                    end if
                    cycle
                end if
                do dm = 1, nkids(k)
                    spec = kid(k, dm)
                    if (nodes(spec)%kind == N_RANGE) then
                        if (nodes(spec)%a == 0 .or. nodes(spec)%b == 0 .or. nodes(spec)%c /= 0) &
                            call error_at(spec, 'an ALLOCATE bound must have the form hi or lo:hi')
                        lo = bound_value(nodes(spec)%a)
                        hi = bound_value(nodes(spec)%b)
                    else if (nodes(spec)%kind == N_KWARG) then
                        call error_at(spec, 'unexpected keyword in ALLOCATE bounds')
                    else
                        lo = constant_int(1_i8, TY_I8)
                        hi = bound_value(spec)
                    end if
                    call locate(k)
                    pc = emit(OP_ADIM, 0, dm, lo%slot, hi%slot, 0, at_line, at_col)
                end do
                pc = emit(OP_ALLOC, 0, syms(id)%arr, stat, 0, 0, at_line, at_col)
                if (spec_ty == TY_STR .and. nodes(s)%b /= 0) then
                    ! The elements' length, from the type-spec.
                    clen = gen_expr(nodes(s)%b)
                    call locate(k)
                    if (.not. is_int(clen%ty)) call error('a CHARACTER length must be INTEGER')
                    ! (k = 1, a deferred-length array: its elements get the
                    ! length; a later assignment may give it another.)
                    pc = emit(OP_ACLEN, syms(id)%arr, clen%slot, 0, 0, &
                              merge(1, 0, prog%arrays(syms(id)%arr)%clen < 0), at_line, at_col)
                end if
                if (source /= 0) then
                    ! SOURCE= with bounds: the source's values (a scalar fills it).
                    sid = new_node(N_NAME, nodes(k)%line, nodes(k)%col)
                    nodes(sid)%name = syms(id)%name
                    call emit_assignment(sid, source)
                    call locate(k)
                end if
            else
                if (nodes(k)%kind /= N_NAME) call error('DEALLOCATE takes array names, without subscripts')
                id = lookup(nodes(k)%name)
                if (id > 0) then
                    if (syms(id)%is_pointer) then
                        call check_not_intent_in(id, association=.true.)
                        pc = emit(OP_PDEALLOC, 0, syms(id)%arr, stat, 0, 0, at_line, at_col)
                        cycle
                    end if
                    if (syms(id)%rank == 0 .and. syms(id)%cdeferred .and. syms(id)%proc == 0) then
                        ! A deferred-length CHARACTER scalar becomes unallocated.
                        call check_not_intent_in(id, association=.true.)
                        pc = emit(OP_UNDEF, 0, syms(id)%slot, BANK_CHAR, 0, 0, at_line, at_col)
                        cycle
                    end if
                end if
                id = alloc_target(k)
                if (syms(id)%ty == TY_DT) then
                    do dm = 1, dtypes(syms(id)%dt)%nleaf
                        sid = lookup(syms(id)%name//'%'//dtypes(syms(id)%dt)%leaves(dm)%path)
                        pc = emit(OP_DEALLOC, 0, syms(sid)%arr, stat, 0, 0, at_line, at_col)
                    end do
                    cycle
                end if
                pc = emit(OP_DEALLOC, 0, syms(id)%arr, stat, 0, 0, at_line, at_col)
            end if
        end do
        ! ERRMSG= with STAT=: gfortran's message for a failure.
        if (errmsg /= 0 .and. stat /= 0) then
            if (nodes(s)%kind == N_ALLOCATE) then
                call errmsg_for(5014_i8, 'Attempt to allocate an allocated object')
            else
                call errmsg_for(1_i8, 'Attempt to deallocate an unallocated object')
            end if
        end if
    contains
        !> The symbol of the array of handles k designates (an ALLOCATABLE
        !> array component of its type's own type), or 0.
        integer function owned_handles(k) result(id)
            integer, value :: k
            id = 0
            if (nodes(k)%kind /= N_NAME .and. nodes(k)%kind /= N_CALL) return
            id = lookup(nodes(k)%name)
            if (id == 0) return
            ! (Not while its handles are allocated as an INTEGER(8) array, with
            ! ptr_dt 0.)
            if (.not. (syms(id)%own_handles .and. syms(id)%ptr_dt > 0 .and. syms(id)%rank > 0 .and. &
                       syms(id)%is_alloc)) id = 0
        end function owned_handles

        !> ALLOCATE (x, SOURCE=src) or MOLD= without bounds (F2008), of an
        !> ALLOCATABLE array of derived type or a POINTER array of intrinsic
        !> type x: x with src's bounds, x(lbound(src, 1):ubound(src, 1), ...),
        !> when asking them evaluates nothing with an effect (src a variable,
        !> a section of one, or for a POINTER an array constructor); else 0.
        recursive integer function bounds_from_source(x, src) result(r)
            integer, value :: x, src
            integer :: xid, d, rg, q, dn
            character(len=6) :: which
            r = 0
            if (src == 0) return
            xid = lookup(nodes(x)%name)
            if (xid == 0) return
            if (syms(xid)%rank == 0) return
            if (syms(xid)%ty == TY_DT .and. .not. syms(xid)%is_alloc) return
            if (syms(xid)%ty /= TY_DT .and. .not. syms(xid)%is_pointer) return
            ! (A source evaluated more than once must have no side effects: a
            ! variable, a section of one, or an array constructor.)
            select case (nodes(src)%kind)
            case (N_NAME, N_COMPONENT)
            case (N_ARRAY_CONS)
                if (syms(xid)%ty == TY_DT) return
            case (N_CALL)
                if (syms(xid)%ty == TY_DT) return
                q = lookup(nodes(src)%name)
                if (q == 0) return
                if (syms(q)%rank == 0 .or. syms(q)%proc /= 0) return
            case default
                return
            end select
            if (rank_of(src) /= syms(xid)%rank) &
                call error('SOURCE= or MOLD= for the array "'//syms(xid)%name//'" must have its rank, '// &
                           'when no bounds are given')
            r = new_node(N_CALL, nodes(x)%line, nodes(x)%col)
            nodes(r)%name = nodes(x)%name
            do d = 1, syms(xid)%rank
                rg = new_node(N_RANGE, nodes(x)%line, nodes(x)%col)
                do q = 1, 2
                    which = merge('lbound', 'ubound', q == 1)
                    dn = new_node(N_CALL, nodes(x)%line, nodes(x)%col)
                    nodes(dn)%name = which
                    call add_kid(dn, src)
                    call add_kid(dn, int_node(int(d, kind=i8)))
                    if (q == 1) then
                        call set_a(rg, dn)
                    else
                        call set_b(rg, dn)
                    end if
                end do
                call add_kid(r, rg)
            end do
        end function bounds_from_source

        subroutine errmsg_for(code, text)
            integer(i8), intent(in) :: code
            character(*), intent(in) :: text
            type(val_t) :: c, t
            integer :: ipc, jf, m
            call locate(s)
            c = constant_int(code, stat_ty)
            t = temp(TY_L)
            ipc = emit(compare_op(OP_EQ, .true.), t%slot, stat, c%slot, 0, 0, at_line, at_col)
            jf = emit(OP_JMPF, 0, t%slot, 0, 0, 0, at_line, at_col)
            m = new_node(N_STR, nodes(s)%line, nodes(s)%col)
            nodes(m)%name = text
            call emit_assignment(errmsg, m)
            call patch_target(jf, prog%nc + 1)
        end subroutine errmsg_for

        !> The type of an intrinsic type-spec, as in ALLOCATE (REAL(8) :: x).
        integer function typed_spec() result(t)
            integer :: kk
            kk = 0
            if (nodes(s)%a /= 0) then
                kk = int(const_int(nodes(s)%a))
                call locate(s)
            end if
            select case (nodes(s)%op)
            case (BASE_INTEGER); t = int_type(merge(kk, 4, kk /= 0))
            case (BASE_REAL); t = real_type(merge(kk, 4, kk /= 0))
            case (BASE_DOUBLE); t = TY_R8
            case (BASE_COMPLEX); t = complex_type(merge(kk, 4, kk /= 0))
            case (BASE_DCOMPLEX); t = TY_C8
            case (BASE_LOGICAL); t = logical_type(merge(kk, 4, kk /= 0))
            case default; t = TY_STR
            end select
        end function typed_spec

        !> The type-spec of a typed ALLOCATE must be the object's type.
        subroutine check_spec(obj)
            integer, value :: obj
            integer :: oid
            oid = lookup(nodes(obj)%name)
            if (oid == 0) call error('"'//nodes(obj)%name//'" is not declared')
            if (syms(oid)%ty /= spec_ty) call error('the type-spec '//type_name(spec_ty)//' of ALLOCATE is not '// &
                                                    'the type of "'//nodes(obj)%name//'", '//type_name(syms(oid)%ty))
        end subroutine check_spec

        !> REPEAT(' ', n): the value of a new deferred-length scalar.
        integer function blanks(n) result(r)
            integer, value :: n
            integer :: b
            r = new_node(N_CALL, nodes(n)%line, nodes(n)%col)
            nodes(r)%name = 'repeat'
            b = new_node(N_STR, nodes(n)%line, nodes(n)%col)
            nodes(b)%name = ' '
            call add_kid(r, b)
            call add_kid(r, n)
        end function blanks

        subroutine stat_zero()
            type(val_t) :: z
            integer :: ipc
            if (stat == 0) return
            z = constant_int(0_i8, TY_I4)
            ipc = emit(OP_MOVI, stat, z%slot, 0, 0, 0, at_line, at_col)
        end subroutine stat_zero

        !> SOURCE= of an ALLOCATABLE scalar or a scalar pointer: its value.
        subroutine scalar_source(sid)
            integer, value :: sid
            integer :: nn
            if (rank_of(source) > 0) call error('SOURCE= for the scalar "'//syms(sid)%name//'" must be a scalar')
            nn = new_node(N_NAME, nodes(k)%line, nodes(k)%col)
            nodes(nn)%name = syms(sid)%name
            call emit_assignment(nn, source)
            call locate(k)
        end subroutine scalar_source

        integer function alloc_target(e) result(tid)
            integer, value :: e
            tid = lookup(nodes(e)%name)
            if (tid == 0) call error('"'//nodes(e)%name//'" is not declared')
            if (.not. (syms(tid)%is_alloc .or. syms(tid)%is_pointer)) &
                call error('"'//nodes(e)%name//'" is not an ALLOCATABLE array or a pointer')
            call check_not_intent_in(tid, association=.true.)
        end function alloc_target

        function bound_value(e) result(v)
            integer, value :: e
            type(val_t) :: v
            v = gen_expr(e)
            if (.not. is_int(v%ty)) call error_at(e, 'array bounds must be INTEGER, not '//type_name(v%ty))
        end function bound_value

        !> ALLOCATE of an array of derived type: every leaf, with the leaf's own
        !> dimensions first, then the bounds given.
        subroutine allocate_dt(k, id, stat)
            integer, value :: k, id, stat
            integer :: dm, spec, m, lid, ipc, r, nb
            type(val_t) :: lo(MAX_RANK), hi(MAX_RANK), l, h
            type(leaf_t) :: lf
            nb = nkids(k)
            do dm = 1, nb
                spec = kid(k, dm)
                if (nodes(spec)%kind == N_RANGE) then
                    if (nodes(spec)%a == 0 .or. nodes(spec)%b == 0 .or. nodes(spec)%c /= 0) &
                        call error_at(spec, 'an ALLOCATE bound must have the form hi or lo:hi')
                    lo(dm) = bound_value(nodes(spec)%a)
                    hi(dm) = bound_value(nodes(spec)%b)
                else
                    lo(dm) = constant_int(1_i8, TY_I8)
                    hi(dm) = bound_value(spec)
                end if
            end do
            call locate(k)
            do m = 1, dtypes(syms(id)%dt)%nleaf
                lf = dtypes(syms(id)%dt)%leaves(m)
                lid = lookup(syms(id)%name//'%'//lf%path)
                if (syms(lid)%ragged) then
                    ! Box numbers, of the shape of the structures: none yet.
                    do dm = 1, nb
                        ipc = emit(OP_ADIM, 0, dm, lo(dm)%slot, hi(dm)%slot, 0, at_line, at_col)
                    end do
                    ipc = emit(OP_ALLOC, 0, syms(lid)%arr, stat, 0, 0, at_line, at_col)
                    ipc = emit(OP_AFILL, 0, syms(lid)%arr, new_slot(BANK_INT, '', .true., ival=0_i8), 0, 0, &
                               at_line, at_col)
                    cycle
                end if
                r = lf%rank
                do dm = 1, r
                    l = constant_int(lf%lo(dm), TY_I8)
                    h = constant_int(lf%lo(dm) + lf%ext(dm) - 1, TY_I8)
                    ipc = emit(OP_ADIM, 0, dm, l%slot, h%slot, 0, at_line, at_col)
                end do
                do dm = 1, nb
                    ipc = emit(OP_ADIM, 0, r + dm, lo(dm)%slot, hi(dm)%slot, 0, at_line, at_col)
                end do
                ipc = emit(OP_ALLOC, 0, syms(lid)%arr, stat, 0, 0, at_line, at_col)
                call fill_default(syms(lid)%arr, lf, .false.)
            end do
        end subroutine allocate_dt
        !> Handle sid gets a new object of the dynamic type of the object of
        !> handle hm (declared type hdt; the target's declared type dm): for
        !> each type that could be, a test of the type number and the
        !> allocation of that type, with its default values.
        subroutine new_like(sid, hm, hdt, dm)
            integer, value :: sid, hm, hdt, dm
            integer :: t, tn, jf, ipc, nend
            integer, allocatable :: ends(:)
            type(val_t) :: tv, c, tc
            tn = new_node(N_CALL, nodes(hm)%line, nodes(hm)%col)
            nodes(tn)%name = tid_name(hdt)
            call add_kid(tn, hm)
            tv = gen_expr(tn)
            allocate (ends(ndtypes))
            nend = 0
            do t = 1, ndtypes
                if (.not. extends_type(t, hdt) .or. .not. extends_type(t, dm)) cycle
                if (dtypes(t)%abstract) cycle
                tc = constant_int(int(t, kind=i8), TY_I8)
                c = temp(TY_L)
                ipc = emit(OP_IEQ, c%slot, tv%slot, tc%slot, 0, 0, at_line, at_col)
                jf = emit(OP_JMPF, 0, c%slot, 0, 0, 0, at_line, at_col)
                call heap_new(sid, t)
                nend = nend + 1
                ends(nend) = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
                call patch_target(jf, prog%nc + 1)
            end do
            do t = 1, nend
                call patch_target(ends(t), prog%nc + 1)
            end do
        end subroutine new_like

        !> Whether MOLD node m is a structure of the type of object id.
        logical function same_struct_type(id, m) result(yes)
            integer, value :: id, m
            integer :: mdt
            yes = .false.
            if (.not. is_struct(m, mdt)) return
            yes = mdt == syms(id)%dt .or. mdt == syms(id)%ptr_dt
        end function same_struct_type

        !> Item k (an array's name) with the bounds of m: name(lbound(m, 1):
        !> ubound(m, 1), ...).
        !> ALLOCATE of CLASS(*) array k (symbol aid): its dynamic type from the
        !> type-spec, SOURCE= or MOLD=, then its storage (with the bounds given,
        !> or those of the source), then its values: the source's, or for a
        !> derived type new objects (copies of the source's elements).
        recursive subroutine alloc_any_array(k, aid)
            integer, value :: k, aid
            integer :: from, ty, dt, a2, obj, vid, varr, ipc, iv, top, jexit, row, el, src_el
            type(val_t) :: lv
            if (.not. syms(aid)%is_alloc) call error('"'//syms(aid)%name//'" is not ALLOCATABLE')
            call check_not_intent_in(aid, association=.true.)
            from = source
            if (from == 0) from = mold
            dt = 0
            ty = TY_NONE
            if (spec_ty /= TY_NONE) then
                ty = spec_ty
            else if (nodes(s)%name /= '') then
                dt = find_type(nodes(s)%name)
                if (dt == 0) call error('unknown type "'//nodes(s)%name//'"')
            else if (from /= 0) then
                if (is_struct(from, dt)) then
                    continue
                else
                    ty = value_type(from)
                end if
            else
                call error('ALLOCATE of the CLASS(*) array "'//syms(aid)%name//'" needs a type, SOURCE= or MOLD=')
            end if
            call locate(k)
            obj = k
            if (nodes(k)%kind == N_NAME) then
                ! Bounds from SOURCE= or MOLD=.
                if (from == 0) call error('ALLOCATE of the array "'//syms(aid)%name//'" needs its bounds')
                if (rank_of(from) /= syms(aid)%rank) &
                    call error('SOURCE= or MOLD= for the array "'//syms(aid)%name//'" must have its rank, '// &
                               'when no bounds are given')
                obj = bounds_from(k, from, syms(aid)%rank)
            end if
            a2 = new_node(N_ALLOCATE, nodes(s)%line, nodes(s)%col)
            nodes(a2)%ival = -9
            call add_kid(a2, obj)
            if (dt /= 0) then
                ! Handles to new objects of dt.
                if (any(wrapper == dt)) call error('internal error: a wrapper type in ALLOCATE')
                if (dtypes(dt)%heap == 0) call error(dt_name(dt)//' cannot be held by CLASS(*) arrays yet, '// &
                                                     'since it has ALLOCATABLE or POINTER components')
                if (syms(aid)%rank /= 1) call error('CLASS(*) arrays of rank above 1 cannot hold '//dt_name(dt)//' yet')
                if (from /= 0) then
                    if (rank_of(from) > 0 .and. nodes(from)%kind /= N_NAME) &
                        call error('SOURCE= or MOLD= of derived type for a CLASS(*) array must be a variable (for now)')
                end if
                ipc = emit(OP_CALL_INTRINSIC, 0, syms(aid)%arr, 0, S_ARR_SET_TYPE, any_type_code(TY_I8), &
                           at_line, at_col)
                ipc = emit(OP_CALL_INTRINSIC, 0, syms(aid)%arr, 0, S_ARR_SET_DT, dt, at_line, at_col)
                call gen_allocate(a2)
                call locate(k)
                vid = view_of(aid, TY_I8)
                call loop_begin(syms(vid)%name, iv, top, jexit)
                row = hidden_handle()
                call new_object(row, dt)
                if (source /= 0) then
                    if (rank_of(source) > 0) then
                        src_el = element_of(nodes(source)%name, iv)
                    else
                        src_el = source
                    end if
                else
                    ! (Its default values: t().)
                    src_el = new_node(N_CALL, nodes(k)%line, nodes(k)%col)
                    nodes(src_el)%name = dtypes(dt)%name
                end if
                call emit_assignment(heap_element(dt, name_node_of(row)), src_el)
                el = element_of(syms(vid)%name, iv)
                call emit_assignment(el, name_node_of(row))
                call loop_end(iv, top, jexit)
                return
            end if
            if (ty == TY_DT .or. ty == TY_NONE) call error('this SOURCE= or MOLD= cannot be held by a CLASS(*) array')
            ipc = emit(OP_CALL_INTRINSIC, 0, syms(aid)%arr, 0, S_ARR_SET_TYPE, any_type_code(ty), at_line, at_col)
            if (ty == TY_STR) then
                ! The length of the elements.
                if (spec_ty == TY_STR .and. nodes(s)%b /= 0) then
                    lv = gen_expr(nodes(s)%b)
                else if (from /= 0) then
                    el = new_node(N_CALL, nodes(from)%line, nodes(from)%col)
                    nodes(el)%name = 'len'
                    call add_kid(el, from)
                    lv = gen_expr(el)
                else
                    call error('ALLOCATE of a CLASS(*) array of CHARACTER needs its length, as in character(len=n)')
                end if
                call locate(k)
                ipc = emit(OP_ACLEN, syms(aid)%arr, lv%slot, 0, 0, 0, at_line, at_col)
            end if
            call gen_allocate(a2)
            call locate(k)
            if (source /= 0) then
                vid = view_of(aid, ty)
                call emit_assignment(name_node_of(vid), source)
            else
                ipc = emit(OP_AUNDEF, 0, syms(aid)%arr, 0, 0, 0, at_line, at_col)
            end if
            varr = 0
        end subroutine alloc_any_array

        !> A view of type ty of CLASS(*) array symbol aid (allocated), bound to
        !> its storage, under a hidden name.
        integer function view_of(aid, ty) result(vid)
            integer, value :: aid, ty
            integer :: arr, ipc
            arr = new_array('', syms(aid)%rank)
            call set_array_type(arr, ty)
            if (ty == TY_STR) prog%arrays(arr)%clen = -1
            vid = add_symbol('$av'//int_str(int(arr, kind=i8)), ty, 0, .false.)
            syms(vid)%rank = syms(aid)%rank
            syms(vid)%arr = arr
            prog%arrays(arr)%keep_bounds = .true.
            ipc = emit(OP_BIND, arr, syms(aid)%arr, 0, 0, 0, at_line, at_col)
        end function view_of

        integer function bounds_from(k, m, r) result(c)
            integer, value :: k, m, r
            integer :: j, rg
            c = new_node(N_CALL, nodes(k)%line, nodes(k)%col)
            nodes(c)%name = nodes(k)%name
            do j = 1, r
                rg = new_node(N_RANGE, nodes(k)%line, nodes(k)%col)
                call set_a(rg, inquiry_node('lbound', m, j))
                call set_b(rg, inquiry_node('ubound', m, j))
                call add_kid(c, rg)
            end do
        end function bounds_from

        integer function inquiry_node(fn, m, j) result(q)
            character(*), intent(in) :: fn
            integer, value :: m, j
            integer :: dn
            q = new_node(N_CALL, nodes(m)%line, nodes(m)%col)
            nodes(q)%name = fn
            call add_kid(q, m)
            dn = new_node(N_INT, nodes(m)%line, nodes(m)%col)
            nodes(dn)%name = int_str(int(j, kind=i8))
            call add_kid(q, dn)
        end function inquiry_node
        !> For an ALLOCATABLE handle sh (of item ak): the check that it is not
        !> allocated yet, and the jump over the allocation when it is (0 for a
        !> pointer, which may be allocated again).
        recursive integer function alloc_check(ak, sh) result(j)
            integer, value :: ak, sh
            integer :: aid, msg, ipc
            type(val_t) :: hv, ok
            j = 0
            if (nodes(ak)%kind /= N_NAME) return
            aid = lookup(nodes(ak)%name)
            if (aid == 0) return
            if (.not. syms(aid)%is_alloc) return
            hv = gen_expr(sh)
            call locate(ak)
            ok = temp(TY_L)
            msg = new_string('"'//nodes(ak)%name//'" is already allocated')
            ipc = emit(OP_HCHECK, ok%slot, hv%slot, stat, msg, 0, at_line, at_col)
            j = emit(OP_JMPF, 0, ok%slot, 0, 0, 0, at_line, at_col)
        end function alloc_check

        !> ALLOCATE or DEALLOCATE of CLASS array k (symbol cid): its handles,
        !> and an object for each.
        recursive subroutine class_array_alloc(k, cid)
            integer, value :: k, cid
            integer :: cdm, cadt, sdt, hs, hdt, iv, top, jexit, hid, ipc
            character(:), allocatable :: hname
            type(val_t) :: hv
            hname = syms(cid)%name//'$h'
            cdm = syms(cid)%ptr_dt
            if (nodes(s)%kind /= N_ALLOCATE) then
                if (nodes(k)%kind /= N_NAME) call error('DEALLOCATE needs the whole array "'//nodes(k)%name//'"')
                call loop_begin(hname, iv, top, jexit)
                if (needs_final(cdm, .true.)) call finalize_handle(element_of(hname, iv), cdm, .true., 1)
                hv = gen_expr(element_of(hname, iv))
                ipc = emit(OP_HFREE, 0, dtypes(cdm)%root, hv%slot, 0, 0, at_line, at_col)
                call loop_end(iv, top, jexit)
                call alloc_handles(N_DEALLOCATE, hname, 0)
                return
            end if
            if (nodes(k)%kind /= N_CALL) call error('ALLOCATE of "'//nodes(k)%name//'" needs bounds, as in '// &
                                                    nodes(k)%name//'(n)')
            if (.not. syms(cid)%is_alloc) call error('"'//nodes(k)%name//'" is not ALLOCATABLE')
            call check_not_intent_in(cid, association=.true.)
            cadt = cdm
            if (nodes(s)%name /= '') then
                cadt = find_type(nodes(s)%name)
                if (.not. extends_type(cadt, cdm)) call error(dt_name(cadt)//' does not extend '//dt_name(cdm))
            end if
            hs = 0
            hdt = 0
            if (source /= 0) then
                if (rank_of(source) > 0) call error('an array SOURCE= for a CLASS array is not supported yet')
                if (.not. is_struct(source, sdt)) call error('SOURCE= must be of derived type here')
                hs = dt_handle(source, hdt)
                if (hs /= 0 .and. nodes(s)%name == '') then
                    if (.not. extends_type(hdt, cdm)) call error(dt_name(hdt)//' does not extend '//dt_name(cdm))
                else
                    hs = 0
                    if (nodes(s)%name == '') cadt = sdt
                    if (.not. extends_type(cadt, cdm)) call error(dt_name(cadt)//' does not extend '//dt_name(cdm))
                end if
            end if
            if (hs == 0 .and. dtypes(cadt)%abstract) call error('cannot allocate an object of ABSTRACT '//dt_name(cadt))
            call alloc_handles(N_ALLOCATE, hname, k)
            call loop_begin(hname, iv, top, jexit)
            hid = hidden_handle()
            if (hs /= 0) then
                call clone_object(hid, hs, hdt)
            else
                call heap_new(name_node_of(hid), cadt)
                if (source /= 0) call emit_assignment(heap_element(cadt, name_node_of(hid)), source)
            end if
            call emit_assignment(element_of(hname, iv), name_node_of(hid))
            call loop_end(iv, top, jexit)
        end subroutine class_array_alloc
    end subroutine gen_allocate

end submodule sf_compiler_arrays
