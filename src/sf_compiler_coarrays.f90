! SPDX-License-Identifier: MIT
!> Part of the compiler (see sf_compiler.f90): coarrays, run on one image, as
!> gfortran's -fcoarray=single runs them. A coarray is an ordinary variable
!> that also has a coshape; a coindexed object x[i] is x (an image index
!> other than 1, known at compile time, is an error); THIS_IMAGE, NUM_IMAGES,
!> the cobounds and the like are constants; SYNC statements, CRITICAL and
!> the collective subroutines change nothing but STAT=.
submodule (sf_compiler) sf_compiler_coarrays
    implicit none

contains

    !> Declaration s: the coshapes of its coarrays, for symbols that exist
    !> (dummy arguments) or that add_symbol makes next.
    module subroutine note_coshapes(s)
        integer, value :: s
        integer :: i, e, id
        integer, allocatable :: itmp(:)
        type(name_t), allocatable :: ntmp(:)
        do i = 1, nkids(s)
            e = kid(s, i)
            if (nodes(e)%kind /= N_ENTITY) cycle
            if (nodes(e)%c == 0) cycle
            id = find_in_scope(cur_scope, nodes(e)%name)
            if (id > 0) then
                syms(id)%coshape = nodes(e)%c
                cycle
            end if
            if (.not. allocated(pend_co_scope)) then
                allocate (pend_co_scope(16), pend_co_shape(16), pend_co_name(16))
            end if
            if (npend_co == size(pend_co_scope)) then
                allocate (itmp(2*npend_co))
                itmp(1:npend_co) = pend_co_scope(1:npend_co)
                call move_alloc(itmp, pend_co_scope)
                allocate (itmp(2*npend_co))
                itmp(1:npend_co) = pend_co_shape(1:npend_co)
                call move_alloc(itmp, pend_co_shape)
                allocate (ntmp(2*npend_co))
                ntmp(1:npend_co) = pend_co_name(1:npend_co)
                call move_alloc(ntmp, pend_co_name)
            end if
            npend_co = npend_co + 1
            pend_co_scope(npend_co) = cur_scope
            pend_co_shape(npend_co) = nodes(e)%c
            pend_co_name(npend_co)%s = nodes(e)%name
        end do
    end subroutine note_coshapes

    !> Node n of a statement being compiled: its coindexed objects become the
    !> objects (an ALLOCATE's give the coarray its coshape), and a coarray
    !> inquiry becomes its value.
    module recursive subroutine caf_rewrite(n)
        integer, value :: n
        integer :: j
        if (nodes(n)%a > 0) call set_a(n, stripped(nodes(n)%a))
        if (nodes(n)%b > 0) call set_b(n, stripped(nodes(n)%b))
        if (nodes(n)%c > 0) call set_c(n, stripped(nodes(n)%c))
        if (nodes(n)%d > 0) call set_d(n, stripped(nodes(n)%d))
        do j = 1, nkids(n)
            call set_kid(n, j, stripped(kid(n, j)))
        end do
        if (nodes(n)%kind == N_CALL) call caf_inquiry(n)
    contains
        !> For caf_rewrite: coindexed object x, a[i] or a(j)[i], without its
        !> coindex (on one image, the local object); in an ALLOCATE, a coarray's
        !> coshape is recorded.
        recursive integer function stripped(x) result(r)
            integer, value :: x
            integer :: id, sh, q, k, rg
            r = x
            if (x > size(nodes)) return
            if (nodes(x)%kind /= N_COINDEX) return
            r = nodes(x)%a
            if (nodes(r)%kind /= N_NAME .and. nodes(r)%kind /= N_CALL) return
            id = lookup(nodes(r)%name)
            if (nodes(n)%kind == N_ALLOCATE) then
                ! allocate (a(n)[*]): the coshape of an ALLOCATABLE coarray.
                if (id == 0) return
                sh = new_node(N_SHAPE, nodes(x)%line, nodes(x)%col)
                do q = 1, nkids(x)
                    k = kid(x, q)
                    if (nodes(k)%kind == N_KWARG) cycle
                    if (nodes(k)%kind == N_RANGE) then
                        rg = k
                    else
                        rg = new_node(N_RANGE, nodes(k)%line, nodes(k)%col)
                        nodes(rg)%b = k
                    end if
                    call add_kid(sh, rg)
                end do
                syms(id)%coshape = sh
                return
            end if
            if (id == 0) call error_at(x, '"'//nodes(r)%name//'" is not declared')
            if (syms(id)%coshape == 0) call error_at(x, '"'//nodes(r)%name//'" is not a coarray, so it cannot '// &
                                                    'have an image selector [...]')
            call caf_check_image(x, id)
        end function stripped
    end subroutine caf_rewrite

    !> Cosubscripts of x (of coarray id), all constants: the image they name
    !> must be 1, the one image.
    subroutine caf_check_image(x, id)
        integer, value :: x, id
        integer(i8) :: lo(15), hi(15), img, mult
        integer :: q, k, nco, rk
        call caf_cobounds(id, x, lo, hi, rk)
        nco = 0
        img = 1
        mult = 1
        do q = 1, nkids(x)
            k = kid(x, q)
            if (nodes(k)%kind == N_KWARG) cycle
            nco = nco + 1
            if (nodes(k)%kind == N_RANGE) call error_at(k, 'a cosubscript must be a scalar')
            if (.not. is_const_scalar(k)) return
            if (nco > rk) exit
            img = img + (const_int(k) - lo(nco))*mult
            if (nco < rk) mult = mult*(hi(nco) - lo(nco) + 1)
        end do
        if (nco /= rk) call error_at(x, '"'//syms(id)%name//'" has corank '//int_str(int(rk, kind=i8))//', but '// &
                                     int_str(int(nco, kind=i8))//' cosubscripts are given')
        if (img /= 1) call error_at(x, 'image '//int_str(img)//' does not exist: sfort runs one image')
    end subroutine caf_check_image

    !> The cobounds of coarray id (lo, hi; the last upper one, "*", is its
    !> lower one on one image) and its corank.
    subroutine caf_cobounds(id, at, lo, hi, rk)
        integer, value :: id, at
        integer(i8), intent(out) :: lo(15), hi(15)
        integer, intent(out) :: rk
        integer :: sh, q, r
        sh = syms(id)%coshape
        if (sh == 0) call error_at(at, '"'//syms(id)%name//'" is not a coarray')
        rk = nkids(sh)
        do q = 1, rk
            r = kid(sh, q)
            lo(q) = 1
            if (nodes(r)%a /= 0) lo(q) = const_int(nodes(r)%a)
            if (nodes(r)%ival == 1 .or. q == rk) then
                if (nodes(r)%ival /= 1 .and. nodes(r)%b == 0 .and. nodes(r)%a == 0) &
                    call error_at(at, 'the cobounds of "'//syms(id)%name//'" are not known before it is allocated')
                hi(q) = lo(q)
            else
                if (nodes(r)%b == 0) call error_at(at, 'the cobounds of "'//syms(id)%name//'" are not known '// &
                                                   'before it is allocated')
                hi(q) = const_int(nodes(r)%b)
            end if
        end do
        call locate(at)
    end subroutine caf_cobounds

    !> THIS_IMAGE, NUM_IMAGES, IMAGE_INDEX, LCOBOUND, UCOBOUND, COSHAPE,
    !> FAILED_IMAGES, STOPPED_IMAGES and IMAGE_STATUS on one image: node n
    !> becomes their value.
    subroutine caf_inquiry(n)
        integer, value :: n
        integer :: co, dm, id, r, k, q, sub
        integer(i8) :: lo(15), hi(15), vals(15)
        integer :: rk
        select case (nodes(n)%name)
        case ('this_image', 'num_images', 'image_index', 'lcobound', 'ucobound', 'coshape', 'failed_images', &
              'stopped_images', 'image_status')
        case default
            return
        end select
        if (lookup(nodes(n)%name) /= 0) return
        call locate(n)
        co = arg(1, 'coarray')
        id = 0
        if (co /= 0) then
            if (nodes(co)%kind == N_NAME .or. nodes(co)%kind == N_CALL) id = lookup(nodes(co)%name)
            if (id > 0) then
                if (syms(id)%coshape == 0) id = 0
            end if
        end if
        select case (nodes(n)%name)
        case ('num_images', 'image_status')
            call become_int(merge(1_i8, 0_i8, nodes(n)%name == 'num_images'))
        case ('failed_images', 'stopped_images')
            r = new_node(N_ARRAY_CONS, nodes(n)%line, nodes(n)%col)
            nodes(r)%op = BASE_INTEGER
            nodes(n) = nodes(r)
        case ('this_image')
            ! (THIS_IMAGE() or THIS_IMAGE(team): 1.)
            if (id == 0) then
                call become_int(1_i8)
                return
            end if
            call caf_cobounds(id, n, lo, hi, rk)
            dm = arg(2, 'dim')
            if (dm /= 0) then
                call become_int(lo(dim_value(dm, rk)))
            else
                call become_array(lo(1:rk))
            end if
        case ('lcobound', 'ucobound', 'coshape')
            if (id == 0) call error_at(n, 'the argument of '//upper(nodes(n)%name)//' must be a coarray')
            call caf_cobounds(id, n, lo, hi, rk)
            if (nodes(n)%name == 'coshape') then
                vals(1:rk) = hi(1:rk) - lo(1:rk) + 1
                call become_array(vals(1:rk))
                return
            end if
            if (nodes(n)%name == 'ucobound') lo = hi
            dm = arg(2, 'dim')
            if (dm /= 0) then
                call become_int(lo(dim_value(dm, rk)))
            else
                call become_array(lo(1:rk))
            end if
        case default
            ! IMAGE_INDEX(coarray, sub): 1 for the cosubscripts of image 1.
            if (id == 0) call error_at(n, 'the first argument of IMAGE_INDEX must be a coarray')
            call caf_cobounds(id, n, lo, hi, rk)
            sub = arg(2, 'sub')
            if (sub == 0) call error_at(n, 'IMAGE_INDEX needs SUB')
            ! merge(1, 0, all(sub == [lo]))
            r = new_node(N_CALL, nodes(n)%line, nodes(n)%col)
            nodes(r)%name = 'merge'
            call add_kid(r, int_node(1_i8))
            call add_kid(r, int_node(0_i8))
            k = new_node(N_CALL, nodes(n)%line, nodes(n)%col)
            nodes(k)%name = 'all'
            q = new_node(N_BINARY, nodes(n)%line, nodes(n)%col)
            nodes(q)%op = OP_EQ
            nodes(q)%a = sub
            sub = array_node(lo(1:rk))
            nodes(q)%b = sub
            call add_kid(k, q)
            call add_kid(r, k)
            nodes(n) = nodes(r)
        end select
    contains
        !> Argument number i, or by keyword kw, of n.
        integer function arg(i, kw) result(a)
            integer, value :: i
            character(*), intent(in) :: kw
            integer :: j, npos
            a = 0
            npos = 0
            do j = 1, nkids(n)
                if (nodes(kid(n, j))%kind == N_KWARG) then
                    if (nodes(kid(n, j))%name == kw) a = nodes(kid(n, j))%a
                else
                    npos = npos + 1
                    if (npos == i) a = kid(n, j)
                end if
            end do
        end function arg

        integer function dim_value(d, rk) result(v)
            integer, value :: d, rk
            if (.not. is_const_scalar(d)) call error_at(d, 'DIM must be a constant here (sfort runs one image)')
            v = int(const_int(d))
            call locate(n)
            if (v < 1 .or. v > rk) call error_at(d, 'DIM='//int_str(int(v, kind=i8))//' is out of range for corank '// &
                                                 int_str(int(rk, kind=i8)))
        end function dim_value

        subroutine become_int(v)
            integer(i8), intent(in) :: v
            integer :: x
            x = int_node(v)
            nodes(n) = nodes(x)
        end subroutine become_int

        subroutine become_array(v)
            integer(i8), intent(in) :: v(:)
            integer :: x
            x = array_node(v)
            nodes(n) = nodes(x)
        end subroutine become_array

        integer function int_node(v) result(x)
            integer(i8), intent(in) :: v
            x = new_node(N_INT, nodes(n)%line, nodes(n)%col)
            nodes(x)%name = int_str(v)
            if (v < 0) then
                ! (A negative value: -(literal).)
                nodes(x)%name = int_str(-v)
                q = new_node(N_UNARY, nodes(n)%line, nodes(n)%col)
                nodes(q)%op = OP_NEG
                nodes(q)%a = x
                x = q
            end if
        end function int_node

        integer function array_node(v) result(x)
            integer(i8), intent(in) :: v(:)
            integer :: j
            x = new_node(N_ARRAY_CONS, nodes(n)%line, nodes(n)%col)
            nodes(x)%op = BASE_INTEGER
            do j = 1, size(v)
                call add_kid(x, int_node(v(j)))
            end do
        end function array_node
    end subroutine caf_inquiry

    !> SYNC ALL, SYNC IMAGES, SYNC MEMORY and CRITICAL on one image: STAT=
    !> becomes 0 (and the images of SYNC IMAGES, if constant, must be 1).
    !> LOCK, UNLOCK and EVENT statements are not supported yet.
    module subroutine gen_caf_stmt(s)
        integer, value :: s
        integer :: j, k, list, z
        call locate(s)
        select case (nodes(s)%kind)
        case (N_LOCK)
            call gen_lock()
            return
        case (N_EVENT)
            call gen_event()
            return
        case (N_SYNC)
            list = s
            if (nodes(s)%op == 2 .and. nodes(s)%a /= 0) call check_images(nodes(s)%a)
        case default
            list = nodes(s)%a
            if (list == 0) return
        end select
        do j = 1, nkids(list)
            k = kid(list, j)
            if (nodes(k)%kind /= N_KWARG) cycle
            select case (nodes(k)%name)
            case ('stat')
                z = new_node(N_INT, nodes(k)%line, nodes(k)%col)
                nodes(z)%name = '0'
                call emit_assignment(nodes(k)%a, z)
            case ('errmsg')
                continue
            case default
                call error_at(k, 'unknown specifier '//upper(nodes(k)%name)//'=')
            end select
        end do
    contains
        !> The state of lock (or event) variable nodes(s)%a, which must be of
        !> type want: its component.
        integer function state_of(want) result(c)
            character(*), intent(in) :: want
            integer :: dt
            if (.not. is_struct(nodes(s)%a, dt)) call error_at(nodes(s)%a, 'this must be a variable of type '// &
                                                               upper(want))
            if (dtypes(dt)%name /= want) call error_at(nodes(s)%a, 'this must be a variable of type '//upper(want)// &
                                                       ', not '//dt_name(dt))
            c = new_node(N_COMPONENT, nodes(s)%line, nodes(s)%col)
            nodes(c)%a = nodes(s)%a
            nodes(c)%name = 'sfort_state'
            call canon_tree(c)
            c = canon_leaf(c)
        end function state_of

        integer function spec(nm) result(x)
            character(*), intent(in) :: nm
            integer :: q
            x = 0
            do q = 1, nkids(s)
                if (nodes(kid(s, q))%kind /= N_KWARG) then
                    call error_at(kid(s, q), 'expected a specifier, such as STAT=')
                end if
                if (nodes(kid(s, q))%name == nm) x = nodes(kid(s, q))%a
            end do
        end function spec

        integer function lit(v) result(x)
            integer, value :: v
            x = new_node(N_INT, nodes(s)%line, nodes(s)%col)
            nodes(x)%name = int_str(int(v, kind=i8))
        end function lit

        integer function logic(v) result(x)
            logical, intent(in) :: v
            x = new_node(N_LOGIC, nodes(s)%line, nodes(s)%col)
            nodes(x)%ival = merge(1, 0, v)
        end function logic

        integer function binary(op, a, b) result(x)
            integer, value :: op, a, b
            x = new_node(N_BINARY, nodes(s)%line, nodes(s)%col)
            nodes(x)%op = op
            nodes(x)%a = a
            nodes(x)%b = b
        end function binary

        !> The jump over the code that follows when condition c is false.
        integer function jump_unless(c) result(j)
            integer, value :: c
            type(val_t) :: v
            v = gen_expr(c)
            call locate(s)
            j = emit(OP_JMPF, 0, v%slot, 0, 0, 0, at_line, at_col)
        end function jump_unless

        subroutine fail_with(msg)
            character(*), intent(in) :: msg
            integer :: pc
            pc = emit(OP_FAIL_MSG, 0, new_slot(BANK_CHAR, '', .true., sval=msg), 0, 0, 0, at_line, at_col)
        end subroutine fail_with

        !> `LOCK`: an unlocked lock becomes locked (ACQUIRED_LOCK = true); one
        !> this image holds already is the error condition STAT_LOCKED, with
        !> or without ACQUIRED_LOCK (which is false only for a lock another
        !> image holds, never on one image). UNLOCK: a locked one becomes
        !> unlocked; an unlocked one is the error STAT_UNLOCKED.
        subroutine gen_lock()
            integer :: st, acq, j1, j2
            st = spec('stat')
            acq = spec('acquired_lock')
            if (spec('errmsg') /= 0) continue
            if (nodes(s)%op == 2 .and. acq /= 0) call error('ACQUIRED_LOCK= is only for LOCK')
            if (nodes(s)%op == 1) then
                j1 = jump_unless(binary(OP_NE, state_of('lock_type'), lit(0)))
                if (st /= 0) then
                    call emit_assignment(st, lit(1))
                else
                    call fail_with('LOCK of a lock variable that this image has locked already')
                end if
                j2 = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
                call patch_target(j1, prog%nc + 1)
                call emit_assignment(state_of('lock_type'), lit(1))
                if (acq /= 0) call emit_assignment(acq, logic(.true.))
                if (st /= 0) call emit_assignment(st, lit(0))
                call patch_target(j2, prog%nc + 1)
            else
                j1 = jump_unless(binary(OP_EQ, state_of('lock_type'), lit(0)))
                if (st /= 0) then
                    ! (STAT_UNLOCKED, which gfortran makes 0.)
                    call emit_assignment(st, lit(0))
                else
                    call fail_with('UNLOCK of a lock variable that is not locked')
                end if
                j2 = emit(OP_JMP, 0, 0, 0, 0, 0, at_line, at_col)
                call patch_target(j1, prog%nc + 1)
                call emit_assignment(state_of('lock_type'), lit(0))
                if (st /= 0) call emit_assignment(st, lit(0))
                call patch_target(j2, prog%nc + 1)
            end if
        end subroutine gen_lock

        !> EVENT POST adds 1 to the event's count; EVENT WAIT takes
        !> UNTIL_COUNT (at least 1) from it, which must be there already: on
        !> one image no other can post it.
        subroutine gen_event()
            integer :: st, n, j1
            st = spec('stat')
            n = spec('until_count')
            if (spec('errmsg') /= 0) continue
            if (nodes(s)%op == 1) then
                if (n /= 0) call error('UNTIL_COUNT= is only for EVENT WAIT')
                call emit_assignment(state_of('event_type'), binary(OP_ADD, state_of('event_type'), lit(1)))
            else
                if (n == 0) then
                    n = lit(1)
                else
                    ! max(UNTIL_COUNT, 1)
                    j1 = new_node(N_CALL, nodes(s)%line, nodes(s)%col)
                    nodes(j1)%name = 'max'
                    call add_kid(j1, n)
                    call add_kid(j1, lit(1))
                    n = j1
                end if
                j1 = jump_unless(binary(OP_LT, state_of('event_type'), n))
                call fail_with('EVENT WAIT for more posts than the event has: on one image, no other image '// &
                               'can post it')
                call patch_target(j1, prog%nc + 1)
                call emit_assignment(state_of('event_type'), binary(OP_SUB, state_of('event_type'), n))
            end if
            if (st /= 0) call emit_assignment(st, lit(0))
        end subroutine gen_event

        recursive subroutine check_images(x)
            integer, value :: x
            integer :: q
            if (nodes(x)%kind == N_ARRAY_CONS) then
                do q = 1, nkids(x)
                    call check_images(kid(x, q))
                end do
                return
            end if
            if (.not. is_const_scalar(x)) return
            if (const_int(x) /= 1) call error_at(x, 'image '//int_str(const_int(x))//' does not exist: '// &
                                                 'sfort runs one image')
        end subroutine check_images
    end subroutine gen_caf_stmt

end submodule sf_compiler_coarrays
