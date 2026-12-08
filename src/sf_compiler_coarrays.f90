! SPDX-License-Identifier: MIT
! Part of the compiler (see sf_compiler.f90): coarrays, run on one image, as
! gfortran's -fcoarray=single runs them. A coarray is an ordinary variable
! that also has a coshape; a coindexed object x[i] is x (an image index
! other than 1, known at compile time, is an error); THIS_IMAGE, NUM_IMAGES,
! the cobounds and the like are constants; SYNC statements, CRITICAL and
! the collective subroutines change nothing but STAT=.
submodule (sf_compiler) sf_compiler_coarrays
    implicit none

contains

    ! Declaration s: the coshapes of its coarrays, for symbols that exist
    ! (dummy arguments) or that add_symbol makes next.
    module subroutine note_coshapes(s)
        integer, intent(in) :: s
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

    ! Node n of a statement being compiled: its coindexed objects become the
    ! objects (an ALLOCATE's give the coarray its coshape), and a coarray
    ! inquiry becomes its value.
    module recursive subroutine caf_rewrite(n)
        integer, intent(in) :: n
        integer :: j
        if (nodes(n)%a > 0) nodes(n)%a = stripped(nodes(n)%a)
        if (nodes(n)%b > 0) nodes(n)%b = stripped(nodes(n)%b)
        if (nodes(n)%c > 0) nodes(n)%c = stripped(nodes(n)%c)
        if (nodes(n)%d > 0) nodes(n)%d = stripped(nodes(n)%d)
        do j = 1, nkids(n)
            nodes(n)%kids(j) = stripped(kid(n, j))
        end do
        if (nodes(n)%kind == N_CALL) call caf_inquiry(n)
    contains
        recursive integer function stripped(x) result(r)
            integer, intent(in) :: x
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

    ! Cosubscripts of x (of coarray id), all constants: the image they name
    ! must be 1, the one image.
    subroutine caf_check_image(x, id)
        integer, intent(in) :: x, id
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
        if (nco /= rk) call error_at(x, '"'//syms(id)%name//'" has corank '//int_str(int(rk, i8))//', but '// &
                                     int_str(int(nco, i8))//' cosubscripts are given')
        if (img /= 1) call error_at(x, 'image '//int_str(img)//' does not exist: sfort runs one image')
    end subroutine caf_check_image

    ! The cobounds of coarray id (lo, hi; the last upper one, "*", is its
    ! lower one on one image) and its corank.
    subroutine caf_cobounds(id, at, lo, hi, rk)
        integer, intent(in) :: id, at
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

    ! THIS_IMAGE, NUM_IMAGES, IMAGE_INDEX, LCOBOUND, UCOBOUND, COSHAPE,
    ! FAILED_IMAGES, STOPPED_IMAGES and IMAGE_STATUS on one image: node n
    ! becomes their value.
    subroutine caf_inquiry(n)
        integer, intent(in) :: n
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
            nodes(q)%b = array_node(lo(1:rk))
            call add_kid(k, q)
            call add_kid(r, k)
            nodes(n) = nodes(r)
        end select
    contains
        ! Argument number i, or by keyword kw, of n.
        integer function arg(i, kw) result(a)
            integer, intent(in) :: i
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
            integer, intent(in) :: d, rk
            if (.not. is_const_scalar(d)) call error_at(d, 'DIM must be a constant here (sfort runs one image)')
            v = int(const_int(d))
            call locate(n)
            if (v < 1 .or. v > rk) call error_at(d, 'DIM='//int_str(int(v, i8))//' is out of range for corank '// &
                                                 int_str(int(rk, i8)))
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

    ! SYNC ALL, SYNC IMAGES, SYNC MEMORY and CRITICAL on one image: STAT=
    ! becomes 0 (and the images of SYNC IMAGES, if constant, must be 1).
    ! LOCK, UNLOCK and EVENT statements are not supported yet.
    module subroutine gen_caf_stmt(s)
        integer, intent(in) :: s
        integer :: j, k, list, z
        call locate(s)
        select case (nodes(s)%kind)
        case (N_LOCK)
            call error('LOCK and UNLOCK are not supported yet')
        case (N_EVENT)
            call error('EVENT POST and EVENT WAIT are not supported yet')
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
        recursive subroutine check_images(x)
            integer, intent(in) :: x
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
