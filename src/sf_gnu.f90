! SPDX-License-Identifier: MIT
!> gfortran's extension intrinsic procedures that have an exact standard
!> equivalent (IARGC, GETARG, GETENV, LNBLNK, DFLOAT, DREAL, LSHIFT, RSHIFT,
!> LGAMMA, DGAMMA, the Bessel functions BESJ0 and the like, IMAG, IMAGPART,
!> REALPART, COMPLEX, SIZEOF, AND, OR, XOR, EXIT,
!> FLUSH), rewritten in the syntax tree into that
!> equivalent wherever the name is not one of the program's own. The
!> compiler and the Fortran backend both work on the standard form, so
!> --emit-fortran translates them into standard Fortran. (Under -std= they
!> are errors, reported before the rewrite.) See docs/gnu-extensions.md.
module sf_gnu
    use sf_ast
    implicit none
    private
    public :: gnu_standard_form, gnu_bitwise, gnu_function

contains

    !> Rewrite reference n (an N_CALL or N_CALL_STMT naming no procedure or
    !> variable of the program) to a GNU extension into its standard
    !> equivalent, in place. AND, OR and XOR depend on their arguments' type:
    !> see gnu_bitwise.
    subroutine gnu_standard_form(n)
        integer, value :: n
        integer :: k, q, s
        if (nodes(n)%kind == N_CALL) then
            select case (nodes(n)%name)
            case ('iargc')
                if (nkids(n) == 0) nodes(n)%name = 'command_argument_count'
            case ('lnblnk')
                nodes(n)%name = 'len_trim'
            case ('dfloat')
                nodes(n)%name = 'dble'
            case ('dreal')
                nodes(n)%name = 'real'
            case ('lshift')
                nodes(n)%name = 'shiftl'
            case ('rshift')
                ! (An arithmetic shift: the sign bit is copied in.)
                nodes(n)%name = 'shifta'
            case ('lgamma', 'algama', 'dlgama')
                nodes(n)%name = 'log_gamma'
            case ('dgamma')
                nodes(n)%name = 'gamma'
            case ('complex')
                ! COMPLEX(X, Y): of the kind of the more precise REAL
                ! argument (default COMPLEX for two INTEGERs), which is
                ! CMPLX(X, Y, KIND(X + Y)).
                if (nkids(n) /= 2) return
                if (nodes(kid(n, 1))%kind == N_KWARG .or. nodes(kid(n, 2))%kind == N_KWARG) return
                nodes(n)%name = 'cmplx'
                s = new_node(N_BINARY, nodes(n)%line, nodes(n)%col)
                nodes(s)%op = OP_ADD
                k = copy_of(kid(n, 1))
                call set_a(s, k)
                k = copy_of(kid(n, 2))
                call set_b(s, k)
                k = new_node(N_CALL, nodes(n)%line, nodes(n)%col)
                nodes(k)%name = 'kind'
                call add_kid(k, s)
                call add_kid(n, k)
            case ('sizeof')
                ! SIZEOF(X), the bytes of X: STORAGE_SIZE(X, 8) / 8 times
                ! its number of elements, PRODUCT(SHAPE(X, KIND=8)) (1 for
                ! a scalar), an INTEGER(8) as gfortran's.
                if (nkids(n) /= 1) return
                if (nodes(kid(n, 1))%kind == N_KWARG) return
                s = new_node(N_BINARY, nodes(n)%line, nodes(n)%col)
                nodes(s)%op = OP_DIV
                k = intrinsic_of('storage_size', copy_of(kid(n, 1)), n)
                call add_kid(k, int_literal('8', n))
                call set_a(s, k)
                k = int_literal('8', n)
                call set_b(s, k)
                q = intrinsic_of('shape', copy_of(kid(n, 1)), n)
                k = new_node(N_KWARG, nodes(n)%line, nodes(n)%col)
                nodes(k)%name = 'kind'
                call set_a(k, int_literal('8', n))
                call add_kid(q, k)
                q = intrinsic_of('product', q, n)
                nodes(n)%kind = N_BINARY
                nodes(n)%op = OP_MUL
                nodes(n)%nk = 0
                nodes(n)%a = s
                nodes(n)%b = q
            case ('imag', 'imagpart')
                nodes(n)%name = 'aimag'
            case ('realpart')
                ! (Of the argument's kind, as REAL of a COMPLEX is.)
                nodes(n)%name = 'real'
            case ('besj0', 'dbesj0')
                nodes(n)%name = 'bessel_j0'
            case ('besj1', 'dbesj1')
                nodes(n)%name = 'bessel_j1'
            case ('besjn', 'dbesjn')
                nodes(n)%name = 'bessel_jn'
            case ('besy0', 'dbesy0')
                nodes(n)%name = 'bessel_y0'
            case ('besy1', 'dbesy1')
                nodes(n)%name = 'bessel_y1'
            case ('besyn', 'dbesyn')
                nodes(n)%name = 'bessel_yn'
            end select
        else if (nodes(n)%kind == N_CALL_STMT .and. nodes(n)%a == 0) then
            select case (nodes(n)%name)
            case ('getarg')
                ! GETARG(POS, VALUE): the argument number POS, or blanks.
                nodes(n)%name = 'get_command_argument'
                do q = 1, nkids(n)
                    k = kid(n, q)
                    if (nodes(k)%kind == N_KWARG .and. nodes(k)%name == 'pos') nodes(k)%name = 'number'
                end do
            case ('getenv')
                ! GETENV(NAME, VALUE): the variable's value, or blanks.
                nodes(n)%name = 'get_environment_variable'
            case ('exit')
                ! EXIT([STATUS]): the program ends with that exit status,
                ! without a message, as STOP with QUIET= (F2018) does.
                if (nkids(n) > 1) return
                k = 0
                if (nkids(n) == 1) then
                    k = kid(n, 1)
                    if (nodes(k)%kind == N_KWARG) then
                        if (nodes(k)%name /= 'status') return
                        k = nodes(k)%a
                    end if
                end if
                nodes(n)%kind = N_STOP
                nodes(n)%nk = 0
                nodes(n)%ival = 0
                nodes(n)%a = k
                nodes(n)%b = 0
                if (k /= 0) then
                    q = new_node(N_LOGIC, nodes(n)%line, nodes(n)%col)
                    nodes(q)%ival = 1
                    call set_b(n, q)
                end if
            case ('flush')
                ! FLUSH(UNIT): the FLUSH statement (F2003). (Without a unit,
                ! gfortran flushes every unit; sfort leaves it as a call.)
                if (nkids(n) /= 1) return
                k = kid(n, 1)
                if (nodes(k)%kind == N_KWARG) then
                    if (nodes(k)%name /= 'unit') return
                    k = nodes(k)%a
                end if
                nodes(n)%kind = N_IOCTL
                nodes(n)%nk = 0
                q = new_node(N_KWARG, nodes(n)%line, nodes(n)%col)
                nodes(q)%name = 'unit'
                nodes(q)%a = k
                call add_kid(n, q)
            end select
        end if
    end subroutine gnu_standard_form

    !> A reference to intrinsic name with the one argument x, at the position
    !> of node at.
    integer function intrinsic_of(name, x, at) result(c)
        character(*), intent(in) :: name
        integer, value :: x, at
        c = new_node(N_CALL, nodes(at)%line, nodes(at)%col)
        nodes(c)%name = name
        call add_kid(c, x)
    end function intrinsic_of

    !> The INTEGER literal text, at the position of node at.
    integer function int_literal(text, at) result(c)
        character(*), intent(in) :: text
        integer, value :: at
        c = new_node(N_INT, nodes(at)%line, nodes(at)%col)
        nodes(c)%name = text
    end function int_literal

    !> A deep copy of the tree at n (0 for none), as the parser's clone.
    recursive integer function copy_of(n) result(c)
        integer, value :: n
        integer :: j, x
        c = 0
        if (n == 0) return
        c = new_node(nodes(n)%kind, nodes(n)%line, nodes(n)%col)
        nodes(c) = nodes(n)
        x = copy_of(nodes(n)%a)
        nodes(c)%a = x
        x = copy_of(nodes(n)%b)
        nodes(c)%b = x
        ! (In N_TYPEDEF and N_FUNCTION, c is a flag or a base type, not a node.)
        if (nodes(n)%kind /= N_TYPEDEF .and. nodes(n)%kind /= N_FUNCTION) then
            x = copy_of(nodes(n)%c)
            nodes(c)%c = x
        end if
        x = copy_of(nodes(n)%d)
        nodes(c)%d = x
        x = copy_of(nodes(n)%branches)
        nodes(c)%branches = x
        do j = 1, nkids(n)
            x = copy_of(kid(n, j))
            nodes(c)%kids(j) = x
        end do
    end function copy_of

    !> Whether name is a function of gfortran's that gnu_standard_form
    !> rewrites into a standard one (IARGC and the like), or that sfort
    !> provides itself (ETIME, RAND, ...), so that a type declaration of it,
    !> "INTEGER IARGC", "REAL ETIME", gives that function's type, as in
    !> gfortran.
    logical function gnu_function(name)
        character(*), intent(in) :: name
        select case (name)
        case ('iargc', 'lnblnk', 'dfloat', 'dreal', 'lshift', 'rshift', 'lgamma', 'algama', 'dlgama', &
              'imag', 'imagpart', 'realpart', 'dgamma', 'complex', &
              'besj0', 'besj1', 'besjn', 'besy0', 'besy1', 'besyn', 'dbesj0', 'dbesj1', 'dbesjn', 'dbesy0', &
              'dbesy1', 'dbesyn', 'etime', 'dtime', 'second', 'rand', 'irand', 'time', 'time8', 'ctime', 'fdate', 'loc', 'sizeof')
            gnu_function = .true.
        case default
            gnu_function = .false.
        end select
    end function gnu_function

    !> AND(I, J), OR(I, J) and XOR(I, J), reference n: of INTEGER arguments
    !> IAND, IOR and IEOR; of LOGICAL ones (logical true) the operators
    !> .AND., .OR. and .NEQV., n becoming that operation.
    subroutine gnu_bitwise(n, logical)
        integer, value :: n
        logical, intent(in) :: logical
        integer :: i, j
        if (nkids(n) /= 2) return
        if (.not. logical) then
            select case (nodes(n)%name)
            case ('and'); nodes(n)%name = 'iand'
            case ('or'); nodes(n)%name = 'ior'
            case ('xor'); nodes(n)%name = 'ieor'
            end select
            return
        end if
        i = kid(n, 1)
        j = kid(n, 2)
        if (nodes(i)%kind == N_KWARG) i = nodes(i)%a
        if (nodes(j)%kind == N_KWARG) j = nodes(j)%a
        select case (nodes(n)%name)
        case ('and'); nodes(n)%op = OP_AND
        case ('or'); nodes(n)%op = OP_OR
        case ('xor'); nodes(n)%op = OP_NEQV
        end select
        nodes(n)%kind = N_BINARY
        nodes(n)%nk = 0
        nodes(n)%a = i
        nodes(n)%b = j
    end subroutine gnu_bitwise

end module sf_gnu
