! SPDX-License-Identifier: MIT
!> gfortran's extension intrinsic procedures that have an exact standard
!> equivalent (IARGC, GETARG, GETENV, LNBLNK, DFLOAT, DREAL, LSHIFT, RSHIFT,
!> AND, OR, XOR, EXIT, FLUSH), rewritten in the syntax tree into that
!> equivalent wherever the name is not one of the program's own. The
!> compiler and the Fortran backend both work on the standard form, so
!> --emit-fortran translates them into standard Fortran. (Under -std= they
!> are errors, reported before the rewrite.) See docs/gnu-extensions.md.
module sf_gnu
    use sf_ast
    implicit none
    private
    public :: gnu_standard_form, gnu_bitwise

contains

    !> Rewrite reference n (an N_CALL or N_CALL_STMT naming no procedure or
    !> variable of the program) to a GNU extension into its standard
    !> equivalent, in place. AND, OR and XOR depend on their arguments' type:
    !> see gnu_bitwise.
    subroutine gnu_standard_form(n)
        integer, value :: n
        integer :: k, q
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
