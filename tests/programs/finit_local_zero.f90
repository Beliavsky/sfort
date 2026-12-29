! -finit-local-zero: local variables of every type start as zero, on each
! entry to a procedure: scalars, automatic arrays and CHARACTER of a length
! given by a dummy, in a RECURSIVE function, in a BLOCK, and those typed
! implicitly (set on entry by code after the body).
program finit_local_zero
    integer :: n
    real :: r
    logical :: l
    call s(3, 2)
    call s(2, 1)
    print *, f(3), f(1)
    print *, n, r, l
    block
        integer :: kb
        print *, kb
    end block
    call acc(2)
    call acc(3)
contains
    subroutine s(m, k)
        integer, intent(in) :: m, k
        real :: a(m)
        character(len=m) :: t
        character(len=2) :: u
        integer :: j
        complex :: z
        double precision :: d(2)
        print *, a, iachar(t(1:1)), iachar(u(2:2)), j, k, z, d
        a = 1; j = 9; t = 'x'; u = 'yy'; z = 1; d = 2
    end subroutine s

    recursive integer function f(k) result(r)
        integer, intent(in) :: k
        integer :: loc
        if (k > 1) then
            r = f(k - 1) + loc
        else
            r = loc
        end if
        loc = 100
    end function f

    subroutine acc(m)
        integer, intent(in) :: m
        do i = 1, m
            total = total + i
        end do
        print *, total, i
    end subroutine acc
end program finit_local_zero
! SFORT-OPTIONS: -finit-local-zero --implicit-typing
