! SFORT-OPTIONS: --procedure-interfaces=functions --keep-unused
! --procedure-interfaces=functions: a dummy procedure that no call of the
! file reaches and that is called as a function gets an abstract interface
! assumed from how it is called, not PURE, each argument INTENT(IN), so
! that a library's users may pass any function so declared (INTENT is a
! characteristic the procedure passed must match, purity is not); the
! procedure calling it is then not PURE. A dummy subroutine gets one too, an
! argument IN where what is passed cannot be changed, else INOUT (apply's
! s), and so does one passed a whole explicit-shape array whose bounds are
! constants or arguments of the call (vsum's g, x(2)): the procedures
! passed must declare their dummies with those bounds, as an interface's
! dummy must have the shape of the actual procedure's.
function midpoint(f, a, b, n)
    implicit none
    integer, parameter :: rk = kind(1.0d+00)
    real(kind=rk), external :: f
    real(kind=rk) :: a, b, h, midpoint
    integer :: i, n
    h = (b - a)/n
    midpoint = 0.0d+00
    do i = 1, n
        midpoint = midpoint + h*f(a + (i - 0.5d+00)*h, i)
    end do
end function midpoint

subroutine apply(s, x, y)
    implicit none
    integer, parameter :: rk = kind(1.0d+00)
    external :: s
    real(kind=rk) :: x, y
    call s(x, y)
end subroutine apply

function vsum(g, x)
    implicit none
    integer, parameter :: rk = kind(1.0d+00)
    real(kind=rk), external :: g
    real(kind=rk) :: vsum, x(2)
    vsum = g(x)
end function vsum

program proc_ifaces_functions
    implicit none
    print *, 'library only'
end program proc_ifaces_functions
! EMIT-CONTAINS: function dp_fn_dp_int(a1, a2) result(r)
! EMIT-CONTAINS: real(kind=dp) :: r
! EMIT-CONTAINS: real(kind=dp), intent(in) :: a1
! EMIT-CONTAINS: integer, intent(in) :: a2
! EMIT-CONTAINS: procedure(dp_fn_dp_int) :: f
! EMIT-CONTAINS: function midpoint(f, a, b, n) result(midpoint_res)
! EMIT-CONTAINS: procedure(sub_dp_dp) :: s
! EMIT-CONTAINS: real(kind=dp), intent(inout) :: a2
! EMIT-LACKS: pure real(kind=dp) function dp_fn_dp_int
! EMIT-LACKS: pure function midpoint
! EMIT-CONTAINS: procedure(dp_fn_dpv) :: g
! EMIT-CONTAINS: real(kind=dp), intent(in) :: a1(2)
