subroutine resid(n, x, f)
    implicit none
    integer n
    double precision x(n), f(n)
    integer i
    do i = 1, n
        f(i) = x(i) - dble(i)
    end do
end subroutine resid

program main
    implicit none
    external resid
    double precision :: x(3), f(3)
    x = [4.0d0, 4.0d0, 4.0d0]
    call solve(resid, 3, x, f)
    print '(3f8.4)', x
    print '(3f8.4)', f
end program main
