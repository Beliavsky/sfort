! SFORT-OPTIONS: --assumed-shape-wrappers
! With --assumed-shape-wrappers a module <module>_as follows the module of
! procedures: for each procedure with explicit-shape dummies whose bounds
! are dummies, a wrapper taking the arrays assumed shape, the bounds from
! their sizes (a rank-2 array with its leading dimension, a lower bound of
! 0, a bound two arrays share, checked), and a generic interface of both
! forms. Not a procedure with a bound that is an expression (x(2*n)) or a
! dummy that changes, nor an assumed-size array; those are listed.
subroutine total(n, x, s)
    implicit none
    integer, intent(in) :: n
    real, intent(in) :: x(n)
    real, intent(out) :: s
    s = sum(x)
end subroutine total

subroutine axpy(n, a, x, y)
    implicit none
    integer, intent(in) :: n
    real, intent(in) :: a, x(n)
    real, intent(inout) :: y(n)
    y = y + a*x
end subroutine axpy

subroutine colsum(lda, m, n, a, c)
    implicit none
    integer, intent(in) :: lda, m, n
    real, intent(in) :: a(lda, n)
    real, intent(out) :: c(n)
    integer :: j
    do j = 1, n
        c(j) = sum(a(1:m, j))
    end do
end subroutine colsum

real function poly(n, c, x)
    implicit none
    integer, intent(in) :: n
    real, intent(in) :: c(0:n), x
    integer :: i
    poly = c(n)
    do i = n - 1, 0, -1
        poly = poly*x + c(i)
    end do
end function poly

subroutine twice(n, x)
    implicit none
    integer, intent(in) :: n
    real, intent(inout) :: x(2*n)
    x = 2.0*x
end subroutine twice

subroutine starred(n, x)
    implicit none
    integer, intent(in) :: n
    real, intent(inout) :: x(*)
    x(1:n) = 0.0
end subroutine starred

program shape_wrappers
    implicit none
    real :: x(4), y(4), a(3, 2), c(2), s, p
    real, external :: poly
    x = [1.0, 2.0, 3.0, 4.0]
    y = 1.0
    call total(4, x, s)
    call axpy(4, 2.0, x, y)
    a = reshape([1.0, 2.0, 3.0, 4.0, 5.0, 6.0], [3, 2])
    call colsum(3, 3, 2, a, c)
    p = poly(2, [1.0, 2.0, 3.0], 2.0)
    call twice(2, x)
    call starred(1, y)
    print *, s, y, c, p, x
end program shape_wrappers
! EMIT-CONTAINS: module backend_shape_wrappers_procs_as
! EMIT-CONTAINS: module procedure total_es, total_as
! EMIT-CONTAINS: use backend_shape_wrappers_procs, only: twice, starred
! EMIT-CONTAINS: use backend_shape_wrappers_procs, only: total_es => total, axpy_es => axpy
! EMIT-CONTAINS: call total_es(n, x, s)
! EMIT-CONTAINS: subroutine total_as(x, s)
! EMIT-CONTAINS: real, intent(in) :: x(:)
! EMIT-CONTAINS: n = size(x, dim=1)
! EMIT-CONTAINS: if (size(y, dim=1) /= n) error stop
! EMIT-CONTAINS: subroutine colsum_as(m, a, c)
! EMIT-CONTAINS: lda = size(a, dim=1)
! EMIT-CONTAINS: function poly_as(c, x) result(poly_as_res)
! EMIT-CONTAINS: n = size(c, dim=1) - 1
! EMIT-CONTAINS: twice: a bound of x is an expression
! EMIT-CONTAINS: starred: x is assumed size
