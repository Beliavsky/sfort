! Backend: a section that is all of an explicit-shape array, x(1:n) of
! x(n) with n a dummy the procedure does not change or a constant, is
! written as the array; other sections stay (an element's column, the
! string of a substring, a lower bound other than 1, a bound that is a
! module variable or is changed, a part of the array).
module m
    implicit none
    integer :: g = 3
contains
    subroutine s(n, x, f, a, m2, c, y, z)
        integer :: n, m2
        real :: x(n), f(n), a(m2, n), y(0:n), z(g)
        character(len=4) :: c(n)
        integer, parameter :: k = 4
        real :: w(k), v(n)
        f(1:n) = 2*x(1:n)
        a(1:m2, 1:n) = 1.0
        a(1:m2, 1) = 2.0
        c(1:n)(2:3) = 'ab'
        y(0:n) = 1.0
        z(1:g) = 0.0
        w(1:k) = 1.0
        v(:) = x(1:n-1+1)
        print *, sum(f(1:n)), a(1:m2,1:n), w(1:), x(2:n), c(1:n)
    end subroutine s
    subroutine t(n, x)
        integer :: n
        real :: x(n)
        n = n - 1
        x(1:n) = 0.0
    end subroutine t
end module m
program p
    use m
    real :: x(3), f(3), a(2,3), y(0:3), z(3)
    character(len=4) :: c(3)
    integer :: n3
    x = [1., 2., 3.]
    c = 'wxyz'
    call s(3, x, f, a, 2, c, y, z)
    n3 = 3
    call t(n3, x)
    print *, x
end program p
! EMIT-CONTAINS: f = 2*x
! EMIT-CONTAINS: a = 1.0
! EMIT-CONTAINS: a(1:m2, 1) = 2.0
! EMIT-CONTAINS: c(1:n)(2:3) = 'ab'
! EMIT-CONTAINS: y(0:n) = 1.0
! EMIT-CONTAINS: z(1:g) = 0.0
! EMIT-CONTAINS: w = 1.0
! EMIT-CONTAINS: print *, sum(f), a, w, x(2:n), c
! EMIT-CONTAINS: x(1:n) = 0.0
