module geometry
    use, intrinsic :: iso_fortran_env, only: wp => real64, int64
    implicit none
    real(wp), parameter :: pi = 3.141592653589793_wp
contains
    elemental real(wp) function area(r)
        real(wp), intent(in) :: r
        area = pi * r**2
    end function area

    pure function norms(a) result(n)
        real(wp), intent(in) :: a(:, :)
        real(wp) :: n(size(a, 2))
        real(wp) :: col(size(a, 1))
        integer :: j
        do j = 1, size(a, 2)
            col = a(:, j)
            n(j) = sqrt(dot_product(col, col))
        end do
    end function norms

    pure integer(int64) function factorial(n)
        integer, intent(in) :: n
        integer :: i
        factorial = 1
        do i = 2, n
            factorial = factorial * i
        end do
    end function factorial

    pure real(wp) function twice(x)
        real(wp), intent(in) :: x
        twice = 2 * x
    end function twice

    pure logical function all_positive(x)
        real(wp), intent(in) :: x(:)
        all_positive = all(x > 0)
    end function all_positive

    pure function outer(u, v) result(m)
        real(wp), intent(in) :: u(:), v(:)
        real(wp) :: m(size(u), size(v))
        integer :: i, j
        do j = 1, size(v)
            do i = 1, size(u)
                m(i, j) = u(i) * v(j)
            end do
        end do
    end function outer
end module geometry

program more_functions
    use geometry
    implicit none
    real(wp) :: r(4), a(2, 3)
    integer :: k
    r = [1.0_wp, 2.0_wp, 0.5_wp, 3.0_wp]
    print *, area(r), sum(area(r)), area(2 * r(1)) + 1
    a = reshape([3.0_wp, 4.0_wp, 6.0_wp, 8.0_wp, 0.0_wp, 1.0_wp], [2, 3])
    print *, norms(a), maxval(norms(a))
    print *, factorial(20), [(factorial(k), k = 1, 5)]
    print *, twice(twice(1.5_wp)), twice(1.0_wp) + twice(2.0_wp), twice(r(2))
    print *, all_positive(r), all_positive(r - 1), all_positive(norms(a))
    do k = 1, int(twice(1.0_wp))
        print *, k, twice(real(k, wp))
    end do
    print *, outer([1.0_wp, 2.0_wp], [3.0_wp, 4.0_wp, 5.0_wp])
    print *, shape(outer(r, r(1:2))), sum(outer(r, r))
end program more_functions
