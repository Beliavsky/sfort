! A module compiled by gfortran into a library ("!$sfort native") and called
! from interpreted code: array, scalar, OPTIONAL, REAL(4), COMPLEX and
! INTEGER arguments, function results, output from native code, sections.
module kinds
    implicit none
    integer, parameter :: dp = kind(1.0d0)
end module kinds

!$sfort native
module kernels
    use kinds
    implicit none
    private
    public :: axpy, total, stats, scale4, count_pos, poly, norm2c, fill_sq
contains
    subroutine axpy(a, x, y)
        real(dp), intent(in) :: a, x(:)
        real(dp), intent(inout) :: y(:)
        y = y + a*x
    end subroutine axpy

    function total(x) result(s)
        real(dp), intent(in) :: x(:)
        real(dp) :: s
        s = sum(x)
    end function total

    subroutine stats(x, xmean, xsd, n)
        real(dp), intent(in) :: x(:)
        real(dp), intent(out) :: xmean
        real(dp), intent(out), optional :: xsd
        integer, intent(out) :: n
        n = size(x)
        xmean = sum(x)/n
        if (present(xsd)) xsd = sqrt(sum((x - xmean)**2)/(n - 1))
    end subroutine stats

    subroutine scale4(x, f)
        real, intent(inout) :: x(:, :)
        real, intent(in) :: f
        x = x*f
    end subroutine scale4

    integer function count_pos(x)
        real(dp), intent(in) :: x(:)
        count_pos = count(x > 0)
    end function count_pos

    function poly(n) result(s)
        integer, intent(in) :: n
        real(dp) :: s, x
        integer :: i
        x = 0.25_dp
        s = 0
        do i = 1, n
            x = 0.999999_dp*x + 0.000001_dp
            s = s + x*x + 2.0_dp*x + 1.0_dp
        end do
        s = s/n
    end function poly

    complex(dp) function norm2c(z)
        complex(dp), intent(in) :: z(3)
        norm2c = sum(z*z)
    end function norm2c

    function fill_sq(n) result(v)
        integer, intent(in) :: n
        integer :: v(n)
        integer :: i
        v = [(i*i, i = 1, n)]
        print *, 'fill_sq called with', n
    end function fill_sq
end module kernels

program main
    use kinds
    use kernels
    implicit none
    real(dp) :: x(5), y(5), m, sd
    real :: a(2, 3)
    integer :: n, i
    complex(dp) :: z(3)
    x = [1.0_dp, -2.0_dp, 3.0_dp, 4.0_dp, -5.0_dp]
    y = 1
    call axpy(2.0_dp, x, y)
    print *, y
    print *, total(x), count_pos(x)
    call stats(x, m, sd, n)
    print *, m, sd, n
    call stats(x, m, n=n)
    print *, m, n
    a = reshape([(real(i), i = 1, 6)], [2, 3])
    call scale4(a, 0.1)
    print *, a
    print *, poly(1000000)
    z = [(1.0_dp, 2.0_dp), (0.0_dp, 1.0_dp), (3.0_dp, 0.0_dp)]
    print *, norm2c(z)
    n = 4
    n = sum(fill_sq(n))
    print *, n
    call axpy(1.0_dp, x(2:4), y(1:3))
    print *, y
end program main
