! Whole-array REAL expressions and reductions over arrays large enough to be
! run a block of elements at a time, including sizes that do not fill the
! last block, REAL(4) rounding, NaN in MAXVAL and MINVAL, and sections.
program vector_loops
    implicit none
    integer, parameter :: dp = kind(1.0d0)
    integer, parameter :: sizes(6) = [15, 16, 511, 512, 513, 1537]
    real(dp), allocatable :: x(:), y(:), z(:)
    real, allocatable :: s(:), t(:)
    real(dp) :: m(40, 30), w(40, 30), a, nan
    integer :: i, j, n, k
    do j = 1, size(sizes)
        n = sizes(j)
        x = [(real(i, dp)/7.0_dp, i = 1, n)]
        y = 2.5_dp*x + 1.0_dp
        z = x*x + 2.0_dp*x + 1.0_dp
        print *, n, sum(y), sum(z), product(1.0_dp + x/n)
        print *, minval(x), maxval(x), minval(z - 3*x), maxval(-z)
        y = sqrt(x) + exp(-x) - abs(sin(x))
        print *, sum(y), sum(y**2), sum(x**k_of(3)), sum(mod(x, 1.5_dp))
        y = min(x, 3.0_dp) + max(x, 2.0_dp) + sign(1.0_dp, x - 4.0_dp)
        print *, sum(y), sum(x/(1 + x)), sum(-x), sum(x**0.5_dp)
        s = [(real(i)/3.0, i = 1, n)]
        t = s*s/7.0 + 1.0/3.0
        print *, sum(t), product(1.0 + s/n), minval(t), maxval(t)
        print *, sum(real(s, dp) + x), sum(s*2.0_dp)
        ! Sections are copied first.
        y(1:n - 1) = x(2:n) + x(1:n - 1)
        print *, sum(y(1:n - 1)), sum(x(1:n:2)*3.0_dp)
        x = x*2
        print *, sum(x)
    end do
    ! 2-D arrays.
    do j = 1, 30
        do i = 1, 40
            m(i, j) = real(i - j, dp)/9.0_dp
        end do
    end do
    w = m*m - m/3
    print *, sum(w), minval(w), maxval(w), sum(w(2:39, 3:7))
    ! NaN: MAXVAL and MINVAL skip it as the element loop does.
    nan = -1.0_dp
    nan = sqrt(nan)
    x = [(real(i, dp), i = 1, 100)]
    x(50) = nan
    print *, maxval(x), minval(x)
    x(1) = nan
    print *, maxval(x), minval(x)
    ! An accumulator expression and a scalar computed from a variable.
    a = 0.5_dp
    k = 3
    x = [(real(i, dp), i = 1, 1000)]
    y = a*x**k + real(k, dp)
    print *, sum(y), sum(x)/size(x), sum(x - sum(x)/size(x))
    ! Allocatable assignment that reallocates.
    z = x(1:600)*a
    print *, size(z), sum(z)
    ! RANDOM_NUMBER fills every element with a value in [0, 1).
    call random_number(x)
    print *, all(x >= 0 .and. x < 1), count(x > 0.5_dp) > 300
    call random_number(s)
    print *, all(s >= 0 .and. s < 1)
contains
    integer function k_of(i)
        integer, intent(in) :: i
        k_of = i
    end function k_of
end program vector_loops
