module kinds
    implicit none
    integer, parameter :: dp = kind(1.0d0)
end module kinds

module stats
    use kinds
    implicit none
    real(dp), parameter :: tiny_value = 1.0e-12_dp
contains
    pure function mean(x) result(m)
        real(dp), intent(in) :: x(:)
        real(dp) :: m
        m = sum(x) / size(x)
    end function mean

    pure real(dp) function variance(x)
        real(dp), intent(in) :: x(:)
        variance = sum((x - mean(x))**2) / (size(x) - 1)
    end function variance

    pure function standardize(x) result(z)
        real(dp), intent(in) :: x(:)
        real(dp) :: z(size(x))
        real(dp) :: s
        s = sqrt(variance(x))
        z = (x - mean(x)) / max(s, tiny_value)
    end function standardize

    pure function cumsum(x) result(c)
        real(dp), intent(in) :: x(:)
        real(dp), allocatable :: c(:)
        integer :: i
        allocate (c(size(x)))
        c(1) = x(1)
        do i = 2, size(x)
            c(i) = c(i - 1) + x(i)
        end do
    end function cumsum

    elemental function clip(x, lo, hi) result(y)
        real(dp), intent(in) :: x, lo, hi
        real(dp) :: y
        y = min(max(x, lo), hi)
    end function clip
end module stats

module numbers
    implicit none
contains
    pure integer function gcd(a, b)
        integer, intent(in) :: a, b
        integer :: x, y, t
        x = abs(a)
        y = abs(b)
        do while (y /= 0)
            t = mod(x, y)
            x = y
            y = t
        end do
        gcd = x
    end function gcd

    pure logical function is_prime(n)
        integer, intent(in) :: n
        integer :: d
        is_prime = .false.
        if (n < 2) return
        do d = 2, int(sqrt(real(n)))
            if (mod(n, d) == 0) return
        end do
        is_prime = .true.
    end function is_prime

    pure function primes_upto(n) result(p)
        integer, intent(in) :: n
        integer, allocatable :: p(:)
        integer :: i
        p = [integer ::]
        do i = 2, n
            if (is_prime(i)) p = [p, i]
        end do
    end function primes_upto

    pure integer function lcm(a, b)
        integer, intent(in) :: a, b
        lcm = a / gcd(a, b) * b
    end function lcm

    elemental integer function square(i)
        integer, intent(in) :: i
        square = i * i
    end function square

    pure function trace(a) result(t)
        integer, intent(in) :: a(:, :)
        integer :: t, i
        t = 0
        do i = 1, min(size(a, 1), size(a, 2))
            t = t + a(i, i)
        end do
    end function trace

    pure integer function first(v)
        integer, intent(in) :: v(0:)
        first = v(0) + lbound(v, 1) + ubound(v, 1)
    end function first
end module numbers

program use_functions
    use kinds, only: dp
    use stats
    use numbers, only: gcd, lcm, is_prime, primes_upto, sq => square, trace, first
    implicit none
    real(dp) :: x(6)
    integer :: i, m(3, 3)
    x = [2.0_dp, 4.0_dp, 4.0_dp, 4.0_dp, 5.0_dp, 7.0_dp]
    print *, mean(x), variance(x)
    print *, standardize(x)
    print *, cumsum(x), size(cumsum(x(2:4)))
    print *, clip(x, 3.0_dp, 5.0_dp), clip(10.0_dp, hi=1.0_dp, lo=0.0_dp)
    print *, gcd(84, 36), lcm(4, 6), gcd(lcm(3, 5), 10), is_prime(97), is_prime(1)
    print *, primes_upto(30)
    print *, sq(7), sq([1, 2, 3]), sum(sq([(i, i = 1, 10)]))
    m = reshape([(i, i = 1, 9)], [3, 3])
    print *, trace(m), trace(m(1:2, :)), first([5, 6, 7])
    print *, mean(x(1:3)) + mean(x(4:6)), mean([1.0_dp, 2.0_dp]) * 2
    print *, (gcd(i, 12), i = 1, 12)
end program use_functions
