program arrays_basic
    implicit none
    integer, parameter :: n = 6
    integer :: i, v(n), w(0:n-1)
    real :: x(n), y(n)
    double precision :: d(3)
    logical :: mask(n)

    do i = 1, n
        v(i) = i*i
    end do
    print *, v
    w = v - 1
    print *, w, lbound(w), ubound(w), size(w)
    x = 1.5
    y = 2*x + real(v)
    print *, y
    print *, v(2:5), v(n:1:-2), v(::3)
    v(1:3) = [10, 20, 30]
    print *, v
    v(4:) = v(:3)
    print *, v
    v(2:n) = v(1:n-1)
    print *, v
    mask = v > 15
    print *, mask
    d = [1.0d0, 2.0d0, 3.0d0]
    print *, sqrt(d), d**2, -d
    print *, v([1, 3, 5]), w(v(1:2)/10)
    y = x
    y(2) = y(2) + 1
    print *, y(1:3)
    print *, abs(v - 25), mod(v, 7), max(v, 20), min(v, 20, 15)
    print *, (v(i), i = n, 1, -1)
    print *, (i, x(i), i = 1, 2)
    print *, i
    print *, real(v, 8)/3
end program arrays_basic
