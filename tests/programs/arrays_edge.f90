program edge
    implicit none
    integer, parameter :: n = 5
    real(8) :: x(n), z(3, 2)
    integer :: v(n), w(0:4), idx(3), i
    integer, allocatable :: u(:)
    x = [1d0, 2d0, 3d0, 4d0, 5d0]
    x = x - sum(x)/n
    print *, x
    v = [1, 2, 3, 4, 5]
    v = v(n:1:-1)
    print *, v
    v(2:4) = v(1:3)
    print *, v
    idx = [5, 1, 3]
    v(idx) = [50, 10, 30]
    print *, v, v(idx)
    w = v
    u = w
    print *, lbound(u), ubound(u), u
    u = w + 0
    print *, lbound(u), ubound(u)
    u(:) = 0
    print *, u, size(u)
    print *, sum(v, dim=1), maxval(v, 1), count(v > 10, 1)
    print *, [integer ::], v(3:2)
    z = reshape([1d0, 2d0, 3d0, 4d0, 5d0, 6d0], [3, 2])
    z(2, :) = z(2, :) * 10
    print *, z
    print *, sum(z(:, 2)), maxval(z(2:3, :)), size(z(1, :))
    v = [3, 1, 4, 1, 5]
    print *, v(v), v(minloc(v)), x(v(1:2))
    print *, x(1), x(n), x(n-1:n)
    print *, any([(mod(v(i), 2) == 0, i = 1, 0)]), [(v(i), i = 1, n, 2)]
end program edge
