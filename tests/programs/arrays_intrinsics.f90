program arrays_intrinsics
    implicit none
    integer :: i, j, m(3, 4), e(0)
    real :: r(5)
    double precision :: a(2, 3), b(3, 2), c(2, 2), u(3)
    logical :: l(4)
    m = reshape([(i, i = 1, 12)], [3, 4])
    print *, m
    print *, sum(m), product(m(1, :)), maxval(m), minval(m)
    print *, sum(m, dim=1)
    print *, sum(m, 2), maxval(m, dim=1), minval(m, 2), product(m, 1)
    print *, count(m > 5), count(m > 5, dim=1), any(m > 11), all(m > 0), any(m > 5, 2), all(m > 1, dim=1)
    print *, maxloc(m), minloc(m), maxloc([3, 9, 2, 9]), minloc([3, 1, 1]), maxloc([5, 2, 8], dim=1)
    print *, size(m), size(m, 1), size(m, dim=2), shape(m), lbound(m), ubound(m), ubound(m, 2)
    print *, sum(m, mask=m > 6), maxval(m, mask=mod(m, 2) == 0), minval(m, m > 4), maxloc(m, mask=m < 7)
    print *, sum(e), product(e), maxval(e), minval(e), count(e > 0), any(e > 0), all(e > 0), maxloc(e)
    r = [3.5, -1.0, 2.25, 8.0, 0.5]
    print *, sum(r), product(r), maxval(r), minval(r), maxloc(r), minloc(r), sum(r, r > 0)
    print *, dot_product([1, 2, 3], [4, 5, 6]), dot_product(r(1:2), [2.0, 4.0])
    a = reshape([1d0, 2d0, 3d0, 4d0, 5d0, 6d0], [2, 3])
    b = transpose(a)
    print *, b
    c = matmul(a, b)
    print *, c
    u = [1d0, 1d0, 2d0]
    print *, matmul(a, u), matmul(u, b), matmul(transpose(a), [1d0, 0d0])
    print *, matmul(m, [1, 1, 1, 1]), matmul(reshape([1, 2, 3, 4], [2, 2]), reshape([5, 6, 7, 8], [2, 2]))
    l = [.true., .false., .true., .true.]
    print *, count(l), any(l), all(l), dot_product(l, [.false., .false., .true., .false.])
    print *, sum(sqrt(r(4:5))), maxval(abs(r)), sum(m(2, :) * 2), sum([(j**2, j = 1, 10)])
    print *, shape(reshape(m, [2, 6])), reshape(m, [6, 2])
    print *, size([1, 2, 3]), size(m(:, 2:3)), lbound(m(2:3, 3)), ubound(r(2:4))
end program arrays_intrinsics
