program arrays_allocatable
    implicit none
    integer, allocatable :: v(:), m(:, :)
    real(8), allocatable :: x(:)
    integer :: i, ierr
    print *, allocated(v)
    allocate (v(5))
    print *, allocated(v), size(v)
    v = [(10*i, i = 1, 5)]
    print *, v
    deallocate (v)
    print *, allocated(v)
    v = [1, 2, 3]
    print *, v, size(v), lbound(v), ubound(v)
    v = [v, 4, 5]
    print *, v, size(v)
    v = v(5:1:-1)
    print *, v
    allocate (m(0:2, -1:1))
    m = 7
    m(0, :) = [1, 2, 3]
    print *, m, lbound(m), ubound(m), shape(m)
    allocate (m(2, 2), stat=ierr)
    print *, ierr /= 0
    deallocate (m, stat=ierr)
    print *, ierr, allocated(m)
    deallocate (m, stat=ierr)
    print *, ierr /= 0
    allocate (x(0))
    print *, size(x), sum(x)
    x = [1.5d0, 2.5d0]
    x = x * 2
    print *, x
    m = reshape([(i, i = 1, 6)], [2, 3])
    print *, m, shape(m)
    v = sum(m, dim=1)
    print *, v
    v = m(2, :)
    print *, v
end program arrays_allocatable
