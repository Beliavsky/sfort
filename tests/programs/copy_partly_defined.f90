! An assignment that only copies a variable, or a section of one, copies the
! elements not yet defined without an error: the error comes only if one of
! them is used (tests/errors/copy_undefined_used.f90). Burkardt's codes copy
! partly filled arrays whole (linpack_bench: ALU(1:lda,1:n) = A(1:lda,1:n),
! with row lda never set), as do the scalar swaps of others.
program copy_partly_defined
    implicit none
    integer, parameter :: lda = 4, n = 3
    real :: a(lda, n), alu(lda, n), w(5), v(5)
    integer :: i, j, k, m, t
    character(len=3) :: s(3), r(3)
    real :: z(0:3)
    real, allocatable :: b(:), c(:)
    do j = 1, n
        do i = 1, n
            a(i, j) = i + 10 * j
        end do
    end do
    alu(1:lda, 1:n) = a(1:lda, 1:n)
    print *, alu(1:n, 1:n)
    alu = a
    print *, alu(2, :n)
    w(1:2) = [1.0, 2.0]
    v = w
    v(2:5) = v(1:4)
    print *, v(1:3)
    s(1) = 'ab'
    s(3) = 'xyz'
    r = s
    print *, r(1), ' ', r(3)
    z(0) = 7.0
    z(2) = 9.0
    b = z
    print *, lbound(b), ubound(b), b(0), b(2)
    c = z(1:3)
    print *, lbound(c), size(c), c(2)
    k = 5
    t = m
    m = k
    k = t
    print *, m
end program copy_partly_defined
