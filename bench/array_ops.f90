! Whole-array arithmetic, a section, a reduction and a matrix product.
program array_ops
    implicit none
    integer, parameter :: n = 1000000, m = 120
    real(8), allocatable :: x(:), y(:), a(:, :), b(:, :)
    integer :: rep
    allocate (x(n), y(n), a(m, m), b(m, m))
    call random_number(x)
    do rep = 1, 10
        y = 2*x + sqrt(x)
        y(2:n) = y(2:n) - x(1:n-1)
    end do
    print *, sum(y) > 0, count(y > 1.0d0) > 0
    a = 1.0d0 / m
    b = matmul(a, a)
    print *, sum(b)
end program array_ops
