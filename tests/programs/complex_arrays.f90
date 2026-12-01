program complex_arrays
    implicit none
    complex, allocatable :: a(:), b(:, :)
    complex(8) :: c(3), d(2, 3)
    complex :: s, t(3)
    character(len=40) :: line
    integer :: i, ios
    allocate (a(5))
    a = [(cmplx(i, -i), i = 1, 5)]
    print *, a
    print *, a(2:4), a(5:1:-2)
    a(2:3) = (0.0, 0.0)
    print *, a
    where (abs(a) > 3.0) a = conjg(a)
    print *, a
    b = reshape([(cmplx(i, 0.5 * i), i = 1, 6)], [2, 3])
    print *, b(2, :)
    print *, sum(b, dim=1), product(b(:, 1))
    print *, spread(a(1), 1, 2), cshift(a, 1), eoshift(a, 2)
    print *, pack(a, real(a) > 2.0)
    print *, merge(a, -a, aimag(a) < 0.0)
    c = [complex(8) :: (1, 2), (3, 4), (5, 6)]
    d = reshape([c, 2 * c], [2, 3])
    print *, d
    print *, c(:) * (0.0d0, 1.0d0) + 1
    print *, count(real(c) > 2), any(c == (3d0, 4d0)), all(aimag(c) > 0)
    print *, [complex :: 1, (2.0, 3.0), 4.5]
    a = a + 1
    print *, a
    deallocate (a)
    allocate (a(0))
    print *, size(a), sum(a)
    read (*, *) s, t
    print *, s, t
    read (*, '(6f5.1)') t
    print *, t
    line = '(1.5, -2.5)  (3,4)'
    read (line, *) t(1:2)
    print *, t
    read (*, *, iostat=ios) s
    print *, ios
end program complex_arrays
