program n2
    implicit none
    integer :: t, n, i
    real :: x(50), m(6, 7)
    real(8) :: d(50), dm(5, 9)
    integer :: s(8)
    s = 12345
    call random_seed(put=s)
    do t = 1, 200
        n = 1 + mod(t * 7, 50)
        call random_number(x)
        call random_number(d)
        x = (x - 0.5) * 10.0 ** mod(t, 9)
        d = (d - 0.5d0) * 10d0 ** (mod(t, 40) - 20)
        write (*, '(2es26.17)') norm2(x(1:n)), norm2(d(1:n))
    end do
    call random_number(m)
    call random_number(dm)
    write (*, '(7es16.8)') norm2(m, 1), norm2(m, 2)
    write (*, '(5es26.17)') norm2(dm, 2), norm2(dm, 1)
end program n2
