program n6
    implicit none
    integer :: t, n
    real :: x(50)
    integer :: s(8)
    s = 777
    call random_seed(put=s)
    do t = 1, 300
        n = 1 + mod(t * 7, 50)
        call random_number(x)
        x = (x - 0.5) * 10.0 ** mod(t, 9)
        write (*, '(es18.9)') norm2(x(1:n), dim=1)
    end do
end program n6
