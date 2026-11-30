program main
implicit none
integer, parameter :: dp = kind(1.0d0), n = 10**5
real(kind=dp) :: x(n)
call random_number(x)
print*, minval(x) >= 0, maxval(x) < 1, abs(sum(x)/n - 0.5) < 0.01
end program main
