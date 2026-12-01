program repl_session
integer, parameter :: n = 10**6
real :: x(n)
real :: y(n)
call random_number(x)
y = x**2
print*,sum(x**2)/n,sum(y)/n
end program repl_session
