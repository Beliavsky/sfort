! Statement functions (F77): several dummies, dummies named like variables
! of the program, results converted to the function's type, references
! inside references and to earlier statement functions, in implied-DO
! loops and internal procedures, with IMPLICIT typing in a subroutine.
program f77_statement_functions
implicit none
real :: area, r, x, y, hyp, avg, a, b, c
integer :: isq, n, k
logical :: between
area(r) = 3.14159 * r * r
hyp(x, y) = sqrt(x**2 + y**2)
avg(a, b, c) = (a + b + c) / 3
isq(n) = n * n + area(real(n))
between(x, a, b) = x >= a .and. x <= b
x = 100.0
k = 3
print *, area(2.0), hyp(3.0, 4.0), avg(1.0, 2.0, 4.5)
print *, isq(k), isq(k + 1), x
print *, between(1.5, 1.0, 2.0), between(x, 0.0, 1.0)
print *, area(hyp(3.0, 4.0)), [(isq(n), n = 1, 4)]
call sub(2.0d0)
call inner()
contains
subroutine inner()
   print *, 'inner', area(1.0)
end subroutine inner
end program f77_statement_functions
subroutine sub(t)
implicit double precision (a-h, o-z)
f(t, u) = t * u + 1
g(s) = f(s, s) * 2
print *, f(t, 3.0d0), g(t)
end subroutine sub
