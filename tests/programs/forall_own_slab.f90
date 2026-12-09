! FORALL assignments to sections (and elements) whose right side or mask
! reads only the slab the same index values assign: done as nested loops.
program forall_sections
implicit none
integer, parameter :: n1 = 3, n2 = 4
real :: x(n1, n2), y(n1), s(n2), a(5), b(4, 4), c(6)
integer :: i, j
x = reshape([(real(i), i = 1, n1*n2)], [n1, n2])
y = [10.0, 20.0, 30.0]
s = [1.0, 2.0, 3.0, 4.0]
! The same section on both sides: each iteration reads what it assigns.
forall (i = 1:n2) x(:, i) = 0.5 * y + 2 * x(:, i)
print '(4f8.2)', transpose(x)
forall (i = 1:n2) x(:, i) = x(:, i) * s(i)
print '(4f8.2)', transpose(x)
! With a mask using the same section, and a section with bounds.
forall (i = 1:n2, sum(x(:, i)) > 200) x(2:3, i) = -x(2:3, i)
print '(4f8.2)', transpose(x)
! Rows of b, upper triangle from the diagonal.
b = reshape([(real(i), i = 1, 16)], [4, 4])
forall (i = 1:4) b(i, i:4) = b(i, i:4) + 100
print '(4f8.1)', transpose(b)
! Still two passes (other elements read): shifts.
a = [1.0, 2.0, 3.0, 4.0, 5.0]
forall (i = 2:5) a(i) = a(i - 1)
print '(5f6.1)', a
c = [1.0, 2.0, 3.0, 4.0, 5.0, 6.0]
forall (i = 1:5) c(i) = c(i) + c(i + 1)
print '(6f6.1)', c
end program forall_sections
