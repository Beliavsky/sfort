! Pointer assignment with bounds (F2003): lower bounds alone, p(0:) => a, and
! remapping, p(1:2, 1:3) => a, of whole arrays and sections, with run-time
! bounds, and definition through the pointer.
program pointer_bounds
implicit none
real, target :: a(6) = [1, 2, 3, 4, 5, 6], m(2, 3)
real, pointer :: p(:, :), q(:), r(:, :), s(:)
integer :: n = 3, i
m = reshape([(real(i), i = 11, 16)], [2, 3])
p(1:2, 1:3) => a
q(0:) => a
print *, p(2, 3), p(1, 2), shape(p), lbound(q), ubound(q), q(0), q(5)
r(0:1, -1:n - 2) => a(1:6)
print *, lbound(r), ubound(r), r(1, 1), sum(r)
r(1:2, 1:2) => a(3:)
print *, r, shape(r)
s(10:) => a(2:4)
print *, lbound(s), s(11), s(12)
p(-1:, 0:) => m
print *, lbound(p), ubound(p), p(0, 2)
p(0, 1) = 100
print *, m
q(1:4) => a(3:6)
q(1) = -3
print *, a
end program pointer_bounds
