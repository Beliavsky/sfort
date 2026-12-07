! Multiple subscripts (F2023) whose arrays are expressions, such as a column
! of an index table or v + 1. gfortran 17 does not have them; rfortran
! gives the values in multiple_subscripts_expr.out.
! BACKEND-SKIP: multiple subscripts of expressions (gfortran lacks them; the backend writes out only variables and constructors)
program multiple_subscripts_expr
implicit none
integer :: a(2,3), b(2,3,4), v(2) = [1, 2], i, k
integer :: idx(2,2) = reshape([1, 2, 2, 3], [2, 2])
a = reshape([(i, i = 1, 6)], [2, 3])
b = reshape([(i, i = 1, 24)], [2, 3, 4])
do k = 1, 2
   print *, a(@idx(:, k)), b(@idx(:, k), 1)
end do
print *, a(@v + 1), a(@(v * [2, 1]))
a(@idx(:, 2)) = 0
print *, a
end program multiple_subscripts_expr
