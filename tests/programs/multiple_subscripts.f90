! Multiple subscripts (F2023): a(@v) is a(v(1), v(2), ...), alone or with
! other subscripts, from a variable (of any lower bound) or an array
! constructor, and @lo:hi:stride gives sections; as values and as variables.
! gfortran 17 does not have them; rfortran gives the values in
! multiple_subscripts.out.
program multiple_subscripts
implicit none
integer :: a(2,3), b(2,3,4), v(2) = [2, 3], w(3), lo(2), hi(2), i
integer :: z(0:1) = [1, 3]
integer, allocatable :: av(:)
a = reshape([(i, i = 1, 6)], [2, 3])
b = reshape([(i, i = 1, 24)], [2, 3, 4])
print *, a(@v), a(@[1, 2]), a(@[2, 1]), a(@z)
a(@v) = 0
print *, a
w = [2, 3, 4]
print *, b(@w), b(1, @v), b(@v, 4), b(@[1], @[2, 3])
av = [1, 3, 2]
print *, b(@av)
lo = [1, 2]
hi = [2, 3]
print *, a(@lo:hi)
print *, b(@lo:hi:[1, 1], 3)
print *, sum(a(@[1, 1]:[2, 3]:[1, 2]))
b(@[2, 3, 4]) = -1
b(@lo:hi, 1) = 100
print *, b(2, 3, 4), b(:, :, 1)
end program multiple_subscripts
! (The backend: v(1) where v's lower bound is 1 as declared, lbound otherwise.)
! EMIT-CONTAINS: a(v(1), v(2))
! EMIT-CONTAINS: z(lbound(z, dim=1) + 1)
! EMIT-CONTAINS: av(lbound(av, dim=1) + 2)
