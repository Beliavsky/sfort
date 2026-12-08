! Title: Multiple subscripts
! Standard: Fortran 2023
! a(@v) uses the elements of the integer array v as the subscripts of a,
! so code can index an array of any rank with a computed position.
program multiple_subscripts
implicit none
integer :: a(3, 4), i, j
integer :: where(2)
a = reshape([(i, i = 1, 12)], [3, 4])
where = maxloc(a, mask=mod(a, 5) == 0)
print '(a, 2(1x, i0), a, i0)', 'last multiple of 5 at', where, ': ', a(@where)
do j = 1, 4
   where = [mod(j, 3) + 1, j]
   a(@where) = 0
end do
do i = 1, 3
   print '(4i4)', a(i, :)
end do
end program multiple_subscripts
