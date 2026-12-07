! MAXLOC, MINLOC and FINDLOC with DIM= on arrays of rank 2 and 3, with MASK=
! (an array or a scalar), BACK=, CHARACTER and LOGICAL arrays, DIM= as a
! variable, and NaNs.
program location_dim
implicit none
integer :: m(2,3) = reshape([3,1,4,1,5,9],[2,3]), c(3,2,2), i, k
real :: r(2,3) = reshape([1.,7.,7.,2.,0.,7.],[2,3])
character(len=2) :: s(2,2) = reshape(['bb','aa','cc','aa'],[2,2])
logical :: l(2,2) = reshape([.true.,.false.,.false.,.true.],[2,2])
c = reshape([(mod(i*7, 5), i = 1, 12)], [3, 2, 2])
k = 2
print *, maxloc(m, dim=1), minloc(m, dim=2), findloc(m, 1, dim=1)
print *, maxloc(r, 2), maxloc(r, 2, back=.true.), minloc(r, dim=1, mask=r > 1.5)
print *, maxloc(c, dim=3), minloc(c, k), findloc(c, 3, dim=1, back=.true.)
print *, maxloc(s, 1), minloc(s, 2), findloc(s, 'aa', 2), findloc(l, .true., dim=1)
print *, maxloc(m, dim=1, mask=m > 100), findloc(r, 7, dim=2), findloc(r, 7.0, 1, mask=.false.)
print *, shape(maxloc(c, dim=2)), maxloc([3, 9, 9], dim=1)
end program location_dim
