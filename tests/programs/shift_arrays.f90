! CSHIFT and EOSHIFT with array SHIFT and BOUNDARY arguments, along each
! dimension of arrays of rank 2 and 3, and of CHARACTER arrays.
program shift_arrays
implicit none
integer :: m(2,3) = reshape([1,2,3,4,5,6],[2,3]), c(2,3,2), i
character(len=1) :: s(3,2) = reshape(['a','b','c','d','e','f'],[3,2])
c = reshape([(i, i = 1, 12)], [2,3,2])
print *, cshift(m, [1,2], dim=2), eoshift(m, [1,-1], dim=2)
print *, cshift(m, [1,-1,2]), eoshift(m, [1,0,-1], boundary=[7,8,9])
print *, eoshift(m, 1, boundary=[10, 20], dim=2)
print *, cshift(c, reshape([1,2,0,-1],[2,2]), dim=2)
print *, eoshift(c, reshape([1,2,3,-1,0,1],[2,3]), boundary=reshape([-1,-2,-3,-4,-5,-6],[2,3]), dim=3)
print *, cshift(s, [1,2]), eoshift(s, [-1, 1], boundary=['*','#'])
end program shift_arrays
