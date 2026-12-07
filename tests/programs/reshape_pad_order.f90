! RESHAPE with PAD= and ORDER= (together too, on rank 3, CHARACTER, an empty
! SOURCE padded, a zero-size result).
program reshape_pad_order
implicit none
integer :: i, m(2,3)
real :: r(3,2,2)
character(len=2) :: c(2,2)
print *, reshape([1,2,3], [2,3], pad=[0,9])
print *, reshape([1,2,3,4,5,6], [2,3], order=[2,1])
print *, reshape([(i, i = 1, 5)], [3,3], pad=[-1], order=[2,1])
r = reshape([(real(i), i = 1, 12)], [3,2,2], order=[3,1,2])
print *, r
c = reshape(['ab', 'cd'], [2,2], pad=['zz'])
print *, c
m = reshape([integer ::], [2,3], pad=[7,8,9,10])
print *, m
print *, shape(reshape([1,2], [1,0], pad=[0]))
end program reshape_pad_order
