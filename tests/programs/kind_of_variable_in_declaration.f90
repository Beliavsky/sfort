! KIND of a variable (here an unallocated array) in a kind selector: a
! constant expression, since only its type is used.
program k1
implicit none
integer, parameter :: dp = kind(1d0)
real(kind=dp), allocatable, target :: xx(:)
real(kind=kind(xx)), pointer :: xuse(:)
real(kind(xx)) :: y
integer(kind=kind(3_8)) :: big
allocate (xx(3))
xx = [1, 2, 3]
xuse => xx(2:3)
y = 2.5
big = 7
print *, kind(xuse), kind(y), kind(big), xuse
end program k1
