! DATA with array sections of constant bounds: strides, a reversed section,
! sections of a rank-2 array, implied bounds, CHARACTER (F90).
program ds
implicit none
real(8) :: x(10)
integer :: m(3, 4), k(0:5), e(4)
character(len=2) :: c(5)
data x(1:4)/1d0, 2d0, 3d0, 4d0/, x(5:10:2)/5d0, 7d0, 9d0/, x(6:10:2)/3*-1d0/
data m(1, :)/1, 2, 3, 4/, m(2:3, 1:2)/21, 31, 22, 32/, m(2:3, 3:4)/4*0/
data k(:2)/3*7/, k(3:)/8, 9, 10/
data e(4:1:-1)/4, 3, 2, 1/
data c(2:4)/'b', 'cc', 'dd'/, c(1)/'a'/, c(5:5)/'e'/
print *, x
print *, m
print *, k
print *, e
print *, c
end program ds
