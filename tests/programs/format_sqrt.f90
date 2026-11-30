implicit none
integer :: i
real :: x
do i=1,4
   x = real(i)
   print "(2f8.4)", x, sqrt(x)
end do
end
 