! RESHAPE with a SHAPE that is a local explicit-shape array of a procedure
! (its size known at compile time, though it is allocated on entry).
program reshape_local_shape
implicit none
call s(2, 3)
contains
subroutine s(m, n)
integer, intent(in) :: m, n
integer :: ishape(2), sh3(0:2)
real :: x(m*n)
integer :: i
x = [(real(i), i = 1, m*n)]
ishape = [m, n]
print *, shape(reshape(x, ishape)), reshape(x, ishape)
sh3 = [1, m, n]
print *, shape(reshape(x, sh3))
end subroutine s
end program reshape_local_shape
