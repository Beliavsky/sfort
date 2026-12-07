program p
implicit none
integer :: a(2,2,2), v(:), w(:)
allocatable :: v, w
a = 1
v = [1]
w = [1, 1]
print *, a(@v, @w)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: multiple_subscript_unknown_sizes.f90:8:12: error: with more than one multiple subscript, each needs a size known at compile time (an array constructor or an explicit-shape array)
