module m
type :: pt
  real :: x = 0
end type pt
type :: poly
  type(pt) :: v(3)
  type(pt), allocatable :: w(:)
end type poly
end module m
program p
use m
type(poly) :: q
q%v(2)%x = 1
allocate (q%w(2))
q%w(1)%x = 3
print *, q%v%x, q%w%x
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_comp_array_of_type.f90:7:3: error: ALLOCATABLE components of derived type are not supported yet
