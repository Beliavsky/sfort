module m
type :: a
  integer :: v = 1
end type a
type, extends(a) :: b
  integer :: w = 3
end type b
end module m
program p
use m
class(a), allocatable :: x, y
allocate (b :: x)
allocate (y, mold=x)
select type (y)
type is (b)
  print *, 'b', y%w
end select
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_alloc_mold_poly.f90:13:11: error: MOLD= for an object of derived type is not supported yet
