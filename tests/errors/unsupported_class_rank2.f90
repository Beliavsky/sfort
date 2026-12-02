module m
type :: t
  integer :: v = 1
end type t
end module m
program p
use m
class(t), allocatable :: s(:,:)
allocate (t :: s(2,2))
print *, size(s)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_class_rank2.f90:8:26: error: CLASS arrays of rank above 1 are not supported yet
