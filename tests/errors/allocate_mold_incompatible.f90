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
class(a), allocatable :: z
class(b), allocatable :: q
allocate (b :: z)
allocate (q, mold=z)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: allocate_mold_incompatible.f90:14:11: error: MOLD= of type(a) is not type compatible with "q" of type(b)
