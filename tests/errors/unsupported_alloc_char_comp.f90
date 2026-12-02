module m
type :: t
  character(:), allocatable :: name
  integer, allocatable :: k
end type t
end module m
program p
use m
type(t) :: x
x%name = 'abc'
allocate (x%k); x%k = 3
print *, x%name, x%k
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_alloc_char_comp.f90:4:27: error: ALLOCATABLE scalar components are not supported yet; "k" needs a shape such as (:)
