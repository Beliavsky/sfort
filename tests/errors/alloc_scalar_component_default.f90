program p
type :: rec
  integer, allocatable :: age = 3
end type
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: alloc_scalar_component_default.f90:3:27: error: an ALLOCATABLE component cannot have a default value
