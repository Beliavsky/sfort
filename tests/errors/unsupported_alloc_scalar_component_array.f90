program p
type :: rec
  integer, allocatable :: age
end type
type(rec) :: list(3)
list(2)%age = 4
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_alloc_scalar_component_array.f90:5:18: error: arrays of a derived type with ALLOCATABLE scalar components are not supported yet
