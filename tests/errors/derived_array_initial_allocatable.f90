program p
type :: t
  integer, allocatable :: v(:)
end type
type(t) :: a(2) = t(null())
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: derived_array_initial_allocatable.f90:5:19: error: an initial value of an array of a type with ALLOCATABLE or POINTER components is not supported yet
