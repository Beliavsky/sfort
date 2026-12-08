program p
type :: t
   real, allocatable :: a(:)
end type t
end program p
! SFORT-OPTIONS: -std=f95
! EXPECT-EXIT: 1
! EXPECT-STDERR: std_allocatable_component.f90:3:4: error: an ALLOCATABLE component is Fortran 2003, not allowed with -std=f95
