program p
type :: t
   integer :: k
end type t
type(t) :: v
v = t(k=1)
end program p
! SFORT-OPTIONS: -std=f95
! EXPECT-EXIT: 1
! EXPECT-STDERR: std_constructor_keywords.f90:6:5: error: a structure constructor with keywords is Fortran 2003, not allowed with -std=f95
