program p
type :: t
integer :: i = 1
end type t
type(t) :: a(2)
namelist /g/ a
write (*, nml=g)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: namelist_array_of_types.f90:6:14: error: the array of derived type "a" in a namelist is not supported yet
