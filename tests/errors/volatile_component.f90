program p
type u
real, volatile :: q
end type u
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: volatile_component.f90:3:1: error: a component cannot be VOLATILE
