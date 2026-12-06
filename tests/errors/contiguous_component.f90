program p
type t
real, contiguous :: c(3)
end type t
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: contiguous_component.f90:3:21: error: component "c" has the CONTIGUOUS attribute but is not an array pointer
