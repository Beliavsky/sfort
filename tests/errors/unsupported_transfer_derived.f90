program p
implicit none
type :: pt
   real :: x = 1, y = 2
end type
type(pt) :: a
print *, transfer(a, [0.0])
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_transfer_derived.f90:7:10: error: TRANSFER of derived types is not supported yet
