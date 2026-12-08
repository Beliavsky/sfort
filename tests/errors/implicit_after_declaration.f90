program p
integer :: i
implicit real (a)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: implicit_after_declaration.f90:3:1: error: IMPLICIT statements must come before other declarations
