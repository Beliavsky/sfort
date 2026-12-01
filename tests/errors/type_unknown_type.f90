program p
    implicit none
    type(nothing) :: a
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: type_unknown_type.f90:3:5: error: "nothing" is not a derived type
