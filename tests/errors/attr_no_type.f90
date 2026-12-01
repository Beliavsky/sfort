program p
    implicit none
    dimension a(3)
    a = 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: attr_no_type.f90:3:15: error: "a" has no type; declare it with a type
