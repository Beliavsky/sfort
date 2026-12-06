program p
enumeration type :: colour
end enumeration type
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: enum_type_empty.f90:3:1: error: an enumeration type must have at least one ENUMERATOR
