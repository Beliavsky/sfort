program p
enumeration type :: colour
  enumerator :: red = 1
end enumeration type
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: enum_type_value.f90:3:21: error: the enumerators of an enumeration type cannot be given values
