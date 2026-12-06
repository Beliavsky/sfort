program p
enumeration type :: colour
  enumerator :: red
end enumeration type hue
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: enum_type_end_name.f90:4:22: error: END ENUMERATION TYPE does not name this type, "colour"
