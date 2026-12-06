program p
enumeration type :: colour
  enumerator :: red, green, blue
end enumeration type
enumeration type :: suit
  enumerator :: clubs, spades
end enumeration type
type(colour) :: c
integer :: i
c = red
print *, colour
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: enum_type_name_value.f90:11:10: error: "colour" is an enumeration type, not a value
