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
print *, c
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: enum_type_list_output.f90:11:10: error: a value of TYPE(colour) cannot be a list-directed output item; use INT for its ordinal, or an I edit descriptor
