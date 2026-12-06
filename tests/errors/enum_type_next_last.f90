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
c = next(blue)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: enum_type_next_last.f90:11:5: error: NEXT of the last enumerator of its type
