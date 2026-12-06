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
print *, kind(c)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: enum_type_kind.f90:11:10: error: KIND is not defined for TYPE(colour)
