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
c = 2
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: enum_type_int_assign.f90:11:1: error: cannot convert INTEGER(4) to TYPE(colour)
