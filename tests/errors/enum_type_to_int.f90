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
i = c
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: enum_type_to_int.f90:11:1: error: cannot convert TYPE(colour) to INTEGER(4)
