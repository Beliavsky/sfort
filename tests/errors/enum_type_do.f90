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
do c = red, blue
end do
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: enum_type_do.f90:11:4: error: the DO variable must be INTEGER, not TYPE(colour)
