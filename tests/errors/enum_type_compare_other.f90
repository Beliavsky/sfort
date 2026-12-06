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
print *, c == clubs
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: enum_type_compare_other.f90:11:12: error: cannot compare TYPE(colour) with TYPE(suit)
