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
i = 0
c = colour(i)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: enum_type_ctor_range.f90:12:5: error: the ordinal 0 of an enumeration constructor is not from 1 to 3
