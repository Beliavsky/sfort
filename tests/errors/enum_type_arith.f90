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
c = c + 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: enum_type_arith.f90:11:7: error: the operands of + must be numeric, not TYPE(colour) and INTEGER(4)
