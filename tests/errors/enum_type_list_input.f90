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
read *, c
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: enum_type_list_input.f90:11:9: error: a variable of TYPE(colour) cannot be a list-directed input item; read with an I edit descriptor
