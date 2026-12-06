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
select case (c)
case (1)
end select
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: enum_type_case_int.f90:12:7: error: a CASE value must have the type of the SELECT CASE expression (TYPE(colour)), not INTEGER(4)
