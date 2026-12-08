program p
implicit character*8 (c)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: implicit_character.f90:2:1: error: IMPLICIT CHARACTER is not supported yet; declare the variables
