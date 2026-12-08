program p
implicit real (a-c), integer (b)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: implicit_letter_twice.f90:2:1: error: the letter B is given a type by IMPLICIT twice
