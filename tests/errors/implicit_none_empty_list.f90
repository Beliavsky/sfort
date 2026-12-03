program p
    implicit none ()
    x = 1
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: implicit_none_empty_list.f90:3:5: error: undeclared variable "x"
