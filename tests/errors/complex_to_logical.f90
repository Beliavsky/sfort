program p
    implicit none
    logical :: l
    l = (1.0, 2.0)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: complex_to_logical.f90:4:5: error: cannot assign a COMPLEX(4) value to LOGICAL(4) "l"
