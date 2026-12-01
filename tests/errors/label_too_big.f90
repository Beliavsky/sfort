program p
    implicit none
123456 continue
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: label_too_big.f90:3:1: error: a statement label must be 1 to 99999, with at most 5 digits
