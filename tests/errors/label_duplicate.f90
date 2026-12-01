program p
    implicit none
10  continue
10  continue
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: label_duplicate.f90:4:5: error: label 10 is defined twice
