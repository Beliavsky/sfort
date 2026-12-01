program p
    implicit none
    real :: x = 1.0
    go to (10, 20) x
10  continue
20  continue
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: label_computed_real.f90:4:20: error: the expression of a computed GO TO must be INTEGER
