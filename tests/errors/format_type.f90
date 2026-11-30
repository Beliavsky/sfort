program p
    implicit none
    real :: x
    x = 1.5
    print '(i5)', x
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: format_type.f90:5:19: error: the format gives I5 for output item 1, which is REAL(4)
