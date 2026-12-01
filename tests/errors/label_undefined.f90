program p
    implicit none
    go to 20
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: label_undefined.f90:3:5: error: no statement has the label 20
