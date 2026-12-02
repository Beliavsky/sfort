program p
    implicit none
    format (i5)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: format_unlabeled.f90:3:5: error: a FORMAT statement needs a statement label, as in 10 format (i5)
