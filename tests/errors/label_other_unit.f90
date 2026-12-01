subroutine s()
    go to 10
end subroutine s
program p
    implicit none
10  continue
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: label_other_unit.f90:2:5: error: no statement has the label 10
