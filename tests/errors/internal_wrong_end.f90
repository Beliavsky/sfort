program p
    implicit none
contains
    subroutine s()
    end subroutine s
end subroutine q
! EXPECT-EXIT: 1
! EXPECT-STDERR: internal_wrong_end.f90:6:1: error: expected END PROGRAM
