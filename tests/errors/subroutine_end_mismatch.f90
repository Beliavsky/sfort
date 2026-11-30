module m
    implicit none
contains
    subroutine s()
    end function s
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: subroutine_end_mismatch.f90:5:5: error: expected END SUBROUTINE
