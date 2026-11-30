module m
    implicit none
contains
    elemental subroutine s(x)
        integer, intent(inout) :: x
    end subroutine s
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: subroutine_elemental.f90:4:5: error: ELEMENTAL subroutines are not supported yet
