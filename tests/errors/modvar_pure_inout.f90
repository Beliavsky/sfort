module m
    implicit none
    integer :: n = 0
contains
    pure subroutine inc(k)
        integer, intent(inout) :: k
        k = k + 1
    end subroutine inc
    pure subroutine g()
        call inc(n)
    end subroutine g
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: modvar_pure_inout.f90:10:18: error: pure subroutine "g" cannot change the module variable "n"
