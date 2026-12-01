module m
    implicit none
    integer :: i
contains
    pure integer function f()
        f = 0
        do i = 1, 3
            f = f + i
        end do
    end function f
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: modvar_pure_do.f90:7:12: error: pure function "f" cannot change the module variable "i"
