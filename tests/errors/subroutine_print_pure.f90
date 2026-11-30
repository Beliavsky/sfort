module m
    implicit none
contains
    pure subroutine t(x)
        integer, intent(in) :: x
        print *, x
    end subroutine t
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: subroutine_print_pure.f90:6:9: error: PRINT is not allowed in pure subroutine "t"
