module m
    implicit none
contains
    subroutine s()
        print *, 1
    end subroutine s
    pure subroutine t()
        call s()
    end subroutine t
end module m
program p
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: subroutine_pure_calls_impure.f90:8:9: error: "s" is not pure, so pure subroutine "t" cannot call it
