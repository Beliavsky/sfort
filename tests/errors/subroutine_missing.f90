module m
    implicit none
contains
    subroutine s(x, y)
        integer, intent(in) :: x, y
    end subroutine s
end module m
program p
    use m
    call s(1)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: subroutine_missing.f90:10:5: error: subroutine "s" requires the argument "y"
