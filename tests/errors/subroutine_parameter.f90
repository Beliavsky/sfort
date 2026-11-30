module m
    implicit none
contains
    subroutine s(x)
        integer, intent(out) :: x
        x = 1
    end subroutine s
end module m
program p
    use m
    integer, parameter :: k = 1
    call s(k)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: subroutine_parameter.f90:12:12: error: cannot pass PARAMETER "k" to argument "x", which is INTENT(OUT)
