module m
    implicit none
contains
    subroutine s(x)
        integer, intent(inout) :: x
        x = x + 1
    end subroutine s
end module m
program p
    use m
    real :: r
    r = 1
    call s(r)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: subroutine_type_inout.f90:13:12: error: argument "x" of "s" must be INTEGER(4), not REAL(4)
