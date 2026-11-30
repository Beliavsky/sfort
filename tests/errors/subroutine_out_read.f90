module m
    implicit none
contains
    subroutine s(x)
        integer, intent(out) :: x
        x = x + 1
    end subroutine s
end module m
program p
    use m
    integer :: k
    k = 5
    call s(k)
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: subroutine_out_read.f90:6:15: error: variable "x" is used before it is defined
