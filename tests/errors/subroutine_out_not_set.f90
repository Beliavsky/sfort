module m
    implicit none
contains
    subroutine s(x)
        integer, intent(out) :: x
    end subroutine s
end module m
program p
    use m
    integer :: k
    k = 5
    call s(k)
    print *, k
end program p
! EXPECT-EXIT: 2
! EXPECT-STDERR: subroutine_out_not_set.f90:13:14: error: variable "k" is used before it is defined
