module m
    implicit none
contains
    subroutine s(x)
        class(*), intent(inout) :: x
        x = 3
    end subroutine s
end module m
program p
    use m
    implicit none
    integer :: i
    call s(i)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: any_dummy_assign.f90:6:9: error: CLASS(*) dummy "x" cannot be assigned to
