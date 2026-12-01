module m
    implicit none
contains
    elemental subroutine twice(x)
        real, intent(inout) :: x
        x = 2 * x
    end subroutine twice
end module m
program p
    use m
    implicit none
    real :: a(2, 2) = 1.0
    call twice(a)
    print *, a
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: elemental_sub_rank2.f90:13:16: error: array arguments of ELEMENTAL subroutines of rank above 1 are not supported yet
