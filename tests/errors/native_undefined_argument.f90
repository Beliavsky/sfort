! EXPECT-EXIT: 2
! EXPECT-STDERR: native_undefined_argument.f90:8:5: error: argument "x" of native procedure "total" has undefined elements
! An INTENT(IN) array passed to a native procedure must be completely defined.
!$sfort native
module calc
    implicit none
contains
    real function total(x)
        real, intent(in) :: x(:)
        total = sum(x)
    end function total
end module calc

program main
    use calc
    real :: a(3)
    a(1) = 1
    a(3) = 3
    print *, total(a)
end program main
