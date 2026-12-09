! An explicit-shape dummy array of derived type given an actual argument of
! another size (sequence association, which is not supported yet).
! EXPECT-EXIT: 2
! EXPECT-STDERR: derived_explicit_shape_mismatch.f90:13:25: error: the actual argument of "a" does not have its declared shape (sequence association of arrays of derived type is not supported yet)
module m
implicit none
type :: t
   integer :: k = 0
end type t
contains
subroutine show(n, a)
integer, intent(in) :: n
type(t), intent(in) :: a(n)
print *, a%k
end subroutine show
end module m
program derived_explicit_shape_mismatch
use m
implicit none
type(t) :: x(5)
call show(3, x)
end program derived_explicit_shape_mismatch
