module mats
implicit none
type :: matrix(k, n)
   integer, kind :: k = 8
   integer, len :: n
   real(k) :: a(n)
end type
contains
subroutine s(x)
   type(matrix(8, *)), intent(inout) :: x
   x%n = 2
end subroutine
end module mats
program p
use mats
implicit none

end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: pdt_assign_assumed_param.f90:11:6: error: a type parameter cannot be assigned
