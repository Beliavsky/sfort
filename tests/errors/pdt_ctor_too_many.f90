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
   x%a = 1
end subroutine
end module mats
program p
use mats
implicit none
type(matrix(8, 2)) :: z
z = matrix(8, 2)([1d0, 2d0], 5)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: pdt_ctor_too_many.f90:18:30: error: too many arguments to type(matrix(8,2))
