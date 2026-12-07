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
z%n = 3
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: pdt_assign_param.f90:18:3: error: a type parameter cannot be assigned
