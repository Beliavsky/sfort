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
type(matrix(8, *)) :: z
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: pdt_assumed_local.f90:17:23: error: only a dummy argument can have assumed type parameters (*)
