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
type(matrix(4, 2)) :: z
call s(z)
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: pdt_wrong_instance.f90:18:8: error: argument "x" of "s" must be type(matrix(8,*)), not type(matrix(4,2))
