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
type(matrix(*, 2)) :: z
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: pdt_kind_assumed.f90:17:13: error: KIND type parameter "k" cannot be assumed (*)
