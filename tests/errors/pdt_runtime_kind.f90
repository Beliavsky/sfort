module mats
implicit none
type :: matrix(k, n)
   integer, kind :: k = 8
   integer, len :: n
   real(k) :: a(n)
end type
contains
subroutine s(m)
   integer, intent(in) :: m
   type(matrix(m, 2)) :: x
end subroutine
end module mats
program p
use mats
implicit none

end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: pdt_runtime_kind.f90:11:16: error: KIND type parameter "k" must be a constant
