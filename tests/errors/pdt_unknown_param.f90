module mats
implicit none
type :: matrix(k, n)
   integer, kind :: k = 8
   integer, len :: n
   real(k) :: a(n)
end type
end module mats
program p
use mats
implicit none
type(matrix(q=1)) :: x
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: pdt_unknown_param.f90:12:13: error: type(matrix) has no type parameter "q"
