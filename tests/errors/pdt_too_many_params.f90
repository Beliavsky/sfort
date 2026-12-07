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
type(matrix(8, 2, 4)) :: x
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: pdt_too_many_params.f90:12:19: error: too many type parameters for type(matrix)
