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
type(matrix) :: x
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: pdt_no_default.f90:12:1: error: type parameter "n" of type(matrix) has no default, so it must be given
