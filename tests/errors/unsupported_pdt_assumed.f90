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
type(matrix(8, *)) :: x
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_pdt_assumed.f90:12:16: error: assumed type parameters (*) are not supported yet
