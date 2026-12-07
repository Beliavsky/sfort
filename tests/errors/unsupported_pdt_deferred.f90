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
type(matrix(n=:)), allocatable :: x
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_pdt_deferred.f90:12:15: error: deferred type parameters (:) are not supported yet
