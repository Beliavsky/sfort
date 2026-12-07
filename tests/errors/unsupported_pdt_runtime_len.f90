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
integer :: m = 3
type(matrix(8, m)) :: x
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_pdt_runtime_len.f90:13:16: error: type parameter "n" must be a constant for now (values known only at run time are not supported yet)
