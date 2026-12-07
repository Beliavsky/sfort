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
   print *, m
end subroutine
end module mats
program p
use mats
implicit none
integer :: m = 3
type(matrix(8, m)) :: x
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: pdt_runtime_in_main.f90:18:16: error: type parameter "n" must be a constant here (a value known only at run time is for local variables of procedures)
