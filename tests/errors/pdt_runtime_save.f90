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
   type(matrix(8, m)), save :: x
end subroutine
end module mats
program p
use mats
implicit none

end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: pdt_runtime_save.f90:11:32: error: a variable whose type parameters are known only at run time cannot be SAVE, initialized, ALLOCATABLE or a POINTER
