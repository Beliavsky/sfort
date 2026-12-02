module m
type :: a
  integer :: v = 1
end type a
type, extends(a) :: b
  integer :: w = 2
end type b
type :: holder
  class(a), pointer :: p => null()
end type holder
end module m
program p
use m
type(holder) :: h
type(b), target :: x
h%p => x
select type (q => h%p)
type is (b)
  print *, q%w
end select
end program p
! EXPECT-EXIT: 1
! EXPECT-STDERR: unsupported_poly_ptr_comp.f90:16:8: error: pointing to a type(b) variable is not supported yet; only to objects allocated through pointers
