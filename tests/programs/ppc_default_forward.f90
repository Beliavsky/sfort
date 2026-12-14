! Procedure pointer components whose default names a module procedure
! defined after the type (=> twice, as yaftree's hasher => fnv_hash):
! called, passed as a procedure argument and to a generic constructor,
! reassociated.
module ppc_default_forward_m
implicit none
abstract interface
  pure integer function hfun(x)
    integer, intent(in) :: x
  end function
end interface
type :: base
  procedure(hfun), nopass, pointer :: h => twice
end type
type, extends(base) :: dict
  integer :: n = 0
end type
type :: key_t
  integer :: v
end type
interface key_t
  module procedure make_key
end interface
contains
pure integer function twice(x)
  integer, intent(in) :: x
  twice = 2*x
end function
pure integer function thrice(x)
  integer, intent(in) :: x
  thrice = 3*x
end function
type(key_t) function make_key(f, x)
  procedure(hfun) :: f
  integer, intent(in) :: x
  make_key%v = f(x)
end function
integer function apply(f, x)
  procedure(hfun) :: f
  integer, intent(in) :: x
  apply = f(x)
end function
subroutine use_it(d)
  type(dict), intent(in) :: d
  type(key_t) :: k
  print *, apply(d%h, 5)
  k = key_t(d%h, 7)
  print *, k%v
end subroutine
end module ppc_default_forward_m
program ppc_default_forward
use ppc_default_forward_m
implicit none
type(dict) :: d
type(base) :: b
call use_it(d)
d%h => thrice
call use_it(d)
print *, apply(b%h, 4)
end program ppc_default_forward

