! An elemental function of derived type given array constructors of
! structures with ALLOCATABLE components, [a, b], also inside an intrinsic.
module m
implicit none
type :: ds_t
   real, allocatable :: xx(:)
end type ds_t
contains
elemental integer function nobs(ds)
type(ds_t), intent(in) :: ds
nobs = 0
if (allocated(ds%xx)) nobs = size(ds%xx)
end function nobs
integer function f(a, b)
type(ds_t), intent(in) :: a, b
f = minval(nobs([a, b]))
end function f
end module m
program elemental_struct_constructor_arg
use m
type(ds_t) :: x, y, v(2)
x%xx = [1.0, 2.0]
y%xx = [3.0]
print *, f(x, y)
v = [x, y]
print *, nobs(v)
print *, nobs([x, y])
end program elemental_struct_constructor_arg
