! A PUBLIC statement may name a defined operator or assignment that the module
! does not define (gfortran accepts it): nothing is made public.
module mm
implicit none
private
public :: f, operator(.in.), operator(+), assignment(=)
contains
integer function f()
f = 1
end function f
end module mm
program public_undefined_operator
use mm
print *, f()
end program public_undefined_operator
