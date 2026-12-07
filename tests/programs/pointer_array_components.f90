! Array components of objects allocated through pointers (once of size 0),
! with their own lower bounds and default values.
program pointer_array_components
type :: t
  integer :: k(0:1) = 5
  real :: m(2,2)
  integer :: n = 1
end type
type(t), pointer :: p, q
allocate (p)
allocate (q)
q%k = [7, 8]
q%m = 1.5
print *, p%k, lbound(p%k), q%k, q%m, p%n
p%k(0) = 9
print *, p%k, q%k
end program pointer_array_components
